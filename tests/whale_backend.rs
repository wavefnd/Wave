// SPDX-License-Identifier: MPL-2.0
use std::{
    fs,
    path::PathBuf,
    process::{Command, Output},
};
use utils::wson;

struct Case {
    root: PathBuf,
}
impl Case {
    fn new(name: &str, source: &str) -> Self {
        let root = std::env::temp_dir().join(format!("wave-whale-{name}-{}", std::process::id()));
        fs::create_dir_all(&root).unwrap();
        fs::write(root.join("main.wave"), source).unwrap();
        Self { root }
    }

    fn run(&self, args: &[&str]) -> Output {
        Command::new(env!("CARGO_BIN_EXE_wavec"))
            .current_dir(&self.root)
            .args(args)
            .output()
            .unwrap()
    }

    fn ir(&self) -> String {
        let output = self.run(&["--whale", "build", "main.wave", "--emit=ir"]);
        assert!(output.status.success(), "{}", String::from_utf8_lossy(&output.stderr));
        fs::read_to_string(self.root.join("main.wir")).unwrap()
    }
}
impl Drop for Case {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.root);
    }
}

#[test]
fn scalar_control_flow_and_calls_produce_verified_whale_ir() {
    let case = Case::new(
        "control",
        r#"
fun inc(n: i32) -> i32 { return n + 1; }
fun main() -> i32 {
    var count: i32 = 0;
    while (count < 10) {
        count = inc(count);
        if (count == 3) { continue; }
        if (count > 6) { break; }
        if (count == 5) {
            var count: i32 = count + 1;
            if (count != 6) { return 1; }
        }
    }
    if (count == 7 && (inc(count) == 8 || count == 0)) { return 0; }
    else if (count == 8) { return 2; }
    else { return 3; }
}

"#,
    );
    let ir = case.ir();
    assert!(ir.contains("format_version 8"), "{ir}");
    assert!(ir.contains("x86_64-whale-linux"), "{ir}");
    assert!(ir.contains("phi"), "{ir}");
    assert!(ir.contains("call"), "{ir}");
    assert!(ir.contains("while.test"), "{ir}");
    assert!(!case.root.join("main.ll").exists());
    let check = case.run(&["--whale", "check", "main.wave"]);
    assert!(check.status.success(), "{}", String::from_utf8_lossy(&check.stderr));
}

#[test]
fn scalar_compound_assignments_keep_conversions_and_checked_division() {
    let case = Case::new(
        "compound",
        "fun main() -> i32 { var x: u8 = 250; var n: i32 = 263; x += (n as u8); \
         x *= 3; x -= 1; return x as i32; }",
    );
    let ir = case.ir();
    assert!(ir.contains("trunc i32"), "{ir}");
    assert!(ir.contains("add u8"), "{ir}");
    assert!(ir.contains("mul u8"), "{ir}");
    assert!(ir.contains("sub u8"), "{ir}");
    for (operator, opcode) in [("/=", "sdiv"), ("%=", "srem")] {
        fs::write(
            case.root.join("main.wave"),
            format!("fun main() -> i32 {{ var x: i32 = 8; x {operator} 2; return x; }}"),
        )
        .unwrap();
        let ir = case.ir();
        assert!(ir.contains(opcode), "{ir}");
        assert!(ir.contains("by zero"), "{ir}");
    }
}

#[test]
fn ordered_casts_and_contextual_arithmetic_survive_lowering() {
    let case = Case::new(
        "casts",
        r#"
fun narrow(n: i32) -> i32 { return (n as u8) as i32; }
fun signedness(n: u32) -> i32 { return n as i32; }
fun bound(value: u64) -> bool { return value <= 4294967296 - 32; }
fun wide() -> u128 { return 340282366920938463463374607431768211455; }
fun main() -> i32 { return narrow(257); }
"#,
    );
    let ir = case.ir();
    let trunc = ir.find("trunc").expect(&ir);
    let extend = ir.find("zext").expect(&ir);
    assert!(trunc < extend, "{ir}");
    assert!(ir.contains("bitcast"), "{ir}");
    assert!(ir.contains("4294967296"), "{ir}");
    assert!(ir.contains("340282366920938463463374607431768211455"), "{ir}");
    assert!(ir.contains("ule"), "{ir}");
}

#[test]
fn booleans_zero_extend_before_unsigned_conversion_to_floats() {
    let case = Case::new(
        "bool-float",
        r#"
fun flag() -> bool { return true; }
fun from_variable(value: bool) -> f64 { return value as f64; }
fun from_false() -> f32 { return false as f32; }
fun chained() -> f64 { return (flag() as f32) as f64; }
fun main() -> i32 {
    var upper: f64 = from_variable(true);
    var lower: f32 = from_false();
    var converted: f64 = chained();
    return 0;
}
"#,
    );
    let ir = case.ir();
    assert!(ir.contains("const bool true"), "{ir}");
    assert!(ir.contains("const bool false"), "{ir}");
    assert!(ir.contains("zext bool"), "{ir}");
    assert!(ir.contains("itof_u u8"), "{ir}");
    assert!(ir.contains("to f32"), "{ir}");
    assert!(ir.contains("to f64"), "{ir}");
    assert!(ir.contains("fext f32"), "{ir}");
    let extended = ir.find("zext bool").expect(&ir);
    let converted = ir.find("itof_u u8").expect(&ir);
    let widened = ir.find("fext f32").expect(&ir);
    assert!(extended < converted && converted < widened, "{ir}");
    let flag_calls = ir.lines().filter(|line| line.contains("call whale bool")).count();

    assert_eq!(flag_calls, 1, "{ir}");
    for backend in [vec!["--whale", "check", "main.wave"], vec!["check", "main.wave"]] {
        let out = case.run(&backend);
        assert!(out.status.success(), "{}", String::from_utf8_lossy(&out.stderr));
    }
}

#[test]
fn floating_bool_uses_unordered_nonzero_and_preserves_negative_zero() {
    let case = Case::new(
        "float",
        r#"
fun truth(n: f64) -> bool { return n as bool; }
fun not_int(n: i32) -> bool { return !n; }
fun neg(n: f64) -> f64 { return -n; }
fun zero() -> f64 { return -0.0; }
fun mixed(n: i32, f: f64) -> bool { return n != f; }
fun main() -> i32 { if (truth(0.0)) { return 1; } return 0; }
"#,
    );
    let ir = case.ir();
    assert!(ir.contains("une"), "{ir}");
    assert!(ir.contains("0x8000000000000000"), "{ir}");
}

#[test]
fn numeric_conditions_and_logical_operands_produce_verified_boolean_ir() {
    let case = Case::new(
        "truthiness",
        r#"
fun integer(n: i64, b: byte) -> bool { return n && b; }
fun either(n: u128, b: bool) -> bool { return n || b; }
fun floating(n: f64) -> i32 {
    if ((n)) { return 7; }
    else if (2) { return 3; }
    else { return 9; }
}
fun main() -> i32 {
    var n: i32 = 3;
    while (n) { n = 0; }
    return n;
}
"#,
    );
    let ir = case.ir();
    assert!(ir.contains("fcmp une f64"), "{ir}");
    assert!(ir.contains("icmp ne i64"), "{ir}");
    assert!(ir.contains("phi bool"), "{ir}");
    for backend in [vec!["check", "main.wave"], vec!["--whale", "check", "main.wave"]] {
        let out = case.run(&backend);
        assert!(out.status.success(), "{}", String::from_utf8_lossy(&out.stderr));
    }
}

#[test]
fn scalar_aliases_and_eager_bool_bitwise_operations_reach_cli_ir() {
    let case = Case::new(
        "scalar-aliases",
        r#"
type Number = i32;
type Count = Number;
type Flag = bool;
fun combine(a: Flag, b: Flag) -> Flag { return (a & b) | (a ^ b); }
type ByteAlias = byte;
type UnusedFloat = f64;
fun narrow(n: Count) -> Number { return (n as ByteAlias) as Number; }
fun main() -> Number {
    if (combine(true, false)) { return narrow(256); }
    return 1;
}
"#,
    );
    let ir = case.ir();
    assert!(ir.contains("select bool"), "{ir}");
    assert!(ir.contains("icmp ne bool"), "{ir}");
    assert!(ir.contains("trunc i32"), "{ir}");
    assert!(ir.contains("zext u8"), "{ir}");
    for args in [["--whale", "check", "main.wave"], ["check", "main.wave", "--error-format=json"]] {
        let output = case.run(&args);
        assert!(output.status.success(), "{}", String::from_utf8_lossy(&output.stderr));
    }
}

#[test]
fn unsupported_alias_targets_and_declarations_keep_source_diagnostics_and_previous_ir() {
    let case = Case::new("unsupported-alias", "");
    for (source, expected) in [
        ("type Values = array<i32, 2>;\nfun main() -> i32 { return 0; }\n", "type Array"),
        ("type Pointer = ptr<i32>;\nfun main() -> i32 { return 0; }\n", "type Pointer"),
        ("type Wide = u256;\nfun main() -> i32 { return 0; }\n", "type Uint(256)"),
        (
            "static LIMIT: i32;\nfun main() -> i32 { return LIMIT; }\n",
            "uninitialized mutable global storage",
        ),
    ] {
        fs::write(case.root.join("main.wave"), source).unwrap();
        fs::write(case.root.join("main.wir"), "previous verified IR").unwrap();
        for args in [
            vec!["--whale", "check", "main.wave", "--error-format=json"],
            vec!["--whale", "build", "main.wave", "--emit=ir", "--error-format=json"],
        ] {
            let output = case.run(&args);
            assert!(!output.status.success(), "{source}");
            let stderr = String::from_utf8_lossy(&output.stderr);
            let diagnostic = wson::parse_json(stderr.trim()).unwrap();
            let span = diagnostic.get("error").unwrap().get("span").unwrap();
            let name = source.split_whitespace().nth(1).unwrap().trim_end_matches(':');
            let start = source.find(name).unwrap() as f64;
            assert_eq!(span.get_num("start"), Some(start), "{stderr}");
            assert_eq!(span.get_num("line"), Some(1.0), "{stderr}");
            assert!(span.get_num("end").unwrap() > start, "{stderr}");
            for text in [expected, "main.wave", "E4001"] {
                assert!(stderr.contains(text), "{stderr}");
            }
            assert!(!stderr.contains("internal compiler error"), "{stderr}");
            assert_eq!(
                fs::read_to_string(case.root.join("main.wir")).unwrap(),
                "previous verified IR"
            );
        }
        fs::remove_file(case.root.join("main.wir")).unwrap();
        let output = case.run(&["--whale", "build", "main.wave", "--emit=ir"]);
        assert!(!output.status.success(), "{source}");
        assert!(!case.root.join("main.wir").exists());
    }
}

#[test]
fn untyped_integer_condition_literals_retain_their_values_in_whale_ir() {
    let case = Case::new(
        "literal-truthiness",
        r#"
fun main() -> i32 {
    if (4294967296 as i32) { return 1; }
    if (4294967296 && -4294967296) { return 0; }
    return 2;
}
"#,
    );
    let ir = case.ir();
    assert!(ir.contains("const i64 4294967296"), "{ir}");
    assert!(ir.contains("icmp ne i64"), "{ir}");
    assert!(case.run(&["--whale", "check", "main.wave"]).status.success());
}

#[test]
fn void_calls_keep_effects_through_grouping_and_void_returns() {
    let case = Case::new(
        "void-effects",
        r#"
fun noop() {}
fun grouped() { (((noop()))); }
fun returning() { return ((noop())); }
fun main() -> i32 { grouped(); returning(); return 0; }
"#,
    );
    let ir = case.ir();
    // One call in each wrapper, plus the two wrapper calls in main.
    assert_eq!(ir.lines().filter(|line| line.contains("call ")).count(), 4, "{ir}");
    assert!(ir.contains("ret void"), "{ir}");
    for source in [
        "fun noop() {} fun main() -> i32 { return noop(); }",
        "fun noop() {} fun main() { var n: i32 = noop(); }",
    ] {
        fs::write(case.root.join("main.wave"), source).unwrap();
        let out = case.run(&["--whale", "check", "main.wave", "--error-format=json"]);
        assert!(!out.status.success());
        let diagnostic = String::from_utf8_lossy(&out.stderr);
        assert!(wson::parse_json(diagnostic.trim()).is_ok(), "{diagnostic}");
        assert!(!diagnostic.contains("internal compiler error"), "{diagnostic}");
    }
}

#[test]
fn unsupported_source_has_json_location_and_preserves_previous_output() {
    let case = Case::new(
        "unsupported",
        "fun main() -> i32 {\n    var n: array<i32, 1> = [8];\n    return n[0];\n}\n",
    );
    let output = case.root.join("main.wir");
    fs::write(&output, "previous verified IR").unwrap();
    let result = case.run(&["--whale", "build", "main.wave", "--emit=ir", "--error-format=json"]);
    assert!(!result.status.success());
    let stderr = String::from_utf8_lossy(&result.stderr);
    let json = wson::parse_json(stderr.trim()).unwrap();
    assert!(stderr.contains("Whale backend does not yet support type Array"), "{json:?}");
    assert!(stderr.contains("main.wave"), "{json:?}");
    assert!(stderr.contains("E4001"), "{json:?}");
    assert_eq!(fs::read_to_string(output).unwrap(), "previous verified IR");
    let targets = case.run(&["print", "target-list"]);
    assert!(targets.status.success());
    let targets = String::from_utf8(targets.stdout).unwrap();
    let llvm = case.run(&["check", "main.wave", "--target", targets.lines().next().unwrap()]);
    assert!(llvm.status.success(), "{}", String::from_utf8_lossy(&llvm.stderr));
    let whale = case.run(&["--whale", "check", "main.wave"]);
    assert!(!whale.status.success());
}

#[test]
fn unsupported_requests_fail_without_creating_outputs() {
    let case = Case::new("options", "fun main() -> i32 { return 0; }");
    for args in [
        vec!["--whale", "build", "main.wave"],
        vec!["--whale", "-O2", "build", "main.wave", "--emit=ir"],
        vec!["--whale", "--target=aarch64-unknown-linux-gnu", "check", "main.wave"],
        vec!["--whale", "build", "main.wave", "--emit=ir", "--run"],
        vec!["--whale", "build", "main.wave", "--emit=obj"],
        vec!["--whale", "print", "target-spec"],
    ] {
        let result = case.run(&args);
        assert!(!result.status.success(), "{args:?}");
        assert!(
            String::from_utf8_lossy(&result.stderr).contains("Whale"),
            "{args:?}: {}",
            String::from_utf8_lossy(&result.stderr)
        );
    }
    assert!(!case.root.join("main.wir").exists());
    assert!(!case.root.join("main.ll").exists());
    let dry = case.run(&["--whale", "build", "main.wave", "--emit=ir", "--dry-run"]);
    assert!(dry.status.success(), "{}", String::from_utf8_lossy(&dry.stderr));
    assert!(!case.root.join("main.wir").exists());
}

#[test]
fn whale_output_cannot_overwrite_source_or_imported_input() {
    let source = "fun main() -> i32 { return 0; }";
    let case = Case::new("output", source);
    let result = case.run(&["--whale", "build", "main.wave", "--emit=ir", "-o", "main.wave"]);
    assert!(!result.status.success());
    assert_eq!(fs::read_to_string(case.root.join("main.wave")).unwrap(), source);
    fs::write(case.root.join("helper.wave"), "pub fun helper() -> i32 { return 1; }").unwrap();
    fs::write(
        case.root.join("main.wave"),
        "import(\"./helper.wave\")::{helper}; fun main() -> i32 { return helper(); }",
    )
    .unwrap();
    let original = fs::read_to_string(case.root.join("helper.wave")).unwrap();
    let result = case.run(&["--whale", "build", "main.wave", "--emit=ir", "-o", "helper.wave"]);
    assert!(!result.status.success());
    assert!(
        String::from_utf8_lossy(&result.stderr).contains("aliases compiler input"),
        "{}",
        String::from_utf8_lossy(&result.stderr)
    );
    assert_eq!(fs::read_to_string(case.root.join("helper.wave")).unwrap(), original);
}

#[test]
fn llvm_stays_default_and_whale_help_is_available() {
    let case = Case::new("default", "fun main() -> i32 { return 0; }");
    if cfg!(feature = "llvm-target-x86") {
        let output =
            case.run(&["--target=x86_64-unknown-linux-gnu", "build", "main.wave", "--emit=ir"]);
        assert!(output.status.success(), "{}", String::from_utf8_lossy(&output.stderr));
        assert!(fs::read_to_string(case.root.join("main.ll")).unwrap().contains("target triple"));
        assert!(!case.root.join("main.wir").exists());
    }
    let help = case.run(&["--whale", "--help"]);
    assert!(help.status.success());
    assert!(String::from_utf8_lossy(&help.stdout).contains("LLVM is the default"));
    let version = case.run(&["--version"]);
    assert!(version.status.success());
    assert!(String::from_utf8_lossy(&version.stdout).contains(env!("CARGO_PKG_VERSION")));
    let version = case.run(&["--whale", "--version"]);
    assert!(version.status.success());
    assert!(String::from_utf8_lossy(&version.stdout).contains("backend: Whale IR"));
}

#[test]
fn whale_expression_depth_keeps_the_frontend_boundary() {
    let case = Case::new("depth", "");
    for kind in ["binary", "cast", "call"] {
        for depth in [128, 129] {
            let expression = match kind {
                "binary" => format!("1{}", " + 1".repeat(depth)),
                "cast" => format!("1{}", " as i32".repeat(depth)),
                _ => format!("{}1{}", "id(".repeat(depth), ")".repeat(depth)),
            };
            fs::write(case.root.join("main.wave"), format!(
                "fun id(n: i32) -> i32 {{ return n; }}\nfun main() -> i32 {{ return {expression}; }}"
            )).unwrap();
            #[cfg(target_os = "linux")]
            let mut command = {
                let mut command = Command::new("sh");
                command
                    .args(["-c", "ulimit -s 1024 && exec \"$@\"", "whale-depth"])
                    .arg(env!("CARGO_BIN_EXE_wavec"));
                command
            };
            #[cfg(not(target_os = "linux"))]
            let mut command = Command::new(env!("CARGO_BIN_EXE_wavec"));
            let result = command
                .current_dir(&case.root)
                .args(["--whale", "check", "main.wave", "--error-format=json"])
                .output()
                .unwrap();
            if depth == 128 {
                assert!(
                    result.status.success(),
                    "{kind}/{depth}: {}",
                    String::from_utf8_lossy(&result.stderr)
                );
            } else {
                assert_eq!(result.status.code(), Some(1), "{kind}/{depth}");
                assert!(String::from_utf8_lossy(&result.stderr)
                    .contains("expression nesting exceeds the maximum of 128 levels"));
            }
        }
    }
}

#[test]
fn checked_shifts_and_float_casts_emit_ir_for_literal_and_runtime_operands() {
    let case = Case::new(
        "checked-numeric",
        r#"
fun left(x: u8, n: u128) -> u8 { return x << n; }
fun right(x: i64, n: i8) -> i64 { return x >> n; }
fun literal(x: u128) -> u128 { return x << (127); }
fun to_signed(f: f64) -> i8 { return f as i8; }
fun to_unsigned(f: f32) -> u128 { return f as u128; }
fun main() -> i32 {
    var a: i8 = -128.9 as i8;
    var b: u8 = -0.9 as u8;
    if (a == -128 && b == 0) { return 0; }
    return 1;
}
"#,
    );
    let ir = case.ir();
    assert!(ir.contains("shift count out of range"), "{ir}");
    assert!(ir.contains("float-to-integer conversion out of range"), "{ir}");
    let check = case.run(&["--whale", "check", "main.wave"]);
    assert!(check.status.success(), "{}", String::from_utf8_lossy(&check.stderr));
}

#[test]
fn invalid_numeric_constants_keep_frontend_diagnostics_and_previous_output() {
    let case = Case::new("invalid-numeric", "");
    let output = case.root.join("main.wir");
    for source in [
        "fun main() -> i32 { return 1 << -1; }",
        "fun main() -> i32 { return 1 << 32; }",
        "fun main() -> i32 { return 1 << 4294967296; }",
        "fun main() -> i32 { return 1 << 340282366920938463463374607431768211456; }",
        "fun main() -> i32 { var x: u8 = 256.0 as u8; return 0; }",
        "fun main() -> i32 { var x: i8 = -129.0 as i8; return 0; }",
        "fun main() -> i32 { var x: u8 = -1.0 as u8; return 0; }",
        "fun main() -> i32 { return 1 << true; }",
        "fun main() -> i32 { return 1 << 1.0; }",
    ] {
        fs::write(case.root.join("main.wave"), source).unwrap();
        fs::write(&output, "previous verified IR").unwrap();
        for command in ["check", "build"] {
            let mut args = vec!["--whale", command, "main.wave", "--error-format=json"];
            if command == "build" {
                args.push("--emit=ir");
            }
            let result = case.run(&args);
            assert_eq!(result.status.code(), Some(1), "{source}");
            let stderr = String::from_utf8_lossy(&result.stderr);
            wson::parse_json(stderr.trim()).unwrap();
            assert!(stderr.contains("main.wave"), "{source}: {stderr}");
            assert!(!stderr.contains("internal compiler error"), "{source}: {stderr}");
            assert!(!stderr.contains("does not yet support"), "{source}: {stderr}");
            assert_eq!(fs::read_to_string(&output).unwrap(), "previous verified IR");
        }
    }
}

#[test]
fn default_float_literal_ranges_are_checked_before_whale_lowering() {
    let case = Case::new("float-literal-range", "");
    let output = case.root.join("main.wir");
    for expression in ["1e39", "-1e39", "1e39 + 0.0", "true || (1e39 as bool)"] {
        let source = format!("fun main() {{\n    {expression};\n}}\n");
        fs::write(case.root.join("main.wave"), &source).unwrap();
        fs::write(&output, "previous verified IR").unwrap();
        for command in ["check", "build"] {
            let mut args = vec!["--whale", command, "main.wave", "--error-format=json"];
            if command == "build" {
                args.push("--emit=ir");
            }
            let result = case.run(&args);
            assert_eq!(result.status.code(), Some(1), "{source}");
            let stderr = String::from_utf8_lossy(&result.stderr);
            let diagnostic = wson::parse_json(stderr.trim()).unwrap();
            let span = diagnostic.get("error").unwrap().get("span").unwrap();
            let token = if expression == "-1e39" { "-1e39" } else { "1e39" };
            let start = source.find(token).unwrap();
            assert_eq!(span.get_num("start"), Some(start as f64), "{stderr}");
            assert_eq!(span.get_num("end"), Some((start + token.len()) as f64), "{stderr}");
            assert!(stderr.contains("floating-point literal is out of range"), "{stderr}");
            assert!(!stderr.contains("does not yet support"), "{stderr}");
            assert!(!stderr.contains("internal compiler error"), "{stderr}");
            assert_eq!(fs::read_to_string(&output).unwrap(), "previous verified IR");
        }
    }
}

#[test]
fn short_circuited_invalid_numeric_operations_stay_in_the_rhs_block() {
    let case = Case::new(
        "numeric-short-circuit",
        r#"
fun main() -> i32 {
    if (true || (1 << 340282366920938463463374607431768211456) == 0) {
        if (false && (256.0 as u8) == 0) { return 1; }
        if (true || (1 << -1) == 0) { return 0; }
    }
    return 2;
}
"#,
    );
    let ir = case.ir();
    let branch = ir.find("cbr bool").expect(&ir);
    let trap = ir.find("trap_if").expect(&ir);
    assert!(branch < trap, "a skipped RHS must not trap in the entry block: {ir}");
}

#[test]
fn for_loops_reach_verified_cli_ir_with_increment_continue_targets() {
    let case = Case::new(
        "for-loop",
        "fun main() -> i32 { var sum: i32 = 0; \
         for (var i: i32 = 0; i < 4; i = i + 1) { \
         if (i == 1) { continue; } if (i == 3) { break; } sum = sum + i; } return sum; }",
    );
    let ir = case.ir();
    assert!(ir.contains("for.test") && ir.contains("for.step") && ir.contains("for.end"), "{ir}");
    let output = case.run(&["--whale", "check", "main.wave"]);
    assert!(output.status.success(), "{}", String::from_utf8_lossy(&output.stderr));
}

#[test]
fn global_constants_reach_cli_ir_and_invalid_constants_keep_frontend_diagnostics() {
    let case = Case::new(
        "global-constants",
        "const LIMIT: i32 = BASE + 1; const BASE: i32 = 4; \
         fun main() -> i32 { var LIMIT: i32 = LIMIT + 2; return LIMIT; }",
    );
    let ir = case.ir();
    assert!(ir.contains("const i32 5"), "{ir}");
    for source in [
        "const A: i32 = B; const B: i32 = A; fun main() -> i32 { return A; }",
        "const A: i32 = 8 / 0; fun main() -> i32 { return A; }",
    ] {
        fs::write(case.root.join("main.wave"), source).unwrap();
        fs::write(case.root.join("main.wir"), "previous verified IR").unwrap();
        let output =
            case.run(&["--whale", "build", "main.wave", "--emit=ir", "--error-format=json"]);
        assert!(!output.status.success());
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(stderr.contains("E3001"), "{stderr}");
        assert!(!stderr.contains("Whale backend"), "{stderr}");
        assert_eq!(fs::read_to_string(case.root.join("main.wir")).unwrap(), "previous verified IR");
    }
}

#[test]
fn char_and_scalar_match_build_and_check_through_the_driver() {
    let case = Case::new("char-match", "fun main() -> i32 { var c: char = 'ÿ'; match (c) { 255 => { return c as i32; } _ => { return 0; } } }");
    assert!(case.run(&["--whale", "check", "main.wave"]).status.success());
    let text = case.ir();
    assert!(text.contains("u8"), "{text}");
    assert!(text.contains("match.arm"), "{text}");
}

#[test]
fn whale_capability_queries_use_the_existing_human_and_json_schemas() {
    let case = Case::new("capabilities", "fun main() {}");
    for (query, expected) in [
        ("supported-targets", "x86_64-unknown-linux-gnu"),
        ("target-list", "x86_64-unknown-linux-gnu"),
        ("supported-emit-kinds", "ir"),
    ] {
        let human = case.run(&["--whale", "print", query]);
        assert!(human.status.success());
        assert_eq!(String::from_utf8(human.stdout).unwrap(), format!("{expected}\n"));
        let json = case.run(&["--whale", "print", query, "--format=json"]);
        assert!(json.status.success(), "{}", String::from_utf8_lossy(&json.stderr));
        let value = wson::parse_json(std::str::from_utf8(&json.stdout).unwrap()).unwrap();
        let wson::Value::Array(values) = value else { panic!("expected capability array") };
        assert_eq!(values, vec![wson::Value::string(expected)]);
    }
}

#[test]
fn failed_multi_input_whale_lowering_preserves_every_existing_output() {
    let case = Case::new("multi-preservation", "fun main() -> i32 { return 7; }");
    fs::write(case.root.join("second.wave"), "fun main() { println(\"unsupported\"); }").unwrap();
    for name in ["main_1.wir", "second_2.wir"] {
        fs::write(case.root.join(name), format!("previous {name}")).unwrap();
    }
    let failure = case.run(&[
        "--whale",
        "build",
        "main.wave",
        "second.wave",
        "--emit=ir",
        "--error-format=json",
    ]);
    assert!(!failure.status.success());
    let error = String::from_utf8(failure.stderr).unwrap();
    assert!(error.contains("E4001") && error.contains("println statement"), "{error}");
    assert!(error.contains("second.wave"), "{error}");
    for name in ["main_1.wir", "second_2.wir"] {
        assert_eq!(fs::read_to_string(case.root.join(name)).unwrap(), format!("previous {name}"));
    }
    fs::write(case.root.join("second.wave"), "fun main() -> i32 { return 9; }").unwrap();
    let success = case.run(&["--whale", "build", "main.wave", "second.wave", "--emit=ir"]);
    assert!(success.status.success(), "{}", String::from_utf8_lossy(&success.stderr));
    for name in ["main_1.wir", "second_2.wir"] {
        assert!(fs::read_to_string(case.root.join(name)).unwrap().contains("format_version 8"));
    }
    let previous = fs::read(case.root.join("main_1.wir")).unwrap();
    let collision = case.run(&[
        "--whale",
        "build",
        "main.wave",
        "second.wave",
        "--emit=ir",
        "-o",
        "main_1.wir",
    ]);
    assert!(!collision.status.success());
    assert_eq!(fs::read(case.root.join("main_1.wir")).unwrap(), previous);
}

#[test]
fn named_unsupported_constructs_keep_exact_json_spans_and_previous_ir() {
    let (name, source, token, description) =
        ("println", "fun main() { println(\"hello\"); }", "println", "println statement");
    let case = Case::new(name, source);
    fs::write(case.root.join("main.wir"), "previous IR").unwrap();
    let result = case.run(&["--whale", "build", "main.wave", "--emit=ir", "--error-format=json"]);
    assert_eq!(result.status.code(), Some(1));
    let text = String::from_utf8(result.stderr).unwrap();
    let json = wson::parse_json(text.trim()).unwrap();
    let error = json.get("error").unwrap();
    assert_eq!(error.get_str("code"), Some("E4001"), "{text}");
    assert!(error.get_str("message").unwrap().contains(description), "{text}");
    assert_eq!(
        error.get("span").unwrap().get_u64("start"),
        Some(source.find(token).unwrap() as u64),
        "{text}"
    );
    assert_eq!(fs::read_to_string(case.root.join("main.wir")).unwrap(), "previous IR");
}

#[test]
fn scalar_enums_and_local_increments_reach_cli_ir() {
    let case = Case::new(
        "enum-increment",
        "enum E -> i8 { First = -2, Next } fun main() -> i32 { var n: i8 = Next; var old: i8 = n++; return (old as i32) + ((++n) as i32); }",
    );
    let ir = case.ir();
    assert!(ir.contains("format_version 8"), "{ir}");
}

#[test]
#[cfg(any(feature = "llvm-target-x86", feature = "llvm-target-all"))]
fn selected_target_layout_queries_lower_from_prepared_hir_facts() {
    let case = Case::new("layout-facts", "type Word = i64; fun main() -> i32 { return (__wave_size_of<Word>() + __wave_align_of<i32>()) as i32; }");
    let ir = case.ir();
    assert!(ir.contains("u64"));
    assert!(!ir.contains("__wave_size_of"));
    let bad = Case::new(
        "layout-unsupported",
        "struct Pair { field: i32; } fun main() -> i32 { return __wave_size_of<Pair>() as i32; }",
    );
    fs::write(bad.root.join("main.wir"), "previous output").unwrap();
    let result = bad.run(&["--whale", "build", "main.wave", "--emit=ir", "--error-format=json"]);
    assert!(!result.status.success());
    assert!(String::from_utf8_lossy(&result.stderr).contains("layout query"));
    assert_eq!(fs::read_to_string(bad.root.join("main.wir")).unwrap(), "previous output");
}
