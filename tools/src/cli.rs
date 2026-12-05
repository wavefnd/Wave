// SPDX-License-Identifier: MPL-2.0
use crate::{error, Result};
use std::ffi::OsString;
use std::io::Write;
use std::path::PathBuf;
use std::time::Duration;

/// Preserve native paths/argv. Only names and manifest text require UTF-8.
pub struct Args {
    pub values: Vec<OsString>,
}

impl Args {
    pub fn new(values: &[OsString]) -> Self {
        Self { values: values.to_vec() }
    }

    pub fn flag(&mut self, name: &str) -> bool {
        if let Some(index) = self.values.iter().take_while(|v| *v != "--").position(|v| v == name) {
            self.values.remove(index);
            true
        } else {
            false
        }
    }

    pub fn option(&mut self, name: &str) -> Result<Option<OsString>> {
        if let Some(index) = self.values.iter().take_while(|v| *v != "--").position(|v| v == name) {
            self.values.remove(index);
            if index == self.values.len() || self.values[index] == "--" {
                return Err(error(format!("{name} requires a value")));
            }
            Ok(Some(self.values.remove(index)))
        } else {
            let prefix = format!("{name}=");
            if let Some(index) = self
                .values
                .iter()
                .take_while(|v| *v != "--")
                .position(|v| v.to_str().is_some_and(|v| v.starts_with(&prefix)))
            {
                let value = self.values.remove(index);
                Ok(Some(value.to_str().unwrap()[prefix.len()..].into()))
            } else {
                Ok(None)
            }
        }
    }

    pub fn text(&mut self, name: &str) -> Result<Option<String>> {
        self.option(name)?
            .map(|v| v.into_string().map_err(|_| error(format!("{name} must be UTF-8"))))
            .transpose()
    }

    pub fn path(&mut self, name: &str) -> Result<Option<PathBuf>> {
        Ok(self.option(name)?.map(PathBuf::from))
    }

    pub fn required(&mut self, name: &str) -> Result<String> {
        self.text(name)?.ok_or_else(|| error(format!("missing {name}")))
    }

    pub fn finish(self) -> Result<()> {
        if self.values.is_empty() {
            Ok(())
        } else {
            Err(error(format!("unexpected arguments: {:?}", self.values)))
        }
    }
}

/// Timeout seconds beyond this bound are ordinary input errors: such values
/// cannot be turned into a deadline without overflowing `Instant` addition, and
/// the derived process deadlines stay inside `Duration` arithmetic.
pub const MAX_TIMEOUT_SECONDS: u64 = u32::MAX as u64;

/// Parse a timeout option once at the shared boundary so every timeout flag
/// rejects excessive values before any `Duration` or `Instant` arithmetic can
/// panic. Zero keeps the existing per-command meaning: the FreeBSD provider
/// rejects it, while `exec` and `test` time out immediately.
pub fn timeout(value: Option<String>, fallback: u64) -> Result<Duration> {
    let seconds: u64 = value.map(|value| value.parse()).transpose()?.unwrap_or(fallback);
    if seconds > MAX_TIMEOUT_SECONDS {
        return Err(error(format!("timeout must be at most {MAX_TIMEOUT_SECONDS} seconds")));
    }
    Ok(Duration::from_secs(seconds))
}

pub fn main(arguments: &[OsString]) -> Result<i32> {
    let Some((command, rest)) = arguments.split_first() else {
        return Err(error("expected a wave-tools command"));
    };
    if command == "diagnose-windows-arm64" {
        return crate::windows::diagnose(rest);
    }
    if command == "msvc-acceptance" {
        return crate::windows::main(rest);
    }
    if command == "native-std" {
        return crate::native::main(rest);
    }
    if command == "__fixture-process" {
        return crate::native::process_child(rest);
    }
    if command == "__fixture-child" {
        return crate::native::child(rest);
    }
    if command == "__supervise" {
        return crate::process::supervise(rest);
    }
    if command == "freebsd" {
        return crate::freebsd::main(rest);
    }
    if command == "ci" {
        return crate::ci::main(rest);
    }
    if command == "config" {
        return crate::config::main(rest);
    }
    if command == "prepare" {
        return crate::provision::main(rest);
    }
    if command == "sdk" {
        return crate::sdk::main(rest);
    }
    if command == "release" {
        return crate::publication::main(rest, false);
    }
    if command == "nightly" {
        return crate::publication::main(rest, true);
    }
    if command == "check" {
        return crate::checks::main(rest);
    }
    if command == "maintain" {
        return crate::maintenance::main(rest);
    }
    if command == "build-cargo" {
        return crate::build::compiler(rest);
    }
    if command == "clean" {
        return crate::build::clean(rest);
    }
    if command == "package" {
        return crate::package::main(rest, false);
    }
    if command == "install" {
        return crate::package::main(rest, true);
    }
    if command == "test" {
        return crate::runner::main(rest, false);
    }
    if command == "corpus" {
        return crate::runner::main(rest, true);
    }
    if command == "matrix" {
        return crate::cases::main(rest);
    }
    if command == "exec" {
        let mut args = Args::new(rest);
        let timeout = crate::cli::timeout(args.text("--timeout")?, 1800)?;
        let limit =
            args.text("--output-limit")?.unwrap_or_else(|| "67108864".into()).parse::<usize>()?;
        let cwd = args.path("--cwd")?.map(Ok).unwrap_or_else(std::env::current_dir)?;
        let capture = args.flag("--capture");
        let stack = args.text("--stack")?.map(|v| v.parse::<u64>()).transpose()?;
        if args.values.first().is_some_and(|v| v == "--") {
            args.values.remove(0);
        }
        let mut spec = crate::process::Spec::new(args.values);
        spec.stack = stack;
        spec.timeout = timeout;
        spec.output_limit = limit;
        spec.cwd = cwd;
        spec.stream = !capture;
        let output = spec.run()?;
        let status = if output.status < 0 { 128 - output.status } else { output.status };
        if capture {
            let stdout_result = utils::cli_output::stdout().and_then(|mut stdout| {
                write!(stdout, "{}", output.text_stdout())?;
                stdout.flush()
            });
            eprint!("{}", output.text_stderr());
            if let Err(error) = stdout_result {
                if output.failure.is_none() && status == 0 {
                    return Err(error.into());
                }
                eprintln!("wave-tools: could not write captured stdout: {error}");
            }
        }
        if let Some(reason) = output.failure {
            return Err(error(reason));
        }
        return Ok(status);
    }
    if command == "--help" || command == "help" {
        let mut stdout = utils::cli_output::stdout()?;
        writeln!(stdout, "wave-tools: native Wave build, test and distribution contracts")?;
        writeln!(stdout, "  config version|rust-version|build-inputs")?;
        writeln!(stdout, "  matrix [--json] [--github-output PATH]")?;
        writeln!(stdout, "  test|corpus --wavec PATH [--target-id ID] [--report-json PATH]")?;
        writeln!(stdout, "  check std-policy|std-inputs|case-sources|binary|crt|extracted-package|ci-jobs|release-assets")?;
        writeln!(stdout, "  maintain format|std-api|maintainers|unicode|verify-patch")?;
        writeln!(stdout, "  build-cargo|package|install|clean")?;
        writeln!(stdout, "  prepare host|cross|loongarch|std|pins|tooling")?;
        writeln!(stdout, "  sdk|freebsd|native-std|msvc-acceptance|diagnose-windows-arm64")?;
        writeln!(stdout, "  ci artifact|report|runtime-evidence")?;
        writeln!(stdout, "  release|nightly --stage STAGE [--publish]")?;
        writeln!(stdout, "  exec [--timeout SECONDS] [--output-limit BYTES] -- COMMAND ...")?;
        stdout.flush()?;
        return Ok(0);
    }
    Err(error(format!("unknown command: {}", command.to_string_lossy())))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn timeout_rejects_excessive_values_and_keeps_defined_results() {
        assert_eq!(timeout(None, 30).unwrap(), Duration::from_secs(30));
        assert_eq!(timeout(Some("45".into()), 30).unwrap(), Duration::from_secs(45));
        assert_eq!(timeout(Some("0".into()), 30).unwrap(), Duration::ZERO);
        let boundary = timeout(Some(MAX_TIMEOUT_SECONDS.to_string()), 30).unwrap();
        assert_eq!(boundary, Duration::from_secs(MAX_TIMEOUT_SECONDS));
        for value in [u64::MAX.to_string(), (MAX_TIMEOUT_SECONDS + 1).to_string()] {
            let error = timeout(Some(value), 30).unwrap_err().to_string();
            assert!(error.starts_with("timeout must be at most"), "{error}");
        }
        assert!(timeout(Some("not-a-number".into()), 30).is_err());
    }
}
