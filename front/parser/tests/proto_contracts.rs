//! Named proto syntax is parsed without changing inherent method attachments.
use lexer::Lexer;
use parser::{
    ast::{ASTNode, Visibility, WaveType},
    parse_syntax_with_spans,
};

fn parse(source: &str) -> Vec<ASTNode> {
    let tokens = Lexer::new_with_file(source, "proto.wave").tokenize().unwrap();
    parse_syntax_with_spans(&tokens).unwrap()
}

fn failure(source: &str, expected: &str) {
    let tokens = Lexer::new_with_file(source, "proto.wave").tokenize().unwrap();
    let error = parse_syntax_with_spans(&tokens).unwrap_err();
    assert!(
        error.expected().iter().any(|item| item.contains(expected))
            || error.message().contains(expected),
        "{source}: {error:?}"
    );
    assert!(error.span().is_some(), "{source}: missing source span");
}

#[test]
fn named_and_inherent_proto_forms_remain_distinct() {
    let source = "proto Printable : Buffer { fun render(self) { return; } }
                  proto Buffer { fun clear(self: ptr<Buffer>) {} }";
    let nodes = parse(source);
    assert_eq!(nodes.len(), 2);
    let ASTNode::ProtoImpl(named) = nodes[0].unspanned() else { panic!("named proto") };
    assert_eq!(named.name.as_deref(), Some("Printable"));
    assert_eq!(named.target, "Buffer");
    assert_eq!(named.visibility, Visibility::Private);
    assert_eq!(named.methods.len(), 1);
    assert_eq!(named.methods[0].parameters[0].name, "self");
    assert_eq!(named.methods[0].parameters[0].param_type, WaveType::Struct("Buffer".into()));
    assert!(!named.methods[0].body.is_empty());

    let ASTNode::ProtoImpl(inherent) = nodes[1].unspanned() else { panic!("inherent proto") };
    assert_eq!(inherent.name, None);
    assert_eq!(inherent.target, "Buffer");
    assert_eq!(
        inherent.methods[0].parameters[0].param_type,
        WaveType::Pointer(Box::new(WaveType::Struct("Buffer".into())))
    );
    assert!(nodes[0].clone().span().is_some());
}

#[test]
fn public_named_contract_preserves_target_generic_arguments_and_visibility() {
    let nodes = parse(
        "pub proto Printable: Buffer<i32> {
        fun render(self) {}
        fun copy(self: ptr<Buffer<i32>>) {}
    }",
    );
    let ASTNode::ProtoImpl(contract) = nodes[0].unspanned() else { panic!("proto") };
    assert_eq!(contract.name.as_deref(), Some("Printable"));
    assert_eq!(contract.target, "Buffer<i32>");
    assert_eq!(contract.visibility, Visibility::Public);
    assert_eq!(contract.methods.len(), 2);
    assert_eq!(
        contract.methods[0].parameters[0].param_type,
        WaveType::Struct("Buffer<i32>".into())
    );
    let cloned = nodes[0].clone();
    let ASTNode::ProtoImpl(copy) = cloned.unspanned() else { panic!("clone") };
    assert_eq!(copy.name, contract.name);
    assert_eq!(copy.visibility, Visibility::Public);
}

#[test]
fn malformed_named_proto_syntax_has_located_diagnostics() {
    for (source, expected) in [
        ("proto : Buffer {}", "identifier"),
        ("proto Printable Buffer {}", "'{' or ':'"),
        ("proto Printable: {}", "type"),
        ("proto Printable: Buffer", "'{'"),
        ("proto Printable: Buffer {", "'}'"),
        ("proto Printable: Buffer { fun render(self) }", "function"),
        ("pub proto Buffer {}", "only named proto"),
    ] {
        failure(source, expected);
    }
}

#[test]
fn incomplete_inherent_proto_preserves_the_existing_diagnostic() {
    failure("proto Buffer {", "method declaration or '}'");
}

#[test]
fn qualified_contracts_keep_target_and_each_segment_location() {
    let source = "pub proto graphics :: render\n :: Renderer : Local<i32> { fun draw(r: ptr<Local<i32>>) {} }";
    let nodes = parse(source);
    let cloned = nodes[0].clone();
    for node in [&nodes[0], &cloned] {
        let ASTNode::ProtoImpl(contract) = node.unspanned() else { panic!("named proto") };
        assert_eq!(contract.name.as_deref(), Some("graphics::render::Renderer"));
        assert_eq!(contract.target, "Local<i32>");
        assert_eq!(contract.visibility, Visibility::Public);
        let segments: Vec<_> = contract
            .contract_segment_spans
            .iter()
            .map(|span| {
                let span = span.as_ref().unwrap();
                &source[span.start..span.end]
            })
            .collect();
        assert_eq!(segments, ["graphics", "render", "Renderer"]);
    }
    for (source, offending) in [
        ("proto gfx:: : Local {}", ": "),
        ("proto gfx::123 : Local {}", "123"),
        ("proto gfx::::Renderer : Local {}", "::Renderer"),
        ("proto gfx::Renderer {}", "{"),
    ] {
        let tokens = Lexer::new_with_file(source, "proto.wave").tokenize().unwrap();
        let error = parse_syntax_with_spans(&tokens).unwrap_err();
        let span = error.span().unwrap();
        assert_eq!(span.start, source.rfind(offending).unwrap(), "{source}: {error:?}");
    }
}

#[test]
fn member_modifiers_keep_their_own_spans_at_both_method_sites() {
    let methods = "pub fun first(s: Item) {} priv fun second(s: Item) {}
                   protected async fun third(s: Item) {} fun protected(s: Item) {}";
    let source = format!(
        "pub struct Item {{
        priv : i32; pub id: i32; priv flags: i32; protected enabled: bool; protected\n: bool;
        {methods}
    }} proto Item {{ {methods} }}"
    );
    let nodes = parse(&source);
    let cloned = nodes.clone();
    for tree in [&nodes, &cloned] {
        let ASTNode::Struct(item) = tree[0].unspanned() else { panic!("struct") };
        let ASTNode::ProtoImpl(proto) = tree[1].unspanned() else { panic!("inherent proto") };
        assert!(proto.contract_segment_spans.is_empty());
        assert_eq!(item.visibility, Visibility::Public);
        assert_eq!(
            item.fields.iter().map(|(name, _)| name.as_str()).collect::<Vec<_>>(),
            ["priv", "id", "flags", "enabled", "protected"]
        );
        let fields: Vec<_> = item
            .field_access
            .iter()
            .map(|(index, access)| {
                let span = access.span.as_ref().unwrap();
                assert_eq!(&source[span.start..span.end], access.kind.spelling());
                let field_span = item.field_spans[*index].as_ref().unwrap();
                assert!(span.end <= field_span.start);
                (*index, access.kind.spelling())
            })
            .collect();
        assert_eq!(fields, [(1, "pub"), (2, "priv"), (3, "protected")]);
        for (methods, offset) in
            [(&item.methods, 0), (&proto.methods, source.find("proto Item").unwrap())]
        {
            assert_eq!(methods.len(), 4);
            for (method, word) in methods.iter().zip(["pub", "priv", "protected"]) {
                let access = method.member_access.as_ref().unwrap();
                let span = access.span.as_ref().unwrap();
                assert_eq!(access.kind.spelling(), word);
                assert_eq!(&source[span.start..span.end], word);
                assert!(span.start >= offset);
            }
            assert!(methods[2].is_async);
            assert_eq!(methods[3].name, "protected");
            assert!(methods[3].member_access.is_none());
        }
    }
}
