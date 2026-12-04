// This file is part of the Wave language project.
// Copyright (c) 2024–2026 Wave Foundation
// Copyright (c) 2024–2026 LunaStev and contributors
//
// This Source Code Form is subject to the terms of the
// Mozilla Public License, v. 2.0.
// If a copy of the MPL was not distributed with this file,
// You can obtain one at https://mozilla.org/MPL/2.0/.
//
// SPDX-License-Identifier: MPL-2.0
// AI TRAINING NOTICE: Prohibited without prior written permission. No use for machine learning or generative AI training, fine-tuning, distillation, embedding, or dataset creation.

//! Parsers for top-level imports, proto implementations, and structures.
//!
//! These item parsers consume their complete declaration, including the closing
//! delimiter or semicolon. Method bodies reuse the function parser so parameter,
//! generic, and return-type grammar stays consistent across item kinds.

use crate::ast::{
    ASTNode, FunctionNode, ImportNode, MemberAccess, MemberAccessKind, ProtoImplNode,
    StatementNode, StructNode, Visibility, WaveType,
};
use crate::parser::functions::{
    parse_function, parse_function_with_receiver, parse_generic_param_names,
};
use crate::parser::ParseError;
use lexer::token::TokenType;
use lexer::Token;
use std::iter::Peekable;
use std::slice::Iter;

fn skip_ws(tokens: &mut Peekable<Iter<Token>>) {
    while let Some(t) = tokens.peek() {
        match t.token_type {
            TokenType::Whitespace | TokenType::Newline => {
                tokens.next();
            },
            _ => break,
        }
    }
}

pub fn parse_import(tokens: &mut Peekable<Iter<Token>>) -> Result<ASTNode, ParseError> {
    let anchor = tokens.peek().copied();
    let context = "import declaration";
    crate::expr::expect_token(tokens, anchor, TokenType::Lparen, "'('", context)?;
    skip_ws(tokens);
    let path_token = tokens.peek().copied();
    let Some(Token { token_type: TokenType::String(bytes), .. }) = path_token else {
        return Err(ParseError::expected_at(path_token, anchor, "string literal", context));
    };
    let import_path = String::from_utf8(bytes.clone()).map_err(|_| {
        ParseError::syntax_at(path_token, "import path must be valid UTF-8").with_context(context)
    })?;
    tokens.next();
    skip_ws(tokens);
    let alias = if tokens.peek().is_some_and(|t| t.token_type == TokenType::As) {
        tokens.next();
        Some(crate::expr::identifier(tokens, anchor, "import alias")?)
    } else {
        None
    };
    crate::expr::expect_token(tokens, anchor, TokenType::Rparen, "')'", context)?;
    skip_ws(tokens);
    let mut selections = Vec::new();
    if tokens.peek().is_some_and(|t| t.token_type == TokenType::DoubleColon) {
        if alias.is_some() {
            return Err(ParseError::syntax_at(
                tokens.peek().copied(),
                "import aliases cannot be combined with selective imports",
            )
            .with_context(context));
        }
        tokens.next();
        crate::expr::expect_token(tokens, anchor, TokenType::Lbrace, "'{'", "selective import")?;
        loop {
            selections.push(crate::expr::identifier(tokens, anchor, "selective import")?);
            skip_ws(tokens);
            if tokens.peek().is_some_and(|t| t.token_type == TokenType::Comma) {
                tokens.next();
                skip_ws(tokens);
                if !tokens.peek().is_some_and(|t| t.token_type == TokenType::Rbrace) {
                    continue;
                }
            }
            crate::expr::expect_token(
                tokens,
                anchor,
                TokenType::Rbrace,
                "',' or '}'",
                "selective import",
            )?;
            break;
        }
    }
    crate::expr::expect_token(tokens, anchor, TokenType::SemiColon, "';'", context)?;
    Ok(ASTNode::Statement(StatementNode::Import(ImportNode {
        path: import_path,
        alias,
        selections,
        visibility: Visibility::Private,
    })))
}

fn parse_member_access(tokens: &mut Peekable<Iter<Token>>) -> Option<MemberAccess> {
    let token = tokens.peek().copied()?;
    let kind = match &token.token_type {
        TokenType::Pub => MemberAccessKind::Public,
        TokenType::Identifier(word) if word == "priv" => MemberAccessKind::Private,
        TokenType::Identifier(word) if word == "protected" => MemberAccessKind::Protected,
        _ => return None,
    };
    let mut after = tokens.clone();
    after.next();
    skip_ws(&mut after);
    // A contextual word followed by a colon is the field name itself.
    if after.peek().is_some_and(|token| token.token_type == TokenType::Colon) {
        return None;
    }
    *tokens = after;
    Some(MemberAccess { kind, span: token.span.clone() })
}

fn parse_method(
    tokens: &mut Peekable<Iter<Token>>,
    receiver: Option<WaveType>,
    access: Option<MemberAccess>,
) -> Result<FunctionNode, ParseError> {
    let parsed = match receiver {
        Some(ty) => parse_function_with_receiver(tokens, ty)?,
        None => parse_function(tokens)?,
    };
    let ASTNode::Function(mut method) = parsed else {
        unreachable!("function parser returns a function node");
    };
    method.return_type.get_or_insert(WaveType::Void);
    method.member_access = access.map(Box::new);
    Ok(method)
}

pub fn parse_proto(tokens: &mut Peekable<Iter<Token>>) -> Result<ASTNode, ParseError> {
    let anchor = tokens.peek().copied();
    let context = "proto declaration";
    skip_ws(tokens);
    let first_token = tokens.peek().copied();
    let mut first = crate::expr::identifier(tokens, anchor, "proto name")?;
    skip_ws(tokens);

    let mut contract_segment_spans = Vec::new();
    let (name, target) = if tokens
        .peek()
        .is_some_and(|t| matches!(t.token_type, TokenType::Colon | TokenType::DoubleColon))
    {
        contract_segment_spans.push(first_token.and_then(|t| t.span.clone()));
        while tokens.peek().is_some_and(|t| t.token_type == TokenType::DoubleColon) {
            let separator = tokens.next();
            skip_ws(tokens);
            let segment_token = tokens.peek().copied();
            let segment = crate::expr::identifier(tokens, separator, "proto contract path")?;
            first.push_str("::");
            first.push_str(&segment);
            contract_segment_spans.push(segment_token.and_then(|t| t.span.clone()));
            skip_ws(tokens);
        }
        crate::expr::expect_token(tokens, anchor, TokenType::Colon, "':'", context)?;
        skip_ws(tokens);
        let target_anchor = tokens.peek().copied();
        let target_type = crate::types::parse_type_checked(tokens, "proto target type")?;
        let WaveType::Struct(target) = target_type else {
            return Err(ParseError::expected_at(
                target_anchor,
                anchor,
                "named target type",
                "proto target type",
            ));
        };
        (Some(first), target)
    } else {
        (None, first)
    };
    skip_ws(tokens);
    let opener = if name.is_some() { "'{'" } else { "'{' or ':'" };
    crate::expr::expect_token(tokens, anchor, TokenType::Lbrace, opener, context)?;
    let mut methods = Vec::new();
    loop {
        skip_ws(tokens);
        let access = parse_member_access(tokens);
        match tokens.peek().map(|token| &token.token_type) {
            Some(TokenType::Rbrace) if access.is_none() => {
                tokens.next();
                break;
            },
            Some(TokenType::Fun | TokenType::Async) => {
                let receiver = name.as_ref().map(|_| WaveType::Struct(target.clone()));
                methods.push(parse_method(tokens, receiver, access)?);
            },
            None | Some(TokenType::Eof) if name.is_some() => {
                return Err(ParseError::expected_at(
                    tokens.peek().copied(),
                    anchor,
                    "'}'",
                    context,
                ));
            },
            _ => {
                return Err(ParseError::expected_at(
                    tokens.peek().copied(),
                    anchor,
                    "method declaration or '}'",
                    context,
                ));
            },
        }
    }
    Ok(ASTNode::ProtoImpl(ProtoImplNode {
        name,
        contract_segment_spans,
        target,
        methods,
        visibility: Visibility::Private,
    }))
}

pub fn parse_struct(tokens: &mut Peekable<Iter<Token>>) -> Result<ASTNode, ParseError> {
    let anchor = tokens.peek().copied();
    let name = crate::expr::identifier(tokens, anchor, "struct name")?;
    let generic_params = parse_generic_param_names(tokens)?;
    crate::expr::expect_token(tokens, anchor, TokenType::Lbrace, "'{'", "struct declaration")?;
    let mut fields = Vec::new();
    let mut field_spans = Vec::new();
    let mut field_access = Vec::new();
    let mut methods = Vec::new();
    loop {
        skip_ws(tokens);
        let access = parse_member_access(tokens);
        match tokens.peek().map(|t| &t.token_type) {
            Some(TokenType::Rbrace) if access.is_none() => {
                tokens.next();
                break;
            },
            Some(TokenType::Fun | TokenType::Async) => {
                methods.push(parse_method(tokens, None, access)?);
            },
            Some(_) => {
                let before = tokens.clone();
                let field_name = crate::expr::identifier(tokens, anchor, "struct field name")?;
                crate::expr::expect_token(tokens, anchor, TokenType::Colon, "':'", "struct field")?;
                skip_ws(tokens);
                let ty = crate::types::parse_type_checked(tokens, "struct field type")?;
                crate::expr::expect_token(
                    tokens,
                    anchor,
                    TokenType::SemiColon,
                    "';'",
                    "struct field",
                )?;
                field_spans.push(lexer::consumed_span(before, tokens));
                if let Some(access) = access {
                    field_access.push((fields.len(), access));
                }
                fields.push((field_name, ty));
            },
            None => return Err(ParseError::expected_at(None, anchor, "'}'", "struct declaration")),
        }
    }
    Ok(ASTNode::Struct(StructNode {
        name,
        generic_params,
        fields,
        field_spans,
        field_access,
        methods,
        visibility: Visibility::Private,
    }))
}
