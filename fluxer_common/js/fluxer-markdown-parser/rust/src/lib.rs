// SPDX-License-Identifier: AGPL-3.0-or-later

pub mod ast;
pub mod binary;
pub mod block;
pub mod constants;
pub mod emoji;
pub mod inline;
pub mod json;
pub mod links;
pub mod native;
pub mod normalize;
mod outer;
pub mod parser;
pub mod plaintext;
pub mod refs;
mod scan;
pub mod text;
pub mod wasm;

pub use ast::{Node, ParserFlags};
pub use emoji::EmojiContext;
pub use parser::{MarkdownParser, ParseError, SpanUnits};
pub use refs::{ContentRefs, analyze_markdown, escape_markdown, parse_single_token};

pub fn parse_markdown_json(
    input: &str,
    flags: u32,
    emoji_context: &str,
) -> Result<String, ParseError> {
    let context = EmojiContext::parse(emoji_context);
    let mut parser = MarkdownParser::new(flags, context);
    let nodes = parser.parse(input)?;
    Ok(json::write_ast_json(&nodes, input.len() * 8 + 64))
}

pub fn parse_markdown_json_with_spans(
    input: &str,
    flags: u32,
    emoji_context: &str,
) -> Result<String, ParseError> {
    let context = EmojiContext::parse(emoji_context);
    let mut parser = MarkdownParser::new(flags, context);
    let nodes = parser.parse_with_spans(input)?;
    Ok(json::write_ast_json_with_spans(
        &nodes,
        input.len() * 10 + 64,
    ))
}

pub fn analyze_markdown_json(
    input: &str,
    flags: u32,
    emoji_context: &str,
) -> Result<String, ParseError> {
    let refs = analyze_markdown(
        input,
        flags,
        EmojiContext::parse(emoji_context),
        Some(SpanUnits::Utf16),
    );
    Ok(serde_json::to_string(&refs)?)
}

pub fn parse_single_token_json(input: &str, flags: u32) -> String {
    let nodes: Vec<Node> = parse_single_token(input, flags).into_iter().collect();
    json::write_ast_json_with_spans(&nodes, 128)
}
