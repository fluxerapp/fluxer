// SPDX-License-Identifier: AGPL-3.0-or-later

use serde::{Deserialize, Serialize};

use crate::ast::{EmojiKind, ListItem, MentionKind, Node, SourceSpan, TimestampStyle};
use crate::emoji::EmojiContext;
use crate::links;
use crate::parser::{MarkdownParser, SpanUnits};
use crate::scan::Lookahead;
use crate::text::{byte_at, is_escapable_character};

pub type Span = Option<[usize; 2]>;

#[derive(Clone, Debug, Default, PartialEq, Serialize, Deserialize)]
pub struct ContentRefs {
    pub mentions: MentionRefs,
    pub mention_tokens: Vec<MentionRef>,
    pub links: Vec<LinkRef>,
    pub custom_emoji: Vec<CustomEmojiRef>,
    pub standard_emoji: Vec<StandardEmojiRef>,
    pub timestamps: Vec<TimestampRef>,
}

#[derive(Clone, Debug, Default, PartialEq, Serialize, Deserialize)]
pub struct MentionRefs {
    pub users: Vec<String>,
    pub roles: Vec<String>,
    pub channels: Vec<String>,
    pub everyone: bool,
    pub here: bool,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize, Deserialize)]
pub enum MentionRefKind {
    User,
    Role,
    Channel,
    Everyone,
    Here,
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct MentionRef {
    pub kind: MentionRefKind,
    pub id: Option<String>,
    pub in_spoiler: bool,
    pub span: Span,
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct LinkRef {
    pub url: String,
    pub raw_url: String,
    pub source: String,
    pub text_plain: Option<String>,
    pub escaped: bool,
    pub in_spoiler: bool,
    pub span: Span,
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct CustomEmojiRef {
    pub name: String,
    pub id: String,
    pub animated: bool,
    pub in_spoiler: bool,
    pub span: Span,
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct StandardEmojiRef {
    pub name: String,
    pub surrogate: String,
    pub span: Span,
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
pub struct TimestampRef {
    pub timestamp: u64,
    pub style: TimestampStyle,
    pub span: Span,
}

pub fn analyze_markdown(
    input: &str,
    flags: u32,
    emoji_context: EmojiContext,
    spans: Option<SpanUnits>,
) -> ContentRefs {
    if input.is_empty() {
        return ContentRefs::default();
    }
    let mut parser = MarkdownParser::new(flags, emoji_context);
    let parsed = match spans {
        Some(units) => parser.parse_with_spans_in(input, units),
        None => parser.parse(input),
    };
    let Ok(nodes) = parsed else {
        return ContentRefs::default();
    };
    collect_refs(&nodes)
}

pub fn collect_refs(nodes: &[Node]) -> ContentRefs {
    let mut refs = ContentRefs::default();
    for node in nodes {
        collect_node(node, false, &mut refs);
    }
    refs
}

fn outer(span: Option<SourceSpan>) -> Span {
    span.map(|span| [span.start, span.end])
}

fn collect_node(node: &Node, in_spoiler: bool, refs: &mut ContentRefs) {
    match node {
        Node::Mention { kind, span } => collect_mention(kind, outer(*span), in_spoiler, refs),
        Node::Emoji { kind, span } => match kind {
            EmojiKind::Custom { name, id, animated } => refs.custom_emoji.push(CustomEmojiRef {
                name: name.clone(),
                id: id.clone(),
                animated: *animated,
                in_spoiler,
                span: outer(*span),
            }),
            EmojiKind::Standard { raw, name, .. } => refs.standard_emoji.push(StandardEmojiRef {
                name: name.clone(),
                surrogate: raw.clone(),
                span: outer(*span),
            }),
        },
        Node::Timestamp {
            timestamp,
            style,
            span,
        } => refs.timestamps.push(TimestampRef {
            timestamp: *timestamp,
            style: *style,
            span: outer(*span),
        }),
        Node::Link {
            text,
            url,
            escaped,
            raw_url,
            source,
            span,
        } => {
            refs.links.push(LinkRef {
                url: url.clone(),
                raw_url: raw_url.clone(),
                source: source.clone(),
                text_plain: text.as_deref().map(link_text_content),
                escaped: *escaped,
                in_spoiler,
                span: outer(*span),
            });
            if let Some(text) = text {
                collect_node(text, in_spoiler, refs);
            }
        }
        Node::Spoiler { children, .. } => {
            for child in children {
                collect_node(child, true, refs);
            }
        }
        Node::List { items, .. } => {
            for ListItem { children, .. } in items {
                for child in children {
                    collect_node(child, in_spoiler, refs);
                }
            }
        }
        Node::Table { header, rows, .. } => {
            collect_node(header, in_spoiler, refs);
            for row in rows {
                collect_node(row, in_spoiler, refs);
            }
        }
        _ => {
            for child in node.children().unwrap_or_default() {
                collect_node(child, in_spoiler, refs);
            }
        }
    }
}

fn link_text_content(node: &Node) -> String {
    match node {
        Node::Text { content } => content.clone(),
        _ => node
            .children()
            .unwrap_or_default()
            .iter()
            .map(link_text_content)
            .collect(),
    }
}

fn collect_mention(kind: &MentionKind, span: Span, in_spoiler: bool, refs: &mut ContentRefs) {
    let (kind, id) = match kind {
        MentionKind::User { id } => {
            push_unique(&mut refs.mentions.users, id);
            (MentionRefKind::User, Some(id.clone()))
        }
        MentionKind::Role { id } => {
            push_unique(&mut refs.mentions.roles, id);
            (MentionRefKind::Role, Some(id.clone()))
        }
        MentionKind::Channel { id } => {
            push_unique(&mut refs.mentions.channels, id);
            (MentionRefKind::Channel, Some(id.clone()))
        }
        MentionKind::Everyone => {
            refs.mentions.everyone = true;
            (MentionRefKind::Everyone, None)
        }
        MentionKind::Here => {
            refs.mentions.here = true;
            (MentionRefKind::Here, None)
        }
        MentionKind::Command { .. } | MentionKind::GuildNavigation { .. } => return,
    };
    refs.mention_tokens.push(MentionRef {
        kind,
        id,
        in_spoiler,
        span,
    });
}

fn push_unique(target: &mut Vec<String>, id: &str) {
    if !target.iter().any(|existing| existing == id) {
        target.push(id.to_owned());
    }
}

pub fn parse_single_token(input: &str, flags: u32) -> Option<Node> {
    let trimmed = input.trim();
    if trimmed.is_empty() {
        return None;
    }
    let mut parser = MarkdownParser::new(flags, EmojiContext::default());
    let mut nodes = parser.parse_with_spans(trimmed).ok()?;
    if nodes.len() != 1 {
        return None;
    }
    let node = nodes.pop()?;
    let covers_input = node
        .span()
        .is_some_and(|span| span.start == 0 && span.end == trimmed.encode_utf16().count());
    let is_token = matches!(
        node,
        Node::Mention { .. } | Node::Emoji { .. } | Node::Timestamp { .. }
    );
    (is_token && covers_input).then_some(node)
}

pub fn escape_markdown(text: &str) -> String {
    let mut out = String::with_capacity(text.len() + text.len() / 4);
    let mut scan = Lookahead::new(text);
    let mut position = 0usize;
    let mut after_url = false;
    while position < text.len() {
        let rest = &text[position..];
        if links::starts_with_url(rest)
            && let Some(result) = links::parse_url_segment(&mut scan, position, u32::MAX)
        {
            out.push_str(&rest[..result.advance]);
            position += result.advance;
            after_url = true;
            continue;
        }
        let byte = byte_at(text, position);
        let keeps_url_punctuation = after_url && matches!(byte, b':' | b']');
        after_url = false;
        if byte.is_ascii() {
            let escapes_character = is_escapable_character(byte)
                && !keeps_url_punctuation
                && !(byte == b'_' && position > 0 && byte_at(text, position - 1) == 0xaf);
            if escapes_character || (byte == b'.' && is_ordered_list_marker_dot(text, position)) {
                out.push('\\');
            }
            out.push(char::from(byte));
            position += 1;
            continue;
        }
        let len = rest.chars().next().map_or(1, char::len_utf8);
        out.push_str(&rest[..len]);
        position += len;
    }
    out
}

fn is_ordered_list_marker_dot(text: &str, dot: usize) -> bool {
    if byte_at(text, dot + 1) != b' ' {
        return false;
    }
    let bytes = text.as_bytes();
    let mut digit_start = dot;
    while digit_start > 0 && bytes[digit_start - 1].is_ascii_digit() {
        digit_start -= 1;
    }
    if digit_start == dot {
        return false;
    }
    let mut line_start = digit_start;
    while line_start > 0 && bytes[line_start - 1] == b' ' {
        line_start -= 1;
    }
    if line_start > 0 && bytes[line_start - 1] != b'\n' {
        return false;
    }
    let indent = digit_start - line_start;
    indent == 0 || indent >= 2
}
