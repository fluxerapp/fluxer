// SPDX-License-Identifier: AGPL-3.0-or-later

use fluxer_markdown_parser::refs::{ContentRefs, collect_refs};
use fluxer_markdown_parser::{
    EmojiContext, MarkdownParser, ParserFlags, SpanUnits, analyze_markdown,
};
use std::collections::HashSet;

#[derive(Clone, Debug, Default, Eq, PartialEq, serde::Serialize, serde::Deserialize)]
pub struct MessageMentions {
    pub users: HashSet<i64>,
    pub roles: HashSet<i64>,
    pub channels: HashSet<i64>,
    #[serde(default)]
    pub everyone: bool,
    #[serde(default)]
    pub here: bool,
}

impl MessageMentions {
    pub fn is_empty(&self) -> bool {
        self.users.is_empty()
            && self.roles.is_empty()
            && self.channels.is_empty()
            && !self.everyone
            && !self.here
    }

    pub fn from_refs(refs: &ContentRefs) -> Self {
        Self {
            users: parse_ids(&refs.mentions.users),
            roles: parse_ids(&refs.mentions.roles),
            channels: parse_ids(&refs.mentions.channels),
            everyone: refs.mentions.everyone,
            here: refs.mentions.here,
        }
    }
}

pub fn extract_mentions_from_markdown(input: Option<&str>) -> MessageMentions {
    let Some(input) = input else {
        return MessageMentions::default();
    };
    if input.is_empty() || !may_contain_mention(input) {
        return MessageMentions::default();
    }
    let mut parser = MarkdownParser::new(ParserFlags::ALL, EmojiContext::default());
    let Ok(nodes) = parser.parse(input) else {
        return MessageMentions::default();
    };
    MessageMentions::from_refs(&collect_refs(&nodes))
}

pub fn analyze_content(input: &str, flags: u32, spans: bool, link_bases: &[String]) -> ContentRefs {
    let units = spans.then_some(SpanUnits::Utf16);
    let context = EmojiContext::with_link_bases(link_bases.iter().map(String::as_str));
    analyze_markdown(input, flags, context, units)
}

pub fn extend_mentions_from_markdown(input: Option<&str>, mentions: &mut MessageMentions) {
    let extracted = extract_mentions_from_markdown(input);
    mentions.users.extend(extracted.users);
    mentions.roles.extend(extracted.roles);
    mentions.channels.extend(extracted.channels);
    mentions.everyone = mentions.everyone || extracted.everyone;
    mentions.here = mentions.here || extracted.here;
}

fn may_contain_mention(input: &str) -> bool {
    let bytes = input.as_bytes();
    bytes.iter().enumerate().any(|(index, byte)| match byte {
        b'<' => matches!(bytes.get(index + 1), Some(b'@' | b'#')),
        b'@' => {
            let rest = &bytes[index..];
            rest.starts_with(b"@everyone") || rest.starts_with(b"@here")
        }
        _ => false,
    })
}

fn parse_ids(ids: &[String]) -> HashSet<i64> {
    ids.iter()
        .filter_map(|id| id.parse::<i64>().ok())
        .filter(|id| *id != 0)
        .collect()
}
