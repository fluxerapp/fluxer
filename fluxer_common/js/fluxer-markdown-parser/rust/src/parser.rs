// SPDX-License-Identifier: AGPL-3.0-or-later

use std::fmt;
use std::sync::Arc;

use crate::ast::{ListItem, Node, SourceSpan};
use crate::block::ClosingFenceLines;
use crate::constants::MAX_AST_NODES;
use crate::emoji::EmojiContext;
use crate::normalize::{
    apply_text_presentation_node, combine_adjacent_text, compact_empty_text_nodes,
    flatten_top_level_formatting, normalize_nodes,
};
use crate::outer::OuterSpan;
use crate::text::{self, Line, trim, trim_start};

#[derive(Debug)]
pub enum ParseError {
    Serialize(serde_json::Error),
}

impl fmt::Display for ParseError {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Serialize(error) => write!(formatter, "{error}"),
        }
    }
}

impl std::error::Error for ParseError {}

impl From<serde_json::Error> for ParseError {
    fn from(value: serde_json::Error) -> Self {
        Self::Serialize(value)
    }
}

#[derive(Clone, Debug)]
pub struct MarkdownParser {
    flags: u32,
    emoji_context: Arc<EmojiContext>,
    pub(crate) node_count: usize,
    span_source: Option<Arc<str>>,
    segments: Vec<(usize, usize)>,
}

impl MarkdownParser {
    pub fn new(flags: u32, emoji_context: EmojiContext) -> Self {
        Self {
            flags,
            emoji_context: Arc::new(emoji_context),
            node_count: 0,
            span_source: None,
            segments: Vec::new(),
        }
    }

    pub fn flags(&self) -> u32 {
        self.flags
    }

    pub fn emoji_context(&self) -> &EmojiContext {
        &self.emoji_context
    }

    pub(crate) fn shared_emoji_context(&self) -> Arc<EmojiContext> {
        Arc::clone(&self.emoji_context)
    }

    pub fn parse(&mut self, input: &str) -> Result<Vec<Node>, ParseError> {
        if !input.contains("\r\n") {
            return self.parse_lines(text::split_lines(input));
        }
        let removed: Vec<usize> = input.match_indices("\r\n").map(|(at, _)| at).collect();
        let original = Arc::clone(&self.emoji_context);
        self.emoji_context = Arc::new(original.without_bytes_at(&removed));
        let result = self.parse_lines(text::split_lines(&input.replace("\r\n", "\n")));
        self.emoji_context = original;
        result
    }

    pub(crate) fn parse_lines(&mut self, lines: Vec<Line>) -> Result<Vec<Node>, ParseError> {
        RuntimeState {
            parser: self,
            lines,
            current_line: 0,
            fences: ClosingFenceLines::default(),
        }
        .parse()
    }

    pub(crate) fn child_with_flags(&self, flags: u32) -> Self {
        Self {
            flags,
            emoji_context: Arc::clone(&self.emoji_context),
            node_count: 0,
            span_source: self.span_source.clone(),
            segments: Vec::new(),
        }
    }

    pub fn parse_with_spans(&mut self, input: &str) -> Result<Vec<Node>, ParseError> {
        self.parse_with_spans_in(input, SpanUnits::Utf16)
    }

    pub fn parse_with_spans_in(
        &mut self,
        input: &str,
        units: SpanUnits,
    ) -> Result<Vec<Node>, ParseError> {
        self.span_source = Some(Arc::from(input.replace("\r\n", "\n")));
        let result = self.parse(input);
        self.span_source = None;
        let mut nodes = result?;
        let map = OffsetMap::new(input, units);
        for node in &mut nodes {
            map.convert(node);
        }
        Ok(nodes)
    }

    pub(crate) fn tracks_spans(&self) -> bool {
        self.span_source.is_some()
    }

    pub(crate) fn replace_segments(
        &mut self,
        segments: Vec<(usize, usize)>,
    ) -> Vec<(usize, usize)> {
        std::mem::replace(&mut self.segments, segments)
    }

    fn map_virtual(&self, position: usize) -> usize {
        let index = self
            .segments
            .partition_point(|(start, _)| *start <= position);
        match index
            .checked_sub(1)
            .and_then(|index| self.segments.get(index))
        {
            Some((virtual_start, source_start)) => source_start + (position - virtual_start),
            None => position,
        }
    }

    pub(crate) fn mark_inline(
        &self,
        node: &mut Node,
        text: &str,
        base_offset: usize,
        range: [usize; 4],
    ) {
        let Some(source) = self.span_source.as_deref() else {
            return;
        };
        let Some(slot) = node.span_mut() else {
            return;
        };
        if slot.is_some() {
            return;
        }
        let [start, inner_start, inner_end, end] = range;
        let mapped = range.map(|position| self.map_virtual(base_offset + position));
        let whole = inner_start == start && inner_end == end;
        let matches = |from: usize, to: usize, text_from: usize, text_to: usize| {
            matches!(
                (source.get(from..to), text.get(text_from..text_to)),
                (Some(left), Some(right)) if left == right
            )
        };
        let valid = mapped[0] <= mapped[1]
            && mapped[1] <= mapped[2]
            && mapped[2] <= mapped[3]
            && matches(mapped[0], mapped[1], start, inner_start)
            && matches(mapped[2], mapped[3], inner_end, end)
            && (!whole || matches(mapped[0], mapped[3], start, end));
        if valid {
            *slot = Some(SourceSpan {
                start: mapped[0],
                inner_start: mapped[1],
                inner_end: mapped[2],
                end: mapped[3],
            });
        }
    }

    pub(crate) fn mark_block(&self, node: &mut Node, range: [usize; 4], open: &str, close: &str) {
        let Some(source) = self.span_source.as_deref() else {
            return;
        };
        let Some(slot) = node.span_mut() else {
            return;
        };
        let [start, inner_start, inner_end, end] = range;
        let valid = start <= inner_start
            && inner_start <= inner_end
            && inner_end <= end
            && source.get(start..end).is_some()
            && source
                .get(start..inner_start)
                .is_some_and(|marker| marker.starts_with(open))
            && source
                .get(inner_end..end)
                .is_some_and(|marker| marker.ends_with(close));
        if valid {
            *slot = Some(SourceSpan {
                start,
                end,
                inner_start,
                inner_end,
            });
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum SpanUnits {
    Utf8,
    Utf16,
}

struct OffsetMap {
    units: Vec<usize>,
}

impl OffsetMap {
    fn new(input: &str, span_units: SpanUnits) -> Self {
        let mut units = Vec::with_capacity(input.len() + 1);
        let mut count = 0usize;
        let mut chars = input.chars().peekable();
        while let Some(ch) = chars.next() {
            if ch == '\r' && chars.peek() == Some(&'\n') {
                chars.next();
                units.push(count);
                count += 2;
                continue;
            }
            units.extend(std::iter::repeat_n(count, ch.len_utf8()));
            count += match span_units {
                SpanUnits::Utf8 => ch.len_utf8(),
                SpanUnits::Utf16 => ch.len_utf16(),
            };
        }
        units.push(count);
        Self { units }
    }

    fn unit(&self, offset: usize) -> Option<usize> {
        self.units.get(offset).copied()
    }

    fn convert(&self, node: &mut Node) {
        if let Some(slot) = node.span_mut() {
            *slot = slot.and_then(|span| {
                Some(SourceSpan {
                    start: self.unit(span.start)?,
                    end: self.unit(span.end)?,
                    inner_start: self.unit(span.inner_start)?,
                    inner_end: self.unit(span.inner_end)?,
                })
            });
        }
        match node {
            Node::Link {
                text: Some(text), ..
            } => self.convert(text),
            Node::List { items, .. } => {
                for ListItem { children, .. } in items {
                    for child in children {
                        self.convert(child);
                    }
                }
            }
            Node::Table { header, rows, .. } => {
                self.convert(header);
                for row in rows {
                    self.convert(row);
                }
            }
            Node::TableRow { cells } => {
                for cell in cells {
                    self.convert(cell);
                }
            }
            Node::Blockquote { children, .. }
            | Node::Strong { children, .. }
            | Node::Emphasis { children, .. }
            | Node::Underline { children, .. }
            | Node::Strikethrough { children, .. }
            | Node::Spoiler { children, .. }
            | Node::Heading { children, .. }
            | Node::Subtext { children }
            | Node::Sequence { children }
            | Node::TableCell { children }
            | Node::Alert { children, .. } => {
                for child in children {
                    self.convert(child);
                }
            }
            _ => {}
        }
    }
}

pub(crate) struct RuntimeState<'a> {
    pub(crate) parser: &'a mut MarkdownParser,
    pub(crate) lines: Vec<Line>,
    pub(crate) current_line: usize,
    pub(crate) fences: ClosingFenceLines,
}

impl RuntimeState<'_> {
    pub(crate) fn replace_line(&mut self, index: usize, text: String, offset: usize) {
        self.lines[index] = Line { text, offset };
        self.fences.line_replaced(index);
    }

    fn parse(&mut self) -> Result<Vec<Node>, ParseError> {
        let Some(span) = OuterSpan::find(&self.lines) else {
            return self.parse_blocks();
        };
        let stripped = span.strip(&self.lines);
        let node_count = self.parser.node_count;
        let nodes = self.parse_blocks()?;
        if !span.left_open(&nodes) {
            return Ok(nodes);
        }
        self.parser.node_count = node_count;
        self.lines = stripped;
        self.current_line = 0;
        self.fences = ClosingFenceLines::default();
        let inner = self.parse_blocks()?;
        Ok(span.apply(inner, self.parser))
    }

    fn parse_blocks(&mut self) -> Result<Vec<Node>, ParseError> {
        let mut ast = Vec::new();
        if self.lines.is_empty() {
            return Ok(ast);
        }

        while self.current_line < self.lines.len() && self.parser.node_count <= MAX_AST_NODES {
            if trim(&self.lines[self.current_line].text).is_empty() {
                let blank_count = self.blank_lines_from(self.current_line);
                if !ast.is_empty() && self.current_line + blank_count < self.lines.len() {
                    let next_trimmed =
                        trim_start(&self.lines[self.current_line + blank_count].text);
                    let is_next_heading = crate::block::heading_content(next_trimmed).is_some();
                    let is_prev_heading = matches!(ast.last(), Some(Node::Heading { .. }));
                    if !is_next_heading && !is_prev_heading {
                        ast.push(Node::Text {
                            content: "\n".repeat(blank_count),
                        });
                        self.parser.node_count += 1;
                    }
                }
                self.current_line += blank_count;
                continue;
            }
            let block = crate::block::parse_block(self)?;
            if let Some(node) = block.node {
                ast.push(node);
                if let Some(extra_nodes) = block.extra_nodes {
                    ast.extend(extra_nodes);
                }
                self.current_line = block.new_line_index;
                self.parser.node_count = block.new_node_count;
                continue;
            }
            self.parse_inline_line(&mut ast)?;
            self.current_line += 1;
        }
        for node in &mut ast {
            apply_text_presentation_node(node);
        }
        if ast.len() > 1 {
            normalize_nodes(&mut ast, false);
            flatten_top_level_formatting(&mut ast);
            combine_adjacent_text(&mut ast, false);
        }
        compact_empty_text_nodes(&mut ast);
        Ok(ast)
    }

    fn parse_inline_line(&mut self, ast: &mut Vec<Node>) -> Result<(), ParseError> {
        let mut text = self.lines[self.current_line].text.clone();
        let base_offset = self.lines[self.current_line].offset;
        let mut removed = Vec::new();
        let mut segments = vec![(base_offset, base_offset)];
        let mut consumed = 1usize;
        while self.current_line + consumed < self.lines.len() {
            let index = self.current_line + consumed;
            let blank_count = self.blank_lines_from(index);
            if blank_count > 0 {
                if index + blank_count >= self.lines.len()
                    || self.breaks_paragraph(index + blank_count)
                {
                    break;
                }
                for line in &self.lines[index..index + blank_count] {
                    removed.extend(line.offset..line.offset + line.text.len());
                    segments.push((base_offset + text.len(), line.offset + line.text.len()));
                    text.push('\n');
                }
                consumed += blank_count;
                continue;
            }
            if self.breaks_paragraph(index) {
                break;
            }
            text.push('\n');
            segments.push((base_offset + text.len(), self.lines[index].offset));
            text.push_str(&self.lines[index].text);
            consumed += 1;
        }
        if self.current_line + consumed < self.lines.len() {
            let next_line = &self.lines[self.current_line + consumed].text;
            let trimmed_next = trim_start(next_line);
            let next_is_heading = crate::block::is_heading_start(trimmed_next, self.parser.flags());
            let next_is_blockquote =
                crate::block::is_blockquote_start(trimmed_next, self.parser.flags());
            if trimmed_next.is_empty() || (!next_is_heading && !next_is_blockquote) {
                text.push('\n');
            }
        }
        let original = Arc::clone(&self.parser.emoji_context);
        if !removed.is_empty() {
            self.parser.emoji_context = Arc::new(original.without_bytes_at(&removed));
        }
        let tracks_spans = self.parser.tracks_spans();
        let saved_segments = tracks_spans.then(|| self.parser.replace_segments(segments));
        let inline_nodes = crate::inline::parse_inline(self.parser, &text, base_offset);
        if let Some(saved_segments) = saved_segments {
            self.parser.replace_segments(saved_segments);
        }
        self.parser.emoji_context = original;
        for node in inline_nodes? {
            ast.push(node);
            self.parser.node_count += 1;
            if self.parser.node_count > MAX_AST_NODES {
                break;
            }
        }
        self.current_line += consumed - 1;
        Ok(())
    }

    fn blank_lines_from(&self, start: usize) -> usize {
        self.lines[start..]
            .iter()
            .take_while(|line| trim(&line.text).is_empty())
            .count()
    }

    fn breaks_paragraph(&mut self, index: usize) -> bool {
        let flags = self.parser.flags();
        crate::block::is_block_start(trim_start(&self.lines[index].text), flags)
            || crate::block::is_table_start(&self.lines, index, flags)
            || crate::block::opens_code_block_midline(&self.lines, index, flags, &mut self.fences)
    }
}
