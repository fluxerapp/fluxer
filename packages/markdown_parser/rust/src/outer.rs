// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::ast::Node;
use crate::normalize::flatten_top_level_formatting;
use crate::parser::MarkdownParser;
use crate::text::{Line, is_whitespace, trim, trim_right, trim_start};

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum Wrap {
    Strong,
    Emphasis,
    Underline,
    Strikethrough,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum Layer {
    Spoiler,
    Format(Wrap),
}

#[derive(Clone, Debug)]
pub(crate) struct OuterSpan {
    marker: String,
    layers: Vec<Layer>,
    first: usize,
    last: usize,
    spoiler_range: Option<[usize; 4]>,
}

impl OuterSpan {
    pub(crate) fn find(lines: &[Line]) -> Option<Self> {
        let first = lines.iter().position(|line| !trim(&line.text).is_empty())?;
        let last = lines
            .iter()
            .rposition(|line| !trim(&line.text).is_empty())?;
        if first == last {
            return None;
        }
        let opening = trim_start(&lines[first].text);
        let marker_len = opening
            .bytes()
            .position(|byte| !matches!(byte, b'*' | b'_' | b'~' | b'|'))
            .unwrap_or(opening.len());
        let marker = &opening[..marker_len];
        let layers = layers_for(marker)?;
        if opening[marker_len..]
            .bytes()
            .next()
            .is_some_and(is_whitespace)
        {
            return None;
        }
        let closing_marker: String = marker.chars().rev().collect();
        let closing = trim_right(&lines[last].text);
        let before = closing.strip_suffix(closing_marker.as_str())?;
        if before
            .bytes()
            .last()
            .is_some_and(|byte| is_whitespace(byte) || byte == b'\\')
        {
            return None;
        }
        let opening_start = lines[first].offset + (lines[first].text.len() - opening.len());
        let closing_start = lines[last].offset + before.len();
        let spoiler_range = marker.find("||").map(|at| {
            let close_at = closing_start + marker.len() - at - 2;
            [
                opening_start + at,
                opening_start + at + 2,
                close_at,
                close_at + 2,
            ]
        });
        Some(Self {
            marker: marker.to_owned(),
            layers,
            first,
            last,
            spoiler_range,
        })
    }

    pub(crate) fn strip(&self, lines: &[Line]) -> Vec<Line> {
        let mut stripped = lines.to_vec();
        let first = &lines[self.first];
        let skip = first.text.len() - trim_start(&first.text).len() + self.marker.len();
        stripped[self.first] = Line {
            text: first.text[skip..].to_owned(),
            offset: first.offset + skip,
        };
        let last = &mut stripped[self.last].text;
        let keep = trim_right(last).len() - self.marker.len();
        last.truncate(keep);
        stripped
    }

    pub(crate) fn left_open(&self, nodes: &[Node]) -> bool {
        let closing_marker: String = self.marker.chars().rev().collect();
        matches!(nodes.first(), Some(Node::Text { content }) if trim_start(content).starts_with(&self.marker))
            && last_text(nodes)
                .is_some_and(|content| trim_right(content).ends_with(&closing_marker))
    }

    pub(crate) fn apply(&self, mut nodes: Vec<Node>, parser: &mut MarkdownParser) -> Vec<Node> {
        for layer in self.layers.iter().rev() {
            nodes = match layer {
                Layer::Spoiler => {
                    parser.node_count += 1;
                    let mut node = Node::Spoiler {
                        span: None,
                        children: nodes,
                        is_block: Some(true),
                    };
                    if let Some(range) = self.spoiler_range {
                        parser.mark_block(&mut node, range, "||", "||");
                    }
                    vec![node]
                }
                Layer::Format(wrap) => {
                    distribute(&mut nodes, *wrap, &mut parser.node_count);
                    nodes
                }
            };
        }
        nodes
    }
}

fn layers_for(marker: &str) -> Option<Vec<Layer>> {
    if marker.is_empty() {
        return None;
    }
    let bytes = marker.as_bytes();
    let mut layers = Vec::new();
    let mut start = 0usize;
    while start < bytes.len() {
        let delimiter = bytes[start];
        let run = bytes[start..]
            .iter()
            .take_while(|byte| **byte == delimiter)
            .count();
        match (delimiter, run) {
            (b'*' | b'_', 1) => layers.push(Layer::Format(Wrap::Emphasis)),
            (b'*', 2) => layers.push(Layer::Format(Wrap::Strong)),
            (b'_', 2) => layers.push(Layer::Format(Wrap::Underline)),
            (b'*' | b'_', 3) => {
                layers.extend([Layer::Format(Wrap::Emphasis), Layer::Format(Wrap::Strong)])
            }
            (b'~', 2) => layers.push(Layer::Format(Wrap::Strikethrough)),
            (b'|', 2) => layers.push(Layer::Spoiler),
            _ => return None,
        }
        start += run;
    }
    let distinct = layers
        .iter()
        .enumerate()
        .all(|(index, layer)| !layers[..index].contains(layer));
    distinct.then_some(layers)
}

fn last_text(nodes: &[Node]) -> Option<&str> {
    match nodes.last()? {
        Node::Text { content } => Some(content),
        Node::List { items, .. } => last_text(&items.last()?.children),
        Node::Blockquote { children, .. }
        | Node::Alert { children, .. }
        | Node::Heading { children, .. }
        | Node::Subtext { children } => last_text(children),
        _ => None,
    }
}

fn is_inline(node: &Node) -> bool {
    !matches!(
        node,
        Node::Blockquote { .. }
            | Node::Alert { .. }
            | Node::Heading { .. }
            | Node::Subtext { .. }
            | Node::List { .. }
            | Node::CodeBlock { .. }
            | Node::Table { .. }
            | Node::TableRow { .. }
            | Node::TableCell { .. }
            | Node::Spoiler {
                is_block: Some(true),
                ..
            }
    )
}

fn distribute(nodes: &mut Vec<Node>, wrap: Wrap, node_count: &mut usize) {
    let mut out = Vec::with_capacity(nodes.len());
    let mut run = Vec::new();
    for mut node in nodes.drain(..) {
        if is_inline(&node) {
            run.push(node);
            continue;
        }
        wrap_run(&mut out, std::mem::take(&mut run), wrap, node_count);
        distribute_into_block(&mut node, wrap, node_count);
        out.push(node);
    }
    wrap_run(&mut out, run, wrap, node_count);
    *nodes = out;
}

fn distribute_into_block(node: &mut Node, wrap: Wrap, node_count: &mut usize) {
    match node {
        Node::Blockquote { children, .. }
        | Node::Alert { children, .. }
        | Node::Heading { children, .. }
        | Node::Subtext { children }
        | Node::Spoiler { children, .. }
        | Node::TableCell { children } => distribute(children, wrap, node_count),
        Node::List { items, .. } => {
            for item in items {
                distribute(&mut item.children, wrap, node_count);
            }
        }
        Node::Table { header, rows, .. } => {
            distribute_into_block(header, wrap, node_count);
            for row in rows {
                distribute_into_block(row, wrap, node_count);
            }
        }
        Node::TableRow { cells } => {
            for cell in cells {
                distribute_into_block(cell, wrap, node_count);
            }
        }
        _ => {}
    }
}

fn wrap_run(out: &mut Vec<Node>, mut run: Vec<Node>, wrap: Wrap, node_count: &mut usize) {
    let visible = run.iter().any(|node| match node {
        Node::Text { content } => !trim(content).is_empty(),
        _ => true,
    });
    if !visible {
        out.extend(run);
        return;
    }
    let leading = match run.first_mut() {
        Some(Node::Text { content }) => {
            let rest = trim_start(content).len();
            content.drain(..content.len() - rest).collect::<String>()
        }
        _ => String::new(),
    };
    let trailing = match run.last_mut() {
        Some(Node::Text { content }) => content.split_off(trim_right(content).len()),
        _ => String::new(),
    };
    run.retain(|node| !node.is_empty_text());
    if !leading.is_empty() {
        out.push(Node::Text { content: leading });
    }
    let mut node = match wrap {
        Wrap::Strong => Node::Strong {
            span: None,
            children: run,
        },
        Wrap::Emphasis => Node::Emphasis {
            span: None,
            children: run,
        },
        Wrap::Underline => Node::Underline {
            span: None,
            children: run,
        },
        Wrap::Strikethrough => Node::Strikethrough {
            span: None,
            children: run,
        },
    };
    flatten_top_level_formatting(std::slice::from_mut(&mut node));
    *node_count += 1;
    out.push(node);
    if !trailing.is_empty() {
        out.push(Node::Text { content: trailing });
    }
}
