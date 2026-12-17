// SPDX-License-Identifier: AGPL-3.0-or-later

use super::message_data::{Call, Embed, Message, MessageUser};
use crate::utils::{plural::count_noun, timestamps::admin_timestamp_unix};

const RECIPIENT_ADD: i64 = 1;
const RECIPIENT_REMOVE: i64 = 2;
const CALL: i64 = 3;
const CHANNEL_NAME_CHANGE: i64 = 4;
const CHANNEL_ICON_CHANGE: i64 = 5;
const CHANNEL_PINNED_MESSAGE: i64 = 6;
const USER_JOIN: i64 = 7;
const CHANNEL_FOLLOW_ADD: i64 = 12;
const THREAD_CREATED: i64 = 18;
const REPLY: i64 = 19;
const THREAD_STARTER_MESSAGE: i64 = 21;
const STAGE_START: i64 = 27;
const STAGE_END: i64 = 28;
const STAGE_SPEAKER: i64 = 29;
const STAGE_RAISE_HAND: i64 = 30;
const STAGE_TOPIC: i64 = 31;
const POLL_RESULT: i64 = 46;
const STAGE_ENDED_AUTOMATICALLY: u64 = 1 << 24;
const POLL_RESULT_EMBED_TYPE: &str = "poll_result";

pub fn is_system_message(msg: &Message) -> bool {
    !matches!(msg.message_type, 0 | REPLY | THREAD_STARTER_MESSAGE)
}

pub struct SystemMessage {
    pub text: String,
    pub details: Vec<String>,
}

pub fn system_message(msg: &Message) -> SystemMessage {
    let author = msg
        .author_global_name
        .as_deref()
        .unwrap_or(&msg.author_username);
    let content = msg.content.trim();
    let mentioned = msg.mentions.first();
    let text = match msg.message_type {
        RECIPIENT_ADD => match mentioned {
            Some(user) => format!("{author} added {} to the group.", user.display_name()),
            None => format!("{author} added someone to the group."),
        },
        RECIPIENT_REMOVE => match mentioned {
            Some(user) if user.id == msg.author_id => format!("{author} has left the group."),
            Some(user) => format!("{author} removed {} from the group.", user.display_name()),
            None => format!("{author} removed someone from the group."),
        },
        CALL => call_text(author, msg),
        CHANNEL_NAME_CHANGE if !content.is_empty() => {
            format!("{author} changed the channel name to {content}.")
        }
        CHANNEL_NAME_CHANGE => format!("{author} changed the channel name."),
        CHANNEL_ICON_CHANGE => format!("{author} changed the channel icon."),
        CHANNEL_PINNED_MESSAGE => format!("{author} pinned a message to this channel."),
        USER_JOIN => format!("{author} joined the community."),
        CHANNEL_FOLLOW_ADD => format!(
            "{author} followed {content} into this channel. Messages published there will appear here."
        ),
        THREAD_CREATED => format!("{author} started a thread: {content}"),
        STAGE_START => match (content.is_empty(), msg.mention_everyone) {
            (false, true) => {
                format!("{author} started the stage {content} and mentioned everyone.")
            }
            (true, true) => format!("{author} started the stage and mentioned everyone."),
            (false, false) => format!("{author} started the stage {content}."),
            (true, false) => format!("{author} started the stage."),
        },
        STAGE_END => match (
            msg.flags & STAGE_ENDED_AUTOMATICALLY != 0,
            content.is_empty(),
        ) {
            (true, false) => format!("The stage {content} ended."),
            (true, true) => "The stage ended.".to_owned(),
            (false, false) => format!("{author} ended the stage {content}."),
            (false, true) => format!("{author} ended the stage."),
        },
        STAGE_SPEAKER => format!("{author} is now on stage."),
        STAGE_RAISE_HAND => format!("{author} raised a hand."),
        STAGE_TOPIC => format!("{author} changed the stage topic to {content}."),
        POLL_RESULT => {
            let question = poll_result_field(&msg.embeds, "poll_question_text").unwrap_or("");
            format!("{author}'s poll {question} has closed.")
        }
        other => format!("System message of type {other}."),
    };
    let details = match msg.message_type {
        CALL => msg.call.as_ref().map(call_details).into_iter().collect(),
        POLL_RESULT => poll_result_details(&msg.embeds).into_iter().collect(),
        _ => Vec::new(),
    };
    SystemMessage { text, details }
}

fn call_text(author: &str, msg: &Message) -> String {
    let Some(ended) = msg
        .call
        .as_ref()
        .and_then(|call| call.ended_timestamp.as_deref())
    else {
        return format!("{author} started a call.");
    };
    match (
        admin_timestamp_unix(&msg.timestamp),
        admin_timestamp_unix(ended),
    ) {
        (Some(started), Some(ended)) => format!(
            "{author} started a call that lasted {}.",
            format_call_duration((ended - started).max(0))
        ),
        _ => format!("{author} started a call."),
    }
}

fn call_details(call: &Call) -> String {
    if call.participants.is_empty() {
        return if call.ended_timestamp.is_some() {
            "Nobody joined.".to_owned()
        } else {
            "The call is still going.".to_owned()
        };
    }
    let names: Vec<&str> = call
        .participants
        .iter()
        .map(MessageUser::display_name)
        .collect();
    let status = if call.ended_timestamp.is_some() {
        ""
    } else {
        " The call is still going."
    };
    format!("Joined: {}.{status}", join_list(&names))
}

fn poll_result_field<'a>(embeds: &'a [Embed], name: &str) -> Option<&'a str> {
    embeds
        .iter()
        .find(|embed| embed.kind.as_deref() == Some(POLL_RESULT_EMBED_TYPE))?
        .fields
        .iter()
        .find(|field| field.name == name)
        .map(|field| field.value.as_str())
}

fn poll_result_details(embeds: &[Embed]) -> Option<String> {
    let total = poll_result_field(embeds, "total_votes")
        .and_then(|value| value.parse::<u64>().ok())
        .unwrap_or(0);
    let votes = count_noun(total, "vote", "votes");
    Some(match poll_result_field(embeds, "victor_answer_text") {
        Some(answer) => {
            let winner = poll_result_field(embeds, "victor_answer_votes")
                .and_then(|value| value.parse::<u64>().ok())
                .unwrap_or(0);
            format!("Winning answer: {answer}, with {winner} of {votes}.")
        }
        None => format!("No winning answer, {votes} in total."),
    })
}

pub fn format_call_duration(seconds: i64) -> String {
    const UNITS: [(i64, &str, &str); 6] = [
        (525_600, "year", "years"),
        (43_800, "month", "months"),
        (10_080, "week", "weeks"),
        (1_440, "day", "days"),
        (60, "hour", "hours"),
        (1, "minute", "minutes"),
    ];
    if seconds < 60 {
        return "a few seconds".to_owned();
    }
    let mut remaining = (seconds + 59) / 60;
    let mut parts = Vec::new();
    for (minutes, singular, plural) in UNITS {
        if remaining < minutes {
            continue;
        }
        let count = remaining / minutes;
        remaining -= count * minutes;
        parts.push(match (count, singular) {
            (1, "minute") => "a minute".to_owned(),
            _ => count_noun(count as u64, singular, plural),
        });
    }
    let parts: Vec<&str> = parts.iter().map(String::as_str).collect();
    join_list(&parts)
}

fn join_list(items: &[&str]) -> String {
    match items {
        [] => String::new(),
        [only] => (*only).to_owned(),
        [rest @ .., last] => format!("{} and {last}", rest.join(", ")),
    }
}
