// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::{
    api::types::{
        AccountIdentityConfigResponse, AccountIdentityMode, TagStyle, TagStyleJob,
        TagStyleMigrationResponse, TagStyleMigrationResult, TagStylePreview, TagStyleSample,
    },
    templates::components::{
        form::{csrf_input, danger_button, form_actions, secondary_button},
        section_card::section_card_with_description,
    },
    utils::plural::group_digits,
};
use maud::{Markup, html};
use time::{Duration, OffsetDateTime, format_description::well_known::Rfc3339};

pub const TAG_STYLE_SECTION_ID: &str = "username-tags";

const UNQUEUED_MIGRATION_GRACE: Duration = Duration::minutes(1);

pub struct TagStyleSectionInput<'a> {
    pub base: &'a str,
    pub csrf_token: &'a str,
    pub identity: &'a AccountIdentityConfigResponse,
    pub preview_job: Option<&'a TagStyleJob>,
    pub migration_job: Option<&'a TagStyleJob>,
    pub can_change: bool,
    pub can_view_jobs: bool,
}

fn opposite(style: TagStyle) -> TagStyle {
    match style {
        TagStyle::None => TagStyle::Random,
        TagStyle::Random => TagStyle::None,
    }
}

fn style_value(style: TagStyle) -> &'static str {
    match style {
        TagStyle::None => "none",
        TagStyle::Random => "random",
    }
}

fn count(value: u64) -> String {
    group_digits(usize::try_from(value).unwrap_or(usize::MAX))
}

fn counted(value: u64, singular: &str, plural: &str) -> String {
    format!(
        "{} {}",
        count(value),
        if value == 1 { singular } else { plural }
    )
}

fn changing_state(target: TagStyle) -> &'static str {
    match target {
        TagStyle::None => {
            "Tags are off, but some names still have a tag until the change finishes."
        }
        TagStyle::Random => "Tags are on, but some names have no tag until the change finishes.",
    }
}

fn current_state(style: TagStyle) -> &'static str {
    match style {
        TagStyle::None => "Names are shown without a tag. Each name belongs to one person.",
        TagStyle::Random => {
            "Names have a random tag, like alex#4821, so several people can share a name."
        }
    }
}

fn change_help(target: TagStyle, mode: AccountIdentityMode) -> &'static str {
    match (target, mode) {
        (TagStyle::None, _) => {
            "Turning tags off gives everyone a name without a tag. When several people share a \
             name, the one who already has it without a tag keeps it, or else the person with the \
             oldest account. Nobody keeps a reserved name or a name that a bot or deleted account \
             already has without a tag. Everyone else gets their old tag added to the name, like \
             alex0042, and a message with their new name."
        }
        (TagStyle::Random, AccountIdentityMode::Email) => {
            "Turning tags on gives everyone a random tag. Nobody's name changes."
        }
        (TagStyle::Random, AccountIdentityMode::Username) => {
            "Turning tags on gives everyone a random tag. Nobody's name changes, and people who \
             have an account now can still sign in with their name without the tag. Older app \
             versions keep showing names without a tag until they are updated."
        }
    }
}

fn preview_label(target: TagStyle) -> &'static str {
    match target {
        TagStyle::None => "Preview turning tags off",
        TagStyle::Random => "Preview turning tags on",
    }
}

fn change_label(target: TagStyle) -> &'static str {
    match target {
        TagStyle::None => "Turn tags off",
        TagStyle::Random => "Turn tags on",
    }
}

fn confirm_script(preview: &TagStylePreview) -> String {
    let accounts = counted(preview.to_change, "account", "accounts");
    let summary = match preview.to {
        TagStyle::None => format!(
            "This changes {accounts} and renames {}.",
            counted(preview.renamed, "person", "people")
        ),
        TagStyle::Random => format!("This gives {accounts} a tag."),
    };
    format!("return confirm('{summary} People cannot change their username until it finishes.')")
}

fn change_form(
    input: &TagStyleSectionInput<'_>,
    target: TagStyle,
    dry_run: bool,
    preview_job_id: Option<&str>,
    button: Markup,
    confirm: Option<String>,
) -> Markup {
    html! {
        form method="post" action={(input.base) "/instance-config?action=change_tag_style"}
            onsubmit=[confirm] {
            (csrf_input(input.csrf_token))
            input type="hidden" name="tag_style" value=(style_value(target));
            input type="hidden" name="dry_run" value=(dry_run);
            @if let Some(job_id) = preview_job_id {
                input type="hidden" name="preview_job_id" value=(job_id);
            }
            (button)
        }
    }
}

fn recovery_forms(input: &TagStyleSectionInput<'_>, target: TagStyle) -> Markup {
    let other = opposite(target);
    let stop_confirm = format!(
        "return confirm('Turn tags {} instead? People cannot change their username until that \
         change finishes.')",
        if other.is_none() { "off" } else { "on" }
    );
    html! {
        @if input.can_change {
            (form_actions(html! {
                (change_form(
                    input,
                    target,
                    false,
                    None,
                    danger_button("Run it again"),
                    Some("return confirm('Run the tag change again?')".to_owned()),
                ))
                (change_form(
                    input,
                    other,
                    false,
                    None,
                    secondary_button(change_label(other)),
                    Some(stop_confirm),
                ))
            }))
        }
    }
}

fn job_link(base: &str, job_id: &str, label: &str) -> Markup {
    html! {
        p class="text-sm" {
            a href={(base) "/jobs/" (job_id)} class="text-blue-600 hover:text-blue-800 hover:underline" {
                (label)
            }
        }
    }
}

fn sample_after(sample: &TagStyleSample, target: TagStyle) -> String {
    match (&sample.to, target) {
        (Some(name), _) => name.clone(),
        (None, TagStyle::None) => format!(
            "a new name based on {}",
            sample.from.split('#').next().unwrap_or(&sample.from)
        ),
        (None, TagStyle::Random) => format!("{} with a random tag", sample.from),
    }
}

fn preview_counts(preview: &TagStylePreview) -> Markup {
    html! {
        dl class="grid grid-cols-1 gap-x-6 gap-y-1 text-sm sm:grid-cols-2" {
            dt class="text-neutral-600" { "Accounts checked" }
            dd class="text-neutral-900" { (count(preview.checked)) }
            dt class="text-neutral-600" { "Accounts that change" }
            dd class="text-neutral-900" { (count(preview.to_change)) }
            @if preview.to.is_none() {
                dt class="text-neutral-600" { "People who keep their name and lose the tag" }
                dd class="text-neutral-900" { (count(preview.keepers)) }
                dt class="text-neutral-600" { "People who get a new name" }
                dd class="text-neutral-900" { (count(preview.renamed)) }
                dt class="text-neutral-600" { "Names shared by more than one person" }
                dd class="text-neutral-900" { (count(preview.shared_names)) }
                dt class="text-neutral-600" { "Most people sharing one name" }
                dd class="text-neutral-900" { (count(preview.largest_group)) }
                dt class="text-neutral-600" { "Deleted accounts that get a new name" }
                dd class="text-neutral-900" { (count(preview.deleted_renamed)) }
            }
        }
    }
}

fn preview_samples(base: &str, preview: &TagStylePreview) -> Markup {
    html! {
        @if !preview.samples.is_empty() {
            div class="space-y-1" {
                h4 class="text-sm font-semibold text-neutral-900" { "Examples" }
                ul class="space-y-1 text-sm text-neutral-700" {
                    @for sample in &preview.samples {
                        li {
                            a href={(base) "/users/" (sample.user_id)} class="text-blue-600 hover:text-blue-800 hover:underline" {
                                (sample.from)
                            }
                            " becomes " (sample_after(sample, preview.to))
                        }
                    }
                }
            }
        }
        @if preview.to.is_none() && preview.renamed > 0 {
            p class="text-xs text-neutral-500" {
                "The new names are an estimate. If two people would end up with the same new \
                 name, one of them gets a different name when the change runs."
            }
        }
    }
}

fn finished_preview<'a>(
    input: &TagStyleSectionInput<'a>,
    target: TagStyle,
) -> Option<(&'a TagStyleJob, TagStylePreview)> {
    let job = input.preview_job?;
    if job.is_active() {
        return None;
    }
    job.preview()
        .filter(|preview| preview.to == target)
        .map(|preview| (job, preview))
}

fn preview_block(input: &TagStyleSectionInput<'_>, target: TagStyle) -> Markup {
    let Some(job) = input.preview_job else {
        return html! {};
    };
    if job.is_active() {
        return html! {
            p class="text-sm text-neutral-600" {
                "The preview is running. "
                (counted(job.progress_current.unwrap_or(0), "account", "accounts"))
                " checked so far. Reload this page to see the result."
            }
            (job_link(input.base, &job.job_id, "Open the preview job"))
        };
    }
    let Some(preview) = job.preview() else {
        return html! {
            p class="text-sm text-neutral-600" {
                @if job.is_stopping() {
                    "The preview is stopping because someone cancelled it."
                } @else {
                    "The preview did not finish."
                }
            }
            (job_link(input.base, &job.job_id, "Open the preview job"))
        };
    };
    if preview.to != target {
        return html! {};
    }
    html! {
        div class="space-y-3" {
            h4 class="text-sm font-semibold text-neutral-900" { "Preview" }
            (preview_counts(&preview))
            (preview_samples(input.base, &preview))
            @if input.can_change {
                @if preview.to_change == 0 {
                    p class="text-sm text-neutral-600" {
                        "No account needs to change. The change still checks every account, and \
                         people cannot change their username until it finishes."
                    }
                }
            }
        }
    }
}

fn failed_accounts(
    input: &TagStyleSectionInput<'_>,
    result: &TagStyleMigrationResult,
    renames_open: bool,
) -> Markup {
    let base = input.base;
    let one = result.failed == 1;
    html! {
        @if result.failed > 0 {
            p class="text-sm text-neutral-600" {
                (counted(result.failed, "account", "accounts"))
                " could not be changed. "
                @if renames_open {
                    @if one {
                        "Open it and change the username by hand."
                    } @else {
                        "Open each one and change the username by hand."
                    }
                } @else {
                    @if input.can_change {
                        "Run the change again. "
                    } @else {
                        "Someone with permission to change tags needs to run the change again. "
                    }
                    @if one {
                        "If it still fails, change it by hand once the change has finished."
                    } @else {
                        "If they still fail, change them by hand once the change has finished."
                    }
                }
                @if result.failed > result.failed_user_ids.len() as u64 {
                    " Only the first " (result.failed_user_ids.len()) " are listed here. The worker \
                     log lists every one."
                }
            }
            ul class="space-y-1 text-sm" {
                @for user_id in &result.failed_user_ids {
                    li {
                        a href={(base) "/users/" (user_id)} class="text-blue-600 hover:text-blue-800 hover:underline" {
                            (user_id)
                        }
                    }
                }
            }
        }
    }
}

fn finished_block(input: &TagStyleSectionInput<'_>) -> Markup {
    let Some(job) = input.migration_job else {
        return html! {};
    };
    let Some(result) = job.migration_result().filter(|result| result.finished) else {
        return html! {};
    };
    html! {
        p class="text-sm text-neutral-600" { "The last tag change finished." }
        (failed_accounts(input, &result, true))
        (job_link(input.base, &job.job_id, "Open the job"))
    }
}

enum MigrationState<'a> {
    Running(Option<&'a TagStyleJob>),
    Unknown(&'a str),
    NotFinished(Option<&'a TagStyleJob>),
}

fn started_within_grace(migration: &TagStyleMigrationResponse) -> bool {
    OffsetDateTime::parse(&migration.started_at, &Rfc3339)
        .is_ok_and(|started| OffsetDateTime::now_utc() - started < UNQUEUED_MIGRATION_GRACE)
}

fn migration_state<'a>(
    migration: &'a TagStyleMigrationResponse,
    job: Option<&'a TagStyleJob>,
) -> MigrationState<'a> {
    match (migration.job_id.as_deref(), job) {
        (Some(_), Some(job)) if job.is_active() => MigrationState::Running(Some(job)),
        (Some(_), Some(job)) => MigrationState::NotFinished(Some(job)),
        (Some(job_id), None) => MigrationState::Unknown(job_id),
        (None, _) if started_within_grace(migration) => MigrationState::Running(None),
        (None, _) => MigrationState::NotFinished(None),
    }
}

fn migration_block(
    input: &TagStyleSectionInput<'_>,
    migration: &TagStyleMigrationResponse,
    target: TagStyle,
) -> Markup {
    if !input.can_view_jobs && migration.job_id.is_some() {
        return html! {
            p class="text-sm text-neutral-600" {
                "A tag change has not finished. People cannot change their username until it does."
            }
        };
    }
    match migration_state(migration, input.migration_job) {
        MigrationState::Running(job) => html! {
            p class="text-sm text-neutral-600" {
                @if let Some(job) = job {
                    @if let Some(total) = job.progress_total {
                        (count(job.progress_current.unwrap_or(0)))
                        " of about " (counted(total, "account", "accounts"))
                    } @else {
                        (counted(job.progress_current.unwrap_or(0), "account", "accounts"))
                    }
                    " checked in this pass. "
                }
                "People cannot change their username until the change finishes."
            }
            @if let Some(job) = job {
                (job_link(input.base, &job.job_id, "Open the job"))
            }
        },
        MigrationState::Unknown(job_id) => html! {
            p class="text-sm text-neutral-600" {
                "Could not load the job status. People cannot change their username until the tag \
                 change finishes."
            }
            (job_link(input.base, job_id, "Open the job"))
            (recovery_forms(input, target))
        },
        MigrationState::NotFinished(job) => html! {
            p class="text-sm text-neutral-600" {
                @if job.is_some_and(TagStyleJob::is_stopping) {
                    "The tag change is stopping because someone cancelled it. People cannot change \
                     their username until a tag change finishes."
                } @else {
                    "The tag change did not finish. People cannot change their username until it does."
                }
            }
            @if let Some(job) = job {
                @if let Some(result) = job.migration_result() {
                    (failed_accounts(input, &result, false))
                }
                (job_link(input.base, &job.job_id, "Open the job"))
            }
            (recovery_forms(input, target))
        },
    }
}

pub fn tag_style_section(input: &TagStyleSectionInput<'_>) -> Markup {
    let identity = input.identity;
    let migration = identity.tag_style_migration.as_ref();
    let target = migration.map_or_else(|| opposite(identity.tag_style), |m| m.to);
    section_card_with_description(
        "Username tags",
        "Whether names have a tag after them.",
        html! {
            div id=(TAG_STYLE_SECTION_ID) class="space-y-3" {
                h3 class="text-sm font-semibold text-neutral-900" { (identity.tag_style.label()) }
                @if let Some(migration) = migration {
                    p class="text-sm text-neutral-600" { (changing_state(migration.to)) }
                    (migration_block(input, migration, target))
                } @else {
                    p class="text-sm text-neutral-600" { (current_state(identity.tag_style)) }
                    (finished_block(input))
                    p class="text-sm text-neutral-600" { (change_help(target, identity.mode)) }
                    (preview_block(input, target))
                    @if input.can_change {
                        (form_actions(html! {
                            @if let Some((job, preview)) = finished_preview(input, target) {
                                (change_form(
                                    input,
                                    target,
                                    false,
                                    Some(&job.job_id),
                                    danger_button(change_label(target)),
                                    Some(confirm_script(&preview)),
                                ))
                            }
                            (change_form(input, target, true, None, secondary_button(preview_label(target)), None))
                        }))
                    } @else {
                        p class="text-xs text-neutral-500" {
                            "Changing tags needs the instance:config:update, user:update:username and jobs:view permissions."
                        }
                    }
                }
            }
        },
    )
}
