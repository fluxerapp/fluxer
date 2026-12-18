---
# SPDX-License-Identifier: AGPL-3.0-or-later
title: Contributing
description: Who can open a pull request to Fluxer, how to use AI tools, and what every commit and pull request needs.
---

Fluxer's code is on [GitHub](https://github.com/fluxerapp/fluxer). These rules apply when you contribute to Fluxer.

## Before you start

Only contributors a maintainer has approved can open pull requests, and each pull request needs a maintainer's go-ahead on its feedback post first. To get it, follow these steps:

1. Find the post on [feedback.fluxer.com](https://feedback.fluxer.com) that your change resolves. If there is none, post a bug report or, for anything bigger than a bug fix, a feature request there first.
2. Comment on the post and ask to work on it.
3. Once a maintainer says you can work on it, open your pull request.

Every pull request targets the default branch, links each post it resolves on its own line, and needs a maintainer's approval before it merges.

```text
Resolves https://feedback.fluxer.com/p/123
Resolves https://feedback.fluxer.com/p/456
```

Keep each pull request to one change, and put any unrelated fixes, refactoring or formatting in a separate pull request.

[Set up a development environment](/development-environment/) to run Fluxer from source and run its checks.

## AI tools

You write everything you submit yourself. That includes code, tests, comments, commit messages, pull request text, security reports and your replies to code reviews. An AI tool must never write any of it. Never let an AI tool open, edit or comment on pull requests for you, even if you check its work.

This rule is about what you submit. We can't see how you research on your own machine, whether you read the code, search the web, ask someone or use an AI tool, so we don't make rules about that, and we don't recommend any of them over the others.

Machine translation is fine for pull request descriptions and review comments you wrote yourself. Say that you used it, and include your original text with the translation.

You have to understand every line you submit and explain what it does and why it's right. A maintainer can ask, and can close a pull request you can't explain. If you break these AI rules or send a made-up security report, a maintainer can block you from the repository.

## Commits

Every commit needs:

- A [Developer Certificate of Origin](https://developercertificate.org) sign-off. Commit with `git commit -s`, and use the same name and email as the commit author.
- A signature that GitHub shows as verified.

The sign-off confirms that you wrote the change, or have the right to submit it, under the [AGPL-3.0-or-later licence](https://github.com/fluxerapp/fluxer/blob/main/LICENSE), which covers all of Fluxer's code.

## Pull requests

Pull request titles use this format, and the subject after the colon is 72 characters or fewer.

```text
type(optional-scope): imperative subject
```

The type is one of `feat`, `fix`, `docs`, `style`, `refactor`, `perf`, `test`, `build`, `ci` or `chore`. Add `!` before the colon for a breaking change. For a revert, put `revert: ` in front of the original title, as in `revert: fix(api): handle empty request bodies`.

Fill in every section of the pull request template. Say what changes, why it's correct, what could break and how you checked it.

## Build version and channel

Two environment variables set the version and channel of a desktop or web build. A local build works fine with both of them unset.

| Variable | What it sets | When unset |
| --- | --- | --- |
| `BUILD_VERSION` | The CalVer version (`YYYY.MDD.MICRO`) that the web app shows in its build info and `version.json`, and that the desktop app uses as its own version | `dev` for the web app. A desktop package takes the version of the web app it bundles. |
| `BUILD_CHANNEL` | `stable`, `canary` or `development`. It sets the desktop app's ID, data folder, link protocol and where it checks for updates, and the web app's channel when the page has no channel tag. | `canary` for the web app and `stable` for the desktop app |

The desktop release workflows set both, and the web app release sets only `BUILD_VERSION`. The app-proxy has its own `RELEASE_CHANNEL` setting, and when it is `stable` or `canary` the app-proxy adds a `fluxer-release-channel` meta tag with that value each time it serves the page. Otherwise a self-hosted app-proxy tags the page `stable`, and any other app-proxy adds no tag.

## Other ways to help

- Report bugs and request features at [feedback.fluxer.com](https://feedback.fluxer.com).
- Report security problems privately through [fluxer.com/security](https://fluxer.com/security), never in public.
- Translate Fluxer on [Weblate](https://weblate.fluxer.tools). Pull requests that change translations aren't accepted.
- [Fund Fluxer's open source work](https://fluxer.com/help/fund-fluxer) with a donation or, for organisations, a grant.

The [code of conduct](/code-of-conduct/) applies to everything you do in the Fluxer repository, and feedback.fluxer.com has its own [code of conduct](https://feedback.fluxer.com/conduct).
