<p align="center">
  <picture>
    <source media="(prefers-color-scheme: dark)" srcset="https://raw.githubusercontent.com/fluxerapp/fluxer/main/fluxer_static/marketing/branding/logo-white.svg">
    <source media="(prefers-color-scheme: light)" srcset="https://raw.githubusercontent.com/fluxerapp/fluxer/main/fluxer_static/marketing/branding/logo-color.svg">
    <img alt="Fluxer" src="https://raw.githubusercontent.com/fluxerapp/fluxer/main/fluxer_static/marketing/branding/logo-color.svg" width="320">
  </picture>
</p>

<p align="center">
  Free and open source chat for friends, groups and communities.
</p>

<p align="center">
  <a href="https://fluxer.com/download">Download</a> ·
  <a href="https://docs.fluxer.com">Docs</a> ·
  <a href="https://docs.fluxer.com/operator/">Self-hosting</a> ·
  <a href="https://feedback.fluxer.com">Feedback</a> ·
  <a href="https://docs.fluxer.com/contributing/">Contributing</a> ·
  <a href="https://fluxer.com/security">Security</a>
</p>

<p align="center"><sub>Looking for the iOS and Android app? It has its own repository, <a href="https://github.com/fluxerapp/flutter_client">fluxerapp/flutter_client</a>.</sub></p>

<p align="center">
  <img src="https://fluxer.app/static/img/screenshots-desktop-readme-1920w.9f7c8fdb2760d49b.png" alt="Fluxer on a desktop monitor and a phone" width="720">
</p>

Fluxer is a chat app with messages, voice and video calls and screen sharing. Use it on fluxer.com, in the desktop and mobile apps, or run your own instance. This repository has the API, the gateway, the web and desktop apps, the admin panel, the docs and everything a self-hosted instance runs.

> [!IMPORTANT]
> GitHub Issues and Discussions are closed. Post bug reports and feature requests on [feedback.fluxer.com](https://feedback.fluxer.com), where you sign in with your Fluxer account to post, vote and follow updates.

## Download

| Platform | Get Fluxer |
| --- | --- |
| Windows | Installer for [x64][win-x64] or [ARM64][win-arm64] |
| macOS | [Disk image][mac-dmg] for Apple silicon and Intel |
| Linux | [Flathub][flathub], or a [package repository][docs-linux] for apt, dnf, pacman or Flatpak |
| Android | [Google Play][android-play], or an [APK or Obtainium][android-apk] |
| iOS | [App Store][ios-appstore] |
| Browser | [fluxer.com/app](https://fluxer.com/app), with nothing to install |

Portable Windows builds and deb, rpm, AppImage and tar.gz files for Linux are on the [download page](https://fluxer.com/download). The mobile app has its own repository, [fluxerapp/flutter_client](https://github.com/fluxerapp/flutter_client).

## Self-hosting

Fluxer runs on a 64-bit Linux machine as one container, one systemd service or one Kubernetes pod. The [self-hosting guide][docs-selfhost] has the [requirements][docs-requirements] and each setup. [rexctl][docs-rexctl] is an optional helper that installs and looks after Fluxer on Docker, Podman or systemd. To build the release tarball and container image yourself, see [Building from source][docs-build].

## Repository layout

| Folder | What's in it |
| --- | --- |
| [`fluxer_api`](fluxer_api) | The API and its background worker, in TypeScript |
| [`fluxer_gateway`](fluxer_gateway) | The real-time gateway, in Gleam on the Erlang VM |
| [`fluxer_app`](fluxer_app) | The web app, which the desktop app also uses |
| [`fluxer_desktop`](fluxer_desktop) | The Electron desktop app and its native modules |
| [`fluxer_media_proxy`](fluxer_media_proxy) | Serves and processes images and video, in Rust and C |
| [`fluxer_admin`](fluxer_admin) | The admin panel, in Rust |
| [`fluxer_native`](fluxer_native) | `fluxerd`, the Go supervisor a self-hosted instance runs |
| [`fluxer_rexctl`](fluxer_rexctl) | `rexctl`, the Go command that installs and runs an instance |
| [`fluxer_docs`](fluxer_docs) | The source of [docs.fluxer.com](https://docs.fluxer.com) |

The [full layout][docs-layout] lists the Rust services, shared code, tools and packaging.

## Development

The repository has a dev container with the tools and services you need to run Fluxer from source. [Set up a development environment][docs-devenv] shows how to open it, run the whole stack with `pnpm dev` and run the checks CI runs. To package the desktop app for a Linux distribution, follow [fluxer_desktop/PACKAGING.md](fluxer_desktop/PACKAGING.md).

## Contributing

Read the [contributing guide][docs-contributing] before you open a pull request. Each pull request needs a maintainer's go-ahead on its feedback post first. You have to write everything you submit yourself, and the [AI rules][docs-ai] say what that includes. The [code of conduct][docs-conduct] applies to everything in this repository. You can also [translate Fluxer on Weblate](https://weblate.fluxer.tools).

## Roadmap and governance

The [roadmap](https://fluxer.com/roadmap) shows what we're working on and what comes next. [fluxer.com/governance](https://fluxer.com/governance) says who makes decisions about Fluxer and how maintainers work.

## Funding

Fluxer is funded by the people who use fluxer.com, through optional purchases and [donations](https://fluxer.com/donate), and it has no outside investors. Organisations can [donate](https://fluxer.com/donate?type=business) or [fund a piece of Fluxer's open source work](https://fluxer.com/help/fund-fluxer) with a grant, and every way to fund Fluxer is in [funding.json](https://fluxer.com/funding.json).

## Security, licence and trademarks

Report security problems privately through [fluxer.com/security](https://fluxer.com/security), never in public.

The source code is licensed under [AGPL-3.0-or-later](LICENSE). Fluxer artwork, such as the logo, icons, badges and default avatars, is licensed under [CC BY-SA 4.0](fluxer_static/LICENSE), and third-party material keeps its own terms, listed in [THIRD_PARTY_LICENSES.md](fluxer_static/THIRD_PARTY_LICENSES.md). Use of the Fluxer name and logo follows the [name and marks policy](https://fluxer.com/governance#name-and-marks).

[win-x64]: https://pkgs.fluxer.com/desktop/stable/win32/x64/latest/setup
[win-arm64]: https://pkgs.fluxer.com/desktop/stable/win32/arm64/latest/setup
[mac-dmg]: https://pkgs.fluxer.com/desktop/stable/darwin/arm64/latest/dmg
[flathub]: https://flathub.org/apps/app.fluxer.Fluxer
[android-play]: https://play.google.com/store/apps/details?id=com.fluxer
[android-apk]: https://fluxer.com/download/android
[ios-appstore]: https://apps.apple.com/app/id6761338365
[docs-linux]: https://docs.fluxer.com/downloads/linux-repositories/
[docs-selfhost]: https://docs.fluxer.com/operator/
[docs-requirements]: https://docs.fluxer.com/operator/requirements/
[docs-rexctl]: https://docs.fluxer.com/operator/with-rexctl/
[docs-build]: https://docs.fluxer.com/operator/build-from-source/
[docs-devenv]: https://docs.fluxer.com/development-environment/
[docs-layout]: https://docs.fluxer.com/development-environment/#repository-layout
[docs-contributing]: https://docs.fluxer.com/contributing/
[docs-ai]: https://docs.fluxer.com/contributing/#ai-tools
[docs-conduct]: https://docs.fluxer.com/code-of-conduct/
