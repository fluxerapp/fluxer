# XUSCORD

XUSCORD is a derivative work of [Fluxer](https://github.com/fluxerapp/fluxer)
(Copyright Fluxer Platform AB and contributors), modified and rebranded.

## Licensing

- Source code: **AGPL-3.0-or-later**, same as upstream. See [LICENSE](./LICENSE).
  Original copyright notices and SPDX headers are kept. If you run a modified
  XUSCORD as a network service, you must offer its complete source to its users.
- XUSCORD artwork (logo, wordmark, web icons in `fluxer_static/web` and
  `fluxer_static/marketing/branding`) was created for this project and is
  offered under CC BY-SA 4.0, like the files it replaced.
- The "Fluxer" name and logo are not licensed for use (see `fluxer_static/LICENSE`).
  The original Fluxer logo and artwork were removed from the web app.
- Third-party components keep their own licenses (`fluxer_static/THIRD_PARTY_LICENSES.md`).

## Changes so far (phase 1, web app)

- Product name `XUSCORD` (`ProductConstants.ts`, `index.html`, web manifest).
- Brand color `#5865F2` (default accent, theme hue, setup wizard, admin preview).
- New logo, wordmark and favicons: blue X mark on black.
- Not yet changed: translated strings that mention "Fluxer" literally, desktop
  (Electron) icons and `appId`, docs site, Linux packaging, Android client
  (separate upstream repo `fluxerapp/flutter_client`), badges, API avatar defaults.

## Not verified

The build tooling (pnpm, Rust) could not be run in the environment where these
changes were made. Run `pnpm install && pnpm typecheck` and `pnpm dev` before relying on them.
