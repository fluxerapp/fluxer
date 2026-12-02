# Local User Nicknames Design

## Intent

Add private, desktop-local aliases for users in a Fluxer community. A local alias helps the signed-in user recognize people without changing any server data or affecting what anyone else sees.

## Goals

- Add **Set Nickname** to a guild member's right-click menu.
- Open a small profile-style dialog showing the selected user's real name and a text field labeled **Username**.
- Accept at most 32 characters; saving an empty value clears the local nickname.
- Persist one user-ID-to-nickname map per guild at `~/.config/nickname_<serverID>.conf` and load an existing file when present.
- Keep the selected guild's map in memory and replace it when the selected guild changes.
- When a local nickname exists, render `nickname - [realUserHandle]`; otherwise preserve Fluxer's current name resolution unchanged.

## Non-goals

- No server/API mutation, nickname synchronization, browser persistence, or DM-global nickname namespace.
- No external injection framework or unsupported patch loader.
- No changes to Fluxer's existing community nicknames or friend nicknames.

## Constraints

- Desktop filesystem access must stay in Electron's main process and cross the existing preload bridge.
- Config filenames accept only numeric Fluxer guild IDs; file contents are JSON objects keyed by numeric user IDs.
- Files are written atomically with user-only permissions.
- Verification is limited to focused tests and narrow typechecks; do not run the monorepo-wide test or smoke suite.

## Approaches

1. **Integrated desktop bridge and central formatter (selected).** Add a constrained IPC service, one MobX cache, one context-menu editor, and hook the existing `NicknameUtils` name-resolution choke point. This satisfies the requested file location and covers existing display call sites with minimal duplication.
2. **Renderer local storage.** Simpler but cannot produce `~/.config/nickname_<serverID>.conf`, and it would tie data to Chromium's profile rather than the requested files.
3. **External injected mod.** Technically possible by patching the packaged renderer, but the repository exposes no supported third-party client-plugin API. It would be brittle across Fluxer updates and would still need a privileged filesystem bridge.

## Design

Electron main owns parsing, validation, and atomic reads/writes. The preload exposes only `readLocalNicknames(guildId)` and `writeLocalNickname(guildId, userId, nickname)`; callers cannot choose arbitrary paths. The renderer store reacts to `SelectedGuild.selectedGuildId`, discards stale asynchronous loads, and holds only the active guild's map. `NicknameUtils` applies the local alias after Fluxer's existing display-name resolution so the alias has final display precedence, while the bracketed suffix always uses `user.username` as the real handle.

The guild member context menu shows **Set Nickname** only when the desktop bridge is available. Its dialog shows the user's real display name, a field labeled **Username**, a 32-character limit, and Save/Clear behavior. Browser and DM behavior remains unchanged.

## Failure Behavior

Missing files load as an empty map. Malformed files, invalid IDs, overlong values, and filesystem failures are rejected without exposing arbitrary file access. A selection change during a read cannot install the previous guild's cache.

