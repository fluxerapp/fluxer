# Local User Nicknames Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Add private per-community desktop nicknames that persist in `~/.config` and replace visible Fluxer names with `nickname - [username]`.

**Architecture:** Electron main owns a path-constrained JSON config service exposed through two preload methods. A MobX renderer store caches the active community, while the existing central nickname utility applies the local alias and a guild-member context-menu dialog edits it.

**Tech Stack:** TypeScript, Electron IPC/preload, React, MobX, Vitest, react-hook-form

**Spec:** `docs/superpowers/specs/2026-12-01-local-user-nicknames-design.md`

## Global Constraints

- Nicknames are desktop-local and scoped to numeric Fluxer guild IDs.
- File path is `~/.config/nickname_<serverID>.conf`; JSON keys are numeric user IDs and values are trimmed strings of at most 32 characters.
- No arbitrary renderer filesystem access.
- DMs and the browser client remain unchanged.
- Do not run the monorepo-wide test or smoke suite; use only the focused tests and narrow typechecks named below.

## Review Focus

- A malformed existing config must not install unvalidated data in the renderer cache; Task 1 parser tests reject it.
- A stale read finishing after a guild switch must not replace the new guild's cache; Task 2 store test covers the race.
- Clearing the final nickname must leave an empty valid config without stale entries; Task 1 write/read test covers clearing.
- A 33-character nickname must be rejected at both filesystem and UI boundaries; Task 1 validation and Task 2 form rules cover it.
- Existing Fluxer display behavior must remain byte-for-byte unchanged when no local nickname exists; Task 2 formatter test covers it.

---

### Task 1: Desktop config persistence and IPC

**Files:**
- Create: `fluxer_desktop/src/main/LocalNicknameFiles.ts`
- Create: `fluxer_desktop/src/main/LocalNicknameFiles.test.ts`
- Create: `fluxer_desktop/src/main/LocalNicknameIpc.ts`
- Modify: `fluxer_desktop/src/main/IpcHandlers.ts`
- Modify: `fluxer_desktop/src/preload/index.ts`
- Modify: `fluxer_desktop/src/common/Types.ts`
- Modify: `fluxer_app/src/types/electron.d.ts`

**Interfaces:**
- Consumes: Electron's privileged-renderer guard and `AtomicFile.writeFileAtomically`.
- Produces: `readLocalNicknames(guildId): Promise<Record<string, string>>` and `writeLocalNickname(guildId, userId, nickname): Promise<Record<string, string>>` on `ElectronAPI`.

- [ ] **Step 1: Write focused failing storage tests**

Add tests proving: a missing file returns `{}`; valid JSON round-trips Unicode nicknames; clearing removes one mapping; malformed maps and a 33-character nickname reject; nonnumeric guild/user IDs reject.

- [ ] **Step 2: Run the focused test and confirm RED**

Run: `pnpm --filter fluxer_desktop test -- LocalNicknameFiles.test.ts`
Expected: FAIL because `LocalNicknameFiles` does not exist.

- [ ] **Step 3: Implement the constrained config service and bridge**

Create validated file helpers with signatures `readLocalNicknames(configDirectory: string, guildId: string): Promise<Record<string, string>>` and `writeLocalNickname(configDirectory: string, guildId: string, userId: string, nickname: string | null): Promise<Record<string, string>>`. Keep `registerLocalNicknameIpcHandlers(): void` in the separate Electron-facing module so pure filesystem tests do not load build-time desktop globals. Resolve Linux config from non-empty `XDG_CONFIG_HOME` or `path.join(os.homedir(), '.config')`; use atomic mode `0o600` writes.

- [ ] **Step 4: Run focused storage test and desktop typecheck**

Run: `pnpm --filter fluxer_desktop exec vitest run src/main/LocalNicknameFiles.test.ts && pnpm --filter fluxer_desktop typecheck`
Expected: focused tests PASS and typecheck exits 0.

- [ ] **Step 5: Commit Task 1**

Commit message: `feat(desktop): persist local user nicknames`

### Task 2: Active-guild cache, display formatting, and editor

**Files:**
- Create: `fluxer_app/src/features/user/state/LocalNicknames.ts`
- Create: `fluxer_app/tests/features/user/state/LocalNicknames.test.ts`
- Create: `fluxer_app/src/features/user/utils/LocalNicknameFormat.ts`
- Create: `fluxer_app/tests/features/user/utils/LocalNicknameFormat.test.ts`
- Create: `fluxer_app/src/features/user/components/modals/SetLocalNicknameModal.tsx`
- Create: `fluxer_app/src/features/ui/action_menu/items/LocalNicknameMenuItem.tsx`
- Modify: `fluxer_app/src/features/user/utils/NicknameUtils.ts`
- Modify: `fluxer_app/src/features/ui/action_menu/GuildMemberContextMenu.tsx`

**Interfaces:**
- Consumes: Task 1's `ElectronAPI.readLocalNicknames` and `ElectronAPI.writeLocalNickname` methods.
- Produces: observable `LocalNicknames.get(userId, guildId): string | null`, async `LocalNicknames.set(guildId, userId, nickname): Promise<void>`, and pure `applyLocalNickname(existingDisplayName, nickname, username): string`.

- [ ] **Step 1: Write focused failing formatter and cache tests**

Prove `applyLocalNickname('Existing', 'Funny', 'realUser')` returns `Funny - [realUser]`, a null nickname returns `Existing`, and a delayed old-guild load cannot replace the active guild map.

- [ ] **Step 2: Run the focused tests and confirm RED**

Run: `pnpm exec vitest run --config tsconfigs/vitest.base.mts fluxer_app/src/features/user/utils/LocalNicknameFormat.test.ts fluxer_app/src/features/user/state/LocalNicknames.test.ts`
Expected: FAIL because the formatter and store do not exist.

- [ ] **Step 3: Implement cache and central formatting**

React to `SelectedGuild.selectedGuildId`, keep a monotonically increasing load generation, and apply aliases from `NicknameUtils.getUntruncatedNickname` and `getUntruncatedGuildMemberNickname`. Preserve existing output when the store has no alias.

- [ ] **Step 4: Implement the guild context-menu editor**

Add **Set Nickname** only when the desktop bridge exists. Open a small modal showing the user's real display name above an input labeled **Username**, with `maxLength: 32`; trim on save and treat empty as clear.

- [ ] **Step 5: Run only focused tests and narrow app typecheck**

Run: `pnpm exec vitest run --config tsconfigs/vitest.base.mts fluxer_app/src/features/user/utils/LocalNicknameFormat.test.ts fluxer_app/src/features/user/state/LocalNicknames.test.ts && pnpm --filter fluxer_app typecheck:only`
Expected: focused tests PASS and typecheck exits 0.

- [ ] **Step 6: Commit Task 2**

Commit message: `feat(app): add per-community local nicknames`

