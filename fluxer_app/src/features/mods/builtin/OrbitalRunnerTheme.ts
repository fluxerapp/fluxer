// SPDX-License-Identifier: AGPL-3.0-or-later

export const ORBITAL_RUNNER_THEME_CSS = `/*
 * @name Orbital Runner
 * @description Deep blue glass, a turning star chart, and a thin white outline on whatever you point at. Fan-made and unofficial.
 * @author You
 * @version 1.2
 * @tags dark, sci-fi, destiny, marathon
 */

@import url("https://fonts.googleapis.com/css2?family=Hanken+Grotesk:ital,wght@0,400..800;1,400..800&family=Saira+Semi+Condensed:wght@500;600;700&display=swap");

/* ---------------------------------------------------------------
   CHANGE COLORS HERE. Everything below reads from this block.
   --------------------------------------------------------------- */
html:root:root {
	--or-signal: #c6f432;      /* selected channel, main buttons */
	--or-signal-hover: #d9ff57;
	--or-on-signal: #0a1114;   /* text on top of the signal color */
	--or-gold: #e6bb4c;        /* mentions, unread counts */
	--or-arc: #7fd2e6;         /* links */
	--or-solar: #ff6a45;       /* danger, muted */
	--or-void: #b197ec;        /* @everyone, special */

	--or-deep: #050b1a;        /* server rail */
	--or-hull: #0a1530;        /* channel list */
	--or-field: #0c1a3a;       /* chat */
	--or-raised: #14264d;      /* cards, inputs, menus */
	--or-lifted: #1d3566;
	--or-glass: #35639f;       /* the bright end of the glass gradients */

	--or-outline: #f5f9ff;     /* the hover outline */
	--or-outline-width: 1px;
	--or-outline-gap: 2px;     /* space between a thing and its outline */

	--or-line: rgba(170, 203, 255, 0.18);

	--or-bone: #ecf1ea;        /* main text */
	--or-ash: #a9b9d6;         /* quiet text */

	--or-display: "Saira Semi Condensed", "Arial Narrow", sans-serif;
	--or-body: "Hanken Grotesk", "Helvetica Neue", Arial, sans-serif;

	--or-orbit: 120s;          /* time for one full turn; bigger is slower */
	--or-motion: running;      /* change to paused to stop the star chart */
}

/* ---- Fluxer's own variables ---- */
html:root:root {
	--font-sans: var(--or-body);

	--background-primary: var(--or-deep);
	--background-secondary: var(--or-hull);
	--background-secondary-lighter: var(--or-field);
	--background-secondary-alt: var(--or-raised);
	--background-tertiary: var(--or-raised);
	--background-channel-header: var(--or-field);
	--background-header-primary: var(--or-raised);
	--background-header-secondary: var(--or-raised);
	--background-header-primary-hover: var(--or-lifted);
	--background-textarea: var(--or-raised);
	--guild-list-foreground: var(--or-raised);
	--guilds-layout-item-bg: var(--or-raised);
	--form-surface-background: var(--or-deep);
	--panel-control-bg: var(--or-raised);
	--panel-control-border: var(--or-line);
	--panel-control-divider: var(--or-line);

	--background-modifier-hover: rgba(170, 203, 255, 0.09);
	--background-modifier-selected: rgba(170, 203, 255, 0.16);
	--background-modifier-accent: var(--or-line);
	--background-modifier-accent-focus: rgba(170, 203, 255, 0.28);
	--border-color: var(--or-line);
	--border-color-hover: rgba(170, 203, 255, 0.3);
	--border-color-focus: var(--or-signal);
	--user-area-divider-color: var(--or-line);
	--focus-primary: var(--or-signal);

	--text-primary: var(--or-bone);
	--text-chat: #e0e8f5;
	--text-secondary: #d2ddf0;
	--text-primary-muted: #bccae2;
	--text-chat-muted: #bccae2;
	--text-tertiary: var(--or-ash);
	--text-tertiary-muted: #9aabca;
	--text-tertiary-secondary: #93a5c6;
	--text-link: var(--or-arc);
	--text-selection: rgba(198, 244, 50, 0.3);

	--brand-primary: var(--or-signal);
	--brand-secondary: var(--or-signal-hover);
	--brand-primary-light: var(--or-signal);
	--brand-primary-foreground: var(--or-signal);
	--brand-primary-fill: var(--or-on-signal);
	--brand-primary-light-fill: var(--or-on-signal);
	--brand-tint: rgba(198, 244, 50, 0.13);
	--brand-tint-hover: rgba(198, 244, 50, 0.2);
	--brand-tint-border: rgba(198, 244, 50, 0.55);
	--text-on-brand-primary: var(--or-on-signal);
	--text-on-brand-primary-light: var(--or-on-signal);
	--text-on-brand-tint: var(--or-signal);

	--button-primary-fill: var(--or-signal);
	--button-primary-active-fill: var(--or-signal-hover);
	--button-primary-text: var(--or-on-signal);
	--button-danger-fill: #d8401f;
	--button-danger-active-fill: #b93314;

	--control-button-hover-bg: var(--or-lifted);
	--control-button-active-bg: var(--or-lifted);
	--control-button-danger-text: var(--or-solar);
	--control-button-danger-hover-bg: rgba(255, 106, 69, 0.18);

	--status-online: #8fd14a;
	--status-idle: var(--or-gold);
	--status-dnd: #e2502c;
	--status-danger: #e2502c;
	--accent-purple: var(--or-void);

	--markup-mention-text: var(--or-gold);
	--markup-mention-fill: rgba(230, 187, 76, 0.16);
	--markup-mention-border: rgba(230, 187, 76, 0.4);
	--markup-interactive-hover-text: var(--or-gold);
	--markup-interactive-hover-fill: rgba(230, 187, 76, 0.28);
	--markup-everyone-text: var(--or-void);
	--markup-everyone-fill: rgba(177, 151, 236, 0.16);
	--markup-everyone-border: rgba(177, 151, 236, 0.4);

	--scrollbar-thumb-bg: rgba(170, 203, 255, 0.24);
	--scrollbar-thumb-bg-hover: rgba(170, 203, 255, 0.45);

	/* Hard edges. Avatars stay round because they use --radius-full. */
	--radius-sm: 1px;
	--radius-md: 2px;
	--radius-lg: 2px;
	--radius-xl: 3px;
	--radius-2xl: 3px;
	--footer-box-radius: 2px;
	--media-border-radius: 2px;
}

/* ---- Server rail: square tiles ---- */
[data-flx="app.guilds-layout.guild-list.guild-list-scroller-wrapper"],
[data-flx="app.guilds-layout.guild-list.guild-list-scroll-container"] {
	background: linear-gradient(180deg, var(--or-hull), var(--or-deep) 70%);
}

[data-flx="app.sidebar-nav.guild-list-item-presentation.guild-icon"],
[data-flx="app.sidebar-nav.fluxer-button.fluxer-button-icon"],
[data-flx="app.sidebar-nav.favorites-button.fluxer-button-icon"] {
	border-radius: 0 !important;
	font-family: var(--or-display);
	font-weight: 700;
}

[data-flx="app.sidebar-nav.discovery-button.div--2"],
[data-flx="app.sidebar-nav.add-guild-button.div--2"],
[data-flx="app.sidebar-nav.download-button.div--2"] {
	border-radius: 0 !important;
	border: 1px solid var(--or-line);
}

[data-flx="app.sidebar-nav.guild-list-item-presentation.guild-indicator-bar"] {
	border-radius: 0;
	background-color: var(--or-signal);
}

/* ---- Glass: a frosted band across the top, and lit panels below it ---- */
[data-flx="app.guild-header.header-wrapper"],
[data-flx="channel.channel-header.header-wrapper"] {
	background:
		linear-gradient(180deg, rgba(255, 255, 255, 0.2) 0 1px, rgba(255, 255, 255, 0.09) 1px, transparent 55%),
		linear-gradient(180deg, color-mix(in srgb, var(--or-glass) 78%, var(--or-hull)), color-mix(in srgb, var(--or-glass) 42%, var(--or-hull))) !important;
	--text-tertiary: #d0dcf2;
	--text-tertiary-muted: #d0dcf2;
	--text-primary-muted: #e2eafa;
}

:is([data-flx="app.guild-header.header-wrapper"], [data-flx="channel.channel-header.header-wrapper"]) [data-flx="app.native-drag-region.native-drag-region-inner.native-drag-region"],
[data-flx="channel.member-list-container.member-list-scroller"],
[data-flx="app.channel-list-content.channel-list-scroller"] {
	background: transparent !important;
}

[data-flx="channel.member-list-container.member-list-container"] {
	background: linear-gradient(190deg, color-mix(in srgb, var(--or-glass) 34%, var(--or-hull)), var(--or-hull) 38%, var(--or-deep));
}

[data-flx="app.guild-sidebar.guild-navbar"] {
	background: linear-gradient(170deg, color-mix(in srgb, var(--or-glass) 34%, var(--or-hull)), var(--or-hull) 38%, var(--or-deep));
}

[data-flx="channel.lexical-channel-textarea-content.textarea-outer"],
[data-flx="app.user-area.user-area-inner.section"],
[data-flx="channel.message-search-bar.message-search-bar.input-container"] {
	background: linear-gradient(180deg, rgba(190, 215, 255, 0.17), rgba(120, 165, 240, 0.06)), color-mix(in srgb, var(--or-raised) 72%, transparent);
	box-shadow: inset 0 1px 0 rgba(255, 255, 255, 0.14);
	backdrop-filter: blur(10px);
}

/* ---- Channel list ---- */
[data-flx="app.guild-header.guild-name"] {
	font-family: var(--or-display);
	font-size: 1.1875rem;
	font-weight: 700;
	letter-spacing: 0.01em;
}

[data-flx="app.channel-item-content.category-name"],
[data-flx="channel.member-list-group-header.label"],
[data-flx="channel.member-list-group-header.separator"],
[data-flx="channel.member-list-group-header.count"] {
	font-family: var(--or-display);
	font-weight: 600;
}

[data-flx="app.generic-channel-item.long-pressable.click"],
[data-flx="app.generic-channel-item.focus-target"] {
	border-radius: 0;
}

/* The open channel is a solid signal block. This is the one loud thing. */
[data-flx="app.generic-channel-item.long-pressable.click"][class*="channelItemSelected"] {
	--text-primary: var(--or-on-signal);
	--text-secondary: var(--or-on-signal);
	--text-tertiary: var(--or-on-signal);
	--text-tertiary-muted: var(--or-on-signal);
	--text-primary-muted: var(--or-on-signal);
	--surface-interactive-selected-color: var(--or-on-signal);
	background-color: var(--or-signal) !important;
	color: var(--or-on-signal) !important;
	font-weight: 700;
}

[data-flx="app.generic-channel-item.long-pressable.click"][class*="channelItemSelected"] :is(svg, span, button) {
	color: var(--or-on-signal);
}

[data-flx="app.channel-item.unread-indicator"] {
	border-radius: 0;
	background-color: var(--or-gold);
}

[data-flx="ui.mention-badge.badge"] {
	border-radius: 1px;
	background-color: var(--or-gold);
	color: var(--or-on-signal);
	font-weight: 800;
}

/* ---- Chat: orbit chart in the lower right, two ring sets turning opposite ways ---- */
[data-flx="channel.channel-chat-layout.container"] {
	position: relative;
	background-color: var(--or-field);
	background-image:
		radial-gradient(ellipse 75% 60% at 78% 100%, color-mix(in srgb, var(--or-glass) 55%, transparent), transparent),
		linear-gradient(165deg, transparent 40%, color-mix(in srgb, var(--or-deep) 75%, transparent)),
		url("data:image/svg+xml,%3Csvg xmlns='http://www.w3.org/2000/svg' width='760' height='760' viewBox='0 0 760 760' fill='none' stroke='%23b4cfff' stroke-opacity='.15'%3E%3Cpath d='M560 60V760M60 560H760'/%3E%3C/svg%3E");
	background-repeat: no-repeat;
	background-position: 0 0, 0 0, right bottom;
}

[data-flx="channel.channel-chat-layout.container"]::before,
[data-flx="channel.channel-chat-layout.container"]::after {
	content: "";
	position: absolute;
	z-index: -1;
	pointer-events: none;
	background-repeat: no-repeat;
}

[data-flx="channel.channel-chat-layout.container"]::before {
	width: 960px;
	height: 960px;
	right: -280px;
	bottom: -280px;
	background-image: url("data:image/svg+xml,%3Csvg xmlns='http://www.w3.org/2000/svg' width='960' height='960' viewBox='0 0 960 960' fill='none' stroke='%23b4cfff' stroke-opacity='.15'%3E%3Ccircle cx='480' cy='480' r='330'/%3E%3Ccircle cx='480' cy='480' r='470' stroke-dasharray='70 14'/%3E%3Ccircle cx='246.7' cy='246.7' r='5' fill='%23b4cfff' fill-opacity='0.42' stroke='none'/%3E%3Ccircle cx='220.0' cy='276.8' r='2' fill='%23b4cfff' fill-opacity='0.42' stroke='none'/%3E%3Ccircle cx='319.3' cy='38.3' r='3.5' fill='%23b4cfff' fill-opacity='0.42' stroke='none'/%3E%3Ccircle cx='439.0' cy='948.2' r='4' fill='%23b4cfff' fill-opacity='0.42' stroke='none'/%3E%3C/svg%3E");
}

[data-flx="channel.channel-chat-layout.container"]::after {
	width: 450px;
	height: 450px;
	right: -25px;
	bottom: -25px;
	background-image: url("data:image/svg+xml,%3Csvg xmlns='http://www.w3.org/2000/svg' width='450' height='450' viewBox='0 0 450 450' fill='none' stroke='%23b4cfff' stroke-opacity='.15'%3E%3Ccircle cx='225' cy='225' r='120'/%3E%3Ccircle cx='225' cy='225' r='215' stroke-dasharray='2 9'/%3E%3Ccircle cx='140.1' cy='140.1' r='3.5' fill='%23b4cfff' fill-opacity='0.42' stroke='none'/%3E%3Ccircle cx='225.0' cy='10.0' r='3' fill='%23b4cfff' fill-opacity='0.42' stroke='none'/%3E%3Ccircle cx='316.9' cy='302.1' r='3' fill='%23c6f432' fill-opacity='.7' stroke='none'/%3E%3C/svg%3E");
}

[data-flx="channel.divider.text"] {
	font-family: var(--or-display);
	font-weight: 600;
	color: var(--or-ash);
}

[data-flx="channel.channel-header.channel-name--8"] {
	font-family: var(--or-display);
	font-size: 1.1875rem;
	font-weight: 700;
}

[data-flx="channel.message.article.alt-click"][data-flx-mentioned="true"] {
	background-color: rgba(230, 187, 76, 0.11) !important;
	border-inline-start-color: var(--or-gold) !important;
}

/* ---- Message box and user panel ---- */
[data-flx="channel.lexical-channel-textarea-content.textarea-outer"],
[data-flx="app.user-area.user-area-inner.section"] {
	border-radius: 0;
	border: 1px solid var(--or-line);
}

[data-flx="channel.lexical-channel-textarea-content.textarea-outer"]:focus-within {
	border-color: var(--or-signal);
}

[data-flx="channel.message-search-bar.message-search-bar.input-container"],
[data-flx="channel.message-reactions.message-reaction-item.reaction-button.click"],
[data-flx="channel.message-reactions.message-reaction-item.div--3"] {
	border-radius: 0;
}

/* Plain mentions go gold. Role mentions keep their own role color. */
html:root [data-flx^="messaging.markdown.renderers.mention-renderer."]:not([style]) {
	--mention-color: var(--or-gold);
}

/* ---------------------------------------------------------------
   HOVER OUTLINE. Icons and buttons get a small gap. Rows that touch
   the edge of their panel get the line just inside instead.
   --------------------------------------------------------------- */
html:root :is(button, [role="button"], [role="tab"]):not(:disabled, [aria-disabled="true"]):hover,
html:root [data-flx="app.sidebar-nav.guild-list-item-presentation.guild-list-item.click"]:hover [data-flx="app.sidebar-nav.guild-list-item-presentation.relative"],
html:root [data-flx="app.sidebar-nav.fluxer-button.fluxer-button.select"]:hover [data-flx="app.sidebar-nav.fluxer-button.relative"],
html:root [data-flx="app.sidebar-nav.favorites-button.fluxer-button.select"]:hover [data-flx="app.sidebar-nav.favorites-button.relative"],
html:root [data-flx^="app.sidebar-nav."]:hover > :is(
	[data-flx="app.sidebar-nav.discovery-button.div--2"],
	[data-flx="app.sidebar-nav.add-guild-button.div--2"],
	[data-flx="app.sidebar-nav.download-button.div--2"]
) {
	outline: var(--or-outline-width) solid var(--or-outline);
	outline-offset: var(--or-outline-gap);
}

html:root :is(
	[data-flx="app.generic-channel-item.long-pressable.click"],
	[data-flx="app.voice-participant-item.participant-row.click"],
	[data-flx="channel.member-list-item.focus-ring-wrapper"],
	[data-flx="app.guild-header-shell.button.context-menu-wrapper"],
	[data-flx^="app.settings-modal-layout.settings-modal-sidebar-item.button"],
	[role="option"],
	[role^="menuitem"]
):not([aria-disabled="true"]):hover {
	outline: var(--or-outline-width) solid var(--or-outline);
	outline-offset: calc(-1 * var(--or-outline-width));
}

html:root :is(
	[data-flx="app.generic-channel-item.long-pressable.click"]:not([class*="channelItemSelected"]),
	[data-flx="app.voice-participant-item.participant-row.click"],
	[data-flx="channel.member-list-item.focus-ring-wrapper"]
):hover {
	background: linear-gradient(180deg, rgba(200, 222, 255, 0.24), rgba(120, 165, 240, 0.08));
}

html:root :is(
	[data-flx="channel.member-list-item.focus-ring-wrapper"],
	[data-flx="app.voice-participant-item.participant-row.click"],
	[data-flx^="app.user-area.user-area-inner."],
	[data-flx^="app.settings-modal-layout.settings-modal-sidebar-item.button"]
),
html:root [data-flx="channel.channel-header.header-right-section"] button,
html:root [data-flx="channel.channel-chat-layout.textarea-area"] button {
	border-radius: 0;
}

/* Whole-width hit areas, and buttons that are really just text, stay plain. */
html:root:root:root:root :is(
	[data-flx="app.sidebar-nav.guild-list-item-presentation.guild-list-item.click"],
	[data-flx="app.sidebar-nav.fluxer-button.fluxer-button.select"],
	[data-flx="app.sidebar-nav.favorites-button.fluxer-button.select"],
	[data-flx="app.sidebar-nav.discovery-button.button.click"],
	[data-flx="app.sidebar-nav.add-guild-button.button.add-guild"],
	[data-flx="app.sidebar-nav.download-button.button.download"],
	[data-flx="app.generic-channel-item.focus-target"],
	[data-flx="channel.channel-header.topic-button.push"],
	[data-flx^="channel.message-username."],
	[data-flx^="messaging.markdown.renderers."],
	[data-flx="channel.member-list-group-header"],
	[data-flx="ui.form.combobox.trigger-button"]
):hover {
	outline: none;
	animation: none;
}

/* ---------------------------------------------------------------
   MOTION. Off when Fluxer's reduced motion setting is on, and the
   star chart pauses whenever the Fluxer window is not in front.
   --------------------------------------------------------------- */
@keyframes or-turn {
	to { transform: rotate(360deg); }
}

@keyframes or-lock-on {
	from { box-shadow: inset 304px 0 0 var(--or-hull); }
}

@keyframes or-target {
	from { outline-color: transparent; outline-offset: 8px; }
}

@keyframes or-ping {
	50% { filter: brightness(1.45); }
}

html:not(.reduced-motion) [data-flx="channel.channel-chat-layout.container"]::before {
	animation: or-turn var(--or-orbit) linear infinite paused;
}

html:not(.reduced-motion) [data-flx="channel.channel-chat-layout.container"]::after {
	animation: or-turn calc(var(--or-orbit) * 0.6) linear infinite reverse paused;
}

html.window-focused:not(.reduced-motion) [data-flx="channel.channel-chat-layout.container"]::before,
html.window-focused:not(.reduced-motion) [data-flx="channel.channel-chat-layout.container"]::after {
	animation-play-state: var(--or-motion);
}

/* Opening a channel: the lime block snaps in from the left. */
html:not(.reduced-motion) [data-flx="app.generic-channel-item.long-pressable.click"][class*="channelItemSelected"] {
	animation: or-lock-on 220ms cubic-bezier(0.2, 0.9, 0.25, 1);
}

/* The outline closes in on the thing you point at. */
html:not(.reduced-motion) :is(button, [role="button"], [role="tab"]):not(:disabled, [aria-disabled="true"], [role="switch"], [class*="channelItemSelected"], [data-flx="app.generic-channel-item.long-pressable.click"]):hover,
html:not(.reduced-motion) [data-flx^="app.sidebar-nav."]:hover > :is(
	[data-flx="app.sidebar-nav.guild-list-item-presentation.relative"],
	[data-flx="app.sidebar-nav.fluxer-button.relative"],
	[data-flx="app.sidebar-nav.favorites-button.relative"],
	[data-flx="app.sidebar-nav.discovery-button.div--2"],
	[data-flx="app.sidebar-nav.add-guild-button.div--2"],
	[data-flx="app.sidebar-nav.download-button.div--2"]
) {
	animation: or-target 140ms cubic-bezier(0.2, 0.9, 0.25, 1);
}

/* A new unread count flashes three times, then stays still. */
html:not(.reduced-motion) [data-flx="ui.mention-badge.badge"] {
	animation: or-ping 600ms ease-in-out 3;
}

/* Clicking into the message box draws a lime line across the top. */
[data-flx="channel.lexical-channel-textarea-content.textarea-outer"]::before {
	content: "";
	position: absolute;
	inset: -1px -1px auto;
	height: 2px;
	background: var(--or-signal);
	transform: scaleX(0);
	transform-origin: left;
	pointer-events: none;
}

[data-flx="channel.lexical-channel-textarea-content.textarea-outer"]:focus-within::before {
	transform: scaleX(1);
}

html:not(.reduced-motion) [data-flx="channel.lexical-channel-textarea-content.textarea-outer"]::before {
	transition: transform 320ms cubic-bezier(0.2, 0.9, 0.25, 1);
}
`;
