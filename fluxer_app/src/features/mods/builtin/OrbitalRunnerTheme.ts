// SPDX-License-Identifier: AGPL-3.0-or-later

export const ORBITAL_RUNNER_THEME_CSS = `/*
 * @name Orbital Runner
 * @description Destiny-style star chart calm with Marathon-style hard-edged signal color. Fan-made and unofficial.
 * @author You
 * @version 1.1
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

	--or-deep: #070d10;        /* server rail */
	--or-hull: #0c1519;        /* channel list */
	--or-field: #101c21;       /* chat */
	--or-raised: #182830;      /* cards, inputs, menus */
	--or-lifted: #21353e;
	--or-line: rgba(168, 206, 212, 0.17);

	--or-bone: #ecf1ea;        /* main text */
	--or-ash: #a3b5b8;         /* quiet text */

	--or-display: "Saira Semi Condensed", "Arial Narrow", sans-serif;
	--or-body: "Hanken Grotesk", "Helvetica Neue", Arial, sans-serif;
	--or-cut: 10px;            /* size of the cut corners */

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

	--background-modifier-hover: rgba(168, 206, 212, 0.09);
	--background-modifier-selected: rgba(168, 206, 212, 0.16);
	--background-modifier-accent: var(--or-line);
	--background-modifier-accent-focus: rgba(168, 206, 212, 0.28);
	--border-color: var(--or-line);
	--border-color-hover: rgba(168, 206, 212, 0.3);
	--border-color-focus: var(--or-signal);
	--user-area-divider-color: var(--or-line);
	--focus-primary: var(--or-signal);

	--text-primary: var(--or-bone);
	--text-chat: #dfe7e2;
	--text-secondary: #d3dddb;
	--text-primary-muted: #bccac9;
	--text-chat-muted: #bccac9;
	--text-tertiary: var(--or-ash);
	--text-tertiary-muted: #94a7ab;
	--text-tertiary-secondary: #8b9fa3;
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

	--scrollbar-thumb-bg: rgba(168, 206, 212, 0.24);
	--scrollbar-thumb-bg-hover: rgba(168, 206, 212, 0.45);

	/* Hard edges. Avatars stay round because they use --radius-full. */
	--radius-sm: 1px;
	--radius-md: 2px;
	--radius-lg: 2px;
	--radius-xl: 3px;
	--radius-2xl: 3px;
	--footer-box-radius: 2px;
	--media-border-radius: 2px;
}

/* ---- Server rail: cut-corner tiles ---- */
[data-flx="app.guilds-layout.guild-list.guild-list-scroller-wrapper"],
[data-flx="app.guilds-layout.guild-list.guild-list-scroll-container"] {
	background-color: var(--or-deep);
}

[data-flx="app.sidebar-nav.guild-list-item-presentation.guild-icon"],
[data-flx="app.sidebar-nav.fluxer-button.fluxer-button-icon"],
[data-flx="app.sidebar-nav.favorites-button.fluxer-button-icon"] {
	border-radius: 0 !important;
	clip-path: polygon(0 0, calc(100% - var(--or-cut)) 0, 100% var(--or-cut), 100% 100%, var(--or-cut) 100%, 0 calc(100% - var(--or-cut)));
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
	clip-path: polygon(0 0, 100% 0, 100% calc(100% - var(--or-cut)), calc(100% - var(--or-cut)) 100%, 0 100%);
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
	background-image: url("data:image/svg+xml,%3Csvg xmlns='http://www.w3.org/2000/svg' width='760' height='760' viewBox='0 0 760 760' fill='none' stroke='%23a8ced4' stroke-opacity='.15'%3E%3Cpath d='M560 60V760M60 560H760'/%3E%3C/svg%3E");
	background-repeat: no-repeat;
	background-position: right bottom;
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
	background-image: url("data:image/svg+xml,%3Csvg xmlns='http://www.w3.org/2000/svg' width='960' height='960' viewBox='0 0 960 960' fill='none' stroke='%23a8ced4' stroke-opacity='.15'%3E%3Ccircle cx='480' cy='480' r='330'/%3E%3Ccircle cx='480' cy='480' r='470' stroke-dasharray='70 14'/%3E%3Ccircle cx='246.7' cy='246.7' r='5' fill='%23a8ced4' fill-opacity='0.42' stroke='none'/%3E%3Ccircle cx='220.0' cy='276.8' r='2' fill='%23a8ced4' fill-opacity='0.42' stroke='none'/%3E%3Ccircle cx='319.3' cy='38.3' r='3.5' fill='%23a8ced4' fill-opacity='0.42' stroke='none'/%3E%3Ccircle cx='439.0' cy='948.2' r='4' fill='%23a8ced4' fill-opacity='0.42' stroke='none'/%3E%3C/svg%3E");
}

[data-flx="channel.channel-chat-layout.container"]::after {
	width: 450px;
	height: 450px;
	right: -25px;
	bottom: -25px;
	background-image: url("data:image/svg+xml,%3Csvg xmlns='http://www.w3.org/2000/svg' width='450' height='450' viewBox='0 0 450 450' fill='none' stroke='%23a8ced4' stroke-opacity='.15'%3E%3Ccircle cx='225' cy='225' r='120'/%3E%3Ccircle cx='225' cy='225' r='215' stroke-dasharray='2 9'/%3E%3Ccircle cx='140.1' cy='140.1' r='3.5' fill='%23a8ced4' fill-opacity='0.42' stroke='none'/%3E%3Ccircle cx='225.0' cy='10.0' r='3' fill='%23a8ced4' fill-opacity='0.42' stroke='none'/%3E%3Ccircle cx='316.9' cy='302.1' r='3' fill='%23c6f432' fill-opacity='.7' stroke='none'/%3E%3C/svg%3E");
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
   MOTION. Off when Fluxer's reduced motion setting is on, and the
   star chart pauses whenever the Fluxer window is not in front.
   --------------------------------------------------------------- */
@keyframes or-turn {
	to { transform: rotate(360deg); }
}

@keyframes or-lock-on {
	from { clip-path: polygon(0 0, 0 0, 0 calc(100% - var(--or-cut)), 0 100%, 0 100%); }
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
