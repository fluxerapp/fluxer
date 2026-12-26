// SPDX-License-Identifier: AGPL-3.0-or-later

export const UPLINK_THEME_CSS = `/*
 * @name Uplink
 * @description Marathon-style signal graphics with a hint of cyberpunk. Animated. Fan-made and unofficial.
 * @author You
 * @version 1.0
 * @tags dark, neon, animated, marathon, cyberpunk
 */

@import url("https://fonts.googleapis.com/css2?family=Chakra+Petch:ital,wght@0,400;0,500;0,600;0,700;1,400&family=Krona+One&display=swap");

/* ---------------------------------------------------------------
   CHANGE THINGS HERE. Everything below reads from this block.
   --------------------------------------------------------------- */
html:root:root {
	--up-acid: #c2fe0b;        /* server rail, open channel, buttons */
	--up-acid-hover: #d8ff57;
	--up-ink: #060607;         /* darkest panels */
	--up-on-acid: #060607;     /* text on acid */
	--up-acid-text: #c2fe0b;   /* acid used as text on black */
	--up-pink: #ff1f7a;        /* mentions, glitch */
	--up-cyan: #19e3ff;        /* links, glitch */

	--up-hull: #0b0b0d;        /* channel list */
	--up-field: #111114;       /* chat */
	--up-raised: #1c1c21;      /* cards, inputs, menus */
	--up-lifted: #2a2a31;
	--up-line: rgba(255, 255, 255, 0.16);
	--up-white: #f6f7f2;
	--up-ash: #a9aaad;

	--up-display: "Krona One", "Arial Black", sans-serif;
	--up-body: "Chakra Petch", "Bahnschrift", Arial, sans-serif;

	--up-motion: running;      /* paused stops the background movement */
	--up-glitch: 9s;           /* how often the server name glitches */
	--up-scan: 11s;            /* time for the scan line to cross the chat */
}

html:root:root {
	--font-sans: var(--up-body);

	--background-primary: var(--up-ink);
	--background-secondary: var(--up-hull);
	--background-secondary-lighter: var(--up-field);
	--background-secondary-alt: var(--up-raised);
	--background-tertiary: var(--up-raised);
	--background-channel-header: var(--up-field);
	--background-header-primary: var(--up-raised);
	--background-header-secondary: var(--up-raised);
	--background-header-primary-hover: var(--up-lifted);
	--background-textarea: var(--up-raised);
	--guild-list-foreground: var(--up-raised);
	--form-surface-background: var(--up-ink);
	--panel-control-bg: var(--up-raised);
	--panel-control-border: var(--up-line);
	--panel-control-divider: var(--up-line);

	--background-modifier-hover: rgba(255, 255, 255, 0.08);
	--background-modifier-selected: rgba(255, 255, 255, 0.15);
	--background-modifier-accent: var(--up-line);
	--background-modifier-accent-focus: rgba(255, 255, 255, 0.28);
	--border-color: var(--up-line);
	--border-color-hover: rgba(255, 255, 255, 0.3);
	--border-color-focus: var(--up-acid);
	--user-area-divider-color: var(--up-line);
	--focus-primary: var(--up-acid);

	--text-primary: var(--up-white);
	--text-chat: #e9eae5;
	--text-secondary: #dcddd9;
	--text-primary-muted: #c4c5c5;
	--text-chat-muted: #c4c5c5;
	--text-tertiary: var(--up-ash);
	--text-tertiary-muted: #a0a1a5;
	--text-tertiary-secondary: #97989c;
	--text-link: var(--up-cyan);
	--text-selection: rgba(255, 31, 122, 0.45);

	--brand-primary: var(--up-acid);
	--brand-secondary: var(--up-acid-hover);
	--brand-primary-light: var(--up-acid);
	--brand-primary-foreground: var(--up-acid);
	--brand-primary-fill: var(--up-on-acid);
	--brand-primary-light-fill: var(--up-on-acid);
	--brand-tint: rgba(194, 254, 11, 0.13);
	--brand-tint-hover: rgba(194, 254, 11, 0.2);
	--brand-tint-border: var(--up-acid);
	--text-on-brand-primary: var(--up-on-acid);
	--text-on-brand-primary-light: var(--up-on-acid);
	--text-on-brand-tint: var(--up-acid);

	--button-primary-fill: var(--up-acid);
	--button-primary-active-fill: var(--up-acid-hover);
	--button-primary-text: var(--up-on-acid);
	--button-danger-fill: #e0125f;
	--button-danger-active-fill: #b80d4d;
	--control-button-hover-bg: var(--up-lifted);
	--control-button-active-bg: var(--up-lifted);
	--control-button-danger-text: #ff5a9b;
	--control-button-danger-hover-bg: rgba(255, 31, 122, 0.2);

	--status-online: var(--up-acid);
	--status-idle: #ffb01f;
	--status-dnd: #f0246f;
	--status-danger: #f0246f;

	--message-mention-color: var(--up-pink);
	--markup-mention-fill: rgba(255, 31, 122, 0.2);
	--markup-mention-border: rgba(255, 31, 122, 0.5);
	--markup-interactive-hover-text: #ffffff;
	--markup-interactive-hover-fill: var(--up-pink);

	--scrollbar-thumb-bg: rgba(255, 255, 255, 0.24);
	--scrollbar-thumb-bg-hover: var(--up-acid);

	--radius-sm: 0px;
	--radius-md: 0px;
	--radius-lg: 0px;
	--radius-xl: 0px;
	--radius-2xl: 0px;
	--footer-box-radius: 0px;
	--media-border-radius: 0px;
}

/* ---- Server rail: one flat acid slab ---- */
[data-flx="app.guilds-layout.guild-list.guild-list-scroller-wrapper"] {
	--text-primary: var(--up-ink);
	--guild-badge-surface: var(--up-acid);
	--background-modifier-hover: var(--up-ink);
}

[data-flx="app.guilds-layout.guild-list.guild-list-scroller-wrapper"],
[data-flx="app.guilds-layout.guild-list.guild-list-scroll-container"] {
	background-color: var(--up-acid);
}

[data-flx="app.sidebar-nav.guild-list-item-presentation.guild-icon"],
[data-flx="app.sidebar-nav.fluxer-button.fluxer-button-icon"],
[data-flx="app.sidebar-nav.favorites-button.fluxer-button-icon"] {
	border-radius: 0 !important;
	background-color: var(--up-ink);
	color: var(--up-acid-text);
	font-family: var(--up-display);
	font-size: 0.8125rem;
}

[data-flx="app.sidebar-nav.guild-list-item-presentation.guild-icon"][class*="guildIconSelected"],
[data-flx="app.sidebar-nav.fluxer-button.fluxer-button-icon"][class*="Selected"],
[data-flx="app.sidebar-nav.favorites-button.fluxer-button-icon"][class*="Selected"] {
	background-color: #ffffff !important;
	color: var(--up-ink) !important;
}

[data-flx="app.sidebar-nav.voice-badge.div--2"] {
	background-color: var(--up-ink);
	color: var(--up-acid-text);
}

[data-flx="app.sidebar-nav.discovery-button.div--2"],
[data-flx="app.sidebar-nav.add-guild-button.div--2"],
[data-flx="app.sidebar-nav.download-button.div--2"] {
	border-radius: 0 !important;
	border: 2px solid var(--up-ink);
	color: var(--up-ink);
}

[data-flx="app.sidebar-nav.guild-list-item-presentation.guild-indicator-bar"] {
	border-radius: 0;
	background-color: var(--up-ink);
}

[data-flx="ui.mention-badge.badge"] {
	border-radius: 0;
	background-color: #e0125f;
	color: #ffffff;
	font-weight: 700;
}

/* ---- Channel list ---- */
[data-flx="app.guild-header.guild-name"] {
	font-family: var(--up-display);
	font-size: 0.9375rem;
	font-weight: 400;
}

[data-flx="app.channel-item-content.category-name"],
[data-flx="channel.member-list-group-header.label"],
[data-flx="channel.member-list-group-header.separator"],
[data-flx="channel.member-list-group-header.count"] {
	font-weight: 700;
	color: var(--up-white);
}

[data-flx="app.generic-channel-item.long-pressable.click"],
[data-flx="app.generic-channel-item.focus-target"] {
	border-radius: 0;
}

[data-flx="app.generic-channel-item.long-pressable.click"][class*="channelItemSelected"] {
	--text-primary: var(--up-on-acid);
	--text-secondary: var(--up-on-acid);
	--text-tertiary: var(--up-on-acid);
	--text-tertiary-muted: var(--up-on-acid);
	--text-primary-muted: var(--up-on-acid);
	--surface-interactive-selected-color: var(--up-on-acid);
	position: relative;
	/* Runs back to the rail so the open channel reads as part of the slab */
	margin-inline-start: 0;
	padding-inline-start: 1rem;
	background-color: var(--up-acid) !important;
	color: var(--up-on-acid) !important;
	font-weight: 700;
}

[data-flx="app.generic-channel-item.long-pressable.click"][class*="channelItemSelected"] :is(svg, span, button) {
	color: var(--up-on-acid);
}

/* Marching hazard stripe under the open channel */
[data-flx="app.generic-channel-item.long-pressable.click"][class*="channelItemSelected"]::after {
	content: "";
	position: absolute;
	inset: auto -24px 0 -24px;
	height: 4px;
	background: repeating-linear-gradient(135deg, var(--up-ink) 0 6px, transparent 6px 12px);
	background-size: 16.971px 100%;
	pointer-events: none;
}

[data-flx="app.channel-item.unread-indicator"] {
	border-radius: 0;
	background-color: var(--up-pink);
}

/* ---- Chat ---- */
[data-flx="channel.channel-chat-layout.container"] {
	position: relative;
	background-color: var(--up-field);
	background-image: url("data:image/svg+xml,%3Csvg xmlns='http://www.w3.org/2000/svg' width='16' height='16' viewBox='0 0 16 16' shape-rendering='crispEdges' %3E%3Crect x='0' y='0' width='1' height='1' fill='%23ffffff' fill-opacity='0.11'/%3E%3C/svg%3E");
}

[data-flx="channel.channel-chat-layout.container"]::before,
[data-flx="channel.channel-chat-layout.container"]::after,
[data-flx="channel.channel-chat-layout.messages-area"]::before {
	content: "";
	position: absolute;
	z-index: -1;
	pointer-events: none;
}

/* Scan line */
[data-flx="channel.channel-chat-layout.container"]::before {
	inset: 0;
	background: linear-gradient(to top, rgba(194, 254, 11, 0.5) 0 1px, rgba(194, 254, 11, 0.075) 1px, transparent 120px) no-repeat;
	transform: translateY(-100%);
}

/* Scrolling data strip down the right edge */
[data-flx="channel.channel-chat-layout.container"]::after {
	top: 0;
	right: 14px;
	width: 26px;
	height: calc(100% + 600px);
	background: url("data:image/svg+xml,%3Csvg xmlns='http://www.w3.org/2000/svg' width='26' height='600' viewBox='0 0 26 600' shape-rendering='crispEdges' %3E%3Crect x='0' y='0' width='18' height='4' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='12' width='26' height='6' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='21' width='26' height='16' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='45' width='26' height='2' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='55' width='26' height='2' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='59' width='18' height='6' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='73' width='26' height='10' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='86' width='26' height='16' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='104' width='26' height='2' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='109' width='18' height='6' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='117' width='26' height='3' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='128' width='26' height='6' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='137' width='26' height='4' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='143' width='18' height='4' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='151' width='26' height='6' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='159' width='26' height='3' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='165' width='26' height='2' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='169' width='26' height='4' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='175' width='26' height='4' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='181' width='26' height='16' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='199' width='18' height='2' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='203' width='18' height='4' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='215' width='26' height='2' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='220' width='26' height='3' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='225' width='18' height='3' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='230' width='26' height='16' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='248' width='26' height='2' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='252' width='18' height='2' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='262' width='18' height='2' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='267' width='26' height='6' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='276' width='26' height='4' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='288' width='26' height='4' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='300' width='26' height='2' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='306' width='26' height='2' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='311' width='26' height='4' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='317' width='18' height='2' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='322' width='26' height='3' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='327' width='18' height='16' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='347' width='26' height='2' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='351' width='26' height='2' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='356' width='26' height='6' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='366' width='26' height='6' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='380' width='26' height='6' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='394' width='26' height='16' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='418' width='26' height='10' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='431' width='26' height='2' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='436' width='18' height='2' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='441' width='18' height='4' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='447' width='26' height='2' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='451' width='26' height='2' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='457' width='26' height='10' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='475' width='26' height='4' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='487' width='26' height='6' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='496' width='18' height='2' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='501' width='26' height='6' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='509' width='26' height='2' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='514' width='18' height='2' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='520' width='26' height='4' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='527' width='26' height='2' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='532' width='26' height='3' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='538' width='18' height='3' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='544' width='26' height='3' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='550' width='26' height='2' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='560' width='26' height='10' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='574' width='18' height='2' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='578' width='26' height='2' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='584' width='26' height='2' fill='%23c2fe0b' fill-opacity='1'/%3E%3Crect x='0' y='588' width='26' height='4' fill='%23c2fe0b' fill-opacity='1'/%3E%3C/svg%3E") repeat-y;
	opacity: 0.16;
}

/* Pixel debris */
[data-flx="channel.channel-chat-layout.messages-area"]::before {
	right: 40px;
	bottom: 0;
	width: 560px;
	height: 480px;
	background: url("data:image/svg+xml,%3Csvg xmlns='http://www.w3.org/2000/svg' width='560' height='480' viewBox='0 0 560 480' shape-rendering='crispEdges' %3E%3Crect x='384' y='240' width='96' height='8' fill='%23ffffff' fill-opacity='0.045'/%3E%3Crect x='464' y='304' width='96' height='16' fill='%23ffffff' fill-opacity='0.045'/%3E%3Crect x='352' y='416' width='16' height='16' fill='%23ffffff' fill-opacity='0.045'/%3E%3Crect x='464' y='336' width='48' height='8' fill='%23ffffff' fill-opacity='0.045'/%3E%3Crect x='320' y='384' width='32' height='8' fill='%23c2fe0b' fill-opacity='0.045'/%3E%3Crect x='448' y='288' width='96' height='16' fill='%23ffffff' fill-opacity='0.045'/%3E%3Crect x='432' y='256' width='96' height='16' fill='%23ffffff' fill-opacity='0.045'/%3E%3Crect x='368' y='432' width='16' height='8' fill='%23c2fe0b' fill-opacity='0.045'/%3E%3Crect x='272' y='336' width='16' height='8' fill='%23ffffff' fill-opacity='0.045'/%3E%3Crect x='480' y='336' width='96' height='16' fill='%23ffffff' fill-opacity='0.045'/%3E%3Crect x='448' y='416' width='48' height='8' fill='%23ffffff' fill-opacity='0.045'/%3E%3Crect x='416' y='192' width='48' height='8' fill='%23c2fe0b' fill-opacity='0.045'/%3E%3Crect x='432' y='224' width='48' height='16' fill='%23ffffff' fill-opacity='0.045'/%3E%3Crect x='368' y='208' width='32' height='16' fill='%23ffffff' fill-opacity='0.045'/%3E%3Crect x='432' y='288' width='48' height='16' fill='%23c2fe0b' fill-opacity='0.045'/%3E%3Crect x='480' y='208' width='48' height='8' fill='%23ffffff' fill-opacity='0.045'/%3E%3Crect x='320' y='384' width='32' height='16' fill='%23ffffff' fill-opacity='0.045'/%3E%3Crect x='384' y='320' width='16' height='16' fill='%23ffffff' fill-opacity='0.045'/%3E%3Crect x='400' y='240' width='48' height='16' fill='%23ffffff' fill-opacity='0.045'/%3E%3Crect x='400' y='368' width='96' height='8' fill='%23c2fe0b' fill-opacity='0.045'/%3E%3Crect x='448' y='384' width='16' height='8' fill='%23c2fe0b' fill-opacity='0.045'/%3E%3Crect x='288' y='368' width='16' height='8' fill='%23c2fe0b' fill-opacity='0.045'/%3E%3Crect x='320' y='160' width='48' height='8' fill='%23c2fe0b' fill-opacity='0.045'/%3E%3Crect x='224' y='304' width='32' height='16' fill='%23c2fe0b' fill-opacity='0.045'/%3E%3Crect x='464' y='352' width='16' height='8' fill='%23c2fe0b' fill-opacity='0.045'/%3E%3Crect x='384' y='224' width='16' height='16' fill='%23ffffff' fill-opacity='0.045'/%3E%3Crect x='352' y='304' width='32' height='16' fill='%23c2fe0b' fill-opacity='0.045'/%3E%3Crect x='464' y='320' width='96' height='8' fill='%23c2fe0b' fill-opacity='0.045'/%3E%3Crect x='384' y='400' width='48' height='16' fill='%23c2fe0b' fill-opacity='0.045'/%3E%3Crect x='368' y='400' width='48' height='8' fill='%23c2fe0b' fill-opacity='0.045'/%3E%3Crect x='368' y='304' width='96' height='16' fill='%23ffffff' fill-opacity='0.045'/%3E%3Crect x='368' y='208' width='96' height='16' fill='%23ffffff' fill-opacity='0.045'/%3E%3Crect x='416' y='432' width='96' height='8' fill='%23ffffff' fill-opacity='0.045'/%3E%3Crect x='336' y='208' width='16' height='8' fill='%23ffffff' fill-opacity='0.045'/%3E%3Crect x='304' y='336' width='96' height='16' fill='%23ffffff' fill-opacity='0.045'/%3E%3Crect x='288' y='416' width='96' height='16' fill='%23ffffff' fill-opacity='0.045'/%3E%3Crect x='256' y='304' width='96' height='16' fill='%23c2fe0b' fill-opacity='0.045'/%3E%3Crect x='272' y='352' width='16' height='16' fill='%23c2fe0b' fill-opacity='0.045'/%3E%3Crect x='384' y='368' width='96' height='8' fill='%23ffffff' fill-opacity='0.045'/%3E%3Crect x='256' y='352' width='16' height='16' fill='%23ffffff' fill-opacity='0.045'/%3E%3Crect x='464' y='336' width='16' height='16' fill='%23c2fe0b' fill-opacity='0.045'/%3E%3Crect x='400' y='304' width='16' height='16' fill='%23ffffff' fill-opacity='0.045'/%3E%3Crect x='400' y='176' width='16' height='16' fill='%23ffffff' fill-opacity='0.045'/%3E%3Crect x='192' y='352' width='96' height='16' fill='%23c2fe0b' fill-opacity='0.045'/%3E%3Crect x='480' y='288' width='16' height='16' fill='%23c2fe0b' fill-opacity='0.045'/%3E%3Crect x='288' y='304' width='96' height='16' fill='%23ffffff' fill-opacity='0.045'/%3E%3Crect x='352' y='240' width='16' height='16' fill='%23ff1f7a' fill-opacity='0.13'/%3E%3Crect x='400' y='352' width='16' height='8' fill='%23ff1f7a' fill-opacity='0.13'/%3E%3Crect x='320' y='224' width='16' height='8' fill='%23ff1f7a' fill-opacity='0.13'/%3E%3Crect x='304' y='320' width='48' height='8' fill='%23ff1f7a' fill-opacity='0.13'/%3E%3Crect x='368' y='416' width='48' height='8' fill='%23ff1f7a' fill-opacity='0.13'/%3E%3Crect x='336' y='208' width='96' height='8' fill='%23ff1f7a' fill-opacity='0.13'/%3E%3Crect x='368' y='288' width='16' height='8' fill='%23ff1f7a' fill-opacity='0.13'/%3E%3Crect x='448' y='208' width='96' height='16' fill='%2319e3ff' fill-opacity='0.1'/%3E%3Crect x='208' y='160' width='32' height='16' fill='%2319e3ff' fill-opacity='0.1'/%3E%3Crect x='448' y='336' width='48' height='8' fill='%2319e3ff' fill-opacity='0.1'/%3E%3Crect x='496' y='320' width='48' height='16' fill='%2319e3ff' fill-opacity='0.1'/%3E%3Crect x='448' y='272' width='32' height='16' fill='%2319e3ff' fill-opacity='0.1'/%3E%3Crect x='416' y='352' width='96' height='16' fill='%2319e3ff' fill-opacity='0.1'/%3E%3C/svg%3E") no-repeat;
}

[data-flx="channel.channel-header.channel-name--8"] {
	font-family: var(--up-display);
	font-size: 1rem;
	font-weight: 400;
}

[data-flx="channel.divider.text"] {
	background-color: var(--up-white);
	color: var(--up-ink);
	font-weight: 700;
	padding-inline: 0.5rem;
}

[data-flx="channel.message.article.alt-click"][data-flx-mentioned="true"] {
	background-color: rgba(255, 31, 122, 0.13) !important;
	border-inline-start-color: var(--up-pink) !important;
}

html:root [data-flx^="messaging.markdown.renderers.mention-renderer."]:not([style]) {
	--mention-color: #ff7db1;
}

/* ---- Message box and user panel ---- */
[data-flx="channel.lexical-channel-textarea-content.textarea-outer"],
[data-flx="app.user-area.user-area-inner.section"] {
	border-radius: 0;
	border: 1px solid var(--up-line);
}

[data-flx="channel.lexical-channel-textarea-content.textarea-outer"]::before {
	content: "";
	position: absolute;
	inset: -1px auto -1px -1px;
	width: 5px;
	background: var(--up-acid);
	transform: scaleY(0);
	transform-origin: bottom;
	pointer-events: none;
}

[data-flx="channel.lexical-channel-textarea-content.textarea-outer"]:focus-within {
	border-color: var(--up-acid);
}

[data-flx="channel.lexical-channel-textarea-content.textarea-outer"]:focus-within::before {
	transform: scaleY(1);
}

[data-flx="channel.message-search-bar.message-search-bar.input-container"],
[data-flx="channel.message-reactions.message-reaction-item.reaction-button.click"],
[data-flx="channel.message-reactions.message-reaction-item.div--3"] {
	border-radius: 0;
}

/* ---------------------------------------------------------------
   MOTION. Off when Fluxer's reduced motion setting is on, and paused
   whenever the Fluxer window is not in front.
   --------------------------------------------------------------- */
@keyframes up-scan {
	from { transform: translateY(-100%); }
	to { transform: translateY(120px); }
}

@keyframes up-feed {
	to { transform: translateY(-600px); }
}

@keyframes up-debris {
	0%, 100% { transform: translate(0, 0); }
	20% { transform: translate(-16px, 0); }
	45% { transform: translate(-16px, 16px); }
	70% { transform: translate(16px, 0); }
	85% { transform: translate(0, -16px); }
}

@keyframes up-march {
	to { transform: translateX(16.971px); }
}

@keyframes up-glitch-idle {
	0%, 95%, 100% { text-shadow: none; transform: none; }
	96% { text-shadow: -3px 0 var(--up-pink), 3px 0 var(--up-cyan); transform: translateX(2px); }
	97.5% { text-shadow: 4px 0 var(--up-pink), -2px 0 var(--up-cyan); transform: translateX(-2px) skewX(-8deg); }
	99% { text-shadow: -1px 0 var(--up-pink), 1px 0 var(--up-cyan); transform: none; }
}

@keyframes up-lock {
	0% { clip-path: inset(0 100% 0 0); }
	50% { clip-path: inset(0 30% 0 0); }
	75% { clip-path: inset(0 45% 0 0); }
	100% { clip-path: inset(0 0 0 0); }
}

@keyframes up-ping {
	50% { box-shadow: 0 0 0 5px rgba(255, 31, 122, 0.35); }
}

html:not(.reduced-motion) [data-flx="channel.channel-chat-layout.container"]::before {
	animation: up-scan var(--up-scan) linear infinite paused;
}

html:not(.reduced-motion) [data-flx="channel.channel-chat-layout.container"]::after {
	animation: up-feed 40s linear infinite paused;
}

html:not(.reduced-motion) [data-flx="channel.channel-chat-layout.messages-area"]::before {
	animation: up-debris 7s step-end infinite paused;
}

html:not(.reduced-motion) [data-flx="app.generic-channel-item.long-pressable.click"][class*="channelItemSelected"] {
	animation: up-lock 240ms steps(6);
}

html:not(.reduced-motion) [data-flx="app.generic-channel-item.long-pressable.click"][class*="channelItemSelected"]::after {
	animation: up-march 1.2s linear infinite paused;
}

html:not(.reduced-motion) [data-flx="app.guild-header.guild-name"] {
	animation: up-glitch-idle var(--up-glitch) step-end infinite paused;
}

html:not(.reduced-motion) [data-flx="ui.mention-badge.badge"] {
	animation: up-ping 700ms ease-in-out 3;
}

html:not(.reduced-motion) [data-flx="channel.lexical-channel-textarea-content.textarea-outer"]::before {
	transition: transform 220ms steps(5);
}

html.window-focused:not(.reduced-motion) :is(
	[data-flx="channel.channel-chat-layout.container"],
	[data-flx="channel.channel-chat-layout.messages-area"],
	[data-flx="app.generic-channel-item.long-pressable.click"]
)::before,
html.window-focused:not(.reduced-motion) :is(
	[data-flx="channel.channel-chat-layout.container"],
	[data-flx="app.generic-channel-item.long-pressable.click"][class*="channelItemSelected"]
)::after,
html.window-focused:not(.reduced-motion) [data-flx="app.guild-header.guild-name"] {
	animation-play-state: var(--up-motion);
}
`;
