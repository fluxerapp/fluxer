// SPDX-License-Identifier: AGPL-3.0-or-later

export const GLASS_THEME_CSS = `/*
 * @name Glass
 * @description Rounded frosted panels floating over soft light that shifts with your mouse.
 * @author You
 * @version 1.0
 * @tags dark, glass, modern, parallax
 */

@import url("https://fonts.googleapis.com/css2?family=Schibsted+Grotesk:ital,wght@0,400..900;1,400..900&display=swap");

/* ---------------------------------------------------------------
   CHANGE THINGS HERE. Everything below reads from this block.
   --------------------------------------------------------------- */
html:root:root {
	--gl-spot: #4fc3b4;        /* the light behind the panels, links, highlights */
	--gl-base: #131418;        /* the page behind everything */
	--gl-pane: rgba(30, 32, 38, 0.68);        /* the floating panels */
	--gl-pane-chat: rgba(24, 26, 31, 0.76);   /* the chat panel, a little calmer to read on */
	--gl-raised: #23252b;      /* cards, inputs, menus */
	--gl-lifted: #2d3037;
	--gl-ink: #f0f0ec;
	--gl-muted: #b0b5bf;
	--gl-line: rgba(240, 240, 236, 0.1);
	--gl-edge: rgba(255, 255, 255, 0.13);     /* the lit top edge of the glass */

	--gl-gap: 8px;             /* space between panels */
	--gl-round: 20px;          /* panel corners */
	--gl-blur: saturate(160%) blur(28px);     /* menus and other small floating things */
	--gl-ease: cubic-bezier(0.22, 1, 0.36, 1);
}

html:root:root {
	--font-sans: "Schibsted Grotesk", "Segoe UI", system-ui, sans-serif;

	--background-primary: #0e0f12;
	--background-secondary: #1a1c21;
	--background-secondary-lighter: #1c1e23;
	--background-secondary-alt: var(--gl-raised);
	--background-tertiary: var(--gl-raised);
	--background-channel-header: #1c1e23;
	--background-header-primary: var(--gl-raised);
	--background-header-secondary: var(--gl-raised);
	--background-header-primary-hover: var(--gl-lifted);
	--background-textarea: var(--gl-raised);
	--guild-list-foreground: var(--gl-raised);
	--guilds-layout-item-bg: rgba(240, 240, 236, 0.09);
	--form-surface-background: #1f2126;
	--panel-control-bg: var(--gl-raised);
	--panel-control-border: var(--gl-line);
	--panel-control-divider: var(--gl-line);

	--background-modifier-hover: rgba(240, 240, 236, 0.06);
	--background-modifier-selected: rgba(240, 240, 236, 0.12);
	--background-modifier-accent: rgba(240, 240, 236, 0.14);
	--background-modifier-accent-focus: rgba(240, 240, 236, 0.26);
	--border-color: var(--gl-line);
	--border-color-hover: rgba(240, 240, 236, 0.24);
	--border-color-focus: var(--gl-spot);
	--user-area-divider-color: var(--gl-line);
	--focus-primary: var(--gl-spot);

	--text-primary: var(--gl-ink);
	--text-chat: #e6e7e4;
	--text-secondary: #d6d8d9;
	--text-primary-muted: #c3c7cd;
	--text-chat-muted: #c3c7cd;
	--text-tertiary: var(--gl-muted);
	--text-tertiary-muted: #a4a9b4;
	--text-tertiary-secondary: #a4a9b4;
	--text-link: color-mix(in oklab, var(--gl-spot) 75%, white);
	--text-selection: color-mix(in oklab, var(--gl-spot) 34%, transparent);

	--brand-primary: var(--gl-spot);
	--brand-secondary: color-mix(in oklab, var(--gl-spot) 82%, white);
	--brand-primary-light: var(--gl-spot);
	--brand-primary-foreground: var(--gl-spot);
	--brand-primary-fill: #131418;
	--brand-primary-light-fill: #131418;
	--brand-tint: color-mix(in oklab, var(--gl-spot) 13%, transparent);
	--brand-tint-hover: color-mix(in oklab, var(--gl-spot) 20%, transparent);
	--brand-tint-border: color-mix(in oklab, var(--gl-spot) 45%, transparent);
	--text-on-brand-primary: #131418;
	--text-on-brand-primary-light: #131418;
	--text-on-brand-tint: var(--gl-ink);

	--button-primary-fill: var(--gl-ink);
	--button-primary-active-fill: #ffffff;
	--button-primary-text: #131418;
	--control-button-hover-bg: rgba(240, 240, 236, 0.1);
	--control-button-active-bg: rgba(240, 240, 236, 0.14);

	--scrollbar-thumb-bg: rgba(240, 240, 236, 0.18);
	--scrollbar-thumb-bg-hover: rgba(240, 240, 236, 0.34);
	--scrollbar-track-bg: transparent;

	--radius-sm: 6px;
	--radius-md: 9px;
	--radius-lg: 12px;
	--radius-xl: 16px;
	--radius-2xl: 20px;
	--footer-box-radius: 16px;
	--media-border-radius: 12px;
}

/* ---- The scene behind the panels. The app moves these layers with the mouse. ---- */
[data-flx="mods.mod-scene.scene"] {
	background: linear-gradient(160deg, #24262b, var(--gl-base) 62%);
}

[data-flx="mods.mod-scene.far"] {
	background:
		radial-gradient(46% 52% at 16% 14%, color-mix(in oklab, var(--gl-spot) 42%, transparent), transparent),
		radial-gradient(42% 58% at 88% 82%, color-mix(in oklab, var(--gl-spot) 30%, #6d7cff 12%), transparent),
		radial-gradient(38% 44% at 62% 0%, rgba(240, 240, 236, 0.12), transparent);
	opacity: 0.8;
}

[data-flx="mods.mod-scene.middle"] {
	background:
		url("data:image/svg+xml,%3Csvg xmlns='http://www.w3.org/2000/svg' width='900' height='900' viewBox='0 0 900 900' fill='none' stroke='%23f0f0ec'%3E%3Cg stroke-opacity='.13'%3E%3Ccircle cx='450' cy='450' r='300'/%3E%3Ccircle cx='450' cy='450' r='440' stroke-dasharray='120 26'/%3E%3C/g%3E%3Cpath d='M450 60v780M60 450h780' stroke-opacity='.07'/%3E%3C/svg%3E") calc(100% + 260px) calc(100% + 300px) / 900px no-repeat,
		url("data:image/svg+xml,%3Csvg xmlns='http://www.w3.org/2000/svg' width='520' height='520' viewBox='0 0 520 520' fill='none' stroke='%23f0f0ec' stroke-opacity='.13'%3E%3Ccircle cx='260' cy='260' r='180'/%3E%3Ccircle cx='260' cy='260' r='250' stroke-dasharray='3 10'/%3E%3C/svg%3E") -190px -170px / 520px no-repeat;
}

[data-flx="mods.mod-scene.near"] {
	background: url("data:image/svg+xml,%3Csvg xmlns='http://www.w3.org/2000/svg' width='640' height='520' viewBox='0 0 640 520' fill='%23f0f0ec'%3E%3Ccircle cx='52' cy='84' r='2.2' opacity='.5'/%3E%3Ccircle cx='188' cy='300' r='1.4' opacity='.38'/%3E%3Ccircle cx='296' cy='46' r='1.6' opacity='.42'/%3E%3Ccircle cx='384' cy='412' r='2.4' opacity='.46'/%3E%3Ccircle cx='470' cy='176' r='1.3' opacity='.34'/%3E%3Ccircle cx='590' cy='348' r='1.8' opacity='.44'/%3E%3Ccircle cx='96' cy='466' r='1.5' opacity='.36'/%3E%3C/svg%3E") 0 0 / 640px 520px;
}

/* ---- Everything between the scene and the panels steps aside. Phones keep Fluxer's own layout. ---- */
html:not(.mobile-layout) [data-flx="app.guilds-layout.guilds-layout"]:not([class*="Fullscreen"]) {
	background: var(--gl-base);
}

html:not(.mobile-layout) :is(
	[data-flx="app.guilds-layout.guild-list.guild-list-scroller-wrapper"],
	[data-flx="app.guilds-layout.guild-list.guild-list-scroll-container"],
	[data-flx="app.guilds-layout.content-container"],
	[data-flx="app.guilds-layout.main-content"],
	[data-flx="app.guilds-layout.user-area-wrapper"],
	[data-flx="app.outline-frame.frame"],
	[data-flx*="-layout.guild-layout-container"],
	[data-flx="channel.direct-message.dm-layout.dm-layout-container"],
	[data-flx="channel.direct-message.dm-layout.content-inner--2"]
):not([class*="Fullscreen"]) {
	background: transparent;
	border-color: transparent;
}

html:not(.mobile-layout) :is([data-flx="app.outline-frame.divider"], [data-flx="app.outline-frame.corner-cap"]) {
	display: none;
}

/* ---- The floating panels ---- */
html:not(.mobile-layout) :is(
	[data-flx="app.guild-sidebar.guild-navbar"],
	[data-flx="channel.direct-message.dm-layout.dm-list-column--2"],
	[data-flx*="-layout.guild-main-content"],
	[data-flx="channel.direct-message.dm-layout.content-column--2"]
):not([class*="Fullscreen"]) {
	box-sizing: border-box;
	margin-block: var(--gl-gap);
	border: 1px solid var(--gl-line);
	border-top-color: var(--gl-edge);
	border-radius: var(--gl-round);
	background: linear-gradient(180deg, rgba(255, 255, 255, 0.045), transparent 180px), var(--gl-pane);
	box-shadow: 0 10px 28px rgba(0, 0, 0, 0.28);
	overflow: hidden;
}

html:not(.mobile-layout) :is(
	[data-flx="app.guild-sidebar.guild-navbar"],
	[data-flx="channel.direct-message.dm-layout.dm-list-column--2"]
) {
	width: calc(100% - var(--gl-gap) / 2);
	height: calc(100% - var(--gl-gap) * 2 - var(--layout-user-area-overlay-height, 0px));
}

html:not(.mobile-layout) :is(
	[data-flx*="-layout.guild-main-content"],
	[data-flx="channel.direct-message.dm-layout.content-column--2"]
):not([class*="Fullscreen"]) {
	width: calc(100% - var(--gl-gap) * 1.5);
	height: calc(100% - var(--gl-gap) * 2);
	max-height: none;
	margin-inline: calc(var(--gl-gap) / 2) var(--gl-gap);
	background: linear-gradient(180deg, rgba(255, 255, 255, 0.045), transparent 180px), var(--gl-pane-chat);
}

/* The channel list now ends above the user panel, so its content no longer needs room underneath. */
html:not(.mobile-layout) :is(
	[data-flx="app.guild-sidebar.guild-navbar"],
	[data-flx="channel.direct-message.dm-layout.dm-list-column--2"]
) > * {
	--layout-user-area-overlay-height: 0px;
	--scroller-track-block-end-inset: 0px;
}

html:not(.mobile-layout) [data-flx="app.guilds-layout.guild-list.guild-list-scroller-wrapper"] {
	height: calc(100% - var(--layout-user-area-overlay-height, 0px));
	--scroller-track-block-end-inset: 0px;
}

html:not(.mobile-layout) [data-flx="app.guilds-layout.guild-list.guild-list-scroller-wrapper"] > * {
	--layout-user-area-overlay-height: 0px;
}

/* Surfaces inside a panel let the glass show. */
html:not(.mobile-layout) :is(
	[data-flx="app.guild-header.header-container.context-menu"]:not(:hover, [class*="Banner"]:not([class*="NoBanner"])),
	[data-flx="app.channel-list-content.channel-list-scroller"],
	[data-flx="app.channel-list-content.channel-list-scroller-wrapper"],
	[data-flx="channel.channel-view.channel-view-scaffold.channel-grid"],
	[data-flx="channel.channel-view.channel-view-scaffold.content-grid"],
	[data-flx="channel.channel-header.header-wrapper"],
	[data-flx="channel.channel-header.header-container"],
	[data-flx="channel.channel-chat-layout.container"],
	[data-flx="channel.member-list-container.member-list-container"],
	[data-flx="channel.member-list-container.member-list-scroller"],
	[data-flx="channel.direct-message.dm-friends-view.container"],
	[data-flx="channel.direct-message.dm-friends-view.main-column"]
) {
	background-color: transparent;
	background-image: none;
}

html:not(.mobile-layout) [data-flx="channel.channel-view.channel-view-scaffold.channel-grid"][class*="VoiceCallActive"] [data-flx="channel.channel-view.channel-view-scaffold.content-grid"] {
	background: transparent;
}

/* ---- Server icons, rows and badges ---- */
:is(
	[data-flx="app.sidebar-nav.guild-list-item-presentation.guild-icon"],
	[data-flx="app.sidebar-nav.fluxer-button.fluxer-button-icon"],
	[data-flx="app.sidebar-nav.favorites-button.fluxer-button-icon"]
) {
	border-radius: 14px !important;
}

:is(
	[data-flx="app.sidebar-nav.fluxer-button.fluxer-button-icon"],
	[data-flx="app.sidebar-nav.favorites-button.fluxer-button-icon"]
)[class*="Selected"] {
	background-color: var(--gl-ink) !important;
	color: #131418 !important;
}

[data-flx="app.sidebar-nav.guild-list-item-presentation.guild-indicator-bar"] {
	background-color: var(--gl-spot);
}

:is(
	[data-flx="app.generic-channel-item.long-pressable.click"],
	[data-flx="app.generic-channel-item.focus-target"],
	[data-flx="channel.member-list-item.focus-ring-wrapper"],
	[data-flx="app.voice-participant-item.participant-row.click"]
) {
	border-radius: 10px;
}

[data-flx="app.generic-channel-item.long-pressable.click"][class*="channelItemSelected"] {
	box-shadow: inset 0 1px 0 rgba(255, 255, 255, 0.08);
	font-weight: 650;
}

[data-flx="app.guild-header.guild-name"],
[data-flx="channel.channel-header.channel-name--8"] {
	font-weight: 750;
	letter-spacing: -0.015em;
}

/* ---- Message box and user panel: raised glass ---- */
[data-flx="channel.lexical-channel-textarea-content.textarea-outer"],
[data-flx="app.user-area.user-area-inner.section"] {
	background: linear-gradient(180deg, rgba(255, 255, 255, 0.07), rgba(255, 255, 255, 0.02)), rgba(40, 43, 50, 0.78);
	box-shadow: inset 0 1px 0 rgba(255, 255, 255, 0.1), 0 6px 18px rgba(0, 0, 0, 0.2);
}

[data-flx="channel.lexical-channel-textarea-content.textarea-outer"]:focus-within {
	--composer-box-ring-color: color-mix(in oklab, var(--gl-spot) 60%, transparent);
}

/* ---- Real blur, only on small things that float. Blurring behind long lists is heavy on the graphics card. ---- */
[data-flx="ui.action-menu.context-menu.popup"],
[data-flx="ui.toast.toast.toast.click"] {
	border-color: var(--gl-line);
	background-color: rgba(35, 37, 43, 0.86);
	-webkit-backdrop-filter: var(--gl-blur);
	backdrop-filter: var(--gl-blur);
	box-shadow: 0 24px 64px rgba(0, 0, 0, 0.5), inset 0 1px 0 var(--gl-edge);
}

[data-flx="ui.action-menu.context-menu.popup"] {
	border-radius: 16px;
}

[data-flx="app.modal.surface"] {
	border-color: var(--gl-line);
	border-radius: var(--gl-round);
}

@media (prefers-reduced-transparency: reduce) {
	html:root:root {
		--gl-pane: #1a1c21;
		--gl-pane-chat: #1c1e23;
		--gl-blur: none;
	}

	[data-flx="ui.action-menu.context-menu.popup"],
	[data-flx="ui.toast.toast.toast.click"],
	[data-flx="channel.lexical-channel-textarea-content.textarea-outer"],
	[data-flx="app.user-area.user-area-inner.section"] {
		background: var(--gl-raised);
	}
}

html:not(.reduced-motion) :is(
	[data-flx="app.generic-channel-item.long-pressable.click"],
	[data-flx="channel.member-list-item.focus-ring-wrapper"]
) {
	transition: background-color 160ms var(--gl-ease), color 160ms var(--gl-ease);
}
`;
