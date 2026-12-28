// SPDX-License-Identifier: AGPL-3.0-or-later

const DARK_INK = '#0a0a0c';
const MIN_LUMINANCE_ON_DARK = 0.2;
const INK_CROSSOVER = 0.2;

function luminance(color: number): number {
	const channel = (shift: number): number => {
		const value = ((color >> shift) & 255) / 255;
		return value <= 0.04045 ? value / 12.92 : ((value + 0.055) / 1.055) ** 2.4;
	};
	return 0.2126 * channel(16) + 0.7152 * channel(8) + 0.0722 * channel(0);
}

/** Recolors buttons, switches, highlights and the built-in mods with one color, keeping text on it readable. */
export function accentCss(color: number): string {
	const hex = `#${color.toString(16).padStart(6, '0')}`;
	const light = luminance(color);
	const ink = light > INK_CROSSOVER ? DARK_INK : '#ffffff';
	const readable = light < MIN_LUMINANCE_ON_DARK ? `color-mix(in oklab, ${hex} 55%, white)` : hex;
	const hover = `color-mix(in oklab, ${hex} 85%, ${light > INK_CROSSOVER ? 'white' : 'black'})`;
	return `html:root:root:root {
	--up-acid: ${hex};
	--up-acid-hover: ${hover};
	--up-on-acid: ${ink};
	--up-acid-text: ${readable};
	--gl-spot: ${hex};
	--or-signal: ${hex};
	--or-signal-hover: ${hover};
	--or-on-signal: ${ink};
	--brand-primary: ${hex};
	--brand-secondary: ${hover};
	--brand-primary-light: ${readable};
	--brand-primary-foreground: ${readable};
	--brand-primary-fill: ${ink};
	--brand-primary-light-fill: ${light < MIN_LUMINANCE_ON_DARK ? DARK_INK : ink};
	--text-on-brand-primary: ${ink};
	--button-primary-fill: ${hex};
	--button-primary-active-fill: ${hover};
	--button-primary-text: ${ink};
	--focus-primary: ${readable};
}`;
}
