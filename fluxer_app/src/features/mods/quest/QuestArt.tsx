// SPDX-License-Identifier: AGPL-3.0-or-later

import {seededRandom} from '@app/features/mods/garden/GardenGenes';
import type {HeroKind} from '@app/features/mods/quest/QuestRules';

const BODIES = [
	'M20 88 Q14 40 60 34 Q106 40 100 88 Q90 98 80 90 Q70 98 60 90 Q50 98 40 90 Q30 98 20 88Z',
	'M60 26 L98 52 L92 92 L28 92 L22 52Z',
	'M60 30 C96 30 108 66 92 88 C82 98 38 98 28 88 C12 66 24 30 60 30Z',
	'M30 92 L26 50 Q32 24 60 24 Q88 24 94 50 L90 92 L78 82 L68 92 L60 82 L52 92 L42 82Z',
];
const HORNS = [
	'M34 42 L22 14 L48 34Z M86 42 L98 14 L72 34Z',
	'M52 34 L60 8 L68 34Z',
	'M30 48 Q10 34 18 18 Q26 36 42 38Z M90 48 Q110 34 102 18 Q94 36 78 38Z',
];
const CROWN = 'M38 30 L34 8 L48 20 L60 4 L72 20 L86 8 L82 30Z';

/** A monster that always looks the same for the same number. */
export function MonsterArt({
	look,
	isBoss,
	glow,
	className,
}: {
	look: number;
	isBoss: boolean;
	glow?: string;
	className?: string;
}) {
	const random = seededRandom(look + 1);
	const pick = <T,>(options: ReadonlyArray<T>): T => options[Math.floor(random() * options.length)];
	const hue = Math.floor(random() * 360);
	const body = pick(BODIES);
	const horns = pick([null, ...HORNS]);
	const eyes = pick([[60], [46, 74], [46, 74], [40, 60, 80]]);
	const eyeSize = eyes.length === 1 ? 12 : 7;
	const hasTeeth = random() > 0.4;
	return (
		<svg viewBox="0 0 120 104" className={className} aria-hidden="true" data-flx="mods.quest.quest-art.monster-art.svg">
			<ellipse
				cx="60"
				cy="96"
				rx="42"
				ry="6"
				fill="rgb(0 0 0 / 35%)"
				data-flx="mods.quest.quest-art.monster-art.shadow"
			/>
			{horns ? <path d={horns} fill={`hsl(${hue} 25% 78%)`} data-flx="mods.quest.quest-art.monster-art.horns" /> : null}
			<path
				d={body}
				fill={`hsl(${hue} 48% 42%)`}
				stroke={glow ?? `hsl(${hue} 50% 24%)`}
				strokeWidth={glow ? 5 : 3}
				strokeLinejoin="round"
				data-flx="mods.quest.quest-art.monster-art.body"
			/>
			{isBoss ? <path d={CROWN} fill="#f2c14e" data-flx="mods.quest.quest-art.monster-art.crown" /> : null}
			{eyes.map((x) => (
				<g key={x} data-flx="mods.quest.quest-art.monster-art.eye">
					<circle cx={x} cy="56" r={eyeSize} fill="#f7f4e8" data-flx="mods.quest.quest-art.monster-art.eye-white" />
					<circle cx={x - 1} cy="58" r={eyeSize / 2} fill="#17191f" data-flx="mods.quest.quest-art.monster-art.pupil" />
				</g>
			))}
			<path
				d={hasTeeth ? 'M44 76 L50 82 L56 76 L62 82 L68 76 L74 82 L78 76' : 'M46 78 Q60 86 74 78'}
				fill="none"
				stroke="#17191f"
				strokeWidth="3"
				strokeLinecap="round"
				strokeLinejoin="round"
				data-flx="mods.quest.quest-art.monster-art.mouth"
			/>
		</svg>
	);
}

const HERO_COLORS: Record<HeroKind, string> = {knight: '#7f9bc4', mage: '#a184d8', ranger: '#6fae7c'};
const HERO_TOOLS: Record<HeroKind, string> = {
	knight: 'M92 84 L92 34 L97 24 L102 34 L102 84Z M84 72 H110 V78 H84Z',
	mage: 'M94 92 L94 38 H99 V92Z M96.5 18 L101 28 L111 30 L103 37 L105 47 L96.5 41 L88 47 L90 37 L82 30 L92 28Z',
	ranger: 'M88 22 Q116 56 88 90 L91 90 Q122 56 91 22Z M89 22 H90.5 V90 H89Z',
};

export function HeroArt({kind, className}: {kind: HeroKind; className?: string}) {
	return (
		<svg viewBox="0 0 120 104" className={className} aria-hidden="true" data-flx="mods.quest.quest-art.hero-art.svg">
			<ellipse cx="56" cy="96" rx="32" ry="5" fill="rgb(0 0 0 / 35%)" data-flx="mods.quest.quest-art.hero-art.shadow" />
			<path
				d="M56 12 Q82 26 78 56 L84 94 H28 L34 56 Q30 26 56 12Z"
				fill={HERO_COLORS[kind]}
				stroke="#20242c"
				strokeWidth="3"
				strokeLinejoin="round"
				data-flx="mods.quest.quest-art.hero-art.cloak"
			/>
			<ellipse cx="57" cy="42" rx="15" ry="17" fill="#17191f" data-flx="mods.quest.quest-art.hero-art.face" />
			<ellipse cx="52" cy="42" rx="3" ry="5" fill="#fff" data-flx="mods.quest.quest-art.hero-art.left-eye" />
			<ellipse cx="64" cy="42" rx="3" ry="5" fill="#fff" data-flx="mods.quest.quest-art.hero-art.right-eye" />
			<path
				d={HERO_TOOLS[kind]}
				fill="#e6dcc0"
				stroke="#20242c"
				strokeWidth="1.5"
				data-flx="mods.quest.quest-art.hero-art.tool"
			/>
		</svg>
	);
}
