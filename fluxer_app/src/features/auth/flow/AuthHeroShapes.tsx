// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/auth/flow/AuthHeroShapes.module.css';
import clsx from 'clsx';
import type {CSSProperties} from 'react';

type ShapeKind = 'spark' | 'ring' | 'dot' | 'plus';

interface Shape {
	kind: ShapeKind;
	start?: number;
	end?: number;
	y: string;
	size: string;
	delay: string;
}

const SHAPES: ReadonlyArray<Shape> = [
	{kind: 'spark', start: 0.18, y: '6%', size: 'max(2.5rem, 1.6vw)', delay: '-0.4s'},
	{kind: 'ring', start: 0.55, y: '24%', size: 'max(3rem, 1.9vw)', delay: '-2s'},
	{kind: 'dot', start: 0.72, y: '8%', size: 'max(1rem, 0.7vw)', delay: '-3.1s'},
	{kind: 'plus', start: 0.3, y: '44%', size: 'max(1.75rem, 1.1vw)', delay: '-1.4s'},
	{kind: 'spark', start: 0.7, y: '58%', size: 'max(1.5rem, 1vw)', delay: '-0.8s'},
	{kind: 'dot', start: 0.12, y: '66%', size: 'max(0.75rem, 0.5vw)', delay: '-1.1s'},
	{kind: 'plus', start: 0.48, y: '80%', size: 'max(1.5rem, 1vw)', delay: '-2.7s'},
	{kind: 'ring', end: 0.2, y: '4%', size: 'max(2.25rem, 1.5vw)', delay: '-1s'},
	{kind: 'plus', end: 0.62, y: '16%', size: 'max(1.5rem, 1vw)', delay: '-1.7s'},
	{kind: 'dot', end: 0.78, y: '34%', size: 'max(1.25rem, 0.8vw)', delay: '-0.2s'},
	{kind: 'spark', end: 0.3, y: '40%', size: 'max(3rem, 1.9vw)', delay: '-2.6s'},
	{kind: 'dot', end: 0.6, y: '60%', size: 'max(0.875rem, 0.6vw)', delay: '-2.2s'},
	{kind: 'ring', end: 0.16, y: '70%', size: 'max(1.75rem, 1.1vw)', delay: '-3.3s'},
	{kind: 'plus', end: 0.5, y: '84%', size: 'max(2rem, 1.3vw)', delay: '-3.6s'},
];

const KIND_CLASS_NAMES: Record<ShapeKind, string | null> = {
	spark: styles.spark,
	ring: null,
	dot: styles.dot,
	plus: styles.plus,
};

function gutterOffset(factor: number): string {
	return `calc((var(--gutter) - var(--s)) * ${factor})`;
}

function shapeStyle(shape: Shape): CSSProperties {
	return {
		'--x': shape.start == null ? 'auto' : gutterOffset(shape.start),
		'--xe': shape.end == null ? 'auto' : gutterOffset(shape.end),
		'--y': shape.y,
		'--s': shape.size,
		'--d': shape.delay,
	} as CSSProperties;
}

function ShapeGlyph({kind}: {kind: ShapeKind}) {
	switch (kind) {
		case 'ring':
			return (
				<circle
					cx="20"
					cy="20"
					r="15"
					fill="none"
					stroke="currentColor"
					strokeWidth="6"
					data-flx="auth.flow.auth-hero-shapes.shape-glyph.circle"
				/>
			);
		case 'spark':
			return (
				<path
					d="M20 0C21.5 12 28 18.5 40 20C28 21.5 21.5 28 20 40C18.5 28 12 21.5 0 20C12 18.5 18.5 12 20 0Z"
					fill="currentColor"
					data-flx="auth.flow.auth-hero-shapes.shape-glyph.path"
				/>
			);
		case 'plus':
			return (
				<path
					d="M15 2h10v13h13v10H25v13H15V25H2V15h13z"
					fill="currentColor"
					data-flx="auth.flow.auth-hero-shapes.shape-glyph.path--2"
				/>
			);
		case 'dot':
			return (
				<circle
					cx="20"
					cy="20"
					r="20"
					fill="currentColor"
					data-flx="auth.flow.auth-hero-shapes.shape-glyph.circle--2"
				/>
			);
	}
}

export function AuthHeroShapes() {
	return (
		<div className={styles.shapes} aria-hidden="true" data-flx="auth.flow.auth-hero-shapes">
			{SHAPES.map((shape) => (
				<span
					key={`${shape.kind}-${shape.y}`}
					className={clsx(styles.shape, KIND_CLASS_NAMES[shape.kind])}
					style={shapeStyle(shape)}
					data-flx="auth.flow.auth-hero-shapes.shape"
				>
					<svg viewBox="0 0 40 40" focusable="false" data-flx="auth.flow.auth-hero-shapes.svg">
						<ShapeGlyph kind={shape.kind} data-flx="auth.flow.auth-hero-shapes.shape-glyph" />
					</svg>
				</span>
			))}
		</div>
	);
}
