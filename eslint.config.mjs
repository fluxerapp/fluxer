// SPDX-License-Identifier: AGPL-3.0-or-later

import reactGoogleTranslate from 'eslint-plugin-react-google-translate';
import tseslint from 'typescript-eslint';

const symbolDeclarations = (checker) => {
	const declarationsOf = (symbol, depth = 0) => {
		if (!symbol || depth > 8) return [];
		if (symbol.declarations?.length) return symbol.declarations;
		if (symbol.links?.syntheticOrigin) return declarationsOf(symbol.links.syntheticOrigin, depth + 1);
		return (symbol.links?.mappedType?.aliasTypeArguments ?? []).flatMap((source) =>
			declarationsOf(checker.getPropertyOfType(source, symbol.name), depth + 1),
		);
	};
	return declarationsOf;
};

const noNativeTitle = {
	meta: {
		type: 'problem',
		messages: {
			nativeTitle:
				'Native title tooltips are not allowed. Use Tooltip from @app/features/ui/tooltip/Tooltip, an aria-label, or drop it.',
		},
	},
	create(context) {
		const services = context.sourceCode.parserServices;
		const checker = services.program.getTypeChecker();
		const declarationsOf = symbolDeclarations(checker);
		const isReactDomTitle = (symbol) =>
			checker
				.getRootSymbols(symbol)
				.flatMap((root) => declarationsOf(root))
				.some((declaration) => declaration.getSourceFile().fileName.includes('/@types/react/'));
		const reachesDom = (attribute) => {
			const tag = attribute.parent.name;
			if (tag.type === 'JSXIdentifier' && /^[a-z]/.test(tag.name)) return tag.name !== 'iframe';
			const props = checker.getContextualType(services.esTreeNodeToTSNodeMap.get(attribute).parent);
			const title = props && checker.getPropertyOfType(props, 'title');
			return title != null && isReactDomTitle(title);
		};
		const report = (node) => context.report({node, messageId: 'nativeTitle'});
		return {
			'JSXAttribute[name.name="title"]'(node) {
				if (reachesDom(node)) report(node);
			},
			'JSXOpeningElement[name.name="title"]': report,
			'CallExpression[callee.property.name="setAttribute"][arguments.0.value="title"]': report,
			'AssignmentExpression > MemberExpression.left[property.name="title"]'(node) {
				const title = checker.getTypeAtLocation(services.esTreeNodeToTSNodeMap.get(node.object)).getProperty('title');
				if ((title?.declarations ?? []).some((declaration) => declaration.parent.name?.text === 'HTMLElement'))
					report(node);
			},
		};
	},
};

const noPxIconSize = {
	meta: {
		type: 'problem',
		messages: {
			pxIconSize:
				'Numeric icon sizes are px and ignore the app zoom level. Pass remFromPx(px) from @app/features/theme/layout/RemFromPx.',
		},
	},
	create(context) {
		const services = context.sourceCode.parserServices;
		const checker = services.program.getTypeChecker();
		const isNumberLike = (type) =>
			checker.isTypeAssignableTo(type, checker.getNumberType()) || (type.isUnion() && type.types.some(isNumberLike));
		const declarationsOf = symbolDeclarations(checker);
		const isPhosphorProp = (symbol) =>
			checker
				.getRootSymbols(symbol)
				.flatMap((root) => declarationsOf(root))
				.some((declaration) => declaration.getSourceFile().fileName.includes('/@phosphor-icons/'));
		return {
			'JSXAttribute[name.name=/^(size|width|height)$/][value.type="JSXExpressionContainer"]'(node) {
				const attribute = services.esTreeNodeToTSNodeMap.get(node);
				const props = checker.getContextualType(attribute.parent);
				const prop = props && checker.getPropertyOfType(props, node.name.name);
				if (prop == null || !isPhosphorProp(prop)) return;
				const value = checker.getTypeAtLocation(services.esTreeNodeToTSNodeMap.get(node.value.expression));
				if (isNumberLike(value)) context.report({node, messageId: 'pxIconSize'});
			},
		};
	},
};

const MESSAGE_SYNTAX_REGEX_NEEDLES = [
	'<@',
	'<#',
	'<:',
	'<a:',
	'<a?:',
	'<(a)?:',
	'<t:',
	'||',
	'```',
	'@everyone',
	'@here',
];
const MESSAGE_SYNTAX_STRING_NEEDLES = ['<@', '<#', '<:', '<a:', '<t:', '||', '```', '@everyone', '@here'];
const STRING_SCAN_METHODS = new Set([
	'includes',
	'indexOf',
	'lastIndexOf',
	'startsWith',
	'endsWith',
	'split',
	'replace',
	'replaceAll',
	'match',
	'matchAll',
	'search',
]);

const ESCAPE_CLASSES = new Set(['d', 'D', 'w', 'W', 's', 'S', 'b', 'B', 'p', 'P', 'k', 'n', 'r', 't', 'v', 'f', '0']);

const readEscape = (pattern, index) => {
	const next = pattern[index + 1] ?? '';
	const hex = (digits) => String.fromCodePoint(Number.parseInt(digits, 16));
	if (next === 'u' && pattern[index + 2] === '{') {
		const close = pattern.indexOf('}', index + 3);
		if (close > 0) return {chars: [hex(pattern.slice(index + 3, close))], end: close + 1};
	}
	if (next === 'u' && /^[0-9a-fA-F]{4}$/.test(pattern.slice(index + 2, index + 6))) {
		return {chars: [hex(pattern.slice(index + 2, index + 6))], end: index + 6};
	}
	if (next === 'x' && /^[0-9a-fA-F]{2}$/.test(pattern.slice(index + 2, index + 4))) {
		return {chars: [hex(pattern.slice(index + 2, index + 4))], end: index + 4};
	}
	if ((next === 'p' || next === 'P' || next === 'k') && pattern[index + 2] === '{') {
		const close = pattern.indexOf('}', index + 3);
		return {chars: [], end: close > 0 ? close + 1 : index + 2};
	}
	return {chars: ESCAPE_CLASSES.has(next) || /[0-9]/.test(next) ? [] : [next], end: index + 2};
};

const readClass = (pattern, start) => {
	let index = start + 1;
	const negated = pattern[index] === '^';
	if (negated) index += 1;
	const chars = new Set();
	let previous = null;
	let first = true;
	while (index < pattern.length && (pattern[index] !== ']' || first)) {
		first = false;
		let member;
		if (pattern[index] === '\\') {
			const escaped = readEscape(pattern, index);
			member = escaped.chars[0] ?? null;
			index = escaped.end;
		} else {
			member = pattern[index];
			index += 1;
		}
		if (member === '-' && previous != null && pattern[index] !== ']' && index < pattern.length) {
			let upper;
			if (pattern[index] === '\\') {
				const escaped = readEscape(pattern, index);
				upper = escaped.chars[0] ?? null;
				index = escaped.end;
			} else {
				upper = pattern[index];
				index += 1;
			}
			if (upper != null) {
				const low = previous.codePointAt(0);
				const high = upper.codePointAt(0);
				for (let code = low; code <= high && code - low < 512; code += 1) chars.add(String.fromCodePoint(code));
			}
			previous = null;
			continue;
		}
		if (member != null) chars.add(member);
		previous = member;
	}
	return {chars: negated ? new Set() : chars, end: index + 1};
};

const patternUnits = (pattern) => {
	const units = [];
	let index = 0;
	while (index < pattern.length) {
		const character = pattern[index];
		if (character === '\\') {
			const escaped = readEscape(pattern, index);
			units.push({chars: new Set(escaped.chars), inClass: false});
			index = escaped.end;
			continue;
		}
		if (character === '[') {
			const characterClass = readClass(pattern, index);
			units.push({chars: characterClass.chars, inClass: true});
			index = characterClass.end;
			continue;
		}
		units.push({chars: new Set([character]), inClass: false});
		index += 1;
	}
	return units;
};

const unitsContain = (units, needle, allowClasses) => {
	const needleChars = [...needle];
	for (let start = 0; start + needleChars.length <= units.length; start += 1) {
		const matches = needleChars.every((character, offset) => {
			const unit = units[start + offset];
			return (allowClasses || !unit.inClass) && unit.chars.has(character);
		});
		if (matches) return true;
	}
	return false;
};

const isMessageSyntaxPattern = (pattern, flags) => {
	const units = patternUnits(pattern);
	if (MESSAGE_SYNTAX_REGEX_NEEDLES.some((needle) => unitsContain(units, needle, true))) return true;
	return flags.includes('g') && (unitsContain(units, '`', false) || unitsContain(units, 'https?:', false));
};

const staticString = (node) => {
	if (node?.type === 'Literal' && typeof node.value === 'string') return node.value;
	if (node?.type === 'TemplateLiteral' && node.expressions.length === 0) return node.quasis[0].value.cooked;
	return null;
};

const DYNAMIC_PART = '\u0000';

const patternString = (node) => {
	const value = staticString(node);
	if (value != null) return value;
	if (node?.type === 'TemplateLiteral') return node.quasis.map((quasi) => quasi.value.cooked ?? '').join(DYNAMIC_PART);
	if (
		node?.type === 'TaggedTemplateExpression' &&
		node.tag.type === 'MemberExpression' &&
		node.tag.object.type === 'Identifier' &&
		node.tag.object.name === 'String' &&
		node.tag.property.type === 'Identifier' &&
		node.tag.property.name === 'raw'
	) {
		return node.quasi.quasis.map((quasi) => quasi.value.raw).join(DYNAMIC_PART);
	}
	if (
		node?.type === 'CallExpression' &&
		node.callee.type === 'MemberExpression' &&
		node.callee.object.type === 'ArrayExpression' &&
		node.callee.property.type === 'Identifier' &&
		node.callee.property.name === 'join'
	) {
		const separator = node.arguments.length === 0 ? ',' : staticString(node.arguments[0]);
		if (separator == null) return null;
		return node.callee.object.elements.map((element) => patternString(element) ?? DYNAMIC_PART).join(separator);
	}
	if (node?.type === 'BinaryExpression' && node.operator === '+') {
		const left = patternString(node.left);
		const right = patternString(node.right);
		if (left == null && right == null) return null;
		return (left ?? DYNAMIC_PART) + (right ?? DYNAMIC_PART);
	}
	return null;
};

const noMessageSyntaxScan = {
	meta: {
		type: 'problem',
		messages: {
			messageSyntaxScan:
				'Message text is read through the Rust markdown parser (analyzeMarkdown, parseMarkdownAstWithSpans, parseSingleToken). Builders that only write syntax use template literals. A safety scanner that must see more than the renderer goes on the allowlist in eslint.config.mjs.',
		},
	},
	create(context) {
		const report = (node) => context.report({node, messageId: 'messageSyntaxScan'});
		const checkRegExpCall = (node) => {
			if (node.callee.type !== 'Identifier' || node.callee.name !== 'RegExp') return;
			const pattern = patternString(node.arguments[0]);
			if (pattern != null && isMessageSyntaxPattern(pattern, staticString(node.arguments[1]) ?? '')) report(node);
		};
		return {
			Literal(node) {
				if (node.regex && isMessageSyntaxPattern(node.regex.pattern, node.regex.flags)) report(node);
			},
			NewExpression: checkRegExpCall,
			CallExpression(node) {
				checkRegExpCall(node);
				const callee = node.callee;
				if (
					callee.type !== 'MemberExpression' ||
					callee.property.type !== 'Identifier' ||
					!STRING_SCAN_METHODS.has(callee.property.name)
				) {
					return;
				}
				const scansSyntax = node.arguments.some((argument) => {
					const value = staticString(argument);
					return value != null && MESSAGE_SYNTAX_STRING_NEEDLES.some((needle) => value.includes(needle));
				});
				if (scansSyntax) report(node);
			},
		};
	},
};

const fluxerPlugin = {
	rules: {
		'no-native-title': noNativeTitle,
		'no-px-icon-size': noPxIconSize,
		'no-message-syntax-scan': noMessageSyntaxScan,
	},
};

export default [
	{
		ignores: [
			'**/node_modules/**',
			'**/dist/**',
			'**/build/**',
			'**/coverage/**',
			'**/*.generated.*',
			'fluxer_app/src/features/i18n/locales/*/messages.mjs',
			'fluxer_voice/client/wasm/libdave/**',
		],
	},
	{
		files: ['fluxer_app/src/**/*.tsx'],
		linterOptions: {
			reportUnusedDisableDirectives: 'error',
		},
		languageOptions: {
			parser: tseslint.parser,
			parserOptions: {
				project: './fluxer_app/tsconfig.json',
				tsconfigRootDir: import.meta.dirname,
			},
		},
		plugins: {
			'react-google-translate': reactGoogleTranslate,
			fluxer: fluxerPlugin,
		},
		rules: {
			'fluxer/no-native-title': 'error',
			'fluxer/no-px-icon-size': 'error',
			'react-google-translate/no-conditional-text-nodes-with-siblings': [
				'error',
				{ignoreParents: ['Trans', 'Plural', 'Select', 'SelectOrdinal']},
			],
			'react-google-translate/no-return-text-nodes': 'error',
		},
	},
	{
		files: [
			'fluxer_app/src/rail/**/*.tsx',
			'fluxer_app/src/shell_overlay/**/*.tsx',
			'fluxer_app/src/tabstrip/**/*.tsx',
		],
		rules: {
			'fluxer/no-px-icon-size': 'off',
		},
	},
	{
		files: [
			'fluxer_app/src/**/*.{ts,tsx}',
			'fluxer_api/src/**/*.ts',
			'fluxer_desktop/src/**/*.ts',
			'fluxer_common/js/*/src/**/*.ts',
			'fluxer_common/js/*/ts/**/*.ts',
		],
		ignores: [
			'**/*.test.ts',
			'**/*.test.tsx',
			'**/*.spec.ts',
			'**/__tests__/**',
			'fluxer_api/src/api/test/**',
			'fluxer_app/src/features/i18n/locales/**',
		],
		languageOptions: {
			parser: tseslint.parser,
		},
		plugins: {
			fluxer: fluxerPlugin,
		},
		rules: {
			'fluxer/no-message-syntax-scan': 'error',
		},
	},
	{
		files: [
			'fluxer_api/src/api/capture/cdc/MessageSignals.ts',
			'fluxer_api/src/api/utils/InviteUtils.ts',
			'fluxer_api/src/api/utils/UrlNormalizer.ts',
			'fluxer_api/src/api/webhook/transformers/LibredeskTransformer.ts',
			'fluxer_app/src/features/auth/flow/AccountRestrictionScreen.tsx',
			'fluxer_app/src/features/messaging/utils/MessageCopyTextUtils.ts',
			'fluxer_desktop/src/main/LocalAppStaticMetadata.ts',
		],
		rules: {
			'fluxer/no-message-syntax-scan': 'off',
		},
	},
];
