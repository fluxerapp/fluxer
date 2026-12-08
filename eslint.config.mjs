// SPDX-License-Identifier: AGPL-3.0-or-later

import reactGoogleTranslate from 'eslint-plugin-react-google-translate';
import tseslint from 'typescript-eslint';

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
		const declarationsOf = (symbol, depth = 0) => {
			if (!symbol || depth > 8) return [];
			if (symbol.declarations?.length) return symbol.declarations;
			if (symbol.links?.syntheticOrigin) return declarationsOf(symbol.links.syntheticOrigin, depth + 1);
			return (symbol.links?.mappedType?.aliasTypeArguments ?? []).flatMap((source) =>
				declarationsOf(checker.getPropertyOfType(source, symbol.name), depth + 1),
			);
		};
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

export default [
	{
		ignores: [
			'**/node_modules/**',
			'**/dist/**',
			'**/build/**',
			'**/coverage/**',
			'**/*.generated.*',
			'fluxer_app/src/features/i18n/locales/*/messages.mjs',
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
			fluxer: {rules: {'no-native-title': noNativeTitle}},
		},
		rules: {
			'fluxer/no-native-title': 'error',
			'react-google-translate/no-conditional-text-nodes-with-siblings': [
				'error',
				{ignoreParents: ['Trans', 'Plural', 'Select', 'SelectOrdinal']},
			],
			'react-google-translate/no-return-text-nodes': 'error',
		},
	},
];
