// SPDX-License-Identifier: AGPL-3.0-or-later

import {IconContext, type IconProps} from '@phosphor-icons/react';
import React, {useContext, useId} from 'react';

export const LOCK_BADGE_PATH =
	'M234.25 50.25h-12.5v-9.375c0-4.9728-1.975-9.7419-5.492-13.2583-3.516-3.5163-8.285-5.4917-13.258-5.4917s-9.742 1.9754-13.258 5.4917c-3.517 3.5164-5.492 8.2855-5.492 13.2583v9.375h-12.5c-1.658 0-3.247.6585-4.419 1.8306-1.173 1.1721-1.831 2.7618-1.831 4.4194v43.75c0 1.658.658 3.247 1.831 4.419 1.172 1.173 2.761 1.831 4.419 1.831h62.5c1.658 0 3.247-.658 4.419-1.831 1.173-1.172 1.831-2.761 1.831-4.419V56.5c0-1.6576-.658-3.2473-1.831-4.4194-1.172-1.1721-2.761-1.8306-4.419-1.8306M203 83.0625c-.927 0-1.833-.2749-2.604-.79s-1.372-1.2472-1.727-2.1037c-.354-.8565-.447-1.799-.266-2.7083.18-.9093.627-1.7445 1.282-2.4001.656-.6555 1.491-1.102 2.401-1.2828.909-.1809 1.851-.0881 2.708.2667.856.3548 1.588.9556 2.104 1.7265.515.7708.79 1.6771.79 2.6042 0 1.2432-.494 2.4355-1.373 3.3146-.88.879-2.072 1.3729-3.315 1.3729M215.5 50.25h-25v-9.375c0-3.3152 1.317-6.4946 3.661-8.8388s5.524-3.6612 8.839-3.6612 6.495 1.317 8.839 3.6612 3.661 5.5236 3.661 8.8388z';

export const WARNING_BADGE_PATH =
	'm245.254 92.0979-34.16-59.3242c-.854-1.4534-2.072-2.6585-3.535-3.4959C206.096 28.4405 204.44 28 202.754 28c-1.685 0-3.342.4405-4.805 1.2778-1.462.8374-2.681 2.0425-3.535 3.4959l-34.16 59.3242c-.821 1.4058-1.254 3.0047-1.254 4.6328 0 1.6282.433 3.227 1.254 4.6333.843 1.462 2.059 2.673 3.525 3.51s3.127 1.269 4.815 1.251h68.32c1.687.016 3.347-.416 4.811-1.253s2.679-2.047 3.521-3.508c.823-1.4056 1.257-3.0041 1.258-4.6322.002-1.6282-.43-3.2274-1.25-4.6339m-45.625-32.8476c0-.8288.329-1.6237.915-2.2097.587-.5861 1.381-.9153 2.21-.9153s1.624.3292 2.21.9153c.586.586.915 1.3809.915 2.2097v15.625c0 .8288-.329 1.6236-.915 2.2097-.586.586-1.381.9153-2.21.9153s-1.623-.3293-2.21-.9153c-.586-.5861-.915-1.3809-.915-2.2097zm3.125 34.375c-.927 0-1.833-.275-2.604-.79-.771-.5151-1.372-1.2472-1.726-2.1037-.355-.8565-.448-1.799-.267-2.7083s.627-1.7445 1.283-2.4001c.655-.6556 1.49-1.102 2.4-1.2829.909-.1808 1.851-.088 2.708.2668s1.589.9556 2.104 1.7264c.515.7709.79 1.6772.79 2.6043 0 1.2432-.494 2.4354-1.373 3.3145s-2.072 1.373-3.315 1.373';

interface ChannelGlyphPaths {
	fill: string;
	bold?: string;
	badge?: string;
	clearCorner?: boolean;
}

export function createChannelGlyph({fill, bold = fill, badge, clearCorner = false}: ChannelGlyphPaths) {
	return React.forwardRef<SVGSVGElement, IconProps>(
		({size = 256, weight, color, mirrored: _mirrored, alt: _alt, className, ...props}, ref) => {
			const context = useContext(IconContext);
			const maskId = useId();
			const d = (weight ?? context.weight) === 'bold' ? bold : fill;
			const paint = color ?? 'currentColor';
			return (
				<svg
					ref={ref}
					width={size}
					height={size}
					viewBox="0 0 256 256"
					fill="none"
					xmlns="http://www.w3.org/2000/svg"
					className={className}
					aria-hidden={true}
					data-flx="ui.icons.channel-glyph.svg"
					{...props}
				>
					<path
						fill={paint}
						d={d}
						mask={clearCorner ? `url(#${maskId})` : undefined}
						data-flx="ui.icons.channel-glyph.path"
					/>
					{badge && <path fill={paint} d={badge} data-flx="ui.icons.channel-glyph.badge" />}
					{clearCorner && (
						<defs data-flx="ui.icons.channel-glyph.defs">
							<mask id={maskId} data-flx="ui.icons.channel-glyph.mask">
								<path fill="white" d="M0 0h256v256H0z" data-flx="ui.icons.channel-glyph.mask-keep" />
								<path fill="black" d="M148 0h108v124H148z" data-flx="ui.icons.channel-glyph.mask-clear" />
							</mask>
						</defs>
					)}
				</svg>
			);
		},
	);
}
