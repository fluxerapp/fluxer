// SPDX-License-Identifier: AGPL-3.0-or-later

import styles from '@app/features/channel/components/pickers/shared/PickerThumbnail.module.css';
import {useMediaLoading} from '@app/features/messaging/hooks/useMediaLoading';
import {clsx} from 'clsx';
import {observer} from 'mobx-react-lite';
import type {FC, ImgHTMLAttributes, ReactNode} from 'react';

type PickerThumbnailProps = Omit<ImgHTMLAttributes<HTMLImageElement>, 'src' | 'placeholder' | 'onLoad' | 'onError'> & {
	src: string;
	alt: string;
	placeholder?: string | null;
	fallback?: ReactNode;
};

export const PickerThumbnail: FC<PickerThumbnailProps> = observer(
	({src, alt, className, placeholder, fallback, style, ...props}) => {
		const {
			src: displaySrc,
			loaded,
			error,
			stuck,
			thumbHashURL,
			ref,
			onLoad,
			onError,
		} = useMediaLoading(src, placeholder ?? undefined);
		const showFallback = stuck && fallback != null;
		return (
			<>
				<img
					{...props}
					src={displaySrc || undefined}
					ref={ref}
					alt={alt}
					className={className}
					style={loaded && !error ? style : {...style, visibility: 'hidden'}}
					data-loading={loaded ? undefined : true}
					onLoad={onLoad}
					onError={onError}
					data-flx="channel.pickers.picker-thumbnail.img--2"
				/>
				{showFallback && fallback}
				{!loaded && !showFallback && thumbHashURL && (
					<img
						src={thumbHashURL}
						alt=""
						aria-hidden
						className={clsx(className, styles.placeholder)}
						data-flx="channel.pickers.picker-thumbnail.img"
					/>
				)}
			</>
		);
	},
);
