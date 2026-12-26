// SPDX-License-Identifier: AGPL-3.0-or-later

import {Nagbar} from '@app/features/app/components/layout/Nagbar';
import {NagbarButton} from '@app/features/app/components/layout/NagbarButton';
import {NagbarContent} from '@app/features/app/components/layout/NagbarContent';
import {NAGBAR_TONES, NagbarToneKind} from '@app/features/app/components/layout/NagbarTones';
import {Logger} from '@app/features/platform/utils/AppLogger';
import type {DesktopRestartRequiredBridge} from '@fluxer/desktop_ipc/src/RestartRequiredContract';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import {useState} from 'react';

const logger = new Logger('DesktopUpdatedNagbar');

const DESKTOP_UPDATED_MESSAGE_DESCRIPTOR = msg({
	message: 'Fluxer was updated while it was open. Restart Fluxer to finish updating.',
	comment:
		'Nagbar body in the desktop app when the app files were replaced by a newer version while the app kept running, for example by a Linux package update. The app does not work fully until it restarts. Keep the tone calm, nothing is broken.',
});
const RESTART_DESCRIPTOR = msg({
	message: 'Restart',
	comment:
		'Nagbar button in the desktop app that restarts the app to finish an update that was installed while it was open.',
});

export const DesktopUpdatedNagbar = observer(
	({isMobile, bridge}: {isMobile: boolean; bridge: DesktopRestartRequiredBridge}) => {
		const {i18n} = useLingui();
		const [submitting, setSubmitting] = useState(false);
		const handleRestart = () => {
			setSubmitting(true);
			bridge
				.restart()
				.catch((error: unknown) => {
					logger.error('Failed to restart the desktop app after an update', error);
				})
				.finally(() => setSubmitting(false));
		};
		return (
			<Nagbar
				isMobile={isMobile}
				backgroundColor={NAGBAR_TONES[NagbarToneKind.CRITICAL].backgroundColor}
				textColor={NAGBAR_TONES[NagbarToneKind.CRITICAL].textColor}
				data-flx="app.app-layout.nagbars.desktop-updated-nagbar.nagbar"
			>
				<NagbarContent
					isMobile={isMobile}
					message={i18n._(DESKTOP_UPDATED_MESSAGE_DESCRIPTOR)}
					actions={
						<NagbarButton
							isMobile={isMobile}
							onClick={handleRestart}
							submitting={submitting}
							data-flx="app.app-layout.nagbars.desktop-updated-nagbar.nagbar-button.restart"
						>
							{i18n._(RESTART_DESCRIPTOR)}
						</NagbarButton>
					}
					data-flx="app.app-layout.nagbars.desktop-updated-nagbar.nagbar-content"
				/>
			</Nagbar>
		);
	},
);
