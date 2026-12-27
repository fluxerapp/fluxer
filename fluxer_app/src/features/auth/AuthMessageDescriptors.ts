// SPDX-License-Identifier: AGPL-3.0-or-later

import {msg} from '@lingui/core/macro';

export const FORGOT_YOUR_PASSWORD_DESCRIPTOR = msg({
	message: 'Forgot password?',
	comment: 'Action label that starts the password reset flow from a sign-in surface.',
});
export const NEW_CODE_SENT_DESCRIPTOR = msg({
	message: 'We sent a new code.',
	comment: 'Short status line after a fresh email code was sent.',
});
export const INSTANCE_UNAVAILABLE_DESCRIPTOR = msg({
	message: 'Instance unavailable',
	comment: 'Status label for a saved account whose instance cannot currently be reached.',
});
export const SIGN_IN_WITH_A_PASSKEY_DESCRIPTOR = msg({
	message: 'Sign in with a passkey',
	comment: 'Action label that starts passkey authentication.',
});
export const USE_A_PASSKEY_SAVED_FOR_HOST_DESCRIPTOR = msg({
	message: 'Use a passkey saved for {host}',
	comment:
		'Action label on the sign-in screen that starts sign-in with a passkey or security key registered on the old web address. host is that address.',
});
export const SIGN_IN_WITH_BROWSER_DESCRIPTOR = msg({
	message: 'Sign in with your browser',
	comment: 'Action label that hands sign-in off to the system web browser.',
});
export const NETWORK_BLOCKED_DESCRIPTOR = msg({
	message: 'Network blocked',
	comment: 'Title of the screen and dialog shown when the instance blocks the network a request came from.',
});
export const NETWORK_BLOCK_LEAD_WITH_REASON_DESCRIPTOR = msg({
	message: '{productName} blocked access from this network because of activity that broke its rules.',
	comment:
		'First sentence of the network blocked screen when a rule is shown. productName is the app name. Must read the same as the error message for this block.',
});
export const NETWORK_BLOCK_LEAD_DESCRIPTOR = msg({
	message: '{productName} blocked access from this network.',
	comment:
		'First sentence of the network blocked screen when no rule is shown. productName is the app name. Must read the same as the error message for this block.',
});
export const SHARED_NETWORK_DESCRIPTOR = msg({
	message:
		'If you share this network, for example at school, at work, on public Wi-Fi, through your mobile carrier or a VPN, this block may have nothing to do with you. The quickest fix is to switch networks, for example to mobile data instead of Wi-Fi, or to turn your VPN on or off.',
	comment:
		'Paragraph on the network blocked screen for people who share a network with others. Must read the same as the error message for this block.',
});

export const USE_A_DIFFERENT_EMAIL_DESCRIPTOR = msg({
	message: 'Use a different email',
	comment: 'Quiet text button that goes back to the email field of the sign-in screen.',
});

export const SEND_A_NEW_CODE_DESCRIPTOR = msg({
	message: 'Send a new code',
	comment: 'Button that emails a fresh sign-in or sign-up code.',
});

export const OTHER_WAYS_TO_SIGN_IN_DESCRIPTOR = msg({
	message: 'Other ways to sign in',
	comment: 'Small heading above sign-in buttons other than email, such as single sign-on or signing in with a browser.',
});

export const ACCOUNT_SIGN_UP_EXPIRED_DESCRIPTOR = msg({
	message: 'This sign-up attempt expired. Start again.',
	comment:
		'Status on a sign-up step when the attempt timed out and could not be renewed. A button to start again follows.',
});

export const START_AGAIN_DESCRIPTOR = msg({
	message: 'Start again',
	comment:
		'Button that goes back to the email field of the sign-in screen after a sign-up attempt expired. The email is kept.',
});

export const ENTER_YOUR_EMAIL_DESCRIPTOR = msg({
	message: 'Enter your email address.',
	comment: 'Error under an email field on a sign-in, sign-up or password reset screen when it was left empty.',
});

export const EMAIL_FORMAT_DESCRIPTOR = msg({
	message: 'Enter an email address like name@example.com.',
	comment: 'Error under an email field when the text is not an email address. Keep name@example.com as it is.',
});

export const CONTINUE_TO_APP_DESCRIPTOR = msg({
	message: 'Continue to {productName}',
	comment:
		'Primary button on a finished or closed screen, such as a verified email or a used gift link. It opens the app or sign-in. productName is the app name, such as Fluxer.',
});
