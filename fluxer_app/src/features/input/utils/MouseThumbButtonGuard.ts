// SPDX-License-Identifier: AGPL-3.0-or-later

const THUMB_MOUSE_BUTTONS: ReadonlySet<number> = new Set([3, 4]);

function guardedButton(event: Event, isBound: (button: number) => boolean): boolean {
	const button = (event as MouseEvent).button;
	return THUMB_MOUSE_BUTTONS.has(button) && isBound(button);
}

export function installThumbButtonGuard(target: EventTarget, isBound: (button: number) => boolean): () => void {
	const onMouseUp = (event: Event) => {
		if (!guardedButton(event, isBound)) return;
		event.preventDefault();
	};
	const onAuxClick = (event: Event) => {
		if (!guardedButton(event, isBound)) return;
		event.preventDefault();
		event.stopPropagation();
	};
	target.addEventListener('mouseup', onMouseUp, {capture: true});
	target.addEventListener('auxclick', onAuxClick, {capture: true});
	return () => {
		target.removeEventListener('mouseup', onMouseUp, {capture: true});
		target.removeEventListener('auxclick', onAuxClick, {capture: true});
	};
}
