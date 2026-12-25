// SPDX-License-Identifier: AGPL-3.0-or-later

export interface ListedInputDevice {
	readonly deviceId: string;
	readonly label: string;
}

const DEFAULT_ROUTE_DEVICE_IDS: ReadonlySet<string> = new Set(['', 'default', 'communications']);

export function isDefaultRouteOrUnlabelled(device: ListedInputDevice): boolean {
	return DEFAULT_ROUTE_DEVICE_IDS.has(device.deviceId) || device.label.trim().length === 0;
}

export function needsMicrophoneDeviceNotice(devices: ReadonlyArray<ListedInputDevice>): boolean {
	return devices.every(isDefaultRouteOrUnlabelled);
}
