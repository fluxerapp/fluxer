// SPDX-License-Identifier: AGPL-3.0-or-later

export interface VoiceModerationViewer {
	isCurrentUser: boolean;
	canMuteMembers: boolean;
	canDeafenMembers: boolean;
	canMoveMembers: boolean;
	canManageTarget: boolean;
}

export interface VoiceModerationItems {
	serverMute: boolean;
	serverDeafen: boolean;
	disconnect: boolean;
}

export function resolveVoiceModerationItems(viewer: VoiceModerationViewer): VoiceModerationItems {
	const canModerate = viewer.isCurrentUser || viewer.canManageTarget;
	return {
		serverMute: canModerate && viewer.canMuteMembers,
		serverDeafen: canModerate && viewer.canDeafenMembers,
		disconnect: !viewer.isCurrentUser && viewer.canMoveMembers && viewer.canManageTarget,
	};
}

export function canPickVoiceMoveTarget(options: {
	isSelf: boolean;
	canConnect: boolean;
	canMoveMembers: boolean;
}): boolean {
	return options.canConnect && (options.isSelf || options.canMoveMembers);
}
