// SPDX-License-Identifier: AGPL-3.0-or-later

export const anchorMoves: Record<string, Record<string, string>> = {
	'/operator/': {
		backups: '/operator/backups/',
		'what-you-need': '/operator/requirements/',
		'where-fluxer-keeps-its-files': '/operator/how-it-works/#where-data-is-kept',
		'without-a-public-ip-address': '/operator/platforms/cloudflare-tunnel/',
		'without-https': '/operator/requirements/#trusting-fluxers-own-authority',
	},
	'/operator/build-from-source/': {
		ports: '/operator/requirements/#ports',
		'what-a-new-install-runs': '/operator/how-it-works/#what-runs',
	},
	'/operator/running/': {
		'back-up-and-restore': '/operator/backups/',
		'change-a-setting': '/operator/configuration/#change-a-setting',
		'custom-badges-and-rollbacks': '/operator/upgrades/#go-back-a-version',
		'email-and-branding': '/operator/email/',
		'going-back-and-old-data': '/operator/upgrades/#go-back-a-version',
		'new-installs': '/operator/#which-setup-fits-you',
		'roll-back': '/operator/upgrades/#go-back-a-version',
		'run-fluxer-with-fewer-services': '/operator/moving/',
		'run-fluxer-without-containers': '/operator/linux/',
		'run-more-than-one-instance-on-a-host': '/operator/multiple-instances/',
		'signed-attachment-links': '/operator/settings/#fluxer_media_proxy_attachment_signature_mode',
		upgrade: '/operator/upgrades/#upgrade',
		'upgrade-by-itself': '/operator/upgrades/#automatic-upgrades',
		'uploads-after-the-move-off-seaweedfs': '/operator/configuration/#move-uploads-to-s3-and-back',
	},
	'/operator/rexctl/': {
		'rexctl-eject': '/operator/rexctl/#rexctl-detach',
		'rexctl-takeover': '/operator/rexctl/#rexctl-adopt',
	},
	'/http-api/guilds/': {
		guildbancreaterequest: '/http-api/guild-moderation/#create-or-replace-guild-ban',
	},
};
