// SPDX-License-Identifier: AGPL-3.0-or-later

import {AnnouncementChannelIcon} from '@app/features/ui/components/icons/AnnouncementChannelIcon';
import {EncryptedVoiceChannelIcon} from '@app/features/ui/components/icons/EncryptedVoiceChannelIcon';
import {ForumChannelIcon} from '@app/features/ui/components/icons/ForumChannelIcon';
import {LinkChannelIcon} from '@app/features/ui/components/icons/LinkChannelIcon';
import {LockedAnnouncementChannelIcon} from '@app/features/ui/components/icons/LockedAnnouncementChannelIcon';
import {LockedForumChannelIcon} from '@app/features/ui/components/icons/LockedForumChannelIcon';
import {LockedLinkChannelIcon} from '@app/features/ui/components/icons/LockedLinkChannelIcon';
import {LockedMediaChannelIcon} from '@app/features/ui/components/icons/LockedMediaChannelIcon';
import {LockedStageChannelIcon} from '@app/features/ui/components/icons/LockedStageChannelIcon';
import {LockedTextChannelIcon} from '@app/features/ui/components/icons/LockedTextChannelIcon';
import {LockedVoiceChannelIcon} from '@app/features/ui/components/icons/LockedVoiceChannelIcon';
import {MatureAnnouncementChannelIcon} from '@app/features/ui/components/icons/MatureAnnouncementChannelIcon';
import {MatureForumChannelIcon} from '@app/features/ui/components/icons/MatureForumChannelIcon';
import {MatureLinkChannelIcon} from '@app/features/ui/components/icons/MatureLinkChannelIcon';
import {MatureMediaChannelIcon} from '@app/features/ui/components/icons/MatureMediaChannelIcon';
import {MatureStageChannelIcon} from '@app/features/ui/components/icons/MatureStageChannelIcon';
import {MatureTextChannelIcon} from '@app/features/ui/components/icons/MatureTextChannelIcon';
import {MatureVoiceChannelIcon} from '@app/features/ui/components/icons/MatureVoiceChannelIcon';
import {MediaChannelIcon} from '@app/features/ui/components/icons/MediaChannelIcon';
import {PrivateThreadChannelIcon} from '@app/features/ui/components/icons/PrivateThreadChannelIcon';
import {StageChannelIcon} from '@app/features/ui/components/icons/StageChannelIcon';
import {TextChannelIcon} from '@app/features/ui/components/icons/TextChannelIcon';
import {ThreadChannelIcon} from '@app/features/ui/components/icons/ThreadChannelIcon';
import {VoiceChannelIcon} from '@app/features/ui/components/icons/VoiceChannelIcon';
import {
	AtIcon,
	AtomIcon,
	BellIcon,
	BookmarkSimpleIcon,
	ChatCircleIcon,
	CompassIcon,
	CrownIcon,
	type Icon,
	type IconWeight,
	NotePencilIcon,
	StarIcon,
	TicketIcon,
	UserCircleIcon,
	UserIcon,
	UsersIcon,
} from '@phosphor-icons/react';

interface TabGlyph {
	readonly glyph: Icon;
	readonly weight: IconWeight;
}

const TAB_GLYPHS = {
	friends: {glyph: UsersIcon, weight: 'fill'},
	favorites: {glyph: StarIcon, weight: 'fill'},
	explore: {glyph: CompassIcon, weight: 'fill'},
	bookmarks: {glyph: BookmarkSimpleIcon, weight: 'fill'},
	mentions: {glyph: AtIcon, weight: 'bold'},
	notifications: {glyph: BellIcon, weight: 'fill'},
	you: {glyph: UserCircleIcon, weight: 'fill'},
	premium_atom: {glyph: AtomIcon, weight: 'fill'},
	premium_crown: {glyph: CrownIcon, weight: 'fill'},
	operator_pass: {glyph: TicketIcon, weight: 'fill'},
	profile: {glyph: UserIcon, weight: 'fill'},
	fallback: {glyph: ChatCircleIcon, weight: 'fill'},
	dm: {glyph: AtIcon, weight: 'fill'},
	notes: {glyph: NotePencilIcon, weight: 'fill'},
	text: {glyph: TextChannelIcon, weight: 'fill'},
	text_locked: {glyph: LockedTextChannelIcon, weight: 'fill'},
	text_mature: {glyph: MatureTextChannelIcon, weight: 'fill'},
	announcement: {glyph: AnnouncementChannelIcon, weight: 'fill'},
	announcement_locked: {glyph: LockedAnnouncementChannelIcon, weight: 'fill'},
	announcement_mature: {glyph: MatureAnnouncementChannelIcon, weight: 'fill'},
	voice: {glyph: VoiceChannelIcon, weight: 'fill'},
	voice_locked: {glyph: LockedVoiceChannelIcon, weight: 'fill'},
	voice_mature: {glyph: MatureVoiceChannelIcon, weight: 'fill'},
	voice_encrypted: {glyph: EncryptedVoiceChannelIcon, weight: 'fill'},
	stage: {glyph: StageChannelIcon, weight: 'fill'},
	stage_locked: {glyph: LockedStageChannelIcon, weight: 'fill'},
	stage_mature: {glyph: MatureStageChannelIcon, weight: 'fill'},
	link: {glyph: LinkChannelIcon, weight: 'fill'},
	link_locked: {glyph: LockedLinkChannelIcon, weight: 'fill'},
	link_mature: {glyph: MatureLinkChannelIcon, weight: 'fill'},
	forum: {glyph: ForumChannelIcon, weight: 'fill'},
	forum_locked: {glyph: LockedForumChannelIcon, weight: 'fill'},
	forum_mature: {glyph: MatureForumChannelIcon, weight: 'fill'},
	media: {glyph: MediaChannelIcon, weight: 'fill'},
	media_locked: {glyph: LockedMediaChannelIcon, weight: 'fill'},
	media_mature: {glyph: MatureMediaChannelIcon, weight: 'fill'},
	thread: {glyph: ThreadChannelIcon, weight: 'fill'},
	thread_private: {glyph: PrivateThreadChannelIcon, weight: 'fill'},
} as const satisfies Readonly<Record<string, TabGlyph>>;

type TabGlyphKind = keyof typeof TAB_GLYPHS;
type TabImageKind = 'avatar' | 'guild';
export type TabIconKind = TabGlyphKind | TabImageKind;

export function tabGlyphKindOf(glyph: unknown): TabGlyphKind | null {
	for (const [kind, entry] of Object.entries(TAB_GLYPHS)) {
		if (entry.glyph === glyph) return kind as TabGlyphKind;
	}
	return null;
}

function isTabGlyphKind(kind: string): kind is TabGlyphKind {
	return Object.hasOwn(TAB_GLYPHS, kind);
}

export function TabGlyph({kind, size}: {readonly kind: string; readonly size: string}) {
	const entry = TAB_GLYPHS[isTabGlyphKind(kind) ? kind : 'fallback'];
	const Glyph = entry.glyph;
	return <Glyph size={size} weight={entry.weight} aria-hidden data-flx="desktop-tabs.tab-icons.glyph" />;
}
