// SPDX-License-Identifier: AGPL-3.0-or-later

import {selectOverrideMembers} from '@app/features/app/components/dialogs/shared/AddOverrideMemberSearch';
import type {Channel} from '@app/features/channel/models/Channel';
import Channels from '@app/features/channel/state/Channels';
import GuildMembers from '@app/features/member/state/GuildMembers';
import MemberSearch, {type SearchContext} from '@app/features/member/state/MemberSearch';
import Relationships from '@app/features/relationship/state/Relationships';
import {Combobox} from '@app/features/ui/components/form/FormCombobox';
import type {User} from '@app/features/user/models/User';
import Users from '@app/features/user/state/Users';
import * as NicknameUtils from '@app/features/user/utils/NicknameUtils';
import {RelationshipTypes} from '@fluxer/constants/src/UserConstants';
import type {UserPartial} from '@fluxer/schema/src/domains/user/UserResponseSchemas';
import {msg} from '@lingui/core/macro';
import {useLingui} from '@lingui/react/macro';
import {observer} from 'mobx-react-lite';
import {useEffect, useMemo, useRef, useState} from 'react';

const CHOOSE_PERSON_DESCRIPTOR = msg({
	message: 'Choose a person',
	comment: 'Placeholder of the person picker in the gift send dialog.',
});

const MEMBER_LIMIT = 25;
const MEMBER_FETCH_DEBOUNCE_MS = 300;

interface GiftRecipientFieldProps {
	ariaLabel: string;
	value: string | null;
	fallbackUser: UserPartial | null;
	guildId: string | null;
	privateChannel: Channel | null;
	excludedUserId: string | null;
	disabled: boolean;
	onChange: (userId: string | null) => void;
}

interface RecipientOption {
	value: string;
	label: string;
}

function canReceive(user: User | undefined, excludedUserId: string | null): user is User {
	return user !== undefined && !user.bot && user.id !== excludedUserId;
}

function privateRecipients(privateChannel: Channel | null, excludedUserId: string | null): Array<User> {
	const ids = new Set<string>();
	for (const relationship of Relationships.getRelationships()) {
		if (relationship.type === RelationshipTypes.FRIEND) ids.add(relationship.id);
	}
	for (const channel of Channels.dmChannels) {
		if (channel.isDM()) {
			const recipientId = channel.getRecipientId();
			if (recipientId) ids.add(recipientId);
		}
	}
	for (const id of privateChannel?.recipientIds ?? []) ids.add(id);
	return Array.from(ids)
		.map((id) => Users.getUser(id))
		.filter((user) => canReceive(user, excludedUserId));
}

export const GiftRecipientField = observer(function GiftRecipientField({
	ariaLabel,
	value,
	fallbackUser,
	guildId,
	privateChannel,
	excludedUserId,
	disabled,
	onChange,
}: GiftRecipientFieldProps) {
	const {i18n} = useLingui();
	const [query, setQuery] = useState('');
	const [workerMemberIds, setWorkerMemberIds] = useState<Array<string>>([]);
	const searchContextRef = useRef<SearchContext | null>(null);
	useEffect(() => {
		if (guildId === null) return;
		const context = MemberSearch.getSearchContext((results) => {
			setWorkerMemberIds(results.map((result) => result.id));
		}, MEMBER_LIMIT);
		searchContextRef.current = context;
		return () => {
			context.destroy();
			searchContextRef.current = null;
		};
	}, [guildId]);
	useEffect(() => {
		if (guildId === null) return;
		const trimmed = query.trim();
		const context = searchContextRef.current;
		if (trimmed.length === 0) {
			context?.cancelSearch();
			setWorkerMemberIds([]);
			return;
		}
		context?.beginSearch(trimmed, {guild: guildId});
		if (GuildMembers.isGuildFullyLoaded(guildId)) return;
		const timer = setTimeout(() => {
			void MemberSearch.fetchMembersInBackground(trimmed, [guildId], guildId);
		}, MEMBER_FETCH_DEBOUNCE_MS);
		return () => clearTimeout(timer);
	}, [guildId, query]);
	const options = useMemo<Array<RecipientOption>>(() => {
		const people: Array<RecipientOption> =
			guildId !== null
				? selectOverrideMembers({
						cachedMembers: GuildMembers.getMembers(guildId),
						workerMemberIds,
						resolveMember: (userId) => GuildMembers.getMember(guildId, userId),
						excludedIds: new Set(excludedUserId ? [excludedUserId] : []),
						guildId,
						query,
						limit: MEMBER_LIMIT,
					})
						.filter((member) => !member.user.bot)
						.map((member) => ({value: member.user.id, label: NicknameUtils.getNickname(member.user, guildId)}))
				: privateRecipients(privateChannel, excludedUserId)
						.map((user) => ({value: user.id, label: NicknameUtils.getDisplayName(user)}))
						.sort((a, b) => a.label.localeCompare(b.label));
		if (value !== null && !people.some((option) => option.value === value)) {
			const selected = Users.getUser(value) ?? fallbackUser;
			if (selected) people.unshift({value, label: NicknameUtils.getDisplayName(selected)});
		}
		return people;
	}, [excludedUserId, fallbackUser, guildId, privateChannel, query, value, workerMemberIds]);
	return (
		<Combobox<string | null, RecipientOption>
			aria-label={ariaLabel}
			value={value}
			options={options}
			onChange={onChange}
			onInputValueChange={setQuery}
			placeholder={i18n._(CHOOSE_PERSON_DESCRIPTOR)}
			isSearchable
			disabled={disabled}
			data-flx="gift.gift-recipient-field.combobox"
		/>
	);
});
