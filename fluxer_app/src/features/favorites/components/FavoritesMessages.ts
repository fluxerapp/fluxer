// SPDX-License-Identifier: AGPL-3.0-or-later

import type {FavoriteKindFilter, FavoriteSort} from '@app/features/favorites/state/FavoriteItems';
import type {MessageDescriptor} from '@lingui/core';
import {msg} from '@lingui/core/macro';

export const ADD_FROM_LINKS_DESCRIPTOR = msg({
	message: 'Add from links',
	comment:
		'Menu item, button and dialog title for adding web links to Favorites. People can paste one link or many at once.',
});
export const UPLOAD_FILES_DESCRIPTOR = msg({
	message: 'Upload files',
	comment:
		'Menu item and button that adds one or more images, GIFs, videos or audio files from this device to Favorites.',
});
export const DROP_TO_ADD_DESCRIPTOR = msg({
	message: 'Drop files to add them to Favorites',
	comment: 'Shown over Favorites while someone drags files from their device over it.',
});
export const DROP_LINKS_TO_ADD_DESCRIPTOR = msg({
	message: 'Drop links to add them to Favorites',
	comment: 'Shown over Favorites while someone drags links or text with links in it over it.',
});
export const OPEN_FAVORITE_PREVIEW_DESCRIPTOR = msg({
	message: 'Open {title}',
	comment:
		'Accessible label for a favorite thumbnail in the Favorites library that opens the media viewer. Preserve {title}; it is inserted by code.',
});
export const ADD_TO_FAVORITES_DESCRIPTOR = msg({
	message: 'Add to Favorites',
	comment: 'Menu item and button that adds an image, GIF, video, sticker or link to Favorites.',
});
export const REMOVE_FROM_FAVORITES_DESCRIPTOR = msg({
	message: 'Remove from Favorites',
	comment: 'Menu item and button that removes an item from Favorites.',
});
export const SEARCH_FAVORITES_DESCRIPTOR = msg({
	message: 'Search favorites',
	comment: 'Placeholder of the search box in the Favorites tab and in Favorites settings.',
});
export const FAVORITES_OPTIONS_DESCRIPTOR = msg({
	message: 'Favorites options',
	comment: 'Tooltip and accessible label of the menu button next to the Favorites search box.',
});
export const SEND_DESCRIPTOR = msg({message: 'Send', comment: 'Menu item that sends a favorite in the current chat.'});
export const RENAME_DESCRIPTOR = msg({message: 'Rename', comment: 'Menu item that renames a favorite in place.'});
export const EDIT_TAGS_DESCRIPTOR = msg({
	message: 'Edit tags',
	comment: 'Menu item that opens a small editor for the search tags of a favorite.',
});
export const COPY_LINK_DESCRIPTOR = msg({
	message: 'Copy link',
	comment: 'Menu item that copies the link of a favorite.',
});
export const JUMP_TO_MESSAGE_DESCRIPTOR = msg({
	message: 'Jump to message',
	comment: 'Menu item that opens the message a favorite came from.',
});
export const SHOW_IN_FOLDER_DESCRIPTOR = msg({
	message: 'Show in folder',
	comment: 'Desktop app menu item that shows the copy of a favorite in the folder on this computer.',
});
export const DOWNLOAD_DESCRIPTOR = msg({
	message: 'Download',
	comment: 'Menu item that downloads the file of a favorite.',
});
export const RESTORE_DESCRIPTOR = msg({
	message: 'Restore',
	comment:
		'Button and menu item on a favorite whose original file is no longer available. It uploads the copy on this computer again.',
});
export const FILE_MISSING_DESCRIPTOR = msg({
	message: 'File missing',
	comment:
		'Shown on a favorite whose original file is no longer available, for example because its message was deleted. Used on tiles, in lists and in the details line.',
});
export const NAMED_FILE_MISSING_DESCRIPTOR = msg({
	message: '{name}, file missing',
	comment:
		'Accessible label of a tile in the Favorites tab whose original file is no longer available. name is the item name.',
});
export const COPY_EXPIRED_DESCRIPTOR = msg({
	message: 'Copy expired',
	comment:
		'Shown on a favorite whose kept file expired because it was not sent for a long time. Used on tiles, in lists and in the details line.',
});
export const NAMED_COPY_EXPIRED_DESCRIPTOR = msg({
	message: '{name}, copy expired',
	comment: 'Accessible label of a tile in the Favorites tab whose kept file expired. name is the item name.',
});
export const COPY_EXPIRED_HINT_DESCRIPTOR = msg({
	message: 'This copy has expired. You can remove it or upload it again.',
	comment:
		'Tooltip and toast on a favorite whose kept file expired. It cannot be sent until the file is uploaded again.',
});
export const RESTORE_EXPIRED_FAILED_DESCRIPTOR = msg({
	message: "Couldn't bring back {name}. Its copy has expired.",
	comment:
		'Toast shown when sending a favorite whose kept file expired, and uploading the copy on this computer again did not work. name is the item name.',
});
export const KEPT_UNTIL_DESCRIPTOR = msg({
	message: 'Kept until {date}, sending it keeps it longer',
	comment:
		'Shown in the favorite editor for a file Fluxer keeps. date is the day the file expires if it is not sent, such as 12 Mar 2027.',
});
export const UPLOAD_AGAIN_DESCRIPTOR = msg({
	message: 'Upload again',
	comment:
		'Button on a favorite whose file is missing or whose kept file expired. It opens a file picker to upload the same file again.',
});
export const FAVORITE_META_DESCRIPTOR = msg({
	message: '{kind}, {detail}',
	comment:
		'Details line of a favorite. kind is its type, such as Image or GIF. detail is its file size, such as 39.1 kB, or the website of a link.',
});
export const ADDED_ON_DESCRIPTOR = msg({
	message: 'Added {date}',
	comment: 'Shown in the favorite editor. date is the day it was added, such as Dec 8.',
});
export const RESTORE_ITEM_DESCRIPTOR = msg({
	message: 'Restore {name}',
	comment:
		'Accessible label of a tile in the Favorites tab whose original file is no longer available. Activating it uploads the copy on this computer again. name is the item name.',
});
export const SEND_FAVORITE_DESCRIPTOR = msg({
	message: 'Send {name}',
	comment: 'Accessible label of a tile in the Favorites tab. Activating it sends the item. name is the item name.',
});
export const NAME_DESCRIPTOR = msg({message: 'Name', comment: 'Label of the name field of a favorite.'});
export const TAGS_DESCRIPTOR = msg({message: 'Tags', comment: 'Label of the tags field of a favorite.'});
export const ALT_TEXT_DESCRIPTOR = msg({
	message: 'Alt text',
	comment: 'Label of the field that describes a favorite for people using screen readers.',
});
export const ALT_TEXT_PLACEHOLDER_DESCRIPTOR = msg({
	message: 'Describe it for people using screen readers',
	comment: 'Placeholder of the alt text field of a favorite.',
});
export const TAGS_PLACEHOLDER_DESCRIPTOR = msg({
	message: 'Separate tags with commas',
	comment: 'Placeholder of the tags field of a favorite. Tags are typed as one line with commas between them.',
});
export const SORT_BY_DESCRIPTOR = msg({message: 'Sort by', comment: 'Menu that changes the order of favorites.'});
export const SHOW_PROVIDER_GIFS_DESCRIPTOR = msg({
	message: 'Show {gifProviderName} GIFs',
	comment:
		'Checkbox menu item and button in the Favorites picker. When off, favorite GIFs from the GIF provider are hidden from the picker. Preserve {gifProviderName}; it is inserted by code.',
});
export const PROVIDER_GIFS_HIDDEN_DESCRIPTOR = msg({
	message: '{gifProviderName} GIFs are hidden',
	comment:
		'Empty-state title in the Favorites picker when every favorite is a GIF from the GIF provider and those are hidden. Preserve {gifProviderName}; it is inserted by code.',
});
export const EVERY_FAVORITE_IS_PROVIDER_GIF_DESCRIPTOR = msg({
	message: 'All your favorites are {gifProviderName} GIFs.',
	comment:
		'Empty-state text in the Favorites picker when every favorite is a GIF from the GIF provider and those are hidden. Preserve {gifProviderName}; it is inserted by code.',
});
export const TYPE_DESCRIPTOR = msg({
	message: 'Type',
	comment: 'Menu that filters favorites by type, such as only GIFs. Used on phones.',
});
export const EXPORT_FAVORITES_DESCRIPTOR = msg({
	message: 'Export favorites',
	comment: 'Menu item and button that saves every favorite with its file, name and tags in one .zip file.',
});
export const FAVORITES_SETTINGS_DESCRIPTOR = msg({
	message: 'Favorites settings',
	comment: 'Menu item that opens the Favorites tab in settings.',
});
export const HOW_FAVORITES_WORKS_DESCRIPTOR = msg({
	message: 'How Favorites works',
	comment: 'Link to the help article about Favorites.',
});
export const LEARN_MORE_DESCRIPTOR = msg({
	message: 'Learn more',
	comment: 'Link to the section of the Favorites help article about this setting.',
});
export const OPEN_FAVORITES_DESCRIPTOR = msg({
	message: 'Open Favorites',
	comment: 'Shown next to the keyboard shortcut that opens the Favorites tab.',
});
export const YOUR_FAVORITES_DESCRIPTOR = msg({
	message: 'Your favorites',
	comment: 'Heading of the list of favorites in Favorites settings, also its entry in the settings sidebar.',
});

export const FAVORITES_DISPLAY_DESCRIPTOR = msg({
	message: 'Display',
	context: 'chat-settings-section',
	comment: 'Heading of the switches that choose where favorites show up in chat.',
});
export const FAVORITES_TRANSFER_DESCRIPTOR = msg({
	message: 'Export and import',
	comment: 'Heading in Favorites settings.',
});
export const COPIES_ON_THIS_COMPUTER_DESCRIPTOR = msg({
	message: 'Copies on this computer',
	comment: 'Heading of the desktop app feature that keeps a copy of every favorite in a folder.',
});
export const COPIES_DESKTOP_ONLY_DESCRIPTOR = msg({
	message: 'The desktop app can keep a copy of every favorite in a folder you choose.',
	comment: 'Note in Favorites settings in the web app, under the heading Copies on this computer.',
});
export const GET_DESKTOP_APP_DESCRIPTOR = msg({
	message: 'Get the desktop app',
	comment: 'Link to the desktop app download page.',
});
export const NO_FAVORITES_YET_DESCRIPTOR = msg({
	message: 'No favorites yet',
	comment: 'Empty state title of the Favorites tab and settings.',
});
export const EMPTY_HINT_DESKTOP_DESCRIPTOR = msg({
	message: 'Hover any media and select the star, or right-click it',
	comment: 'Text in the empty Favorites tab on computers. Media means an image, GIF or video in chat.',
});
export const EMPTY_HINT_TOUCH_DESCRIPTOR = msg({
	message: 'Press and hold any media, then tap Add to Favorites',
	comment: 'Text in the empty Favorites tab on phones and tablets. Media means an image, GIF or video in chat.',
});
export const IMPORT_FAVORITES_DESCRIPTOR = msg({
	message: 'Import favorites',
	comment:
		'Button in the empty Favorites tab and in Favorites settings that adds favorites from an exported .zip file.',
});
export const NO_RESULTS_DESCRIPTOR = msg({
	message: 'No results',
	comment: 'Title when a search or filter in Favorites finds nothing.',
});
export const TRY_ANOTHER_SEARCH_DESCRIPTOR = msg({
	message: 'Try another word or show all types.',
	comment: 'Text when a search in Favorites finds nothing while a type filter such as GIFs is on.',
});
export const TRY_ANOTHER_WORD_DESCRIPTOR = msg({
	message: 'Try another word.',
	comment: 'Text when a search in Favorites finds nothing and every type is shown.',
});
export const CHECK_CONNECTION_DESCRIPTOR = msg({
	message: 'Check your connection and try again.',
	comment: 'Shown under the title when favorites or bookmarks failed to load. A Try again button follows.',
});
export const LOAD_FAILED_DESCRIPTOR = msg({
	message: "Couldn't load favorites",
	comment: 'Shown in the Favorites tab and in Favorites settings when the list of favorites failed to load.',
});
export const LOAD_STALE_DESCRIPTOR = msg({
	message: "Couldn't refresh favorites. What you see may be out of date.",
	comment: 'Note above favorites saved on this device when loading the latest list failed. Followed by Try again.',
});
export const TRANSFER_PREPARING_DESCRIPTOR = msg({
	message: '{kind, select, export {Getting your favorites ready} other {Reading the file}}',
	comment:
		'Shown while an export of favorites collects the list of favorites, or while an import reads the chosen file, before the progress count starts.',
});
export const TRANSFER_RUNNING_DESCRIPTOR = msg({
	message: '{kind, select, export {Exporting favorites} other {Importing favorites}}',
	comment:
		'Read out by screen readers when an export or import of favorites starts, in place of the count that keeps changing.',
});
export const TRANSFER_PROGRESS_DESCRIPTOR = msg({
	message:
		'{kind, select, export {Exporting {done, number} of {total, number}} other {Importing {done, number} of {total, number}}}',
	comment: 'Progress of an export or import of favorites.',
});
export const RESULTS_FOR_DESCRIPTOR = msg({
	message:
		'{count, plural, one {# result for "{query}" in names and tags} other {# results for "{query}" in names and tags}}',
	comment: 'Line above Favorites search results. query is what the person typed.',
});
export const FIRST_FAVORITE_TITLE_DESCRIPTOR = msg({
	message: 'Your first favorite is here',
	comment: 'Title of the one-time hint shown after someone adds their first favorite.',
});
export const FIRST_FAVORITE_TEXT_DESCRIPTOR = msg({
	message: 'Everything you add shows up in this tab. Select one to send it, or rename and tag it from its menu.',
	comment: 'Text of the one-time hint shown after someone adds their first favorite.',
});
export const GOT_IT_DESCRIPTOR = msg({message: 'Got it', comment: 'Button that closes the first favorite hint.'});
export const SHOWING_NEWEST_DESCRIPTOR = msg({
	message: 'Showing results from your newest {count} favorites',
	comment: 'Note under search results when only part of a very large collection could be searched.',
});

export const KIND_LABELS: Record<FavoriteKindFilter, MessageDescriptor> = {
	all: msg({message: 'All favorites', comment: 'Filter that shows every favorite.'}),
	image: msg({message: 'Images', comment: 'Filter that shows only image favorites.'}),
	gif: msg({message: 'GIFs', comment: 'Filter that shows only GIF favorites.'}),
	video: msg({message: 'Videos', comment: 'Filter that shows only video favorites.'}),
	sticker: msg({message: 'Stickers', comment: 'Filter that shows only sticker favorites.'}),
	link: msg({message: 'Links', comment: 'Filter that shows only link favorites.'}),
	audio: msg({message: 'Audio', comment: 'Filter that shows only audio favorites.'}),
};

export const KIND_SINGULAR: Record<Exclude<FavoriteKindFilter, 'all'>, MessageDescriptor> = {
	image: msg({message: 'Image', comment: 'Type of a favorite, shown in its details line.'}),
	gif: msg({message: 'GIF', comment: 'Type of a favorite, shown in its details line.'}),
	video: msg({message: 'Video', comment: 'Type of a favorite, shown in its details line.'}),
	sticker: msg({message: 'Sticker', comment: 'Type of a favorite, shown in its details line.'}),
	link: msg({message: 'Link', comment: 'Type of a favorite, shown in its details line.'}),
	audio: msg({message: 'Audio', comment: 'Type of a favorite, shown in its details line.'}),
};

export const RESTORED_FILES_DESCRIPTOR = msg({
	message: '{count, plural, one {Restored # file} other {Restored # files}}',
	comment: 'Toast after missing favorite files were uploaded again from this computer or from an imported file.',
});

export const RESTORED_FILES_SENTENCE_DESCRIPTOR = msg({
	message: '{count, plural, one {Restored # file.} other {Restored # files.}}',
	comment: 'Sentence in a longer toast after an import, saying how many missing favorite files were uploaded again.',
});

export const RECENTLY_USED_DESCRIPTOR = msg({
	message: 'Recently used',
	comment: 'Filter and sort option for favorites, the ones sent most recently first.',
});

export const SORT_LABELS: Record<FavoriteSort, MessageDescriptor> = {
	added: msg({message: 'Recently added', comment: 'Sort option for favorites, newest first.'}),
	used: RECENTLY_USED_DESCRIPTOR,
	name: msg({message: 'Name', comment: 'Sort option for favorites, by name A to Z.'}),
	size: msg({message: 'Size', comment: 'Sort option for favorites, largest first.'}),
};
