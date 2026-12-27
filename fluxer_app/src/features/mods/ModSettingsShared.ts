// SPDX-License-Identifier: AGPL-3.0-or-later

export const AUDIO_ACCEPT = '.mp3,.ogg,.opus,.wav,.m4a,.aac,.flac,.webm';
export const WALLPAPER_ACCEPT = '.png,.jpg,.jpeg,.gif,.webp,.avif,.mp4,.webm';
export const NOT_WALLPAPER_MESSAGE = "This file can't be a wallpaper. Use PNG, JPG, GIF, WebP, AVIF, MP4 or WebM.";
export const NOT_AUDIO_MESSAGE = "These files aren't audio that Fluxer can play. Use MP3, OGG, WAV, M4A or FLAC.";
export const formatVolume = (value: number): string => `${Math.round(value)}%`;
