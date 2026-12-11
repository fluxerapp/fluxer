// SPDX-License-Identifier: AGPL-3.0-or-later

import stageTokens from '@app/features/voice/components/stage/StageTokens.module.css';
import {clsx} from 'clsx';

export const CALL_SURFACE_CLASS_NAME = clsx('theme-dark', stageTokens.tokens, stageTokens.surface);
