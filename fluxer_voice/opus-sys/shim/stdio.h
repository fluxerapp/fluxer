// SPDX-License-Identifier: AGPL-3.0-or-later

#ifndef FLUXER_OPUS_STDIO_H
#define FLUXER_OPUS_STDIO_H
#include <stddef.h>
typedef struct FluxerOpusFile FILE;
#define stderr ((FILE*)0)
#define stdout ((FILE*)0)
#define fprintf(f, ...) ((void)0)
#define printf(...) ((void)0)
#define fflush(f) ((void)0)
#endif
