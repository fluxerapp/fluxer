// SPDX-License-Identifier: AGPL-3.0-or-later

#ifndef FLUXER_OPUS_STDLIB_H
#define FLUXER_OPUS_STDLIB_H
#include <stddef.h>
void* fluxer_opus_malloc(size_t size);
void fluxer_opus_free(void* ptr);
void* fluxer_opus_realloc(void* ptr, size_t size);
#define malloc(size) fluxer_opus_malloc(size)
#define calloc(nmemb, size) fluxer_opus_malloc((nmemb) * (size))
#define free(ptr) fluxer_opus_free(ptr)
#define realloc(ptr, size) fluxer_opus_realloc(ptr, size)
#define abort() __builtin_trap()
static inline int abs(int x) { return x < 0 ? -x : x; }
#endif
