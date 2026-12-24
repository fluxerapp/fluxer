// SPDX-License-Identifier: AGPL-3.0-or-later

#ifndef FLUXER_OPUS_MATH_H
#define FLUXER_OPUS_MATH_H
double fluxer_opus_exp(double x);
double fluxer_opus_log(double x);
double fluxer_opus_log10(double x);
double fluxer_opus_pow(double x, double y);
double fluxer_opus_cos(double x);
double fluxer_opus_acos(double x);
#define exp(x) fluxer_opus_exp(x)
#define log(x) fluxer_opus_log(x)
#define log10(x) fluxer_opus_log10(x)
#define pow(x, y) fluxer_opus_pow(x, y)
#define cos(x) fluxer_opus_cos(x)
#define acos(x) fluxer_opus_acos(x)
#define fabs(x) __builtin_fabs(x)
#define fabsf(x) __builtin_fabsf(x)
#define floor(x) __builtin_floor(x)
#define floorf(x) __builtin_floorf(x)
#define ceil(x) __builtin_ceil(x)
#define ceilf(x) __builtin_ceilf(x)
#define sqrt(x) __builtin_sqrt(x)
#define sqrtf(x) __builtin_sqrtf(x)
#define rint(x) __builtin_rint(x)
#define rintf(x) __builtin_rintf(x)
#define isnan(x) __builtin_isnan(x)
#define lrint(x) ((long)__builtin_rint(x))
#define lrintf(x) ((long)__builtin_rintf(x))
#define M_PI 3.14159265358979323846
#endif
