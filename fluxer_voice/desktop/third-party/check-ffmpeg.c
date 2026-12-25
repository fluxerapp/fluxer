// SPDX-License-Identifier: AGPL-3.0-or-later

#include <stdio.h>
#include <string.h>

#include <libavcodec/avcodec.h>
#include <libavformat/avformat.h>
#include <libavutil/avutil.h>
#include <libavutil/hwcontext.h>
#include <libswscale/swscale.h>

static int print_build(void) {
    printf("avutil_configuration %s\n", avutil_configuration());
    printf("avutil_license %s\n", avutil_license());
    printf("avcodec_version %u\n", avcodec_version());
    printf("avformat_version %u\n", avformat_version());
    printf("swscale_version %u\n", swscale_version());
    if (strcmp(avutil_configuration(), avcodec_configuration()) != 0) {
        fprintf(stderr, "libavcodec was configured differently from libavutil\n");
        return 1;
    }
    return 0;
}

static void print_encoders(void) {
    void *state = NULL;
    const AVCodec *codec;
    while ((codec = av_codec_iterate(&state)) != NULL) {
        if (av_codec_is_encoder(codec)) {
            printf("encoder %s\n", codec->name);
        }
    }
}

static void print_hwdevices(void) {
    enum AVHWDeviceType type = AV_HWDEVICE_TYPE_NONE;
    while ((type = av_hwdevice_iterate_types(type)) != AV_HWDEVICE_TYPE_NONE) {
        printf("hwdevice %s\n", av_hwdevice_get_type_name(type));
    }
}

static int require_encoders(int count, char **names) {
    int missing = 0;
    for (int i = 0; i < count; i++) {
        if (avcodec_find_encoder_by_name(names[i]) == NULL) {
            fprintf(stderr, "missing encoder %s\n", names[i]);
            missing = 1;
        }
    }
    return missing;
}

int main(int argc, char **argv) {
    if (print_build() != 0) {
        return 1;
    }
    print_encoders();
    print_hwdevices();
    if (argc > 2 && strcmp(argv[1], "--require") == 0) {
        return require_encoders(argc - 2, argv + 2);
    }
    if (argc != 1) {
        fprintf(stderr, "usage: %s [--require <encoder>...]\n", argv[0]);
        return 2;
    }
    return 0;
}
