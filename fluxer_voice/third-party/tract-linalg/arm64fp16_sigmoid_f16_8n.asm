# 1 "/Users/hampus/Development/voice-backport-20261114/target/v2-golive-p0/aarch64-pc-windows-msvc/debug/build/tract-linalg/287072db60298309/out/arm64fp16_sigmoid_f16_8n.S"
# 1 "<built-in>" 1
# 1 "<built-in>" 3
# 417 "<built-in>" 3
# 1 "<command line>" 1
# 1 "<built-in>" 2
# 1 "/Users/hampus/Development/voice-backport-20261114/target/v2-golive-p0/aarch64-pc-windows-msvc/debug/build/tract-linalg/287072db60298309/out/arm64fp16_sigmoid_f16_8n.S" 2




.text
.align 4


.cpu generic+fp+simd+fp16

.global arm64fp16_sigmoid_f16_8n_0_23_4
arm64fp16_sigmoid_f16_8n_0_23_4:

    cmp x1, #0
    beq .return

    adr x2, .coeffs_num
    ld1 { v0.8h }, [x2]
    dup v5.8h, v0.h[0]
    dup v6.8h, v0.h[1]
    dup v7.8h, v0.h[7]

    cmp x1, #32
    blt .loop

.loop4:
    ld1 { v16.8h, v17.8h, v18.8h, v19.8h }, [x0]

    fmax v16.8h, v16.8h, v5.8h
    fmax v17.8h, v17.8h, v5.8h
    fmax v18.8h, v18.8h, v5.8h
    fmax v19.8h, v19.8h, v5.8h

    fmin v16.8h, v16.8h, v6.8h
    fmin v17.8h, v17.8h, v6.8h
    fmin v18.8h, v18.8h, v6.8h
    fmin v19.8h, v19.8h, v6.8h

    fmul v20.8h, v16.8h, v16.8h
    fmul v21.8h, v17.8h, v17.8h
    fmul v22.8h, v18.8h, v18.8h
    fmul v23.8h, v19.8h, v19.8h

    dup v28.8h, v0.h[3]
    fmla v28.8h, v20.8h, v0.h[2]
    dup v29.8h, v0.h[3]
    fmla v29.8h, v21.8h, v0.h[2]
    dup v30.8h, v0.h[3]
    fmla v30.8h, v22.8h, v0.h[2]
    dup v31.8h, v0.h[3]
    fmla v31.8h, v23.8h, v0.h[2]

    dup v24.8h, v0.h[4]
    fmla v24.8h, v20.8h, v28.8h
    dup v25.8h, v0.h[4]
    fmla v25.8h, v21.8h, v29.8h
    dup v26.8h, v0.h[4]
    fmla v26.8h, v22.8h, v30.8h
    dup v27.8h, v0.h[4]
    fmla v27.8h, v23.8h, v31.8h

    fmul v16.8h, v16.8h, v24.8h
    fmul v17.8h, v17.8h, v25.8h
    fmul v18.8h, v18.8h, v26.8h
    fmul v19.8h, v19.8h, v27.8h

    dup v24.8h, v0.h[6]
    dup v25.8h, v0.h[6]
    dup v26.8h, v0.h[6]
    dup v27.8h, v0.h[6]
    fmla v24.8h, v20.8h, v0.h[5]
    fmla v25.8h, v21.8h, v0.h[5]
    fmla v26.8h, v22.8h, v0.h[5]
    fmla v27.8h, v23.8h, v0.h[5]

    fdiv v16.8h, v16.8h, v24.8h
    fdiv v17.8h, v17.8h, v25.8h
    fdiv v18.8h, v18.8h, v26.8h
    fdiv v19.8h, v19.8h, v27.8h

    fadd v16.8h, v16.8h, v7.8h
    fadd v17.8h, v17.8h, v7.8h
    fadd v18.8h, v18.8h, v7.8h
    fadd v19.8h, v19.8h, v7.8h

    st1 { v16.8h, v17.8h, v18.8h, v19.8h }, [x0], #64

    subs x1, x1, #32
    cmp x1, #32
    bge .loop4

    cmp x1, #0
    beq .return

.loop:
    ld1 { v16.8h }, [x0]

    fmax v16.8h, v16.8h, v5.8h
    fmin v16.8h, v16.8h, v6.8h
    fmul v20.8h, v16.8h, v16.8h

    dup v28.8h, v0.h[3]
    fmla v28.8h, v20.8h, v0.h[2]
    dup v24.8h, v0.h[4]
    fmla v24.8h, v20.8h, v28.8h
    fmul v16.8h, v16.8h, v24.8h

    dup v24.8h, v0.h[6]
    fmla v24.8h, v20.8h, v0.h[5]

    fdiv v16.8h, v16.8h, v24.8h
    fadd v16.8h, v16.8h, v7.8h

    st1 { v16.8h }, [x0], #16

    subs x1, x1, #8
    bne .loop

.return:
    ret

.coeffs_num:
    .short 50924
    .short 18156
    .short 32977
    .short 7193

    .short 13311
    .short 11858
    .short 15360
    .short 14336
