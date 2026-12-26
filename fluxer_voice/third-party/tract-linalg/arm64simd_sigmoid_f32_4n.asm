# 1 "/Users/hampus/Development/voice-backport-20261114/target/v2-golive-p0/aarch64-pc-windows-msvc/debug/build/tract-linalg/287072db60298309/out/arm64simd_sigmoid_f32_4n.S"
# 1 "<built-in>" 1
# 1 "<built-in>" 3
# 417 "<built-in>" 3
# 1 "<command line>" 1
# 1 "<built-in>" 2
# 1 "/Users/hampus/Development/voice-backport-20261114/target/v2-golive-p0/aarch64-pc-windows-msvc/debug/build/tract-linalg/287072db60298309/out/arm64simd_sigmoid_f32_4n.S" 2




.text
.align 4

.cpu generic+fp+simd
.global arm64simd_sigmoid_f32_4n_0_23_4
arm64simd_sigmoid_f32_4n_0_23_4:

    cmp x1, #0
    beq .return

    adr x2, .coeffs_num
    ld1 { v0.4s, v1.4s, v2.4s, v3.4s }, [x2]
    dup v5.4s, v0.s[0]
    dup v6.4s, v0.s[1]
    dup v7.4s, v3.s[1]

    cmp x1, #16
    blt .loop

.loop4:
    ld1 { v16.4s, v17.4s, v18.4s, v19.4s }, [x0]

    fmax v16.4s, v16.4s, v5.4s
    fmax v17.4s, v17.4s, v5.4s
    fmax v18.4s, v18.4s, v5.4s
    fmax v19.4s, v19.4s, v5.4s

    fmin v16.4s, v16.4s, v6.4s
    fmin v17.4s, v17.4s, v6.4s
    fmin v18.4s, v18.4s, v6.4s
    fmin v19.4s, v19.4s, v6.4s

    fmul v20.4s, v16.4s, v16.4s
    fmul v21.4s, v17.4s, v17.4s
    fmul v22.4s, v18.4s, v18.4s
    fmul v23.4s, v19.4s, v19.4s

    dup v24.4s, v0.s[3]
    fmla v24.4s, v20.4s, v0.s[2]
    dup v25.4s, v0.s[3]
    fmla v25.4s, v21.4s, v0.s[2]
    dup v26.4s, v0.s[3]
    fmla v26.4s, v22.4s, v0.s[2]
    dup v27.4s, v0.s[3]
    fmla v27.4s, v23.4s, v0.s[2]

    dup v28.4s, v1.s[0]
    fmla v28.4s, v20.4s, v24.4s
    dup v29.4s, v1.s[0]
    fmla v29.4s, v21.4s, v25.4s
    dup v30.4s, v1.s[0]
    fmla v30.4s, v22.4s, v26.4s
    dup v31.4s, v1.s[0]
    fmla v31.4s, v23.4s, v27.4s

    dup v24.4s, v1.s[1]
    fmla v24.4s, v20.4s, v28.4s
    dup v25.4s, v1.s[1]
    fmla v25.4s, v21.4s, v29.4s
    dup v26.4s, v1.s[1]
    fmla v26.4s, v22.4s, v30.4s
    dup v27.4s, v1.s[1]
    fmla v27.4s, v23.4s, v31.4s

    dup v28.4s, v1.s[2]
    fmla v28.4s, v20.4s, v24.4s
    dup v29.4s, v1.s[2]
    fmla v29.4s, v21.4s, v25.4s
    dup v30.4s, v1.s[2]
    fmla v30.4s, v22.4s, v26.4s
    dup v31.4s, v1.s[2]
    fmla v31.4s, v23.4s, v27.4s

    dup v24.4s, v1.s[3]
    fmla v24.4s, v20.4s, v28.4s
    dup v25.4s, v1.s[3]
    fmla v25.4s, v21.4s, v29.4s
    dup v26.4s, v1.s[3]
    fmla v26.4s, v22.4s, v30.4s
    dup v27.4s, v1.s[3]
    fmla v27.4s, v23.4s, v31.4s

    dup v28.4s, v2.s[0]
    fmla v28.4s, v20.4s, v24.4s
    dup v29.4s, v2.s[0]
    fmla v29.4s, v21.4s, v25.4s
    dup v30.4s, v2.s[0]
    fmla v30.4s, v22.4s, v26.4s
    dup v31.4s, v2.s[0]
    fmla v31.4s, v23.4s, v27.4s

    fmul v16.4s, v16.4s, v28.4s
    fmul v17.4s, v17.4s, v29.4s
    fmul v18.4s, v18.4s, v30.4s
    fmul v19.4s, v19.4s, v31.4s

    dup v24.4s, v2.s[2]
    fmla v24.4s, v20.4s, v2.s[1]
    dup v25.4s, v2.s[2]
    fmla v25.4s, v21.4s, v2.s[1]
    dup v26.4s, v2.s[2]
    fmla v26.4s, v22.4s, v2.s[1]
    dup v27.4s, v2.s[2]
    fmla v27.4s, v23.4s, v2.s[1]

    dup v28.4s, v2.s[3]
    fmla v28.4s, v20.4s, v24.4s
    dup v29.4s, v2.s[3]
    fmla v29.4s, v21.4s, v25.4s
    dup v30.4s, v2.s[3]
    fmla v30.4s, v22.4s, v26.4s
    dup v31.4s, v2.s[3]
    fmla v31.4s, v23.4s, v27.4s

    dup v24.4s, v3.s[0]
    fmla v24.4s, v20.4s, v28.4s
    dup v25.4s, v3.s[0]
    fmla v25.4s, v21.4s, v29.4s
    dup v26.4s, v3.s[0]
    fmla v26.4s, v22.4s, v30.4s
    dup v27.4s, v3.s[0]
    fmla v27.4s, v23.4s, v31.4s

    fdiv v16.4s, v16.4s, v24.4s
    fdiv v17.4s, v17.4s, v25.4s
    fdiv v18.4s, v18.4s, v26.4s
    fdiv v19.4s, v19.4s, v27.4s

    fadd v16.4s, v16.4s, v7.4s
    fadd v17.4s, v17.4s, v7.4s
    fadd v18.4s, v18.4s, v7.4s
    fadd v19.4s, v19.4s, v7.4s

    st1 { v16.4s, v17.4s, v18.4s, v19.4s }, [x0], #64

    subs x1, x1, #16
    cmp x1, #16
    bge .loop4

    cmp x1, #0
    beq .return

.loop:
    ld1 { v16.4s }, [x0]

    fmax v16.4s, v16.4s, v5.4s
    fmin v16.4s, v16.4s, v6.4s
    fmul v20.4s, v16.4s, v16.4s

    dup v24.4s, v0.s[3]
    fmla v24.4s, v20.4s, v0.s[2]
    dup v28.4s, v1.s[0]
    fmla v28.4s, v20.4s, v24.4s
    dup v24.4s, v1.s[1]
    fmla v24.4s, v20.4s, v28.4s
    dup v28.4s, v1.s[2]
    fmla v28.4s, v20.4s, v24.4s
    dup v24.4s, v1.s[3]
    fmla v24.4s, v20.4s, v28.4s
    dup v28.4s, v2.s[0]
    fmla v28.4s, v20.4s, v24.4s
    fmul v16.4s, v16.4s, v28.4s

    dup v24.4s, v2.s[2]
    fmla v24.4s, v20.4s, v2.s[1]
    dup v28.4s, v2.s[3]
    fmla v28.4s, v20.4s, v24.4s
    dup v24.4s, v3.s[0]
    fmla v24.4s, v20.4s, v28.4s

    fdiv v16.4s, v16.4s, v24.4s
    fadd v16.4s, v16.4s, v7.4s

    st1 { v16.4s }, [x0], #16

    subs x1, x1, #4
    bne .loop

.return:
    ret

.coeffs_num:
    .float -18.6
    .float 18.6
    .float -4.433153405e-18
    .float 1.169974371e-14

    .float -1.875289645e-11
    .float 4.257889523e-8
    .float 0.00004811817576
    .float 0.008163842030

    .float 0.2499999971
    .float 3.922935744e-6
    .float 0.001524872358
    .float 0.1159886749

    .float 1.0
    .float 0.5
    .float 0.0
    .float 0.0
