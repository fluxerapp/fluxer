# 1 "arm64/arm64fp16/dummy_fmla_pragma.S"
# 1 "<built-in>" 1
# 1 "<built-in>" 3
# 417 "<built-in>" 3
# 1 "<command line>" 1
# 1 "<built-in>" 2
# 1 "arm64/arm64fp16/dummy_fmla_pragma.S" 2




.text
.align 4

.cpu generic+fp+simd+fp16
.global foo
foo:
    fmla v16.8h, v0.8h, v8.h[0]
    ret
