# 1 "x86_64/avx512vnni/dummy_vnni.S"
# 1 "<built-in>" 1
# 1 "<built-in>" 3
# 403 "<built-in>" 3
# 1 "<command line>" 1
# 1 "<built-in>" 2
# 1 "x86_64/avx512vnni/dummy_vnni.S" 2







.intel_syntax noprefix
.text
.globl tract_avx512vnni_probe
tract_avx512vnni_probe:
    vpdpbusd ymm0, ymm1, ymm2
    ret
