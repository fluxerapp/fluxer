# 1 "arm64/arm64simd/dummy_dotprod.S"
# 1 "<built-in>" 1
# 1 "<built-in>" 3
# 417 "<built-in>" 3
# 1 "<command line>" 1
# 1 "<built-in>" 2
# 1 "arm64/arm64simd/dummy_dotprod.S" 2







.cpu generic+fp+simd+dotprod
.text
.globl tract_dotprod_probe
tract_dotprod_probe:
    sdot v0.4s, v1.16b, v2.4b[0]
    ret
