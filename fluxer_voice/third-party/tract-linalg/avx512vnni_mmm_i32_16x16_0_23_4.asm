# 1 "/Users/hampus/Development/voice-backport-20261114/target/v2-r8/x86_64-pc-windows-msvc/debug/build/tract-linalg/76665e3cd1c8972e/out/avx512vnni_mmm_i32_16x16_0_23_4.S"
# 1 "<built-in>" 1
# 1 "<built-in>" 3
# 412 "<built-in>" 3
# 1 "<command line>" 1
# 1 "<built-in>" 2
# 1 "/Users/hampus/Development/voice-backport-20261114/target/v2-r8/x86_64-pc-windows-msvc/debug/build/tract-linalg/76665e3cd1c8972e/out/avx512vnni_mmm_i32_16x16_0_23_4.S" 2
# 33 "/Users/hampus/Development/voice-backport-20261114/target/v2-r8/x86_64-pc-windows-msvc/debug/build/tract-linalg/76665e3cd1c8972e/out/avx512vnni_mmm_i32_16x16_0_23_4.S"
.intel_syntax noprefix
.text
.p2align 5
.globl avx512vnni_mmm_i32_16x16_0_23_4
avx512vnni_mmm_i32_16x16_0_23_4:
.cfi_startproc



    push rbp
    mov rbp, rsp


    and rsp,-16
    lea rsp,[rsp-160]
    vmovaps [rsp], xmm6
    vmovaps [rsp+16*1],xmm7
    vmovaps [rsp+16*2],xmm8
    vmovaps [rsp+16*3],xmm9
    vmovaps [rsp+16*4],xmm10
    vmovaps [rsp+16*5],xmm11
    vmovaps [rsp+16*6],xmm12
    vmovaps [rsp+16*7],xmm13
    vmovaps [rsp+16*8],xmm14
    vmovaps [rsp+16*9],xmm15

    push rdi
    push rsi

    mov rdi, rcx



    push rbx
    push r12
    push r13
    push r14
    push r15

    sub rsp, 8



    stmxcsr [rsp + 4]

    mov rax, 0x1FC0

    mov [rsp], eax
    ldmxcsr [rsp]



non_linear:

non_linear_loop_enter:
    sub rdi, 40
non_linear_loop:
    add rdi, 40
    mov rax, [rdi]

    mov r8, 29
    cmp rax, 0
    cmovl rax, r8
    cmp rax, 29
    cmovg rax, r8


    lea r8, [ rip + jmp_table ]

    movsxd r9, dword ptr [ r8 + rax * 4 ]
    lea r8, [ r8 + r9 ]
    jmp r8

jmp_table:

    .long done-jmp_table

    .long clear-jmp_table

    .long load_tile-jmp_table

    .long scalar_min-jmp_table

    .long scalar_max-jmp_table

    .long scalar_add-jmp_table

    .long scalar_mul-jmp_table

    .long scalar_sub-jmp_table

    .long scalar_sub_flipped-jmp_table

    .long leaky_relu-jmp_table

    .long per_row_min-jmp_table

    .long per_row_max-jmp_table

    .long per_row_add-jmp_table

    .long per_row_mul-jmp_table

    .long per_row_sub-jmp_table

    .long per_row_sub_flipped-jmp_table

    .long per_col_min-jmp_table

    .long per_col_max-jmp_table

    .long per_col_add-jmp_table

    .long per_col_mul-jmp_table

    .long per_col_sub-jmp_table

    .long per_col_sub_flipped-jmp_table

    .long q_scale-jmp_table

    .long q_shr-jmp_table

    .long q_shl-jmp_table

    .long add_unicast-jmp_table

    .long add_row_col_products-jmp_table

    .long store-jmp_table

    .long add_mat_mul-jmp_table

    .long unsupported-jmp_table

unsupported:
    mov rax, 1
    jmp return


done:
    mov rax, 0
    jmp return


clear:



    vpxorq zmm0, zmm0, zmm0

    vpxorq zmm1, zmm1, zmm1

    vpxorq zmm2, zmm2, zmm2

    vpxorq zmm3, zmm3, zmm3

    vpxorq zmm4, zmm4, zmm4

    vpxorq zmm5, zmm5, zmm5

    vpxorq zmm6, zmm6, zmm6

    vpxorq zmm7, zmm7, zmm7

    vpxorq zmm8, zmm8, zmm8

    vpxorq zmm9, zmm9, zmm9

    vpxorq zmm10, zmm10, zmm10

    vpxorq zmm11, zmm11, zmm11

    vpxorq zmm12, zmm12, zmm12

    vpxorq zmm13, zmm13, zmm13

    vpxorq zmm14, zmm14, zmm14

    vpxorq zmm15, zmm15, zmm15

    jmp non_linear_loop

add_mat_mul:
    mov r12, [rdi + 32]
    mov rbx, [rdi + 24]
    mov rax, [rdi + 16]

    mov rcx, [rdi + 8]
    test rcx, rcx
    jz non_linear_loop

    cmp r12, 1
    je main_loop_packed_packed_i8i8

main_loop_packed_packed:




    vmovups zmm16, [rbx]


        vpbroadcastd zmm17, dword ptr [rax + 0 * 4]
        vpmulld zmm18, zmm16, zmm17
        vpaddd zmm0, zmm0, zmm18

        vpbroadcastd zmm17, dword ptr [rax + 1 * 4]
        vpmulld zmm18, zmm16, zmm17
        vpaddd zmm1, zmm1, zmm18

        vpbroadcastd zmm17, dword ptr [rax + 2 * 4]
        vpmulld zmm18, zmm16, zmm17
        vpaddd zmm2, zmm2, zmm18

        vpbroadcastd zmm17, dword ptr [rax + 3 * 4]
        vpmulld zmm18, zmm16, zmm17
        vpaddd zmm3, zmm3, zmm18

        vpbroadcastd zmm17, dword ptr [rax + 4 * 4]
        vpmulld zmm18, zmm16, zmm17
        vpaddd zmm4, zmm4, zmm18

        vpbroadcastd zmm17, dword ptr [rax + 5 * 4]
        vpmulld zmm18, zmm16, zmm17
        vpaddd zmm5, zmm5, zmm18

        vpbroadcastd zmm17, dword ptr [rax + 6 * 4]
        vpmulld zmm18, zmm16, zmm17
        vpaddd zmm6, zmm6, zmm18

        vpbroadcastd zmm17, dword ptr [rax + 7 * 4]
        vpmulld zmm18, zmm16, zmm17
        vpaddd zmm7, zmm7, zmm18

        vpbroadcastd zmm17, dword ptr [rax + 8 * 4]
        vpmulld zmm18, zmm16, zmm17
        vpaddd zmm8, zmm8, zmm18

        vpbroadcastd zmm17, dword ptr [rax + 9 * 4]
        vpmulld zmm18, zmm16, zmm17
        vpaddd zmm9, zmm9, zmm18

        vpbroadcastd zmm17, dword ptr [rax + 10 * 4]
        vpmulld zmm18, zmm16, zmm17
        vpaddd zmm10, zmm10, zmm18

        vpbroadcastd zmm17, dword ptr [rax + 11 * 4]
        vpmulld zmm18, zmm16, zmm17
        vpaddd zmm11, zmm11, zmm18

        vpbroadcastd zmm17, dword ptr [rax + 12 * 4]
        vpmulld zmm18, zmm16, zmm17
        vpaddd zmm12, zmm12, zmm18

        vpbroadcastd zmm17, dword ptr [rax + 13 * 4]
        vpmulld zmm18, zmm16, zmm17
        vpaddd zmm13, zmm13, zmm18

        vpbroadcastd zmm17, dword ptr [rax + 14 * 4]
        vpmulld zmm18, zmm16, zmm17
        vpaddd zmm14, zmm14, zmm18

        vpbroadcastd zmm17, dword ptr [rax + 15 * 4]
        vpmulld zmm18, zmm16, zmm17
        vpaddd zmm15, zmm15, zmm18


    add rax, 64
    add rbx, 64
    dec rcx
    jnz main_loop_packed_packed

    jmp non_linear_loop

main_loop_packed_packed_i8i8:
# 319 "/Users/hampus/Development/voice-backport-20261114/target/v2-r8/x86_64-pc-windows-msvc/debug/build/tract-linalg/76665e3cd1c8972e/out/avx512vnni_mmm_i32_16x16_0_23_4.S"
    add rcx, 3
    shr rcx, 2

    mov r8d, 0x01010101
    vmovd xmm17, r8d
    vpbroadcastd zmm17, xmm17

    mov r8d, 0x80808080
    vmovd xmm20, r8d
    vpbroadcastd zmm20, xmm20

    vpxorq zmm19, zmm19, zmm19

loop_4k_i8i8_16x16:
    vmovdqu32 zmm16, [rbx]
    vpdpbusd zmm19, zmm17, zmm16


    vpbroadcastd zmm18, dword ptr [rax + 0]
    vpaddb zmm18, zmm18, zmm20
    vpdpbusd zmm0, zmm18, zmm16

    vpbroadcastd zmm18, dword ptr [rax + 4]
    vpaddb zmm18, zmm18, zmm20
    vpdpbusd zmm1, zmm18, zmm16

    vpbroadcastd zmm18, dword ptr [rax + 8]
    vpaddb zmm18, zmm18, zmm20
    vpdpbusd zmm2, zmm18, zmm16

    vpbroadcastd zmm18, dword ptr [rax + 12]
    vpaddb zmm18, zmm18, zmm20
    vpdpbusd zmm3, zmm18, zmm16

    vpbroadcastd zmm18, dword ptr [rax + 16]
    vpaddb zmm18, zmm18, zmm20
    vpdpbusd zmm4, zmm18, zmm16

    vpbroadcastd zmm18, dword ptr [rax + 20]
    vpaddb zmm18, zmm18, zmm20
    vpdpbusd zmm5, zmm18, zmm16

    vpbroadcastd zmm18, dword ptr [rax + 24]
    vpaddb zmm18, zmm18, zmm20
    vpdpbusd zmm6, zmm18, zmm16

    vpbroadcastd zmm18, dword ptr [rax + 28]
    vpaddb zmm18, zmm18, zmm20
    vpdpbusd zmm7, zmm18, zmm16

    vpbroadcastd zmm18, dword ptr [rax + 32]
    vpaddb zmm18, zmm18, zmm20
    vpdpbusd zmm8, zmm18, zmm16

    vpbroadcastd zmm18, dword ptr [rax + 36]
    vpaddb zmm18, zmm18, zmm20
    vpdpbusd zmm9, zmm18, zmm16

    vpbroadcastd zmm18, dword ptr [rax + 40]
    vpaddb zmm18, zmm18, zmm20
    vpdpbusd zmm10, zmm18, zmm16

    vpbroadcastd zmm18, dword ptr [rax + 44]
    vpaddb zmm18, zmm18, zmm20
    vpdpbusd zmm11, zmm18, zmm16

    vpbroadcastd zmm18, dword ptr [rax + 48]
    vpaddb zmm18, zmm18, zmm20
    vpdpbusd zmm12, zmm18, zmm16

    vpbroadcastd zmm18, dword ptr [rax + 52]
    vpaddb zmm18, zmm18, zmm20
    vpdpbusd zmm13, zmm18, zmm16

    vpbroadcastd zmm18, dword ptr [rax + 56]
    vpaddb zmm18, zmm18, zmm20
    vpdpbusd zmm14, zmm18, zmm16

    vpbroadcastd zmm18, dword ptr [rax + 60]
    vpaddb zmm18, zmm18, zmm20
    vpdpbusd zmm15, zmm18, zmm16


    add rax, 64
    add rbx, 64
    dec rcx
    jnz loop_4k_i8i8_16x16


    vpslld zmm19, zmm19, 7

    vpsubd zmm0, zmm0, zmm19

    vpsubd zmm1, zmm1, zmm19

    vpsubd zmm2, zmm2, zmm19

    vpsubd zmm3, zmm3, zmm19

    vpsubd zmm4, zmm4, zmm19

    vpsubd zmm5, zmm5, zmm19

    vpsubd zmm6, zmm6, zmm19

    vpsubd zmm7, zmm7, zmm19

    vpsubd zmm8, zmm8, zmm19

    vpsubd zmm9, zmm9, zmm19

    vpsubd zmm10, zmm10, zmm19

    vpsubd zmm11, zmm11, zmm19

    vpsubd zmm12, zmm12, zmm19

    vpsubd zmm13, zmm13, zmm19

    vpsubd zmm14, zmm14, zmm19

    vpsubd zmm15, zmm15, zmm19


    jmp non_linear_loop



scalar_min:
    vpbroadcastd zmm16, dword ptr [rdi + 8]
    vpminsd zmm0, zmm0, zmm16
    vpminsd zmm1, zmm1, zmm16
    vpminsd zmm2, zmm2, zmm16
    vpminsd zmm3, zmm3, zmm16
    vpminsd zmm4, zmm4, zmm16
    vpminsd zmm5, zmm5, zmm16
    vpminsd zmm6, zmm6, zmm16
    vpminsd zmm7, zmm7, zmm16
    vpminsd zmm8, zmm8, zmm16
    vpminsd zmm9, zmm9, zmm16
    vpminsd zmm10, zmm10, zmm16
    vpminsd zmm11, zmm11, zmm16
    vpminsd zmm12, zmm12, zmm16
    vpminsd zmm13, zmm13, zmm16
    vpminsd zmm14, zmm14, zmm16
    vpminsd zmm15, zmm15, zmm16

    jmp non_linear_loop

scalar_max:
    vpbroadcastd zmm16, dword ptr [rdi + 8]
    vpmaxsd zmm0, zmm0, zmm16
    vpmaxsd zmm1, zmm1, zmm16
    vpmaxsd zmm2, zmm2, zmm16
    vpmaxsd zmm3, zmm3, zmm16
    vpmaxsd zmm4, zmm4, zmm16
    vpmaxsd zmm5, zmm5, zmm16
    vpmaxsd zmm6, zmm6, zmm16
    vpmaxsd zmm7, zmm7, zmm16
    vpmaxsd zmm8, zmm8, zmm16
    vpmaxsd zmm9, zmm9, zmm16
    vpmaxsd zmm10, zmm10, zmm16
    vpmaxsd zmm11, zmm11, zmm16
    vpmaxsd zmm12, zmm12, zmm16
    vpmaxsd zmm13, zmm13, zmm16
    vpmaxsd zmm14, zmm14, zmm16
    vpmaxsd zmm15, zmm15, zmm16

    jmp non_linear_loop

scalar_add:
    vpbroadcastd zmm16, dword ptr [rdi + 8]
    vpaddd zmm0, zmm0, zmm16
    vpaddd zmm1, zmm1, zmm16
    vpaddd zmm2, zmm2, zmm16
    vpaddd zmm3, zmm3, zmm16
    vpaddd zmm4, zmm4, zmm16
    vpaddd zmm5, zmm5, zmm16
    vpaddd zmm6, zmm6, zmm16
    vpaddd zmm7, zmm7, zmm16
    vpaddd zmm8, zmm8, zmm16
    vpaddd zmm9, zmm9, zmm16
    vpaddd zmm10, zmm10, zmm16
    vpaddd zmm11, zmm11, zmm16
    vpaddd zmm12, zmm12, zmm16
    vpaddd zmm13, zmm13, zmm16
    vpaddd zmm14, zmm14, zmm16
    vpaddd zmm15, zmm15, zmm16

    jmp non_linear_loop

scalar_mul:
    vpbroadcastd zmm16, dword ptr [rdi + 8]
    vpmulld zmm0, zmm0, zmm16
    vpmulld zmm1, zmm1, zmm16
    vpmulld zmm2, zmm2, zmm16
    vpmulld zmm3, zmm3, zmm16
    vpmulld zmm4, zmm4, zmm16
    vpmulld zmm5, zmm5, zmm16
    vpmulld zmm6, zmm6, zmm16
    vpmulld zmm7, zmm7, zmm16
    vpmulld zmm8, zmm8, zmm16
    vpmulld zmm9, zmm9, zmm16
    vpmulld zmm10, zmm10, zmm16
    vpmulld zmm11, zmm11, zmm16
    vpmulld zmm12, zmm12, zmm16
    vpmulld zmm13, zmm13, zmm16
    vpmulld zmm14, zmm14, zmm16
    vpmulld zmm15, zmm15, zmm16

    jmp non_linear_loop

scalar_sub:

    vpbroadcastd zmm16, dword ptr [rdi + 8]
    vpsubd zmm0, zmm16, zmm0
    vpsubd zmm1, zmm16, zmm1
    vpsubd zmm2, zmm16, zmm2
    vpsubd zmm3, zmm16, zmm3
    vpsubd zmm4, zmm16, zmm4
    vpsubd zmm5, zmm16, zmm5
    vpsubd zmm6, zmm16, zmm6
    vpsubd zmm7, zmm16, zmm7
    vpsubd zmm8, zmm16, zmm8
    vpsubd zmm9, zmm16, zmm9
    vpsubd zmm10, zmm16, zmm10
    vpsubd zmm11, zmm16, zmm11
    vpsubd zmm12, zmm16, zmm12
    vpsubd zmm13, zmm16, zmm13
    vpsubd zmm14, zmm16, zmm14
    vpsubd zmm15, zmm16, zmm15

    jmp non_linear_loop

scalar_sub_flipped:

    vpbroadcastd zmm16, dword ptr [rdi + 8]
    vpsubd zmm0, zmm0, zmm16
    vpsubd zmm1, zmm1, zmm16
    vpsubd zmm2, zmm2, zmm16
    vpsubd zmm3, zmm3, zmm16
    vpsubd zmm4, zmm4, zmm16
    vpsubd zmm5, zmm5, zmm16
    vpsubd zmm6, zmm6, zmm16
    vpsubd zmm7, zmm7, zmm16
    vpsubd zmm8, zmm8, zmm16
    vpsubd zmm9, zmm9, zmm16
    vpsubd zmm10, zmm10, zmm16
    vpsubd zmm11, zmm11, zmm16
    vpsubd zmm12, zmm12, zmm16
    vpsubd zmm13, zmm13, zmm16
    vpsubd zmm14, zmm14, zmm16
    vpsubd zmm15, zmm15, zmm16

    jmp non_linear_loop

leaky_relu:

    vpbroadcastd zmm17, dword ptr [rdi + 8]
    vpxorq zmm16, zmm16, zmm16

    vpmulld zmm18, zmm0, zmm17
    vpcmpgtd k1, zmm16, zmm0
    vpblendmd zmm0{k1}, zmm0, zmm18

    vpmulld zmm18, zmm1, zmm17
    vpcmpgtd k1, zmm16, zmm1
    vpblendmd zmm1{k1}, zmm1, zmm18

    vpmulld zmm18, zmm2, zmm17
    vpcmpgtd k1, zmm16, zmm2
    vpblendmd zmm2{k1}, zmm2, zmm18

    vpmulld zmm18, zmm3, zmm17
    vpcmpgtd k1, zmm16, zmm3
    vpblendmd zmm3{k1}, zmm3, zmm18

    vpmulld zmm18, zmm4, zmm17
    vpcmpgtd k1, zmm16, zmm4
    vpblendmd zmm4{k1}, zmm4, zmm18

    vpmulld zmm18, zmm5, zmm17
    vpcmpgtd k1, zmm16, zmm5
    vpblendmd zmm5{k1}, zmm5, zmm18

    vpmulld zmm18, zmm6, zmm17
    vpcmpgtd k1, zmm16, zmm6
    vpblendmd zmm6{k1}, zmm6, zmm18

    vpmulld zmm18, zmm7, zmm17
    vpcmpgtd k1, zmm16, zmm7
    vpblendmd zmm7{k1}, zmm7, zmm18

    vpmulld zmm18, zmm8, zmm17
    vpcmpgtd k1, zmm16, zmm8
    vpblendmd zmm8{k1}, zmm8, zmm18

    vpmulld zmm18, zmm9, zmm17
    vpcmpgtd k1, zmm16, zmm9
    vpblendmd zmm9{k1}, zmm9, zmm18

    vpmulld zmm18, zmm10, zmm17
    vpcmpgtd k1, zmm16, zmm10
    vpblendmd zmm10{k1}, zmm10, zmm18

    vpmulld zmm18, zmm11, zmm17
    vpcmpgtd k1, zmm16, zmm11
    vpblendmd zmm11{k1}, zmm11, zmm18

    vpmulld zmm18, zmm12, zmm17
    vpcmpgtd k1, zmm16, zmm12
    vpblendmd zmm12{k1}, zmm12, zmm18

    vpmulld zmm18, zmm13, zmm17
    vpcmpgtd k1, zmm16, zmm13
    vpblendmd zmm13{k1}, zmm13, zmm18

    vpmulld zmm18, zmm14, zmm17
    vpcmpgtd k1, zmm16, zmm14
    vpblendmd zmm14{k1}, zmm14, zmm18

    vpmulld zmm18, zmm15, zmm17
    vpcmpgtd k1, zmm16, zmm15
    vpblendmd zmm15{k1}, zmm15, zmm18

    jmp non_linear_loop

per_row_min:
    mov rax, [rdi + 8]
    vpbroadcastd zmm16, dword ptr [rax + 0]
    vpminsd zmm0, zmm0, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 4]
    vpminsd zmm1, zmm1, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 8]
    vpminsd zmm2, zmm2, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 12]
    vpminsd zmm3, zmm3, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 16]
    vpminsd zmm4, zmm4, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 20]
    vpminsd zmm5, zmm5, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 24]
    vpminsd zmm6, zmm6, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 28]
    vpminsd zmm7, zmm7, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 32]
    vpminsd zmm8, zmm8, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 36]
    vpminsd zmm9, zmm9, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 40]
    vpminsd zmm10, zmm10, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 44]
    vpminsd zmm11, zmm11, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 48]
    vpminsd zmm12, zmm12, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 52]
    vpminsd zmm13, zmm13, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 56]
    vpminsd zmm14, zmm14, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 60]
    vpminsd zmm15, zmm15, zmm16

    jmp non_linear_loop

per_row_max:
    mov rax, [rdi + 8]
    vpbroadcastd zmm16, dword ptr [rax + 0]
    vpmaxsd zmm0, zmm0, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 4]
    vpmaxsd zmm1, zmm1, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 8]
    vpmaxsd zmm2, zmm2, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 12]
    vpmaxsd zmm3, zmm3, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 16]
    vpmaxsd zmm4, zmm4, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 20]
    vpmaxsd zmm5, zmm5, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 24]
    vpmaxsd zmm6, zmm6, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 28]
    vpmaxsd zmm7, zmm7, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 32]
    vpmaxsd zmm8, zmm8, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 36]
    vpmaxsd zmm9, zmm9, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 40]
    vpmaxsd zmm10, zmm10, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 44]
    vpmaxsd zmm11, zmm11, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 48]
    vpmaxsd zmm12, zmm12, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 52]
    vpmaxsd zmm13, zmm13, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 56]
    vpmaxsd zmm14, zmm14, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 60]
    vpmaxsd zmm15, zmm15, zmm16

    jmp non_linear_loop

per_row_add:
    mov rax, [rdi + 8]
    vpbroadcastd zmm16, dword ptr [rax + 0]
    vpaddd zmm0, zmm0, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 4]
    vpaddd zmm1, zmm1, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 8]
    vpaddd zmm2, zmm2, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 12]
    vpaddd zmm3, zmm3, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 16]
    vpaddd zmm4, zmm4, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 20]
    vpaddd zmm5, zmm5, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 24]
    vpaddd zmm6, zmm6, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 28]
    vpaddd zmm7, zmm7, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 32]
    vpaddd zmm8, zmm8, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 36]
    vpaddd zmm9, zmm9, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 40]
    vpaddd zmm10, zmm10, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 44]
    vpaddd zmm11, zmm11, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 48]
    vpaddd zmm12, zmm12, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 52]
    vpaddd zmm13, zmm13, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 56]
    vpaddd zmm14, zmm14, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 60]
    vpaddd zmm15, zmm15, zmm16

    jmp non_linear_loop

per_row_mul:
    mov rax, [rdi + 8]
    vpbroadcastd zmm16, dword ptr [rax + 0]
    vpmulld zmm0, zmm0, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 4]
    vpmulld zmm1, zmm1, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 8]
    vpmulld zmm2, zmm2, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 12]
    vpmulld zmm3, zmm3, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 16]
    vpmulld zmm4, zmm4, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 20]
    vpmulld zmm5, zmm5, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 24]
    vpmulld zmm6, zmm6, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 28]
    vpmulld zmm7, zmm7, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 32]
    vpmulld zmm8, zmm8, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 36]
    vpmulld zmm9, zmm9, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 40]
    vpmulld zmm10, zmm10, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 44]
    vpmulld zmm11, zmm11, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 48]
    vpmulld zmm12, zmm12, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 52]
    vpmulld zmm13, zmm13, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 56]
    vpmulld zmm14, zmm14, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 60]
    vpmulld zmm15, zmm15, zmm16

    jmp non_linear_loop

per_row_sub:

    mov rax, [rdi + 8]
    vpbroadcastd zmm16, dword ptr [rax + 0]
    vpsubd zmm0, zmm16, zmm0
    vpbroadcastd zmm16, dword ptr [rax + 4]
    vpsubd zmm1, zmm16, zmm1
    vpbroadcastd zmm16, dword ptr [rax + 8]
    vpsubd zmm2, zmm16, zmm2
    vpbroadcastd zmm16, dword ptr [rax + 12]
    vpsubd zmm3, zmm16, zmm3
    vpbroadcastd zmm16, dword ptr [rax + 16]
    vpsubd zmm4, zmm16, zmm4
    vpbroadcastd zmm16, dword ptr [rax + 20]
    vpsubd zmm5, zmm16, zmm5
    vpbroadcastd zmm16, dword ptr [rax + 24]
    vpsubd zmm6, zmm16, zmm6
    vpbroadcastd zmm16, dword ptr [rax + 28]
    vpsubd zmm7, zmm16, zmm7
    vpbroadcastd zmm16, dword ptr [rax + 32]
    vpsubd zmm8, zmm16, zmm8
    vpbroadcastd zmm16, dword ptr [rax + 36]
    vpsubd zmm9, zmm16, zmm9
    vpbroadcastd zmm16, dword ptr [rax + 40]
    vpsubd zmm10, zmm16, zmm10
    vpbroadcastd zmm16, dword ptr [rax + 44]
    vpsubd zmm11, zmm16, zmm11
    vpbroadcastd zmm16, dword ptr [rax + 48]
    vpsubd zmm12, zmm16, zmm12
    vpbroadcastd zmm16, dword ptr [rax + 52]
    vpsubd zmm13, zmm16, zmm13
    vpbroadcastd zmm16, dword ptr [rax + 56]
    vpsubd zmm14, zmm16, zmm14
    vpbroadcastd zmm16, dword ptr [rax + 60]
    vpsubd zmm15, zmm16, zmm15

    jmp non_linear_loop

per_row_sub_flipped:

    mov rax, [rdi + 8]
    vpbroadcastd zmm16, dword ptr [rax + 0]
    vpsubd zmm0, zmm0, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 4]
    vpsubd zmm1, zmm1, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 8]
    vpsubd zmm2, zmm2, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 12]
    vpsubd zmm3, zmm3, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 16]
    vpsubd zmm4, zmm4, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 20]
    vpsubd zmm5, zmm5, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 24]
    vpsubd zmm6, zmm6, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 28]
    vpsubd zmm7, zmm7, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 32]
    vpsubd zmm8, zmm8, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 36]
    vpsubd zmm9, zmm9, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 40]
    vpsubd zmm10, zmm10, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 44]
    vpsubd zmm11, zmm11, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 48]
    vpsubd zmm12, zmm12, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 52]
    vpsubd zmm13, zmm13, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 56]
    vpsubd zmm14, zmm14, zmm16
    vpbroadcastd zmm16, dword ptr [rax + 60]
    vpsubd zmm15, zmm15, zmm16

    jmp non_linear_loop

per_col_min:
    mov rax, [rdi + 8]
    vmovdqu32 zmm16, [rax]
    vpminsd zmm0, zmm0, zmm16
    vpminsd zmm1, zmm1, zmm16
    vpminsd zmm2, zmm2, zmm16
    vpminsd zmm3, zmm3, zmm16
    vpminsd zmm4, zmm4, zmm16
    vpminsd zmm5, zmm5, zmm16
    vpminsd zmm6, zmm6, zmm16
    vpminsd zmm7, zmm7, zmm16
    vpminsd zmm8, zmm8, zmm16
    vpminsd zmm9, zmm9, zmm16
    vpminsd zmm10, zmm10, zmm16
    vpminsd zmm11, zmm11, zmm16
    vpminsd zmm12, zmm12, zmm16
    vpminsd zmm13, zmm13, zmm16
    vpminsd zmm14, zmm14, zmm16
    vpminsd zmm15, zmm15, zmm16

    jmp non_linear_loop

per_col_max:
    mov rax, [rdi + 8]
    vmovdqu32 zmm16, [rax]
    vpmaxsd zmm0, zmm0, zmm16
    vpmaxsd zmm1, zmm1, zmm16
    vpmaxsd zmm2, zmm2, zmm16
    vpmaxsd zmm3, zmm3, zmm16
    vpmaxsd zmm4, zmm4, zmm16
    vpmaxsd zmm5, zmm5, zmm16
    vpmaxsd zmm6, zmm6, zmm16
    vpmaxsd zmm7, zmm7, zmm16
    vpmaxsd zmm8, zmm8, zmm16
    vpmaxsd zmm9, zmm9, zmm16
    vpmaxsd zmm10, zmm10, zmm16
    vpmaxsd zmm11, zmm11, zmm16
    vpmaxsd zmm12, zmm12, zmm16
    vpmaxsd zmm13, zmm13, zmm16
    vpmaxsd zmm14, zmm14, zmm16
    vpmaxsd zmm15, zmm15, zmm16

    jmp non_linear_loop

per_col_add:
    mov rax, [rdi + 8]
    vmovdqu32 zmm16, [rax]
    vpaddd zmm0, zmm0, zmm16
    vpaddd zmm1, zmm1, zmm16
    vpaddd zmm2, zmm2, zmm16
    vpaddd zmm3, zmm3, zmm16
    vpaddd zmm4, zmm4, zmm16
    vpaddd zmm5, zmm5, zmm16
    vpaddd zmm6, zmm6, zmm16
    vpaddd zmm7, zmm7, zmm16
    vpaddd zmm8, zmm8, zmm16
    vpaddd zmm9, zmm9, zmm16
    vpaddd zmm10, zmm10, zmm16
    vpaddd zmm11, zmm11, zmm16
    vpaddd zmm12, zmm12, zmm16
    vpaddd zmm13, zmm13, zmm16
    vpaddd zmm14, zmm14, zmm16
    vpaddd zmm15, zmm15, zmm16

    jmp non_linear_loop

per_col_mul:
    mov rax, [rdi + 8]
    vmovdqu32 zmm16, [rax]
    vpmulld zmm0, zmm0, zmm16
    vpmulld zmm1, zmm1, zmm16
    vpmulld zmm2, zmm2, zmm16
    vpmulld zmm3, zmm3, zmm16
    vpmulld zmm4, zmm4, zmm16
    vpmulld zmm5, zmm5, zmm16
    vpmulld zmm6, zmm6, zmm16
    vpmulld zmm7, zmm7, zmm16
    vpmulld zmm8, zmm8, zmm16
    vpmulld zmm9, zmm9, zmm16
    vpmulld zmm10, zmm10, zmm16
    vpmulld zmm11, zmm11, zmm16
    vpmulld zmm12, zmm12, zmm16
    vpmulld zmm13, zmm13, zmm16
    vpmulld zmm14, zmm14, zmm16
    vpmulld zmm15, zmm15, zmm16

    jmp non_linear_loop

per_col_sub:

    mov rax, [rdi + 8]
    vmovdqu32 zmm16, [rax]
    vpsubd zmm0, zmm16, zmm0
    vpsubd zmm1, zmm16, zmm1
    vpsubd zmm2, zmm16, zmm2
    vpsubd zmm3, zmm16, zmm3
    vpsubd zmm4, zmm16, zmm4
    vpsubd zmm5, zmm16, zmm5
    vpsubd zmm6, zmm16, zmm6
    vpsubd zmm7, zmm16, zmm7
    vpsubd zmm8, zmm16, zmm8
    vpsubd zmm9, zmm16, zmm9
    vpsubd zmm10, zmm16, zmm10
    vpsubd zmm11, zmm16, zmm11
    vpsubd zmm12, zmm16, zmm12
    vpsubd zmm13, zmm16, zmm13
    vpsubd zmm14, zmm16, zmm14
    vpsubd zmm15, zmm16, zmm15

    jmp non_linear_loop

per_col_sub_flipped:

    mov rax, [rdi + 8]
    vmovdqu32 zmm16, [rax]
    vpsubd zmm0, zmm0, zmm16
    vpsubd zmm1, zmm1, zmm16
    vpsubd zmm2, zmm2, zmm16
    vpsubd zmm3, zmm3, zmm16
    vpsubd zmm4, zmm4, zmm16
    vpsubd zmm5, zmm5, zmm16
    vpsubd zmm6, zmm6, zmm16
    vpsubd zmm7, zmm7, zmm16
    vpsubd zmm8, zmm8, zmm16
    vpsubd zmm9, zmm9, zmm16
    vpsubd zmm10, zmm10, zmm16
    vpsubd zmm11, zmm11, zmm16
    vpsubd zmm12, zmm12, zmm16
    vpsubd zmm13, zmm13, zmm16
    vpsubd zmm14, zmm14, zmm16
    vpsubd zmm15, zmm15, zmm16

    jmp non_linear_loop

load_tile:




    mov r8, [rdi + 8]
    vmovdqa32 zmm16, [rip + lane_offsets_64]

    mov eax, 0xFFFF
    kmovw k1, eax
    vpgatherdd zmm0{k1}, [r8 + zmm16 + 0]

    mov eax, 0xFFFF
    kmovw k1, eax
    vpgatherdd zmm1{k1}, [r8 + zmm16 + 4]

    mov eax, 0xFFFF
    kmovw k1, eax
    vpgatherdd zmm2{k1}, [r8 + zmm16 + 8]

    mov eax, 0xFFFF
    kmovw k1, eax
    vpgatherdd zmm3{k1}, [r8 + zmm16 + 12]

    mov eax, 0xFFFF
    kmovw k1, eax
    vpgatherdd zmm4{k1}, [r8 + zmm16 + 16]

    mov eax, 0xFFFF
    kmovw k1, eax
    vpgatherdd zmm5{k1}, [r8 + zmm16 + 20]

    mov eax, 0xFFFF
    kmovw k1, eax
    vpgatherdd zmm6{k1}, [r8 + zmm16 + 24]

    mov eax, 0xFFFF
    kmovw k1, eax
    vpgatherdd zmm7{k1}, [r8 + zmm16 + 28]

    mov eax, 0xFFFF
    kmovw k1, eax
    vpgatherdd zmm8{k1}, [r8 + zmm16 + 32]

    mov eax, 0xFFFF
    kmovw k1, eax
    vpgatherdd zmm9{k1}, [r8 + zmm16 + 36]

    mov eax, 0xFFFF
    kmovw k1, eax
    vpgatherdd zmm10{k1}, [r8 + zmm16 + 40]

    mov eax, 0xFFFF
    kmovw k1, eax
    vpgatherdd zmm11{k1}, [r8 + zmm16 + 44]

    mov eax, 0xFFFF
    kmovw k1, eax
    vpgatherdd zmm12{k1}, [r8 + zmm16 + 48]

    mov eax, 0xFFFF
    kmovw k1, eax
    vpgatherdd zmm13{k1}, [r8 + zmm16 + 52]

    mov eax, 0xFFFF
    kmovw k1, eax
    vpgatherdd zmm14{k1}, [r8 + zmm16 + 56]

    mov eax, 0xFFFF
    kmovw k1, eax
    vpgatherdd zmm15{k1}, [r8 + zmm16 + 60]

    jmp non_linear_loop

add_unicast:
    mov r10, [rdi + 8]
    mov rsi, [rdi + 16]
    mov rbx, [rdi + 24]
    mov r8, [rdi + 32]

    cmp r8, 4
    je non_linear_addc_i32



    sub rsp, 16

    mov r8, r10

    mov al, [r8]
    mov byte ptr [rsp + 0], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 1], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 2], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 3], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 4], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 5], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 6], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 7], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 8], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 9], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 10], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 11], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 12], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 13], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 14], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 15], al
    add r8, rbx

    vpmovsxbd zmm16, [rsp]
    vpaddd zmm0, zmm0, zmm16
    add r10, rsi

    mov r8, r10

    mov al, [r8]
    mov byte ptr [rsp + 0], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 1], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 2], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 3], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 4], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 5], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 6], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 7], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 8], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 9], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 10], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 11], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 12], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 13], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 14], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 15], al
    add r8, rbx

    vpmovsxbd zmm16, [rsp]
    vpaddd zmm1, zmm1, zmm16
    add r10, rsi

    mov r8, r10

    mov al, [r8]
    mov byte ptr [rsp + 0], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 1], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 2], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 3], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 4], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 5], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 6], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 7], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 8], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 9], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 10], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 11], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 12], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 13], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 14], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 15], al
    add r8, rbx

    vpmovsxbd zmm16, [rsp]
    vpaddd zmm2, zmm2, zmm16
    add r10, rsi

    mov r8, r10

    mov al, [r8]
    mov byte ptr [rsp + 0], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 1], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 2], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 3], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 4], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 5], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 6], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 7], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 8], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 9], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 10], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 11], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 12], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 13], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 14], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 15], al
    add r8, rbx

    vpmovsxbd zmm16, [rsp]
    vpaddd zmm3, zmm3, zmm16
    add r10, rsi

    mov r8, r10

    mov al, [r8]
    mov byte ptr [rsp + 0], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 1], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 2], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 3], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 4], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 5], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 6], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 7], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 8], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 9], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 10], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 11], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 12], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 13], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 14], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 15], al
    add r8, rbx

    vpmovsxbd zmm16, [rsp]
    vpaddd zmm4, zmm4, zmm16
    add r10, rsi

    mov r8, r10

    mov al, [r8]
    mov byte ptr [rsp + 0], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 1], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 2], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 3], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 4], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 5], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 6], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 7], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 8], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 9], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 10], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 11], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 12], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 13], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 14], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 15], al
    add r8, rbx

    vpmovsxbd zmm16, [rsp]
    vpaddd zmm5, zmm5, zmm16
    add r10, rsi

    mov r8, r10

    mov al, [r8]
    mov byte ptr [rsp + 0], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 1], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 2], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 3], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 4], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 5], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 6], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 7], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 8], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 9], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 10], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 11], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 12], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 13], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 14], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 15], al
    add r8, rbx

    vpmovsxbd zmm16, [rsp]
    vpaddd zmm6, zmm6, zmm16
    add r10, rsi

    mov r8, r10

    mov al, [r8]
    mov byte ptr [rsp + 0], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 1], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 2], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 3], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 4], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 5], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 6], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 7], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 8], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 9], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 10], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 11], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 12], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 13], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 14], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 15], al
    add r8, rbx

    vpmovsxbd zmm16, [rsp]
    vpaddd zmm7, zmm7, zmm16
    add r10, rsi

    mov r8, r10

    mov al, [r8]
    mov byte ptr [rsp + 0], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 1], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 2], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 3], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 4], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 5], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 6], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 7], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 8], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 9], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 10], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 11], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 12], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 13], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 14], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 15], al
    add r8, rbx

    vpmovsxbd zmm16, [rsp]
    vpaddd zmm8, zmm8, zmm16
    add r10, rsi

    mov r8, r10

    mov al, [r8]
    mov byte ptr [rsp + 0], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 1], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 2], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 3], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 4], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 5], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 6], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 7], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 8], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 9], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 10], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 11], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 12], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 13], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 14], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 15], al
    add r8, rbx

    vpmovsxbd zmm16, [rsp]
    vpaddd zmm9, zmm9, zmm16
    add r10, rsi

    mov r8, r10

    mov al, [r8]
    mov byte ptr [rsp + 0], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 1], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 2], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 3], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 4], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 5], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 6], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 7], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 8], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 9], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 10], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 11], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 12], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 13], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 14], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 15], al
    add r8, rbx

    vpmovsxbd zmm16, [rsp]
    vpaddd zmm10, zmm10, zmm16
    add r10, rsi

    mov r8, r10

    mov al, [r8]
    mov byte ptr [rsp + 0], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 1], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 2], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 3], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 4], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 5], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 6], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 7], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 8], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 9], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 10], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 11], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 12], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 13], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 14], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 15], al
    add r8, rbx

    vpmovsxbd zmm16, [rsp]
    vpaddd zmm11, zmm11, zmm16
    add r10, rsi

    mov r8, r10

    mov al, [r8]
    mov byte ptr [rsp + 0], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 1], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 2], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 3], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 4], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 5], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 6], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 7], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 8], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 9], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 10], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 11], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 12], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 13], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 14], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 15], al
    add r8, rbx

    vpmovsxbd zmm16, [rsp]
    vpaddd zmm12, zmm12, zmm16
    add r10, rsi

    mov r8, r10

    mov al, [r8]
    mov byte ptr [rsp + 0], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 1], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 2], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 3], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 4], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 5], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 6], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 7], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 8], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 9], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 10], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 11], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 12], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 13], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 14], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 15], al
    add r8, rbx

    vpmovsxbd zmm16, [rsp]
    vpaddd zmm13, zmm13, zmm16
    add r10, rsi

    mov r8, r10

    mov al, [r8]
    mov byte ptr [rsp + 0], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 1], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 2], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 3], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 4], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 5], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 6], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 7], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 8], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 9], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 10], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 11], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 12], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 13], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 14], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 15], al
    add r8, rbx

    vpmovsxbd zmm16, [rsp]
    vpaddd zmm14, zmm14, zmm16
    add r10, rsi

    mov r8, r10

    mov al, [r8]
    mov byte ptr [rsp + 0], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 1], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 2], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 3], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 4], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 5], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 6], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 7], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 8], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 9], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 10], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 11], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 12], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 13], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 14], al
    add r8, rbx

    mov al, [r8]
    mov byte ptr [rsp + 15], al
    add r8, rbx

    vpmovsxbd zmm16, [rsp]
    vpaddd zmm15, zmm15, zmm16
    add r10, rsi

    add rsp, 16
    jmp non_linear_loop

non_linear_addc_i32:


    mov eax, ebx
    vmovd xmm16, eax
    vpbroadcastd zmm16, xmm16
    vpmulld zmm16, zmm16, [rip + lane_indices]


    mov eax, 0xFFFF
    kmovw k1, eax
    vpgatherdd zmm17{k1}, [r10 + zmm16]
    vpaddd zmm0, zmm0, zmm17
    add r10, rsi

    mov eax, 0xFFFF
    kmovw k1, eax
    vpgatherdd zmm17{k1}, [r10 + zmm16]
    vpaddd zmm1, zmm1, zmm17
    add r10, rsi

    mov eax, 0xFFFF
    kmovw k1, eax
    vpgatherdd zmm17{k1}, [r10 + zmm16]
    vpaddd zmm2, zmm2, zmm17
    add r10, rsi

    mov eax, 0xFFFF
    kmovw k1, eax
    vpgatherdd zmm17{k1}, [r10 + zmm16]
    vpaddd zmm3, zmm3, zmm17
    add r10, rsi

    mov eax, 0xFFFF
    kmovw k1, eax
    vpgatherdd zmm17{k1}, [r10 + zmm16]
    vpaddd zmm4, zmm4, zmm17
    add r10, rsi

    mov eax, 0xFFFF
    kmovw k1, eax
    vpgatherdd zmm17{k1}, [r10 + zmm16]
    vpaddd zmm5, zmm5, zmm17
    add r10, rsi

    mov eax, 0xFFFF
    kmovw k1, eax
    vpgatherdd zmm17{k1}, [r10 + zmm16]
    vpaddd zmm6, zmm6, zmm17
    add r10, rsi

    mov eax, 0xFFFF
    kmovw k1, eax
    vpgatherdd zmm17{k1}, [r10 + zmm16]
    vpaddd zmm7, zmm7, zmm17
    add r10, rsi

    mov eax, 0xFFFF
    kmovw k1, eax
    vpgatherdd zmm17{k1}, [r10 + zmm16]
    vpaddd zmm8, zmm8, zmm17
    add r10, rsi

    mov eax, 0xFFFF
    kmovw k1, eax
    vpgatherdd zmm17{k1}, [r10 + zmm16]
    vpaddd zmm9, zmm9, zmm17
    add r10, rsi

    mov eax, 0xFFFF
    kmovw k1, eax
    vpgatherdd zmm17{k1}, [r10 + zmm16]
    vpaddd zmm10, zmm10, zmm17
    add r10, rsi

    mov eax, 0xFFFF
    kmovw k1, eax
    vpgatherdd zmm17{k1}, [r10 + zmm16]
    vpaddd zmm11, zmm11, zmm17
    add r10, rsi

    mov eax, 0xFFFF
    kmovw k1, eax
    vpgatherdd zmm17{k1}, [r10 + zmm16]
    vpaddd zmm12, zmm12, zmm17
    add r10, rsi

    mov eax, 0xFFFF
    kmovw k1, eax
    vpgatherdd zmm17{k1}, [r10 + zmm16]
    vpaddd zmm13, zmm13, zmm17
    add r10, rsi

    mov eax, 0xFFFF
    kmovw k1, eax
    vpgatherdd zmm17{k1}, [r10 + zmm16]
    vpaddd zmm14, zmm14, zmm17
    add r10, rsi

    mov eax, 0xFFFF
    kmovw k1, eax
    vpgatherdd zmm17{k1}, [r10 + zmm16]
    vpaddd zmm15, zmm15, zmm17
    add r10, rsi

    jmp non_linear_loop

add_row_col_products:



    mov rax, [rdi + 8]
    mov rbx, [rdi + 16]

    vmovdqu32 zmm16, [rax]
    vmovdqu32 zmm17, [rbx]


    vpbroadcastd zmm18, dword ptr [rax + 0]
    vpmulld zmm19, zmm18, zmm17
    vpaddd zmm0, zmm0, zmm19

    vpbroadcastd zmm18, dword ptr [rax + 4]
    vpmulld zmm19, zmm18, zmm17
    vpaddd zmm1, zmm1, zmm19

    vpbroadcastd zmm18, dword ptr [rax + 8]
    vpmulld zmm19, zmm18, zmm17
    vpaddd zmm2, zmm2, zmm19

    vpbroadcastd zmm18, dword ptr [rax + 12]
    vpmulld zmm19, zmm18, zmm17
    vpaddd zmm3, zmm3, zmm19

    vpbroadcastd zmm18, dword ptr [rax + 16]
    vpmulld zmm19, zmm18, zmm17
    vpaddd zmm4, zmm4, zmm19

    vpbroadcastd zmm18, dword ptr [rax + 20]
    vpmulld zmm19, zmm18, zmm17
    vpaddd zmm5, zmm5, zmm19

    vpbroadcastd zmm18, dword ptr [rax + 24]
    vpmulld zmm19, zmm18, zmm17
    vpaddd zmm6, zmm6, zmm19

    vpbroadcastd zmm18, dword ptr [rax + 28]
    vpmulld zmm19, zmm18, zmm17
    vpaddd zmm7, zmm7, zmm19

    vpbroadcastd zmm18, dword ptr [rax + 32]
    vpmulld zmm19, zmm18, zmm17
    vpaddd zmm8, zmm8, zmm19

    vpbroadcastd zmm18, dword ptr [rax + 36]
    vpmulld zmm19, zmm18, zmm17
    vpaddd zmm9, zmm9, zmm19

    vpbroadcastd zmm18, dword ptr [rax + 40]
    vpmulld zmm19, zmm18, zmm17
    vpaddd zmm10, zmm10, zmm19

    vpbroadcastd zmm18, dword ptr [rax + 44]
    vpmulld zmm19, zmm18, zmm17
    vpaddd zmm11, zmm11, zmm19

    vpbroadcastd zmm18, dword ptr [rax + 48]
    vpmulld zmm19, zmm18, zmm17
    vpaddd zmm12, zmm12, zmm19

    vpbroadcastd zmm18, dword ptr [rax + 52]
    vpmulld zmm19, zmm18, zmm17
    vpaddd zmm13, zmm13, zmm19

    vpbroadcastd zmm18, dword ptr [rax + 56]
    vpmulld zmm19, zmm18, zmm17
    vpaddd zmm14, zmm14, zmm19

    vpbroadcastd zmm18, dword ptr [rax + 60]
    vpmulld zmm19, zmm18, zmm17
    vpaddd zmm15, zmm15, zmm19

    jmp non_linear_loop



q_scale:
    mov r8, [rdi + 16]
    vpbroadcastd zmm16, dword ptr [rdi + 24]

    mov rax, 1
    vmovq xmm17, rax
    vpbroadcastq zmm17, xmm17

    mov rax, [rdi + 8]
    add rax, 31
    vmovq xmm18, rax
    vpbroadcastq zmm18, xmm18

    vpsubq zmm19, zmm18, zmm17
    vpsllvq zmm19, zmm17, zmm19



    mov eax, 0x5555
    kmovw k7, eax

    cmp r8, 1
    je q_scale_rounding_zero
    cmp r8, 2
    je q_scale_rounding_away
    cmp r8, 3
    je q_scale_rounding_minus_inf
    cmp r8, 4
    je q_scale_rounding_plus_inf
    cmp r8, 5
    je q_scale_rounding_even
    cmp r8, 6
    je q_scale_rounding_odd

    jmp unsupported

q_scale_rounding_zero:

    vpabsd zmm20, zmm0
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsubq zmm20, zmm20, zmm17
    vpsubq zmm21, zmm21, zmm17

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm0
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm0{k1}, zmm20, zmm27

    vpabsd zmm20, zmm1
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsubq zmm20, zmm20, zmm17
    vpsubq zmm21, zmm21, zmm17

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm1
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm1{k1}, zmm20, zmm27

    vpabsd zmm20, zmm2
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsubq zmm20, zmm20, zmm17
    vpsubq zmm21, zmm21, zmm17

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm2
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm2{k1}, zmm20, zmm27

    vpabsd zmm20, zmm3
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsubq zmm20, zmm20, zmm17
    vpsubq zmm21, zmm21, zmm17

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm3
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm3{k1}, zmm20, zmm27

    vpabsd zmm20, zmm4
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsubq zmm20, zmm20, zmm17
    vpsubq zmm21, zmm21, zmm17

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm4
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm4{k1}, zmm20, zmm27

    vpabsd zmm20, zmm5
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsubq zmm20, zmm20, zmm17
    vpsubq zmm21, zmm21, zmm17

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm5
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm5{k1}, zmm20, zmm27

    vpabsd zmm20, zmm6
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsubq zmm20, zmm20, zmm17
    vpsubq zmm21, zmm21, zmm17

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm6
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm6{k1}, zmm20, zmm27

    vpabsd zmm20, zmm7
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsubq zmm20, zmm20, zmm17
    vpsubq zmm21, zmm21, zmm17

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm7
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm7{k1}, zmm20, zmm27

    vpabsd zmm20, zmm8
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsubq zmm20, zmm20, zmm17
    vpsubq zmm21, zmm21, zmm17

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm8
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm8{k1}, zmm20, zmm27

    vpabsd zmm20, zmm9
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsubq zmm20, zmm20, zmm17
    vpsubq zmm21, zmm21, zmm17

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm9
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm9{k1}, zmm20, zmm27

    vpabsd zmm20, zmm10
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsubq zmm20, zmm20, zmm17
    vpsubq zmm21, zmm21, zmm17

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm10
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm10{k1}, zmm20, zmm27

    vpabsd zmm20, zmm11
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsubq zmm20, zmm20, zmm17
    vpsubq zmm21, zmm21, zmm17

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm11
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm11{k1}, zmm20, zmm27

    vpabsd zmm20, zmm12
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsubq zmm20, zmm20, zmm17
    vpsubq zmm21, zmm21, zmm17

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm12
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm12{k1}, zmm20, zmm27

    vpabsd zmm20, zmm13
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsubq zmm20, zmm20, zmm17
    vpsubq zmm21, zmm21, zmm17

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm13
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm13{k1}, zmm20, zmm27

    vpabsd zmm20, zmm14
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsubq zmm20, zmm20, zmm17
    vpsubq zmm21, zmm21, zmm17

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm14
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm14{k1}, zmm20, zmm27

    vpabsd zmm20, zmm15
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsubq zmm20, zmm20, zmm17
    vpsubq zmm21, zmm21, zmm17

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm15
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm15{k1}, zmm20, zmm27

    jmp non_linear_loop

q_scale_rounding_away:

    vpabsd zmm20, zmm0
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm0
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm0{k1}, zmm20, zmm27

    vpabsd zmm20, zmm1
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm1
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm1{k1}, zmm20, zmm27

    vpabsd zmm20, zmm2
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm2
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm2{k1}, zmm20, zmm27

    vpabsd zmm20, zmm3
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm3
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm3{k1}, zmm20, zmm27

    vpabsd zmm20, zmm4
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm4
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm4{k1}, zmm20, zmm27

    vpabsd zmm20, zmm5
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm5
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm5{k1}, zmm20, zmm27

    vpabsd zmm20, zmm6
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm6
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm6{k1}, zmm20, zmm27

    vpabsd zmm20, zmm7
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm7
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm7{k1}, zmm20, zmm27

    vpabsd zmm20, zmm8
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm8
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm8{k1}, zmm20, zmm27

    vpabsd zmm20, zmm9
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm9
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm9{k1}, zmm20, zmm27

    vpabsd zmm20, zmm10
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm10
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm10{k1}, zmm20, zmm27

    vpabsd zmm20, zmm11
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm11
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm11{k1}, zmm20, zmm27

    vpabsd zmm20, zmm12
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm12
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm12{k1}, zmm20, zmm27

    vpabsd zmm20, zmm13
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm13
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm13{k1}, zmm20, zmm27

    vpabsd zmm20, zmm14
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm14
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm14{k1}, zmm20, zmm27

    vpabsd zmm20, zmm15
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm15
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm15{k1}, zmm20, zmm27

    jmp non_linear_loop

q_scale_rounding_minus_inf:

    vpabsd zmm20, zmm0
    vpxorq zmm22, zmm22, zmm22
    vpcmpgtd k1, zmm0, zmm22
    knotw k1, k1

    vpxorq zmm22, zmm22, zmm22
    vpcmpltd k1, zmm0, zmm22
    vmovdqa32 zmm23{k1}{z}, [rip + all_ones_i32]

    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19


    vpsrldq zmm24, zmm23, 4
    vpmovsxdq zmm25, ymm23
    vpmovsxdq zmm26, ymm24
    vpsubq zmm20, zmm20, zmm25
    vpsubq zmm21, zmm21, zmm26

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm0
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm0{k1}, zmm20, zmm27

    vpabsd zmm20, zmm1
    vpxorq zmm22, zmm22, zmm22
    vpcmpgtd k1, zmm1, zmm22
    knotw k1, k1

    vpxorq zmm22, zmm22, zmm22
    vpcmpltd k1, zmm1, zmm22
    vmovdqa32 zmm23{k1}{z}, [rip + all_ones_i32]

    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19


    vpsrldq zmm24, zmm23, 4
    vpmovsxdq zmm25, ymm23
    vpmovsxdq zmm26, ymm24
    vpsubq zmm20, zmm20, zmm25
    vpsubq zmm21, zmm21, zmm26

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm1
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm1{k1}, zmm20, zmm27

    vpabsd zmm20, zmm2
    vpxorq zmm22, zmm22, zmm22
    vpcmpgtd k1, zmm2, zmm22
    knotw k1, k1

    vpxorq zmm22, zmm22, zmm22
    vpcmpltd k1, zmm2, zmm22
    vmovdqa32 zmm23{k1}{z}, [rip + all_ones_i32]

    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19


    vpsrldq zmm24, zmm23, 4
    vpmovsxdq zmm25, ymm23
    vpmovsxdq zmm26, ymm24
    vpsubq zmm20, zmm20, zmm25
    vpsubq zmm21, zmm21, zmm26

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm2
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm2{k1}, zmm20, zmm27

    vpabsd zmm20, zmm3
    vpxorq zmm22, zmm22, zmm22
    vpcmpgtd k1, zmm3, zmm22
    knotw k1, k1

    vpxorq zmm22, zmm22, zmm22
    vpcmpltd k1, zmm3, zmm22
    vmovdqa32 zmm23{k1}{z}, [rip + all_ones_i32]

    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19


    vpsrldq zmm24, zmm23, 4
    vpmovsxdq zmm25, ymm23
    vpmovsxdq zmm26, ymm24
    vpsubq zmm20, zmm20, zmm25
    vpsubq zmm21, zmm21, zmm26

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm3
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm3{k1}, zmm20, zmm27

    vpabsd zmm20, zmm4
    vpxorq zmm22, zmm22, zmm22
    vpcmpgtd k1, zmm4, zmm22
    knotw k1, k1

    vpxorq zmm22, zmm22, zmm22
    vpcmpltd k1, zmm4, zmm22
    vmovdqa32 zmm23{k1}{z}, [rip + all_ones_i32]

    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19


    vpsrldq zmm24, zmm23, 4
    vpmovsxdq zmm25, ymm23
    vpmovsxdq zmm26, ymm24
    vpsubq zmm20, zmm20, zmm25
    vpsubq zmm21, zmm21, zmm26

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm4
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm4{k1}, zmm20, zmm27

    vpabsd zmm20, zmm5
    vpxorq zmm22, zmm22, zmm22
    vpcmpgtd k1, zmm5, zmm22
    knotw k1, k1

    vpxorq zmm22, zmm22, zmm22
    vpcmpltd k1, zmm5, zmm22
    vmovdqa32 zmm23{k1}{z}, [rip + all_ones_i32]

    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19


    vpsrldq zmm24, zmm23, 4
    vpmovsxdq zmm25, ymm23
    vpmovsxdq zmm26, ymm24
    vpsubq zmm20, zmm20, zmm25
    vpsubq zmm21, zmm21, zmm26

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm5
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm5{k1}, zmm20, zmm27

    vpabsd zmm20, zmm6
    vpxorq zmm22, zmm22, zmm22
    vpcmpgtd k1, zmm6, zmm22
    knotw k1, k1

    vpxorq zmm22, zmm22, zmm22
    vpcmpltd k1, zmm6, zmm22
    vmovdqa32 zmm23{k1}{z}, [rip + all_ones_i32]

    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19


    vpsrldq zmm24, zmm23, 4
    vpmovsxdq zmm25, ymm23
    vpmovsxdq zmm26, ymm24
    vpsubq zmm20, zmm20, zmm25
    vpsubq zmm21, zmm21, zmm26

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm6
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm6{k1}, zmm20, zmm27

    vpabsd zmm20, zmm7
    vpxorq zmm22, zmm22, zmm22
    vpcmpgtd k1, zmm7, zmm22
    knotw k1, k1

    vpxorq zmm22, zmm22, zmm22
    vpcmpltd k1, zmm7, zmm22
    vmovdqa32 zmm23{k1}{z}, [rip + all_ones_i32]

    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19


    vpsrldq zmm24, zmm23, 4
    vpmovsxdq zmm25, ymm23
    vpmovsxdq zmm26, ymm24
    vpsubq zmm20, zmm20, zmm25
    vpsubq zmm21, zmm21, zmm26

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm7
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm7{k1}, zmm20, zmm27

    vpabsd zmm20, zmm8
    vpxorq zmm22, zmm22, zmm22
    vpcmpgtd k1, zmm8, zmm22
    knotw k1, k1

    vpxorq zmm22, zmm22, zmm22
    vpcmpltd k1, zmm8, zmm22
    vmovdqa32 zmm23{k1}{z}, [rip + all_ones_i32]

    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19


    vpsrldq zmm24, zmm23, 4
    vpmovsxdq zmm25, ymm23
    vpmovsxdq zmm26, ymm24
    vpsubq zmm20, zmm20, zmm25
    vpsubq zmm21, zmm21, zmm26

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm8
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm8{k1}, zmm20, zmm27

    vpabsd zmm20, zmm9
    vpxorq zmm22, zmm22, zmm22
    vpcmpgtd k1, zmm9, zmm22
    knotw k1, k1

    vpxorq zmm22, zmm22, zmm22
    vpcmpltd k1, zmm9, zmm22
    vmovdqa32 zmm23{k1}{z}, [rip + all_ones_i32]

    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19


    vpsrldq zmm24, zmm23, 4
    vpmovsxdq zmm25, ymm23
    vpmovsxdq zmm26, ymm24
    vpsubq zmm20, zmm20, zmm25
    vpsubq zmm21, zmm21, zmm26

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm9
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm9{k1}, zmm20, zmm27

    vpabsd zmm20, zmm10
    vpxorq zmm22, zmm22, zmm22
    vpcmpgtd k1, zmm10, zmm22
    knotw k1, k1

    vpxorq zmm22, zmm22, zmm22
    vpcmpltd k1, zmm10, zmm22
    vmovdqa32 zmm23{k1}{z}, [rip + all_ones_i32]

    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19


    vpsrldq zmm24, zmm23, 4
    vpmovsxdq zmm25, ymm23
    vpmovsxdq zmm26, ymm24
    vpsubq zmm20, zmm20, zmm25
    vpsubq zmm21, zmm21, zmm26

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm10
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm10{k1}, zmm20, zmm27

    vpabsd zmm20, zmm11
    vpxorq zmm22, zmm22, zmm22
    vpcmpgtd k1, zmm11, zmm22
    knotw k1, k1

    vpxorq zmm22, zmm22, zmm22
    vpcmpltd k1, zmm11, zmm22
    vmovdqa32 zmm23{k1}{z}, [rip + all_ones_i32]

    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19


    vpsrldq zmm24, zmm23, 4
    vpmovsxdq zmm25, ymm23
    vpmovsxdq zmm26, ymm24
    vpsubq zmm20, zmm20, zmm25
    vpsubq zmm21, zmm21, zmm26

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm11
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm11{k1}, zmm20, zmm27

    vpabsd zmm20, zmm12
    vpxorq zmm22, zmm22, zmm22
    vpcmpgtd k1, zmm12, zmm22
    knotw k1, k1

    vpxorq zmm22, zmm22, zmm22
    vpcmpltd k1, zmm12, zmm22
    vmovdqa32 zmm23{k1}{z}, [rip + all_ones_i32]

    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19


    vpsrldq zmm24, zmm23, 4
    vpmovsxdq zmm25, ymm23
    vpmovsxdq zmm26, ymm24
    vpsubq zmm20, zmm20, zmm25
    vpsubq zmm21, zmm21, zmm26

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm12
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm12{k1}, zmm20, zmm27

    vpabsd zmm20, zmm13
    vpxorq zmm22, zmm22, zmm22
    vpcmpgtd k1, zmm13, zmm22
    knotw k1, k1

    vpxorq zmm22, zmm22, zmm22
    vpcmpltd k1, zmm13, zmm22
    vmovdqa32 zmm23{k1}{z}, [rip + all_ones_i32]

    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19


    vpsrldq zmm24, zmm23, 4
    vpmovsxdq zmm25, ymm23
    vpmovsxdq zmm26, ymm24
    vpsubq zmm20, zmm20, zmm25
    vpsubq zmm21, zmm21, zmm26

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm13
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm13{k1}, zmm20, zmm27

    vpabsd zmm20, zmm14
    vpxorq zmm22, zmm22, zmm22
    vpcmpgtd k1, zmm14, zmm22
    knotw k1, k1

    vpxorq zmm22, zmm22, zmm22
    vpcmpltd k1, zmm14, zmm22
    vmovdqa32 zmm23{k1}{z}, [rip + all_ones_i32]

    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19


    vpsrldq zmm24, zmm23, 4
    vpmovsxdq zmm25, ymm23
    vpmovsxdq zmm26, ymm24
    vpsubq zmm20, zmm20, zmm25
    vpsubq zmm21, zmm21, zmm26

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm14
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm14{k1}, zmm20, zmm27

    vpabsd zmm20, zmm15
    vpxorq zmm22, zmm22, zmm22
    vpcmpgtd k1, zmm15, zmm22
    knotw k1, k1

    vpxorq zmm22, zmm22, zmm22
    vpcmpltd k1, zmm15, zmm22
    vmovdqa32 zmm23{k1}{z}, [rip + all_ones_i32]

    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19


    vpsrldq zmm24, zmm23, 4
    vpmovsxdq zmm25, ymm23
    vpmovsxdq zmm26, ymm24
    vpsubq zmm20, zmm20, zmm25
    vpsubq zmm21, zmm21, zmm26

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm15
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm15{k1}, zmm20, zmm27

    jmp non_linear_loop

q_scale_rounding_plus_inf:

    vpabsd zmm20, zmm0
    vpxorq zmm22, zmm22, zmm22
    vpcmpled k1, zmm22, zmm0
    vmovdqa32 zmm23{k1}{z}, [rip + all_ones_i32]

    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrldq zmm24, zmm23, 4
    vpmovsxdq zmm25, ymm23
    vpmovsxdq zmm26, ymm24
    vpsubq zmm20, zmm20, zmm25
    vpsubq zmm21, zmm21, zmm26

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm0
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm0{k1}, zmm20, zmm27

    vpabsd zmm20, zmm1
    vpxorq zmm22, zmm22, zmm22
    vpcmpled k1, zmm22, zmm1
    vmovdqa32 zmm23{k1}{z}, [rip + all_ones_i32]

    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrldq zmm24, zmm23, 4
    vpmovsxdq zmm25, ymm23
    vpmovsxdq zmm26, ymm24
    vpsubq zmm20, zmm20, zmm25
    vpsubq zmm21, zmm21, zmm26

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm1
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm1{k1}, zmm20, zmm27

    vpabsd zmm20, zmm2
    vpxorq zmm22, zmm22, zmm22
    vpcmpled k1, zmm22, zmm2
    vmovdqa32 zmm23{k1}{z}, [rip + all_ones_i32]

    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrldq zmm24, zmm23, 4
    vpmovsxdq zmm25, ymm23
    vpmovsxdq zmm26, ymm24
    vpsubq zmm20, zmm20, zmm25
    vpsubq zmm21, zmm21, zmm26

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm2
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm2{k1}, zmm20, zmm27

    vpabsd zmm20, zmm3
    vpxorq zmm22, zmm22, zmm22
    vpcmpled k1, zmm22, zmm3
    vmovdqa32 zmm23{k1}{z}, [rip + all_ones_i32]

    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrldq zmm24, zmm23, 4
    vpmovsxdq zmm25, ymm23
    vpmovsxdq zmm26, ymm24
    vpsubq zmm20, zmm20, zmm25
    vpsubq zmm21, zmm21, zmm26

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm3
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm3{k1}, zmm20, zmm27

    vpabsd zmm20, zmm4
    vpxorq zmm22, zmm22, zmm22
    vpcmpled k1, zmm22, zmm4
    vmovdqa32 zmm23{k1}{z}, [rip + all_ones_i32]

    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrldq zmm24, zmm23, 4
    vpmovsxdq zmm25, ymm23
    vpmovsxdq zmm26, ymm24
    vpsubq zmm20, zmm20, zmm25
    vpsubq zmm21, zmm21, zmm26

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm4
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm4{k1}, zmm20, zmm27

    vpabsd zmm20, zmm5
    vpxorq zmm22, zmm22, zmm22
    vpcmpled k1, zmm22, zmm5
    vmovdqa32 zmm23{k1}{z}, [rip + all_ones_i32]

    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrldq zmm24, zmm23, 4
    vpmovsxdq zmm25, ymm23
    vpmovsxdq zmm26, ymm24
    vpsubq zmm20, zmm20, zmm25
    vpsubq zmm21, zmm21, zmm26

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm5
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm5{k1}, zmm20, zmm27

    vpabsd zmm20, zmm6
    vpxorq zmm22, zmm22, zmm22
    vpcmpled k1, zmm22, zmm6
    vmovdqa32 zmm23{k1}{z}, [rip + all_ones_i32]

    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrldq zmm24, zmm23, 4
    vpmovsxdq zmm25, ymm23
    vpmovsxdq zmm26, ymm24
    vpsubq zmm20, zmm20, zmm25
    vpsubq zmm21, zmm21, zmm26

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm6
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm6{k1}, zmm20, zmm27

    vpabsd zmm20, zmm7
    vpxorq zmm22, zmm22, zmm22
    vpcmpled k1, zmm22, zmm7
    vmovdqa32 zmm23{k1}{z}, [rip + all_ones_i32]

    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrldq zmm24, zmm23, 4
    vpmovsxdq zmm25, ymm23
    vpmovsxdq zmm26, ymm24
    vpsubq zmm20, zmm20, zmm25
    vpsubq zmm21, zmm21, zmm26

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm7
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm7{k1}, zmm20, zmm27

    vpabsd zmm20, zmm8
    vpxorq zmm22, zmm22, zmm22
    vpcmpled k1, zmm22, zmm8
    vmovdqa32 zmm23{k1}{z}, [rip + all_ones_i32]

    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrldq zmm24, zmm23, 4
    vpmovsxdq zmm25, ymm23
    vpmovsxdq zmm26, ymm24
    vpsubq zmm20, zmm20, zmm25
    vpsubq zmm21, zmm21, zmm26

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm8
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm8{k1}, zmm20, zmm27

    vpabsd zmm20, zmm9
    vpxorq zmm22, zmm22, zmm22
    vpcmpled k1, zmm22, zmm9
    vmovdqa32 zmm23{k1}{z}, [rip + all_ones_i32]

    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrldq zmm24, zmm23, 4
    vpmovsxdq zmm25, ymm23
    vpmovsxdq zmm26, ymm24
    vpsubq zmm20, zmm20, zmm25
    vpsubq zmm21, zmm21, zmm26

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm9
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm9{k1}, zmm20, zmm27

    vpabsd zmm20, zmm10
    vpxorq zmm22, zmm22, zmm22
    vpcmpled k1, zmm22, zmm10
    vmovdqa32 zmm23{k1}{z}, [rip + all_ones_i32]

    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrldq zmm24, zmm23, 4
    vpmovsxdq zmm25, ymm23
    vpmovsxdq zmm26, ymm24
    vpsubq zmm20, zmm20, zmm25
    vpsubq zmm21, zmm21, zmm26

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm10
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm10{k1}, zmm20, zmm27

    vpabsd zmm20, zmm11
    vpxorq zmm22, zmm22, zmm22
    vpcmpled k1, zmm22, zmm11
    vmovdqa32 zmm23{k1}{z}, [rip + all_ones_i32]

    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrldq zmm24, zmm23, 4
    vpmovsxdq zmm25, ymm23
    vpmovsxdq zmm26, ymm24
    vpsubq zmm20, zmm20, zmm25
    vpsubq zmm21, zmm21, zmm26

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm11
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm11{k1}, zmm20, zmm27

    vpabsd zmm20, zmm12
    vpxorq zmm22, zmm22, zmm22
    vpcmpled k1, zmm22, zmm12
    vmovdqa32 zmm23{k1}{z}, [rip + all_ones_i32]

    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrldq zmm24, zmm23, 4
    vpmovsxdq zmm25, ymm23
    vpmovsxdq zmm26, ymm24
    vpsubq zmm20, zmm20, zmm25
    vpsubq zmm21, zmm21, zmm26

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm12
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm12{k1}, zmm20, zmm27

    vpabsd zmm20, zmm13
    vpxorq zmm22, zmm22, zmm22
    vpcmpled k1, zmm22, zmm13
    vmovdqa32 zmm23{k1}{z}, [rip + all_ones_i32]

    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrldq zmm24, zmm23, 4
    vpmovsxdq zmm25, ymm23
    vpmovsxdq zmm26, ymm24
    vpsubq zmm20, zmm20, zmm25
    vpsubq zmm21, zmm21, zmm26

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm13
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm13{k1}, zmm20, zmm27

    vpabsd zmm20, zmm14
    vpxorq zmm22, zmm22, zmm22
    vpcmpled k1, zmm22, zmm14
    vmovdqa32 zmm23{k1}{z}, [rip + all_ones_i32]

    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrldq zmm24, zmm23, 4
    vpmovsxdq zmm25, ymm23
    vpmovsxdq zmm26, ymm24
    vpsubq zmm20, zmm20, zmm25
    vpsubq zmm21, zmm21, zmm26

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm14
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm14{k1}, zmm20, zmm27

    vpabsd zmm20, zmm15
    vpxorq zmm22, zmm22, zmm22
    vpcmpled k1, zmm22, zmm15
    vmovdqa32 zmm23{k1}{z}, [rip + all_ones_i32]

    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrldq zmm24, zmm23, 4
    vpmovsxdq zmm25, ymm23
    vpmovsxdq zmm26, ymm24
    vpsubq zmm20, zmm20, zmm25
    vpsubq zmm21, zmm21, zmm26

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm15
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm15{k1}, zmm20, zmm27

    jmp non_linear_loop

q_scale_rounding_even:

    vpabsd zmm20, zmm0
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpsrlq zmm22, zmm20, xmm18
    vpandq zmm22, zmm22, zmm17
    vpaddq zmm20, zmm20, zmm22
    vpsubq zmm20, zmm20, zmm17

    vpsrlq zmm22, zmm21, xmm18
    vpandq zmm22, zmm22, zmm17
    vpaddq zmm21, zmm21, zmm22
    vpsubq zmm21, zmm21, zmm17

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm0
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm0{k1}, zmm20, zmm27

    vpabsd zmm20, zmm1
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpsrlq zmm22, zmm20, xmm18
    vpandq zmm22, zmm22, zmm17
    vpaddq zmm20, zmm20, zmm22
    vpsubq zmm20, zmm20, zmm17

    vpsrlq zmm22, zmm21, xmm18
    vpandq zmm22, zmm22, zmm17
    vpaddq zmm21, zmm21, zmm22
    vpsubq zmm21, zmm21, zmm17

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm1
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm1{k1}, zmm20, zmm27

    vpabsd zmm20, zmm2
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpsrlq zmm22, zmm20, xmm18
    vpandq zmm22, zmm22, zmm17
    vpaddq zmm20, zmm20, zmm22
    vpsubq zmm20, zmm20, zmm17

    vpsrlq zmm22, zmm21, xmm18
    vpandq zmm22, zmm22, zmm17
    vpaddq zmm21, zmm21, zmm22
    vpsubq zmm21, zmm21, zmm17

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm2
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm2{k1}, zmm20, zmm27

    vpabsd zmm20, zmm3
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpsrlq zmm22, zmm20, xmm18
    vpandq zmm22, zmm22, zmm17
    vpaddq zmm20, zmm20, zmm22
    vpsubq zmm20, zmm20, zmm17

    vpsrlq zmm22, zmm21, xmm18
    vpandq zmm22, zmm22, zmm17
    vpaddq zmm21, zmm21, zmm22
    vpsubq zmm21, zmm21, zmm17

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm3
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm3{k1}, zmm20, zmm27

    vpabsd zmm20, zmm4
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpsrlq zmm22, zmm20, xmm18
    vpandq zmm22, zmm22, zmm17
    vpaddq zmm20, zmm20, zmm22
    vpsubq zmm20, zmm20, zmm17

    vpsrlq zmm22, zmm21, xmm18
    vpandq zmm22, zmm22, zmm17
    vpaddq zmm21, zmm21, zmm22
    vpsubq zmm21, zmm21, zmm17

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm4
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm4{k1}, zmm20, zmm27

    vpabsd zmm20, zmm5
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpsrlq zmm22, zmm20, xmm18
    vpandq zmm22, zmm22, zmm17
    vpaddq zmm20, zmm20, zmm22
    vpsubq zmm20, zmm20, zmm17

    vpsrlq zmm22, zmm21, xmm18
    vpandq zmm22, zmm22, zmm17
    vpaddq zmm21, zmm21, zmm22
    vpsubq zmm21, zmm21, zmm17

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm5
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm5{k1}, zmm20, zmm27

    vpabsd zmm20, zmm6
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpsrlq zmm22, zmm20, xmm18
    vpandq zmm22, zmm22, zmm17
    vpaddq zmm20, zmm20, zmm22
    vpsubq zmm20, zmm20, zmm17

    vpsrlq zmm22, zmm21, xmm18
    vpandq zmm22, zmm22, zmm17
    vpaddq zmm21, zmm21, zmm22
    vpsubq zmm21, zmm21, zmm17

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm6
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm6{k1}, zmm20, zmm27

    vpabsd zmm20, zmm7
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpsrlq zmm22, zmm20, xmm18
    vpandq zmm22, zmm22, zmm17
    vpaddq zmm20, zmm20, zmm22
    vpsubq zmm20, zmm20, zmm17

    vpsrlq zmm22, zmm21, xmm18
    vpandq zmm22, zmm22, zmm17
    vpaddq zmm21, zmm21, zmm22
    vpsubq zmm21, zmm21, zmm17

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm7
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm7{k1}, zmm20, zmm27

    vpabsd zmm20, zmm8
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpsrlq zmm22, zmm20, xmm18
    vpandq zmm22, zmm22, zmm17
    vpaddq zmm20, zmm20, zmm22
    vpsubq zmm20, zmm20, zmm17

    vpsrlq zmm22, zmm21, xmm18
    vpandq zmm22, zmm22, zmm17
    vpaddq zmm21, zmm21, zmm22
    vpsubq zmm21, zmm21, zmm17

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm8
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm8{k1}, zmm20, zmm27

    vpabsd zmm20, zmm9
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpsrlq zmm22, zmm20, xmm18
    vpandq zmm22, zmm22, zmm17
    vpaddq zmm20, zmm20, zmm22
    vpsubq zmm20, zmm20, zmm17

    vpsrlq zmm22, zmm21, xmm18
    vpandq zmm22, zmm22, zmm17
    vpaddq zmm21, zmm21, zmm22
    vpsubq zmm21, zmm21, zmm17

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm9
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm9{k1}, zmm20, zmm27

    vpabsd zmm20, zmm10
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpsrlq zmm22, zmm20, xmm18
    vpandq zmm22, zmm22, zmm17
    vpaddq zmm20, zmm20, zmm22
    vpsubq zmm20, zmm20, zmm17

    vpsrlq zmm22, zmm21, xmm18
    vpandq zmm22, zmm22, zmm17
    vpaddq zmm21, zmm21, zmm22
    vpsubq zmm21, zmm21, zmm17

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm10
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm10{k1}, zmm20, zmm27

    vpabsd zmm20, zmm11
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpsrlq zmm22, zmm20, xmm18
    vpandq zmm22, zmm22, zmm17
    vpaddq zmm20, zmm20, zmm22
    vpsubq zmm20, zmm20, zmm17

    vpsrlq zmm22, zmm21, xmm18
    vpandq zmm22, zmm22, zmm17
    vpaddq zmm21, zmm21, zmm22
    vpsubq zmm21, zmm21, zmm17

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm11
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm11{k1}, zmm20, zmm27

    vpabsd zmm20, zmm12
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpsrlq zmm22, zmm20, xmm18
    vpandq zmm22, zmm22, zmm17
    vpaddq zmm20, zmm20, zmm22
    vpsubq zmm20, zmm20, zmm17

    vpsrlq zmm22, zmm21, xmm18
    vpandq zmm22, zmm22, zmm17
    vpaddq zmm21, zmm21, zmm22
    vpsubq zmm21, zmm21, zmm17

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm12
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm12{k1}, zmm20, zmm27

    vpabsd zmm20, zmm13
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpsrlq zmm22, zmm20, xmm18
    vpandq zmm22, zmm22, zmm17
    vpaddq zmm20, zmm20, zmm22
    vpsubq zmm20, zmm20, zmm17

    vpsrlq zmm22, zmm21, xmm18
    vpandq zmm22, zmm22, zmm17
    vpaddq zmm21, zmm21, zmm22
    vpsubq zmm21, zmm21, zmm17

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm13
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm13{k1}, zmm20, zmm27

    vpabsd zmm20, zmm14
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpsrlq zmm22, zmm20, xmm18
    vpandq zmm22, zmm22, zmm17
    vpaddq zmm20, zmm20, zmm22
    vpsubq zmm20, zmm20, zmm17

    vpsrlq zmm22, zmm21, xmm18
    vpandq zmm22, zmm22, zmm17
    vpaddq zmm21, zmm21, zmm22
    vpsubq zmm21, zmm21, zmm17

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm14
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm14{k1}, zmm20, zmm27

    vpabsd zmm20, zmm15
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpsrlq zmm22, zmm20, xmm18
    vpandq zmm22, zmm22, zmm17
    vpaddq zmm20, zmm20, zmm22
    vpsubq zmm20, zmm20, zmm17

    vpsrlq zmm22, zmm21, xmm18
    vpandq zmm22, zmm22, zmm17
    vpaddq zmm21, zmm21, zmm22
    vpsubq zmm21, zmm21, zmm17

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm15
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm15{k1}, zmm20, zmm27

    jmp non_linear_loop

q_scale_rounding_odd:

    vpabsd zmm20, zmm0
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpsrlq zmm22, zmm20, xmm18
    vpandq zmm22, zmm22, zmm17
    vpsubq zmm20, zmm20, zmm22

    vpsrlq zmm22, zmm21, xmm18
    vpandq zmm22, zmm22, zmm17
    vpsubq zmm21, zmm21, zmm22

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm0
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm0{k1}, zmm20, zmm27

    vpabsd zmm20, zmm1
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpsrlq zmm22, zmm20, xmm18
    vpandq zmm22, zmm22, zmm17
    vpsubq zmm20, zmm20, zmm22

    vpsrlq zmm22, zmm21, xmm18
    vpandq zmm22, zmm22, zmm17
    vpsubq zmm21, zmm21, zmm22

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm1
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm1{k1}, zmm20, zmm27

    vpabsd zmm20, zmm2
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpsrlq zmm22, zmm20, xmm18
    vpandq zmm22, zmm22, zmm17
    vpsubq zmm20, zmm20, zmm22

    vpsrlq zmm22, zmm21, xmm18
    vpandq zmm22, zmm22, zmm17
    vpsubq zmm21, zmm21, zmm22

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm2
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm2{k1}, zmm20, zmm27

    vpabsd zmm20, zmm3
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpsrlq zmm22, zmm20, xmm18
    vpandq zmm22, zmm22, zmm17
    vpsubq zmm20, zmm20, zmm22

    vpsrlq zmm22, zmm21, xmm18
    vpandq zmm22, zmm22, zmm17
    vpsubq zmm21, zmm21, zmm22

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm3
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm3{k1}, zmm20, zmm27

    vpabsd zmm20, zmm4
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpsrlq zmm22, zmm20, xmm18
    vpandq zmm22, zmm22, zmm17
    vpsubq zmm20, zmm20, zmm22

    vpsrlq zmm22, zmm21, xmm18
    vpandq zmm22, zmm22, zmm17
    vpsubq zmm21, zmm21, zmm22

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm4
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm4{k1}, zmm20, zmm27

    vpabsd zmm20, zmm5
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpsrlq zmm22, zmm20, xmm18
    vpandq zmm22, zmm22, zmm17
    vpsubq zmm20, zmm20, zmm22

    vpsrlq zmm22, zmm21, xmm18
    vpandq zmm22, zmm22, zmm17
    vpsubq zmm21, zmm21, zmm22

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm5
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm5{k1}, zmm20, zmm27

    vpabsd zmm20, zmm6
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpsrlq zmm22, zmm20, xmm18
    vpandq zmm22, zmm22, zmm17
    vpsubq zmm20, zmm20, zmm22

    vpsrlq zmm22, zmm21, xmm18
    vpandq zmm22, zmm22, zmm17
    vpsubq zmm21, zmm21, zmm22

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm6
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm6{k1}, zmm20, zmm27

    vpabsd zmm20, zmm7
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpsrlq zmm22, zmm20, xmm18
    vpandq zmm22, zmm22, zmm17
    vpsubq zmm20, zmm20, zmm22

    vpsrlq zmm22, zmm21, xmm18
    vpandq zmm22, zmm22, zmm17
    vpsubq zmm21, zmm21, zmm22

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm7
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm7{k1}, zmm20, zmm27

    vpabsd zmm20, zmm8
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpsrlq zmm22, zmm20, xmm18
    vpandq zmm22, zmm22, zmm17
    vpsubq zmm20, zmm20, zmm22

    vpsrlq zmm22, zmm21, xmm18
    vpandq zmm22, zmm22, zmm17
    vpsubq zmm21, zmm21, zmm22

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm8
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm8{k1}, zmm20, zmm27

    vpabsd zmm20, zmm9
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpsrlq zmm22, zmm20, xmm18
    vpandq zmm22, zmm22, zmm17
    vpsubq zmm20, zmm20, zmm22

    vpsrlq zmm22, zmm21, xmm18
    vpandq zmm22, zmm22, zmm17
    vpsubq zmm21, zmm21, zmm22

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm9
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm9{k1}, zmm20, zmm27

    vpabsd zmm20, zmm10
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpsrlq zmm22, zmm20, xmm18
    vpandq zmm22, zmm22, zmm17
    vpsubq zmm20, zmm20, zmm22

    vpsrlq zmm22, zmm21, xmm18
    vpandq zmm22, zmm22, zmm17
    vpsubq zmm21, zmm21, zmm22

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm10
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm10{k1}, zmm20, zmm27

    vpabsd zmm20, zmm11
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpsrlq zmm22, zmm20, xmm18
    vpandq zmm22, zmm22, zmm17
    vpsubq zmm20, zmm20, zmm22

    vpsrlq zmm22, zmm21, xmm18
    vpandq zmm22, zmm22, zmm17
    vpsubq zmm21, zmm21, zmm22

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm11
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm11{k1}, zmm20, zmm27

    vpabsd zmm20, zmm12
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpsrlq zmm22, zmm20, xmm18
    vpandq zmm22, zmm22, zmm17
    vpsubq zmm20, zmm20, zmm22

    vpsrlq zmm22, zmm21, xmm18
    vpandq zmm22, zmm22, zmm17
    vpsubq zmm21, zmm21, zmm22

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm12
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm12{k1}, zmm20, zmm27

    vpabsd zmm20, zmm13
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpsrlq zmm22, zmm20, xmm18
    vpandq zmm22, zmm22, zmm17
    vpsubq zmm20, zmm20, zmm22

    vpsrlq zmm22, zmm21, xmm18
    vpandq zmm22, zmm22, zmm17
    vpsubq zmm21, zmm21, zmm22

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm13
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm13{k1}, zmm20, zmm27

    vpabsd zmm20, zmm14
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpsrlq zmm22, zmm20, xmm18
    vpandq zmm22, zmm22, zmm17
    vpsubq zmm20, zmm20, zmm22

    vpsrlq zmm22, zmm21, xmm18
    vpandq zmm22, zmm22, zmm17
    vpsubq zmm21, zmm21, zmm22

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm14
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm14{k1}, zmm20, zmm27

    vpabsd zmm20, zmm15
    vpsrldq zmm21, zmm20, 4
    vpmuldq zmm20, zmm20, zmm16
    vpmuldq zmm21, zmm21, zmm16

    vpsrlq zmm22, zmm20, xmm18
    vpandq zmm22, zmm22, zmm17
    vpsubq zmm20, zmm20, zmm22

    vpsrlq zmm22, zmm21, xmm18
    vpandq zmm22, zmm22, zmm17
    vpsubq zmm21, zmm21, zmm22

    vpaddq zmm20, zmm20, zmm19
    vpaddq zmm21, zmm21, zmm19

    vpsrlq zmm20, zmm20, xmm18
    vpsrlq zmm21, zmm21, xmm18

    vpslldq zmm21, zmm21, 4
    vpblendmd zmm20{k7}, zmm21, zmm20

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm15
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm15{k1}, zmm20, zmm27

    jmp non_linear_loop

q_shl:
    mov eax, [rdi + 8]
    vmovd xmm16, eax
    vpbroadcastd zmm16, xmm16
    vpsllvd zmm0, zmm0, zmm16
    vpsllvd zmm1, zmm1, zmm16
    vpsllvd zmm2, zmm2, zmm16
    vpsllvd zmm3, zmm3, zmm16
    vpsllvd zmm4, zmm4, zmm16
    vpsllvd zmm5, zmm5, zmm16
    vpsllvd zmm6, zmm6, zmm16
    vpsllvd zmm7, zmm7, zmm16
    vpsllvd zmm8, zmm8, zmm16
    vpsllvd zmm9, zmm9, zmm16
    vpsllvd zmm10, zmm10, zmm16
    vpsllvd zmm11, zmm11, zmm16
    vpsllvd zmm12, zmm12, zmm16
    vpsllvd zmm13, zmm13, zmm16
    vpsllvd zmm14, zmm14, zmm16
    vpsllvd zmm15, zmm15, zmm16

    jmp non_linear_loop

q_shr:
    mov r8, [rdi + 16]

    mov eax, 1
    vmovd xmm16, eax
    vpbroadcastd zmm16, xmm16

    mov eax, [rdi + 8]
    vmovd xmm17, eax
    vpbroadcastd zmm17, xmm17

    mov ebx, 1
    mov cl, al
    sub cl, 1
    sal ebx, cl
    vmovd xmm18, ebx
    vpbroadcastd zmm18, xmm18

    vpxorq zmm19, zmm19, zmm19

    cmp r8, 1
    je q_shr_rounding_zero
    cmp r8, 2
    je q_shr_rounding_away
    cmp r8, 3
    je q_shr_rounding_minus_inf
    cmp r8, 4
    je q_shr_rounding_plus_inf
    cmp r8, 5
    je q_shr_rounding_even
    cmp r8, 6
    je q_shr_rounding_odd

    jmp unsupported

q_shr_rounding_zero:

    vpabsd zmm20, zmm0
    vpsubd zmm20, zmm20, zmm16
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm0
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm0{k1}, zmm20, zmm27

    vpabsd zmm20, zmm1
    vpsubd zmm20, zmm20, zmm16
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm1
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm1{k1}, zmm20, zmm27

    vpabsd zmm20, zmm2
    vpsubd zmm20, zmm20, zmm16
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm2
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm2{k1}, zmm20, zmm27

    vpabsd zmm20, zmm3
    vpsubd zmm20, zmm20, zmm16
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm3
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm3{k1}, zmm20, zmm27

    vpabsd zmm20, zmm4
    vpsubd zmm20, zmm20, zmm16
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm4
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm4{k1}, zmm20, zmm27

    vpabsd zmm20, zmm5
    vpsubd zmm20, zmm20, zmm16
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm5
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm5{k1}, zmm20, zmm27

    vpabsd zmm20, zmm6
    vpsubd zmm20, zmm20, zmm16
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm6
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm6{k1}, zmm20, zmm27

    vpabsd zmm20, zmm7
    vpsubd zmm20, zmm20, zmm16
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm7
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm7{k1}, zmm20, zmm27

    vpabsd zmm20, zmm8
    vpsubd zmm20, zmm20, zmm16
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm8
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm8{k1}, zmm20, zmm27

    vpabsd zmm20, zmm9
    vpsubd zmm20, zmm20, zmm16
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm9
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm9{k1}, zmm20, zmm27

    vpabsd zmm20, zmm10
    vpsubd zmm20, zmm20, zmm16
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm10
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm10{k1}, zmm20, zmm27

    vpabsd zmm20, zmm11
    vpsubd zmm20, zmm20, zmm16
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm11
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm11{k1}, zmm20, zmm27

    vpabsd zmm20, zmm12
    vpsubd zmm20, zmm20, zmm16
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm12
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm12{k1}, zmm20, zmm27

    vpabsd zmm20, zmm13
    vpsubd zmm20, zmm20, zmm16
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm13
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm13{k1}, zmm20, zmm27

    vpabsd zmm20, zmm14
    vpsubd zmm20, zmm20, zmm16
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm14
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm14{k1}, zmm20, zmm27

    vpabsd zmm20, zmm15
    vpsubd zmm20, zmm20, zmm16
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm15
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm15{k1}, zmm20, zmm27

    jmp non_linear_loop

q_shr_rounding_away:

    vpabsd zmm20, zmm0
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm0
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm0{k1}, zmm20, zmm27

    vpabsd zmm20, zmm1
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm1
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm1{k1}, zmm20, zmm27

    vpabsd zmm20, zmm2
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm2
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm2{k1}, zmm20, zmm27

    vpabsd zmm20, zmm3
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm3
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm3{k1}, zmm20, zmm27

    vpabsd zmm20, zmm4
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm4
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm4{k1}, zmm20, zmm27

    vpabsd zmm20, zmm5
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm5
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm5{k1}, zmm20, zmm27

    vpabsd zmm20, zmm6
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm6
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm6{k1}, zmm20, zmm27

    vpabsd zmm20, zmm7
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm7
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm7{k1}, zmm20, zmm27

    vpabsd zmm20, zmm8
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm8
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm8{k1}, zmm20, zmm27

    vpabsd zmm20, zmm9
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm9
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm9{k1}, zmm20, zmm27

    vpabsd zmm20, zmm10
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm10
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm10{k1}, zmm20, zmm27

    vpabsd zmm20, zmm11
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm11
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm11{k1}, zmm20, zmm27

    vpabsd zmm20, zmm12
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm12
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm12{k1}, zmm20, zmm27

    vpabsd zmm20, zmm13
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm13
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm13{k1}, zmm20, zmm27

    vpabsd zmm20, zmm14
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm14
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm14{k1}, zmm20, zmm27

    vpabsd zmm20, zmm15
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm15
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm15{k1}, zmm20, zmm27

    jmp non_linear_loop

q_shr_rounding_minus_inf:

    vpsubd zmm0, zmm0, zmm16
    vpaddd zmm0, zmm0, zmm18
    vpsravd zmm0, zmm0, zmm17

    vpsubd zmm1, zmm1, zmm16
    vpaddd zmm1, zmm1, zmm18
    vpsravd zmm1, zmm1, zmm17

    vpsubd zmm2, zmm2, zmm16
    vpaddd zmm2, zmm2, zmm18
    vpsravd zmm2, zmm2, zmm17

    vpsubd zmm3, zmm3, zmm16
    vpaddd zmm3, zmm3, zmm18
    vpsravd zmm3, zmm3, zmm17

    vpsubd zmm4, zmm4, zmm16
    vpaddd zmm4, zmm4, zmm18
    vpsravd zmm4, zmm4, zmm17

    vpsubd zmm5, zmm5, zmm16
    vpaddd zmm5, zmm5, zmm18
    vpsravd zmm5, zmm5, zmm17

    vpsubd zmm6, zmm6, zmm16
    vpaddd zmm6, zmm6, zmm18
    vpsravd zmm6, zmm6, zmm17

    vpsubd zmm7, zmm7, zmm16
    vpaddd zmm7, zmm7, zmm18
    vpsravd zmm7, zmm7, zmm17

    vpsubd zmm8, zmm8, zmm16
    vpaddd zmm8, zmm8, zmm18
    vpsravd zmm8, zmm8, zmm17

    vpsubd zmm9, zmm9, zmm16
    vpaddd zmm9, zmm9, zmm18
    vpsravd zmm9, zmm9, zmm17

    vpsubd zmm10, zmm10, zmm16
    vpaddd zmm10, zmm10, zmm18
    vpsravd zmm10, zmm10, zmm17

    vpsubd zmm11, zmm11, zmm16
    vpaddd zmm11, zmm11, zmm18
    vpsravd zmm11, zmm11, zmm17

    vpsubd zmm12, zmm12, zmm16
    vpaddd zmm12, zmm12, zmm18
    vpsravd zmm12, zmm12, zmm17

    vpsubd zmm13, zmm13, zmm16
    vpaddd zmm13, zmm13, zmm18
    vpsravd zmm13, zmm13, zmm17

    vpsubd zmm14, zmm14, zmm16
    vpaddd zmm14, zmm14, zmm18
    vpsravd zmm14, zmm14, zmm17

    vpsubd zmm15, zmm15, zmm16
    vpaddd zmm15, zmm15, zmm18
    vpsravd zmm15, zmm15, zmm17

    jmp non_linear_loop

q_shr_rounding_plus_inf:

    vpaddd zmm0, zmm0, zmm18
    vpsravd zmm0, zmm0, zmm17

    vpaddd zmm1, zmm1, zmm18
    vpsravd zmm1, zmm1, zmm17

    vpaddd zmm2, zmm2, zmm18
    vpsravd zmm2, zmm2, zmm17

    vpaddd zmm3, zmm3, zmm18
    vpsravd zmm3, zmm3, zmm17

    vpaddd zmm4, zmm4, zmm18
    vpsravd zmm4, zmm4, zmm17

    vpaddd zmm5, zmm5, zmm18
    vpsravd zmm5, zmm5, zmm17

    vpaddd zmm6, zmm6, zmm18
    vpsravd zmm6, zmm6, zmm17

    vpaddd zmm7, zmm7, zmm18
    vpsravd zmm7, zmm7, zmm17

    vpaddd zmm8, zmm8, zmm18
    vpsravd zmm8, zmm8, zmm17

    vpaddd zmm9, zmm9, zmm18
    vpsravd zmm9, zmm9, zmm17

    vpaddd zmm10, zmm10, zmm18
    vpsravd zmm10, zmm10, zmm17

    vpaddd zmm11, zmm11, zmm18
    vpsravd zmm11, zmm11, zmm17

    vpaddd zmm12, zmm12, zmm18
    vpsravd zmm12, zmm12, zmm17

    vpaddd zmm13, zmm13, zmm18
    vpsravd zmm13, zmm13, zmm17

    vpaddd zmm14, zmm14, zmm18
    vpsravd zmm14, zmm14, zmm17

    vpaddd zmm15, zmm15, zmm18
    vpsravd zmm15, zmm15, zmm17

    jmp non_linear_loop

q_shr_rounding_even:

    vpabsd zmm20, zmm0
    vpsravd zmm21, zmm20, zmm17
    vpandq zmm21, zmm21, zmm16
    vpsubd zmm21, zmm21, zmm16
    vpaddd zmm20, zmm20, zmm21
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm0
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm0{k1}, zmm20, zmm27

    vpabsd zmm20, zmm1
    vpsravd zmm21, zmm20, zmm17
    vpandq zmm21, zmm21, zmm16
    vpsubd zmm21, zmm21, zmm16
    vpaddd zmm20, zmm20, zmm21
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm1
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm1{k1}, zmm20, zmm27

    vpabsd zmm20, zmm2
    vpsravd zmm21, zmm20, zmm17
    vpandq zmm21, zmm21, zmm16
    vpsubd zmm21, zmm21, zmm16
    vpaddd zmm20, zmm20, zmm21
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm2
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm2{k1}, zmm20, zmm27

    vpabsd zmm20, zmm3
    vpsravd zmm21, zmm20, zmm17
    vpandq zmm21, zmm21, zmm16
    vpsubd zmm21, zmm21, zmm16
    vpaddd zmm20, zmm20, zmm21
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm3
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm3{k1}, zmm20, zmm27

    vpabsd zmm20, zmm4
    vpsravd zmm21, zmm20, zmm17
    vpandq zmm21, zmm21, zmm16
    vpsubd zmm21, zmm21, zmm16
    vpaddd zmm20, zmm20, zmm21
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm4
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm4{k1}, zmm20, zmm27

    vpabsd zmm20, zmm5
    vpsravd zmm21, zmm20, zmm17
    vpandq zmm21, zmm21, zmm16
    vpsubd zmm21, zmm21, zmm16
    vpaddd zmm20, zmm20, zmm21
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm5
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm5{k1}, zmm20, zmm27

    vpabsd zmm20, zmm6
    vpsravd zmm21, zmm20, zmm17
    vpandq zmm21, zmm21, zmm16
    vpsubd zmm21, zmm21, zmm16
    vpaddd zmm20, zmm20, zmm21
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm6
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm6{k1}, zmm20, zmm27

    vpabsd zmm20, zmm7
    vpsravd zmm21, zmm20, zmm17
    vpandq zmm21, zmm21, zmm16
    vpsubd zmm21, zmm21, zmm16
    vpaddd zmm20, zmm20, zmm21
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm7
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm7{k1}, zmm20, zmm27

    vpabsd zmm20, zmm8
    vpsravd zmm21, zmm20, zmm17
    vpandq zmm21, zmm21, zmm16
    vpsubd zmm21, zmm21, zmm16
    vpaddd zmm20, zmm20, zmm21
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm8
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm8{k1}, zmm20, zmm27

    vpabsd zmm20, zmm9
    vpsravd zmm21, zmm20, zmm17
    vpandq zmm21, zmm21, zmm16
    vpsubd zmm21, zmm21, zmm16
    vpaddd zmm20, zmm20, zmm21
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm9
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm9{k1}, zmm20, zmm27

    vpabsd zmm20, zmm10
    vpsravd zmm21, zmm20, zmm17
    vpandq zmm21, zmm21, zmm16
    vpsubd zmm21, zmm21, zmm16
    vpaddd zmm20, zmm20, zmm21
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm10
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm10{k1}, zmm20, zmm27

    vpabsd zmm20, zmm11
    vpsravd zmm21, zmm20, zmm17
    vpandq zmm21, zmm21, zmm16
    vpsubd zmm21, zmm21, zmm16
    vpaddd zmm20, zmm20, zmm21
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm11
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm11{k1}, zmm20, zmm27

    vpabsd zmm20, zmm12
    vpsravd zmm21, zmm20, zmm17
    vpandq zmm21, zmm21, zmm16
    vpsubd zmm21, zmm21, zmm16
    vpaddd zmm20, zmm20, zmm21
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm12
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm12{k1}, zmm20, zmm27

    vpabsd zmm20, zmm13
    vpsravd zmm21, zmm20, zmm17
    vpandq zmm21, zmm21, zmm16
    vpsubd zmm21, zmm21, zmm16
    vpaddd zmm20, zmm20, zmm21
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm13
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm13{k1}, zmm20, zmm27

    vpabsd zmm20, zmm14
    vpsravd zmm21, zmm20, zmm17
    vpandq zmm21, zmm21, zmm16
    vpsubd zmm21, zmm21, zmm16
    vpaddd zmm20, zmm20, zmm21
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm14
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm14{k1}, zmm20, zmm27

    vpabsd zmm20, zmm15
    vpsravd zmm21, zmm20, zmm17
    vpandq zmm21, zmm21, zmm16
    vpsubd zmm21, zmm21, zmm16
    vpaddd zmm20, zmm20, zmm21
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm15
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm15{k1}, zmm20, zmm27

    jmp non_linear_loop

q_shr_rounding_odd:

    vpabsd zmm20, zmm0
    vpsravd zmm21, zmm20, zmm17
    vpandq zmm21, zmm21, zmm16
    vpsubd zmm21, zmm19, zmm21
    vpaddd zmm20, zmm20, zmm21
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm0
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm0{k1}, zmm20, zmm27

    vpabsd zmm20, zmm1
    vpsravd zmm21, zmm20, zmm17
    vpandq zmm21, zmm21, zmm16
    vpsubd zmm21, zmm19, zmm21
    vpaddd zmm20, zmm20, zmm21
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm1
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm1{k1}, zmm20, zmm27

    vpabsd zmm20, zmm2
    vpsravd zmm21, zmm20, zmm17
    vpandq zmm21, zmm21, zmm16
    vpsubd zmm21, zmm19, zmm21
    vpaddd zmm20, zmm20, zmm21
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm2
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm2{k1}, zmm20, zmm27

    vpabsd zmm20, zmm3
    vpsravd zmm21, zmm20, zmm17
    vpandq zmm21, zmm21, zmm16
    vpsubd zmm21, zmm19, zmm21
    vpaddd zmm20, zmm20, zmm21
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm3
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm3{k1}, zmm20, zmm27

    vpabsd zmm20, zmm4
    vpsravd zmm21, zmm20, zmm17
    vpandq zmm21, zmm21, zmm16
    vpsubd zmm21, zmm19, zmm21
    vpaddd zmm20, zmm20, zmm21
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm4
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm4{k1}, zmm20, zmm27

    vpabsd zmm20, zmm5
    vpsravd zmm21, zmm20, zmm17
    vpandq zmm21, zmm21, zmm16
    vpsubd zmm21, zmm19, zmm21
    vpaddd zmm20, zmm20, zmm21
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm5
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm5{k1}, zmm20, zmm27

    vpabsd zmm20, zmm6
    vpsravd zmm21, zmm20, zmm17
    vpandq zmm21, zmm21, zmm16
    vpsubd zmm21, zmm19, zmm21
    vpaddd zmm20, zmm20, zmm21
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm6
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm6{k1}, zmm20, zmm27

    vpabsd zmm20, zmm7
    vpsravd zmm21, zmm20, zmm17
    vpandq zmm21, zmm21, zmm16
    vpsubd zmm21, zmm19, zmm21
    vpaddd zmm20, zmm20, zmm21
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm7
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm7{k1}, zmm20, zmm27

    vpabsd zmm20, zmm8
    vpsravd zmm21, zmm20, zmm17
    vpandq zmm21, zmm21, zmm16
    vpsubd zmm21, zmm19, zmm21
    vpaddd zmm20, zmm20, zmm21
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm8
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm8{k1}, zmm20, zmm27

    vpabsd zmm20, zmm9
    vpsravd zmm21, zmm20, zmm17
    vpandq zmm21, zmm21, zmm16
    vpsubd zmm21, zmm19, zmm21
    vpaddd zmm20, zmm20, zmm21
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm9
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm9{k1}, zmm20, zmm27

    vpabsd zmm20, zmm10
    vpsravd zmm21, zmm20, zmm17
    vpandq zmm21, zmm21, zmm16
    vpsubd zmm21, zmm19, zmm21
    vpaddd zmm20, zmm20, zmm21
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm10
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm10{k1}, zmm20, zmm27

    vpabsd zmm20, zmm11
    vpsravd zmm21, zmm20, zmm17
    vpandq zmm21, zmm21, zmm16
    vpsubd zmm21, zmm19, zmm21
    vpaddd zmm20, zmm20, zmm21
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm11
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm11{k1}, zmm20, zmm27

    vpabsd zmm20, zmm12
    vpsravd zmm21, zmm20, zmm17
    vpandq zmm21, zmm21, zmm16
    vpsubd zmm21, zmm19, zmm21
    vpaddd zmm20, zmm20, zmm21
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm12
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm12{k1}, zmm20, zmm27

    vpabsd zmm20, zmm13
    vpsravd zmm21, zmm20, zmm17
    vpandq zmm21, zmm21, zmm16
    vpsubd zmm21, zmm19, zmm21
    vpaddd zmm20, zmm20, zmm21
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm13
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm13{k1}, zmm20, zmm27

    vpabsd zmm20, zmm14
    vpsravd zmm21, zmm20, zmm17
    vpandq zmm21, zmm21, zmm16
    vpsubd zmm21, zmm19, zmm21
    vpaddd zmm20, zmm20, zmm21
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm14
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm14{k1}, zmm20, zmm27

    vpabsd zmm20, zmm15
    vpsravd zmm21, zmm20, zmm17
    vpandq zmm21, zmm21, zmm16
    vpsubd zmm21, zmm19, zmm21
    vpaddd zmm20, zmm20, zmm21
    vpaddd zmm20, zmm20, zmm18
    vpsravd zmm20, zmm20, zmm17

    vpxorq zmm26, zmm26, zmm26
    vpcmpgtd k1, zmm26, zmm15
    vpsubd zmm27, zmm26, zmm20
    vpblendmd zmm15{k1}, zmm20, zmm27

    jmp non_linear_loop



store:
    mov r8, [rdi + 8]
    mov rsi, [rdi + 16]
    mov rdx, [rdi + 24]
    mov rcx, [rdi + 32]

    cmp rcx, 4
    je store_strides_i32


    cmp rdx, 1
    je store_strides_i8_row_contig



    mov r10, r8

    vextracti32x4 xmm20, zmm0, 0

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm0, 1

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm0, 2

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm0, 3

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    add r8, rsi

    mov r10, r8

    vextracti32x4 xmm20, zmm1, 0

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm1, 1

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm1, 2

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm1, 3

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    add r8, rsi

    mov r10, r8

    vextracti32x4 xmm20, zmm2, 0

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm2, 1

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm2, 2

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm2, 3

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    add r8, rsi

    mov r10, r8

    vextracti32x4 xmm20, zmm3, 0

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm3, 1

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm3, 2

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm3, 3

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    add r8, rsi

    mov r10, r8

    vextracti32x4 xmm20, zmm4, 0

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm4, 1

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm4, 2

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm4, 3

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    add r8, rsi

    mov r10, r8

    vextracti32x4 xmm20, zmm5, 0

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm5, 1

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm5, 2

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm5, 3

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    add r8, rsi

    mov r10, r8

    vextracti32x4 xmm20, zmm6, 0

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm6, 1

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm6, 2

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm6, 3

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    add r8, rsi

    mov r10, r8

    vextracti32x4 xmm20, zmm7, 0

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm7, 1

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm7, 2

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm7, 3

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    add r8, rsi

    mov r10, r8

    vextracti32x4 xmm20, zmm8, 0

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm8, 1

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm8, 2

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm8, 3

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    add r8, rsi

    mov r10, r8

    vextracti32x4 xmm20, zmm9, 0

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm9, 1

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm9, 2

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm9, 3

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    add r8, rsi

    mov r10, r8

    vextracti32x4 xmm20, zmm10, 0

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm10, 1

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm10, 2

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm10, 3

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    add r8, rsi

    mov r10, r8

    vextracti32x4 xmm20, zmm11, 0

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm11, 1

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm11, 2

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm11, 3

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    add r8, rsi

    mov r10, r8

    vextracti32x4 xmm20, zmm12, 0

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm12, 1

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm12, 2

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm12, 3

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    add r8, rsi

    mov r10, r8

    vextracti32x4 xmm20, zmm13, 0

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm13, 1

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm13, 2

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm13, 3

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    add r8, rsi

    mov r10, r8

    vextracti32x4 xmm20, zmm14, 0

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm14, 1

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm14, 2

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm14, 3

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    add r8, rsi

    mov r10, r8

    vextracti32x4 xmm20, zmm15, 0

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm15, 1

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm15, 2

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    vextracti32x4 xmm20, zmm15, 3

    vpextrd ebx, xmm20, 0
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov byte ptr [r10], bl
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov byte ptr [r10], bl
    add r10, rdx

    add r8, rsi

    jmp non_linear_loop

store_strides_i8_row_contig:


    vpmovdb [r8], zmm0
    add r8, rsi

    vpmovdb [r8], zmm1
    add r8, rsi

    vpmovdb [r8], zmm2
    add r8, rsi

    vpmovdb [r8], zmm3
    add r8, rsi

    vpmovdb [r8], zmm4
    add r8, rsi

    vpmovdb [r8], zmm5
    add r8, rsi

    vpmovdb [r8], zmm6
    add r8, rsi

    vpmovdb [r8], zmm7
    add r8, rsi

    vpmovdb [r8], zmm8
    add r8, rsi

    vpmovdb [r8], zmm9
    add r8, rsi

    vpmovdb [r8], zmm10
    add r8, rsi

    vpmovdb [r8], zmm11
    add r8, rsi

    vpmovdb [r8], zmm12
    add r8, rsi

    vpmovdb [r8], zmm13
    add r8, rsi

    vpmovdb [r8], zmm14
    add r8, rsi

    vpmovdb [r8], zmm15
    add r8, rsi

    jmp non_linear_loop

store_strides_i32:
    cmp rdx, 4
    je store_strides_i32_row_contig



    mov r10, r8
    vextracti32x4 xmm20, zmm0, 0

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm0, 1

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm0, 2

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm0, 3

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    add r8, rsi

    mov r10, r8
    vextracti32x4 xmm20, zmm1, 0

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm1, 1

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm1, 2

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm1, 3

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    add r8, rsi

    mov r10, r8
    vextracti32x4 xmm20, zmm2, 0

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm2, 1

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm2, 2

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm2, 3

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    add r8, rsi

    mov r10, r8
    vextracti32x4 xmm20, zmm3, 0

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm3, 1

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm3, 2

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm3, 3

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    add r8, rsi

    mov r10, r8
    vextracti32x4 xmm20, zmm4, 0

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm4, 1

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm4, 2

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm4, 3

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    add r8, rsi

    mov r10, r8
    vextracti32x4 xmm20, zmm5, 0

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm5, 1

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm5, 2

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm5, 3

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    add r8, rsi

    mov r10, r8
    vextracti32x4 xmm20, zmm6, 0

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm6, 1

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm6, 2

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm6, 3

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    add r8, rsi

    mov r10, r8
    vextracti32x4 xmm20, zmm7, 0

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm7, 1

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm7, 2

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm7, 3

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    add r8, rsi

    mov r10, r8
    vextracti32x4 xmm20, zmm8, 0

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm8, 1

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm8, 2

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm8, 3

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    add r8, rsi

    mov r10, r8
    vextracti32x4 xmm20, zmm9, 0

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm9, 1

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm9, 2

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm9, 3

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    add r8, rsi

    mov r10, r8
    vextracti32x4 xmm20, zmm10, 0

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm10, 1

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm10, 2

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm10, 3

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    add r8, rsi

    mov r10, r8
    vextracti32x4 xmm20, zmm11, 0

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm11, 1

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm11, 2

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm11, 3

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    add r8, rsi

    mov r10, r8
    vextracti32x4 xmm20, zmm12, 0

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm12, 1

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm12, 2

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm12, 3

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    add r8, rsi

    mov r10, r8
    vextracti32x4 xmm20, zmm13, 0

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm13, 1

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm13, 2

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm13, 3

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    add r8, rsi

    mov r10, r8
    vextracti32x4 xmm20, zmm14, 0

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm14, 1

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm14, 2

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm14, 3

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    add r8, rsi

    mov r10, r8
    vextracti32x4 xmm20, zmm15, 0

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm15, 1

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm15, 2

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    vextracti32x4 xmm20, zmm15, 3

    vpextrd ebx, xmm20, 0
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 1
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 2
    mov dword ptr [r10], ebx
    add r10, rdx

    vpextrd ebx, xmm20, 3
    mov dword ptr [r10], ebx
    add r10, rdx

    add r8, rsi

    jmp non_linear_loop

store_strides_i32_row_contig:



    vmovdqu32 [r8], zmm0
    add r8, rsi

    vmovdqu32 [r8], zmm1
    add r8, rsi

    vmovdqu32 [r8], zmm2
    add r8, rsi

    vmovdqu32 [r8], zmm3
    add r8, rsi

    vmovdqu32 [r8], zmm4
    add r8, rsi

    vmovdqu32 [r8], zmm5
    add r8, rsi

    vmovdqu32 [r8], zmm6
    add r8, rsi

    vmovdqu32 [r8], zmm7
    add r8, rsi

    vmovdqu32 [r8], zmm8
    add r8, rsi

    vmovdqu32 [r8], zmm9
    add r8, rsi

    vmovdqu32 [r8], zmm10
    add r8, rsi

    vmovdqu32 [r8], zmm11
    add r8, rsi

    vmovdqu32 [r8], zmm12
    add r8, rsi

    vmovdqu32 [r8], zmm13
    add r8, rsi

    vmovdqu32 [r8], zmm14
    add r8, rsi

    vmovdqu32 [r8], zmm15
    add r8, rsi

    jmp non_linear_loop

return:
    ldmxcsr [rsp + 4]
    add rsp, 8

    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx


    pop rsi
    pop rdi

    vmovaps xmm15, [rsp+16*9]
    vmovaps xmm14, [rsp+16*8]
    vmovaps xmm13, [rsp+16*7]
    vmovaps xmm12, [rsp+16*6]
    vmovaps xmm11, [rsp+16*5]
    vmovaps xmm10, [rsp+16*4]
    vmovaps xmm9, [rsp+16*3]
    vmovaps xmm8, [rsp+16*2]
    vmovaps xmm7, [rsp+16*1]
    vmovaps xmm6, [rsp]


    mov rsp, rbp
    pop rbp
    ret



.p2align 6
lane_offsets_64:
    .int 0, 64, 128, 192, 256, 320, 384, 448
    .int 512, 576, 640, 704, 768, 832, 896, 960

.p2align 6
lane_indices:
    .int 0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15

.p2align 6
all_ones_i32:
    .int 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1


.cfi_endproc
