# 1 "/Users/hampus/Development/voice-backport-20261114/target/v2-r8/x86_64-pc-windows-msvc/debug/build/tract-linalg/76665e3cd1c8972e/out/avx512_mmm_f32_16x12.S"
# 1 "<built-in>" 1
# 1 "<built-in>" 3
# 413 "<built-in>" 3
# 1 "<command line>" 1
# 1 "<built-in>" 2
# 1 "/Users/hampus/Development/voice-backport-20261114/target/v2-r8/x86_64-pc-windows-msvc/debug/build/tract-linalg/76665e3cd1c8972e/out/avx512_mmm_f32_16x12.S" 2





.intel_syntax noprefix
.text
.p2align 5
.globl avx512_mmm_f32_16x12_0_23_4
avx512_mmm_f32_16x12_0_23_4:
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
    vzeroall
    jmp non_linear_loop

add_mat_mul:
    mov rcx, [rdi + 24]
    mov rax, [rdi + 16]

    mov rbx, [rdi + 8]
    test rbx, rbx
    jz non_linear_loop

.align 16
main_loop_packed_packed_tail:





    vmovaps zmm15, [rax]

    vbroadcastss zmm14, dword ptr [rcx + 0 * 4]
    vfmadd231ps zmm0, zmm15, zmm14

    vbroadcastss zmm14, dword ptr [rcx + 1 * 4]
    vfmadd231ps zmm1, zmm15, zmm14

    vbroadcastss zmm14, dword ptr [rcx + 2 * 4]
    vfmadd231ps zmm2, zmm15, zmm14

    vbroadcastss zmm14, dword ptr [rcx + 3 * 4]
    vfmadd231ps zmm3, zmm15, zmm14

    vbroadcastss zmm14, dword ptr [rcx + 4 * 4]
    vfmadd231ps zmm4, zmm15, zmm14

    vbroadcastss zmm14, dword ptr [rcx + 5 * 4]
    vfmadd231ps zmm5, zmm15, zmm14

    vbroadcastss zmm14, dword ptr [rcx + 6 * 4]
    vfmadd231ps zmm6, zmm15, zmm14

    vbroadcastss zmm14, dword ptr [rcx + 7 * 4]
    vfmadd231ps zmm7, zmm15, zmm14

    vbroadcastss zmm14, dword ptr [rcx + 8 * 4]
    vfmadd231ps zmm8, zmm15, zmm14

    vbroadcastss zmm14, dword ptr [rcx + 9 * 4]
    vfmadd231ps zmm9, zmm15, zmm14

    vbroadcastss zmm14, dword ptr [rcx + 10 * 4]
    vfmadd231ps zmm10, zmm15, zmm14

    vbroadcastss zmm14, dword ptr [rcx + 11 * 4]
    vfmadd231ps zmm11, zmm15, zmm14

 add rcx, 48
 add rax, 64

 sub rbx, 1
    jnz main_loop_packed_packed_tail

    jmp non_linear_loop





scalar_min:
    vbroadcastss zmm12, dword ptr [rdi + 8]


            vminps zmm0, zmm12, zmm0

            vminps zmm1, zmm12, zmm1

            vminps zmm2, zmm12, zmm2

            vminps zmm3, zmm12, zmm3

            vminps zmm4, zmm12, zmm4

            vminps zmm5, zmm12, zmm5

            vminps zmm6, zmm12, zmm6

            vminps zmm7, zmm12, zmm7

            vminps zmm8, zmm12, zmm8

            vminps zmm9, zmm12, zmm9

            vminps zmm10, zmm12, zmm10

            vminps zmm11, zmm12, zmm11



    jmp non_linear_loop


scalar_max:
    vbroadcastss zmm12, dword ptr [rdi + 8]


            vmaxps zmm0, zmm12, zmm0

            vmaxps zmm1, zmm12, zmm1

            vmaxps zmm2, zmm12, zmm2

            vmaxps zmm3, zmm12, zmm3

            vmaxps zmm4, zmm12, zmm4

            vmaxps zmm5, zmm12, zmm5

            vmaxps zmm6, zmm12, zmm6

            vmaxps zmm7, zmm12, zmm7

            vmaxps zmm8, zmm12, zmm8

            vmaxps zmm9, zmm12, zmm9

            vmaxps zmm10, zmm12, zmm10

            vmaxps zmm11, zmm12, zmm11



    jmp non_linear_loop


scalar_add:
    vbroadcastss zmm12, dword ptr [rdi + 8]


            vaddps zmm0, zmm12, zmm0

            vaddps zmm1, zmm12, zmm1

            vaddps zmm2, zmm12, zmm2

            vaddps zmm3, zmm12, zmm3

            vaddps zmm4, zmm12, zmm4

            vaddps zmm5, zmm12, zmm5

            vaddps zmm6, zmm12, zmm6

            vaddps zmm7, zmm12, zmm7

            vaddps zmm8, zmm12, zmm8

            vaddps zmm9, zmm12, zmm9

            vaddps zmm10, zmm12, zmm10

            vaddps zmm11, zmm12, zmm11



    jmp non_linear_loop


scalar_mul:
    vbroadcastss zmm12, dword ptr [rdi + 8]


            vmulps zmm0, zmm12, zmm0

            vmulps zmm1, zmm12, zmm1

            vmulps zmm2, zmm12, zmm2

            vmulps zmm3, zmm12, zmm3

            vmulps zmm4, zmm12, zmm4

            vmulps zmm5, zmm12, zmm5

            vmulps zmm6, zmm12, zmm6

            vmulps zmm7, zmm12, zmm7

            vmulps zmm8, zmm12, zmm8

            vmulps zmm9, zmm12, zmm9

            vmulps zmm10, zmm12, zmm10

            vmulps zmm11, zmm12, zmm11



    jmp non_linear_loop


scalar_sub:
    vbroadcastss zmm12, dword ptr [rdi + 8]


            vsubps zmm0, zmm12, zmm0

            vsubps zmm1, zmm12, zmm1

            vsubps zmm2, zmm12, zmm2

            vsubps zmm3, zmm12, zmm3

            vsubps zmm4, zmm12, zmm4

            vsubps zmm5, zmm12, zmm5

            vsubps zmm6, zmm12, zmm6

            vsubps zmm7, zmm12, zmm7

            vsubps zmm8, zmm12, zmm8

            vsubps zmm9, zmm12, zmm9

            vsubps zmm10, zmm12, zmm10

            vsubps zmm11, zmm12, zmm11



    jmp non_linear_loop


scalar_sub_flipped:
    vbroadcastss zmm12, dword ptr [rdi + 8]


            vsubps zmm0, zmm0, zmm12

            vsubps zmm1, zmm1, zmm12

            vsubps zmm2, zmm2, zmm12

            vsubps zmm3, zmm3, zmm12

            vsubps zmm4, zmm4, zmm12

            vsubps zmm5, zmm5, zmm12

            vsubps zmm6, zmm6, zmm12

            vsubps zmm7, zmm7, zmm12

            vsubps zmm8, zmm8, zmm12

            vsubps zmm9, zmm9, zmm12

            vsubps zmm10, zmm10, zmm12

            vsubps zmm11, zmm11, zmm12



    jmp non_linear_loop


leaky_relu:


    vbroadcastss zmm15, dword ptr [rdi + 8]

    vpxorq zmm14, zmm14, zmm14


        vcmpps k1, zmm0, zmm14, 1

        vmulps zmm0 {k1}, zmm0, zmm15

        vcmpps k1, zmm1, zmm14, 1

        vmulps zmm1 {k1}, zmm1, zmm15

        vcmpps k1, zmm2, zmm14, 1

        vmulps zmm2 {k1}, zmm2, zmm15

        vcmpps k1, zmm3, zmm14, 1

        vmulps zmm3 {k1}, zmm3, zmm15

        vcmpps k1, zmm4, zmm14, 1

        vmulps zmm4 {k1}, zmm4, zmm15

        vcmpps k1, zmm5, zmm14, 1

        vmulps zmm5 {k1}, zmm5, zmm15

        vcmpps k1, zmm6, zmm14, 1

        vmulps zmm6 {k1}, zmm6, zmm15

        vcmpps k1, zmm7, zmm14, 1

        vmulps zmm7 {k1}, zmm7, zmm15

        vcmpps k1, zmm8, zmm14, 1

        vmulps zmm8 {k1}, zmm8, zmm15

        vcmpps k1, zmm9, zmm14, 1

        vmulps zmm9 {k1}, zmm9, zmm15

        vcmpps k1, zmm10, zmm14, 1

        vmulps zmm10 {k1}, zmm10, zmm15

        vcmpps k1, zmm11, zmm14, 1

        vmulps zmm11 {k1}, zmm11, zmm15



    jmp non_linear_loop

q_scale:
q_shl:
q_shr:
    jmp unsupported




per_row_min:
    mov rax, [ rdi + 8 ]





    vmovups zmm12, [rax + 0]




        vminps zmm0, zmm12, zmm0

        vminps zmm1, zmm12, zmm1

        vminps zmm2, zmm12, zmm2

        vminps zmm3, zmm12, zmm3

        vminps zmm4, zmm12, zmm4

        vminps zmm5, zmm12, zmm5

        vminps zmm6, zmm12, zmm6

        vminps zmm7, zmm12, zmm7

        vminps zmm8, zmm12, zmm8

        vminps zmm9, zmm12, zmm9

        vminps zmm10, zmm12, zmm10

        vminps zmm11, zmm12, zmm11



    jmp non_linear_loop


per_row_max:
    mov rax, [ rdi + 8 ]





    vmovups zmm12, [rax + 0]




        vmaxps zmm0, zmm12, zmm0

        vmaxps zmm1, zmm12, zmm1

        vmaxps zmm2, zmm12, zmm2

        vmaxps zmm3, zmm12, zmm3

        vmaxps zmm4, zmm12, zmm4

        vmaxps zmm5, zmm12, zmm5

        vmaxps zmm6, zmm12, zmm6

        vmaxps zmm7, zmm12, zmm7

        vmaxps zmm8, zmm12, zmm8

        vmaxps zmm9, zmm12, zmm9

        vmaxps zmm10, zmm12, zmm10

        vmaxps zmm11, zmm12, zmm11



    jmp non_linear_loop


per_row_add:
    mov rax, [ rdi + 8 ]





    vmovups zmm12, [rax + 0]




        vaddps zmm0, zmm12, zmm0

        vaddps zmm1, zmm12, zmm1

        vaddps zmm2, zmm12, zmm2

        vaddps zmm3, zmm12, zmm3

        vaddps zmm4, zmm12, zmm4

        vaddps zmm5, zmm12, zmm5

        vaddps zmm6, zmm12, zmm6

        vaddps zmm7, zmm12, zmm7

        vaddps zmm8, zmm12, zmm8

        vaddps zmm9, zmm12, zmm9

        vaddps zmm10, zmm12, zmm10

        vaddps zmm11, zmm12, zmm11



    jmp non_linear_loop


per_row_mul:
    mov rax, [ rdi + 8 ]





    vmovups zmm12, [rax + 0]




        vmulps zmm0, zmm12, zmm0

        vmulps zmm1, zmm12, zmm1

        vmulps zmm2, zmm12, zmm2

        vmulps zmm3, zmm12, zmm3

        vmulps zmm4, zmm12, zmm4

        vmulps zmm5, zmm12, zmm5

        vmulps zmm6, zmm12, zmm6

        vmulps zmm7, zmm12, zmm7

        vmulps zmm8, zmm12, zmm8

        vmulps zmm9, zmm12, zmm9

        vmulps zmm10, zmm12, zmm10

        vmulps zmm11, zmm12, zmm11



    jmp non_linear_loop


per_row_sub:
    mov rax, [ rdi + 8 ]





    vmovups zmm12, [rax + 0]




        vsubps zmm0, zmm12, zmm0

        vsubps zmm1, zmm12, zmm1

        vsubps zmm2, zmm12, zmm2

        vsubps zmm3, zmm12, zmm3

        vsubps zmm4, zmm12, zmm4

        vsubps zmm5, zmm12, zmm5

        vsubps zmm6, zmm12, zmm6

        vsubps zmm7, zmm12, zmm7

        vsubps zmm8, zmm12, zmm8

        vsubps zmm9, zmm12, zmm9

        vsubps zmm10, zmm12, zmm10

        vsubps zmm11, zmm12, zmm11



    jmp non_linear_loop


per_row_sub_flipped:
    mov rax, [ rdi + 8 ]





    vmovups zmm12, [rax + 0]




        vsubps zmm0, zmm0, zmm12

        vsubps zmm1, zmm1, zmm12

        vsubps zmm2, zmm2, zmm12

        vsubps zmm3, zmm3, zmm12

        vsubps zmm4, zmm4, zmm12

        vsubps zmm5, zmm5, zmm12

        vsubps zmm6, zmm6, zmm12

        vsubps zmm7, zmm7, zmm12

        vsubps zmm8, zmm8, zmm12

        vsubps zmm9, zmm9, zmm12

        vsubps zmm10, zmm10, zmm12

        vsubps zmm11, zmm11, zmm12



    jmp non_linear_loop





per_col_min:
    mov rax, [ rdi + 8 ]
# 749 "/Users/hampus/Development/voice-backport-20261114/target/v2-r8/x86_64-pc-windows-msvc/debug/build/tract-linalg/76665e3cd1c8972e/out/avx512_mmm_f32_16x12.S"
    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vminps zmm0, zmm12, zmm0



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vminps zmm1, zmm12, zmm1



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vminps zmm2, zmm12, zmm2



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vminps zmm3, zmm12, zmm3



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vminps zmm4, zmm12, zmm4



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vminps zmm5, zmm12, zmm5



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vminps zmm6, zmm12, zmm6



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vminps zmm7, zmm12, zmm7



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vminps zmm8, zmm12, zmm8



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vminps zmm9, zmm12, zmm9



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vminps zmm10, zmm12, zmm10



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vminps zmm11, zmm12, zmm11




    jmp non_linear_loop


per_col_max:
    mov rax, [ rdi + 8 ]
# 886 "/Users/hampus/Development/voice-backport-20261114/target/v2-r8/x86_64-pc-windows-msvc/debug/build/tract-linalg/76665e3cd1c8972e/out/avx512_mmm_f32_16x12.S"
    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vmaxps zmm0, zmm12, zmm0



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vmaxps zmm1, zmm12, zmm1



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vmaxps zmm2, zmm12, zmm2



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vmaxps zmm3, zmm12, zmm3



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vmaxps zmm4, zmm12, zmm4



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vmaxps zmm5, zmm12, zmm5



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vmaxps zmm6, zmm12, zmm6



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vmaxps zmm7, zmm12, zmm7



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vmaxps zmm8, zmm12, zmm8



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vmaxps zmm9, zmm12, zmm9



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vmaxps zmm10, zmm12, zmm10



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vmaxps zmm11, zmm12, zmm11




    jmp non_linear_loop


per_col_add:
    mov rax, [ rdi + 8 ]
# 1023 "/Users/hampus/Development/voice-backport-20261114/target/v2-r8/x86_64-pc-windows-msvc/debug/build/tract-linalg/76665e3cd1c8972e/out/avx512_mmm_f32_16x12.S"
    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vaddps zmm0, zmm12, zmm0



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vaddps zmm1, zmm12, zmm1



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vaddps zmm2, zmm12, zmm2



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vaddps zmm3, zmm12, zmm3



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vaddps zmm4, zmm12, zmm4



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vaddps zmm5, zmm12, zmm5



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vaddps zmm6, zmm12, zmm6



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vaddps zmm7, zmm12, zmm7



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vaddps zmm8, zmm12, zmm8



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vaddps zmm9, zmm12, zmm9



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vaddps zmm10, zmm12, zmm10



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vaddps zmm11, zmm12, zmm11




    jmp non_linear_loop


per_col_mul:
    mov rax, [ rdi + 8 ]
# 1160 "/Users/hampus/Development/voice-backport-20261114/target/v2-r8/x86_64-pc-windows-msvc/debug/build/tract-linalg/76665e3cd1c8972e/out/avx512_mmm_f32_16x12.S"
    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vmulps zmm0, zmm12, zmm0



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vmulps zmm1, zmm12, zmm1



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vmulps zmm2, zmm12, zmm2



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vmulps zmm3, zmm12, zmm3



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vmulps zmm4, zmm12, zmm4



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vmulps zmm5, zmm12, zmm5



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vmulps zmm6, zmm12, zmm6



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vmulps zmm7, zmm12, zmm7



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vmulps zmm8, zmm12, zmm8



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vmulps zmm9, zmm12, zmm9



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vmulps zmm10, zmm12, zmm10



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vmulps zmm11, zmm12, zmm11




    jmp non_linear_loop


per_col_sub:
    mov rax, [ rdi + 8 ]
# 1297 "/Users/hampus/Development/voice-backport-20261114/target/v2-r8/x86_64-pc-windows-msvc/debug/build/tract-linalg/76665e3cd1c8972e/out/avx512_mmm_f32_16x12.S"
    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vsubps zmm0, zmm12, zmm0



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vsubps zmm1, zmm12, zmm1



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vsubps zmm2, zmm12, zmm2



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vsubps zmm3, zmm12, zmm3



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vsubps zmm4, zmm12, zmm4



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vsubps zmm5, zmm12, zmm5



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vsubps zmm6, zmm12, zmm6



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vsubps zmm7, zmm12, zmm7



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vsubps zmm8, zmm12, zmm8



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vsubps zmm9, zmm12, zmm9



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vsubps zmm10, zmm12, zmm10



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vsubps zmm11, zmm12, zmm11




    jmp non_linear_loop


per_col_sub_flipped:
    mov rax, [ rdi + 8 ]
# 1434 "/Users/hampus/Development/voice-backport-20261114/target/v2-r8/x86_64-pc-windows-msvc/debug/build/tract-linalg/76665e3cd1c8972e/out/avx512_mmm_f32_16x12.S"
    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vsubps zmm0, zmm0, zmm12



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vsubps zmm1, zmm1, zmm12



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vsubps zmm2, zmm2, zmm12



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vsubps zmm3, zmm3, zmm12



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vsubps zmm4, zmm4, zmm12



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vsubps zmm5, zmm5, zmm12



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vsubps zmm6, zmm6, zmm12



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vsubps zmm7, zmm7, zmm12



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vsubps zmm8, zmm8, zmm12



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vsubps zmm9, zmm9, zmm12



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vsubps zmm10, zmm10, zmm12



    vbroadcastss zmm12, dword ptr [ rax ]
    add rax, 4




            vsubps zmm11, zmm11, zmm12




    jmp non_linear_loop



load_tile:
    mov r8, [rdi + 8]

        vmovups zmm0, zmmword ptr [r8 + 0]

        vmovups zmm1, zmmword ptr [r8 + 64]

        vmovups zmm2, zmmword ptr [r8 + 128]

        vmovups zmm3, zmmword ptr [r8 + 192]

        vmovups zmm4, zmmword ptr [r8 + 256]

        vmovups zmm5, zmmword ptr [r8 + 320]

        vmovups zmm6, zmmword ptr [r8 + 384]

        vmovups zmm7, zmmword ptr [r8 + 448]

        vmovups zmm8, zmmword ptr [r8 + 512]

        vmovups zmm9, zmmword ptr [r8 + 576]

        vmovups zmm10, zmmword ptr [r8 + 640]

        vmovups zmm11, zmmword ptr [r8 + 704]


    jmp non_linear_loop

add_unicast:

    mov r10, [rdi + 8]
    mov rsi, [rdi + 16]
    mov rbx, [rdi + 24]

    mov eax, 0


    pinsrd xmm14, eax, 0
    add eax, esi

    pinsrd xmm14, eax, 1
    add eax, esi

    pinsrd xmm14, eax, 2
    add eax, esi

    pinsrd xmm14, eax, 3
    add eax, esi


    pinsrd xmm15, eax, 0
    add eax, esi

    pinsrd xmm15, eax, 1
    add eax, esi

    pinsrd xmm15, eax, 2
    add eax, esi

    pinsrd xmm15, eax, 3
    add eax, esi


    pinsrd xmm12, eax, 0
    add eax, esi

    pinsrd xmm12, eax, 1
    add eax, esi

    pinsrd xmm12, eax, 2
    add eax, esi

    pinsrd xmm12, eax, 3
    add eax, esi


    pinsrd xmm13, eax, 0
    add eax, esi

    pinsrd xmm13, eax, 1
    add eax, esi

    pinsrd xmm13, eax, 2
    add eax, esi

    pinsrd xmm13, eax, 3
    add eax, esi


    vperm2f128 ymm14, ymm14, ymm15, 32
    vperm2f128 ymm13, ymm12, ymm13, 32
    vinsertf32x8 zmm14, zmm14, ymm13, 1


    kxnorw k1,k1,k1
    vgatherdps zmm12{k1}, [ r10 + zmm14 ]
    add r10, rbx
    vaddps zmm0, zmm0, zmm12

    kxnorw k1,k1,k1
    vgatherdps zmm12{k1}, [ r10 + zmm14 ]
    add r10, rbx
    vaddps zmm1, zmm1, zmm12

    kxnorw k1,k1,k1
    vgatherdps zmm12{k1}, [ r10 + zmm14 ]
    add r10, rbx
    vaddps zmm2, zmm2, zmm12

    kxnorw k1,k1,k1
    vgatherdps zmm12{k1}, [ r10 + zmm14 ]
    add r10, rbx
    vaddps zmm3, zmm3, zmm12

    kxnorw k1,k1,k1
    vgatherdps zmm12{k1}, [ r10 + zmm14 ]
    add r10, rbx
    vaddps zmm4, zmm4, zmm12

    kxnorw k1,k1,k1
    vgatherdps zmm12{k1}, [ r10 + zmm14 ]
    add r10, rbx
    vaddps zmm5, zmm5, zmm12

    kxnorw k1,k1,k1
    vgatherdps zmm12{k1}, [ r10 + zmm14 ]
    add r10, rbx
    vaddps zmm6, zmm6, zmm12

    kxnorw k1,k1,k1
    vgatherdps zmm12{k1}, [ r10 + zmm14 ]
    add r10, rbx
    vaddps zmm7, zmm7, zmm12

    kxnorw k1,k1,k1
    vgatherdps zmm12{k1}, [ r10 + zmm14 ]
    add r10, rbx
    vaddps zmm8, zmm8, zmm12

    kxnorw k1,k1,k1
    vgatherdps zmm12{k1}, [ r10 + zmm14 ]
    add r10, rbx
    vaddps zmm9, zmm9, zmm12

    kxnorw k1,k1,k1
    vgatherdps zmm12{k1}, [ r10 + zmm14 ]
    add r10, rbx
    vaddps zmm10, zmm10, zmm12

    kxnorw k1,k1,k1
    vgatherdps zmm12{k1}, [ r10 + zmm14 ]
    add r10, rbx
    vaddps zmm11, zmm11, zmm12


    jmp non_linear_loop

add_row_col_products:
    mov rax, [ rdi + 8 ]
    mov rbx, [ rdi + 16 ]

    vmovups zmm12, zmmword ptr [rax]


    vbroadcastss zmm14, dword ptr [rbx + 0 ]
    vfmadd231ps zmm0, zmm12, zmm14

    vbroadcastss zmm14, dword ptr [rbx + 4 ]
    vfmadd231ps zmm1, zmm12, zmm14

    vbroadcastss zmm14, dword ptr [rbx + 8 ]
    vfmadd231ps zmm2, zmm12, zmm14

    vbroadcastss zmm14, dword ptr [rbx + 12 ]
    vfmadd231ps zmm3, zmm12, zmm14

    vbroadcastss zmm14, dword ptr [rbx + 16 ]
    vfmadd231ps zmm4, zmm12, zmm14

    vbroadcastss zmm14, dword ptr [rbx + 20 ]
    vfmadd231ps zmm5, zmm12, zmm14

    vbroadcastss zmm14, dword ptr [rbx + 24 ]
    vfmadd231ps zmm6, zmm12, zmm14

    vbroadcastss zmm14, dword ptr [rbx + 28 ]
    vfmadd231ps zmm7, zmm12, zmm14

    vbroadcastss zmm14, dword ptr [rbx + 32 ]
    vfmadd231ps zmm8, zmm12, zmm14

    vbroadcastss zmm14, dword ptr [rbx + 36 ]
    vfmadd231ps zmm9, zmm12, zmm14

    vbroadcastss zmm14, dword ptr [rbx + 40 ]
    vfmadd231ps zmm10, zmm12, zmm14

    vbroadcastss zmm14, dword ptr [rbx + 44 ]
    vfmadd231ps zmm11, zmm12, zmm14

    jmp non_linear_loop

store:
    mov r8, [rdi + 8]
    mov rsi, [rdi + 16]
    mov rbx, [rdi + 24]


    lea r9, [ r8 + rbx ]
    lea r10, [ r8 + 2 * rbx ]
    lea r11, [ r10 + rbx ]



            vextractf32x4 xmm12, zmm0, 0

            vextractf32x4 xmm13, zmm1, 0

            vextractf32x4 xmm14, zmm2, 0

            vextractf32x4 xmm15, zmm3, 0



                vextractps dword ptr [r8], xmm12, 0
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 0
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 0
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 0
                add r11, rsi



                vextractps dword ptr [r8], xmm12, 1
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 1
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 1
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 1
                add r11, rsi



                vextractps dword ptr [r8], xmm12, 2
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 2
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 2
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 2
                add r11, rsi



                vextractps dword ptr [r8], xmm12, 3
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 3
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 3
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 3
                add r11, rsi




            vextractf32x4 xmm12, zmm0, 1

            vextractf32x4 xmm13, zmm1, 1

            vextractf32x4 xmm14, zmm2, 1

            vextractf32x4 xmm15, zmm3, 1



                vextractps dword ptr [r8], xmm12, 0
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 0
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 0
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 0
                add r11, rsi



                vextractps dword ptr [r8], xmm12, 1
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 1
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 1
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 1
                add r11, rsi



                vextractps dword ptr [r8], xmm12, 2
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 2
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 2
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 2
                add r11, rsi



                vextractps dword ptr [r8], xmm12, 3
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 3
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 3
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 3
                add r11, rsi




            vextractf32x4 xmm12, zmm0, 2

            vextractf32x4 xmm13, zmm1, 2

            vextractf32x4 xmm14, zmm2, 2

            vextractf32x4 xmm15, zmm3, 2



                vextractps dword ptr [r8], xmm12, 0
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 0
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 0
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 0
                add r11, rsi



                vextractps dword ptr [r8], xmm12, 1
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 1
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 1
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 1
                add r11, rsi



                vextractps dword ptr [r8], xmm12, 2
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 2
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 2
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 2
                add r11, rsi



                vextractps dword ptr [r8], xmm12, 3
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 3
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 3
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 3
                add r11, rsi




            vextractf32x4 xmm12, zmm0, 3

            vextractf32x4 xmm13, zmm1, 3

            vextractf32x4 xmm14, zmm2, 3

            vextractf32x4 xmm15, zmm3, 3



                vextractps dword ptr [r8], xmm12, 0
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 0
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 0
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 0
                add r11, rsi



                vextractps dword ptr [r8], xmm12, 1
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 1
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 1
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 1
                add r11, rsi



                vextractps dword ptr [r8], xmm12, 2
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 2
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 2
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 2
                add r11, rsi



                vextractps dword ptr [r8], xmm12, 3
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 3
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 3
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 3
                add r11, rsi




    mov r8, [rdi + 8]


    lea r8, [ r8 + 4 * rbx ]
    lea r9, [ r8 + rbx ]
    lea r10, [ r8 + 2 * rbx ]
    lea r11, [ r10 + rbx ]



            vextractf32x4 xmm12, zmm4, 0

            vextractf32x4 xmm13, zmm5, 0

            vextractf32x4 xmm14, zmm6, 0

            vextractf32x4 xmm15, zmm7, 0



                vextractps dword ptr [r8], xmm12, 0
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 0
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 0
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 0
                add r11, rsi



                vextractps dword ptr [r8], xmm12, 1
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 1
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 1
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 1
                add r11, rsi



                vextractps dword ptr [r8], xmm12, 2
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 2
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 2
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 2
                add r11, rsi



                vextractps dword ptr [r8], xmm12, 3
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 3
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 3
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 3
                add r11, rsi




            vextractf32x4 xmm12, zmm4, 1

            vextractf32x4 xmm13, zmm5, 1

            vextractf32x4 xmm14, zmm6, 1

            vextractf32x4 xmm15, zmm7, 1



                vextractps dword ptr [r8], xmm12, 0
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 0
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 0
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 0
                add r11, rsi



                vextractps dword ptr [r8], xmm12, 1
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 1
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 1
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 1
                add r11, rsi



                vextractps dword ptr [r8], xmm12, 2
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 2
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 2
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 2
                add r11, rsi



                vextractps dword ptr [r8], xmm12, 3
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 3
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 3
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 3
                add r11, rsi




            vextractf32x4 xmm12, zmm4, 2

            vextractf32x4 xmm13, zmm5, 2

            vextractf32x4 xmm14, zmm6, 2

            vextractf32x4 xmm15, zmm7, 2



                vextractps dword ptr [r8], xmm12, 0
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 0
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 0
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 0
                add r11, rsi



                vextractps dword ptr [r8], xmm12, 1
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 1
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 1
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 1
                add r11, rsi



                vextractps dword ptr [r8], xmm12, 2
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 2
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 2
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 2
                add r11, rsi



                vextractps dword ptr [r8], xmm12, 3
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 3
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 3
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 3
                add r11, rsi




            vextractf32x4 xmm12, zmm4, 3

            vextractf32x4 xmm13, zmm5, 3

            vextractf32x4 xmm14, zmm6, 3

            vextractf32x4 xmm15, zmm7, 3



                vextractps dword ptr [r8], xmm12, 0
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 0
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 0
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 0
                add r11, rsi



                vextractps dword ptr [r8], xmm12, 1
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 1
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 1
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 1
                add r11, rsi



                vextractps dword ptr [r8], xmm12, 2
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 2
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 2
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 2
                add r11, rsi



                vextractps dword ptr [r8], xmm12, 3
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 3
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 3
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 3
                add r11, rsi




        mov r8, [rdi + 8]


    lea r8, [ r8 + 8 * rbx ]
    lea r9, [ r8 + rbx ]
    lea r10, [ r8 + 2 * rbx ]
    lea r11, [ r10 + rbx ]



            vextractf32x4 xmm12, zmm8, 0

            vextractf32x4 xmm13, zmm9, 0

            vextractf32x4 xmm14, zmm10, 0

            vextractf32x4 xmm15, zmm11, 0



                vextractps dword ptr [r8], xmm12, 0
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 0
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 0
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 0
                add r11, rsi



                vextractps dword ptr [r8], xmm12, 1
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 1
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 1
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 1
                add r11, rsi



                vextractps dword ptr [r8], xmm12, 2
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 2
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 2
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 2
                add r11, rsi



                vextractps dword ptr [r8], xmm12, 3
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 3
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 3
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 3
                add r11, rsi




            vextractf32x4 xmm12, zmm8, 1

            vextractf32x4 xmm13, zmm9, 1

            vextractf32x4 xmm14, zmm10, 1

            vextractf32x4 xmm15, zmm11, 1



                vextractps dword ptr [r8], xmm12, 0
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 0
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 0
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 0
                add r11, rsi



                vextractps dword ptr [r8], xmm12, 1
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 1
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 1
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 1
                add r11, rsi



                vextractps dword ptr [r8], xmm12, 2
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 2
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 2
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 2
                add r11, rsi



                vextractps dword ptr [r8], xmm12, 3
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 3
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 3
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 3
                add r11, rsi




            vextractf32x4 xmm12, zmm8, 2

            vextractf32x4 xmm13, zmm9, 2

            vextractf32x4 xmm14, zmm10, 2

            vextractf32x4 xmm15, zmm11, 2



                vextractps dword ptr [r8], xmm12, 0
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 0
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 0
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 0
                add r11, rsi



                vextractps dword ptr [r8], xmm12, 1
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 1
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 1
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 1
                add r11, rsi



                vextractps dword ptr [r8], xmm12, 2
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 2
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 2
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 2
                add r11, rsi



                vextractps dword ptr [r8], xmm12, 3
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 3
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 3
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 3
                add r11, rsi




            vextractf32x4 xmm12, zmm8, 3

            vextractf32x4 xmm13, zmm9, 3

            vextractf32x4 xmm14, zmm10, 3

            vextractf32x4 xmm15, zmm11, 3



                vextractps dword ptr [r8], xmm12, 0
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 0
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 0
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 0
                add r11, rsi



                vextractps dword ptr [r8], xmm12, 1
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 1
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 1
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 1
                add r11, rsi



                vextractps dword ptr [r8], xmm12, 2
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 2
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 2
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 2
                add r11, rsi



                vextractps dword ptr [r8], xmm12, 3
                add r8, rsi

                vextractps dword ptr [r9], xmm13, 3
                add r9, rsi

                vextractps dword ptr [r10], xmm14, 3
                add r10, rsi

                vextractps dword ptr [r11], xmm15, 3
                add r11, rsi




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


.cfi_endproc
