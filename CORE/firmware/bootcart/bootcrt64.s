; The boot cartridge in C64 mode: an 8K cartridge at $8000 (EXROM low), so the C128 comes up
; in C64 mode and the cartridge has the machine before BASIC. The firmware (net/rest_runners.c)
; then loads the program by DMA, as the Ultimate's dma_load does.
;
; Handshake in $02: the firmware writes $40 (go on); the cartridge writes $01 (DMA now) and
; waits; the firmware writes $00 (loaded). Then the cartridge writes $40 to $DFFF (off) and runs.
; Parameters at $0172-$0185, written before the reset: runcode, device, name length, name.
;
; Not ported: tape, the U64's VIC sync and $DFFE trigger, and the reset of a stale cartridge
; ($02 bit 7 clear): on a C128 the KERNAL's switch to C64 mode leaves $A9 in $02.
;
; Ported from the 1541 Ultimate firmware (github.com/GideonZ/1541ultimate), software/6502/
; bootcrt.tas: Copyright (c) 2011 Daniel Kahlin, additions by Gideon Zweijtzer and Wilfred
; Bos; GPL v3 as this core; changed for c128Mega65 in 2026.

flag_zp = $02
runcode = $0172
device  = $0173
namelen = $0174
name    = $0175

RUNCODE_RUN_BIT   = %00000010
RUNCODE_JUMP_BIT  = %00000100

        .segment "ROM"

; --- the cartridge header --------------------------------------------------------------------
        .word   cold_start
        .word   warm_start
        .byte   'C'|$80, 'B'|$80, 'M'|$80, '8', '0'
        .byte   0, "Ultimate Boot Cartridge / TLR", 0

cold_start:
        sei
        cld
        ldx     #$ff
        txs
        jmp     main_start

; NMI: acknowledge and return
warm_start:
        bit     $dd0d
        pla
        tay
        pla
        tax
        pla
        rti

; --- the KERNAL's and BASIC's start, then the load ------------------------------------------
main_start:
        jsr     $fda3                   ; IOINIT
        jsr     clone_fd50
        jsr     clone_fd15

        lda     runcode
        and     #RUNCODE_JUMP_BIT
        bne     start_jump

        jsr     $ff5b                   ; screen init
        jsr     $e51b
        jsr     $ff5e
        jsr     $e453                   ; BASIC vectors
        jsr     $e3bf                   ; BASIC storage
        jsr     $e422                   ; start message, NEW

        jsr     wait_cart_ready
        bit     runcode                 ; the real bit: a disk, loaded by BASIC
        bvs     real_load

        jsr     dma_load
        jmp     after_load

; A machine-code start: the VIC's init (as $E5A0, borders and $D011 kept), then the load and
; a jump to ($AA)
start_jump:
        lda     #$03
        sta     $9a
        lda     #$00
        sta     $99
        ldx     #$2f
@vic:   cpx     #$21
        beq     @skip
        cpx     #$22
        beq     @skip
        cpx     #$12
        beq     @skip
        lda     $ecb8,x
        sta     $cfff,x
@skip:  dex
        bne     @vic

        jsr     $e51b
        jsr     $ff5e
        jsr     $e453
        jsr     $e3bf
        jsr     $e422

        jsr     wait_cart_ready
        jsr     dma_load_impl

        ldx     #jumper_end - jumper - 1
@copy:  lda     jumper,x
        sta     JUMPER,x
        dex
        bpl     @copy
        jmp     JUMPER

kbuffer:
        .byte   13, "RUN", 13
KBUFFER_LEN = * - kbuffer

extra_delay:
        ldx     #0
        ldy     #0
@loop:  dey
        bne     @loop
        dex
        bne     @loop
        rts

; LOAD"name",device,1 on the screen, RUN in the keyboard buffer: BASIC loads it
real_load:
        jsr     extra_delay
        jsr     extra_delay
        jsr     extra_delay
        jsr     extra_delay

        jsr     print_load
        lda     #145                    ; cursor up
        jsr     $ffd2
        jsr     $ffd2
        lda     #0
        sta     $d3
        sei
        ldx     #KBUFFER_LEN
        stx     $c6
@keys:  lda     kbuffer-1,x
        sta     $0277-1,x
        dex
        bne     @keys
        jmp     exit_basic

after_load:
        lda     runcode
        and     #RUNCODE_RUN_BIT
        beq     load_program

        jsr     extra_delay
        jsr     extra_delay
        jsr     extra_delay
        jsr     extra_delay
        jsr     print_run
        jmp     run_program

; --- wait until the firmware says go on ($02 bit 6) ------------------------------------------
wait_cart_ready:
        jsr     print_cr
        bit     runcode
        bpl     @wait
        lda     #<mount_msg
        ldy     #>mount_msg
        jsr     $ab1e
@wait:  bit     flag_zp
        bvc     @wait

        ldy     $d3
        beq     @ready
        lda     #$20                    ; MOUNTING... blanked
@blank: sta     ($d1),y
        dey
        bpl     @blank
        iny
        sty     $d3
@ready: lda     #<ready_msg
        ldy     #>ready_msg
        jmp     $ab1e

mount_msg:
        .byte   "MOUNTING...", 0
ready_msg:
        .byte   "READY.", 13, 0

; --- the DMA load: $02 = 1, all RAM ($01 = $34) until the firmware writes $02 = 0 ------------
dma_load:
        jsr     print_load
        jsr     print_load2
dma_load_impl:
        sei
        ldx     #DMA_LOADER_LEN
@copy:  lda     dma_loader-1,x
        sta     DMA_LOADER-1,x
        dex
        bne     @copy

        lda     #1
        ldx     #$34
        ldy     $01
        jsr     DMA_LOADER
        rts

DMA_LOADER = $0150
dma_loader:
        stx     $01
        sta     flag_zp
@wait:  lda     flag_zp
        bne     @wait
        sty     $01
        rts
DMA_LOADER_LEN = * - dma_loader

; --- the way out: Y = 0 RUN, 1 READY after a load, 2 READY ----------------------------------
exit_basic:
        ldy     #2
        .byte   $2c
load_program:
        ldy     #1
        .byte   $2c
run_program:
        ldy     #0
        sei
        ldx     #RUNNER_LEN
@copy:  lda     runner-1,x
        sta     RUNNER-1,x
        dex
        bne     @copy

        tya
        beq     @messages               ; Y = 0: RUN
        lda     #$74                    ; else to READY ($A474)
        sta     runner_runjmp+1
        lda     #$a4
        sta     runner_runjmp+2
        dey
        beq     @messages               ; Y = 1: lines relinked
        lda     #$2c                    ; Y = 2: no relink
        sta     runner_relinkjsr

@messages:
        lda     #$00                    ; no KERNAL messages for the run
        jsr     $ff90
        jsr     $ff84

        lda     #$a7                    ; the traces of a LOAD and RUN typed
        sta     $01fb
        lda     #$9c
        sta     $01fe
        lda     #$e3
        sta     $01ff
        lda     #$1a
        sta     $a1
        lda     #$a0
        sta     $c2
        lda     #$01
        sta     $c5
        sta     $cb
        lda     #$20
        sta     $ce

        ldx     #$fb                    ; as BASIC has it
        txs
        jmp     RUNNER

RUNNER = $0150
runner:
        lda     #$40
        sta     $dfff                   ; the cartridge off
        cli
        lda     #0
        sta     flag_zp
runner_relinkjsr = * - runner + RUNNER
        jsr     $a533                   ; relink
        jsr     $a659                   ; CLR
runner_runjmp = * - runner + RUNNER
        jmp     $a7ae                   ; RUN
RUNNER_LEN = * - runner

JUMPER = $0150
jumper:
        lda     #0
        sta     flag_zp
        lda     #$40
        sta     $dfff
        cli
        jmp     ($00aa)
jumper_end:

; --- the KERNAL's RAMTAS without the memory test, $02 kept ----------------------------------
clone_fd50:
        lda     #0
        tay
@clear: sta     $0003,y
        sta     $0200,y
        sta     $0300,y
        iny
        bne     @clear

        ldx     #$03
        lda     #$3c
        sta     $b2
        stx     $b3

        ldx     #$00
        ldy     #$a0
        jmp     $fd8c                   ; memory bounds

; The KERNAL's RESTOR ($FD15), RAM under the KERNAL untouched
clone_fd15:
        ldy     #$1f
@copy:  lda     $fd30,y
        sta     $0314,y
        dey
        bpl     @copy
        rts

; --- messages ---------------------------------------------------------------------------------
print_load:
        lda     #<load1_msg
        ldy     #>load1_msg
        jsr     $ab1e
        jsr     print_quote
        jsr     print_name
        jsr     print_quote
        jsr     print_comma
        ldx     device
        lda     #0
        jsr     $bdcd
        jsr     print_comma
        lda     #'1'
        jmp     $ffd2

print_load2:
        lda     #<load2_msg
        ldy     #>load2_msg
        jsr     $ab1e
        jsr     print_name
        lda     #<load3_msg
        ldy     #>load3_msg
        jmp     $ab1e

load1_msg:
        .byte   "LOAD", 0
load2_msg:
        .byte   13, 13, "SEARCHING FOR ", 0
load3_msg:
        .byte   13, "LOADING", 0

print_name:
        ldx     #0
@loop:  cpx     namelen
        beq     @done
        lda     name,x
        jsr     $ffd2
        inx
        bne     @loop
@done:  rts

print_cr:
        lda     #13
        .byte   $2c
print_quote:
        lda     #34
        .byte   $2c
print_comma:
        lda     #','
        jmp     $ffd2

print_run:
        lda     #<run_msg
        ldy     #>run_msg
        jmp     $ab1e
run_msg:
        .byte   13, "READY.", 13, "RUN", 13, 0
