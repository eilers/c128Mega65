; The boot cartridge in C128 mode: an external function ROM at $8000. Its ID isn't 1, so the
; KERNAL's PHOENIX calls it after BASIC's start, ahead of the disk boot; it never returns, so
; nothing boots. The firmware (net/rest_runners.c) loads the program and types RUN meanwhile.
;
; Handshake in $02, as the C64 cartridge's (bootcrt64.s), but the ROM writes the $80 itself:
; the KERNAL uses $02 up to here (JSRFAR's bank). $80 here; the firmware writes $40 (go on);
; $01 DMA now, all RAM; the firmware writes $00 (loaded). Then the ROM is off ($40 to $DFFF)
; and BASIC goes on from the JSR PHOENIX in its cold start ($4023): stack $FB, $401C (READY).
;
; Written for c128Mega65 in 2026, GPL v3 as this core.

flag_zp = $02

        .segment "ROM"

        jmp     cold                    ; PHOENIX: JSRFAR, bank 8, IRQs off
        jmp     warm
        .byte   2                       ; ID: not 1, which the KERNAL starts before BASIC
        .byte   "CBM"

warm:   rts

cold:   ldx     #STUB_LEN
@copy:  lda     stub-1,x
        sta     STUB-1,x
        dex
        bne     @copy
        jmp     STUB

; In RAM: the ROM is gone once $FF00 changes
STUB = $0150
stub:
        lda     #$3f                    ; all RAM, bank 0: the DMA writes RAM everywhere
        sta     $ff00
        lda     #$80
        sta     flag_zp
@go:    bit     flag_zp
        bvc     @go
        lda     #$01
        sta     flag_zp
@wait:  lda     flag_zp
        bne     @wait
        sta     $ff00                   ; $00: KERNAL, BASIC and I/O
        lda     #$40
        sta     $dfff                   ; the ROM off
        ldx     #$fb
        txs
        jmp     $401c                   ; CLI, READY
STUB_LEN = * - stub
