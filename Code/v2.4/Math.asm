; RAM math entries and shared ROM mapping gate.
; ROM implementations: ROMBank0.asm and ROMBank6.asm.
multiplier      = $f7 ; $f8
multiplicand    = $f9 ; $fa
product         = $fb ; $fc, $fd, $fe
divisor = $5f;$59     ;$60 used for hi-byte
dividend = $fb    ;$fc used for hi-byte
remainder = $fd   ;$fe used for hi-byte
result = dividend ;save memory by reusing divident to store the result
N = $61

DivideFDbyFC    jsr ROMEnter
                jsr DivideFDbyFC_ROM
                jmp ROMLeave

MultiplyFDbyFE  jsr ROMEnter
                jsr MultiplyFDbyFE_ROM
                jmp ROMLeave

Mult16          jsr ROMEnter
                jsr Mult16_ROM
                jmp ROMLeave

Divide16Bit     jsr ROMEnter
                jsr Divide16Bit_ROM
                jmp ROMLeave

Div_3216        jsr ROMEnter
                jsr Div_3216_ROM
                jmp ROMLeave

; Shared IRQ protection is installed in RAM before selecting bank 6.
; Converts file_size to 4 char string at FDFE+Y.
ConvertToDecStr jsr ROMEnter
                lda #BANK_6
                sta $de00
                jsr ConvertToDecStr_ROM
                jmp ROMLeave

; Converts file_size (hex) to file_size_dec (decimal).
ConvertToDec    jsr ROMEnter
                lda #BANK_6
                sta $de00
                jsr ConvertToDec_ROM
                jmp ROMLeave

; Shared main-thread ROM gate; selects bank 0 initially; no nesting.
; All users take their inputs from RAM/ZP.
; Preserve input X/Y and flags; A is scratch on entry. Self-modified saved state
; remains in RAM. App frame callbacks cannot reenter while RepaintBusy is set.
ROMEnter        php
!ifdef WIN {
                lda $01
                pha
                lda #$35        ; raster register must also be visible to I/O-hidden callers
                sta $01
                jsr ROMWaitSafe
                pla
                sta $01
}
                sei
                pla
                sta ROMFlags+1
                lda $01
                sta ROMMapping+1
                lda $0314
                sta ROMVectorLo+1
                lda $0315
                sta ROMVectorHi+1
                lda RepaintBusy
                sta ROMBusy+1
                lda #1
                sta RepaintBusy
                lda #<ROMIRQ
                sta $0314
                lda #>ROMIRQ
                sta $0315
                lda #$37
                sta $01
                lda #BANK_0
                sta $de00
ROMFlags        lda #0
                pha
                plp
                rts

; Preserve the helper's A/X/Y and ALL result flags. In particular, scrollbar
; callers branch on N after MultiplyFDbyFE, whose last LDX describes the low byte.
ROMLeave        php
                sei
                sta ROMResult+1
                lda #$80
                sta $de00
ROMBusy         lda #0
                sta RepaintBusy
ROMVectorLo
                lda #0
                sta $0314
ROMVectorHi
                lda #0
                sta $0315
ROMMapping
                lda #0
                sta $01
ROMResult       lda #0
                plp
                rts

; KERNAL's IRQ entry has already saved A/X/Y. Read the current GUI vector with
; RAM visible, restore the ROM mapping/registers, then enter the GUI handler.
; Its normal return restores $37 before resuming the interrupted ROM helper.
ROMIRQ          lda #$35
                sta $01
                lda $fffe
                sta ROMIRQTarget+1
                lda $ffff
                sta ROMIRQTarget+2
                lda #$37
                sta $01
                pla
                tay
                pla
                tax
                pla
ROMIRQTarget
                jmp $ffff

!ifdef WIN {
; Reserve enough raster time for the longest division before the exact
; raster-226 switch. Wait in RAM so that this IRQ keeps its original timing.
ROMWaitSafe
-               lda $d012
                cmp #180
                bcc +
                cmp #250
                bcc -
+               rts
}
