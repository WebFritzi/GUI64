; RAM icon painting, state and ROM entries.
; ROM implementations: ROMBank0.asm and ROMBank6.asm.
DevCharIndex2   !byte 0
!ifdef WIN{
IconUltChars    !byte 30, 39, 63,41,37, 32; solid
                !byte  1,117,118, 2, 3,119; dither
}
!ifdef MAC{
IconUltChars    !byte 30,39,31,41,32; solid
                !byte  1, 4, 1, 2, 1; dither
}

PaintIcons      ; FBFC = IconA_DeskPos/IconU_DeskPos
                ; FDFE = IconB_DeskPos
                ; 0203 = IconA_DeskColPos/IconU_DeskColPos
                ; 0405 = IconB_DeskColPos
                ;
                ; Get drive B screen/color addresses
                ldy CSTM_Icons+2
                ldx CSTM_Icons+3
                jsr PosToDeskBufFB02
                jsr FBFC_To_FDFE
                jsr C_0203_To_0405
                ; Get drive A screen/color addresses
                ldy CSTM_Icons
                ldx CSTM_Icons+1
                jsr PosToDeskBufFB02
                ;---------------------------------------
                ; Icons A and B
                ;---------------------------------------
                ldx CSTM_DeskPattern
                lda DrvSymTop,x
                ldy #1
                sta ($fb),y
                sta ($fd),y
                iny
                sta ($fb),y
                sta ($fd),y
                ;
                lda DrvSymLeft,x
                ldy #40
                sta ($fb),y
                sta ($fd),y
                ;
                lda DrvSymRight,x
                ldy #43
                sta ($fb),y
                sta ($fd),y
                ; Disk lever and slot
                +LDA_WM 124,18
                ldy #41
                sta ($fb),y
                sta ($fd),y
                ;
                +LDA_WM 125,19
                iny
                sta ($fb),y
                sta ($fd),y
                ; Device numbers below
                ; A
                lda CSTM_DevNumbers
                jsr GetDrvCharInds
                ldy #81
                sta ($fb),y
                lda DevCharIndex2
                iny
                sta ($fb),y
                ; B
                lda CSTM_DevNumbers+1
                jsr GetDrvCharInds
                ldy #81
                sta ($fd),y
                lda DevCharIndex2
                iny
                sta ($fd),y
                ; Colors of drive lever/slot
                lda #CL_LIGHTGRAY
                ldy #41
                sta ($02),y
                sta ($04),y
                iny
                sta ($02),y
                sta ($04),y
                ;---------------------------------------
                ; Icon Ultimate
                ;---------------------------------------
                lda bIsUltimate
                beq ++
                ;
                ldy CSTM_Icons+4
                ldx CSTM_Icons+5
                jsr PosToDeskBufFB02
                ;
                ldx #0
                lda CSTM_DeskPattern
                beq +
                +LDX_WM 6,5
                ; First row
+               ldy #0
-               lda IconUltChars,x
                sta ($fb),y
                inx
                iny
                cpy #3
                bcc -
                ; Second row
                ldy #40
                lda IconUltChars,x
                sta ($fb),y
                ;
                iny
                +LDA_WM 11,106
                sta ($fb),y
                ;
                iny
                +LDA_WM 62,60
                sta ($fb),y
!ifdef WIN{
                iny
                inx
                lda IconUltChars,x
                sta ($fb),y
}
                ; Third row
                ldy #80
                inx
                lda IconUltChars,x
                sta ($fb),y
                ;
                iny
                +LDA_WM 120,61
                sta ($fb),y
                ;
                iny
                +LDA_WM 121,62
                sta ($fb),y
                ;---------------------------------------
                ; Ultimate icon color
                ;---------------------------------------
                ldy #42
                lda #CL_LIGHTGRAY
                sta ($02),y
                ;
++              rts

; Depending on the device number in A, finds the right
; char indices in the char set for the drive icons
; and copies them into A and DevCharIndex2
GetDrvCharInds  pha
                jsr ROMEnter
                lda #BANK_6
                sta $de00
                pla             ; Restore device number after mapping the ROM.
                jsr GetDrvCharInds_ROM
                jmp ROMLeave

;; Depending on the device number in A, finds the right
;; char indices in the char set for the drive icons
;; and copies them into DevCharIndices
;GetDrvCharInds  sta file_size; for possible later conversion
;                ldx #0
;                stx file_size+1
;                cmp #8
;                bne +
;                ; It's #8
;                +LDX_WM 126,20
;-               stx DevCharIndices
;                inx
;                stx DevCharIndices+1
;                bne ++; jmp ++
;+               cmp #9
;                bne +
;                ; It's #9
;                +LDX_WM 122,16
;                bne -; jmp -
;+               ; It's between 10 and 29
;                jsr ConvertToDec
;                lda file_size_dec
;                lsr
;                lsr
;                lsr
;                lsr
;                clc
;                adc #223
;                sta DevCharIndices
;                lda file_size_dec
;                and #%00001111
;                clc
;                adc #226
;                sta DevCharIndices+1
;++              lda DevCharIndices
;                rts

; Called after an accepted drop, once dragging has ended. Moving back to the
; original position must not write the config file again.
SaveMovedIcon   lda CurrentIcon
                asl
                tax
                lda CSTM_Icons,x
                cmp DragOldPosX
                bne +
                lda CSTM_Icons+1,x
                cmp DragOldPosY
                beq ++
+               jmp UltAutoSaveSettings
++              rts

; Main-thread entries; bank 0 checks only coordinates and icon state in RAM.
; Internal helper calls stay in ROM and do not nest the shared mapping gate.
; Result in carry; overlapping icon in Y when carry is set.
DoesIconOverlap jsr ROMEnter
                jsr DoesIconOverlap_ROM
                jmp ROMLeave

; Result in carry; selected icon in res, or $ff if none.
IsInAnyIcon     jsr ROMEnter
                jsr IsInAnyIcon_ROM
                jmp ROMLeave
