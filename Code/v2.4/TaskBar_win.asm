; RAM taskbar entries, drawing and mutable state. Construction: ROMBank0.asm.
tb_index        !byte 0
TB_offset       !byte 0

FakeTaskbar     jsr ROMEnter
                jsr FakeTaskbar_ROM
                jmp ROMLeave

GetTaskBtnIndex jsr ROMEnter
                jsr GetTaskBtnIndex_ROM
                jmp ROMLeave

PaintTaskbar    ; Wait for line 250 to avoid nasty effects
                ; with reserved area in char set.
                ; Keep the raster-226 IRQ on its direct RAM path.
-               lda $d012
                cmp #250
                bcc -
                jsr ROMEnter
                jsr PaintTaskbar_ROM
                jsr ROMLeave
                ; To screen
                ldx #39
-               lda TASKBAR_BUF,x
                sta SCRMEM+$370,x
                lda TASKBAR_BUF+40,x
                sta SCRMEM+$370+40,x
                lda TASKBAR_BUF+80,x
                sta SCRMEM+$370+80,x
                dex
                bpl -
                ; Adjust clock color to hires and display clock
                ldx #4
                lda #0
-               sta $db98+34,x
                dex
                bpl -
                jmp DisplayClock

; Titles can belong to apps at $B000; pressed characters read RAM at $E000.
; $35 also hides cartridge ROM, making TASKBAR_BUF accessible for RAM reads.
; Preserve the sign of Param0 for PrintStrTaskbar's initial length check.
Taskbar_PrintString
                php
                lda #$35
                sta $01
                plp
                jsr PrintStrTaskbar
                lda #$37
                sta $01
                rts

PrintStrTaskbar
; Prints string from FDFE to FBFC with max length in Param0
; Param1 indicates whether it's a drive window or not
; If string is too long, it terminates with "..."
                bmi +++
                ldy #0
                lda ($fd),y
                beq +++
                ; Prepare copy char
                lda #<TASKCHARBASE
                sta smc1+1
                lda #>TASKCHARBASE
                sta smc2+1
                lda #<TB_Reserved
                sta smc3+1
                lda #>TB_Reserved
                sta smc4+1
                lda #TB_Reserved_Char
                sta smc5+1
                dey
--              iny
                lda ($fd),y
                beq ++
                ldx Param1
                beq no_drv
                jsr PetUCtoTaskbar
                bne +; jmp +
no_drv          jsr PetLCtoTaskbar
+               ldx TaskBtnPressed
                beq +
                ; Press char
                jsr CopyCharToReserved
+               sta ($fb),y
                cpy Param0
                bcc --
                iny
                lda ($fd),y
                beq ++
                dey
                lda #91
                ldx TaskBtnPressed
                beq +
                jsr CopyCharToReserved
+               sta ($fb),y
++              lda TaskBtnPressed
                beq +++
                jmp PressReserved_TB
+++             rts
