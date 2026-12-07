; Cartridge copy entry. Both designs keep their normal IRQ/FakeTaskbar stop.
; Drive copy control is in bank 6, same-device folder/image copy in bank 0; installer in 7.
CopyPasteFile
!ifdef WIN {
                jsr UninstallIRQ_FakeTB
} else {
                jsr UninstallIRQ
}
                ldx #3
                jsr SDPart_ROMCall
                lda error_code
                bne Krill_CopyAfterROM
                sei
                lda #$37
                sta $01
                lda DiskToCopyFrom
                cmp DiskToCopyTo
                bne +
                lda #BANK_0
                sta $de00
                jsr CopyFolderPaste_ROM
                lda error_code
                beq Krill_CopyAfterROM
                lda CopyImageBufferDirty
                beq Krill_CopyAfterROM
                ; Refill a reused directory before the caller paints its error.
                lda error_code
                pha
                lda #$80
                sta $de00
                lda #$36
                sta $01
                cli
                jsr SetFDFEToTitle
                jsr load_dir
                ; load_dir starts the GUI IRQ. Copy callers still expect it
                ; stopped until their error dialog is ready for InstallIRQ.
                jsr SDStopIO
                pla
                sta error_code
                rts
+               lda #BANK_6
                sta $de00
                jsr Krill_ROMCopy
Krill_CopyAfterROM
                lda #$80
                sta $de00
                lda #$36
                sta $01
                cli
                rts

Krill_CopyInstall
                lda #BANK_7
                sta $de00
                jsr KRILL_CORE_INSTALL
                pha
                lda #BANK_6
                sta $de00
                pla
                rts
Krill_CopyUninstall
                lda #BANK_7
                sta $de00
                jsr KRILL_CORE_UNINSTALL
                lda #BANK_6
                sta $de00
Krill_CopyNoProgress
                rts

; Cross-bank copy helpers always switch in RAM; return status survives the gate.
!macro CopyGate .bank, .target, .returnbank {
                lda #.bank
                sta $de00
                jsr .target
                php
                pha
                lda #.returnbank
                sta $de00
                pla
                plp
                rts
}
Krill_CopyPrepare
+CopyGate BANK_0, Krill_CopyPrepare_ROM, BANK_6
Krill_CopyStartTarget
+CopyGate BANK_0, Krill_CopyStartTarget_ROM, BANK_6
Krill_CopyReleaseTarget
+CopyGate BANK_0, Krill_CopyReleaseTarget_ROM, BANK_6
Krill_CopyUpload41Gate
+CopyGate BANK_6, Krill_CopyUploadTarget, BANK_0
Krill_CopyStart41Gate
+CopyGate BANK_6, Krill_CopyStartTarget41, BANK_0
Krill_CopyWaitJobsGate
+CopyGate BANK_6, Krill_CopyWaitTargetJobs, BANK_0
; Image copying uses the existing raw lookup and the RAM-visible staging page.
CopyImageFindGate
+CopyGate BANK_6, Krill_CopyFindOpen, BANK_0
CopyImageStageRAM
                jsr Krill_CopyStageRAM
                jmp Krill_CopyReturn0

; Return to bank 0 only after the complete RAM-only dialog repaint.
; MAC's title painter reuses FREEMEM, so call after writing a whole batch.
CopyImagePaintProgress
                lda #$80
                sta $de00
                lda #$36
                sta $01
                jsr PaintCurWndViaBufToScreen
                lda #$37
                sta $01
                jmp Krill_CopyReturn0

; These two entries take the device number in A.
Krill_CopyProbeGate
                pha
                lda #BANK_6
                sta $de00
                pla
                jsr Krill_CopyProbe
                jmp Krill_CopyReturn0
Krill_CopyFindGate
                pha
                lda #BANK_6
                sta $de00
                pla
                jsr Krill_CopyFindStart
                jmp Krill_CopyReturn0
Krill_CopyDOSGate
                pha
                lda #BANK_6
                sta $de00
                pla
                jsr Krill_CopyCheckDOS
Krill_CopyReturn0
                php
                pha
                lda #BANK_0
                sta $de00
                pla
                plp
                rts
; Stage one outgoing packet while the destination directory is visible.
; FREEMEM is idle during target output; its next source read replaces it.
Krill_CopyStageRAM
                lda #$80
                sta $de00
                lda #$36; destination B extends into RAM under BASIC
                sta $01
                ldy #0
-               lda ($ae),y
                sta FREEMEM,y
                iny
                bne -
                beq Krill_CopyMapROM
; The existing painter uses $01=$36. Never expose a ROM return address
; while its mapping is disabled; perform the complete GUI call from RAM.
Krill_CopyProgress
                lda #$80
                sta $de00
                lda #$36
                sta $01
                jsr UpdateProgbar
Krill_CopyMapROM
                lda #$37
                sta $01
                lda #BANK_6
                sta $de00
                rts
Krill_CopyGateEnd = *
