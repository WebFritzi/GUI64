; RAM SD2IEC entries and state. ROM implementation: ROMBank0.asm.
; PATH:
; string of path, example: "Dir1/Dir2/Dir3/"
; last byte: 0
; Root: 0
; Path length is saved in PathLength (Data.asm)
;-------------------------------------------------

; RAM entries: GUI painting and IRQ changes must finish before mapping ROM.
; These are internal browser/dialog calls, not entries in the App API.
GotoRootFullExt ldx #8
                jmp Disk_ROMCall

ChangeDir
!ifdef WIN {
                jsr UninstallIRQ_FakeTB
} else {
                jsr UninstallIRQ
}
                ldx #9
                jsr Disk_ROMCall
                lda error_code
                beq +
                jmp InstallIRQ
+               rts

CreateDirectory
!ifdef WIN {
                jsr UninstallIRQ_FakeTB
} else {
                jsr UninstallIRQ
}
                ldx #10
                jmp Disk_ROMCall

CreateImageFile
!ifdef WIN {
                jsr UninstallIRQ_FakeTB
} else {
                jsr UninstallIRQ
}
                ldx #11
                jmp Disk_ROMCall

; The clipboard must survive browsing, the MAC window menu and Krill calls.
; FREEMEM is shared scratch and cannot retain these bytes until Paste.
CopySaveSource jsr ROMEnter
                jsr CopySaveSource_ROM
                jmp ROMLeave
CopyRestoreSource
                jsr ROMEnter
                jsr CopyRestoreSource_ROM
                jmp ROMLeave
CopySourcePath  !fill 254,0
CopySourceName  !fill 17,0
CopySourceSize  !word 0
CopySourceType  !byte 0
CopySourceKind  !byte 0 ; 0: FAT folder, 1..4: image type, $80: physical disk
CopySourcePathLen !byte 0
CopySourceNameLen !byte 0
CopySourceEnd = *
!if CopySourceEnd-CopySourcePath != 277 { !error "Copy clipboard layout differs" }

; Per browser: capability 0=not queried, 1=SD2IEC-compatible, $80=unsupported.
SDPartSupport   !byte 0,0
CopySourcePartition !byte 0
SDPartBrowser   !byte 0
SDPartWanted    !byte 0
SDPartCount     !byte 0
SDPartHil       !byte 255

; The bank-0 dispatcher shares the disk gate's mapping/flags return path.
; All callers stop the GUI IRQ before IEC traffic. No nested disk gate calls.
SDPart_ROMCall  php
                sei
                lda $01
                pha
                lda #$37
                sta $01
                lda #BANK_0
                sta $de00
                jsr SDPartDispatch
                jmp Disk_ROMCallTarget

SDStopIO
!ifdef WIN {
                jmp UninstallIRQ_FakeTB
} else {
                jmp UninstallIRQ
}
SDPrepareLoad   jsr SDStopIO
                ldx #0
                jsr SDPart_ROMCall
                lda error_code
                rts

; Keep the browser directory intact so Cancel only closes/repaints the dialog.
; The modal list uses upper FREEMEM, outside paint/menu scratch and Krill state.
SDPartMax       = 8
SDPartList      = FREEMEM+$120
!if SDPartList+SDPartMax*FILE_RECORD_LENGTH > Krill_RuntimeData { !error "Partition list overlaps loader" }
; Writable command/state bytes stay in RAM even while bank 0 is visible.
ImageNameSuffix !pet ".xxx"
write_appendix  !pet ",p,w"
Channel2Str     !pet "p",3,255,170,2
ImageStep       !byte 0
ImageErrorRecorded !byte 0
ImageReply      !pet "--"
ImageLastST     !byte 0
ImageErrorMsg   !pet "image "
ImageErrorAt    !pet "op",": dos "
ImageErrorDOS   !pet "--"," st "
ImageErrorST    !pet "--",0

ImageReportError
                jsr KillDialog
                jsr InstallIRQ
                ldx #<ImageErrorMsg
                ldy #>ImageErrorMsg
                jmp ShowErrorMsg
