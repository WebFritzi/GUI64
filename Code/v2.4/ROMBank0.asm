; Complete bank 0, assembled at $8000: module startup, ROM helpers and free space.
; The nested pseudopc marks code copied to C64 RAM before execution.
BANK_0_ROMStart = *

; --- Cartridge header, startup and RAM copier ---
                !word MD_ColdStart, MD_ColdStart
                !byte $c3, $c2, $cd, $38, $30 ; CBM80

MD_ColdStart    sei
                cld
                ldx #$ff
                txs
                lda #$37
                sta $01
                lda #$2f
                sta $00
                ; Blank immediately, before initializing KERNAL RAM.
                lda #0
                sta $d011
                sta FRAMECOLOR
                ldx #$2e
-               sta VIC,x
                dex
                bpl -
                lda #8
                sta $d016       ; 40-column hires mode
                lda #$0b
                sta $d011       ; normal text mode with display disabled
                ; A cartridge starts before the normal KERNAL initialization.
                ; Use public entries so replacement KERNALs can initialize too.
                jsr $ff84       ; IOINIT: SID, CIAs and serial bus
                jsr MD_InitRAM  ; KERNAL workspace and fixed limits, without RAM test
                jsr $ff8a       ; RESTOR: KERNAL vectors
                ; CINT would enable the display while clearing the BASIC screen.
                ; Defer it until leaving GUI64; initialize only the I/O channels
                ; and PAL/NTSC flag needed before then.
                lda #3
                sta $9a
                lda #0
                sta $99
                ldx #0
-               bit $d011
                bmi -           ; first wait for the lower raster half
-               bit $d011
                bpl -           ; then observe the upper half from line 256
-               lda $d012
                cmp #$10        ; NTSC ends before line 272; PAL continues
                bcc +
                ldx #1
+               bit $d011
                bmi -
                stx $02a6
                sei
                lda #$7f
                sta $dc0d
                sta $dd0d
                lda $dc0d
                lda $dd0d
                lda #0
                sta $d01a
                ; Initialize BASIC before copying GUI64:
                ; E3BF writes to $0800, which is part of the GUI64 image.
                jsr $e453       ; BASIC vectors at $0300
                jsr $e3bf       ; BASIC RAM, CHRGET and memory pointers
                ; This code must run from RAM when the ROM bank changes.
                ldx #(MD_RAMEnd - MD_RAMStart - 1)
-               lda MD_RAMSource,x
                sta MD_RAMStart,x
                dex
                bpl -
                jmp MD_RAMStart

; RAMTAS initialization for the fixed C64 cartridge map, without probing RAM.
; Called before the GUI64 image is copied; the stack return stays above $0101.
MD_InitRAM      lda #0
                tay
-               sta $0002,y
                sta $0200,y
                sta $0300,y
                iny
                bne -
                lda #<$033c
                sta $b2
                lda #>$033c
                sta $b3         ; KERNAL cassette buffer
                lda #$08
                sta $0282       ; bottom of BASIC RAM: $0800
                lda #$a0
                sta $0284       ; top of BASIC RAM: $A000
                lda #$04
                sta $0288       ; KERNAL screen page: $0400
                rts

MD_RAMSource = *
!pseudopc $0100 {
MD_RAMStart     lda #$00
                sta $fb
                lda #$80
                sta $fc
                lda #<MD_IMAGE_START
                sta $fd
                lda #>MD_IMAGE_START
                sta $fe
                ldx #BANK_1
                stx $de00       ; first payload bank
                ldy #0
!if MD_IMAGE_SIZE >= $100 {
                ; Copy whole 256-byte blocks; the destination low byte stays fixed.
MD_CopyPage
MD_CopyByte     lda ($fb),y
                sta ($fd),y
                iny
                bne MD_CopyByte
                inc $fe
                inc $fc
                lda $fc
                cmp #$a0
                bne +
                lda #$80
                sta $fc
                inx
                stx $de00
+               lda $fe
                cmp #>(MD_IMAGE_START+(MD_IMAGE_SIZE & $ff00))
                bne MD_CopyPage
}
!if (MD_IMAGE_SIZE & $ff) != 0 {
                ; Y is zero after the last block. Copy only the remaining bytes.
MD_CopyTail     lda ($fb),y
                sta ($fd),y
                iny
                cpy #<MD_IMAGE_SIZE
                bne MD_CopyTail
}
MD_CopyDone     lda #$80
                sta $de00       ; hide cartridge ROM; all C64 RAM is available again
                ; Match BASIC's normal startup stack: $01FC/FD are reserved
                ; for its descriptor chain and must not hold return addresses.
                ldx #$fb
                txs
                jmp MD_ENTRY
MD_RAMEnd = *
}
                ; The upper half of the stack stays free for KERNAL calls.
!if MD_RAMEnd > $0180 { !error "Magic Desk RAM copier exceeds stack workspace" }
!if * > $8200 { !error "Magic Desk startup overlaps ROM helpers" }
                !fill $8200 - *, $ff
BANK_0_ROMCodeStart = *

; --- SD2IEC ---
; Bank 0: paths, control structs, commands, directory-list writes and IEC calls.
; No graphics/directory buffer reads and no nested Disk_ROMCall here.
; Called from LoadDirectory
; Roots SD2IEC at dev no CurDeviceNo
; Sets bMayRoot, DnpEndPosInPath, and PATH_A/B to 0
; Required:
; CurDeviceNo and CurDeviceInd filled
GotoRootFullExt_ROM jsr GotoRootFull
                lda error_code
                bne +
                ; Set DnpEndPosInPath, bMayRoot, and PATH_A/B
                ldx CurDeviceNo
                lda #0
                sta bMayRoot-8,x
                ldx CurDeviceInd
                sta DnpEndPosInPath,x
                bne ++
                sta PATH_A
                sta PathLength
+               rts
++              sta PATH_B
                sta PathLength+1
                rts

SendLeftArrow   lda #95
                sta FREEMEM+2
                lda #3
                jmp DiskSendCommand

; Roots SD2IEC at dev no CurDeviceNo
GotoRootFull    jsr GotoRoot
                lda error_code
                bne +; rts in GotoPath
                ; Comment this out for use in VICE
                jsr SendLeftArrow
                lda error_code
                bne +; rts in GotoPath
; Sets SD2IEC back to root of current image
GotoRoot        lda #"C"
                sta FREEMEM
                lda #"D"
                sta FREEMEM+1
                lda #47; "/"
                sta FREEMEM+2
                sta FREEMEM+3
                lda #4
                jmp DiskSendCommand

; Sends drive with CurDeviceNo to path in 0203
GotoPath        jsr SDSelectBrowserPartition_ROM
                lda error_code
                bne +
                jmp SDRestoreBrowserPath
+               rts
; Changes directory of non disk drive device
; Requires:
;  * Str_FileName filled
ChangeDir_ROM
                jsr Pause
                ; Retrieve pointer in 0203 to PATH_A/B depending on CurDeviceInd
                lda #<PATH_A
                sta $02
                lda #>PATH_A
                sta $03
                ldx CurDeviceInd
                beq +
                inc $03
                ;
+               jsr GotoPath
                lda error_code
                beq +
path_err        rts             ; RAM caller restores GUI IRQ after hiding ROM.
+               lda ControlHilIndex
                bne +++
                ;------------------
                ; Go BACKWARDS (..)
                ;------------------
                ldx CurDeviceInd
                lda PathLength,x
                beq ++ ; path is root
                ; path is not root
                jsr SendLeftArrow
                lda error_code
                bne path_err
                ; Correct DnpEndPos, path string and length
                ldx CurDeviceInd
                ldy PathLength,x
                dey
                ldx #0
                cpy DnpEndPosInPath
                bne +
                stx DnpEndPosInPath
+               
-               inx
                dey
                cpy #$ff
                beq +
                lda ($02),y
                cmp #47; "/"
                bne -
+               ; carry is set
                iny
                lda #0
                sta ($02),y
                ; new path length
                stx ZP_5F
                ldx CurDeviceInd
                lda PathLength,x
                ;sec
                sbc ZP_5F
                sta PathLength,x
++              rts
                ;------------------
+++             ; Go FORWARD
                ;------------------
                jsr Str_FnToFreeMem
                stx ZP_5F; str len of dirname
                txa
                clc
                adc #3
                jsr DiskSendCommand
                lda error_code
                bne path_err
                ; Correct path string and length
                ldy #0
                ldx CurDeviceInd
                ldy PathLength,x
                iny
                ; path length
                tya
                clc
                adc ZP_5F
                sta PathLength,x
                ;
                tay
                lda #0
                sta ($02),y
                dey
                lda #47; "/"
                sta ($02),y
                
                lda is_dnp
                beq +
                sty DnpEndPosInPath
                
+               dey
                ldx ZP_5F
                dex
-               lda Str_FileName,x
                sta ($02),y
                dey
                dex
                bpl -
                ;
                rts

; Creates a subdirectory in the current directory
; Requires Str_DialogEdit filled
CreateDirectory_ROM
                lda #"M"
                sta FREEMEM
                lda #"D"
                sta FREEMEM+1
                lda #":"
                sta FREEMEM+2
                ;
                jsr StrDialogEditToFD
                ldy #15
                jsr KillSpaces
                ;
                ldx #$ff
-               inx
                lda Str_DialogEdit,x
                sta FREEMEM+3,x
                bne -
                ;
                jsr error_codeTo0
                inx
                inx
                inx
                txa
                jmp DiskSendCommand

; Sizes of disk images (* indicates disks with error information)
; d64 : 174848 (minus one: 174847 = $02 AA FF -> FF AA 02)
; d64*: 175531 (minus one: 175530 = $02 AD AA -> AA AD 02)
; d71 : 349696 (minus one: 349695 = $05 55 FF -> FF 55 05)
; d71*: 351062 (minus one: 351061 = $05 5B 55 -> 55 5B 05)
; d81 : 819200 (minus one: 819199 = $0C 7F FF -> FF 7F 0C)
; dnp : multiple of 65536 (minus one: ?????? = $?? ?? ??)

drive_data      !byte $ff, $aa, $02 ; d64
                !byte $ff, $55, $05 ; d71
                !byte $ff, $7f, $0c ; d81
                !byte $ff, $ff, $0f ; dnp: fixed size 1 00 00
; DOS version/write-lock byte in the new image's header, before mounting it.
ImageHeaderPos  !byte $02, $65, $01 ; d64: track 18, sector 0, byte 2
                !byte $02, $65, $01 ; d71: same first-side BAM as d64
                !byte $02, $18, $06 ; d81: track 40, sector 0, byte 2
                !byte $02, $01, $00 ; dnp: track 1, sector 1, byte 2
createFile_cmd  !pet "x",0

; Creates and formats an image file in the current directory
; Requires Str_DialogEdit and Ctrl_NF_ImgType filled
CreateImageFile_ROM jsr error_codeTo0
                sta ImageStep
                sta ImageErrorRecorded
                ; Prepare edit string
                jsr StrDialogEditToFD
                ldy #11
                jsr KillSpaces
                ldx #3
-               lda Ctrl_NF_ImgType,x
                sta ImageNameSuffix,x
                dex
                bpl -
                ; Prepare write_fn
                ldx #$ff
-               inx
                lda Str_DialogEdit,x
                sta write_fn,x
                bne -
                ldy #0
-               lda ImageNameSuffix,y
                sta write_fn,x
                inx
                iny
                cpy #8
                bcc -
                lda #0
                sta write_fn,x
                txa
                sec
                sbc #4          ; Keep the filename length without ",p,w".
                sta write_length
                ; Keep the command channel open until the image is closed.
                ; Closing SA 15 earlier would also close its data channel.
                lda #0
                jsr SETNAM
                lda #2
                ldx CurDeviceNo
                ldy #15
                jsr SETLFS_OPEN
                bcc +
                sta error_code
                jmp closem
+               ; open
                lda write_length
                clc
                adc #4
                ldx #<write_fn
                ldy #>write_fn
                jsr SETNAM    ; call SETNAM
                lda #1   ; file number
                ldx CurDeviceNo
                ldy #3   ; secondary address
                jsr SETLFS_OPEN
                bcc +
                sta error_code
                jmp closem
                ; OPEN may succeed at IEC level while DOS reports FILE EXISTS.
+               jsr ImageCreationStatus
                beq +
                jmp closem
                ; open2,8,15,"p"+chr$(3)+chr$(255)+chr$(170)+chr$(2) (for d64)
                ;
                ; Prepare Channel2Str
+               lda #$81        ; P; high bit marks the initial header-byte write.
                sta ImageStep
ImagePositionAgain
                lda #<drive_data
                ldy #>drive_data
                bit ImageStep
                bpl +
                lda #<ImageHeaderPos
                ldy #>ImageHeaderPos
+               sta $fd
                sty $fe
                lda #4
                jsr SelectControl
                lda ControlHilIndex
                asl
                clc
                adc ControlHilIndex
                sec
                sbc #3
                jsr AddToFD
                ldy #2
-               lda ($fd),y
                sta Channel2Str+2,y
                dey
                bpl -
                ; Send the seek command on the existing command channel.
                ldx #2
                jsr CHKOUT
                bcc +
                sta error_code
                jmp closem
+               ldy #0
-               lda Channel2Str,y
                jsr CHROUT
                iny
                cpy #5
                bcc -
                ; Binary P command: a trailing CR would become offset byte 4
                ; on SoftIEC (e.g. $0D02AAFF instead of $0002AAFF for D64).
                jsr CLRCHN
                jsr ImagePositionStatus
                beq +
                jmp closem
+               ; print#1,"x"
                ldx #1
                jsr CHKOUT
                bcc +
                sta error_code
                jmp closem
+               bit ImageStep
                bpl ImageWriteLast
                ; Seek does not guarantee zero-filled gaps. A random DOS byte
                ; below $40 could make the new image appear write protected.
                lda #0
                jsr CHROUT
                jsr CLRCHN
                jsr ImageCreationStatus
                bne closem
                lda #1          ; Header is initialized; now extend to full size.
                sta ImageStep
                jmp ImagePositionAgain
ImageWriteLast  inc ImageStep  ; WR: write and close the image.
                lda #<createFile_cmd
                ldy #>createFile_cmd
                jsr STROUT_CLRCHN
                lda #1
                jsr CLOSE
                jsr ImageCreationStatus
                beq +
                jmp closem
+               lda #2
                jsr CLOSE
                jmp ImageFormat
closem          ; close1
                lda #1
                jsr CLOSE
                lda #2
                jmp CLOSE

; The New File dialog is still active: build N: directly instead of FormatDisk.
; GUI paths stay unchanged while the image is temporarily mounted.
ImageFormat     inc ImageStep  ; CD: temporarily enter the new image.
                lda #"C"
                sta FREEMEM
                lda #"D"
                sta FREEMEM+1
                lda #":"
                sta FREEMEM+2
                ldx #0
-               lda write_fn,x
                sta FREEMEM+3,x
                inx
                cpx write_length
                bcc -
                txa
                clc
                adc #3
                jsr ImageSendCommand
                beq +
                rts             ; Never format unless mounting returned 00,OK.
+               inc ImageStep  ; N: full format.
                lda #"N"
                sta FREEMEM
                lda #":"
                sta FREEMEM+1
                ldx #0
-               lda Str_DialogEdit,x
                beq +
                sta FREEMEM+2,x
                inx
                bne -
+               ldy #0
-               lda ImageFormatID,y
                sta FREEMEM+2,x
                inx
                iny
                cpy #3
                bcc -
                txa
                clc
                adc #2
                jsr ImageSendCommand
                lda error_code
                pha             ; Leave the image even when formatting failed.
                inc ImageStep  ; UP: return to the parent directory.
                lda #"C"
                sta FREEMEM
                lda #"D"
                sta FREEMEM+1
                jsr SendLeftArrow
                jsr ImageCommandStatus
                pla
                beq +
                sta error_code  ; Preserve the format error across cleanup.
+               rts

ImageFormatID   !pet ",id"       ; Same ID as the existing Full Format command.

ImageSendCommand
                jsr DiskSendCommand
ImageCommandStatus
                lda error_code
                beq ImageCheckDOS
                rts
; Check the DOS result, not just KERNAL OPEN's carry. Only 00 is success.
; A DOS failure returns error 31; New File displays the saved step/code/status.
ImageCheckDOS   lda #15
                sta channel
                lda #0
                jsr OpenChannel
                lda error_code
                beq +
                rts
+               ldx #15
                jsr ImageReadDOS
                jsr CloseChannel
                jmp ImageDOSReturn
; SD2IEC reports 50 when seeking past EOF, but still sets the write position.
; Only the P command accepts this; the complete reply must still be valid.
ImagePositionStatus
                lda #"5"
                ldx #2
                bne ImageReadDOSStart
ImageCreationStatus
                ldx #2
ImageReadDOS     lda #"0"
ImageReadDOSStart
                pha             ; Additional accepted first digit; last digit is 0.
                lda #"-"
                sta ImageReply
                sta ImageReply+1
                lda #31
                sta error_code
                jsr CHKIN
                bcs ImageDOSClose
                jsr CHRIN
                sta ImageReply
                jsr READST
                bne ImageDOSClose
                jsr CHRIN
                sta ImageReply+1
                cmp #"0"
                bne ImageDOSDrain
                lda ImageReply
                cmp #"0"
                beq ImageDOSAccepted
                pla
                pha
                cmp ImageReply
                bne ImageDOSDrain
ImageDOSAccepted
                jsr READST
                bne ImageDOSClose
                lda #0
                sta error_code
ImageDOSDrain   jsr READST
                bne ImageDOSFailed
                jsr CHRIN
                cmp #13
                bne ImageDOSDrain
                jsr READST
                and #$bf        ; EOI on the final CR is normal.
                beq ImageDOSClose
ImageDOSFailed  lda #31
                sta error_code
ImageDOSClose   pla             ; Discard the accepted first digit on every exit.
                jsr READST
                sta ImageLastST
                jsr CLRCHN
                lda error_code
                beq ImageDOSReturn
                lda ImageErrorRecorded
                bne ImageDOSReturn
                inc ImageErrorRecorded
                lda ImageStep
                asl
                tax
                lda ImageSteps,x
                sta ImageErrorAt
                lda ImageSteps+1,x
                sta ImageErrorAt+1
                lda ImageReply
                sta ImageErrorDOS
                lda ImageReply+1
                sta ImageErrorDOS+1
                lda ImageLastST
                lsr
                lsr
                lsr
                lsr
                jsr ImageHexDigit
                sta ImageErrorST
                lda ImageLastST
                jsr ImageHexDigit
                sta ImageErrorST+1
ImageDOSReturn  lda error_code
                rts

ImageHexDigit   and #$0f
                clc
                adc #"0"
                cmp #":"
                bcc +
                adc #6          ; Carry from CMP adds the seventh character.
+               rts

; Keep the first failure: writable diagnostic bytes are in the RAM section.
ImageSteps      !pet "op","p ","wr","cd","n ","up"

; --- SD2IEC partitions and browser locations ---
; Only protocol and RAM state here. The RAM dialog owns rendering/list reads.
SDPartWork      = FREEMEM+$114
SDPartReplyLen  = SDPartWork
SDPartRowNumber = SDPartWork+1
SDPartRowHigh   = SDPartWork+2
SDPartRowQuotes = SDPartWork+3
SDPartRowIndex  = SDPartWork+4
SDPartFirstRow  = SDPartWork+5
!if SDPartFirstRow >= SDPartList { !error "Partition scratch overlaps list" }

SDPartDispatch lda SDPartEntryLo,x
                sta Disk_ROMCallTarget+1
                lda SDPartEntryHi,x
                sta Disk_ROMCallTarget+2
                rts
SDPartEntryLo   !byte <SDLocation_ROM,<SDReadPartitions_ROM,<SDApplyPartition_ROM,<SDPrepareCopy_ROM
SDPartEntryHi   !byte >SDLocation_ROM,>SDReadPartitions_ROM,>SDApplyPartition_ROM,>SDPrepareCopy_ROM

; Disk helpers 0..2 are detection/info; 8 explicitly roots the browser.
SDPrepareOp_ROM cpx #3
                bcc SDPartOK
                cpx #12
                bcs SDPartOK
                cpx #8
                beq SDSelectBrowserPartition_ROM
                jmp SDLocation_ROM
SDPartOK        jmp error_codeTo0

SDLocation_ROM  jsr SDSelectBrowserPartition_ROM
                lda error_code
                beq SDPartLocationValid
                jmp SDPartReturn
SDPartLocationValid
                ldx CurDeviceInd
                cpx #2
                bcs SDPartOK
                lda CurDeviceNo
                cmp CSTM_DevNumbers,x
                bne SDPartOK
                lda IsDiskDrive,x
                bne SDPartOK
                lda SDPartSupport,x
                cmp #1
                beq SDPartLocationPath
                jmp SDPartOK
SDPartLocationPath
                jmp SDRestoreBrowserPath

SDSelectBrowserPartition_ROM
                ldx CurDeviceInd
                cpx #2
                bcs SDPartOK
                lda CurDeviceNo
                cmp CSTM_DevNumbers,x
                beq SDPartDeviceMatches
                jmp SDPartOK
SDPartDeviceMatches
                lda IsDiskDrive,x
                beq SDPartCheckSupport
                jmp SDPartOK
SDPartCheckSupport
                lda SDPartSupport,x
                bmi SDPartOK
                bne SDPartSelectCached
                jsr SDQueryPartition
                pha
                lda error_code
                beq SDPartProbeGood
                pla
                rts
SDPartProbeGood pla
                ldx CurDeviceInd
                sta SDPartition,x
                cmp #0
                beq SDPartNotSupported
                lda #1
                sta SDPartSupport,x
SDPartSelectCached
                ldx CurDeviceInd
                lda SDPartition,x
                jmp SDSelectPartition
SDPartNotSupported
                lda #$80
                sta SDPartSupport,x
                jmp error_codeTo0
SDPartReturn    rts

; Query the real current partition. Never cache alias 0 as a valid location.
; Accept SD2IEC's $E2, CMD's reserved 0 and SoftIEC 3.15's 1 in byte 1.
; SoftIEC 3.15 echoes alias 0; its X PWD reply starts with the real number.
SDQueryPartition
                jsr error_codeTo0
                lda #3
                ldx #<SDPartGP
                ldy #>SDPartGP
                jsr SDPartQueryCommand
                lda error_code
                bne SDPartQueryInvalid
                lda SDPartReplyLen
                cmp #31
                bne SDPartQueryInvalid
                lda FREEMEM+30
                cmp #13
                bne SDPartQueryInvalid
                lda FREEMEM
                cmp #5
                bcs SDPartQueryInvalid
                lda FREEMEM+1
                cmp #$e2
                beq SDPartQueryNumber
                cmp #0
                beq SDPartQueryNumber
                cmp #1
                beq SDPartQueryNumber
SDPartQueryInvalid
                lda #0
                rts
SDPartQueryNumber
                lda FREEMEM+2
                bne SDPartQueryReturn
                lda FREEMEM+1
                cmp #1
                bne SDPartQueryNo
                lda #4
                ldx #<SDPartPWD
                ldy #>SDPartPWD
                jsr SDPartQueryCommand
                lda error_code
                bne SDPartQueryNo
                lda #0
                sta SDPartRowNumber
                ldy #0
SDPartPWDNumber lda FREEMEM,y
                cmp #":"
                beq SDPartPWDEnd
                sec
                sbc #"0"
                cmp #10
                bcs SDPartQueryNo
                tax
                lda SDPartRowNumber
                cmp #26
                bcs SDPartQueryNo
                asl
                asl
                adc SDPartRowNumber
                asl
                sta SDPartRowNumber
                txa
                clc
                adc SDPartRowNumber
                bcs SDPartQueryNo
                sta SDPartRowNumber
                iny
                cpy #3
                bcc SDPartPWDNumber
                lda FREEMEM,y
                cmp #":"
                bne SDPartQueryNo
SDPartPWDEnd    tya
                beq SDPartQueryNo
                ; The reply must include the colon and its following root '/'.
                clc
                adc #2
                ldx SDPartReplyLen
                beq +           ; A full 256-byte reply has length 0.
                cmp SDPartReplyLen
                bcc +
                bne SDPartQueryNo
+               iny
                lda FREEMEM,y
                cmp #"/"
                bne SDPartQueryNo
                lda SDPartRowNumber
SDPartQueryReturn
                rts
SDPartQueryNo   lda #0
                rts
SDPartGP        !pet "g-p"
SDPartPWD       !pet "xpwd"

; Read the complete binary/text reply through EOI, including long PWD paths.
; Use only FREEMEM's first page; keep location/copy state above it intact.
SDPartQueryCommand
                jsr SETNAM
                lda #15
                ldx CurDeviceNo
                tay
                jsr SETLFS_OPEN
                bcc SDPartQueryOpened
                sta error_code
                jmp SDPartQueryClose
SDPartQueryOpened
                ldx #15
                jsr CHKIN
                bcc SDPartQueryRead
                sta error_code
                jmp SDPartQueryClose
SDPartQueryRead ldx #0
-               jsr CHRIN
                sta FREEMEM,x
                inx
                jsr READST
                bne +
                cpx #0
                bne -
                ; No EOI within the 256-byte reply buffer is not valid data.
                lda #31
                sta error_code
+               stx SDPartReplyLen
                and #$bf
                beq SDPartQueryClose
                lda #31
                sta error_code
SDPartQueryClose jsr CLRCHN
                lda #15
                jmp CLOSE

SDSelectPartition
                bne SDPartBuildCP
                jmp SDPartOK
SDPartBuildCP
                pha
                lda #"C"
                sta FREEMEM
                lda #"P"
                sta FREEMEM+1
                pla
                ldx #2
                jsr CopyImageDecimal
                txa
                jsr CopySendCommand
                ; CP reports 02,PARTITION SELECTED on success, not 00,OK.
                lda error_code
                bne SDPartCheckCPStatus
                jmp SDPartReturn
SDPartCheckCPStatus
                lda ImageReply
                cmp #"0"
                beq SDPartCheckCPCode
                jmp SDPartReturn
SDPartCheckCPCode
                lda ImageReply+1
                cmp #"2"
                beq SDPartCheckCPTransport
                jmp SDPartReturn
SDPartCheckCPTransport
                lda ImageLastST
                and #$bf
                beq SDPartCPSuccess
                jmp SDPartReturn
SDPartCPSuccess
                jmp error_codeTo0

SDRestoreBrowserPath
                ldx CurDeviceInd
                jsr CopyTargetPathPtr
                lda $02
                sta CopyImagePathPtr
                lda $03
                sta CopyImagePathPtr+1
                lda PathLength,x
                jmp CopyImageSelectPath
SDPartFATRoot   lda #0
                jmp CopyImageSelectPath

SDApplyPartition_ROM
                ldx CurDeviceInd
                lda IsDiskDrive,x
                beq +
                ; A physical drive's only list entry needs no CP command.
                jmp SDPartOK
+               lda SDPartWanted
                beq SDPartApplyBad
                cmp SDPartition,x
                bne SDPartApplySelect
                jmp SDPartOK
SDPartApplySelect
                jsr SDSelectPartition
                lda error_code
                beq SDPartApplyRoot
                jmp SDPartReturn
SDPartApplyRoot
                jsr SDPartFATRoot
                lda error_code
                beq +
                ; Roll back the active device context; keep the original error.
                pha
                jsr SDLocation_ROM
                pla
                sta error_code
                rts
+               ldx CurDeviceInd
                lda SDPartWanted
                sta SDPartition,x
                lda #0
                sta PathLength,x
                sta IsDiskImage,x
                sta DnpEndPosInPath,x
                jsr CopyTargetPathPtr
                ldy #0
                sta ($02),y
                ldx CurDeviceNo
                sta bMayRoot-8,x
                jmp error_codeTo0
SDPartApplyBad  lda #33
                sta error_code
                rts

; First-stage safety: same-device cross-partition copies remain unsupported.
; Different devices may still copy; restore a partitioned source before target.
SDPrepareCopy_ROM
                jsr error_codeTo0
                ldx DiskToCopyTo+1
                stx CurDeviceInd
                lda DiskToCopyTo
                sta CurDeviceNo
                cmp DiskToCopyFrom
                bne +
                lda CopySourcePartition
                cmp SDPartition,x
                bne SDPartApplyBad
                jmp SDLocation_ROM
+               lda CopySourcePartition
                beq SDPrepareCopyTarget
                lda DiskToCopyFrom
                sta CurDeviceNo
                lda CopySourcePartition
                jsr SDSelectPartition
                lda error_code
                bne SDPrepareCopyTarget
                lda #<CopySourcePath
                sta CopyImagePathPtr
                lda #>CopySourcePath
                sta CopyImagePathPtr+1
                lda CopySourcePathLen
                jsr CopyImageSelectPath
SDPrepareCopyTarget
                lda error_code
                pha
                ldx DiskToCopyTo+1
                stx CurDeviceInd
                lda DiskToCopyTo
                sta CurDeviceNo
                pla
                bne SDPrepareCopyError
                jmp SDLocation_ROM
SDPrepareCopyError sta error_code
                rts

; Build standard 20-byte records in modal scratch; keep both directories intact.
; Record bytes 0/1 are the partition number; bytes 2..17 are its full label.
SDReadPartitions_ROM
                jsr error_codeTo0
                lda #0
                sta SDPartCount
                sta SDPartFirstRow
                lda #255
                sta SDPartHil
                lda #<SDPartList
                sta $ae
                lda #>SDPartList
                sta $af
                ldx CurDeviceInd
                lda IsDiskDrive,x
                beq SDPartReadDevice
                ; Show one logical partition without querying or changing DOS.
                lda #0
                sta SDPartHil
                lda #1
                sta SDPartCount
                ldy #FILE_RECORD_LENGTH-1
-               lda SDPartDiskRecord,y
                sta ($ae),y
                dey
                bpl -
                jmp error_codeTo0
SDPartReadDevice
                ; $=P is independent of the current folder/mounted image.
                lda #3
                ldx #<SDPartDirectoryName
                ldy #>SDPartDirectoryName
                jsr SETNAM
                lda #3
                ldx CurDeviceNo
                ldy #0
                jsr SETLFS_OPEN
                bcc +
                sta error_code
                jmp SDPartListClose
+               ldx #3
                jsr CHKIN
                bcc +
                sta error_code
                jmp SDPartListClose
+               jsr SDPartByte
                jsr SDPartByte ; skip BASIC load address
SDPartListRow   jsr SDPartByte
                sta SDPartRowNumber
                jsr SDPartByte
                ora SDPartRowNumber
                bne +
                jmp SDPartListClose
+               jsr SDPartByte
                sta SDPartRowNumber
                jsr SDPartByte
                sta SDPartRowHigh
                lda #0
                sta SDPartRowQuotes
                ldx #19
-               sta FREEMEM,x
                dex
                bpl -
                lda #2
                sta SDPartRowIndex
SDPartListText  jsr SDPartByte
                beq SDPartListLineEnd
                cmp #$22
                bne +
                inc SDPartRowQuotes
                jmp SDPartListText
+               ldx SDPartRowQuotes
                cpx #1
                bne SDPartListText
                ldx SDPartRowIndex
                cpx #18
                bcs SDPartListText
                sta FREEMEM,x
                inc SDPartRowIndex
                jmp SDPartListText
SDPartListLineEnd
                lda error_code
                bne SDPartListClose
                lda SDPartFirstRow
                bne +
                inc SDPartFirstRow
                jmp SDPartListRow
+               lda SDPartRowHigh
                bne SDPartListRow
                lda SDPartRowQuotes
                cmp #2
                bcc SDPartListRow
                lda SDPartRowNumber
                beq SDPartListRow ; skip CMD's system partition
                lda SDPartCount
                cmp #SDPartMax
                bcc +
                lda #38         ; Never show a silently truncated list.
                sta error_code
                jmp SDPartListClose
+               lda SDPartRowNumber
                sta FREEMEM
                ldx CurDeviceInd
                cmp SDPartition,x
                bne +
                lda SDPartCount
                sta SDPartHil
+               lda #32
                sta FREEMEM+19
                ldy #19
-               lda FREEMEM,y
                sta ($ae),y
                dey
                bpl -
                inc SDPartCount
                lda $ae
                clc
                adc #FILE_RECORD_LENGTH
                sta $ae
                bcc +
                inc $af
+               jmp SDPartListRow
SDPartListClose lda error_code
                pha
                jsr CLRCHN
                lda #3
                jsr CLOSE
                pla
                sta error_code
                rts
SDPartDiskRecord !word 1
                !pet "Partition 1",0
                !fill FILE_RECORD_LENGTH-1-(*-SDPartDiskRecord),0
                !byte 32
SDPartDirectoryName !pet "$=p"
SDPartByte      jsr CHRIN
                pha
                jsr READST
                and #$bf
                beq +
                lda #31
                sta error_code
                pla
                lda #0
                rts
+               pla
                rts
; --- Clipboard and same-device SD2IEC folder copying ---
; No graphics/directory access. Paste runs with the GUI IRQ stopped.
; SD2IEC commonly has a 120-byte command buffer; never send a partial command.
CopyCommandMax = 120

CopySaveSource_ROM
                ldx CurDeviceInd
                lda #0
                sta CopySourcePartition
                lda IsDiskDrive,x
                bne SDPartCopySaved
                lda SDPartition,x
                sta CopySourcePartition
SDPartCopySaved
                lda IsDiskDrive,x
                beq +
                lda #$80        ; physical disks cannot share one device/path context
                bne ++
+               lda IsDiskImage,x
++              sta CopySourceKind
                lda PathLength,x
                cmp #254
                bcs CopySaveInvalid
                sta CopySourcePathLen
                jsr CopyTargetPathPtr
                ldy #0
-               cpy CopySourcePathLen
                beq +
                lda ($02),y
                sta CopySourcePath,y
                iny
                bne -
+               lda #0
                sta CopySourcePath,y
                tay
-               lda Str_FileName,y
                sta CopySourceName,y
                beq +
                iny
                cpy #17
                bcc -
                bcs CopySaveInvalid
+               sty CopySourceNameLen
                cpy #0
                beq CopySaveInvalid
                lda Str_FileType
                cmp #"F"        ; folders themselves are not copied
                beq CopySaveInvalid
                sta CopySourceType
                sta write_appendix+1
                lda FileSizeHex
                sta CopySourceSize
                lda FileSizeHex+1
                sta CopySourceSize+1
                lda #1
                rts
CopySaveInvalid lda #0
                rts

CopyRestoreSource_ROM
                ldy CopySourceNameLen
-               lda CopySourceName,y
                sta Str_FileName,y
                dey
                bpl -
                lda CopySourceSize
                sta FileSizeHex
                lda CopySourceSize+1
                sta FileSizeHex+1
                lda CopySourceType
                sta Str_FileType
                sta write_appendix+1
                rts

; X is the browser index; RAM path pages have identical addresses in WIN/MAC.
CopyTargetPathPtr
                lda #<PATH_A
                sta $02
                txa
                clc
                adc #>PATH_A
                sta $03
                rts

CopyFolderPaste_ROM
                cld
                lda #0
                sta CopyImageBufferDirty
                lda CopySourceKind
                bpl +
                jmp CopyFoldersOnly
+               ldx DiskToCopyTo+1
                cpx #2
                bcc +
                jmp CopyFoldersOnly
+               stx CurDeviceInd
                lda DiskToCopyTo
                sta CurDeviceNo
                lda IsDiskDrive,x
                beq +
                jmp CopyFoldersOnly
+               lda DiskHasError,x
                beq +
                sta error_code
                rts
+               lda CopySourceKind
                ora IsDiskImage,x
                beq +
                jmp CopyImagePaste_ROM
+               ; CD//target has length path+3 (omit its trailing slash).
                lda PathLength,x
                cmp #(CopyCommandMax-2)
                bcc +
                jmp CopyPathTooLong
+               ; C:name=//source/:name has length source+2*name+6.
                lda CopySourcePathLen
                clc
                adc CopySourceNameLen
                bcs CopyPathTooLong
                adc CopySourceNameLen
                bcs CopyPathTooLong
                adc #6
                bcs CopyPathTooLong
                cmp #(CopyCommandMax+1)
                bcs CopyPathTooLong
                jsr CopyTargetPathPtr
                jsr CopyValidatePaths
                lda error_code
                beq +
                rts
+               ldx DiskToCopyTo+1
                lda PathLength,x
                cmp CopySourcePathLen
                bne CopySelectTarget
                tay
-               lda ($02),y
                cmp CopySourcePath,y
                bne CopySelectTarget
                dey
                bpl -
                lda #35
                bne CopySetError

CopyFoldersOnly lda #33
                bne CopySetError
CopyPathTooLong lda #34
                bne CopySetError
CopyInvalidName lda #37
CopySetError    sta error_code
                rts

; Validate both complete paths before changing the device directory.
; A slash is literal in the filename; paths are separate or precede a colon.
; Keep command delimiters and wildcards rejected.
CopyValidatePaths
                ldy #0
-               lda CopySourceName,y
                beq +
                jsr CopyValidChar
                bcs CopyInvalidName
                iny
                bne -
+               ldy #0
-               cpy CopySourcePathLen
                beq +
                lda CopySourcePath,y
                jsr CopyValidChar
                bcs CopyInvalidName
                iny
                bne -
+               ldx DiskToCopyTo+1
                ldy #0
-               tya
                cmp PathLength,x
                beq +
                lda ($02),y
                jsr CopyValidChar
                bcs CopyInvalidName
                iny
                bne -
+               lda #0
                sta error_code
                rts

CopyValidChar   cmp #0
                beq +
                cmp #13
                beq +
                cmp #":"
                beq +
                cmp #"="
                beq +
                cmp #","
                beq +
                cmp #$22
                beq +
                cmp #"*"
                beq +
                cmp #"?"
                beq +
                clc
                rts
+               sec
                rts

CopySelectTarget
                ; A different browser may have changed the device's directory.
                ; Check DOS after EVERY CD before issuing a relative target name.
                jsr GotoRoot
                jsr CopyCommandStatus
                beq +
                rts
+               ; Both endpoints are plain folders. CD// already selected FAT
                ; root; CD-left-arrow would look for '..' there on older firmware.
                ldx DiskToCopyTo+1
                lda PathLength,x
                beq CopyBuildCommand
                jsr CopyTargetPathPtr
                lda #"/"
                sta FREEMEM+2
                sta FREEMEM+3
                ldy #0
                lda PathLength,x
                tax
                dex             ; omit the final '/' of GUI64's stored path
-               cpx #0
                beq +
                lda ($02),y
                sta FREEMEM+4,y
                iny
                dex
                bne -
+               tya
                clc
                adc #4
                jsr CopySendCommand
                beq CopyBuildCommand
                rts

CopyBuildCommand
                lda #"C"
                sta FREEMEM
                lda #":"
                sta FREEMEM+1
                ldx #2
                jsr CopyAppendName
                lda #"="
                sta FREEMEM,x
                inx
                jsr CopyAppendSource
                txa
                jsr CopySendCommand
                beq +
                rts             ; never scratch the source after a failed copy
+               lda IsCut
                beq CopyFolderDone
                lda #"S"
                sta FREEMEM
                ldx #1
                jsr CopyAppendSource
                txa
                jsr CopySendCommand
                beq CopyFolderDone
                rts             ; leave the successfully copied target intact
CopyFolderDone  lda #0
                sta IsCut       ; source deletion was handled with its saved path
                sta error_code
                rts

; Append //source/:name. X is the destination index in FREEMEM.
CopyAppendSource
                lda #"/"
                sta FREEMEM,x
                inx
                sta FREEMEM,x
                inx
                ldy #0
-               cpy CopySourcePathLen
                beq +
                lda CopySourcePath,y
                sta FREEMEM,x
                inx
                iny
                bne -
+               lda #":"
                sta FREEMEM,x
                inx
CopyAppendName  ldy #0
-               cpy CopySourceNameLen
                beq +
                lda CopySourceName,y
                sta FREEMEM,x
                inx
                iny
                bne -
+               rts

; Reuse the image code's complete DOS-status reader, including EOI checks.
; OPEN carry alone does not report COPY/SCRATCH/CD failures.
CopySendCommand jsr DiskSendCommand
CopyCommandStatus
                lda error_code
                beq +
                rts
+               jsr ImageCheckDOS
CopyMapDOSStatus
                lda error_code
                bne +
                rts
+               lda ImageLastST
                and #$bf
                bne CopyDOSFailed
                lda ImageReply
                cmp #"6"
                bne +
                lda ImageReply+1
                cmp #"2"
                bne ++
                lda #4          ; FILE NOT FOUND
                bne CopyDOSReturn
++              cmp #"3"
                bne CopyDOSFailed
                lda #36         ; FILE ALREADY EXISTS; do not overwrite
                bne CopyDOSReturn
+               cmp #"2"
                bne +
                lda ImageReply+1
                cmp #"6"
                bne CopyDOSFailed
                lda #30         ; DISK WRITE PROTECTED
                bne CopyDOSReturn
+               cmp #"0"
                bne CopyDOSFailed
                lda ImageReply+1
                cmp #"1"
                bne CopyDOSFailed
                lda FREEMEM
                cmp #"S"
                bne CopyDOSFailed
                lda #0          ; 01,FILES SCRATCHED is success only for S
                beq CopyDOSReturn
CopyDOSFailed   lda #31
CopyDOSReturn   sta error_code
                rts

; --- Same-device copies crossing an SD2IEC image boundary ---
; CD/mount releases drive buffers, so close both channels between batches.
; FAT sources resume with P; image sources resume at their saved next sector.
; The existing destination directory is the 20*254-byte transfer buffer.
; Commands/staging use FREEMEM's first page; state stays in its upper page.
CopyImagePathPtr = FREEMEM+$110
CopyImagePathLen = FREEMEM+$112
CopyImagePathIndex = FREEMEM+$113
CopyImageTrack = FREEMEM+$114
CopyImageSector = FREEMEM+$115
CopyImageOffset = FREEMEM+$116 ; three-byte FAT position
CopyImageCount = FREEMEM+$119 ; bytes remaining in this batch
CopyImageWritten = FREEMEM+$11b
CopyImageEOF = FREEMEM+$11c
CopyImageBufferDirty = FREEMEM+$11d
CopyImageBufferHi = FREEMEM+$11e
CopyImageCommandLen = FREEMEM+$11f
CopyImageSectorBytes = FREEMEM+$120
CopyImageSectors = FREEMEM+$121
CopyImageEmpty = FREEMEM+$122
CopyImageMode = FREEMEM+$123
CopyImageStream = FREEMEM+$124 ; fallback for formatted image directories (SoftIEC)
!if CopyImageStream >= Krill_RuntimeData { !error "Image copy overlaps Krill runtime" }

CopyImagePaste_ROM
                lda CopySourceType
                cmp #"P"
                beq +
                cmp #"S"
                beq +
                cmp #"U"
                beq +
                jmp CopyFoldersOnly ; REL requires its record/side-sector structure
+               lda PathLength,x
                cmp #254
                bcc +
                jmp CopyPathTooLong
+               jsr CopyTargetPathPtr
                jsr CopyValidatePaths
                lda error_code
                beq +
                rts
+               ldx DiskToCopyTo+1
                lda PathLength,x
                cmp CopySourcePathLen
                bne CopyImageInit
                tay
-               lda ($02),y
                cmp CopySourcePath,y
                bne CopyImageInit
                dey
                cpy #255
                bne -
                lda #35
                jmp CopySetError

CopyImageInit   lda #0
                ldx #(CopyImageStream-CopyImagePathPtr)
-               sta CopyImagePathPtr,x
                dex
                bpl -
                ldx DiskToCopyTo+1
                lda StringListDrvHi,x
                sta CopyImageBufferHi
                ; Reject an existing destination before reading/staging source data.
                jsr CopyImageCheckTarget
                lda error_code
                beq CopyImageNextBatch
                rts
CopyImageNextBatch
                jsr CopyImageSelectSource
                lda error_code
                beq +
                jmp CopyImageFinish
+               jsr CopyImageOpenDOS
                lda error_code
                beq +
                jmp CopyImageReadDone
+               lda #0
                sta CopyImageCount
                sta CopyImageCount+1
                sta CopyImageSectors
                sta $ae
                lda CopyImageBufferHi
                sta $af
                lda #1
                sta CopyImageBufferDirty
                lda CopySourceKind
                bne CopyImageReadImage
                jsr CopyImageReadFAT
                jmp CopyImageReadDone

CopyImageReadImage
                lda CopyImageStream
                bne CopyImageReadStream
                lda CopyImageWritten
                bne +
                jsr CopyImageFindFile
                lda error_code
                beq +
                ; SoftIEC 3.15 returns BASIC text for $ on SA 2, not raw
                ; directory sectors. Reuse normal reads and P across batches;
                ; its image file objects support seeking like FAT files.
                lda #1
                sta CopyImageStream
                jsr error_codeTo0
CopyImageReadStream
                jsr CopyImageReadFAT
                jmp CopyImageReadDone
+               jsr CopyImageOpenDirect
                lda error_code
                beq CopyImageReadNextSector
                jmp CopyImageReadDone
CopyImageReadNextSector
                jsr CopyImageReadSector
                lda error_code
                beq +
                jmp CopyImageReadDone
+               lda FREEMEM
                sta CopyImageTrack
                lda FREEMEM+1
                sta CopyImageSector
                ldx #254
                lda CopyImageTrack
                bne +
                lda CopyImageSector
                bne ++
                jsr CopyImageIOError ; invalid last-sector length
                jmp CopyImageReadDone
++              sec
                sbc #1
                tax
                lda #1
                sta CopyImageEOF
+               stx CopyImageSectorBytes
                ldy #0
-               cpy CopyImageSectorBytes
                beq +
                lda FREEMEM+2,y
                sta ($ae),y     ; writes reach RAM underneath cartridge/BASIC ROM
                iny
                bne -
+               tya
                clc
                adc $ae
                sta $ae
                bcc +
                inc $af
+               tya
                clc
                adc CopyImageCount
                sta CopyImageCount
                bcc +
                inc CopyImageCount+1
+               lda CopyImageEOF
                bne CopyImageReadDone
                inc CopyImageSectors
                lda CopyImageSectors
                cmp #20
                bcc CopyImageReadNextSector

CopyImageReadDone
                jsr CopyImageClose
                lda error_code
                beq +
                jmp CopyImageFinish
+               lda CopyImageCount
                ora CopyImageCount+1
                bne +
                lda #1
                sta CopyImageEmpty
+               jsr CopyImageSelectTarget
                lda error_code
                beq +
                jmp CopyImageFinish
+               jsr CopyImageWriteBatch
                lda error_code
                beq +
                jmp CopyImageFinish
+               jsr CopyImageProgress_ROM
                lda #1
                sta CopyImageWritten
                lda CopyImageEOF
                bne +
                jmp CopyImageNextBatch
+               lda IsCut
                beq CopyImageFinish
                jsr CopyImageSelectSource
                lda error_code
                bne CopyImageFinish
                lda #"S"
                sta FREEMEM
                lda #":"
                sta FREEMEM+1
                ldx #2
                jsr CopyAppendName
                txa
                jsr CopySendCommand
CopyImageFinish lda error_code
                pha
                ; Return to the destination browser even after a source error.
                jsr CopyImageSelectTarget
                pla
                beq +
                sta error_code
+               lda error_code
                bne +
                sta IsCut
+               rts

; The dialog's controls are below $8000 and remain readable with ROM mapped.
; Full batches are 20 blocks; EOF completes the last, possibly partial batch.
; Paint only after closing the channels, when staging/FREEMEM may be reused.
!if CONTROL_HEAP+96*16 > $8000 { !error "Image progress controls hidden by ROM" }
CopyImageProgress_ROM
                lda CopyImageEOF
                bne CopyImageProgressEnd
                ldy #PROGBAR_VAL_LO
                lda (WindowCtrlPtr),y
                clc
                adc #20
                sta (WindowCtrlPtr),y
                iny
                lda (WindowCtrlPtr),y
                adc #0
                sta (WindowCtrlPtr),y
                jmp CopyImagePaintProgress
CopyImageProgressEnd
                ldy #PROGBAR_MAX_LO
                lda (WindowCtrlPtr),y
                ldy #PROGBAR_VAL_LO
                sta (WindowCtrlPtr),y
                ldy #PROGBAR_MAX_HI
                lda (WindowCtrlPtr),y
                ldy #PROGBAR_VAL_HI
                sta (WindowCtrlPtr),y
                jmp CopyImagePaintProgress

CopyImageSelectSource
                lda #<CopySourcePath
                sta CopyImagePathPtr
                lda #>CopySourcePath
                sta CopyImagePathPtr+1
                lda CopySourcePathLen
                jmp CopyImageSelectPath
CopyImageSelectTarget
                ldx DiskToCopyTo+1
                stx CurDeviceInd
                lda DiskToCopyTo
                sta CurDeviceNo
                jsr CopyTargetPathPtr
                lda $02
                sta CopyImagePathPtr
                lda $03
                sta CopyImagePathPtr+1
                lda PathLength,x
CopyImageSelectPath
                sta CopyImagePathLen
                lda #0
                sta CopyImagePathIndex
                ; CD// roots the mounted image; CD:_ leaves it; the second
                ; CD// roots FAT. At FAT root, '..' may return 62 or SoftIEC's
                ; 71. Accept these only here; the next CD// must still succeed.
                jsr GotoRoot
                jsr CopyCommandStatus
                bne CopyImagePathReturn
                jsr SendLeftArrow
                jsr CopyCommandStatus
                beq +
                cmp #4
                beq +
                lda ImageLastST
                and #$bf
                bne CopyImagePathReturn
                lda ImageReply
                cmp #"7"
                bne CopyImagePathReturn
                lda ImageReply+1
                cmp #"1"
                bne CopyImagePathReturn
+               jsr GotoRoot
                jsr CopyCommandStatus
                bne CopyImagePathReturn
CopyImagePathComponent
                ldy CopyImagePathIndex
                cpy CopyImagePathLen
                beq CopyImagePathReturn
                lda #"C"
                sta FREEMEM
                lda #"D"
                sta FREEMEM+1
                lda #":"
                sta FREEMEM+2
                lda CopyImagePathPtr
                sta $02
                lda CopyImagePathPtr+1
                sta $03
                ldx #3
-               lda ($02),y
                iny
                cmp #"/"
                beq +
                cpx #CopyCommandMax
                bcc ++
                jmp CopyPathTooLong
++              sta FREEMEM,x
                inx
                cpy CopyImagePathLen
                bcc -
                ; Saved GUI paths always terminate in '/'.
                jmp CopyInvalidName
+               sty CopyImagePathIndex
                cpx #3
                bne +
                jmp CopyInvalidName
+               txa
                jsr CopySendCommand
                beq CopyImagePathComponent
CopyImagePathReturn
                lda error_code
                rts

CopyImageOpenDOS
                lda #0
                jsr SETNAM
                lda #2
                ldx CurDeviceNo
                ldy #15
                jsr SETLFS_OPEN
                bcc +
                sta error_code
+               rts
CopyImageOpenDirect
                lda #1
                ldx #<CopyImageBufferName
                ldy #>CopyImageBufferName
                jsr SETNAM
                lda #3
                ldx CurDeviceNo
                tay
                jsr SETLFS_OPEN
                bcc +
                jmp CopyImageOpenError
+
                jmp CopyImageStatus
CopyImageOpenError
                sta error_code
                rts

; Reuse the raw-directory lookup without its physical-drive I command.
CopyImageFindFile
                lda CurDeviceNo
                sta Krill_CopyDevice
                lda CopySourceNameLen
                sta copypastelength
                jsr CopyImageFindGate
                bcc +
                lda #4
                jmp CopySetError
+               lda Krill_CopyName
                sta CopyImageTrack
                lda Krill_CopyName+1
                sec
                sbc #1
                sta CopyImageSector
                jmp error_codeTo0

; Open the source without type restrictions (including names shown by SoftIEC).
CopyImageOpenRead
                lda CopySourceNameLen
                ldx #<CopySourceName
                ldy #>CopySourceName
                jsr SETNAM
CopyImageOpenNamed
                lda #3
                ldx CurDeviceNo
                tay
                jsr SETLFS_OPEN
                bcc +
                jmp CopyImageOpenError
+               jmp CopyImageStatus

; Use the same explicit type for target checks and writes. An untyped read on
; SoftIEC can match FREECELL.??? and mistake Freecell.d64 for FREECELL.prg.
; A selects R/W/A; SETNAM receives the unchanged name followed by ,type,mode.
CopyImageSetTypedName
                sta CopyImageMode
                ldx #0
-               lda CopySourceName,x
                sta write_fn,x
                inx
                cpx CopySourceNameLen
                bcc -
                lda #","
                sta write_fn,x
                sta write_fn+2,x
                lda CopySourceType
                sta write_fn+1,x
                lda CopyImageMode
                sta write_fn+3,x
                txa
                clc
                adc #4
                ldx #<write_fn
                ldy #>write_fn
                jmp SETNAM

CopyImageCheckTarget
                jsr CopyImageSelectTarget
                lda error_code
                bne CopyImageCheckReturn
                jsr CopyImageOpenDOS
                lda error_code
                bne CopyImageCheckClose
                lda #"R"
                jsr CopyImageSetTypedName
                jsr CopyImageOpenNamed
                lda error_code
                bne +
                lda #36         ; A readable target already exists: never overwrite it.
                bne CopyImageCheckError
+               cmp #4          ; Only FILE NOT FOUND permits creating the target.
                bne CopyImageCheckClose
                lda #0
CopyImageCheckError
                sta error_code
CopyImageCheckClose
                jmp CopyImageClose
CopyImageCheckReturn
                rts

CopyImageReadFAT
                jsr CopyImageOpenRead
                beq +
                rts
+
                lda CopySourceSize
                ora CopySourceSize+1
                bne +
                inc CopyImageEOF ; IEC cannot distinguish an empty stream from CR
                rts
+               lda CopyImageOffset
                ora CopyImageOffset+1
                ora CopyImageOffset+2
                beq CopyImageFATSelect
                lda #"P"
                sta FREEMEM
                lda #3
                sta FREEMEM+1
                ldx #2
-               lda CopyImageOffset,x
                sta FREEMEM+2,x
                dex
                bpl -
                lda #0
                sta FREEMEM+5
                lda #6
                jsr CopyImageSend
                beq CopyImageFATSelect
                rts
CopyImageFATSelect
                ldx #3
                jsr CHKIN
                bcc +
                jmp CopyImageOpenError
+
CopyImageFATByte
                jsr CHRIN
                pha
                jsr READST
                and #$bf
                beq +
                pla
                jmp CopyImageIOError
+               pla
                ldy #0
                sta ($ae),y
                inc $ae
                bne +
                inc $af
+               inc CopyImageCount
                bne +
                inc CopyImageCount+1
+               inc CopyImageOffset
                bne +
                inc CopyImageOffset+1
                bne +
                inc CopyImageOffset+2
+               jsr READST
                beq +
                inc CopyImageEOF
                rts
+               lda CopyImageCount
                cmp #<Krill_CopyBufferSize
                bne CopyImageFATByte
                lda CopyImageCount+1
                cmp #>Krill_CopyBufferSize
                bne CopyImageFATByte
CopyImageFATReturn
                rts

CopyImageWriteBatch
                jsr CopyImageOpenDOS
                lda error_code
                beq +
                jmp CopyImageClose
+               lda #"W"
                ldx CopyImageWritten
                beq +
                lda #"A"
+               jsr CopyImageSetTypedName
                lda #3
                ldx CurDeviceNo
                tay
                jsr SETLFS_OPEN
                bcc +
                sta error_code
                jmp CopyImageClose
+               jsr CopyImageStatus
                beq +
                jmp CopyImageClose
+               lda CopyImageCount
                ora CopyImageCount+1
                beq CopyImageWriteEnd
                ldx #3
                jsr CHKOUT
                bcc +
                sta error_code
                jmp CopyImageClose
+               lda #0
                sta $ae
                lda CopyImageBufferHi
                sta $af
CopyImageWritePage
                jsr CopyImageStageRAM
                ldy #0
CopyImageWriteByte
                lda FREEMEM,y
                jsr CHROUT
                jsr READST
                beq +
                jsr CopyImageIOError
                jmp CopyImageClose
+               lda CopyImageCount
                bne +
                dec CopyImageCount+1
+               dec CopyImageCount
                lda CopyImageCount
                ora CopyImageCount+1
                beq CopyImageWriteEnd
                iny
                bne CopyImageWriteByte
                inc $af
                jmp CopyImageWritePage
CopyImageWriteEnd
                jsr CLRCHN
                lda #3
                jsr CLOSE
                jsr CopyImageStatus
                bne CopyImageClose
                lda CopyImageEmpty
                beq CopyImageClose
                ldx DiskToCopyTo+1
                lda IsDiskImage,x
                beq CopyImageClose
                ; CBM DOS writes a CR when a new file is closed without data.
                ; Correct only that new file's last-sector length to zero data.
                jsr CopyImageFixEmpty
CopyImageClose  lda error_code
                pha
                jsr CLRCHN
                lda #3
                jsr CLOSE
                lda #2
                jsr CLOSE
                pla
                sta error_code
                rts

CopyImageFixEmpty
                jsr CopyImageFindFile
                lda error_code
                bne CopyImageEmptyReturn
                jsr CopyImageOpenDirect
                lda error_code
                bne CopyImageEmptyReturn
                jsr CopyImageReadSector
                lda error_code
                bne CopyImageEmptyReturn
                ; Direct-buffer writes need an explicit pointer after reading.
                ; Change only byte 1; keep the rest of the sector in the drive.
                ldx #6
-               lda CopyImageBP,x
                sta FREEMEM,x
                dex
                bpl -
                lda #7
                jsr CopyImageSend
                bne CopyImageEmptyReturn
                ldx #3
                jsr CHKOUT
                bcc +
                jmp CopyImageOpenError
+               lda #1
                jsr CHROUT
                jsr READST
                beq +
                jmp CopyImageIOError
+               jsr CLRCHN
                jsr CopyImageBuildU1
                lda #"2"
                sta FREEMEM+1
                txa
                jmp CopyImageSend
CopyImageEmptyReturn
                rts

CopyImageReadSector
                jsr CopyImageBuildU1
                jsr CopyImageSend
                bne CopyImageSectorReturn
                ldx #3
                jsr CHKIN
                bcc +
                jmp CopyImageOpenError
+               ldy #0
-               jsr READST
                beq +
                jmp CopyImageIOError
+               jsr CHRIN
                sta FREEMEM,y
                iny
                bne -
                jsr READST
                and #$bf
                beq +
                jmp CopyImageIOError
+               jmp CLRCHN
CopyImageSectorReturn
                rts

CopyImageBuildU1
                ldx #6
-               lda CopyImageU1,x
                sta FREEMEM,x
                dex
                bpl -
                ldx #7
                lda CopyImageTrack
                jsr CopyImageDecimal
                lda #","
                sta FREEMEM,x
                inx
                lda CopyImageSector
                jsr CopyImageDecimal
                txa
                rts
CopyImageBP     !pet "b-p:3,1"
CopyImageBufferName !pet "#"
CopyImageU1     !pet "u1:3,0,"
; Unlike the physical-drive helper, this also covers DNP track/sector 100..255.
CopyImageDecimal
                ldy #"0"
-               cmp #100
                bcc +
                sec
                sbc #100
                iny
                bne -
+               pha
                tya
                sta FREEMEM,x
                inx
                pla
                ldy #"0"
-               cmp #10
                bcc +
                sec
                sbc #10
                iny
                bne -
+               pha
                tya
                sta FREEMEM,x
                inx
                pla
                clc
                adc #"0"
                sta FREEMEM,x
                inx
                rts

; Send on the held command channel. Closing SA 15 here would close data SA 3.
CopyImageSend   sta CopyImageCommandLen
                ldx #2
                jsr CHKOUT
                bcc +
                jmp CopyImageOpenError
+               ldy #0
-               lda FREEMEM,y
                jsr CHROUT
                iny
                cpy CopyImageCommandLen
                bcc -
                jsr READST
                beq +
                jmp CopyImageIOError
+               jsr CLRCHN
CopyImageStatus
                jsr ImageCreationStatus
                jmp CopyMapDOSStatus
CopyImageIOError
                lda #31
                jmp CopySetError

; --- Arithmetic ---
Math_ROMStart = *
; Divides FD by FC
; Result: FD with fractional part in FE
DivideFDbyFC_ROM ASL $FD
                LDA #$00
                ROL
                ;
                LDX #$08
-               CMP $FC
                BCC +
                SBC $FC
+               ROL $FD
                ROL
                DEX
                BNE -
                ;
                LDX #$08
-               BCS +
                CMP $FC
                BCC ++
+               SBC $FC
                SEC
++              ROL $FE
                ASL
                DEX
                BNE -
                ;
                rts

; Multiplies FD with FE
; Result in A (hi byte) and X (lo byte)
MultiplyFDbyFE_ROM lda #$00
                ldx #$08
                clc
-               bcc +
                clc
                adc $fe
+               ror
                ror $fd
                dex
                bpl -
                ldx $fd
                rts


; Multiplies $F7/F8 by $F9/FA
; Result in product = $FB/FC/FD/FE
Mult16_ROM      lda #$00
                sta product+2       ; clear upper bits of product
                sta product+3
                ldx #$10            ; set binary count to 16
shift_r         lsr multiplier+1    ; divide multiplier by 2
                ror multiplier
                bcc rotate_r
                lda product+2       ; get upper half of product and add multiplicand
                clc
                adc multiplicand
                sta product+2
                lda product+3
                adc multiplicand+1
rotate_r        ror                 ; rotate partial product
                sta product+3
                ror product+2
                ror product+1
                ror product
                dex
                bne shift_r
                rts

; Dividend / Divisor

; Divides $FB/FC by $5f/60
; Result in divident = $FBFC
Divide16Bit_ROM lda #0          ;preset remainder to 0
                sta remainder
                sta remainder+1
                ldx #16         ;repeat for each bit: ...

divloop         asl dividend    ;dividend lb & hb*2, msb -> Carry
                rol dividend+1  
                rol remainder   ;remainder lb & hb * 2 + msb from carry
                rol remainder+1
                lda remainder
                sec
                sbc divisor     ;subtract divisor to see if it fits in
                tay             ;lb result -> Y, for we may need it later
                lda remainder+1
                sbc divisor+1
                bcc skip        ;if carry=0 then divisor didn't fit in yet

                sta remainder+1 ;else save substraction result as new remainder,
                sty remainder   
                inc result      ;and INCrement result cause divisor fit in 1 times

skip            dex
                bne divloop     
                rts

; Divide 32 bit dividend by 16 bit divisor
; (by By Garth Wilson (wilsonmines@dslextreme.com))
; Example for dividend ($12345678)
;--------------------------------
;     Hi Word   !     Lo Word   !
; HiByte LoByte ! HiByte LoByte !
;   12     34   !   56     78   !
;   N+3    N+2  !   N+5    N+4  !
;--------------------------------
; Divisor in N, N+1
; Result:
; 16 bit Quotient in N+4, N+5
; 16 bit Remainder in N+2, N+3
Div_3216_ROM    SEC             ; Detect overflow or /0 condition.
                LDA     N+2     ; Divisor must be more than high cell of dividend.  To
                SBC     N       ; find out, subtract divisor from high cell of dividend;
                LDA     N+3     ; if carry flag is still set at the end, the divisor was
                SBC     N+1     ; not big enough to avoid overflow. This also takes care
                BCS     ovflo   ; of any /0 condition.  Branch if overflow or /0 error.
                                ; We will loop 16 times; but since we shift the dividend
                LDX     #17     ; over at the same time as shifting the answer in, the
                                ; operation must start AND finish with a shift of the
                                ; low cell of the dividend (which ends up holding the
                                ; quotient), so we start with 17 in X.
-               ROL     N+4     ; Move low cell of dividend left one bit, also shifting
                ROL     N+5     ; answer in. The 1st rotation brings in a 0, which later
                                ; gets pushed off the other end in the last rotation.
                DEX
                BEQ     end     ; Branch to the end if finished.

                ROL     N+2     ; Shift high cell of dividend left one bit, also
                ROL     N+3     ; shifting next bit in from high bit of low cell.
                LDA     #0
                STA     N+7     ; Zero old bits of N+7 so subtraction works right.
                ROL     N+7     ; Store old high bit of dividend in N+7
                SEC             ; See if divisor will fit into high 17 bits of dividend
                LDA     N+2     ; by subtracting and then looking at carry flag.
                SBC     N       ; First do low byte.
                STA     N+6     ; Save difference low byte until we know if we need it.
                LDA     N+3     ;
                SBC     N+1     ; Then do high byte.
                TAY             ; Save difference high byte until we know if we need it.
                LDA     N+7     ; Bit 0 of N+7 serves as 17th bit.
                SBC     #0      ; Complete the subtraction by doing the 17th bit before
                BCC     -       ; determining if the divisor fit into the high 17 bits
                                ; of the dividend.  If so, the carry flag remains set.
                LDA     N+6     ; If divisor fit into dividend high 17 bits, update
                STA     N+2     ; dividend high cell to what it would be after
                STY     N+3     ; subtraction.
                BCS     -       ; Always branch

ovflo           LDA     #$FF    ; If overflow occurred, put FF
                STA     N+2     ; in remainder low byte
                STA     N+3     ; and high byte,
                STA     N+4     ; and in quotient low byte
                STA     N+5     ; and high byte.
end             RTS


; From http://forum.6502.org/viewtopic.php?p=102377
;\ ------------------------------------------------------------------------------
;\ ---  uint32_div16
;\ ---  Divide a 32-bit unsigned integer by a 16-bit uint.
;\ ---  Returns: 32-bit uint with quotient
;\ ---               32-bit uint with remainder (only bottom 16 bits significant)
;\ ------------------------------------------------------------------------------
;\ ON ENTRY: - UINT32_A/+3   - number to be divided
;\           - UINT16_B/+1   - divisor
;\ ON EXIT : - UINT32_RES/+3 - remainder
;\           - UINT32_A/+3   - quotient
;.uint32_div16
;  ldx #3
;.clr_loop
;  stz UINT32_RES,X
;  dex
;  bpl clr_loop

;  ldx #32                               ; There are 32 bits in dividend
;.uint32_div16_loop
;  ; ----- SHIFT LEFT -----
;  asl UINT32_A
;  rol UINT32_A + 1
;  rol UINT32_A + 2
;  rol UINT32_A + 3

;  rol UINT32_RES          ; Top-most bit of dividend now in remainder as LSB
;  rol UINT32_RES + 1      ; Over the course of 32 iterations, we gradually
;  rol UINT32_RES + 2      ; Move the dividend into the remainder
;  rol UINT32_RES + 3

;  ; ----- TEST SUBTRACTIONS -----
;  lda UINT32_RES                ; Try the low byte
;  sec
;  sbc UINT16_B
;  tay                             ; Store the result for later

;  lda UINT32_RES + 1            ; Now the high byte
;  sbc UINT16_B + 1
;  sta MATH_TMP_A                  ; Store for later

;  lda UINT32_RES + 2            ; Now third byte of remainder
;  sbc #0                          ; Divisor is always 0. Leave the result in A

;.test_result
;  bcc uint32_div16_nosub          ; Did subtraction succeed? If not, branch.
;  sta UINT32_RES + 2            ; Subtraction worked. Store third byte result
;  lda MATH_TMP_A                  ; Reload second byte result
;  sta UINT32_RES + 1
;  sty UINT32_RES                ; And save result of low-byte sub
;  inc UINT32_A
;.uint32_div16_nosub
;  dex
;  bne uint32_div16_loop
;  rts

Math_ROMEnd = *

; --- WIN taskbar construction ---
!ifdef WIN {
Taskbar_ROMStart = *
; Paints taskbar during disk access altough IRQ is not running
FakeTaskbar_ROM ; Make it solid
                ldx #39
-               lda #36
                sta SCRMEM+880,x
                lda #160
                sta SCRMEM+880+40,x
                sta SCRMEM+880+80,x
                lda CSTM_WindowClr
                sta CLRMEM+880,x
                sta CLRMEM+880+40,x
                sta CLRMEM+880+80,x
                dex
                bpl -
                ; Add disk symbol in lower left
                ldx #220
                stx SCRMEM+880
                inx
                stx SCRMEM+881
                inx
                stx SCRMEM+880+40
                inx
                stx SCRMEM+880+41
                ldx #110
                stx SCRMEM+880+80
                inx
                stx SCRMEM+880+81
                rts

; Gets task button index from mouse pos
; Expects mouse in task buttons
; Return val in A
; Returns $ff if there are no minimizable windows
; or if mouse is too far right
GetTaskBtnIndex_ROM lda #$ff
                ldy MinableWindows
                beq +
                lda TaskBtnWidths,y
                sta $fc
                sta TaskBtnWidth
                lda MouseInfo
                sec
                sbc #3
                sta $fd
                jsr DivideFDbyFC_ROM
                lda $fd
                cmp MinableWindows
                bcc +
                lda #$ff
+               rts

;; Gets x-pos of task btn with index in X
;; Requires TaskBtnWidth filled
;; Result in A
;GetTaskBtnPos   stx $fd
;                lda TaskBtnWidth
;                sta $fe
;                jsr MultiplyFDbyFE
;                txa
;                clc
;                adc #3
;                rts

PaintTaskbar_ROM ; Paint taskbar without buttons
                ldx #39
-               lda #95
                sta TASKBAR_BUF,x
                lda #32
                sta TASKBAR_BUF+40,x
                sta TASKBAR_BUF+80,x
                dex
                bpl -
                ldy MinableWindows
                beq ++
                ; Paint task buttons
                lda TaskBtnWidths,y
                sta TaskBtnWidth
                lda #0
                sta window_counter
                sta tb_index
                sta TaskBtnPos
-               lda #0
                ldx window_counter
                cpx CurrentWindow
                bne +
                lda #1
+               sta TaskBtnPressed
                lda window_counter
                sta Param0
                jsr GetWindowAddr
                ldy #WNDSTRUCT_BITS
                lda ($fb),y
                and #BIT_WND_CANMINIMIZE
                beq +
                ; Can minimize
                ldx tb_index
                lda window_counter
                sta TaskBtnHandles,x
                ldy #WNDSTRUCT_TITLESTRING
                jsr AddrInFBtoFD
                jsr PaintTaskBtn
                inc tb_index
                lda TaskBtnPos
                clc
                adc TaskBtnWidth
                sta TaskBtnPos
+               inc window_counter
                lda tb_index
                cmp MinableWindows
                bcc -
++              ; Paint clock button to buffer
                ldx #33
                lda #7
                sta TaskBtnWidth
                jsr DrawPressedTaskBtn
                rts

; Requires TaskBtnWidth and X = Task button pos
DrawPressedTaskBtn
                lda #98
                sta TASKBAR_BUF,x
                lda #96
                sta TASKBAR_BUF+40,x
                lda #97
                sta TASKBAR_BUF+80,x
                inx
                ldy TaskBtnWidth
                dey
                dey
                beq +
-               lda #99
                sta TASKBAR_BUF,x
                lda #101
                sta TASKBAR_BUF+80,x
                inx
                dey
                bne -
+               lda #100
                sta TASKBAR_BUF,x
                lda #103
                sta TASKBAR_BUF+40,x
                lda #102
                sta TASKBAR_BUF+80,x
                rts

; Expects TaskBtnPos, TaskBtnWidth, TaskBtnPressed and FDFE filled
; FDFE contains ptr to string
; FBFC is ptr to window in wndstruct memory
PaintTaskBtn    ldx TaskBtnPos
                inx
                inx
                inx
                stx TB_offset
                lda TaskBtnPressed
                beq ++
                ; Task button is pressed
                jsr DrawPressedTaskBtn
                jmp DisplayTBString
++              ; Task button is not pressed
                lda #106
                sta TASKBAR_BUF,x
                lda #104
                sta TASKBAR_BUF+40,x
                lda #105
                sta TASKBAR_BUF+80,x
                inx
                ldy TaskBtnWidth
                dey
                dey
                beq +
-               lda #107
                sta TASKBAR_BUF,x
                lda #109
                sta TASKBAR_BUF+80,x
                inx
                dey
                bne -
+               lda #108
                sta TASKBAR_BUF,x
                lda #111
                sta TASKBAR_BUF+40,x
                lda #110
                sta TASKBAR_BUF+80,x
DisplayTBString jsr IsDriveWindow
                sta Param1
                ; Adjust colors
                lda #$97
                clc
                adc TB_offset
                sta $fb
                lda #$db
                sta $fc
                ; HiRes for text
                ldy TaskBtnWidth
                dey
                lda #0
-               sta ($fb),y
                dey
                bne -
                ; Multicolor for edges
                ldy #1
                lda #9
                sta ($fb),y
                ldy TaskBtnWidth
                sta ($fb),y
                ; Print string
                ;lda $fe
                ;bmi +
                lda #<(TASKBAR_BUF+41)
                sta $fb
                lda #>(TASKBAR_BUF+41)
                sta $fc
                lda TB_offset
                jsr AddToFB
                ldx TaskBtnWidth
                dex
                dex
                dex
                stx Param0
                jmp Taskbar_PrintString

Taskbar_ROMEnd = *
}

; --- Drive browser file extension checks ---
!ifdef WIN {
FileExt_ROMStart = *
; Read only the copied Str_FileName; no directory or graphics buffer access.
HasFileExt_ROM      lda ZP_5F; filename length
                sec
                sbc #5
                bmi +
                tay
                iny
                lda Str_FileName,y
                cmp #"."
                beq ++
+               clc
++              rts

; Result in carry
IsGUIExt_ROM        ldx #4
                bne CheckExt3_ROM

; Result in carry
IsTxtExt_ROM        ldx #0
                
; Result in carry
CheckExt3_ROM       ldy ZP_5F
-               dey
                lda Str_FileName,y
                and #$7f              ; fold both PETSCII letter ranges
                ora #$20
                cmp TXT,x
                bne +
                inx
                lda TXT,x
                bne -
                ;sec
                rts
+               clc
                rts

TXT             !byte $74,$78,$74,0     ; txt backwards
                !byte $69,$75,$67,0     ; gui backwards

; Decides on whether file name of PRG ends with ".d64", ".d71", ".d81", or ".dnp"
; Output in A:
; 0 : no, 1: d64, 2: d71, 3: d81, 4: dnp
IsValidFileExt_ROM  ldy ZP_5F
                dey
                dey
                dey
                lda Str_FileName,y
                ora #$80
                cmp #$c4              ; "D"
                bne no_valid_ext
                ; C=1 durch CMP-Gleichheit.
                ; INY und LDA verändern C nicht.
                iny
                lda Str_FileName,y
                sbc #"6"              ; 6->0, 7->1, 8->2, N->$18
                tax
                cmp #3
                bcc check_last        ; D64/D71/D81
                cmp #$18              ; "N"-"6"
                bne no_valid_ext
                ldx #3                ; DNP
check_last      iny
                lda Str_FileName,y
                cmp ExtLast,x
                bne no_valid_ext
                inx                   ; 0..3 -> EXT_D64..EXT_DNP
                cpx #EXT_DNP
                bne +
                stx is_dnp
+               txa                   ; wichtig: Z=0 bei allen gültigen Typen
                rts
no_valid_ext    lda #0
                rts

ExtLast         !byte "4","1","1","P"
FileExt_ROMEnd = *
} else {
FileExt_ROMStart = *
; Read only the copied Str_FileName; no directory or graphics buffer access.
HasFileExt_ROM      lda ZP_5F; filename length
                sec
                sbc #5
                bmi +
                tay
                iny
                lda Str_FileName,y
                cmp #"."
                beq ++
+               clc
++              rts

; Result in carry
IsGUIExt_ROM        ldx #4
                bne CheckExt3_ROM

; Result in carry
IsTxtExt_ROM        ldx #0

; Result in carry
CheckExt3_ROM       ldy ZP_5F
-               dey
                lda Str_FileName,y
                and #$7f              ; fold both PETSCII letter ranges
                ora #$20
                cmp Ext3,x
                bne +
                inx
                lda Ext3,x
                bne -
                sec
                rts
+               clc
                rts

Ext3            !byte $74,$78,$74,0     ; txt backwards
                !byte $69,$75,$67,0     ; gui backwards

; Decides on whether file name of PRG ends with ".d64", ".d71", ".d81", or ".dnp"
; Output in A:
; 0 : no, 1: d64, 2: d71, 3: d81, 4: dnp
IsValidFileExt_ROM  ldy ZP_5F
                dey
                dey
                dey
                lda Str_FileName,y
                ora #$80
                cmp #$c4              ; "D"
                bne no_valid_ext
                ; C=1 durch CMP-Gleichheit.
                ; INY und LDA verändern C nicht.
                iny
                lda Str_FileName,y
                sbc #"6"              ; 6->0, 7->1, 8->2, N->$18
                tax
                cmp #3
                bcc check_last        ; D64/D71/D81
                cmp #$18              ; "N"-"6"
                bne no_valid_ext
                ldx #3                ; DNP
check_last      iny
                lda Str_FileName,y
                cmp ExtLast,x
                bne no_valid_ext
                inx                   ; 0..3 -> EXT_D64..EXT_DNP
                cpx #EXT_DNP
                bne +
                stx is_dnp
+               txa                   ; wichtig: Z=0 bei allen gültigen Typen
                rts
no_valid_ext    lda #0
                rts

ExtLast         !byte "4","1","1","P"
FileExt_ROMEnd = *
}

; --- Icon overlap and hit tests ---
IconCheck_ROMStart = *
; Checks if CurrentIcon overlaps with another icon
; Result in carry
; If yes (carry set), overlapping icon in Y
DoesIconOverlap_ROM ldy #2; icon counter
-               cpy CurrentIcon
                beq +
                lda IconAvailable,y
                beq +
                jsr DoesIconOverlapWithIconY_ROM
                bcc +
                rts
+               dey
                bpl -
                clc
                rts

; Checks if CurrentIcon overlaps with icon Y
; Result in carry
DoesIconOverlapWithIconY_ROM
                tya
                asl
                tax
                ; X in [ix-3,ix+3]
                lda DragNewPosX
                sec
                sbc CSTM_Icons,x
                clc
                adc #3
                cmp #7
                bcs +
                ; Y in [iy-2,iy+2]
                inx
                lda DragNewPosY
                sec
                sbc CSTM_Icons,x
                clc
                adc #2
                cmp #5
                bcs +
                sec
                rts
+               clc
                rts

; Checks if cursor is in any icon
; Return values:
; Carry: Yes/No
; res: index of icon
IsInAnyIcon_ROM     lda #$ff
                sta res
                ldy #2; counter for icons
                clc
                ;
-               ldx IconAvailable,y
                beq +
                jsr IsInIconY_ROM
                bcs ++
+               dey
                bpl -
++              sty res
                rts

; Checks if cursor is in icon Y
; Result in carry
IsInIconY_ROM       tya
                pha
                asl
                tay
                ;
                ldx MouseInfo
                dex
                txa
                cmp CSTM_Icons,y
                beq +
                dex
                txa
                cmp CSTM_Icons,y
                bne ++
+               iny
                +LDXV_WM MouseInfo+1,MouseInfo+5
                dex
                txa
                cmp CSTM_Icons,y
                beq +
                dex
                txa
                cmp CSTM_Icons,y
                bne ++
+               pla
                tay
                sec; yes
                rts
++              pla
                tay
                clc; no
                rts

; Shorter alternative:
;                tya
;                pha
;                asl
;                tay
;                ;
;                ldx MouseInfo
;                dex
;                txa
;                cmp CSTM_Icons,y
;                bcc +
;                sbc CSTM_Icons,y
;                eor #255
;                cmp #254
;                bcc +
;                ;
;                iny
;                +LDXV_WM MouseInfo+1,MouseInfo+5
;                dex
;                txa
;                cmp CSTM_Icons,y
;                bcc +
;                sbc CSTM_Icons,y
;                eor #255
;                cmp #254
;+               pla
;                tay
;                rts
IconCheck_ROMEnd = *

; --- Ultimate configuration and filename helpers ---
UltBrowser_ROMStart = *
Ult_GUI64_CFG_FN !pet "gui64v",VERSION,".cfg.bin"
Ult_Dir_Flash    !byte 70,108,97,115,104; = "fLASH"
CFG_FILE_LEN = Ult_Dir_Flash - Ult_GUI64_CFG_FN


; Opens config file "GUI64vx.xxy.bin" with attribute in SMC_U_Open+1
; Requires SMC_U_Open+1 filled with bitmask:
; FA_READ, FA_WRITE, FA_CREATE_NEW, FA_CREATE_ALWAYS
; Assumes Ultimate's current directory is Flash
; Output in A (0: "00,OK", 1: error, status msg in FREEMEM)
; X = Length of status msg
UltOpenCfgFile_ROM  ; Write filename "GUI64.xxx.cfg" to FREEMEM+3
                ldx #(CFG_FILE_LEN-1)
-               lda Ult_GUI64_CFG_FN,x
                sta FREEMEM+3,x
                dex
                bpl -
                ; Try to open config file
                lda #CFG_FILE_LEN
                sta U_len
                jmp UltCfg_U_OpenFile

; Assumes target #1
UltGotoFlash_ROM    jsr UltCfg_U_GotoRoot
                ; Change dir to /Flash/
                ldx #4
-               lda Ult_Dir_Flash,x
                sta FREEMEM+2,x
                dex
                bpl -
                lda #5
                sta U_len
                jmp UltCfg_U_ChangeDir

; Reads the settings from config file in Ultimate's Flash folder
UltReadSettings_ROM ldx #1
                stx U_CurTarget
                jsr UltGotoFlash_ROM
                beq +
                ; Error changing dir
                rts
                ;
+               lda #FA_READ
                sta SMC_U_Open+1
                jsr UltOpenCfgFile_ROM
                bne +
                ; Success opening file for reading --> Read settings
                jsr U_FREEMEM_TO_DATA_ADDR
                jsr UltCfg_U_ReadSmallFile
                ldx #(SIZE_OF_SETTINGS-1)
-               lda FREEMEM,x
                sta CSTM_Icons,x
                dex
                bpl -
                jsr UltCfg_U_CloseFile
                jmp UltCfg_U_GoUpDir; to root
+               ; Error opening file for reading (file doesn't exist)
                lda #(FA_CREATE_NEW+FA_WRITE)
                sta SMC_U_Open+1
                jsr UltOpenCfgFile_ROM
                beq UltWriteCfgFile_ROM
                ; Error opening file for writing
                rts
UltWriteCfgFile_ROM ; Success creating and opening file for writing --> Write std settings
                lda #<CSTM_Icons
                sta SMC_WriteFile+1
                lda #>CSTM_Icons
                sta SMC_WriteFile+2
                lda #SIZE_OF_SETTINGS
                sta U_len
                lda #0
                sta U_len+1
                jsr UltCfg_U_WriteSmallFile
                ;;;;;;;; ERROR HANDLING ?????? ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
                jsr UltCfg_U_CloseFile
                jmp UltCfg_U_GoUpDir; to root

UltSaveSettings_ROM ldx #1
                stx U_CurTarget
                jsr UltGotoFlash_ROM
                beq +
                ; Error changing dir
                rts
                ; Writes to config file
+               lda #FA_WRITE
                sta SMC_U_Open+1
                jsr UltOpenCfgFile_ROM
                beq UltWriteCfgFile_ROM
                rts

; Moves filename with length U_len from
; FREEMEM+2 to FREEMEM+3
; Required: U_len
MoveFilenameBy1_ROM ldx U_len
                dex
-               lda FREEMEM+2,x
                sta FREEMEM+3,x
                dex
                bpl -
                rts

; Return values:
; A = 1..3, Z=0 (BNE)       Image: d64/d71/d81
; A = 0, Z=1 (BEQ), C=1     txt
; A = 0, Z=1 (BEQ), C=0     unknown
UltGetFileExt_ROM lda U_len
                sec
                sbc #5
                bmi no_ext
                clc
                adc #3
                tax
                lda FREEMEM,x
                cmp #$2e; '.' (ASCII)
                bne no_ext
                ;
                inx
                lda FREEMEM,x
                ; TXT?
                cmp #$74; 't' (ASCII)
                beq check_txt
                ; D64/D71/D81?
                ora #$20
                cmp #"d"
                bne no_ext
                ;
                inx
                lda FREEMEM,x
                sec
                sbc #"6"          ; 6 -> 0, 7 -> 1, 8 -> 2
                cmp #3
                bcs no_ext
                tay
                ;
                inx
                lda FREEMEM,x
                cmp UltImgLast,y
                bne no_ext
                ;
                tya
                clc
                adc #1            ; A = 1,2,3
                rts
check_txt       inx
                lda FREEMEM,x
                cmp #$78; 't' (ASCII)
                bne no_ext
                inx
                lda FREEMEM,x
                cmp #$74; 't' (ASCII)
                bne no_ext
                eor #$74; 't' (ASCII) ; A=0; CMP equal left C=1
                rts
no_ext          lda #0
                clc
                rts

; This table is read only by the bank-0 extension check.
UltImgLast      !byte "4","1","1"

UltBrowser_ROMEnd = *

; --- Disk error text preparation ---
DiskError_ROMStart = *
BuildDiskError_ROM
                lda error_code
                cmp #30
                bcc basic_error
                ; GUI64 errors 30 and above
                ; X=1 for error 30, X=2 for error 31
                ;sec
                sbc #29
                tax
                lda #<Str_Err_Custom
                sta $fb
                lda #>Str_Err_Custom
                sta $fc
                bne find_error       ; always taken
basic_error     ; BASIC errors 1..29
                tax
                lda #<BASIC_ERR_START
                sta $fb
                lda #>BASIC_ERR_START
                sta $fc
find_error      ; BASIC ROM is already visible through the RAM gate.
                ; X=1 means: string at FBFC is already the wanted one
                dex
                beq copy_error
next_error      ; Skip one bit-7 terminated string
!ifdef WIN {
                jsr ErrorText_WaitSafe
}
                ldy #0
scan_error      lda ($fb),y
                bmi end_error
                iny
                bne scan_error       ; error strings are <256 bytes
end_error       iny                  ; include terminating character
                tya
                jsr AddToFB
                dex
                bne next_error
copy_error      ; Copy string and convert bit-7 terminator to zero terminator
!ifdef WIN {
                jsr ErrorText_WaitSafe
}
                ldy #0
-               lda ($fb),y
                sta Str_Mess_Error,y
                bmi error_end
                iny
                bne -
error_end       and #%01111111
                sta Str_Mess_Error,y
                iny
                lda #0
                sta Str_Mess_Error,y
                ; Preserve old representation:
                ; first character of Str_Mess_Error has bit 7 set
                lda Str_Mess_Error
                ora #%10000000
                sta Str_Mess_Error
                rts
; GUI64 error texts 30..38, read only by BuildDiskError_ROM.
Str_Err_Custom  !pet "disk write protecteD";"DISK WRITE PROTECTEd"; err code 30
                !pet "unknown erroR";"UNKNOWN ERROr"; err code 31
                !pet "app incompatiblE";"APP INCOMPATIBLe"; err code 32
                !pet "copy not supporteD"; err code 33
                !pet "copy path too lonG"; err code 34
                !pet "same source and desT"; err code 35
                !pet "file already existS"; err code 36
                !pet "invalid copy namE"; err code 37
                !pet "too many partitionS"; err code 38
DiskError_ROMEnd = *

; --- About dialog text ---
; The dialog owns this scratch until closed. MAC title painting uses bytes 0..39.
AboutTextBuffer = FREEMEM+64
PrepareAboutText_ROM
                ldy #0
AboutTextCopy
!ifdef WIN {
                ; Reuse the RAM raster wait between short copy chunks.
                tya
                and #$3f
                bne +
                jsr ErrorText_WaitSafe
+
}
                lda Str_Mess_GUI64,y
                sta AboutTextBuffer,y
                beq +
                iny
                bne AboutTextCopy
+               rts

Str_Mess_GUI64
!ifdef WIN {
                !pet 221,222,223," GUI64 v",VERSION,$1c
                !pet 224,225,226," by WebFritzi",$1c
                !pet "    ",96," 2026",$1c,$1c
} else {
                !pet "GUI64 v",VERSION,$1c
                !pet "by WebFritzi",$1c
                !pet 96," 2026",$1c,$1c
}
                !pet "Latest version on",$1c
                !pet "   www.github.com/webFritzi",$1c,$1c
                !pet "Mouse in Port #1",$1c
                !pet "Joystick in Port #2",$1c,$1c
                !pet "To use the Ultimate functions,",$1c
                !pet "enable the Command Interface",$1c
                !pet "in the Ultimate settings.",0
Str_Mess_GUI64End = *
!if Str_Mess_GUI64End-Str_Mess_GUI64 > 256 { !error "About text exceeds copy index" }
!if AboutTextBuffer+Str_Mess_GUI64End-Str_Mess_GUI64 > FREEMEM+$200 { !error "About text exceeds scratch workspace" }

; --- Copy source selection and non-1541 DOS target support ---
; State lives in the existing copy workspace, outside its 256-byte data page.
Krill_CopyPrepare_ROM
                ldx DiskToCopyTo+1 ; keep target type even when input falls back
                lda DriveType,x
                sta Krill_CopyTargetType
                ldx DiskToCopyFrom+1
                cpx #2
                bcs Krill_CopyPrepareFail
                ; The clipboard retains its device number after a drive icon
                ; is reassigned. Use only a cache belonging to that device.
                ldy #1
-               lda CSTM_DevNumbers,y
                cmp DiskToCopyFrom
                beq +
                dey
                bpl -
                bmi Krill_CopyPrepareFail
+               lda DriveType,y
                sta Krill_CopySourceType
                cmp #2
                bcc Krill_CopyPrepareFail
                cmp #5
                bcs Krill_CopyPrepareFail
                lda Krill_CopyTargetType
                cmp #2
                bcc Krill_CopyPrepareFail
                cmp #5
                bcs Krill_CopyPrepareFail
                lda Krill_CopySourceType
                cmp #2
                bne +
                lda DiskToCopyFrom
                jsr Krill_CopyProbeGate
                bcs Krill_CopyPrepareFail
+               lda Krill_CopySourceType
                cmp #3
                beq + ; 1571 retains its native name lookup and BAM/ID setup
                lda DiskToCopyFrom
                jsr Krill_CopyFindGate
                bcs Krill_CopyPrepareFail
+               lda Krill_CopyTargetType
                cmp #2
                bne Krill_CopyReserveTarget
                lda DiskToCopyTo
                jsr Krill_CopyProbeGate
                bcs Krill_CopyPrepareFail
                jmp Krill_CopyUpload41Gate
Krill_CopyPrepareFail
                sec
                rts
Krill_CopyReserveTarget
                ; Reserve DOS buffer 2 ($0500) on 1571, buffer 4 ($0700) on
                ; 1581. The 1571 already uses its buffer 4 for the second BAM.
                ; DOS may then allocate the data file without overwriting it.
                ldx #<Krill_CopyQuiet71BufferName
                ldy #>Krill_CopyQuiet71BufferName
                lda Krill_CopyTargetType
                cmp #4
                bne +
                ldx #<Krill_CopyQuiet81BufferName
                ldy #>Krill_CopyQuiet81BufferName
+               lda #2
                jsr SETNAM
                lda #12
                ldx DiskToCopyTo
                ldy #12
                jsr SETLFS_OPEN
                bcs Krill_CopyPrepareFail
                inc Krill_CopyReserved
                lda DiskToCopyTo
                jsr Krill_CopyDOSGate
                bcs Krill_CopyPrepareFail
                lda #0
                sta $90
                sta Krill_CopyUploadAt
Krill_CopyQuietUpload
                lda DiskToCopyTo
                jsr $ffb1
                lda #$6f
                jsr $ff93
                ldx #0
-               lda Krill_CopyQuietMW,x
                jsr $ffa8
                inx
                cpx #3
                bcc -
                lda Krill_CopyUploadAt
                jsr $ffa8
                jsr Krill_CopyQuietPage
                jsr $ffa8
                lda #16
                jsr $ffa8
                ldy #0
-               tya
                clc
                adc Krill_CopyUploadAt
                tax
                lda Krill_CopyTargetType
                cmp #4
                beq +
                lda Krill_CopyQuiet71Code,x
                jmp ++
+               lda Krill_CopyQuiet81Code,x
++              jsr $ffa8
                iny
                cpy #16
                bcc -
                jsr $ffae
                lda $90
                beq +
                sec
                rts
+
                lda Krill_CopyUploadAt
                clc
                adc #16
                sta Krill_CopyUploadAt
                cmp #Krill_CopyQuietCodeSize
                bcc Krill_CopyQuietUpload
Krill_CopyStartTarget_ROM
                lda Krill_CopyTargetType
                cmp #2
                bne +
                jmp Krill_CopyStart41Gate
+               cmp #3
                bne +
                jsr Krill_CopyWaitJobsGate
                bcc +
                rts
+               lda DiskToCopyTo
                ldx #0
                stx $90
                jsr $ffb1
                lda #$6f
                jsr $ff93
                ldx #0
-               lda Krill_CopyQuietME,x
                jsr $ffa8
                inx
                cpx #4
                bcc -
                jsr Krill_CopyQuietPage
                jsr $ffa8
                jsr $ffae
                lda #1
                sta Krill_CopyQuiet
                lda $90
                cmp #1
                rts
Krill_CopyQuietPage
                lda Krill_CopyTargetType
                cmp #4
                lda #5
                bcc +
                lda #7
+               rts
Krill_CopyReleaseTarget_ROM
                lda Krill_CopyReserved
                beq +
                lda #12
                jsr CLOSE
                lda #0
                sta Krill_CopyReserved
+               rts
Krill_CopyQuiet71BufferName !pet "#2"
Krill_CopyQuiet81BufferName !pet "#4"
Krill_CopyQuietMW !pet "m-w"
Krill_CopyQuietME !pet "m-e"
                !byte 0 ; high byte selected for the reserved physical buffer

; The 1581 needs no ATN mirror or extra timer IRQ. Count only released
; ATN time, so long source seeks cannot wake the target. On expiry return to
; the existing DOS M-E caller, retaining all open channels and buffer ownership.
!macro CopyQuiet .port, .mirror, .end {
                php
                sei
                lda #32 ; outlast a complete installer M-W command at 2 MHz
                sta .hi+1
                lda #0
                sta .lo+1
.loop           bit .port
                bmi .asserted
                lda #0
                sta .port
                dec .lo+1
.lo             lda #0
                bne .loop
                dec .hi+1
.hi             lda #0
                bne .loop
                lda #$10 ; re-enable the 1581's hardware DOS ATN response
                sta .port
                plp
                cli ; DOS/controller IRQs must run after M-E returns
                rts
.asserted       lda #.mirror
                sta .port
                lda #32
                sta .hi+1
                lda #0
                sta .lo+1
                jmp .loop
                !fill .end-*, $ea
}
Krill_CopyQuiet71Code
                !pseudopc $0500 {
                !zone CopyQuiet71 {
                ; A passive 1571 must mirror ATN within the native serial
                ; bit window. Keep this loop as short as the 1541 loop;
                ; use the controller timer IRQ only to return to DOS.
                php
                sei
                ; Keep the quiet timer at 1 MHz even in native 1571 mode.
                ; Otherwise it expires halfway through an installer M-W.
                lda $1801
                pha
                and #$df
                sta $1801
                lda $180e
                pha
                lda $1c0e
                pha
                lda $1c0b
                pha
                lda $1c06
                pha
                lda $1c07
                pha
                lda $02a9
                pha
                lda $02aa
                pha
                tsx
                stx CQ71_SavedSP+1
                lda #$7f
                sta $180e
                sta $1c0e
                lda #<CQ71_Restore
                sta $02a9
                lda #>CQ71_Restore
                sta $02aa
                lda $1c0b
                ora #$40
                sta $1c0b
                lda #$c0
                sta $1c0e
                lda #$ff
                sta $1c04
                ldx #0
                ldy #$10
CQ71_High            bit $1800
                bmi CQ71_High
                stx $1800
                sta $1c05
                cli
CQ71_Low             bit $1800
                bpl CQ71_Low
                sty $1800
                sei
                jmp CQ71_High
CQ71_Restore         sei
CQ71_SavedSP         ldx #0
                txs
                lda #$7f
                sta $1c0e
                pla
                sta $02aa
                pla
                sta $02a9
                pla
                sta $1c07
                pla
                sta $1c06
                pla
                sta $1c0b
                lda $1c07
                sta $1c05
                pla
                ora #$80
                sta $1c0e
                pla
                ora #$80
                sta $180e
                pla
                sta $1801
                lda #0
                sta $1800
                plp
                cli
                rts
                !fill $05c0-*, $ea
                }
                }
Krill_CopyQuiet81Code
                !pseudopc $0700 { +CopyQuiet $4001, 0, $07c0 }
Krill_CopyQuietCodeSize = *-Krill_CopyQuiet81Code
!if Krill_CopyQuiet81Code-Krill_CopyQuiet71Code != Krill_CopyQuietCodeSize { !error "Copy quiet images differ in size" }

; --- Free ROM space ---
BANK_0_ROMEnd = *
!if * > $a000 { !error "ROM bank 0 exceeds 8 KiB" }
                !fill $a000 - *, $ff
