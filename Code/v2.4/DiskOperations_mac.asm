; RAM disk operations and ROM entries. Error text preparation: ROMBank0.asm.
;channel         !byte 0 ZP
;file_size       !byte 0,0; 4 digit hexadecimal number (ZP)
;num_files       !byte 0 ZP
real_num_files  !byte 0,0
;oldy            !byte 0 ZP
y_in_fd         !byte 0
;file_size_dec   !byte 0,0,0; 6 digit decimal number (actually 5 digits only) (ZP)
;str_file_size   !pet "1234"
;disk_size       !byte 0,0 ZP
free_blocks     !byte 0,0
occupied        !byte 0,0

ShowDiskErrorEx ; Write "DISK ERROR" into titlebar of drive wnd
                ldx CurDeviceInd
                lda Str_Title_DrvLo,x
                sta $fb
                lda Str_Title_DrvHi,x
                sta $fc
                ldy #15
-               lda Str_Disk_Error,y
                sta ($fb),y
                dey
                bpl -
ShowDiskError   jsr Pause
                jsr BuildDiskError
                ; BASIC ROM out again
                lda #53
                sta $01
                ; Show disk error dialog
                ldx #<Str_Mess_Error
                ldy #>Str_Mess_Error
                jmp ShowErrorMsg
;                cmp #30
;                bcc ++
;                ;sec
;                sbc #30
;                tax
;                lda CustomErrorsLO,x
;                sta err_pos
;                lda CustomErrorsHI,x
;                sta err_pos+1
;                jmp +++
;++              jsr Find_BASIC_Err
;+++             jsr CopyErrToStr
;                ldx #<Str_Mess_Error
;                ldy #>Str_Mess_Error
;                jmp ShowErrorMsg

;; Copies error string at err_pos to Str_Mess_Error
;CopyErrToStr    lda #55
;                sta $01
;                ; String pos in BASIC ROM (or RAM)
;                lda err_pos
;                sta $fb
;                lda err_pos+1
;                sta $fc
;                ; Clear string
;                ldx #20
;                lda #32
;-               sta Str_Mess_Error,x
;                dex
;                bpl -
;                ; Copy string
;                ldx error_code
;                inx
;                lda Err_Offset_Tab,x
;                tay
;                lda #0
;                sta Str_Mess_Error,y
;                dey
;-               lda ($fb),y
;                bpl +
;                and #%01111111
;+               sta Str_Mess_Error,y
;                dey
;                bne -
;                ;
;                lda ($fb),y
;                ora #%10000000
;                sta Str_Mess_Error
;                ;
;                lda #53
;                sta $01
;                rts

;Err_Offset_Tab  !byte 0,0,14,9,13,14,18,14,15,17,21,16,6,20,11,16,8,13,17,13,13,16,14,13,15,9,19,14,16,6,4
;                !byte 20,13; GUI64 errors
;err_pos         !byte 0,0
;; Finds address of error string in BASIC ROM 
;; with index error_code and writes it to err_pos
;Find_BASIC_Err  ldx #0
;                stx err_pos
;                stx err_pos+1
;                ldx error_code
;                ; Calculate offset
;-               lda Err_Offset_Tab,x
;                clc
;                adc err_pos
;                sta err_pos
;                lda err_pos+1
;                adc #0
;                sta err_pos+1
;                dex
;                bpl -
;                ; Calculate address
;                lda #<BASIC_ERR_START
;                clc
;                adc err_pos
;                sta err_pos
;                lda #>BASIC_ERR_START
;                adc err_pos+1
;                sta err_pos+1
;                rts

UninstallIRQ    ;lda $d012
;                cmp #200
;                bne UninstallIRQ
;                ;
                jsr DeinstallIRQ
                lda #0;#%00001100
                sta VIC+21
;                ; Wait for 1 screen frame
;-               lda $d012
;                cmp #199
;                bne -
                rts

ShowDirectory   jsr LoadDirectory
                lda #3
                sta VIC+21
                lda #<SP_Mouse0
                sta SPRPTR_0
                ldx CurDeviceInd
                lda error_code
                sta DiskHasError,x
                beq no_error
                jmp ShowDiskErrorEx
no_error        lda #0
                sta ControlTopIndex
                lda WindowType
                cmp #WT_DRIVE_A
                beq +
                ldx #<STRING_LIST_DRIVEB
                ldy #>STRING_LIST_DRIVEB
                lda num_files
                sta NumStrings+1
                jmp ++
+               ldx #<STRING_LIST_DRIVEA
                ldy #>STRING_LIST_DRIVEA
                lda num_files
                sta NumStrings+0
++              jsr SetCtrlStringList
                jsr SetDrvWndWidth
                jsr RepaintAll
                lda bTooManyFiles
                beq +
                ; Show message if there are more than 255 files in directory
                lda CurDeviceInd
                asl
                asl
                tax
                inx
                inx
                inx
                ldy #2
-               lda Str_NumFiles,x
                sta Str_TooManyFiles+28,y
                dex
                dey
                bpl -
                ldx #<Str_TooManyFiles
                ldy #>Str_TooManyFiles
                jmp ShowMessage
+               rts

LoadDirectory   jsr SelectControl1
                lda #0
                sta ControlNumStr
                lda #$ff
                sta ControlHilIndex
                jsr UpdateControl
                jsr PaintCurWindow
                ; Print "Loading..." into window title bar
                lda #<Str_LoadingUC
                sta $fb
                lda #>Str_LoadingUC
                sta $fc
                jsr GetCurDeviceNo
                jsr SetFDFEToTitle
                ldy #10
-               lda ($fb),y
                sta ($fd),y
                dey
                bpl -
                lda #1
                jsr PaintTitleBar
                jsr WindowToScreen
                ;
                jsr SetFDFEToTitle
                ;
load_dir        jsr UninstallIRQ
                ldx CurDeviceInd
                lda #0
                sta $fb
                lda StringListDrvHi,x
                sta $fc
                ; Collect disk/drive info
                jsr DetectDriveType
                jsr IsItADiskDrive
                ldx #0
                jsr SDPart_ROMCall
                lda error_code
                bne ++
                ; The location helper uses local pointers; rebuild LoadDir's FB.
                lda #0
                sta $fb
                ldx CurDeviceInd
                lda StringListDrvHi,x
                sta $fc
                jsr IsWriteProtect
                ; 
                ldx #0
                stx num_files
                dex
                stx max_entries; max_entries = 255
                ldx CurDeviceInd
                lda IsDiskDrive,x
                bne +
                ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
                ; If non-disk: write ".." to FB and increase FB by FILE_RECORD_LENGTH
                inc num_files
                ldy #(FILE_RECORD_LENGTH-1)
-               lda Str_DirUp,y
                sta ($fb),y
                dey
                bpl -
                lda #FILE_RECORD_LENGTH
                jsr AddToFB
                ; Go to SD2IEC root if necessary
                ldx CurDeviceNo
                lda bMayRoot-8,x
                beq +
                jsr GotoRootFullExt
                lda error_code
                bne ++
                ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
+               ; Load the directory
                jsr LoadDir
                lda error_code
                beq +
                ; An error occured
++              jmp InstallIRQ
                ;
+               ldx CurDeviceInd
                lda IsDiskDrive,x
                bne +
                ; If non-disk: search for folders and move them to top
                jsr SimpleSortList
+               ; Fill static disk info structs
                jsr GetDiskValues
                ;
                lda #53
                sta $01
                jmp InstallIRQ

; Sets FDFE to Str_Title_DriveA/B + 2
SetFDFEToTitle  ldx CurDeviceInd
                lda Str_Title_DrvLo,x
                sta $fd
                lda Str_Title_DrvHi,x
                sta $fe
                rts

;bTooManyFiles   !byte 0 ZP
dirname         !pet "$"
max_entries     !byte 0
bReadsFiles     !byte 0
MAX_ROW_COUNT = 1
; Load the directory
; Required: 
; * string list address in FBFC
; * CurDeviceNo filled
; * max_entries filled
LoadDir         lda #5
                jsr InitHourglass
                ;
                jsr error_codeTo0
                sta max_fn_len_plus2
                sta bTooManyFiles
                sta bReadsFiles
                sta disk_size
                sta disk_size+1
                sta real_num_files+1
                lda $fb
                sta $02
                lda $fc
                sta $03
                ;
                lda #$01      ; logical number
                ldx CurDeviceNo ; device number
                ldy #$00      ; secondary address
                jsr SETLFS    ; set file parameters ("OPEN 1,X,0")
                ldx #<dirname
                ldy #>dirname
                lda #$01      ; filename length
                jsr SETNAM    ; set filename
                ;
                jsr OPEN        ; open directory as file
                bcc +
                sta error_code
                jmp close_me
+               ldx #$01
                jsr CHKIN       ; set input device
                jsr GETIN       ; read start address LSB and ignore
                lda $90
                beq +
                lda #4; FILE NOT FOUND
                sta error_code
                jmp close_me
+               jsr GETIN       ; read start address MSB and ignore
                jsr GETIN       ; read link address LSB and ignore
                ;
row             jsr PaintHourglass
                jsr GETIN       ; read link address MSB and ignore
                ldy #0
                jsr GETIN       ; read blocks LSB
                sta ($02),y
                iny
                jsr GETIN       ; read blocks MSB
                sta ($02),y
                iny
getchar         jsr GETIN       ; read char
                sta ($02),y
                iny
                tax; cmp #$00
                bne getchar     ; repeat until end of line
                ;
                jsr GETIN       ; read char
                tax; cmp #$00
                beq close_dir_chan
                lda bReadsFiles
                bne +
                jsr ReadDiskName
                inc bReadsFiles
                jmp row
+               jsr Parse
                lda #FILE_RECORD_LENGTH
                jsr AddTo02
                inc num_files
                lda num_files
                cmp max_entries
                bcs load_rest
                bcc row
                ;
close_dir_chan  lda num_files
                sta real_num_files
                jmp close_dir_chanE
load_rest       lda num_files
                sta real_num_files
                sta bTooManyFiles; it's <> 0
                ; Loads the rest of the directory without saving the data to memory
--              jsr PaintHourglass
                jsr GETIN       ; read link address MSB and ignore
                jsr GETIN       ; read blocks LSB
                ldy #0
                sta ($02),y
                jsr GETIN       ; read blocks MSB
                ldy #1
                sta ($02),y
-               jsr GETIN       ; read char
                tax; cmp #$00
                bne -           ; repeat until end of line
                jsr GETIN       ; read char
                tax; cmp #$00
                beq close_dir_chanE
                inc real_num_files
                bne +
                inc real_num_files+1
+               jsr AddToDiskSize
                jmp --
                ;
close_dir_chanE lda disk_size
                sta occupied
                lda disk_size+1
                sta occupied+1
                ; Get free blocks and add them to disk_size
                ldy #0
                lda ($02),y
                sta free_blocks
                clc
                adc disk_size
                sta disk_size
                iny
                lda ($02),y
                sta free_blocks+1
                adc disk_size+1
                sta disk_size+1
                bcc close_me
                ; Carry is set --> 16 bit overflow (> $ffff)
                ; E.g., root dirs of SD2IECs
                lda #$ff
                sta disk_size
                sta disk_size+1
                ;
close_me        jsr CLRCHN      ; end data input/output of file
                lda #$01 
                jmp CLOSE       ; close file

AddToDiskSize   ldy #0
                lda ($02),y
                clc
                adc disk_size
                sta disk_size
                iny
                lda ($02),y
                adc disk_size+1
                sta disk_size+1
                rts

max_fn_len_plus2!byte 0; (maximal filename length) + 2
Parse           ; Add file size in ($02) to disk_size
                jsr AddToDiskSize
                sty y_in_fd
                ; Find first "
-               iny
                lda ($02),y
                cmp #$22
                bne -
                ; Copy filename to $02,2
-               iny
                inc y_in_fd
                lda ($02),y
                cmp #$22
                beq +
                sty oldy
                ldy y_in_fd
                sta ($02),y
                ldy oldy
                jmp -
                ; Terminate with 0
+               sty oldy
                ldy y_in_fd
                lda #0
                sta ($02),y
                ; Update max_fn_len_plus2 if necessary
                cpy max_fn_len_plus2
                bcc +
                sty max_fn_len_plus2
+               ; Find first char after spaces
                ldy oldy
-               iny
                lda ($02),y
                cmp #$20
                beq -
                ; Save char at end of record
                sty oldy
                ldy #19
                sta ($02),y
                ; If it's DIR, replace by "F"
                cmp #"D"
                bne +
                ldy oldy
                iny
                lda ($02),y
                cmp #"E"
                beq +
                lda #"F"
                ldy #19
                sta ($02),y
+               rts

ReadDiskName    lda #4
                ;sta Val
                tay
                jsr SubAFromFD
-               lda ($02),y
                sta ($fd),y
                cmp #$22
                beq +
                iny
                cpy #20
                bcc -
+               lda #0
                sta ($fd),y
                lda #4
                jsr AddToFD
                ldy #15
                jmp KillSpaces

; Puts folders to top of list
SimpleSortList  ldx CurDeviceInd
                lda #0
                sta $fb
                sta $fd
                lda StringListDrvHi,x
                sta $fc
                sta $fe
                lda #FILE_RECORD_LENGTH
                jsr AddToFB
                jsr AddToFD
                ldx #1
                ;
--              ldy #(FILE_RECORD_LENGTH-1)
                lda ($fb),y
                cmp #$46; "F" (folder)
                bne +
                ; FB is folder
                ; Swap FB and FD
                ldy #(FILE_RECORD_LENGTH-1)
-               lda ($fb),y
                sta $d0
                lda ($fd),y
                sta ($fb),y
                lda $d0
                sta ($fd),y
                dey
                bpl -
                lda #FILE_RECORD_LENGTH
                jsr AddToFD
+               ; FB not a folder
                lda #FILE_RECORD_LENGTH
                jsr AddToFB
                inx
                cpx num_files
                bcc --
                rts


AddrInFBtofile_size
                ldy #0
                lda ($fb),y
                sta file_size
                iny
                lda ($fb),y
                sta file_size+1
                rts

; Requires:
; disk_size, real_num_files, occupied, free_blocks
GetDiskValues   ldx #2
                jmp Disk_ROMCall

;======================================================================

SETLFS_OPEN     jsr SETLFS
                jmp OPEN

PrepareSourceCh lda copypastelength
                ldx #<Str_FileName
                ldy #>Str_FileName
                jsr SETNAM
                lda #$03      ; file number 3
                tay           ; secondary address 3
                rts

last_bytes      !byte 0
copypastelength !byte 0
write_fn        !pet "0123456789abcdef",0,0,0,0,0
write_length    !byte 0
; Copies file in Str_FileName from DiskToCopyFrom to DiskToCopyTo.
    !source "KrillCopyGate.asm"

UpdateProgbar   ldy #PROGBAR_VAL_LO
                lda (WindowCtrlPtr),y
                clc
                adc #1
                sta (WindowCtrlPtr),y
                bcc +
                iny ; VAL_HI = VAL_LO+1
                lda (WindowCtrlPtr),y
                adc #0
                sta (WindowCtrlPtr),y
+               jmp PaintCurWndViaBufToScreen

; Reads file in Str_FileName from Disk with
; CurDeviceNo to buffer in FILEVIEWERDATA
    !source "KrillViewerGate.asm"

; Deletes highlighted file or directory in filelistview from disk
DeleteFile      jsr GetFile
                jsr UninstallIRQ
                ldx #5
                jmp Disk_ROMCall

; Raw file deletion is also used after copying a cut file.
deletefile      jsr UninstallIRQ
                ldx #6
                jmp Disk_ROMCall

Str_FnToFreeMem lda #":"
                sta FREEMEM+2
                ldx #$ff
-               inx
                lda Str_FileName,x
                sta FREEMEM+3,x
                bne -
                rts

RenameFile      jsr GetFile
                jsr UninstallIRQ
                ldx #4
                jmp Disk_ROMCall

renam_dsk_cmd1  !pet "u1 8 0 18 0",0
renam_dsk_cmd2  !pet "b-p 8 144",0
renam_dsk_cmd3  !pet "u2 8 0 18 0",0


STROUT_CLRCHN   sta $fb
                sty $fc
                ldy #0
-               lda ($fb),y
                beq +
                jsr CHROUT
                iny
                bne -
+               jmp CLRCHN

StrDialogEditToFD
                lda #<Str_DialogEdit
                sta $fd
                lda #>Str_DialogEdit
                sta $fe
                rts

RenameDisk      jsr UninstallIRQ
                ldx #3
                jsr Disk_ROMCall
                ; Normal completion requests GUI mapping; unsupported types keep $01.
                cmp #53
                bne +
                sta $01
+               rts

; Replaces spaces at end of string in FDFE with 0
; Required: end string index in Y
KillSpaces      lda ($fd),y
                cmp #$20
                bne +
                lda #0
                sta ($fd),y
                dey
                bpl KillSpaces
+               rts

; Formats disk in device with DeviceNumber
FormatDisk      ; Empty name leaves the dialog and IRQ state unchanged.
                jsr SelectControl1
                lda ControlIndex+EDITSL_CARETPOS
                beq +
                jsr UninstallIRQ
                ldx #7
                jmp Disk_ROMCall
+               rts

; Detects write protection of disk if 1541
; Expects DeviceNumber filled
; Output: 0/1/2 in WriteProtected
;         0: no, 1: yes, 2: n.a.
; GUI IRQ must already be stopped for the KERNAL IEC calls.
IsWriteProtect  ldx #1
                jmp Disk_ROMCall

driveType       !byte 0
Str_DriveTypes  !pet "n.a.","n.a.","1541","1571","1581"," FDD"," HDD"," RDD","RAML"
;Str_DiskSpace   !pet "n.a.","n.a."," 664"," 664","3160","n.a.","n.a.","n.a.","n.a."
;DiskSpaceHexHi  !byte $27  , $27  , $02  , $02  , $0c  , $27  , $27  , $27  , $27
;DiskSpaceHexLo  !byte $0f  , $0f  , $98  , $98  , $58  , $0f  , $0f  , $0f  , $0f

; Detects the drive type of device in DeviceNumber
; Expects DeviceNumber filled
; Output in DriveType8/9 as string (4 letters)
; Available representations in DriveType:
; 0 - No serial device available
; 1 - foreign drive (MSD, Excelerator, Lt.Kernal, etc.)
; 2 - 1541 drive
; 3 - 1571 drive
; 4 - 1581 drive
; 5 - FD drive
; 6 - HD drive
; 7 - RD drive
; 8 - RAMLink
; Drive detection runs with GUI IRQ stopped; its temporary byte uses FREEMEM.
DetectDriveType ldx #0
; Main-thread only; no nesting. X selects a helper in bank 6 or bank 0.
; Restores $01 and caller flags; N/Z follow the returned A.
Disk_ROMCall    php
                sei
                lda $01
                pha
                lda #$37
                sta $01
                stx Disk_ROMIndex+1
                lda #BANK_0
                sta $de00
                jsr SDPrepareOp_ROM
                lda error_code
                bne Disk_ROMReturn
Disk_ROMIndex   ldx #0
                lda #BANK_6
                sta $de00
                jsr Disk_ROMDispatch
                sta $de00       ; Dispatch returns the helper's bank; switch in RAM.
Disk_ROMCallTarget
                jsr $ffff
Disk_ROMReturn  sta Disk_ROMResult+1
                lda #$80
                sta $de00
                pla
                sta $01
                plp
Disk_ROMResult  lda #0
                rts

; Detects if current drive is a disk drive
; Puts result into IsDiskDrive,X
IsItADiskDrive  ldx CurDeviceInd
                lda #0
                ldy driveType
                cpy #2
                bcc +
                cpy #5
                bcs +
                lda #1
+               sta IsDiskDrive,x
                rts

; Opens channel #15 and sends command in FREEMEM
; Required:
; * Command length required in A
; * CurDeviceNo filled
DiskSendCommand ldx #$0f
                stx channel
                jsr OpenChannel
                lda error_code
                beq +
                ; Error (channel has already been closed)
                rts
+               jmp CloseChannel

; Opens Channel [channel] with command in FREEMEM
; Requires:
; * command length in A
; * channel filled
; * CurDeviceNo filled
OpenChannel     ldx #0
                stx error_code
                ;ldx #<FREEMEM = 0
                ldy #>FREEMEM
                jsr SETNAM    ; call SETNAM
                lda channel   ; file number [channel]
                ldx CurDeviceNo
                tay           ; secondary address [channel]
                jsr SETLFS_OPEN
                bcs +
                rts
+               ; Error
                sta error_code
CloseChannel    jsr CLRCHN    ; call CLRCHN
                lda channel   ; filenumber [channel]
                jmp CLOSE     ; call CLOSE

; The caller paints and displays the dialog after returning to RAM.
BuildDiskError  jsr ROMEnter
                jsr BuildDiskError_ROM
                jmp ROMLeave

!ifdef WIN {
; Wait in RAM between strings so a long search cannot delay raster 226.
ErrorText_WaitSafe
                php
                pha
                lda #$35
                sta $01
                jsr ROMWaitSafe
                lda #$37
                sta $01
                pla
                plp
                rts
}
