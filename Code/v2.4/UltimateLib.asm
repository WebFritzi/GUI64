;==================================================================
;                        Ultimate Library
;==================================================================
; For Ultimate II(+L) cart, Ultimate 64 (Elite 1+2) board, or C64U
; with Command Interface turned on in Ultimate Settings
;
; Author: Friedrich M. Philipp (aka WebFritzi)
; 
; Important note:
; Functions use a static buffer "FREEMEM" of 256 bytes.
; Define this constant here, e.g.,
; FREEMEM = $c000 (here goes your buffer address)
; or elsewhere
;==================================================================

!zone VarsAndConsts
; ----- Labels and Buffers ----------------------------------------
; A "target" of the Ultimate's UI functions is an instance of the
; Ultimate DOS. Only 2 targets (1 and 2) can be used. Default is 1.
;U_CurTarget     !byte 1 ZP
; Used for various lengths (filenames and directory names, file sizes)
;U_len           !byte 0,0 ZP

; Paths are expected to have lengths at most 256 each
; Path by (target-1)
U_PathLo        !byte <UltPathT1,<PATH_U
U_PathHi        !byte >UltPathT1,>PATH_U
;U_PathLen       !byte 0

;------------------------------------------------------------------

; Ultimate registers
CONTROL_REG     = $df1c  ; Control register (Write)
STATUS_REG      = $df1c  ; Status register (Read (default $00))
CMD_DATA_REG    = $df1d  ; Command data register (Write)
IDENT_REG       = $df1d  ; Identification register (Read (default $C9))
RESP_DATA_REG   = $df1e  ; Response data register (Read only)
STATUS_DATA_REG = $df1f  ; Status data regsiter (Read only)

; Status Register bits
SR_BIT_CMD_BUSY  = %00000001
SR_BIT_DATA_ACC  = %00000010
SR_BIT_ABORT_P   = %00000100
SR_BIT_ERROR     = %00001000
SR_BIT_STATE     = %00110000; 00:idle, 01:cmd busy, 10:data last, 11:data more
SR_BIT_STATE_BUSY= %00010000
SR_BIT_STAT_AV   = %01000000
SR_BIT_DATA_AV   = %10000000

; Control Register bits
CR_BIT_PUSH_CMD = %00000001
CR_BIT_DATA_ACC = %00000010
CR_BIT_ABORT    = %00000100
CR_BIT_CLR_ERR  = %00001000

; Command IDs
DOS_CMD_IDENTIFY    = $01
DOS_CMD_OPEN_FILE   = $02
DOS_CMD_CLOSE_FILE  = $03
DOS_CMD_READ_DATA   = $04
DOS_CMD_WRITE_DATA  = $05
DOS_CMD_FILE_SEEK   = $06
DOS_CMD_FILE_INFO   = $07
DOS_CMD_FILE_STAT   = $08
DOS_CMD_DELETE_FILE = $09
DOS_CMD_RENAME_FILE = $0a
DOS_CMD_COPY_FILE   = $0b
DOS_CMD_CHANGE_DIR  = $11
DOS_CMD_GET_PATH    = $12
DOS_CMD_OPEN_DIR    = $13
DOS_CMD_READ_DIR    = $14
DOS_CMD_CREATE_DIR  = $16
DOS_CMD_MOUNT_DISK  = $23
DOS_CMD_UMOUNT_DISK = $24
DOS_CMD_GET_TIME    = $26
DOS_CMD_SET_TIME    = $27
SOFTIEC_CMD_LOAD_SU = $10
SOFTIEC_CMD_LOAD_EX = $11
SOFTIEC_CMD_OPEN    = $13
SOFTIEC_CMD_CLOSE   = $14

; File Open Attributes (Bits)
FA_READ          = %00000001
FA_WRITE         = %00000010
FA_CREATE_NEW    = %00000100
FA_CREATE_ALWAYS = %00001000

; Other constants
MAX_DATA = $0200; Max size of file transfer data packet

!zone LowLevelFunctions
;==================================================================
; Low Level Functions
;==================================================================
; Checks if host is an Ultimate
; Result in A
U_IsUltimateCMD lda IDENT_REG
                ; Firmware 3.15 also returns $49 while a UCI IRQ is pending.
                ; Status describes a command/reply, not hardware presence.
                ; U_SendCommand handles an unfinished previous command.
                ora #$80
                cmp #$c9
                bne +
                lda #1
                rts
+               lda #0
                rts

; Waits for handshake after reading data
U_Accept        lda CONTROL_REG
                ora #CR_BIT_DATA_ACC
                sta CONTROL_REG
                ; Wait for ack
-               lda STATUS_REG
                and #SR_BIT_DATA_ACC
                bne -
                rts

; Waits for the Ultimate command interface to not be busy
U_Wait_NoBusy   lda STATUS_REG
                and #%00110000
                cmp #%00010000
                beq U_Wait_NoBusy
                rts

; Waits for the Ultimate command interface to be idle
U_Wait_Idle     lda STATUS_REG
                and #SR_BIT_STATE
                bne U_Wait_Idle
                rts

U_Abort         lda #CR_BIT_ABORT
                sta CONTROL_REG
-               lda STATUS_REG
                and #SR_BIT_ABORT_P
                bne -
                rts

U_If_not_Idle_Abort
                lda STATUS_REG
                and #SR_BIT_STATE
                bne U_Abort
                rts

; Sends a command to the Ultimate
; Uses buffer FREEMEM with the following structure:
; cmd_target (usually 1), cmd_id (see above), [parameters]
; Required:
; * structure filled at FREEMEM
; * cmd_len (length of full command)
U_SendCommand   jsr U_If_not_Idle_Abort
                ldx #0
-               lda FREEMEM,x
                sta CMD_DATA_REG
                inx
                cpx cmd_len
                bcc -
U_PushCmd       ; Push command
                lda #CR_BIT_PUSH_CMD
                sta CONTROL_REG
                jmp U_Wait_NoBusy

DATA_ADDR = SMC_UltimatDat+1
max_one_block   !byte 0
U_ReadDataPack  ldx #0
-               lda STATUS_REG
                and #SR_BIT_DATA_AV
                bne +
                lda #0
                sta max_one_block
                beq U_Accept; jmp U_Accept
+               ; Data available
                lda RESP_DATA_REG
SMC_UltimatDat  sta $FFFF,x
                inx
                bne -
                inc DATA_ADDR+1
                lda max_one_block
                beq -
                ; Default: max_one_block = 0
                lda #0
                sta max_one_block
                beq U_Abort; jmp U_Abort

U_DumpData      lda STATUS_REG
                and #SR_BIT_DATA_AV
                bne +
                rts
+               ; Data available
                lda RESP_DATA_REG
                jmp U_DumpData

; Reads status message to FREEMEM
; Out: Length of msg in X
U_ReadStatusMsg ldx #0
-               lda STATUS_REG
                and #SR_BIT_STAT_AV
                bne +
                rts
+               ; Data available
                lda STATUS_DATA_REG
                sta FREEMEM,x
                inx
                jmp -

;------------------------------------------------------------------
; Code fragments
;------------------------------------------------------------------
; Sends the DOS_CMD_READ_DIR command
U_SendReadDirCmd
                lda #DOS_CMD_READ_DIR
                jsr U_PrepareCmd
                jmp U_SendCommand

; A = command ID
U_PrepareCmd    sta FREEMEM+1
                lda U_CurTarget
                sta FREEMEM
                lda #2
                sta cmd_len
                rts

U_SendCommandAndGetStatus
                jsr U_SendCommand
                jsr U_ReadStatusMsg
                lda #0
                sta FREEMEM,x ; status text is also usable as a dialog string
                jmp U_Accept

U_FREEMEM_TO_DATA_ADDR
                lda #<FREEMEM
                sta DATA_ADDR
                lda #>FREEMEM
                sta DATA_ADDR+1
                rts

!zone Time
;==================================================================
; High Level Functions
;==================================================================
U_Time_Indices  !byte 11,12,14,15; indices for time in date_time string
; Reads date_time string from the Ultimate to FREEMEM
U_GetTime       lda #DOS_CMD_GET_TIME
                jsr U_PrepareCmd
                jsr U_SendCommand
                ; Read date & time into FREEMEM
                jsr U_FREEMEM_TO_DATA_ADDR
                jmp U_ReadDataPack

!zone Path
; Retrieves the current path to &U_Path
; Output:
; * Path address in FBFC
; * Path length: LO=X, HI=NOT(Y)
; * Zero flag: -beq: Ok
;              -bne: overflow (more than 256 chars read)
U_GetPath       ldx U_CurTarget
                dex
                lda U_PathLo,x
                sta $fb
                sta DATA_ADDR
                lda U_PathHi,x
                sta $fc
                sta DATA_ADDR+1
                ; Send command
                lda #DOS_CMD_GET_PATH
                jsr U_PrepareCmd
                jsr U_SendCommand
                lda #1
                sta max_one_block
                jmp U_ReadDataPack

!zone SoftIEC_Stuff
;; Sets the SoftIEC path to the current path
;U_SoftIEC_SetPath
;                jsr U_GetPath
;                jsr U_If_not_Idle_Abort
;                ; Change current SoftIEC dir via OPEN
;                lda #5
;                sta CMD_DATA_REG
;                lda #SOFTIEC_CMD_OPEN
;                sta CMD_DATA_REG
;                lda #15
;                sta CMD_DATA_REG
;                lda #$00
;                sta CMD_DATA_REG
;                lda #'c'
;                sta CMD_DATA_REG
;                lda #'d'
;                sta CMD_DATA_REG
;                lda #':'
;                sta CMD_DATA_REG
;                ldy #0
;-               lda ($fb),y; FBFC is set to path string
;                sta CMD_DATA_REG
;                iny
;                cpy U_CurPathLen
;                bcc -
;                jsr U_PushCmd
;                jsr U_Accept
;                ; Close SoftIEC channel
;                jsr U_If_not_Idle_Abort
;                lda #5
;                sta CMD_DATA_REG
;                lda #SOFTIEC_CMD_CLOSE
;                sta CMD_DATA_REG
;                lda #15
;                sta CMD_DATA_REG
;                jsr U_PushCmd
;                ;jsr U_ReadStatusMsg
;                jmp U_Accept

;U_SoftIEC_Save  jsr U_If_not_Idle_Abort
;                lda #5
;                sta CMD_DATA_REG
;                lda #$12
;                sta CMD_DATA_REG
;                lda #0
;                sta CMD_DATA_REG
;                sta CMD_DATA_REG
;                lda #$00
;                sta CMD_DATA_REG
;                lda #$28
;                sta CMD_DATA_REG
;                lda #$ff
;                sta CMD_DATA_REG
;                lda #$28
;                sta CMD_DATA_REG
;                lda #'d'
;                sta CMD_DATA_REG
;                lda #'u'
;                sta CMD_DATA_REG
;                lda #'h'
;                sta CMD_DATA_REG
;                jsr U_PushCmd
;                jsr U_ReadStatusMsg
;                jmp U_Accept

;; Prepares to load a file with DMA transfer to $0801
;; Required:
;; * Filename in FREEMEM+6
;; * Filename length in U_len
;; Output in A (and zero flag)
;; * 0: Ok
;; * 1: File not found
;U_SoftIEC_PrepareLoad   
;                jsr U_SoftIEC_SetPath
;                ;jsr U_SoftIEC_Save; Test
;                ;jmp*
;                lda #5
;                sta FREEMEM
;                lda #SOFTIEC_CMD_LOAD_SU
;                sta FREEMEM+1
;                lda #0
;                sta FREEMEM+2; sec_addr
;                sta FREEMEM+3; verify
;                lda #$01
;                sta FREEMEM+4; addr_lo
;                lda #$08
;                sta FREEMEM+5; addr_hi
;                lda #0
;                sta FREEMEM+6
;                sta FREEMEM+7
;                lda U_len
;                clc
;                adc #8
;                sta cmd_len
;                jsr U_SendCommand
;                jsr U_DumpData
;                jsr U_ReadStatusMsg
;                jmp U_Accept

;; Loads the file per DMA transfer to $0801
;; Copy this code to a place where it won't be overwritten by the file
;; For example, to $033c (cassette buffer)
;U_LoadRunFileDMA
;                ; If not idle, then abort
;                lda STATUS_REG
;                and #SR_BIT_STATE
;                beq +
;                lda #CR_BIT_ABORT
;                sta CONTROL_REG
;-               lda STATUS_REG
;                and #SR_BIT_ABORT_P
;                bne -
;+               ; Send command
;                lda #5
;                sta CMD_DATA_REG
;                lda #SOFTIEC_CMD_LOAD_EX
;                sta CMD_DATA_REG
;                lda #0
;                sta CMD_DATA_REG
;                sta CMD_DATA_REG
;                lda #CR_BIT_PUSH_CMD
;                sta CONTROL_REG
;                ; Wait no busy while DMA load
;-               lda STATUS_REG
;                and #%00110000
;                cmp #%00010000
;                beq -
;                ; Check status data
;                ldx #0
;-               lda STATUS_REG
;                and #SR_BIT_STAT_AV
;                beq +
;                ; Data available
;                lda STATUS_DATA_REG
;                sta $033c,x
;                inx
;                bne -
;+               ; Accept
;                lda CONTROL_REG
;                ora #CR_BIT_DATA_ACC
;                sta CONTROL_REG
;                ; Wait for ack
;-               lda STATUS_REG
;                and #SR_BIT_DATA_ACC
;                bne -
;;                ; If not idle, abort
;;                lda STATUS_REG
;;                and #SR_BIT_STATE
;;                beq +
;;                lda #CR_BIT_ABORT
;;                sta CONTROL_REG
;;-               lda STATUS_REG
;;                and #SR_BIT_ABORT_P
;;                bne -
;;+               
;                ; RUN
;                lda #21
;                sta $d018; upper case letters
;                ldx $ae
;                ldy $af
;                stx $2d   ; Set pointer in zeropage to end of
;                sty $2e   ; BASIC program (a.k.a. start of variables)
;                jsr $e544 ; clear screen
;                lda #0
;                sta $0800
;                jsr $A533 ; Re-link program
;                jsr $A659 ; Reset CLR, TXTPTR
;                jmp $A7AE ; Jump into interpreter loop
;                ;
;                ;jsr $e544; clear screen
;                ;lda #21
;                ;sta $d018; upper case letters
;                ;lda #'R'
;                ;sta $0277
;                ;lda #'U'
;                ;sta $0278
;                ;lda #'N'
;                ;sta $0279
;                ;lda #13
;                ;sta $027a
;                ;lda #4
;                ;sta $c6
;                rts
;U_LoadRunFileDMA_End
;LOADRUNCODE_LEN = U_LoadRunFileDMA_End - U_LoadRunFileDMA


!zone Files

U_MountDevNo    !byte 8
; Mounts disk image to drive U_MountDevNo
; Required:
; * U_MountDevNo filled
; * image filename in FREEMEM+3
; * filename length in U_len
U_MountImage    lda #DOS_CMD_MOUNT_DISK
                jsr U_PrepareCmd
                lda U_MountDevNo
                sta FREEMEM+2
                jsr U_SendCommandWithULen
                and #%00001111
                rts

; Helper
U_SendCommandWithULen
                lda U_len
                clc
                adc #3
                sta cmd_len
                jsr U_SendCommandAndGetStatus
                lda FREEMEM
                rts

; Opens file in FREEMEM+3
; Required: 
; * filename in FREEMEM+3
; * file name length in U_len
; * open attribute in SMC_U_Open+1
;   (i.e., FA_READ, FA_WRITE, FA_CREATE_NEW, FA_CREATE_ALWAYS)
; Output in zero flag (beq: "00,OK", bne: error, status msg in FREEMEM)
; X = Length of status msg
U_OpenFile      lda #DOS_CMD_OPEN_FILE
                jsr U_PrepareCmd
SMC_U_Open      lda #$FF
                sta FREEMEM+2
                jsr U_SendCommandWithULen
                cmp #$30
                bne +
                lda FREEMEM+1
                cmp #$30
+               rts

U_ind           !byte 0
U_running_ind   !byte 0
; Retrieves the filename of index U_ind in current directory
; Requires: index in U_ind
; Output:
; * file attribute in FREEMEM+1
; * filename string in FREEMEM+2
; * filename length in U_len
; * Carry clear: valid entry;
; * Carry set: error/missing entry, length/attribute/name cleared
U_GetFilenameByIndex
                jsr U_OpenDir
                jsr U_CheckStatus
                beq +
                jmp U_FilenameFailed
+               lda #0
                sta U_running_ind
                jsr U_SendReadDirCmd
                lda #<(FREEMEM+1)
                sta DATA_ADDR
                lda #>(FREEMEM+1)
                sta DATA_ADDR+1
-               jsr U_ReadDataPack
                cpx #2 ; attribute alone or EOF is not a filename
                bcc U_FilenameMissing
                lda U_running_ind
                cmp U_ind
                bcs +
                inc U_running_ind
                bcc -; jmp -
+               dex
                stx U_len
                clc
U_FilenameAbort
                ; Abort only if READ_DIR is still active.
                ; U_Abort waits for ABORT_P to clear.
                jsr U_If_not_Idle_Abort
                jmp U_Wait_Idle
U_FilenameMissing
                jsr U_FilenameAbort
U_FilenameFailed
                lda #0
                sta U_len
                sta FREEMEM+1
                sta FREEMEM+2
                sec
                rts

; Retrieves information about the opened file
; Output:
; * A:
;   0: success
;   5: no file open
;   8: no information available
; * file data record in FREEMEM in the following form
;   4 bytes: size
;   2 bytes: date
;   2 bytes: time
;   3 bytes: file extension
;   1 byte: attribute
;   x bytes: filename
;U_GetFileInfo   lda #DOS_CMD_FILE_INFO
;                jsr U_PrepareCmd
;                sta FREEMEM+1
;                lda #2
;                sta cmd_len
;                jsr U_SendCommand
;                ;
;                jsr U_ReadStatusMsg
;                lda FREEMEM+1
;                and #%00001111
;                pha
;                beq +
;                jsr U_Accept
;                jmp ++
;+               jsr U_SetFREEMEMasDATA_ADDR
;                jsr U_ReadDataPack
;++              pla
;                rts

; Reads opened small file (up to 512 bytes) to DATA_ADDR
; Requires:
; * file is opened for reading
; * DATA_ADDR filled with buffer address
U_ReadSmallFile lda #DOS_CMD_READ_DATA
                jsr U_PrepareCmd
                lda #$00
                sta FREEMEM+2
                lda #$02
                sta FREEMEM+3
                ldx #4
                stx cmd_len
                jsr U_SendCommand
                jmp U_ReadDataPack

; Writes (up to 512 bytes) to opened file
; from SMC_WriteFile+1
; Requires:
; * file is opened for writing
; * SMC_WriteFile+1 filled with source buffer address
; * file length in U_len & U_len+1 (LO/HI), not more than 512 bytes
U_WriteSmallFile
                ;jsr U_Wait_Idle
                lda STATUS_REG
                and #SR_BIT_STATE
                beq +
                jsr U_Abort
+               lda U_CurTarget
                sta CMD_DATA_REG
                lda #DOS_CMD_WRITE_DATA
                sta CMD_DATA_REG
                lda #$00
                sta CMD_DATA_REG
                sta CMD_DATA_REG
                ;
                tay
                tax
SMC_WriteFile   lda $FFFF,x
                sta CMD_DATA_REG
                inx
                bne +
                iny
+               cpy U_len+1
                bcc SMC_WriteFile
                cpx U_len
                bcc SMC_WriteFile
                jsr U_PushCmd
                jsr U_ReadStatusMsg
                jmp U_Accept

; Closes opened file
U_CloseFile     lda #DOS_CMD_CLOSE_FILE
                jsr U_PrepareCmd
                jsr U_SendCommand
                jmp U_Accept

!zone Directories
; Changes the current dir to the subdir in FREEMEM+2
; Requires dir name in FREEMEM+2 and dir name length in U_len
; Output:
; * status msg in FREEMEM
; * X: 0: success; 1: error
; * Z set on success
U_ChangeDir     lda #DOS_CMD_CHANGE_DIR
                jsr U_PrepareCmd
                ldx U_len
                inx
                inx
                stx cmd_len
                jsr U_SendCommandAndGetStatus
                ldx #0
                jsr U_CheckStatus
                beq +
                inx
+               rts

; Z set only for status "00"; preserves X and Y
U_CheckStatus
                lda FREEMEM
                cmp FREEMEM+1
                bne +
                cmp #$30
+               rts

; Opens a directory for reading
; Output in A:
; * 0: Ok
; * 1: Empty directory
; * 6: Can't open error
U_OpenDir       lda #DOS_CMD_OPEN_DIR
                jsr U_PrepareCmd
                jsr U_SendCommandAndGetStatus
                lda FREEMEM+1
                and #%00000111
-               rts

;U_NumDirStrings !byte 0 ZP
U_FileNameMaxLen!byte 0; maximal file name length
U_AbbrevChar    !byte 42; '*'
; Internal
U_max_fn_len    !byte 0
;U_is_img        !byte 0
; Reads the current directory into DATA_ADDR
; If file name is too long, the last char is replaced by
; U_AbbrevChar (to be chosen by the programmer)
; Required: U_FileNameMaxLen, U_AbbrevChar, DATA_ADDR
; Output:
; * number of entries read in U_NumDirStrings
; * strings in (DATA_ADDR)
; Each entry consists of U_FileNameMaxLen + 2 bytes in screen code:
; 1 byte for the file type (U_DIR_CHAR: dir, U_FILE_CHAR: file)
; 1 byte: space (32)
; U_FileNameMaxLen bytes: (possibly abbreviated) file name

; U_ReadDirMaxLen jsr U_OpenDir
;                 bne -
;                 ; Prepare loop
;                 lda DATA_ADDR
;                 sta $fb
;                 lda DATA_ADDR+1
;                 sta $fc
;                 ; Write ".." to start of list
;                 lda #0
;                 sta U_NumDirStrings
;                 sta bTooManyFiles
;                 lda #2
;                 sta U_max_fn_len
;                 ldy #(FILE_RECORD_LENGTH-1)
; -               lda Str_DirUp,y
;                 sta ($fb),y
;                 dey
;                 bpl -
;                 ; Read dir command
;                 jsr U_SendReadDirCmd
; ---             ; Read loop
;                 lda #FILE_RECORD_LENGTH
;                 clc
;                 adc DATA_ADDR
;                 sta DATA_ADDR
;                 sta $fb
;                 bcc +
;                 inc DATA_ADDR+1
;                 inc $fc
; --              ;
; +               inc U_NumDirStrings
;                 lda U_NumDirStrings
;                 cmp #255
;                 bne +
;                 inc bTooManyFiles
;                 jmp U_If_not_Idle_Abort
;                 ;
; +               jsr U_ReadDataPack
;                 txa; data pack length
;                 beq ++
;                 pha
;                 ; Fill U_is_img
;                 dex; Filename length
;                 txa
;                 pha
;                 tay
;                 ldx #3
; -               lda ($fb),y
;                 sta FREEMEM,x
;                 dey
;                 dex
;                 bpl -
;                 ldx #0
;                 jsr UltGetExt4
;                 sta U_is_img
;                 pla
;                 tax 
;                 ;
;                 cpx U_FileNameMaxLen
;                 bcc +
;                 ldx U_FileNameMaxLen
; +               cpx U_max_fn_len
;                 bcc +
;                 stx U_max_fn_len
; +               ; Convert dir string to output format (see above)
;                 txa
;                 pha
;                 tay
; -               lda ($fb),y
;                 ;sec
;                 ;sbc #$20
;                 ;tax
;                 ;lda AsciiToPetscii,x; <--- char conversion to Petscii
;                 jsr AsciiToPetscii
;                 iny
;                 sta ($fb),y
;                 dey
;                 dey
;                 bne -
;                 ; Y=0
;                 lda ($fb),y
;                 and #%00010000
;                 bne +
;                 ; file
;                 lda #"P"
;                 !byte $2c
; +               ; dir
;                 lda #"F"
;                 ldy #19
;                 sta ($fb),y
;                 ; Y=0,1,after last char
;                 lda U_is_img
;                 ldy #0
;                 sta ($fb),y
;                 iny
;                 lda #0
;                 sta ($fb),y
;                 ;
;                 pla
;                 tay
;                 iny
;                 iny
;                 lda #0
;                 sta ($fb),y
;                 ; Set abbrev char if necessary
;                 pla
;                 sec
;                 sbc #2
;                 cmp U_FileNameMaxLen
;                 bcc +
;                 lda U_AbbrevChar
;                 ldy #17
;                 sta ($fb),y
;                 ;
; +               lda bFileIsImage
;                 beq +
;                 lda U_NumDirStrings
;                 cmp #1
;                 bne +
;                 jmp --
; +               jmp ---
; ++              lda bFileIsImage
;                 beq +
;                 lda U_NumDirStrings
;                 cmp #2
;                 bcc +
;                 dec U_NumDirStrings
; +               rts
;BackDir         !byte 32,32,'.','.',0

U_ReadDirMaxLen lda #0
                sta U_NumDirStrings
                sta bTooManyFiles
                ldy #2
                sty U_max_fn_len
                jsr U_OpenDir
                cmp #2 ; 0: entries available, 1: empty directory
                bcs - ; leave an empty list on an open error
                pha
                ; Prepare loop
                lda DATA_ADDR
                sta $fb
                lda DATA_ADDR+1
                sta $fc
                ; Write ".." to start of list
                ldy #(FILE_RECORD_LENGTH-1)
-               lda Str_DirUp,y
                sta ($fb),y
                dey
                bpl -
                lda #32
                ldx #2
-               ldy UltExtPos,X
                sta ($fb),y
                dex
                bpl -

;                 ldy #4
; -               lda BackDir,y
;                 sta ($fb),y
;                 dey
;                 bpl -
;                 ldy #18
;                 lda #32
;                 sta ($fb),y
;                 iny
;                 lda #"f"
;                 sta ($fb),y

                ; Empty directories still contain our ".." entry.
                pla
                beq +
                inc U_NumDirStrings
                rts
                ; Read dir command
+               jsr U_SendReadDirCmd
---             ; Advance pointer by one record
                lda #FILE_RECORD_LENGTH
                clc
                adc $fb
                sta $fb
                bcc +
                inc $fc
--              ;
+               inc U_NumDirStrings
                lda U_NumDirStrings
                cmp #255
                bne +
                inc bTooManyFiles
                jmp U_If_not_Idle_Abort
                ; Read entry into FREEMEM
+               jsr U_FREEMEM_TO_DATA_ADDR
                lda #1
                sta max_one_block
                jsr U_ReadDataPack
                txa
                bne +
                jmp U_RD_End
+               dex
                stx U_len
                ; File/folder marker
                lda FREEMEM
                and #%00010000
                bne +
                lda #"P"
                !byte $2c
+               lda #"F"
                ldy #19
                sta ($fb),y
                ; Determine displayed filename length
                ldx U_len
                cpx U_FileNameMaxLen
                bcc +
                ldx U_FileNameMaxLen
+               cpx U_max_fn_len
                bcc +
                stx U_max_fn_len
                ; Copy abbreviated filename
+               txa
                tay
                beq +
-               lda FREEMEM,y
                jsr AsciiToPetscii
                iny
                sta ($fb),y
                dey
                dey
                bne -
                ; Terminate filename
+               txa
                tay
                iny
                iny
                lda #0
                sta ($fb),y
                ; Set abbreviation character if necessary
                lda U_FileNameMaxLen
                cmp U_len
                bcs +
                lda U_AbbrevChar
                ldy #17
                sta ($fb),y
+               ; Initialize extension
                lda #32
                ldy #0
                sta ($fb),y
                iny
                sta ($fb),y
                ldy #18
                sta ($fb),y
                ; Directories have no extension
                lda FREEMEM
                and #$10
                bne UltExtDone
                ; Find last dot
                ldx U_len
                cpx #3
                bcc UltExtDone
UltExtFind      lda FREEMEM,x
                cmp #"."
                beq UltExtFound
                dex
                bne UltExtFind
                beq UltExtDone
UltExtFound     cpx U_len
                beq UltExtDone
                ldy #0
                ; Copy up to three extension characters
UltExtCopy      inx
                jsr UltExtCharToPet
                sta ($fb),y
                cpx U_len
                beq UltExtDone
                cpy #18
                beq UltExtDone
                iny
                cpy #2
                bne UltExtCopy
                ldy #18
                bne UltExtCopy
UltExtDone      ; Existing image-directory handling
                lda bFileIsImage
                beq +
                lda U_NumDirStrings
                cmp #1
                bne +
                jmp --
+               jmp ---
U_RD_End        lda bFileIsImage
                beq +
                lda U_NumDirStrings
                cmp #2
                bcc +
                dec U_NumDirStrings
+               rts

; Convert extension character to uppercase PETSCII
; X = index in FREEMEM
UltExtCharToPet lda FREEMEM,x
                cmp #$61
                bcc +
                cmp #$7b
                bcs +
                and #$df
+               jmp AsciiToPetscii

; Goes up in path
; Output in A:
; * 0: Ok
; * 3: Error (status msg in FREEMEM)
U_GoUpDir       lda #DOS_CMD_CHANGE_DIR
                jsr U_PrepareCmd
                lda #'.'
                sta FREEMEM+2
                sta FREEMEM+3
                lda #4
                sta cmd_len
                jsr U_SendCommandAndGetStatus
                jsr U_CheckStatus
                beq +
                lda #3
                rts
+               lda #0
                rts

; Sets Ultimate's path to Root
U_GotoRoot      jsr U_GetPath
                stx ZP_5F
                ; Get number of /'s in path
                ldx #0
                ldy #0
-               lda ($fb),y
                cmp #47; '/'
                bne +
                inx
+               iny
                cpy ZP_5F;U_PathLen
                bcc -
                ;
                cpx #2
                bcc +; already root
                dex
                txa
                tay
                ; do "cd.." y times
-               jsr U_GoUpDir
                dey
                bne -
+               rts

!zone Conversions
AsciiToPetscii  cmp #$40
                bcc ascii_done        ; $20-$3f remain unchanged
                beq ascii_at          ; $40 -> $00
                cmp #$5b
                bcc ascii_letter      ; $41-$5a -> $61-$7a
                cmp #$60
                bcc ascii_5x          ; $5b-$5f special chars
                beq ascii_grave       ; $60 -> $27
                cmp #$7b
                bcc ascii_letter      ; $61-$7a -> $41-$5a
                ; $7b-$7f
                cmp #$7c
                beq ascii_pipe        ; $7c -> $7d
                lda #$3f              ; $7b,$7d,$7e,$7f -> "?"
ascii_done      rts
ascii_letter    eor #$20              ; swap upper and lower case
                rts
ascii_at        lda #$00
                rts
ascii_grave     lda #$27              ; ` -> '
                rts
ascii_pipe      lda #$7d              ; | -> PETSCII $7d
                rts
; Special chars $5b-$5f:
; $5b -> $5b
; $5c -> $2f
; $5d -> $5d
; $5e -> $1e
; $5f -> $a4
ascii_5x        cmp #$5c
                beq ascii_backslash
                cmp #$5e
                beq ascii_caret
                cmp #$5f
                bne ascii_done        ; $5b and $5d remain
                lda #$a4              ; _
                rts
ascii_backslash lda #$2f              ; \ -> /
                rts
ascii_caret     lda #$1e              ; ^
                rts
; Use as follows:
;                lda petscii
;                sec
;                sbc #$20
;                tay
;                lda AsciiToPetscii,y
; Starts at ASCII $20
;AsciiToPetscii  !byte $20,$21,$22,$23,$24,$25,$26,$27,$28,$29,$2A,$2B,$2C,$2D,$2E,$2F;20-2f
;                !byte $30,$31,$32,$33,$34,$35,$36,$37,$38,$39,$3A,$3B,$3C,$3D,$3E,$3F;30-3f
;                !byte $00,$61,$62,$63,$64,$65,$66,$67,$68,$69,$6A,$6B,$6C,$6D,$6E,$6F;40-4f
;                !byte $70,$71,$72,$73,$74,$75,$76,$77,$78,$79,$7A,$5B,$2f,$5D,$1E,$A4;50-5f (5c ("\") --> "/")
;                !byte $27,$41,$42,$43,$44,$45,$46,$47,$48,$49,$4A,$4B,$4C,$4D,$4E,$4F;60-6f (60 ("`") --> "'")
;                !byte $50,$51,$52,$53,$54,$55,$56,$57,$58,$59,$5A,$3f,$7d,$3f,$3f,$3f;70-7f (7b,7d-7f: "?"; 7c ("|") --> 7d)
!zone System
U_Reboot        lda #4
                sta FREEMEM
                lda #6
                sta FREEMEM+1
                lda #2
                sta cmd_len
                jmp U_SendCommand
