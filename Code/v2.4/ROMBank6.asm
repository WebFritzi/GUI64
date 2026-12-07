; ROM bank 6: game control, startup, disk helpers, Viewer, copy and conversions.
; Complete image at $8000-$9FFF, assembled once by GUI64.asm.
; RAM entries and mutable state remain in their corresponding RAM modules.
BANK_6_ROMStart = *

; --- Game loading and shared Krill guard ---
; ROM bank 6: game transfers through the same RAM core used for Apps.
; All state that must survive a PRG write is below $0801.
Krill_GameName       = KRILL_GAME_STATE       ; 17-byte terminated filename
Krill_GameDD00       = KRILL_GAME_STATE+17
Krill_GameDD02       = KRILL_GAME_STATE+18
Krill_GameNext       = KRILL_GAME_STATE+19
Krill_GameReady      = KRILL_GAME_STATE+21
Krill_GameWritten    = KRILL_MDGAMEWRITTEN
Krill_GameSavedZP    = KRILL_GAME_STATE+24    ; $07E8-$07EF
Krill_GameWrap       = KRILL_MDGAMEWRAP
Krill_GameStatus     = KRILL_GAME_STATE+33
!if Krill_GameStatus >= KRILL_MDAPPMODE { !error "Game state overlaps transfer mode" }

Krill_ROMLoadGame
                sei
                cld
                lda Krill_SavedDD00
                sta Krill_GameDD00
                lda Krill_SavedDD02
                sta Krill_GameDD02
                ldx #7
-               lda $e0,x
                sta Krill_GameSavedZP,x
                dex
                bpl -
                ldx #16
-               lda Str_FileName,x
                sta Krill_GameName,x
                dex
                bpl -
                lda #0
                sta Krill_GameReady
                sta Krill_GameWritten
                sta Krill_GameWrap
                sta KRILL_MDAPPERROR
                sta error_code
                lda #2
                sta KRILL_MDAPPMODE
                lda $ba
                cmp CurDeviceNo
                beq +
                lda #5
                sta error_code
                jmp Krill_GameFinish
+               ldx #<Krill_GameName
                ldy #>Krill_GameName
                clc
                jsr KRILL_CORE_OPENFILE
                bcc Krill_GamePoll
                jmp Krill_GameTransferError
Krill_GamePoll jsr KRILL_CORE_POLLBLOCK
                sta Krill_GameStatus
                bcs Krill_GameDone
                lda KRILL_MDAPPERROR
                bne Krill_GameBoundsError
                jsr Krill_GameProgress
                jmp Krill_GamePoll
Krill_GameDone lda Krill_GameStatus
                bne Krill_GameTransferError
                lda KRILL_MDAPPERROR
                bne Krill_GameBoundsError
                lda Krill_GameWritten
                beq Krill_GameBoundsError ; no executable payload
                lda Krill_GameWrap
                bne +
                lda KRILL_ENDADDRLO
                cmp KRILL_LOADADDRLO
                lda KRILL_ENDADDRHI
                sbc KRILL_LOADADDRHI
                bcc Krill_GameBoundsError
                bne +
                lda KRILL_ENDADDRLO
                cmp KRILL_LOADADDRLO
                beq Krill_GameBoundsError
+               lda KRILL_LOADADDRLO
                sta jmp_boot+1
                lda KRILL_LOADADDRHI
                sta jmp_boot+2
                lda KRILL_ENDADDRLO
                sta $ae
                lda KRILL_ENDADDRHI
                sta $af
                lda Krill_GameWrap
                beq +
                lda #0
                sta $ae
                sta $af
+               jsr Krill_GameFillMotion
                jmp Krill_GameFinish
Krill_GameBoundsError
                lda #32
                sta error_code
                bne Krill_GameFinish
Krill_GameTransferError
                cmp #$fe
                beq +
                lda #4
                !byte $2c
+               lda #5
                sta error_code
Krill_GameFinish
                jsr KRILL_CORE_CLOSEFILE
                ; Uninstall directly: FREEMEM may already contain game data.
                lda #$3f
                sta $dd02
-               bit $dd00
                bpl -
                bvc -
                lda Krill_GameDD00
                sta $dd00
                lda Krill_GameDD02
                sta $dd02
                lda #0
                sta KRILL_MDAPPMODE
                lda Krill_GameWritten
                bne +
                lda #0
                sta Krill_NativeActive ; GUI remains intact on an early error.
+               ldx #7
-               lda Krill_GameSavedZP,x
                sta $e0,x
                dex
                bpl -
                lda Krill_GameWritten
                rts

; Same progress calculation as Apps; its three bytes must survive GUI overwrite.
Krill_GameProgress
                lda KRILL_ENDADDRHI
                beq Krill_GameProgressDone
                lda Krill_GameReady
                bne Krill_GameProgressCompare
                lda KRILL_LOADADDRLO
                sta Krill_GameNext
                lda KRILL_LOADADDRHI
                sta Krill_GameNext+1
                lda #1
                sta Krill_GameReady
                jsr Krill_GameProgressAdvance
Krill_GameProgressCompare
                lda MOTION_COUNTER
                cmp #17
                beq Krill_GameProgressDone
                lda KRILL_ENDADDRLO
                cmp Krill_GameNext
                lda KRILL_ENDADDRHI
                sbc Krill_GameNext+1
                bcc Krill_GameProgressDone
                jsr Krill_GameMotion
                jsr Krill_GameProgressAdvance
                jmp Krill_GameProgressCompare
Krill_GameProgressDone
                rts
Krill_GameProgressAdvance
                clc
                lda Krill_GameNext
                adc BYTES_PER_PROGBIT_LO
                sta Krill_GameNext
                lda Krill_GameNext+1
                adc BYTES_PER_PROGBIT_HI
                sta Krill_GameNext+1
                rts
Krill_GameMotion
                inc MOTION_COUNTER
                ldx MOTION_COUNTER
!ifdef WIN {
                lda #CL_DARKBLUE
                sta CLRMEM+451,x
} else {
                lda #CL_DARKGRAY
                sta CLRMEM+491,x
}
                rts
Krill_GameFillMotion
                ldx MOTION_COUNTER
                bpl +
                ldx #0
+
-               !ifdef WIN {
                    lda #CL_DARKBLUE
                    sta CLRMEM+451,x
                } else {
                    lda #CL_DARKGRAY
                    sta CLRMEM+491,x
                }
                inx
                cpx #18
                bcc -
                ldx #80
-               jsr Pause
                dex
                bpl -
                rts
Krill_GameControlEnd = *
!if Krill_GameControlEnd > KRILL_MDGUARDBODY { !error "Game control overlaps shared ROM guard" }
                !fill KRILL_MDGUARDBODY - *, $ff
                !bin "build/krill/guard.bin"

; --- Startup-only initialization and WiC64 time ---
Startup_ROMStart = *
; ROM bank 6, after the shared Krill guard. Startup-only, before GUI IRQ.
; X=0: clock init; X=1: globals. All mutable values remain in GUI64 RAM.
Startup_ROMDispatch
                txa
                bne SetGlobals
                jsr GetWiC64Time
                jmp TODInit
;Once called, never changes
SetGlobals      ; Install mouse pointer sprites
                lda #<SP_Mouse0
                sta SPRPTR_0
                lda #<SP_Mouse1
                sta SPRPTR_1
                ; Set initial values
                ldx #0; CL_BLACK
                stx col0
                stx FRAMECOLOR
                stx BKGCOLOR
                stx MULTICOLOR2
                stx PATH_A
                stx PATH_A+1
                stx PATH_B
                stx PATH_B+1
                stx PATH_U
                stx PATH_U+1
                inx; CL_WHITE
                stx col1
                stx MULTICOLOR1
                ; Turn on sprites
                +LDA_WM %00111111, %00000011
                sta VIC+21
                ;
                lda #"a"
                sta PATH_A_EX
                lda #"b"
                sta PATH_B_EX
                lda #"U"
                sta PATH_U_EX
                lda #":"
                sta PATH_A_EX+1
                sta PATH_B_EX+1
                sta PATH_U_EX+1
!ifdef WIN{
                lda #3
                ldx bIsUltimate
                beq +
                lda #4
+               sta CbmMenuItems
                asl
                tax
                dex
                stx Menu_Start+2
                ;
                inx
                inx
                stx CbmMenuHeight
                
                ;; Draw Commodore sprites
                ;lda #<SP_Commodore1
                ;sta SPRPTR_2
                ;lda #<SP_Commodore2
                ;sta SPRPTR_3
                ;lda #CL_DARKBLUE
                ;sta col2
                ;lda #CL_RED
                ;sta col3
                ;lda #28
                ;sta xPos2
                ;sta xPos3
                ;lda #232
                ;sta yPos2
                ;sta yPos3
}
!ifdef MAC{
                ldy #3
                ldx bIsUltimate
                beq +
                iny
+               sty Menu_System+2
}
                rts
TODInit         sei             ; accounting for NMIs is not needed when
                lda #$00        ; used as part of application initialisation
                sta $dc08       ; TO1TEN start TOD - in case it wasn't running
-               cmp $dc08       ; TO1TEN wait until tenths
                beq -           ; register changes its value

                lda #$ff        ; count from $ffff (65535) down
                sta $dc04       ; TI1ALO both timer A register
                sta $dc05       ; TI1AHI set to $ff

                lda #%00010001  ; bit seven = 0 - 60Hz TOD mode
                sta $dc0e       ; CI1CRA start the timer

                lda $dc08       ; TO1TEN
-               cmp $dc08       ; poll TO1TEN for change
                beq -

                lda $dc05       ; TI1AHI expect (approximate) $7f4a $70a6 $3251 $20c0
                cli

                ldx #$01
                cmp #$51        ; about the middle (average is $50c0)
                bcs +
                ldx #$81        ; bit seven = 1 - 50Hz TOD mode
+               stx $dc0e       ; CI1CRA stop the timer and set TOD frequency
                ; WiC64
                lda Clock; std
                sta $dc0b ;Set TOD-Clock (hours)
                lda Clock+1; min
                sta $dc0a ;- (minutes)
                lda Clock+2; sec
                sta $dc09 ;- (seconds)
                lda #$00
                sta $dc08 ;- (deciseconds)
                rts
; --- WiC64 time driver ---
;Get time from WIC64
;Addon by RH70 in 12/2025

default_timeout = $02 ; $02 = ~ 1 sec.; adjustable via $ab (z_timeout)
; $10 = ~ 20 sec.
z_timeout       = $ab ; length of timeout (1 short, max 255 - real loooong)
z_error         = z_timeout ; (=0 means timeout)
safe_area       = $0334   ; for load-routine

c1              = MouseInfo  ; counter 1
c2              = MouseInfo+1; counter 2
c3              = MouseInfo+2; counter 3
;std             = Clock
;min             = Clock+1
;sek             = Clock+2

ReadBCD2        jsr read_byte
                jsr read_byte
                ;sec
                ;sbc #$30
                and #$0f
                asl
                asl
                asl
                asl
                sta $fb
                jsr read_byte
                ;sec
                ;sbc #$30
                and #$0f
                ora $fb
                rts

GetWiC64Time    jsr wic64_init
                ;
                lda $dd00
                ora #$04 
                sta $dd00
                lda #$ff 
                sta $dd03
                lda $dd0d
                ;
                jsr com_out
                bcc goon
                rts          ; No WIC64 detected
goon            sei          ; init reading
                ldy #$00     ; set port B to input
                sty $dd03   
                lda $dd00
                and #$fb     ; PA2 LOW: WiC in send-mode
                sta $dd00   
                jsr read_byte
                bcs ++
                jsr read_byte
                jsr ReadBCD2
                sta Clock
                cmp #$13
                bcc okay
                sed; sec
                sbc #$12
                cld
                ora #$80
                sta Clock
                ;cld
okay            jsr ReadBCD2
                sta Clock+1
                ;
                jsr ReadBCD2
                sta Clock+2
                ;
                jsr u_wic64_exit
++              cli
                rts

read_byte       jsr wait_handshake
                lda $dd01   ; read byte from WiC64 (userport)
                rts

wait_handshake  lda z_timeout   ; handshake always with timeout
                bne +
                lda #$01    ; if z_error/z_timeout = 0 (timeout occured), shorten the following handshakes
+               sta c3      ; looplength for timeout
                sta c2      ; z_timeout * z_timeout
-               lda $dd0d   ; check handshake
                and #$10          ; wait for NMI FLAG2
                bne hs_rts    ; handshake ok - return
                dec c1      ; inner loop: 256 passes
                bne -
                dec c2      ; outer loops: z_timeout * z_timeout
                bne -
                dec c3      
                bne -
                lda #$00    ; timeout occurred!
                sta z_error   ; $00=timeout, $01-$ff=OK!
                sec
                rts
hs_rts          clc
                rts

; WiC64 init (set ESP in read-mode)
wic64_init      lda $dd02
                ora #$01
                sta $dd02   ; WiC init
                lda #default_timeout  ; set timeout
                sta z_timeout
                rts
    
wic64_ESP_read  ; set WiC64 to 'read-mode'
u_wic64_exit    lda #$ff    ; direction Port B out 
                sta $dd03
                lda $dd00
                ora #$04    ; set PA2 to HIGH = WiC64 ready for reading data from C64
                sta $dd00
                rts
        
com_out         jsr wic64_ESP_read
                ldx #0
-               lda timecom,x
                sta $dd01
                jsr wait_handshake
                bcs +
                inx
                cpx #4
                bcc -
                clc
+               rts

timecom         !TEXT "W",04,0,$15

Startup_ROMEnd = *

; --- Drive detection and disk operations ---
; Drive identification and internal disk helpers in bank 6.
; Mutable values stay in RAM; decimal conversion also runs in this bank.
cmdinfo         !pet "m-r"
                !byte $a4,$fe,$02,$0d
; CBM drive info at $e5c5 in drive ROM
cbminfo         !pet "m-r"
                !byte $c5,$e5,$02,$0d
; 1581 drive info at $a6e8 in drive ROM
info1581        !pet "m-r"
                !byte $e8,$a6,$02,$0d
DriveDetect_ROM ldy #0
                sty driveType
                ldx CurDeviceInd
                tya
                sta DriveType,x ; clear the old type even if the device is absent
                ; Check drive
                sty STATUS
                lda CurDeviceNo
                jsr LISTEN; opens the device for listening
                lda #$ff; Secondary address - $0f OR'ed with $f0 to open
                jsr LSTNSA; opens the channel with sa of 15
                lda STATUS; check the status byte
                bpl +
                ; ERROR
                rts
                ;
+               jsr openchannel
                ldx #<cmdinfo; check to see if it is a CMD drive first
                ldy #>cmdinfo
                jsr opentwo
                jsr CHRIN
                cmp #70; is it 'f' for FD series drives?
                bne +
                jsr CHRIN; get next character
                cmp #68; is it 'd' for FD series drives?
                bne l2
                lda #5;#$e0; indicates that it is a FD drive at device number
                bne getdrive
+               cmp #72; is it 'h' for HD series drives?
                bne +
                jsr CHRIN; get next character
                cmp #68; is it 'd' for HD series drives?
                bne l2
                lda #6;#$c0; indicates that it is a HD drive at device number
                bne getdrive; relative JMP
+               cmp #82; is it 'r' for RL/RD series?
                bne l2
                jsr CHRIN; get next character
                cmp #68; is it 'd' for RD series?
                bne +
                lda #7;#$f0; indicates that it is a RD drive at device number
                bne getdrive; relative JMP
+               cmp #76; is it 'l' for RL series?
                bne l2
                lda #8;#$80; indicates that it is a RAMLink drive at device number
                bne getdrive; relative JMP
l2              ; Check for CBM devices
                jsr closechannel; close command channel
                jsr openchannel
                ldx #<cbminfo; check to see if it is a 1541/1571 drive
                ldy #>cbminfo
                jsr opentwo
                jsr CHRIN; gets the drive info
                cmp #53; is it '5' for the 15xx drives?
                bne l3
                jsr CHRIN; gets the next number
                cmp #52; is it '4' for the 1541?
                bne +
                lda #2;#41; indicates a 1541 at that device number
                bne getdrive; relative JMP
+               cmp #55; is it '7' for the 1571?
                bne l3
                lda #3;#71; indicates a 1571 at that device number
                bne getdrive; relative JMP
l3              ; Polls for a 1581 drive
                jsr closechannel; closes the command channel
                jsr openchannel
                ldx #<info1581; check to see if it is a 1581 drive
                ldy #>info1581
                jsr opentwo
                jsr CHRIN; gets the drive info
                cmp #53; is it a '5' for a 15xx drive?
                bne l4
                jsr CHRIN; gets the next drive number
                cmp #56; is it a '8' for a 1581?
                bne l4
                lda #4;#81; indicates a 1581 at that device number
                bne getdrive; relative JMP
l4              ; foreign drive- just mark it as foreign
                lda #1; indicates a foreign device number
                ;bne getdrive; relative JMP
getdrive        sta driveType
                jsr closechannel
                ;
                ldx CurDeviceInd
                lda cmp_tab,x
                sta FREEMEM+$100
                lda driveType
                sta DriveType,x
                ldy y_tab,x
                ;lda driveType
                asl
                asl
                tax
-               lda Str_DriveTypes,x
                sta Str_DriveType,y
                ;lda Str_DiskSpace,x
                ;sta Str_DiskSize,y
                inx
                iny
                cpy FREEMEM+$100
                bcc -
                rts
                
y_tab           !byte 0,4
cmp_tab         !byte 4,8

closechannel    jsr CLRCHN
                lda #$0f; lfn
                jmp CLOSE; and closes it

; Opens the command channel and issues a command
openchannel     lda #$0f; lfn
                tay; sa for command channel
                ldx CurDeviceNo
                jsr SETLFS; set up the open sequence
                lda #$07; length of command (m-r command)
                rts

opentwo         jsr SETNAM; sends the command
                jsr OPEN; opens the file
                ldx #$0f; lfn
                jmp CHKIN; redirect input

; Internal disk helpers share the RAM gate. Return the selected ROM bank in A.
Disk_ROMDispatch
                lda Disk_ROMEntryLo,x
                sta Disk_ROMCallTarget+1
                lda Disk_ROMEntryHi,x
                sta Disk_ROMCallTarget+2
                lda Disk_ROMEntryBank,x
                rts

Disk_ROMEntryLo !byte <DriveDetect_ROM, <WriteProtect_ROM, <GetDiskValues_ROM
                !byte <RenameDisk_ROM, <RenameFile_ROM, <DeleteFile_ROM
                !byte <DeleteRaw_ROM, <FormatDisk_ROM
                !byte <GotoRootFullExt_ROM, <ChangeDir_ROM
                !byte <CreateDirectory_ROM, <CreateImageFile_ROM
Disk_ROMEntryHi !byte >DriveDetect_ROM, >WriteProtect_ROM, >GetDiskValues_ROM
                !byte >RenameDisk_ROM, >RenameFile_ROM, >DeleteFile_ROM
                !byte >DeleteRaw_ROM, >FormatDisk_ROM
                !byte >GotoRootFullExt_ROM, >ChangeDir_ROM
                !byte >CreateDirectory_ROM, >CreateImageFile_ROM
Disk_ROMEntryBank !byte BANK_6,BANK_6,BANK_6,BANK_6,BANK_6,BANK_6,BANK_6,BANK_6
                  !byte BANK_0,BANK_0,BANK_0,BANK_0

writeprot_cmd   !pet "m-r", $1e, 0, 1
; Detects write protection of disk if 1541
; Expects DeviceNumber filled
; Output: 0/1/2 in WriteProtected
;         0: no, 1: yes, 2: n.a.
WriteProtect_ROM lda #2
                sta res
                lda driveType
                cmp #2
                bne ++
                ; It's a 1541 drive
                lda #0
                sta res
                ; Wait a second...
                tax; ldx #0
--              tay; ldy #0
-               dey
                bne -
                dex
                bne --
                ;
                lda #0
                sta $90
                lda CurDeviceNo
                jsr LISTEN
                lda #$6f
                jsr LSTNSA
                bit $90
                bmi +
                ldy #$00
-               lda writeprot_cmd,y
                jsr IECOUT
                iny
                cpy #06
                bne -
                jsr UNLSTN
                lda #$00
                sta $90
                lda CurDeviceNo
                jsr TALK
                lda #$6f
                jsr TALKSA
                jsr IECIN
                cmp #$10
                beq +
                lda #1
                sta res
+               php
                jsr UNTALK
                plp
                ; Write to WriteProtected
++              ldx CurDeviceInd
                lda res
                sta WriteProtected,x
                rts

; Tables for GetDiskValues
;GDV_SourceLo    !byte <disk_size
;                !byte <real_num_files
;                !byte <occupied
;                !byte <free_blocks

;GDV_SourceHi    !byte >disk_size
;                !byte >real_num_files
;                !byte >occupied
;                !byte >free_blocks

GDV_SourceLo    !byte <disk_size
                !byte <occupied
                !byte <free_blocks
                !byte <real_num_files

GDV_SourceHi    !byte >disk_size
                !byte >occupied
                !byte >free_blocks
                !byte >real_num_files

;GDV_DestLo      !byte <Str_DiskSize
;                !byte <Str_NumFiles
;                !byte <Str_Occupied
;                !byte <Str_BlocksFree

;GDV_DestHi      !byte >Str_DiskSize
;                !byte >Str_NumFiles
;                !byte >Str_Occupied
;                !byte >Str_BlocksFree

; Requires:
; disk_size, real_num_files, occupied, free_blocks
GetDiskValues_ROM ; Offset in destination strings:
                ; Drive A = 0
                ; Drive B = 4
                ldx CurDeviceInd
                txa
                asl
                asl
                sta ZP_5F
                ; Fill binary/static data
                lda max_fn_len_plus2
                sta Max_Fn_Len_Plus2,x
                ;
                lda free_blocks
                sta BlocksFreeHexLo,x
                lda free_blocks+1
                sta BlocksFreeHexHi,x
                ;
                lda disk_size
                sta DiskSizeHexLo,x
                lda disk_size+1
                sta DiskSizeHexHi,x
                ; Convert four 16-bit values
                ldx #3
--              ; Source -> FBFC
                lda GDV_SourceLo,x
                sta $fb
                lda GDV_SourceHi,x
                sta $fc
                ; Destination -> FDFE
                ; plus 0 for drive A or 4 for drive B
                ;lda GDV_DestLo,x
                ;clc
                ;adc ZP_5F
                ;sta $fd
                ;lda GDV_DestHi,x
                ;adc #0
                ;sta $fe
                txa
                asl
                asl
                asl
                adc ZP_5F
                adc #<Str_DiskSize
                sta $fd
                lda #>Str_DiskSize
                adc #0
                sta $fe
                ; Source value -> file_size
                jsr AddrInFBtofile_size
                ; Y = 0
                ; X will be destroyed by conversion
                txa
                pha
                dey
                jsr ConvertToDecStr_ROM
                pla
                tax
                ;
                dex
                bpl --
                rts

renam_dsk_hlp   ; 1581
                !byte "4", "0", 0
                ; 1541
                !byte "1", "8", "4"
renam_dsk_cmd4  !pet "i0",0

RenameDisk_ROM
                ;
                ldx CurDeviceInd
                lda IsDiskDrive,x
                beq ++
                ; Is a disk drive
                lda DriveType,x
                cmp #4
                bcc Prepare1541; 1541
                ; 1581
                bcs Prepare1581
++              ; Not a disk drive
                lda IsDiskImage,x
                beq Prepare1541; Folder (or virtual device in VICE), works only for d64 images as virtual device in VICE
                ; Disk image
                cmp #3
                bcc Prepare1541
                beq Prepare1581
                rts
Prepare1581     ldx #0
                beq Prepare15X1_Hlp; takes branch
Prepare1541     ldx #3
Prepare15X1_Hlp lda renam_dsk_hlp,x
                sta renam_dsk_cmd1+7
                sta renam_dsk_cmd3+7
                sta renam_dsk_cmd2+6
                inx
                lda renam_dsk_hlp,x
                sta renam_dsk_cmd1+8
                sta renam_dsk_cmd3+8
                inx
                lda renam_dsk_hlp,x
                sta renam_dsk_cmd2+7
                sta renam_dsk_cmd2+8
                ; Rename disk
                lda #15
                sta channel
                jsr CloseChannel
                lda #"I"
                sta FREEMEM
                lda #"0"
                sta FREEMEM+1
                lda #":"
                sta FREEMEM+2
                lda #3
                jsr OpenChannel
                lda error_code
                bne ++
                ;
                lda #8
                sta channel
                jsr CloseChannel
                lda #"#"
                sta FREEMEM
                ;lda #0
                ;sta FREEMEM+1
                lda #1;2
                jsr OpenChannel
                lda error_code
                bne ++
                ; Map BASIC back in for STROUT
                ;lda #55
                ;sta $01
                ; print#15,"u1:"8;0;18;0:rem track 18,sector 0 lesen
                ldx #15
                jsr CHKOUT
                lda #<renam_dsk_cmd1
                ldy #>renam_dsk_cmd1
                jsr STROUT_CLRCHN
                ; print#15,"b-p:"8;144:rem pointer aufdisknamen setzen
                ldx #15
                jsr CHKOUT
                lda #<renam_dsk_cmd2
                ldy #>renam_dsk_cmd2
                jsr STROUT_CLRCHN
                ; print#8,nn$;:rem neuen disknamen setzen
                ldx #8
                jsr CHKOUT
                jsr StrDialogEditToFD
                lda $fd
                ldy $fe
                jsr STROUT_CLRCHN
                ldy #15
                jsr KillSpaces
                ; print#15,"u2:"8;0;18;0:rem auf disk schreiben
                ldx #15
                jsr CHKOUT
                lda #<renam_dsk_cmd3
                ldy #>renam_dsk_cmd3
                jsr STROUT_CLRCHN
                ; print#15,"i0"
                ldx #15
                jsr CHKOUT
                lda #<renam_dsk_cmd4
                ldy #>renam_dsk_cmd4
                jsr STROUT_CLRCHN
                ;
++              ; Close channels
                lda #8
                jsr CLOSE
                lda #15
                jsr CLOSE
                lda #53
                ; The RAM caller restores GUI mapping after ROM has been hidden.
-               rts

RenameFile_ROM
                lda #"R"
                sta FREEMEM
                lda #":"
                sta FREEMEM+1
                jsr SelectControl3
                ldx ControlIndex+EDITSL_CARETPOS
                lda #"="
                sta FREEMEM+2,x
                jsr DlgEditToFreMem
                ldx ControlIndex+EDITSL_CARETPOS
                inx
                txa
                clc
                adc #<(FREEMEM+2)
                sta $fb
                lda #>(FREEMEM+2)
                adc #0
                sta $fc
                ldy #$ff
-               iny
                lda Str_FileName,y
                sta ($fb),y
                bne -
                ;
                ldx #$ff
-               inx
                lda FREEMEM,x
                bne -
                txa
                jmp DiskSendCommand

DeleteFile_ROM
                lda Str_FileType
                cmp #"F"
                bne DeleteRaw_ROM
                ; Delete directory
                lda #"R"
                sta FREEMEM
                lda #"D"
                sta FREEMEM+1
                jsr Str_FnToFreeMem
                inx
                inx
                inx
                jmp +
DeleteRaw_ROM   ; Delete file
                lda #"S"
                sta FREEMEM
                lda #":"
                sta FREEMEM+1
                ldx #$ff
-               inx
                lda Str_FileName,x
                sta FREEMEM+2,x
                bne -
                inx
                inx
+               txa ; command length
                jmp DiskSendCommand

FormatDisk_ROM  lda ControlIndex+EDITSL_CARETPOS
                pha
                lda #"N"
                sta FREEMEM
                lda #":"
                sta FREEMEM+1
                pla
                tax
                tay
                iny
                iny
                jsr DlgEditToFreMem
                ; Check radio buttons
                tya
                pha
                jsr SelectControl2
                pla
                tay
                lda ControlHilIndex
                beq +
                ; Full format (with ID)
                lda #","
                sta FREEMEM,y
                iny
                lda #"I"
                sta FREEMEM,y
                iny
                lda #"D"
                sta FREEMEM,y
                iny
+               tya
                jmp DiskSendCommand

DlgEditToFreMem dex
-               lda Str_DialogEdit,x
                sta FREEMEM+2,x
                dex
                bpl -
                rts




; --- Krill Viewer loading ---
; ROM bank 6: headerless, bounded Viewer reads; all original file bytes are kept.
; Reuse installer/App scratch. The existing $6300-$63FF discard page stages blocks.
Krill_ViewerDest = KRILL_INSTALL_STATE_RAM+16 ; $64E3-$64E4: original receive base
Krill_ViewerIndex = KRILL_INSTALL_STATE_RAM+18 ; $64E5: initial receive Y
Krill_ViewerReady = KRILL_INSTALL_STATE_RAM+19
Krill_ViewerSeen = KRILL_INSTALL_STATE_RAM+20 ; four-byte block bitmap
Krill_ViewerProbe = KRILL_INSTALL_STATE_RAM+25 ; disambiguate empty file / not found
Krill_ViewerRemaining = KRILL_INSTALL_STATE_RAM+24
Krill_ViewerBlocks = (FILEVIEWERBUF_END-FILEVIEWERBUF_START+253)/254
!if Krill_ViewerBlocks > 32 { !error "Viewer prefix exceeds block bitmap" }
!if Krill_ViewerDest != $64e3 { !error "Viewer destination differs from Krill config" }
!if Krill_ViewerIndex != $64e5 { !error "Viewer index differs from Krill config" }
!if Krill_ViewerReady != $64e6 { !error "Viewer flag differs from Krill config" }
!if Krill_ViewerProbe >= WND_HEAP { !error "Viewer state exceeds FREEMEM" }
!if (FILEVIEWERBUF_START & $ff) != 0 { !error "Viewer start must be page aligned" }
!if FILEVIEWERBUF_END != $fffa { !error "Viewer must stop before hardware vectors" }

Krill_ROMLoadViewer
                sei
                cld
                ldx #7
-               lda $e0,x
                sta Krill_AppSavedZP,x
                dex
                bpl -
                lda #0
                sta error_code
                sta KRILL_MDAPPERROR
                sta Krill_ViewerProbe
                ldx #3
-               sta Krill_ViewerSeen,x
                dex
                bpl -
                lda #Krill_ViewerBlocks
                sta Krill_ViewerRemaining
                ; Clear the display tail in advance; never touch $FFFA-$FFFF.
                lda #0
                sta $ae
                sta ViewerEOF
                lda #>FILEVIEWERBUF_START
                sta $af
                sta ViewerEOF+1
Krill_ViewerClear
                lda #32
                ldy #0
                sta ($ae),y
                jsr Krill_ViewerAdvance
                bcc Krill_ViewerClear
                lda $ba
                cmp CurDeviceNo
                beq +
                lda #5
                sta error_code
                jmp Krill_ViewerFinish
+               lda Krill_NativeActive
                bne Krill_ViewerNative
                jsr Krill_ViewerFallback
                jmp Krill_ViewerFinish
Krill_ViewerNative
                lda #<FILEVIEWERBUF_START
                sta KRILL_LOADADDRLO
                lda #>FILEVIEWERBUF_START
                sta KRILL_LOADADDRHI
                lda #3
                sta KRILL_MDAPPMODE
                ldx #<Str_FileName
                ldy #>Str_FileName
                sec             ; fixed Viewer destination, no PRG header
                jsr KRILL_CORE_OPENFILE
                bcc Krill_ViewerPoll
                jmp Krill_ViewerTransferError
Krill_ViewerPoll
                lda #0
                sta Krill_ViewerReady
                jsr KRILL_CORE_POLLBLOCK
                bcs Krill_ViewerDone
                lda Krill_ViewerReady
                beq Krill_ViewerPoll
                lda KRILL_BLOCKDESTLO ; block index; reject suffix/wrapped addresses
                cmp #Krill_ViewerBlocks
                bcs Krill_ViewerPoll
                lda Krill_ViewerDest
                sta $ae
                lda Krill_ViewerDest+1
                sta $af
                ldy Krill_ViewerIndex
Krill_ViewerCopy
                iny
                beq Krill_ViewerCopied
                tya
                clc
                adc Krill_ViewerDest
                sta $ae
                lda Krill_ViewerDest+1
                adc #0
                sta $af
                jsr Krill_ViewerAtLimit
                bcs Krill_ViewerCopied
                lda FREEMEM,y
                ldx #0
                sta ($ae,x)
                jsr Krill_ViewerAdvance
                ; ViewerEOF is a high-water mark because blocks arrive out of order.
                lda $ae
                cmp ViewerEOF
                lda $af
                sbc ViewerEOF+1
                bcc Krill_ViewerCopy
                lda $ae
                sta ViewerEOF
                lda $af
                sta ViewerEOF+1
                jmp Krill_ViewerCopy
Krill_ViewerCopied
                ; Stop early only after every block in the visible prefix arrived.
                lda KRILL_BLOCKDESTLO
                and #7
                tax
                lda Krill_ViewerBits,x
                pha
                lda KRILL_BLOCKDESTLO
                lsr
                lsr
                lsr
                tax
                pla
                tay
                and Krill_ViewerSeen,x
                bne +
                tya
                ora Krill_ViewerSeen,x
                sta Krill_ViewerSeen,x
                dec Krill_ViewerRemaining
+               jsr PaintHourglass
                lda Krill_ViewerRemaining
                beq Krill_ViewerClose
                jmp Krill_ViewerPoll
Krill_ViewerDone
                cmp #0
                beq Krill_ViewerClose
Krill_ViewerTransferError
                cmp #$fe
                beq Krill_ViewerDeviceError
                cmp #$ff
                bne Krill_ViewerFileError
                lda ViewerEOF
                cmp #<FILEVIEWERBUF_START
                bne Krill_ViewerFileError
                lda ViewerEOF+1
                cmp #>FILEVIEWERBUF_START
                bne Krill_ViewerFileError
                ; Empty native files share $FF with FILE_NOT_FOUND. Confirm
                ; the DOS stream exists after uninstall, before accepting empty.
                lda #1
                sta Krill_ViewerProbe
                bne Krill_ViewerClose
Krill_ViewerFileError
                lda #4
                !byte $2c
Krill_ViewerDeviceError
                lda #5
                sta error_code
Krill_ViewerClose
                jsr KRILL_CORE_CLOSEFILE
Krill_ViewerFinish
                jsr Krill_ViewerUninstall
                lda Krill_ViewerProbe
                beq +
                jsr Krill_ViewerProbeEmpty
+               lda #0
                sta KRILL_MDAPPMODE
                ldx #7
-               lda Krill_AppSavedZP,x
                sta $e0,x
                dex
                bpl -
                lda error_code
                rts
Krill_ViewerBits !byte 1,2,4,8,16,32,64,128

; Raw KERNAL reader: no PRG header, same bounded prefix and EOF as the native path.
Krill_ViewerOpen
                ldx #0
-               lda Str_FileName,x
                beq +
                inx
                bne -
+               stx copypastelength
                jsr PrepareSourceCh
                ldx CurDeviceNo
                jsr SETLFS_OPEN
                bcs +
                ldx #3
                jsr CHKIN
+               rts
Krill_ViewerFallback
                jsr Krill_ViewerOpen
                bcs Krill_ViewerReadError
                jsr Krill_ViewerCheckDOS
                bne Krill_ViewerReadClose
                lda #<FILEVIEWERBUF_START
                sta $ae
                lda #>FILEVIEWERBUF_START
                sta $af
Krill_ViewerRead
                jsr READST
                bne Krill_ViewerEOF
                jsr CHRIN
                ldy #0
                sta ($ae),y
                jsr Krill_ViewerAdvance
                lda $ae
                sta ViewerEOF
                lda $af
                sta ViewerEOF+1
                bcs Krill_ViewerReadClose
                lda $ae
                bne Krill_ViewerRead
                jsr PaintHourglass
                jmp Krill_ViewerRead
Krill_ViewerEOF
                and #$bf        ; EOF is success; other status bits are errors
                beq Krill_ViewerReadClose
Krill_ViewerReadError
                lda #4
                sta error_code
Krill_ViewerReadClose
                jsr CLRCHN
                lda #3
                jsr CLOSE
                lda #15
                jmp CLOSE

; Only the ambiguous native $FF result needs a DOS existence check.
Krill_ViewerProbeEmpty
                jsr Krill_ViewerOpen
                bcs Krill_ViewerReadError
                jsr Krill_ViewerCheckDOS
                jmp Krill_ViewerReadClose

; OPEN alone does not reliably report FILE NOT FOUND on IEC drives. Check
; the DOS status before accepting an empty file or beginning fallback input.
; Keep channel 15 open until the read ends: closing it also closes the
; drive's other channels. Select input 3 again after reading the status.
Krill_ViewerCheckDOS
                lda #0
                jsr SETNAM
                lda #15
                ldx CurDeviceNo
                ldy #15
                jsr SETLFS_OPEN
                bcs Krill_ViewerDOSError
                ldx #15
                jsr CHKIN
                bcs Krill_ViewerDOSError
                jsr CHRIN
                cmp #"0"
                bne Krill_ViewerDOSError
                jsr CHRIN
                cmp #"0"
                bne Krill_ViewerDOSError
                jsr READST
                beq Krill_ViewerDOSClose
Krill_ViewerDOSError
                lda #4
                sta error_code
Krill_ViewerDOSClose
                jsr CLRCHN
                ldx #3
                jsr CHKIN
                lda error_code
                rts

; $AE/$AF points to the next Viewer byte. End is exclusive, below NMI/RESET/IRQ.
Krill_ViewerAdvance
                inc $ae
                bne Krill_ViewerAtLimit
                inc $af
Krill_ViewerAtLimit
                lda $ae
                cmp #<FILEVIEWERBUF_END
                lda $af
                sbc #>FILEVIEWERBUF_END
                rts


; --- Krill copy control and drive helpers ---
; Bank 6, copy-only control. Apps/games/Viewer continue using bank 5.
; Reuse the installer tail after installation; no App/Viewer RAM is borrowed.
Krill_CopyName       = FREEMEM+$100 ; 1541/1581: first track, sector+1, zero
Krill_CopyGUIZP      = FREEMEM+$103 ; original $E0-$E8 across the whole operation
Krill_CopyReserved   = FREEMEM+$10c ; target direct buffer held across installation
Krill_CopySourceType = FREEMEM+$10d
Krill_CopyTargetType = FREEMEM+$10e
Krill_CopySavedZP    = KRILL_INSTALL_STATE_RAM
Krill_CopyBlocks     = KRILL_INSTALL_STATE_RAM+9
Krill_CopyOpened     = KRILL_INSTALL_STATE_RAM+10
Krill_CopyEnd        = KRILL_INSTALL_STATE_RAM+11
Krill_CopyWritten    = KRILL_INSTALL_STATE_RAM+14
Krill_CopyIndex      = KRILL_INSTALL_STATE_RAM+20
Krill_CopyEOF        = KRILL_INSTALL_STATE_RAM+24
Krill_CopyProgressLeft = KRILL_INSTALL_STATE_RAM+25
Krill_CopyTimeout    = KRILL_INSTALL_STATE_RAM+26
Krill_CopySourceOpen = KRILL_INSTALL_STATE_RAM+28
Krill_CopyUploadAt   = KRILL_INSTALL_STATE_RAM+29
Krill_CopyUploadN    = KRILL_INSTALL_STATE_RAM+30
Krill_CopyWakeClock  = KRILL_INSTALL_STATE_RAM+31
Krill_CopyDevice     = KRILL_INSTALL_STATE_RAM+32
Krill_CopyAnyWritten = KRILL_INSTALL_STATE_RAM+34 ; bit 0: written, bit 4: receiver/helper retained, bit 5: helper buffer 4, bit 6: cleanup pending, bit 7: KERNAL target
Krill_CopyBufferHi   = KRILL_INSTALL_STATE_RAM+33
; Upload work bytes are free while the native writer is running.
Krill_CopyFastCount  = Krill_CopyUploadN
Krill_CopyWaitMask   = Krill_CopyUploadAt
Krill_CopyWaitValue  = Krill_CopyWakeClock
Krill_CopyQuiet      = Krill_GameInstalling
Krill_CopyBufferSize = 20*254
!if Krill_CopyGUIZP+9 > Krill_RuntimeData { !error "Copy saved ZP overlaps runtime" }
!if Krill_CopyTargetType >= Krill_RuntimeData { !error "Copy selection overlaps runtime" }
!if Krill_CopyAnyWritten >= KRILL_INSTALL_STATE_RAM+KRILL_INSTALL_STATE_SIZE { !error "Copy state exceeds installer workspace" }
!if Krill_CopyAnyWritten >= WND_HEAP { !error "Copy state exceeds FREEMEM" }
!if STRING_LIST_DRIVEB-STRING_LIST_DRIVEA < Krill_CopyBufferSize { !error "Copy buffer A too small" }
!if APP_START-STRING_LIST_DRIVEB < Krill_CopyBufferSize { !error "Copy buffer B too small" }

Krill_ROMCopy
                cld
                ldx #8
-               lda $e0,x
                sta Krill_CopyGUIZP,x
                dex
                bpl -
                lda $dd00
                sta Krill_SavedDD00
                and #3
                sta $dd00
                lda $dd02
                sta Krill_SavedDD02
                lda #$3f
                sta $dd02
                lda #0
                sta $90
                sta $94
                sta $98
                sta $99
                sta $9d
                sta error_code
                sta Krill_NativeActive
                sta Krill_CopyQuiet
                sta Krill_CopyReserved
                sta Krill_CopyTargetType
                jsr Krill_CopyInitState
                lda #3
                sta $9a
                lda DiskToCopyFrom
                cmp DiskToCopyTo
                bne +
                jmp Krill_CopyBadSource
+
                ldx DiskToCopyTo+1
                cpx #2
                bcc +
                jmp Krill_CopyBadSource
+
                ; The existing GUI clipboard filename remains unchanged.
                ldx #0
-               lda Str_FileName,x
                beq +
                sta write_fn,x
                inx
                cpx #17
                bcc -
Krill_CopyBadSource
                lda #4
                sta error_code
                jmp Krill_CopyFinish
+               stx copypastelength
                txa
                bne +
                jmp Krill_CopyBadSource
+
                ldy #0
-               lda write_appendix,y
                sta write_fn,x
                inx
                iny
                cpy #4
                bcc -
                stx write_length
                lda #0
                sta write_fn,x
                ; Select source protocol and target writer independently.
                ; The installer still checks the remaining IEC bus devices.
                jsr Krill_CopyPrepare
                bcc +
                jmp Krill_CopyFallback
+
                lda #1
                sta Krill_CopyQuiet
                lda #<Krill_CopyNoProgress
                sta Krill_LastStatus
                lda #>Krill_CopyNoProgress
                sta Krill_LastWarning
                lda DiskToCopyFrom
                sta $ba
                jsr Krill_CopyInstall
                sta Krill_LastStatus
                bcc +
                jmp Krill_CopyFallback
+
                cmp #0
                beq +
                jmp Krill_CopyFallback
+
                lda #1
                sta Krill_NativeActive
Krill_CopySelectedCheck
                lda $ba
                cmp DiskToCopyFrom
                beq Krill_CopySelected
                jsr Krill_CopyArmTarget
                jsr Krill_CopyUninstall
                lda #0
                sta Krill_NativeActive
                lda #5
                sta error_code
                jmp Krill_CopyFinish
Krill_CopySelected
                jsr Krill_CopyArmTarget
                jsr Krill_CopyInitState
                lda #3
                sta KRILL_MDAPPMODE
                lda #0
                sta KRILL_LOADADDRLO
                lda Krill_CopyBufferHi
                sta KRILL_LOADADDRHI
                ldx #<Krill_CopyName
                ldy #>Krill_CopyName
                lda Krill_CopySourceType
                cmp #3
                bne +
                ldx #<Str_FileName ; native 1571 directory/ID initialization
                ldy #>Str_FileName
+
                sec
                jsr KRILL_CORE_OPENFILE
                bcc Krill_CopyReadNext
                jmp Krill_CopyReadError

Krill_CopyInitState
                lda #0
                sta Krill_CopyOpened
                sta Krill_CopySourceOpen
                sta Krill_CopyEOF
                sta Krill_CopyAnyWritten
                lda Krill_CopyTargetType
                cmp #2
                beq Krill_CopyResetBuffer
                lda #$80 ; DOS output on 1571/1581, still native Krill input
                sta Krill_CopyAnyWritten
Krill_CopyResetBuffer
                lda #0
                sta Krill_CopyBlocks
                sta Krill_CopyEnd
                sta Krill_CopyWritten
                ldx DiskToCopyTo+1
                lda StringListDrvHi,x
                sta Krill_CopyBufferHi
                sta Krill_CopyEnd+1
                sta Krill_CopyWritten+1
                rts

Krill_CopyReadNext
                jsr Krill_CopyWaitPark
                bcc +
                jmp Krill_CopyReadError
+
                lda #$10
                jsr Krill_CopyWake
; Bound a stalled read inside a batch, where there is no per-block park wait.
; Reuse target-output scratch bytes; no additional C64 RAM is reserved.
Krill_CopyReadDeadline
                lda #0
                sta Krill_CopyWaitValue
                sta Krill_CopyWaitMask
                lda #1
                sta Krill_CopyTimeout
Krill_CopyPoll
                lda #0
                sta Krill_ViewerReady
                jsr KRILL_CORE_POLLBLOCK
                bcc Krill_CopyBlock
                cmp #0
                beq +
                jmp Krill_CopyReadError
+
                inc Krill_CopyEOF
                jsr Krill_CopyWaitPark
                bcc +
                jmp Krill_CopyReadError
+
                jsr Krill_CopyWrite
                jmp Krill_CopyFinish
Krill_CopyBlock
                lda Krill_ViewerReady
                bne Krill_CopyReceived
                dec Krill_CopyWaitValue
                bne Krill_CopyPoll
                dec Krill_CopyWaitMask
                bne Krill_CopyPoll
                dec Krill_CopyTimeout
                bne Krill_CopyPoll
                jmp Krill_CopyReadError
Krill_CopyReceived
                lda Krill_CopyEnd
                sta $ae
                lda Krill_CopyEnd+1
                sta $af
                ldy Krill_ViewerIndex
-               iny
                beq +
                lda FREEMEM,y
                ldx #0
                sta ($ae,x)
                inc $ae
                bne -
                inc $af
                jmp -
+               lda $ae
                sta Krill_CopyEnd
                lda $af
                sta Krill_CopyEnd+1
                inc Krill_CopyBlocks
                lda Krill_CopyBlocks
                cmp #20
                bcs +
                jmp Krill_CopyReadDeadline
+
                jsr Krill_CopyWaitPark
                bcc +
                jmp Krill_CopyReadError
+
                jsr Krill_CopyWrite
                lda error_code
                beq +
                jmp Krill_CopyFinish
+
                jsr Krill_CopyResetBuffer
                jsr Krill_CopyStartTarget
                bcc +
                jmp Krill_CopyWriteError
+
                jsr Krill_CopyArmTarget
                jsr Krill_CopyRestoreNative
                lda #$10
                jsr Krill_CopyWake
                jmp Krill_CopyReadDeadline
Krill_CopyReadError
                jsr Krill_CopySaveNative
                lda Krill_NativeActive
                beq +
                lda Krill_CopyTimeout
                bne +
                ; The copy drive checks released ATN between disk read attempts.
                ; Do not wait for a block/close handshake after our timeout.
                lda #0
                sta Krill_NativeActive
                jsr Krill_CopyWakeTarget
                ; Let the source finish aborting before new DOS traffic.
                lda #10
                sta Krill_CopyTimeout
-               jsr Krill_CopyLongDelay
                dec Krill_CopyTimeout
                bne -
+               lda #4
                sta error_code
                jmp Krill_CopyFinish
Krill_CopyWriteError
                lda #31
                sta error_code
                jmp Krill_CopyFinish

; Generic drives keep KERNAL input/output; file open/close is shared in ROM.
Krill_CopyFallback
                lda #$fb
                sta Krill_LastStatus
                jsr Krill_CopyWakeTarget
                jsr Krill_CopyInitState
                jsr PrepareSourceCh
                ldx DiskToCopyFrom
                jsr SETLFS_OPEN
                bcc +
                jmp Krill_CopyReadError
+
                inc Krill_CopySourceOpen
                lda DiskToCopyFrom
                jsr Krill_CopyCheckDOS
                bcc +
                jmp Krill_CopyReadError
+
Krill_CopyKernalRead
                lda Krill_CopyEnd
                sta $ae
                lda Krill_CopyEnd+1
                sta $af
                ldx #3
                jsr CHKIN
                bcc +
                jmp Krill_CopyReadError
+
-               jsr READST
                bne Krill_CopyKernalEOF
                jsr CHRIN
                ldy #0
                sta ($ae),y
                inc $ae
                bne +
                inc $af
+               lda $ae
                cmp #<Krill_CopyBufferSize
                bne -
                lda Krill_CopyBufferHi
                clc
                adc #>Krill_CopyBufferSize
                cmp $af
                bne -
                beq Krill_CopyKernalWrite
Krill_CopyKernalEOF
                and #$bf
                beq +
                jmp Krill_CopyReadError
+
                inc Krill_CopyEOF
Krill_CopyKernalWrite
                lda $ae
                sta Krill_CopyEnd
                lda $af
                sta Krill_CopyEnd+1
                jsr CLRCHN
                jsr Krill_CopyWrite
                lda error_code
                beq +
                jmp Krill_CopyFinish
+
                lda Krill_CopyEOF
                beq +
                jmp Krill_CopyFinish
+
                jsr Krill_CopyResetBuffer
                jmp Krill_CopyKernalRead

; The source must be parked before entering. The write channel stays open.
Krill_CopySaveNative
                ldx #8
-               lda $e0,x
                sta Krill_CopySavedZP,x
                dex
                bpl -
                rts
Krill_CopyWrite
                jsr Krill_CopySaveNative
                jsr Krill_CopyWakeTarget
                lda Krill_CopyOpened
                bne Krill_CopyWriteOpened
                lda write_length
                ldx #<write_fn
                ldy #>write_fn
                jsr SETNAM
                lda #2
                ldx DiskToCopyTo
                tay
                jsr SETLFS_OPEN
                bcc +
                jmp Krill_CopyWriteFail
+
                inc Krill_CopyOpened
                lda DiskToCopyTo
                jsr Krill_CopyCheckDOS
                bcc +
                jmp Krill_CopyWriteDOSFail
+
Krill_CopyWriteOpened
                lda Krill_NativeActive
                beq Krill_CopyKernalOutput
                lda Krill_CopyAnyWritten
                bmi Krill_CopyKernalOutput
                jmp Krill_CopyFastWrite

Krill_CopyKernalOutput
                lda Krill_CopyWritten
                cmp Krill_CopyEnd
                bne +
                lda Krill_CopyWritten+1
                cmp Krill_CopyEnd+1
                bne +
                rts
+               lda #254
                sta Krill_CopyProgressLeft
Krill_CopyWriteSelect
                ldx #2
                jsr CHKOUT
                bcc +
                jmp Krill_CopyWriteFail
+
                lda Krill_CopyWritten
                sta $ae
                lda Krill_CopyWritten+1
                sta $af
                jsr Krill_CopyStageRAM
Krill_CopyWriteLoop
                lda $ae
                cmp Krill_CopyEnd
                bne +
                lda $af
                cmp Krill_CopyEnd+1
                beq Krill_CopyWriteEnd
+               jsr READST
                beq +
                jmp Krill_CopyWriteFail
+
                lda #254
                sec
                sbc Krill_CopyProgressLeft
                tay
                lda FREEMEM,y
                jsr CHROUT
                lda Krill_CopyAnyWritten
                ora #1
                sta Krill_CopyAnyWritten
                inc $ae
                bne +
                inc $af
+               dec Krill_CopyProgressLeft
                bne Krill_CopyWriteLoop
                jsr Krill_CopyWrittenPointer
                jsr CLRCHN
                jsr Krill_CopyProgress
                lda #254
                sta Krill_CopyProgressLeft
                jmp Krill_CopyWriteSelect
Krill_CopyWriteEnd
                jsr Krill_CopyWrittenPointer
                jsr CLRCHN
                lda Krill_CopyProgressLeft
                cmp #254
                beq +
                jsr Krill_CopyProgress
+               rts
Krill_CopyWrittenPointer
                lda $ae
                sta Krill_CopyWritten
                lda $af
                sta Krill_CopyWritten+1
                rts

Krill_CopyWriteDOSFail
                cmp #26
                bne Krill_CopyWriteFail
                lda #30
                sta error_code
                rts
Krill_CopyWriteFail
                lda #31
                sta error_code
                rts

; Close DOS channels while the source is parked. Quiet the target again
; before native close/uninstall, so its DOS ATN acknowledgement cannot interfere.
Krill_CopyFinish
                jsr Krill_CopyWakeTarget
                jsr CLRCHN
                lda Krill_CopyAnyWritten
                and #$40
                bne +
                jsr Krill_CopyReleaseHelper ; free cache before DOS may allocate it on CLOSE
+               lda Krill_CopySourceOpen
                beq +
                lda #3
                jsr CLOSE
                lda #14
                jsr CLOSE
+               lda Krill_CopyOpened
                beq +
                lda #2
                jsr CLOSE
                lda error_code
                bne Krill_CopyCheckFinalDOS
                lda Krill_CopyAnyWritten
                and #1
                bne Krill_CopyCheckFinalDOS
                jsr Krill_CopyEmptyTarget
Krill_CopyCheckFinalDOS
                lda DiskToCopyTo
                jsr Krill_CopyCheckDOS
                bcc +
                cmp #26
                bne Krill_CopyCloseWriteError
                lda #30
                bne Krill_CopyCloseSetError
Krill_CopyCloseWriteError
                lda error_code
                bne +
                lda #31
Krill_CopyCloseSetError
                sta error_code
+               lda #15
                jsr CLOSE
                lda Krill_NativeActive
                beq Krill_CopyRestore
                lda Krill_CopyAnyWritten
                and #$40
                beq +
                lda DiskToCopyTo
                sta Krill_CopyDevice
                lda #5
                ldx #<Krill_CopyFastRecoverME
                ldy #>Krill_CopyFastRecoverME
                jsr Krill_CopyCommand
                jsr Krill_CopyLongDelay
                lda Krill_CopyAnyWritten
                and #$af ; receiver recovery released the helper as well
                sta Krill_CopyAnyWritten
+               jsr Krill_CopyStartTarget
                jsr Krill_CopyArmTarget
                jsr Krill_CopyRestoreNative
                lda #$10
                jsr Krill_CopyWake
                lda Krill_CopyEOF
                bne +
                jsr KRILL_CORE_CLOSEFILE
+               jsr Krill_CopyUninstall
                lda #0
                sta Krill_NativeActive
                sta Krill_CopyQuiet
                jsr Krill_CopyLongDelay
Krill_CopyRestore
                jsr Krill_CopyReleaseTarget
                lda Krill_SavedDD00
                sta $dd00
                lda Krill_SavedDD02
                sta $dd02
                lda #0
                sta KRILL_MDAPPMODE
                sta Krill_CopyQuiet
                ldx #8
-               lda Krill_CopyGUIZP,x
                sta $e0,x
                dex
                bpl -
                ldx DiskToCopyTo+1
                stx CurDeviceInd
                lda DiskToCopyTo
                sta CurDeviceNo
                lda error_code
                rts
Krill_CopyRestoreNative
                ldx #8
-               lda Krill_CopySavedZP,x
                sta $e0,x
                dex
                bpl -
                lda Krill_SavedDD00
                and #3
                sta $dd00
                lda #3
                sta $dd02
                rts

; DOS status: carry set on error, A=numeric DOS code (or $FF if unavailable).
; Source status uses LFN 14, target status LFN 15 (both SA 15).
; Keep each command channel open until that drive's data channel is closed.
Krill_CopyCheckDOS
                sta Krill_CopyDevice
                lda #0
                jsr SETNAM
                ldx Krill_CopyDevice
                cpx DiskToCopyFrom
                beq +
                lda #15
                bne ++
+               lda #14
++              sta Krill_CopyUploadN
                ldy #15
                jsr SETLFS_OPEN
                bcc +
                cmp #2          ; already-open command channel on this same drive
                bne Krill_CopyDOSFail
+               ldx Krill_CopyUploadN
                jsr CHKIN
                bcs Krill_CopyDOSFail
                jsr CHRIN
                sec
                sbc #"0"
                asl
                sta Krill_CopyIndex
                asl
                asl
                clc
                adc Krill_CopyIndex
                sta Krill_CopyIndex
                jsr CHRIN
                sec
                sbc #"0"
                clc
                adc Krill_CopyIndex
                pha
Krill_CopyDOSDrain
                jsr READST
                bne +
                jsr CHRIN
                cmp #13
                bne Krill_CopyDOSDrain
+               jsr CLRCHN
                pla
                cmp #1
                rts
Krill_CopyDOSFail
                jsr CLRCHN
                lda #$ff
                sec
                rts

; Read-only model signature plus an execute/read-back test. Unsupported devices
; take the KERNAL path; no 1541-specific silence program is sent to them.
Krill_CopyProbe
                sta Krill_CopyDevice
                lda #6
                ldx #<Krill_CopyModelMR
                ldy #>Krill_CopyModelMR
                jsr Krill_CopyCommand
                bcs Krill_CopyProbeFail
                jsr Krill_CopyTalk
                jsr $ffa5
                cmp #"4"
                bne Krill_CopyProbeDrain
                jsr $ffa5 ; consume the second ROM byte, as Krill getmodel does
                jsr $ffab
                lda #Krill_CopyProbeCodeEnd-Krill_CopyProbeCode
                ldx #<Krill_CopyProbeCode
                ldy #>Krill_CopyProbeCode
                jsr Krill_CopyCommand
                bcs Krill_CopyProbeFail
                lda #5
                ldx #<Krill_CopyProbeME
                ldy #>Krill_CopyProbeME
                jsr Krill_CopyCommand
                bcs Krill_CopyProbeFail
                lda #6
                ldx #<Krill_CopyProbeMR
                ldy #>Krill_CopyProbeMR
                jsr Krill_CopyCommand
                bcs Krill_CopyProbeFail
                jsr Krill_CopyTalk
                jsr $ffa5
                pha
                jsr $ffab
                pla
                cmp #$a5
                beq Krill_CopyProbeOK
Krill_CopyProbeFail
                sec
                rts
; SoftIEC keeps unread M-R bytes on the command channel. Consume the complete
; reply before fallback, otherwise the next DOS check can mistake it for a DOS code.
Krill_CopyProbeDrain
                lda $90
                bne Krill_CopyProbeUntalk
                jsr $ffa5
                jmp Krill_CopyProbeDrain
Krill_CopyProbeUntalk
                jsr $ffab
                sec
                rts
Krill_CopyProbeOK
                clc
                rts
Krill_CopyTalk
                lda #0
                sta $90
                lda Krill_CopyDevice
                jsr $ffb4
                lda #$6f
                jmp $ff96
Krill_CopyCommand
                sta Krill_CopyUploadN
                stx $ae
                sty $af
                lda #0
                sta $90
                lda Krill_CopyDevice
                jsr $ffb1
                lda #$6f
                jsr $ff93
                ldy #0
-               lda ($ae),y
                jsr $ffa8
                iny
                cpy Krill_CopyUploadN
                bcc -
                jsr $ffae
                lda $90
                cmp #1
                rts
Krill_CopyModelMR !pet "m-r"
                !word $e5c6
                !byte 2
Krill_CopyProbeCode !pet "m-w"
                !word $0300
                !byte 16,$a9,$a5,$8d,$0f,$03,$60
                !fill 10,0
Krill_CopyProbeCodeEnd
Krill_CopyProbeME !pet "m-e"
                !word $0300
Krill_CopyProbeMR !pet "m-r"
                !word $030f
                !byte 1

; Before installation, find the physical start in a DOS raw directory stream.
; DOS supplies 254 bytes per sector, skipping each sector's two link bytes.
; This does not alter GUI64's existing directory reader or parsed records.
Krill_CopyFindStart
                sta Krill_CopyDevice
                ; I closes DOS channels and would release the target's quiet
                ; buffer before the empty-file correction reuses direct I/O.
                lda Krill_CopyReserved
                beq +
                lda Krill_CopyDevice
                cmp DiskToCopyTo
                beq Krill_CopyFindOpen
+
                lda #1
                ldx #<Krill_CopyInitName
                ldy #>Krill_CopyInitName
                jsr SETNAM
                lda #15
                ldx Krill_CopyDevice
                tay
                jsr SETLFS_OPEN
                lda #15
                jsr CLOSE
Krill_CopyFindOpen
                lda #1
                ldx #<dirname
                ldy #>dirname
                jsr SETNAM
                lda #3
                ldx Krill_CopyDevice
                ldy #2
                jsr SETLFS_OPEN
                bcs Krill_CopyFindFail
                ldx #3
                jsr CHKIN
                bcs Krill_CopyFindFail
                jsr Krill_CopyDirectoryBlock ; skip BAM payload
                bcs Krill_CopyFindFail
                lda #40 ; also cover the larger 1581 directory
                sta Krill_CopyBlocks
Krill_CopyFindSector
                jsr Krill_CopyDirectoryBlock
                bcs Krill_CopyFindFail
                ldx #0
Krill_CopyFindEntry
                stx Krill_CopyIndex
                lda FREEMEM,x
                and #7
                beq Krill_CopyFindNext
                cmp #4
                bcs Krill_CopyFindNext
                txa
                clc
                adc #3
                tax
                ldy #0
-               cpy copypastelength
                bcc +
                lda #$a0
                bne ++
+               lda Str_FileName,y
++              cmp FREEMEM,x
                bne Krill_CopyFindNext
                inx
                iny
                cpy #16
                bcc -
                ldx Krill_CopyIndex
                lda FREEMEM+1,x
                beq Krill_CopyFindNext
                sta Krill_CopyName
                lda FREEMEM+2,x
                clc
                adc #1
                sta Krill_CopyName+1
                lda #0
                sta Krill_CopyName+2
                clc
                bcc Krill_CopyFindClose
Krill_CopyFindNext
                lda Krill_CopyIndex
                clc
                adc #32
                tax
                bne Krill_CopyFindEntry
                dec Krill_CopyBlocks
                bne Krill_CopyFindSector
Krill_CopyFindFail
                sec
Krill_CopyFindClose
                php
                jsr CLRCHN
                lda #3
                jsr CLOSE
                plp
                rts
Krill_CopyDirectoryBlock
                ldx #0
-               jsr READST
                bne +
                jsr CHRIN
                sta FREEMEM,x
                inx
                cpx #254
                bcc -
                clc
                rts
+               sec
                rts
Krill_CopyInitName !pet "i"
Krill_CopyEmptyBP !pet "b-p:2,0"


; CBM DOS creates CR in a new sequential file even when no byte was written.
; For an empty source, change only the newly created target file's last-sector
; length byte from 2 to 1, using DOS direct access. A fresh filename lookup
; precedes this; recognized 1571/1581 targets also support U1/U2. Other targets
; retain the 1541 model/execute check. No BAM/directory sector is written here.
Krill_CopyEmptyTarget
                lda Krill_CopyTargetType
                cmp #3
                beq Krill_CopyEmptyFind
                cmp #4
                beq Krill_CopyEmptyFind
                lda DiskToCopyTo
                jsr Krill_CopyProbe
                bcs Krill_CopyEmptyFail
Krill_CopyEmptyFind
                lda DiskToCopyTo
                jsr Krill_CopyFindStart
                bcs Krill_CopyEmptyFail
                lda #1
                ldx #<Krill_CopyBufferName
                ldy #>Krill_CopyBufferName
                jsr SETNAM
                lda #2
                ldx DiskToCopyTo
                tay
                jsr SETLFS_OPEN
                bcs Krill_CopyEmptyFail
                ldx #7
-               lda Krill_CopyU1,x
                sta FREEMEM,x
                dex
                bpl -
                ldx #7
                lda Krill_CopyName
                jsr Krill_CopyDecimal
                lda #","
                sta FREEMEM,x
                inx
                lda Krill_CopyName+1
                sec
                sbc #1
                jsr Krill_CopyDecimal
                stx Krill_CopyBlocks ; length survives low-level command helpers
                jsr Krill_CopySectorCommand
                bcs Krill_CopyEmptyClose
                lda #7
                ldx #<Krill_CopyEmptyBP
                ldy #>Krill_CopyEmptyBP
                jsr Krill_CopyCommand
                ldx #2
                jsr CHKOUT
                bcs Krill_CopyEmptyClose
                lda #0
                jsr CHROUT
                lda #1
                jsr CHROUT
                jsr CLRCHN
                lda #"2"
                sta FREEMEM+1
                jsr Krill_CopySectorCommand
                bcs Krill_CopyEmptyClose
                jsr Krill_CopyProgress
                clc
Krill_CopyEmptyClose
                php
                jsr CLRCHN
                lda #2
                jsr CLOSE
                plp
                bcc +
Krill_CopyEmptyFail
                lda #31
                sta error_code
+               rts
Krill_CopySectorCommand
                lda Krill_CopyBlocks
                ldx #<FREEMEM
                ldy #>FREEMEM
                jsr Krill_CopyCommand
                lda DiskToCopyTo
                jmp Krill_CopyCheckDOS
Krill_CopyDecimal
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
Krill_CopyBufferName !pet "#"
Krill_CopyU1 !pet "u1:2,0,"

; Wait for the source to offer the next block, with the target still quiet.
Krill_CopyWaitPark
                lda #$37
                sta $dd02
                lda $dd00
                and #3
                sta $dd00
                lda #8
                sta Krill_CopyTimeout
Krill_CopyParkOuter
                ldx #0
                ldy #0
Krill_CopyParkLoop
                lda $dd00
                and #$c0
                cmp #$40
                beq Krill_CopyParkReady
                dex
                bne Krill_CopyParkLoop
                dey
                bne Krill_CopyParkLoop
                dec Krill_CopyTimeout
                bne Krill_CopyParkOuter
                sec
                rts
Krill_CopyParkReady
                clc
                rts

; Four slow ATN edges at a fixed CLK level distinguish control from native data.
; A=$10 resumes source; A=0 releases target and leaves source parked.
Krill_CopyWake
                sta Krill_CopyWakeClock
                lda #$3f
                sta $dd02
                lda Krill_SavedDD00
                and #3
                ora Krill_CopyWakeClock
                ora #8
                sta $dd00
                jsr Krill_CopyDelay
                ldx #4
Krill_CopyWakeLoop
                lda $dd00
                and #$3b
                eor #8
                sta $dd00
                txa
                pha
                jsr Krill_CopyDelay
                pla
                tax
                dex
                bne Krill_CopyWakeLoop
                jsr Krill_CopyDelay
                lda Krill_CopyWakeClock
                beq Krill_CopyWakeDOS
                lda #$37
                sta $dd02
                lda Krill_SavedDD00
                and #3
                sta $dd00
                rts
Krill_CopyWakeDOS
                lda Krill_SavedDD00
                and #3
                sta $dd00
                lda #$3f
                sta $dd02
                jmp Krill_CopyLongDelay
Krill_CopyArmTarget
                lda Krill_SavedDD00
                and #3
                sta $dd00
                lda #3
                sta $dd02
                rts
Krill_CopyLongDelay
                lda #30
                sta Krill_CopyIndex
- jsr Krill_CopyDelay
                dec Krill_CopyIndex
                bne -
                rts
Krill_CopyDelay
                ldy #3
- ldx #$ff
-- dex
                bne --
                dey
                bne -
                rts


; Target wake without a native source also handles installation falling back.
Krill_CopyWakeTarget
                lda Krill_CopyQuiet
                beq +
                lda Krill_NativeActive
                beq Krill_CopyWakeUninstalled
                ; Release the bus, then let the quiet routine return to DOS
                ; after the final ATN edge and one uninterrupted timer interval.
                jsr Krill_CopyArmTarget
                lda #0
                jsr Krill_CopyWake
                lda #0
                sta Krill_CopyQuiet
+               rts
Krill_CopyWakeUninstalled
                jsr Krill_CopyArmTarget
                lda Krill_SavedDD00
                and #3
                sta $dd00
                lda #$3f
                sta $dd02
                jsr Krill_CopyLongDelay
                lda #0
                sta Krill_CopyQuiet
                rts

Krill_CopyUploadTarget
                lda #0
                sta $90
                sta Krill_CopyUploadAt
Krill_CopyUploadPage
                lda DiskToCopyTo
                jsr $ffb1
                lda #$6f
                jsr $ff93
                ldx #0
- lda Krill_CopyMW,x
                jsr $ffa8
                inx
                cpx #3
                bne -
                lda #<Krill_CopyTargetEntry
                clc
                adc Krill_CopyUploadAt
                jsr $ffa8
                lda #>Krill_CopyTargetEntry
                jsr $ffa8
                lda #Krill_CopyTargetEnd-Krill_CopyTargetCode
                sec
                sbc Krill_CopyUploadAt
                cmp #32
                bcc +
                lda #32
+ sta Krill_CopyUploadN
                jsr $ffa8
                ldy #0
- tya
                clc
                adc Krill_CopyUploadAt
                tax
                lda Krill_CopyTargetCode,x
                jsr $ffa8
                iny
                cpy Krill_CopyUploadN
                bcc -
                jsr $ffae
                lda Krill_CopyUploadAt
                clc
                adc Krill_CopyUploadN
                sta Krill_CopyUploadAt
                cmp #Krill_CopyTargetEnd-Krill_CopyTargetCode
                bcc Krill_CopyUploadPage
Krill_CopyStartTarget41
                jsr Krill_CopyWaitTargetJobs
                bcc +
                rts
+
                lda DiskToCopyTo
                jsr $ffb1
                lda #$6f
                jsr $ff93
                ldx #0
- lda Krill_CopyME,x
                jsr $ffa8
                inx
                cpx #5
                bne -
                jsr $ffae
                lda #1
                sta Krill_CopyQuiet
                lda $90
                cmp #1
                rts

; Quiesce jobs before M-E without adding work to the drive's ATN mirror.
; Only the target runs DOS here; the native source remains parked.
Krill_CopyWaitTargetJobs
                lda DiskToCopyTo
                sta Krill_CopyDevice
                lda #64
                sta Krill_CopyTimeout
Krill_CopyWaitJobsPoll
                lda #6
                ldx #<Krill_CopyJobsMR
                ldy #>Krill_CopyJobsMR
                jsr Krill_CopyCommand
                bcs Krill_CopyWaitJobsFail
                jsr Krill_CopyTalk
                lda #0
                sta Krill_CopyUploadAt
                ldx #5
-               jsr $ffa5
                ora Krill_CopyUploadAt
                sta Krill_CopyUploadAt
                dex
                bne -
                jsr $ffab
                lda Krill_CopyUploadAt
                bpl Krill_CopyWaitJobsDone
                jsr Krill_CopyLongDelay
                dec Krill_CopyTimeout
                bne Krill_CopyWaitJobsPoll
Krill_CopyWaitJobsFail
                sec
                rts
Krill_CopyWaitJobsDone
                clc
                rts
Krill_CopyJobsMR !pet "m-r"
                !word $0000
                !byte 5

Krill_CopyMW !pet "m-w"
Krill_CopyME !pet "m-e"
                !word Krill_CopyTargetQuiet
Krill_CopyTargetCode
                ; 1541 DOS leaves $0146-$01B9 free between its stack and
                ; GCR overflow. No extra DOS file buffer is reserved here.
                !pseudopc $0146 {
                !zone Krill_CopyTarget {

Krill_CopyTargetEntry
Krill_CopyTargetQuiet
                sei
                lda $3f
                pha
                lda $180e
                ora #$80
                pha
                lda $1c06
                pha
                lda $1c07
                pha
                tsx
                stx SavedSP+1
                ; Timer job 0 dispatches through the receiver's first bytes.
                ; Later M-E calls enter after that header; no code is reloaded.
                lda #$4c
                sta $0300
                lda #<QuietRestore
                sta $0301
                lda #>QuietRestore
                sta $0302
                lda #$d0
                sta $00
                lda #$7f
                sta $180e
                lda #$ff
                sta $1c04
                ldx #0
                ldy #$10
                ; IRQs only run while ATN is released. A long asserted ATN
                ; during a source seek cannot prematurely return us to DOS.
QuietHigh       bit $1800
                bmi QuietHigh
                stx $1800
                sta $1c05
                cli
QuietLow        bit $1800
                bpl QuietLow
                sty $1800
                sei
                jmp QuietHigh
                ; DOS also writes $99,Y with its $FE channel sentinel.
                ; Leave $0197/$0198 writable even though they are outside
                ; the documented stack and GCR overflow areas.
                !if * > $0197 { !error "Copy quiet routine reaches DOS sentinel scratch" }
                !fill $0199-*,0
QuietRestore
                sei
SavedSP         ldx #0
                txs
                lda #1
                sta $00
                pla
                sta $1c07
                pla
                sta $1c06
                pla
                sta $180e
                pla
                sta $3f
                lda #0
                sta $1800
                cli
                rts
                !if * > $01ba { !error "Copy quiet routine overlaps GCR overflow" }
                }
                }
Krill_CopyTargetEnd


; Fast target stream. C64 control executes entirely from bank 6.
; DOS allocates/closes the file. Full data blocks use the copy-only raw
; writer without immediate read-back verification. DOS CLOSE still writes
; and verifies the final partial block and directory/BAM metadata.
Krill_CopyFastWrite
                lda Krill_CopyWritten
                cmp Krill_CopyEnd
                bne +
                lda Krill_CopyWritten+1
                cmp Krill_CopyEnd+1
                bne +
                rts
+               jsr Krill_CopyRawCheck
                bcc +
                ; Keep the source installed/parked; only target output falls back.
                lda Krill_CopyAnyWritten
                ora #$80
                sta Krill_CopyAnyWritten
                jmp Krill_CopyKernalOutput
+               jsr Krill_CopyFastUploadTarget
                bcc +
                jmp Krill_CopyWriteFail
+               lda Krill_SavedDD00
                and #3
                sta $dd00
                lda #$3f
                sta $dd02
                lda #0
                ldx #$40
                jsr Krill_CopyFastWait
                bcc +
                jmp Krill_CopyFastFailed
+               jsr Krill_CopyFastReady
                bcc +
                jmp Krill_CopyFastFailed
+
                jsr Krill_CopyFastPacketStart
                bcc +
                jmp Krill_CopyFastFailed
+
                lda Krill_CopyWritten
                sta $ae
                lda Krill_CopyWritten+1
                sta $af
                jsr Krill_CopyStageRAM
                lda Krill_CopyAnyWritten
                ora #1
                sta Krill_CopyAnyWritten
Krill_CopyFastLoop
                lda FREEMEM,y
                jsr Krill_CopySendByte
                bcs Krill_CopyFastFailed
                iny
                cpy Krill_CopyFastCount
                bne Krill_CopyFastLoop
                tya
                clc
                adc $ae
                sta $ae
                bcc +
                inc $af
+               jsr Krill_CopyWrittenPointer
                lda Krill_SavedDD00
                and #3
                sta $dd00 ; drive writes while the C64 paints progress
                jsr Krill_CopyProgress
                lda Krill_CopyWritten
                cmp Krill_CopyEnd
                bne +
                lda Krill_CopyWritten+1
                cmp Krill_CopyEnd+1
                beq Krill_CopyFastDone
+               jsr Krill_CopyFastReady
                bcs Krill_CopyFastFailed
                jsr Krill_CopyFastPacketStart
                jsr Krill_CopyStageRAM
                jmp Krill_CopyFastLoop
Krill_CopyFastDone
                jsr Krill_CopyFastReady
                bcs Krill_CopyFastFailed
                jsr Krill_CopyFastStart
                bcs Krill_CopyFastFailed
                lda Krill_SavedDD00
                and #3
                sta $dd00
                lda #$c0
                ldx #$c0
                jsr Krill_CopyFastWait
                bcs Krill_CopyFastFailed
Krill_CopyFastSuccess
                jmp Krill_CopyDelay

Krill_CopyFastFailed
                lda Krill_SavedDD00
                and #3
                sta $dd00
                jsr Krill_CopyLongDelay ; let a live receiver leave its byte loop
                lda Krill_CopyAnyWritten
                ora #$40              ; deferred drive cleanup after DOS CLOSE
                sta Krill_CopyAnyWritten
                jmp Krill_CopyWriteFail

Krill_CopyFastReady
                lda Krill_SavedDD00
                and #3
                sta $dd00
                lda #$40
                ldx #$c0
                jmp Krill_CopyFastWait
Krill_CopyFastPacketStart
                lda Krill_SavedDD00
                and #3
                ora #8
                sta Krill_CopyTXBase
                sta $dd00
                lda Krill_CopyEnd
                sec
                sbc Krill_CopyWritten
                tax
                lda Krill_CopyEnd+1
                sbc Krill_CopyWritten+1
                bne +
                cpx #254
                bcc ++
+               ldx #254
++              stx Krill_CopyFastCount
                clc
                rts

Krill_CopyFastStart
                jsr Krill_CopyFastPacketStart
                lda #$80
                ldx #$80
Krill_CopyFastWait
                sta Krill_CopyWaitValue
                stx Krill_CopyWaitMask
                lda #8
                sta Krill_CopyTimeout
Krill_CopyFastWaitOuter
                ldx #0
                ldy #0
Krill_CopyFastWaitLoop
                lda $dd00
                and Krill_CopyWaitMask
                cmp Krill_CopyWaitValue
                beq Krill_CopyFastWaitOK
                dex
                bne Krill_CopyFastWaitLoop
                dey
                bne Krill_CopyFastWaitLoop
                dec Krill_CopyTimeout
                bne Krill_CopyFastWaitOuter
                sec
                rts
Krill_CopyFastWaitOK
                lda #0
                sta Krill_CopyTimeout
                clc
                rts

; Copy-only two-bit sender. Page-aligned ROM tables encode four pairs.
; Pair writes are 25 C64 cycles apart, fitting both PAL and NTSC windows.
Krill_CopyTXBase = Krill_CopyWaitValue
Krill_CopySendByte
                tax
                bit $dd00
                bpl Krill_CopyByteRaster
                lda #0
                sta Krill_CopyTimeout
Krill_CopyByteReady
                bit $dd00
                bpl Krill_CopyByteRaster
                sec
                sbc #1
                bne Krill_CopyByteReady
                dec Krill_CopyTimeout
                bne Krill_CopyByteReady
                sec
                rts
; Keep the screen visible. Start only where a badline cannot split the byte.
Krill_CopyByteRaster
                lda $d012
                cmp #45
                bcc Krill_CopyByteStart
                cmp #248
                bcs Krill_CopyByteStart
                sec
                sbc $d011
                and #7
                beq Krill_CopyByteRaster
                cmp #6 ; phases 1..5 leave time for all four pairs before a badline
                bcs Krill_CopyByteRaster
Krill_CopyByteStart
                lda Krill_CopyTXBase
                ora #$10
                sta $dd00
                !fill 4,$ea
                lda Krill_CopyPair0,x
                ora Krill_CopyTXBase
                sta $dd00
                bit $00
                !fill 5,$ea
                lda Krill_CopyPair1,x
                ora Krill_CopyTXBase
                sta $dd00
                bit $00
                !fill 5,$ea
                lda Krill_CopyPair2,x
                ora Krill_CopyTXBase
                sta $dd00
                bit $00
                !fill 5,$ea
                lda Krill_CopyPair3,x
                ora Krill_CopyTXBase
                sta $dd00
                !fill 12,$ea
                lda Krill_CopyTXBase
                sta $dd00
                clc
                rts
                !align 255,0
Krill_CopyPair0
                !for .v,0,255 { !byte ((.v & 1) << 5) | ((.v & 2) << 3) }
Krill_CopyPair1
                !for .v,0,255 { !byte ((.v & 4) << 3) | ((.v & 8) << 1) }
Krill_CopyPair2
                !for .v,0,255 { !byte ((.v & 16) << 1) | ((.v & 32) >> 1) }
Krill_CopyPair3
                !for .v,0,255 { !byte ((.v & 64) >> 1) | ((.v & 128) >> 3) }

; On first upload, receiver 0 plus helper 2 or 4 must both be free.
; Later portions require both of our retained reservations instead.
; An unknown physical-write ROM uses the existing KERNAL target writer.
; Bit 7 of AnyWritten keeps this decision for all following portions.
Krill_CopyRawCheck
                lda DiskToCopyTo
                sta Krill_CopyDevice
                lda #6
                ldx #<Krill_CopyRawBufferMR
                ldy #>Krill_CopyRawBufferMR
                jsr Krill_CopyCommand
                bcc +
                sec
                rts
+
                jsr Krill_CopyTalk
                jsr $ffa5
Krill_CopyRawBufferStatus
                pha
                jsr $ffab
                pla
                ; Receiver always needs buffer 0. Prefer helper 2, else 4.
                tax
                lda Krill_CopyAnyWritten
                and #$10
                beq Krill_CopyRawChoose
                txa
                and #1
                beq Krill_CopyRawDenied
                ; Receiver and helper remain reserved between portions.
                lda Krill_CopyAnyWritten
                and #$20
                beq +
                txa
                and #$10
                bne Krill_CopyRawSelectedCached
                beq Krill_CopyRawDenied
+               txa
                and #4
                beq Krill_CopyRawDenied
Krill_CopyRawSelectedCached
                jmp Krill_CopyRawAllowed
Krill_CopyRawChoose
                txa
                and #1
                bne Krill_CopyRawDenied
                txa
                and #4
                beq Krill_CopyRawUse2
                txa
                and #$10
                bne Krill_CopyRawDenied
                lda Krill_CopyAnyWritten
                ora #$20
                bne Krill_CopyRawSelected
Krill_CopyRawUse2
                lda Krill_CopyAnyWritten
                and #$df
Krill_CopyRawSelected
                sta Krill_CopyAnyWritten
                and #1
                bne Krill_CopyRawAllowed
                lda #6
                ldx #<Krill_CopyRawROMMR
                ldy #>Krill_CopyRawROMMR
                jsr Krill_CopyCommand
                bcs Krill_CopyRawDenied
                jsr Krill_CopyTalk
                lda #0
                sta Krill_CopyIndex
Krill_CopyRawCompare
                jsr $ffa5
Krill_CopyRawByte
                ldx Krill_CopyIndex
                cmp Krill_CopyRawExpected,x
                bne Krill_CopyRawUntalkDenied
                inc Krill_CopyIndex
                lda Krill_CopyIndex
                cmp #CopyRawPhysicalEnd-CopyRawWrite
                bcc Krill_CopyRawCompare
                jsr $ffab
Krill_CopyRawAllowed
                clc
                rts
Krill_CopyRawUntalkDenied
                jsr $ffab
Krill_CopyRawDenied
                sec
                rts
Krill_CopyRawBufferMR !pet "m-r"
                !word $024f
                !byte 1
Krill_CopyRawROMMR !pet "m-r"
                !word $f575
                !byte CopyRawPhysicalEnd-CopyRawWrite
Krill_CopyRawExpected = Krill_CopyRawHelperCode + CopyRawWrite - $0500

Krill_CopyFastUploadTarget
                lda Krill_CopyAnyWritten
                and #$10
                beq +
                jmp Krill_CopyFastUploadDone
+
                lda #3
                sta Krill_CopyIndex
                lda #0
                sta $90
                sta Krill_CopyUploadAt
Krill_CopyFastUploadPage
                ; Select ROM pages without adding C64 state or RAM code.
                ldx #0
                lda Krill_CopyAnyWritten
                and #$20
                beq +
                ldx #2
+               lda Krill_CopyIndex
                cmp #3
                beq +
                inx
+               lda Krill_CopyImageLo,x
                clc
                adc Krill_CopyUploadAt
                sta $ae
                lda Krill_CopyImageHi,x
                adc #0
                sta $af
                lda DiskToCopyTo
                jsr $ffb1
                lda #$6f
                jsr $ff93
                ldx #0
- lda Krill_CopyMW,x
                jsr $ffa8
                inx
                cpx #3
                bne -
                lda Krill_CopyUploadAt
                jsr $ffa8
                lda Krill_CopyIndex
                jsr $ffa8
                lda #32
                sta Krill_CopyUploadN
                jsr $ffa8
                ldy #0
-               lda ($ae),y
                jsr $ffa8
                iny
                cpy Krill_CopyUploadN
                bcc -
                jsr $ffae
                lda Krill_CopyUploadAt
                clc
                adc Krill_CopyUploadN
                sta Krill_CopyUploadAt
                bne Krill_CopyFastUploadPage
                lda Krill_CopyIndex
                cmp #3
                bne Krill_CopyFastTuneTarget
                lda Krill_CopyAnyWritten
                and #$10
                bne Krill_CopyFastUploadDone
Krill_CopyFastUploadHelper
                lda Krill_CopyAnyWritten
                and #$20
                beq +
                lda #7
                bne ++
+               lda #5
++              sta Krill_CopyIndex
                jmp Krill_CopyFastUploadPage
Krill_CopyFastTuneTarget
                ; Detect the actual raster wrap; do not depend on a KERNAL flag.
                ; The wider byte window permits spacing 17 on PAL 21-sector
                ; tracks. Keep the existing margin on NTSC and other tracks.
-               lda $d012
--              cmp $d012
                beq --
                bmi -
                cmp #$20
                bcc Krill_CopyFastUploadDone
                lda DiskToCopyTo
                sta Krill_CopyDevice
                lda #7
                ldx #<Krill_CopyPALSkewMW
                ldy #>Krill_CopyPALSkewMW
                jsr Krill_CopyCommand
                bcc Krill_CopyFastUploadDone
                rts
Krill_CopyFastUploadDone
                lda DiskToCopyTo
                jsr $ffb1
                lda #$6f
                jsr $ff93
                ldx #0
- lda Krill_CopyFastME,x
                cpx #3
                bne +
                lda Krill_CopyAnyWritten
                and #$10
                beq +
                lda #<CopyWriterContinue
+
                jsr $ffa8
                inx
                cpx #5
                bne -
                lda Krill_CopyEnd
                sec
                sbc Krill_CopyWritten
                pha
                lda Krill_CopyEnd+1
                sbc Krill_CopyWritten+1
                pha
                tsx
                lda $0102,x
                jsr $ffa8
                pla
                jsr $ffa8
                pla
                jsr $ffae

                lda $90
                cmp #1
                bcs +
                lda Krill_CopyAnyWritten
                ora #$10
                sta Krill_CopyAnyWritten
                clc
+               rts

; Normal completion releases both code buffers before DOS CLOSE can reuse them.
; Failed receivers use the established deferred recovery after DOS CLOSE.
Krill_CopyReleaseHelper
                lda Krill_CopyAnyWritten
                and #$10
                beq Krill_CopyReleaseDone
                lda DiskToCopyTo
                sta Krill_CopyDevice
                lda Krill_CopyAnyWritten
                and #$20
                beq +
                ldx #<Krill_CopyRelease4
                ldy #>Krill_CopyRelease4
                bne ++
+               ldx #<Krill_CopyRelease2
                ldy #>Krill_CopyRelease2
++              lda #5
                jsr Krill_CopyCommand
                jsr Krill_CopyLongDelay
                lda Krill_CopyAnyWritten
                and #$ef
                sta Krill_CopyAnyWritten
Krill_CopyReleaseDone
                rts
Krill_CopyRelease2 !pet "m-e"
                !word Krill_CopyReleaseEntry2
Krill_CopyRelease4 !pet "m-e"
                !word Krill_CopyReleaseEntry4

Krill_CopyImageLo !byte <Krill_CopyFastTargetCode,<Krill_CopyRawHelperCode,<Krill_CopyFastTargetCode4,<Krill_CopyRawHelperCode4
Krill_CopyImageHi !byte >Krill_CopyFastTargetCode,>Krill_CopyRawHelperCode,>Krill_CopyFastTargetCode4,>Krill_CopyRawHelperCode4
Krill_CopyFastRecoverME !pet "m-e"
                !word CopyWriterRestore
Krill_CopyFastME !pet "m-e"
                !word $0300
Krill_CopyPALSkewMW !pet "m-w"
                !word CopyWriterPALTrack
                !byte 1,21
; $0205/$0206 are the extra M-E length bytes. File-buffer operations do
; not use the command buffer. A non-local DOS error abandons this routine;
; the C64 timeout then invokes CopyWriterRestore through a fresh M-E command.
; Same receiver address and size; helper buffer follows actual DOS allocation.
!zone Krill_CopyDrive2 {
.RawBuffer = 2
; Copy-only 1541 receiver and raw-write helper. RawBuffer is 2 or 4.
.FastTargetCode
!pseudopc $0300 {

.CopyWriterEntry           jsr .CopyRawReserve ; controller IRQs do not allocate DOS buffers
.CopyWriterContinue        sei ; buffer 0's first bytes hold the quiet timer trampoline
                tsx
                stx .CopyWriterSP+1
                lda $180e
                ora #$80 ; IER readback bit 7 is not set on all emulations
                sta .CopyWriterIER+1
                lda #$7f
                sta $180e
                lda #8
                sta $1800
.CopyWriterNext
                lda #2
                sta $83
                sta $84
                sta $180d
                cli
                jsr $d107
                jsr $df93
                asl
                tax
                sei
                ; Ready is CLK high / DATA low, distinct from idle DOS.
                lda #2
                sta $1800
-               bit $1800
                bpl -
                lda #$10
                sta $1800
                ; A parked source needs time to mirror ATN. Wait until
                ; every drive has released DATA before taking the baseline.
-               lda $1800
                and #1
                bne -
.CopyWriterReceive         jsr .CopyWriterGetByte
                sta ($99,x)
                inc $99,x
                lda $0205
                bne +
                dec $0206
+               dec $0205
                lda $0205
                ora $0206
                beq .CopyWriterBlockReceived
                lda $99,x
                bne .CopyWriterReceive
.CopyWriterBlockReceived
                lda #$18
                sta $1800
-               bit $1800
                bmi -
                lda #8
                sta $1800
                lda #2
                sta $180d
                cli
                lda $99,x
                bne .CopyWriterAfterBlock
                jsr .CopyRawWrt0
                ldx $43 ; controller sector count for the track just written
.CopyWriterPALTrack cpx #$ff ; host enables the shorter PAL spacing for 21-sector tracks
                bne +
                dex
                dex
+               dex
                dex
                stx $69 ; adapt allocation spacing to the track density
.CopyWriterAfterBlock
                lda $0205
                ora $0206
                bne .CopyWriterNext
                ; Finish physical jobs before the separate quiet routine runs.
                ; Receiver and helper stay reserved until the file is closed.
                cli
                ldx #4
.CopyWriterLastJob     lda $00,x
                bmi .CopyWriterLastJob
                dex
                bpl .CopyWriterLastJob
                sei
                lda #2
                sta $1800
-               bit $1800
                bpl -
                lda #$10
                sta $1800
-               bit $1800
                bmi -
                txa ; X=$ff after the completed job scan; handshake above preserves it
.CopyWriterAbort
.CopyWriterSP          ldx #0
                txs
                tay
                ; Normal return keeps both code buffers and allocation spacing.
                ; Only final/error cleanup restores the original spacing.
                bmi .CopyWriterRestoreIO
.CopyWriterRestore
                jsr .CopyRawRelease
                lda #$60
                sta .CopyWriterRestore ; idempotent after DOS reuses the helper buffer
.CopyWriterRestoreIO
                lda #0
                sta $1800
                lda #2
                sta $180d
.CopyWriterIER         lda #$82
                sta $180e
                cli
                rts
; Two inverted input bits per sample: DATA at bit 0, CLK at bit 2.
; C64 starts each byte by pulling CLK low; ATN stays asserted throughout.
.CopyWriterGetByte
.CopyWriterIdle lda $1800
                and #4
                bne .CopyWriterIdle
                lda #$12
                sta $1800 ; DATA low: ready for the next byte
.CopyWriterStart lda $1800
                bpl .CopyWriterAbort
                and #4
                beq .CopyWriterStart
                lda #$10
                sta $1800 ; release DATA before sampling the four pairs
                pha
                pla
                bit $00 ; ten drive cycles, without changing the sampled timing
                ldy #4
.CopyWriterPair lda $1800
                lsr
                ror $85
                lsr
                lsr
                ror $85
                dey
                bne .CopyWriterPair ; samples are 25 drive cycles apart
                lda $85
                rts

}
.FastTargetEnd
!if .FastTargetEnd-.FastTargetCode > 256 { !error "Copy writer exceeds drive buffer zero" }
                !fill 256-(.FastTargetEnd-.FastTargetCode),0
.RawHelperCode
; Selected helper buffer: reserved along with buffer 0 until final cleanup.
; Only normal DOS channels are active here; RawCheck confirmed both free.
!pseudopc $0300+.RawBuffer*$100 {

                jmp .CopyRawJob
.CopyRawReserve
                lda $69
                sta .CopyRawSkewRestore+1
                lda #18
                sta $69
                lda $024f
                ora #1+(1<<.RawBuffer)
                sta $024f
                rts
; Clear just our reservations: a non-local DOS error may already have
; released file buffers, so restoring an old allocation bitmap is unsafe.
.CopyRawRelease
                lda #$ff-(1+(1<<.RawBuffer)) ; abort/final cleanup releases both
.CopyRawKeep
                pha
.CopyRawSkewRestore  lda #18
                sta $69
                pla
                and $024f
                sta $024f
.CopyRawReleased
                rts
!if <.CopyRawRelease > $fd { !error "Copy helper entry crosses page" }
; WRT0 with the physical $90 write replaced by an $E0 execute job.
; The selected helper supplies code; the data buffer keeps DOS accounting.
.CopyRawWrt0
                jsr $d1d3
                jsr $f11e
                lda #0
                jsr $d4c8
                lda $80
                jsr $cff1
                lda $81
                jsr $cff1
                sei
                jsr $d0c7
                stx .CopyRawData+1
                txa
                clc
                adc #3
                sta .CopyRawPage+1
                txa
                asl
                tax
                lda $06,x
                sta $06+.RawBuffer*2
                lda $07,x
                sta $07+.RawBuffer*2
                ldx .CopyRawData+1
                lda #1
                sta $00,x
                lda #$e0
                sta .RawBuffer
                cli
-               lda .RawBuffer
                bmi -
                ldx .CopyRawData+1
                jsr $d599
                jsr $cf1e
                jsr $d6d0
                lda #2
                jmp $d4c8
.CopyRawJob
                lda #1
                sta .RawBuffer
.CopyRawData         ldx #2
                stx $3f
                lda #$90
                sta $00,x
                ; The controller already points $32/$33 at the helper's header,
                ; mirrored from the data job before this execute job was queued.
                lda #0
                sta $30
.CopyRawPage         lda #5
                sta $31
.CopyRawWrite
                ; Physical 1541 write sequence ($F575-$F5D8), relocated.
                ; Preserve write-protect/sync checks and GCR conversion.
                ; The success tail below controls DOS buffer restoration.
                ; Reference: https://github.com/mist64/dos1541, lcc.wrt.s.
                jsr $f5e9             ; CHKBLK
                sta $3a               ; CHKSUM
                lda $1c00
                and #$10
                bne .CopyRawWritable
                lda #8
                jmp $f969             ; controller error: write protected
.CopyRawWritable
                jsr $f78f             ; BINGCR
                jsr $f510             ; SRCH, bounded sector/header search
                ldx #9                ; header gap
.CopyRawGap      bvc .CopyRawGap
                clv
                dex
                bne .CopyRawGap
                lda #$ff
                sta $1c03             ; data port output
                lda $1c0c
                and #$1f
                ora #$c0
                sta $1c0c             ; write mode
                lda #$ff
                ldx #5
                sta $1c01
                clv
.CopyRawSync     bvc .CopyRawSync
                clv
                dex
                bne .CopyRawSync
                ldy #187
.CopyRawOverflow lda $0100,y
-               bvc -
                clv
                sta $1c01
                iny
                bne .CopyRawOverflow
.CopyRawBuffer   lda ($30),y
-               bvc -
                clv
                sta $1c01
                iny
                bne .CopyRawBuffer
-               bvc -
                lda $1c0c
                ora #$e0
                sta $1c0c             ; read mode
                lda #0
                sta $1c03
.CopyRawPhysicalEnd
                ; CLOSE may reuse the last full block: restore at each portion end.
                ; CF1E also reads the old link when allocating a second buffer.
                ; Otherwise the next receive replaces the old payload before use.
                ; DFB7 preserves Y=0 from the completed write loop. Clear the
                ; GCR flag to skip F969's automatic WTOBIN on this success path.
                ; Errors above retain DOS's normal restoration and retry handling.
                lda $0205
                ora $0206
                beq +
                jsr $dfb7
                beq +
                sty $50
+
                lda #1                ; done; no $A0 read-back verify job
                jmp $f969
.CopyRawEnd = *
                !if * > $0400+.RawBuffer*$100 { !error "Raw helper exceeds selected drive buffer" }
                !fill $0400+.RawBuffer*$100-*,0
}
.RawHelperEnd
Krill_CopyFastTargetCode = .FastTargetCode
Krill_CopyFastTargetEnd = .FastTargetEnd
Krill_CopyRawHelperCode = .RawHelperCode
Krill_CopyRawHelperEnd = .RawHelperEnd
CopyWriterRestore = .CopyWriterRestore
CopyWriterContinue = .CopyWriterContinue
CopyWriterPALTrack = .CopyWriterPALTrack+1
CopyRawWrite = .CopyRawWrite
CopyRawPhysicalEnd = .CopyRawPhysicalEnd
Krill_CopyRawWrite2 = .CopyRawWrite
Krill_CopyRawReleased2 = .CopyRawReleased
Krill_CopyReleaseEntry2 = .CopyRawRelease
CopyRawReleased = .CopyRawReleased
}
!zone Krill_CopyDrive4 {
.RawBuffer = 4
; Copy-only 1541 receiver and raw-write helper. RawBuffer is 2 or 4.
.FastTargetCode
!pseudopc $0300 {

.CopyWriterEntry           jsr .CopyRawReserve ; controller IRQs do not allocate DOS buffers
.CopyWriterContinue        sei ; buffer 0's first bytes hold the quiet timer trampoline
                tsx
                stx .CopyWriterSP+1
                lda $180e
                ora #$80 ; IER readback bit 7 is not set on all emulations
                sta .CopyWriterIER+1
                lda #$7f
                sta $180e
                lda #8
                sta $1800
.CopyWriterNext
                lda #2
                sta $83
                sta $84
                sta $180d
                cli
                jsr $d107
                jsr $df93
                asl
                tax
                sei
                ; Ready is CLK high / DATA low, distinct from idle DOS.
                lda #2
                sta $1800
-               bit $1800
                bpl -
                lda #$10
                sta $1800
                ; A parked source needs time to mirror ATN. Wait until
                ; every drive has released DATA before taking the baseline.
-               lda $1800
                and #1
                bne -
.CopyWriterReceive         jsr .CopyWriterGetByte
                sta ($99,x)
                inc $99,x
                lda $0205
                bne +
                dec $0206
+               dec $0205
                lda $0205
                ora $0206
                beq .CopyWriterBlockReceived
                lda $99,x
                bne .CopyWriterReceive
.CopyWriterBlockReceived
                lda #$18
                sta $1800
-               bit $1800
                bmi -
                lda #8
                sta $1800
                lda #2
                sta $180d
                cli
                lda $99,x
                bne .CopyWriterAfterBlock
                jsr .CopyRawWrt0
                ldx $43 ; controller sector count for the track just written
.CopyWriterPALTrack cpx #$ff ; host enables the shorter PAL spacing for 21-sector tracks
                bne +
                dex
                dex
+               dex
                dex
                stx $69 ; adapt allocation spacing to the track density
.CopyWriterAfterBlock
                lda $0205
                ora $0206
                bne .CopyWriterNext
                ; Finish physical jobs before the separate quiet routine runs.
                ; Receiver and helper stay reserved until the file is closed.
                cli
                ldx #4
.CopyWriterLastJob     lda $00,x
                bmi .CopyWriterLastJob
                dex
                bpl .CopyWriterLastJob
                sei
                lda #2
                sta $1800
-               bit $1800
                bpl -
                lda #$10
                sta $1800
-               bit $1800
                bmi -
                txa ; X=$ff after the completed job scan; handshake above preserves it
.CopyWriterAbort
.CopyWriterSP          ldx #0
                txs
                tay
                ; Normal return keeps both code buffers and allocation spacing.
                ; Only final/error cleanup restores the original spacing.
                bmi .CopyWriterRestoreIO
.CopyWriterRestore
                jsr .CopyRawRelease
                lda #$60
                sta .CopyWriterRestore ; idempotent after DOS reuses the helper buffer
.CopyWriterRestoreIO
                lda #0
                sta $1800
                lda #2
                sta $180d
.CopyWriterIER         lda #$82
                sta $180e
                cli
                rts
; Two inverted input bits per sample: DATA at bit 0, CLK at bit 2.
; C64 starts each byte by pulling CLK low; ATN stays asserted throughout.
.CopyWriterGetByte
.CopyWriterIdle lda $1800
                and #4
                bne .CopyWriterIdle
                lda #$12
                sta $1800 ; DATA low: ready for the next byte
.CopyWriterStart lda $1800
                bpl .CopyWriterAbort
                and #4
                beq .CopyWriterStart
                lda #$10
                sta $1800 ; release DATA before sampling the four pairs
                pha
                pla
                bit $00 ; ten drive cycles, without changing the sampled timing
                ldy #4
.CopyWriterPair lda $1800
                lsr
                ror $85
                lsr
                lsr
                ror $85
                dey
                bne .CopyWriterPair ; samples are 25 drive cycles apart
                lda $85
                rts

}
.FastTargetEnd
!if .FastTargetEnd-.FastTargetCode > 256 { !error "Copy writer exceeds drive buffer zero" }
                !fill 256-(.FastTargetEnd-.FastTargetCode),0
.RawHelperCode
; Selected helper buffer: reserved along with buffer 0 until final cleanup.
; Only normal DOS channels are active here; RawCheck confirmed both free.
!pseudopc $0300+.RawBuffer*$100 {

                jmp .CopyRawJob
.CopyRawReserve
                lda $69
                sta .CopyRawSkewRestore+1
                lda #18
                sta $69
                lda $024f
                ora #1+(1<<.RawBuffer)
                sta $024f
                rts
; Clear just our reservations: a non-local DOS error may already have
; released file buffers, so restoring an old allocation bitmap is unsafe.
.CopyRawRelease
                lda #$ff-(1+(1<<.RawBuffer)) ; abort/final cleanup releases both
.CopyRawKeep
                pha
.CopyRawSkewRestore  lda #18
                sta $69
                pla
                and $024f
                sta $024f
.CopyRawReleased
                rts
!if <.CopyRawRelease > $fd { !error "Copy helper entry crosses page" }
; WRT0 with the physical $90 write replaced by an $E0 execute job.
; The selected helper supplies code; the data buffer keeps DOS accounting.
.CopyRawWrt0
                jsr $d1d3
                jsr $f11e
                lda #0
                jsr $d4c8
                lda $80
                jsr $cff1
                lda $81
                jsr $cff1
                sei
                jsr $d0c7
                stx .CopyRawData+1
                txa
                clc
                adc #3
                sta .CopyRawPage+1
                txa
                asl
                tax
                lda $06,x
                sta $06+.RawBuffer*2
                lda $07,x
                sta $07+.RawBuffer*2
                ldx .CopyRawData+1
                lda #1
                sta $00,x
                lda #$e0
                sta .RawBuffer
                cli
-               lda .RawBuffer
                bmi -
                ldx .CopyRawData+1
                jsr $d599
                jsr $cf1e
                jsr $d6d0
                lda #2
                jmp $d4c8
.CopyRawJob
                lda #1
                sta .RawBuffer
.CopyRawData         ldx #2
                stx $3f
                lda #$90
                sta $00,x
                ; The controller already points $32/$33 at the helper's header,
                ; mirrored from the data job before this execute job was queued.
                lda #0
                sta $30
.CopyRawPage         lda #5
                sta $31
.CopyRawWrite
                ; Physical 1541 write sequence ($F575-$F5D8), relocated.
                ; Preserve write-protect/sync checks and GCR conversion.
                ; The success tail below controls DOS buffer restoration.
                ; Reference: https://github.com/mist64/dos1541, lcc.wrt.s.
                jsr $f5e9             ; CHKBLK
                sta $3a               ; CHKSUM
                lda $1c00
                and #$10
                bne .CopyRawWritable
                lda #8
                jmp $f969             ; controller error: write protected
.CopyRawWritable
                jsr $f78f             ; BINGCR
                jsr $f510             ; SRCH, bounded sector/header search
                ldx #9                ; header gap
.CopyRawGap      bvc .CopyRawGap
                clv
                dex
                bne .CopyRawGap
                lda #$ff
                sta $1c03             ; data port output
                lda $1c0c
                and #$1f
                ora #$c0
                sta $1c0c             ; write mode
                lda #$ff
                ldx #5
                sta $1c01
                clv
.CopyRawSync     bvc .CopyRawSync
                clv
                dex
                bne .CopyRawSync
                ldy #187
.CopyRawOverflow lda $0100,y
-               bvc -
                clv
                sta $1c01
                iny
                bne .CopyRawOverflow
.CopyRawBuffer   lda ($30),y
-               bvc -
                clv
                sta $1c01
                iny
                bne .CopyRawBuffer
-               bvc -
                lda $1c0c
                ora #$e0
                sta $1c0c             ; read mode
                lda #0
                sta $1c03
.CopyRawPhysicalEnd
                ; CLOSE may reuse the last full block: restore at each portion end.
                ; CF1E also reads the old link when allocating a second buffer.
                ; Otherwise the next receive replaces the old payload before use.
                ; DFB7 preserves Y=0 from the completed write loop. Clear the
                ; GCR flag to skip F969's automatic WTOBIN on this success path.
                ; Errors above retain DOS's normal restoration and retry handling.
                lda $0205
                ora $0206
                beq +
                jsr $dfb7
                beq +
                sty $50
+
                lda #1                ; done; no $A0 read-back verify job
                jmp $f969
.CopyRawEnd = *
                !if * > $0400+.RawBuffer*$100 { !error "Raw helper exceeds selected drive buffer" }
                !fill $0400+.RawBuffer*$100-*,0
}
.RawHelperEnd
Krill_CopyFastTargetCode4 = .FastTargetCode
Krill_CopyRawHelperCode4 = .RawHelperCode
!if .CopyWriterRestore != CopyWriterRestore { !error "Copy recovery addresses differ" }
!if .CopyWriterContinue != CopyWriterContinue { !error "Copy receiver entry addresses differ" }
!if .CopyWriterPALTrack+1 != CopyWriterPALTrack { !error "Copy spacing addresses differ" }
!if <.CopyRawRelease != <Krill_CopyReleaseEntry2 { !error "Copy helper entry offsets differ" }
Krill_CopyRawWrite4 = .CopyRawWrite
Krill_CopyRawReleased4 = .CopyRawReleased
Krill_CopyReleaseEntry4 = .CopyRawRelease
}
Krill_CopyROMEnd = *

; Keep decimal helpers after the copy tables so their page alignment is unchanged.
; --- Decimal conversion ---
; Shared decimal conversion. RAM callers use their IRQ-protected entries;
; GetDiskValues_ROM calls directly without changing the active bank.
Decimal_ROMStart = *
; Converts file_size to 4 char string at FDFE+Y
ConvertToDecStr_ROM
                jsr ConvertToDec_ROM
                ; Converts file_size_dec to 4 char string at FDFE
                lda file_size_dec+2
                beq +
                ; Values > 9999 blocks are shown as "xx K"
                jsr MakeLoNybChar
                sta ($fd),y
                ;
                iny
                lda file_size_dec+1
                jsr MakeHiNybChar
                sta ($fd),y
                ;
                iny
                lda #$20
                sta ($fd),y
                ;
                iny
                lda #$4b          ; "K"
                sta ($fd),y
                rts
+               ; Normal four-digit value
                ; X supplies a space for zeroes until the first non-zero digit.
                ldx #$20
                lda file_size_dec+1
                jsr MakeHiNybChar
                jsr WriteDecDigit
                ;
                iny
                lda file_size_dec+1
                jsr MakeLoNybChar
                jsr WriteDecDigit
                ;
                iny
                lda file_size_dec
                jsr MakeHiNybChar
                jsr WriteDecDigit
                ;
                iny
                lda file_size_dec
                jsr MakeLoNybChar
                sta ($fd),y
                rts

; Write a digit without reading the destination; the final digit bypasses this.
WriteDecDigit
                cmp #$30
                bne +
                txa
                bne ++              ; X is either space or zero
+               ldx #$30
++              sta ($fd),y
                rts

MakeHiNybChar   lsr
                lsr
                lsr
                lsr
                ora #$30
                rts

MakeLoNybChar   and #$0f
                ora #$30
                rts

; Converts file_size (hex) to file_size_dec (decimal)
ConvertToDec_ROM
                sed
                lda #0
                sta file_size_dec
                sta file_size_dec+1
                sta file_size_dec+2
                ldx #16
-               asl file_size
                rol file_size+1
                lda file_size_dec
                adc file_size_dec
                sta file_size_dec
                lda file_size_dec+1
                adc file_size_dec+1
                sta file_size_dec+1
                lda file_size_dec+2
                adc file_size_dec+2
                sta file_size_dec+2
                dex
                bne -
                cld
                rts
Decimal_ROMEnd = *

; --- Drive icon device-number conversion ---
DriveIcon_ROMStart = *
; Device number in A; conversion shares bank 6 with ConvertToDec_ROM.
GetDrvCharInds_ROM  sta file_size
                ldx #0
                stx file_size+1
                cmp #8
                bne +
                ; dev no 8
                +LDX_WM 126,20
                bne SetDevCharInd89_ROM; jmp SetDevCharInds
+               cmp #9
                bne +
                ; dev no 9
                +LDX_WM 122,16
SetDevCharInd89_ROM txa
                inx
                stx DevCharIndex2
                rts
+               ; dev no 10 to 29
                jsr ConvertToDec_ROM
                lda file_size_dec
                lsr
                lsr
                lsr
                lsr
                clc
                +adc_WM 79,239
                pha
                lda file_size_dec
                and #%00001111
                clc
                +adc_WM 82,242
                sta DevCharIndex2
                pla
                rts
DriveIcon_ROMEnd = *

; --- CIA TOD clock setting ---
Clock_ROMStart = *
; Sets the TOD to the values in Clock.
SetTOD_ROM          lda $dc0f
                and #%01111111
                sta $dc0f
                ;
                lda Clock+2
                asl
                asl
                asl
                asl
                ora Clock+3
                sta $dc0a
                ;
                lda Clock
                asl
                asl
                asl
                asl
                ora Clock+1
                ;
                bne +
                lda #$92
                bne ++       ; always taken
+               cmp #$13
                bcc ++       ; 01 to 12
                sed
                sbc #$12
                cld
                ora #%10000000
++              sta $dc0b
                lda #0
                sta $dc08
                sta $dc09
                rts
Clock_ROMEnd = *

; --- Free ROM space ---
BANK_6_ROMEnd = *
!if * > $a000 { !error "ROM bank 6 exceeds 8 KiB" }
                !fill $a000 - *, $ff
