;-------------------------------------------------
; Show dialog routines
;
DeactivateWnd   jsr PaintCurWndDeac
                jmp WindowToScreen

; Is called at the end of each show_dialog function
ShowTheDialog   lda #PM_DIALOG
                sta ProgramMode
                jmp RepaintAll;PaintCurWndViaBufToScreen

; Shows dialog with text "Are you sure?"
; Expects:
; * title string in FDFE
; * address to jump to right after yes/no decision in ModalAddress
ShowAreYouSureDlg
                ldx #<Str_Mess_Sure
                ldy #>Str_Mess_Sure
                jmp ShowYesNoDlg

AdjustCtrlPos   ldx StringHeight
                inx
                stx ControlPosY
                lda StringWidth
                clc
                adc #2
                sec
                sbc ControlWidth
                sta ControlPosX
                jmp UpdateControl

SaveFBFD_Deact  lda $fd
                pha
                lda $fe
                pha
                lda $fb
                pha
                lda $fc
                pha
                jsr DeactivateWnd
                pla
                sta ZP_60
                pla
                sta ZP_5F
                pla
                sta $fe
                pla
                sta $fd
                rts

; Shows question dlg with multi-line string in Addr(X/Y)
; and title in FDFE
ShowYesNoDlg    stx $fb
                sty $fc
                jsr SaveFBFD_Deact
                ldx #<Wnd_Dlg_YesNo
                ldy #>Wnd_Dlg_YesNo
                jsr CreateWindow
                ldx $fd
                ldy $fe
                jsr SetCurWndTitle
                ;
                jsr AddMLLabelToDlg; Also adjusts window width and height
                ;
                ldx #<Ctrl_YN_NoBtn
                ldy #>Ctrl_YN_NoBtn
                jsr AddControl
                lda #(BIT_CTRL_DBLFRAME_RGT + BIT_CTRL_DBLFRAME_BTM + BIT_CTRL_DBLFRAME_LFT)
                jsr AddBits_Adjust
                ;jsr AdjustCtrlPos
                ;lda #(BIT_CTRL_DBLFRAME_RGT + BIT_CTRL_DBLFRAME_BTM + BIT_CTRL_DBLFRAME_LFT)
                ;ora ControlBits
                ;sta ControlBits
                ;lda #ID_BTN_NO
                ;sta ControlID
                ;jsr UpdateControl
                ;
                ldx #<Ctrl_YN_YesBtn
                ldy #>Ctrl_YN_YesBtn
                jsr AddControl
                lda #(BIT_CTRL_DBLFRAME_RGT + BIT_CTRL_DBLFRAME_BTM)
                jsr AddBits_Adjust
                lda ControlPosX
                sec
                sbc #5
                sta ControlPosX
                jsr UpdateControl
                ;jsr AdjustCtrlPos
                ;lda ControlPosX
                ;sec
                ;sbc #5
                ;sta ControlPosX
                ;lda #(BIT_CTRL_DBLFRAME_RGT + BIT_CTRL_DBLFRAME_BTM)
                ;ora ControlBits
                ;sta ControlBits
                ;lda #ID_BTN_YES
                ;sta ControlID
                ;jsr UpdateControl
                ;
                jmp ShowTheDialog

AddBits_Adjust  ora ControlBits
                sta ControlBits
                jsr AdjustCtrlPos
                jmp UpdateControl

; Creates message with multi-line string in FBFC
CreateMsgDlg    lda #PM_DIALOG
                sta ProgramMode
                jsr SaveFBFD_Deact
                ;
                ldx #<Wnd_Dlg_ShowMess
                ldy #>Wnd_Dlg_ShowMess
                jsr CreateWindow
                ;
                jsr AddMLLabelToDlg; Also adjusts window width and height
                ;
                ldx #<Ctrl_SM_OkBtn
                ldy #>Ctrl_SM_OkBtn
                jsr AddControl
                lda #(BIT_CTRL_DBLFRAME_RGT + BIT_CTRL_DBLFRAME_BTM)
                jmp AddBits_Adjust
                ;lda #(BIT_CTRL_DBLFRAME_RGT + BIT_CTRL_DBLFRAME_BTM)
                ;ora ControlBits
                ;sta ControlBits
                ;jsr AdjustCtrlPos
                ;lda #ID_BTN_OK
                ;sta ControlID
                ;jmp UpdateControl

IsMessageModal  !byte 0

; Shows message with multi-line string in Addr(X,Y)
ShowMessage     stx $fb
                sty $fc
                jsr CreateMsgDlg
                jmp ShowTheDialog

; Shows error message with multi-line string in Addr(X,Y)
ShowErrorMsg    stx $fb
                sty $fc
                jsr CreateMsgDlg
                ldx #<Str_Dlg_Error
                ldy #>Str_Dlg_Error
                jsr SetCurWndTitle
                jmp ShowTheDialog

;-----------------------------------------
CreateDevNoDlg  jsr DeactivateWnd
                ldx #<Wnd_Dlg_DevNo
                ldy #>Wnd_Dlg_DevNo
                jsr CreateWindowEx
                jsr SelectControl1
                lda #(BIT_CTRL_DBLFRAME_TOP + BIT_CTRL_DBLFRAME_BTM)
                jsr SetControlBits
                jsr SelectControl2
                lda #(BIT_CTRL_DBLFRAME_TOP + BIT_CTRL_DBLFRAME_BTM)
                ;jmp SetControlBits

; Sets control bits in A and updates control
SetControlBits  ora ControlBits
                sta ControlBits
                jmp UpdateControl

; Shows device number dialog
ShowDeviceNoDlg jsr GetCurDeviceNo
                ;
                ;lda WindowOnHeap
                ;sta $a0
                ;lda WindowOnHeap+1
                ;sta $a1
                lda WindowPosY
                pha
                lda WindowPosX
                pha
                ;
                jsr CreateDevNoDlg
                ;
                ; Set dialog position
                ;ldy #WNDSTRUCT_POSX
                ;lda ($a0),y
                pla
                clc
                adc #8
                sta WindowPosX
                ;iny
                ;lda ($a0),y
                pla
                sta WindowPosY
                jsr UpdateWindow
                jsr SetDevNoLabels
                jmp ShowTheDialog

; Sets label and updown in DevNoDlg
; Requires CurDeviceInd filled
SetDevNoLabels  ; Set label "A:" or "B:"
                jsr SelectControl0
                lda CurDeviceInd
                tax
                clc
                adc #$61
                sta Ctrl_DN_DevInd
                ; UpDown
                jsr SelectControl1
                lda ControlBits
                ora #BIT_CTRL_DBLFRAME_TOP
                sta ControlBits
                lda CSTM_DevNumbers,x
                sta file_size
                lda #0
                sta file_size+1
                jsr ConvertToDec
                lda file_size_dec
                and #%11110000
                lsr
                lsr
                lsr
                lsr
                sta ControlIndex+UPDOWN_DIGIT_HI
                lda file_size_dec
                and #%00001111
                sta ControlIndex+UPDOWN_DIGIT_LO
                lda #8
                sta ControlIndex+UPDOWN_LOWERLIMIT
                lda #$15
                sta ControlIndex+UPDOWN_UPPERLIMIT
                jsr UpdateControl
                ; OK button
                ;lda #2
                ;ldx #ID_BTN_OK
                ;jmp SelCtrlAndSetID
;-----------------------------------------

ClearImageStr   ldx #15
                lda #32
-               sta Str_DialogEdit,x
                dex
                bpl -
                rts

; Shows new file dialog
ShowNewFileDlg  jsr DeactivateWnd
                ldx #<Wnd_Dlg_NewFile
                ldy #>Wnd_Dlg_NewFile
                jsr CreateWindowEx
                ; Set up image name edit
                jsr ClearImageStr
                ldx #3
-               lda Str_NewFile_Imgs,x
                sta Ctrl_NF_ImgType,x
                dex
                bpl -
                jsr SelectControl2
                jsr PrepareEditCommon
                ; Set up list view
                ;ldx #ID_LB_IMAGES
                ;lda #3
                ;jsr SelCtrlAndSetID
                jsr SelectControl4
                lda #0
                sta ControlHilIndex
                ;sta ControlTopIndex
                lda #5
                ldx #<StrLst_FileNew
                ldy #>StrLst_FileNew
                jsr SetCtrlStringList
                ;
                ;ldx #ID_BTN_OK
                ;lda #4
                ;jsr SelCtrlAndSetID
                ;
                ;ldx #ID_BTN_CANCEL
                ;lda #5
                ;jsr SelCtrlAndSetID
                jmp ShowTheDialog

SetFileNameUC   lda #BIT_CTRL_UPPERCASE
                sta ControlBits
                ldx #<Str_FileName
                ldy #>Str_FileName
                jmp SetCtrlString

; Shows a load dialog when loading and running a file
ShowLoadDlg     jsr DeactivateWnd
                ldx #<Wnd_Dlg_Load
                ldy #>Wnd_Dlg_Load
                jsr CreateWindowEx
                ;
                jsr SelectControl0
                jsr SetFileNameUC
                jmp ShowTheDialog

; Shows copy file dialog
ShowCopyFileDlg jsr DeactivateWnd
                ldx #<Wnd_Dlg_CopyFile
                ldy #>Wnd_Dlg_CopyFile
                jsr CreateWindowEx
                ; Progressbar
                jsr SelectControl0
                lda FileSizeHex
                sta ControlIndex+PROGBAR_MAX_LO
                lda FileSizeHex+1
                sta ControlIndex+PROGBAR_MAX_HI
                ora FileSizeHex
                bne +
                lda #1          ; Empty files still need a nonzero progress scale.
                sta ControlIndex+PROGBAR_MAX_LO
+               lda #0
                sta ControlIndex+PROGBAR_VAL_LO
                sta ControlIndex+PROGBAR_VAL_HI
                jsr UpdateControl
                ; Filename label
                jsr SelectControl1
                jsr SetFileNameUC
                ; Label "From A/B to B/A" label
                jsr SelectControl2
                lda DiskToCopyFrom+1
                clc
                adc #$61
                ldx #10
                sta Ctrl_CF_Label2,x
                lda DiskToCopyTo+1
                clc
                adc #$61
                ldx #15
                sta Ctrl_CF_Label2,x
                jmp ShowTheDialog

; Calls GetCurDeviceNo and loads DiskHasError,x to A
GetCurDiskError jsr GetCurDeviceNo
                lda DiskHasError,x
                rts

; Shows disk info dialog
ShowDiskInfoDlg jsr GetCurDiskError
                beq +
                rts
+               jsr DeactivateWnd
                ;
                ldx #<Wnd_Dlg_DiskInfo
                ldy #>Wnd_Dlg_DiskInfo
                jsr CreateWindowEx
                ; Colorbox label 1
                jsr SelectControl4
                ldy #CL_DARKGRAY
                jsr SetCtrlColor
                ; Colorbox label 2
                lda #5
                jsr SelectControl
                ldy #CL_WHITE
                jsr SetCtrlColor
                ; Button
                ldy #1
                lda #(BIT_CTRL_DBLFRAME_RGT + BIT_CTRL_DBLFRAME_BTM)
                jsr SelCtrl_AddBits
                ; Progressbar
                ldx CurDeviceInd
                jsr SelectControl0
                lda DiskSizeHexLo,x
                sta ControlIndex+PROGBAR_MAX_LO
                sec
                sbc BlocksFreeHexLo,x
                sta ControlIndex+PROGBAR_VAL_LO
                lda DiskSizeHexHi,x
                sta ControlIndex+PROGBAR_MAX_HI
                sbc BlocksFreeHexHi,x
                sta ControlIndex+PROGBAR_VAL_HI
                jsr UpdateControl
                ;
                ldy WriteProtected,x; y = 0, 1, or 2
                lda Str_WriteProtLo,y
                sta smc_wp+1
                lda Str_WriteProtHi,y
                sta smc_wp+2
                ldx #3
smc_wp          lda $ffff,x
                sta Ctrl_DI_Label7+5,x
                dex
                bpl smc_wp
                ;
                ldx #3
                ldy CurDeviceInd
                tya
                asl
                asl
                clc
                adc #3
                tay
-               lda Str_DriveType,y
                sta Ctrl_DI_Label6+5,x
                lda Str_DiskSize,y
                sta Ctrl_DI_Label9+5,x
                lda Str_Occupied,y
                sta Ctrl_DI_Label10+5,x
                lda Str_BlocksFree,y
                sta Ctrl_DI_Label11+5,x
                lda Str_NumFiles,y
                sta Ctrl_DI_Label8+5,x
                dey
                dex
                bpl -                
                jmp ShowTheDialog

Str_WriteProtLo !byte <Str_No, <Str_Yes, <Str_DriveTypes
Str_WriteProtHi !byte >Str_No, >Str_Yes, >Str_DriveTypes

; Shows format dialog
ShowFormatDlg   jsr GetCurDiskError
                beq +
                rts
+               jsr DeactivateWnd
                ;
                ldx #<Wnd_Dlg_Format
                ldy #>Wnd_Dlg_Format
                jsr CreateWindowEx
                ;
                jsr SelectControl1
                jsr PrepareEditSL
                ;
                jsr SelectControl2
                lda #0
                sta ControlHilIndex
                ldx #<Str_Dlg_For_RBG
                ldy #>Str_Dlg_For_RBG
                lda #2
                jsr SetCtrlStringList
                ;
                ldy #3
                lda #BIT_CTRL_DBLFRAME_RGT
                jsr SelCtrl_AddBits
                ;jsr SelectControl3
                ;lda #BIT_CTRL_DBLFRAME_RGT
                ;ora ControlBits
                ;sta ControlBits
                ;lda #ID_BTN_CANCEL
                ;sta ControlID
                ;jsr UpdateControl
                ;
                ldy #4
                lda #BIT_CTRL_DBLFRAME_LFT
                jsr SelCtrl_AddBits
                ;jsr SelectControl4
                ;lda #BIT_CTRL_DBLFRAME_LFT
                ;ora ControlBits
                ;sta ControlBits
                ;ldx #ID_BTN_OK
                ;stx ControlID
                ;jsr UpdateControl
                ;
                jmp ShowTheDialog

PrepareEditSL   lda #BIT_CTRL_UPPERCASE
                sta ControlBits
                jsr ClearImageStr
PrepareEditCommon
                lda #<Forbidden
                sta ControlIndex+EDITSL_FORBIDDEN
                lda #>Forbidden
                sta ControlIndex+EDITSL_FORBIDDEN+1
                ldx #<Str_DialogEdit
                ldy #>Str_DialogEdit
                jsr SetCtrlString
                lda #0
                ldx #16
                jmp SetEditSLInfo

; Shows rename dialog
; Requires:
; * A: 0 for disk and 1 for file
; * Str_FileName
ShowRenameDlg   pha
                jsr GetCurDiskError
                beq +
                pla
                rts
+               jsr DeactivateWnd
                ; Create the dialog
                ldx #<Wnd_Dlg_Rename
                ldy #>Wnd_Dlg_Rename
                jsr CreateWindowEx
                ; Put filename/diskname into label
                jsr SelectControl1
                jsr SetFileNameUC
                ; Prepare edit_sl control
                jsr SelectControl3
                jsr PrepareEditSL
                ;
                ldy #4
                lda #BIT_CTRL_DBLFRAME_RGT
                jsr SelCtrl_AddBits
                ;jsr SelectControl4
                ;lda #BIT_CTRL_DBLFRAME_RGT
                ;ora ControlBits
                ;sta ControlBits
                ;ldx #ID_BTN_CANCEL
                ;stx ControlID
                ;jsr UpdateControl 
                ;
                ldy #5
                lda #BIT_CTRL_DBLFRAME_LFT
                jsr SelCtrl_AddBits
                ;lda #5
                ;jsr SelectControl
                ;lda #BIT_CTRL_DBLFRAME_LFT
                ;ora ControlBits
                ;sta ControlBits
                ;ldx #ID_BTN_OK
                ;stx ControlID
                ;jsr UpdateControl
                ;
                pla ; 0 for disk and 1 for file
                beq +
                ; Rename file
                lda WindowBits
                and #($ff-BIT_WND_ISDISK)
                sta WindowBits
                jsr UpdateWindow
                ldx #<Str_Dlg_Ren_File
                ldy #>Str_Dlg_Ren_File
                jsr SetCurWndTitle
                jsr SelectControl0
                ldx #<Str_Mess_OldFile
                ldy #>Str_Mess_OldFile
                jsr SetCtrlString
                ;
                jsr SelectControl2
                ldx #<Str_Mess_NewFile
                ldy #>Str_Mess_NewFile
                jsr SetCtrlString
                jmp ShowTheDialog
+               ; Rename disk
                lda WindowBits
                ora #BIT_WND_ISDISK
                sta WindowBits
                ldx #<Str_Dlg_Ren_Disk
                ldy #>Str_Dlg_Ren_Disk
                jsr SetCurWndTitle
                jsr SelectControl0
                ldx #<Str_Mess_OldDisk
                ldy #>Str_Mess_OldDisk
                jsr SetCtrlString
                ;
                jsr SelectControl2
                ldx #<Str_Mess_NewDisk
                ldy #>Str_Mess_NewDisk
                jsr SetCtrlString
                ;
                jmp ShowTheDialog

ClockUpperLimits!byte $23,0,$59
ShowClockDialog jsr DeactivateWnd
                ldx #<Wnd_Dlg_Clock
                ldy #>Wnd_Dlg_Clock
                jsr CreateWindowEx
                ;
                ;jsr SelectControl0
                ;;lda #0
                ;;sta ControlIndex+CTRLSTRUCT_LOWERLIMIT
                ;lda #$23
                ;sta ControlIndex+CTRLSTRUCT_UPPERLIMIT
                ;lda Clock
                ;sta ControlIndex+CTRLSTRUCT_DIGIT_HI
                ;lda Clock+1
                ;sta ControlIndex+CTRLSTRUCT_DIGIT_LO
                ;lda #(BIT_CTRL_DBLFRAME_RGT + BIT_CTRL_DBLFRAME_LFT + BIT_CTRL_DBLFRAME_BTM + BIT_CTRL_DBLFRAME_TOP)
                ;;ora ControlBits
                ;sta ControlBits
                ;ldy #CL_WHITE
                ;jsr SetCtrlColor
                ;;
                ;jsr SelectControl1
                ;;lda #0
                ;;sta ControlIndex+CTRLSTRUCT_LOWERLIMIT
                ;lda #$59
                ;sta ControlIndex+CTRLSTRUCT_UPPERLIMIT
                ;lda Clock+2
                ;sta ControlIndex+CTRLSTRUCT_DIGIT_HI
                ;lda Clock+3
                ;sta ControlIndex+CTRLSTRUCT_DIGIT_LO
                ;lda #(BIT_CTRL_DBLFRAME_RGT + BIT_CTRL_DBLFRAME_LFT + BIT_CTRL_DBLFRAME_BTM + BIT_CTRL_DBLFRAME_TOP)
                ;;ora ControlBits
                ;sta ControlBits
                ;ldy #CL_WHITE
                ;jsr SetCtrlColor
                
                ldx #2
-               txa
                lsr
                jsr SelectControl   ; A=1 bei X=2, A=0 bei X=0

                lda ClockUpperLimits,x
                sta ControlIndex+UPDOWN_UPPERLIMIT

                lda Clock,x
                sta ControlIndex+UPDOWN_DIGIT_HI
                lda Clock+1,x
                sta ControlIndex+UPDOWN_DIGIT_LO

                lda #(BIT_CTRL_DBLFRAME_RGT + BIT_CTRL_DBLFRAME_LFT + BIT_CTRL_DBLFRAME_BTM + BIT_CTRL_DBLFRAME_TOP)
                sta ControlBits
                
                jsr UpdateControl

                dex
                dex
                bpl -
                
                ;
                ldy #2
                lda #(BIT_CTRL_DBLFRAME_LFT + BIT_CTRL_DBLFRAME_RGT + BIT_CTRL_DBLFRAME_TOP + BIT_CTRL_DBLFRAME_BTM)
                jsr SelCtrl_AddBits
                ;
                jmp ShowTheDialog

; Adds a multiline label at pos (1,1) to dialog
; with string at address (ZP_5F,ZP_60)
; and adjusts window geometry !!!!
AddMLLabelToDlg lda ZP_5F
                sta $fb
                lda ZP_60
                sta $fc
                jsr GetStringInfo
                iny
                iny
                sty WindowWidth
                lda #40
                sec
                sbc WindowWidth
                lsr
                sta WindowPosX
                txa; StringHeight
                clc
                adc #5
                sta WindowHeight
                lda #23
                sec
                sbc WindowHeight
                lsr
                sta WindowPosY
                jsr UpdateWindow
                ;
                ldx #<Ctrl_Dlg_Label
                ldy #>Ctrl_Dlg_Label
                jsr AddControl
                lda StringWidth
                sta ControlWidth
                lda StringHeight
                sta ControlHeight
                ldx ZP_5F
                ldy ZP_60
                jmp SetCtrlString

; Partition selection dialog.
ShowPartitionDlg
                jsr GetCurDiskError
                beq +
                rts
+               stx SDPartBrowser
                jsr SDPrepareLoad
                beq +
                jsr InstallIRQ
                jmp ShowDiskError
+               ldx SDPartBrowser
                lda IsDiskDrive,x
                bne SDPartListBegin
                lda SDPartSupport,x
                cmp #1
                beq SDPartListBegin
                jsr InstallIRQ
SDPartNoNew     ldx #<Str_Mess_NoNew
                ldy #>Str_Mess_NoNew
                jmp ShowMessage
SDPartListBegin ldx #1
                jsr SDPart_ROMCall
                lda error_code
                beq +
                jsr InstallIRQ
                jmp ShowDiskError
+               jsr InstallIRQ
                jsr DeactivateWnd
                ldx #<Wnd_Dlg_Partition
                ldy #>Wnd_Dlg_Partition
                jsr CreateWindowEx
                lda res
                bne +
                jmp RepaintGUI
+               lda #(BIT_CTRL_DBLFRAME_BTM + BIT_CTRL_DBLFRAME_RGT)
                ldy #1
                jsr SelCtrl_AddBits
                lda #(BIT_CTRL_DBLFRAME_BTM + BIT_CTRL_DBLFRAME_RGT + BIT_CTRL_DBLFRAME_LFT)
                ldy #2
                jsr SelCtrl_AddBits
                jsr SelectControl0
                ldy #CL_WHITE
                jsr SetCtrlColor
                lda SDPartHil
                sta ControlHilIndex
                lda #BIT_EX_CTRL_NOSCROLLBAR
                sta ControlBitsEx
                lda SDPartCount
                ldx #<SDPartList
                ldy #>SDPartList
                jsr SetCtrlStringList
                jmp ShowTheDialog
