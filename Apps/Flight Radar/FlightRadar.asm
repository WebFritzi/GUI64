; FlightRadar - flights around a place (GUI64, MAC and WIN design)
;
; Choose "Name" or "Coordinates", enter a place name or coordinates
; ("51.08,6.32" or "51.08 6.32") and press RETURN (or click "Search").
; A name is looked up with the Open-Meteo geocoding API. Then the app
; loads the aircraft that are in the air around the place (Flightradar24
; feed) and lists them sorted by distance in a table (a GUI64 list box
; with a header of its own):
; flight number, manufacturer and type of the aircraft (ICAO type
; designator), altitude in feet, distance in km, direction (N, NE, E,
; SE, S, SW, W, NW) as seen from the place, airports of origin and
; destination (IATA codes, if known), callsign and registration.
; The table is wider and longer than the window: CRSR left/right
; scrolls the columns (the flight number stays), CRSR up/down the lines.
; A cache holds 24 flights. Overlapping cache windows keep vertical
; scrolling continuous when the feed is loaded again at a cache edge.
; The radius (25, 50 or 100 km) is chosen in the menu.
; Search, RETURN and Refresh load data on request; there is no timer.
;
; Network: Ultimate 64 / Ultimate II+ / C64U ("Command Interface" must
; be enabled in the Ultimate settings) or a WiC64 on the user port. The
; app finds out by itself which one is there (both: the Ultimate).
; With the Ultimate it talks plain HTTP over the TCP socket commands of
; the Ultimate Command Interface (network target), the WiC64 gets the
; URL (command HTTP GET of its legacy protocol, which every firmware
; understands).
;
; The app only uses the GUI64 API (gui64.inc.asm), the Ultimate Command
; Interface registers ($df1c-$df1f) and the user port ($dd00-$dd03,
; $dd0d).

!source "../gui64.inc.asm"

!zone Constants
WT_FLIGHTRADAR   = 58 ; app window types start at 50
ID_MENU_RADAR    = 10 ; menu IDs start at 10
ID_MENU_HELP     = 11

; Control indices (see Wnd_FlightRadar)
CTRL_EDIT        = 2
CTRL_BUTTON      = 3
CTRL_MODE_NAME   = 7                ; radio buttons (one each, side by
CTRL_MODE_COORDS = 8                ; side; HilIndex 0: selected)
CTRL_HEADER      = 5
CTRL_LIST        = 6                ; list box: lines of the table
CT_FR_HEADER     = 50               ; app control types start at 50

GUI_BLACK_WIN    = $0b              ; all-zero glyph in GUI64's WIN font
GUI_BLACK_MAC    = $6a              ; all-zero glyph in GUI64's MAC font
APP_CHAR0        = $e0              ; first app char (APP_CHARSET)
NUM_APP_CHARS    = 16

MODE_NAME        = 0                ; radio button index
MODE_COORDS      = 1

PLACE_LEN        = 19               ; max. length of the place name input
TEXT_LEN         = 34               ; status line
LINE_LEN         = 34               ; shown width of the flight table
WIDE_LEN         = 60               ; its whole width
FIX_W            = 8                ; first column: is not scrolled
SCROLL_STOPS     = 5                ; horizontal scroll positions
NAME_MAX         = 22               ; place name of the geocoding API
NAME_SHOWN       = 13               ; place name shown in the status line
NUM_MAX          = 10               ; latitude/longitude digits
MAX_FLIGHTS      = 24               ; compact cached flight records
ROWS             = 10               ; shown lines (WIN)
MAX_ROWS         = 11               ; MAC: one more (see Init)
MIN_WINDOW_STEP  = MAX_FLIGHTS - MAX_ROWS + 1
MAX_WINDOWS      = (255 - MAX_FLIGHTS + MIN_WINDOW_STEP - 1) / MIN_WINDOW_STEP + 2
LIST_Y           = 7                ; line of the list box

READ_TRIES       = 1500             ; socket read retries (~10 ms each)

KEY_RETURN       = $fc

; Fields of an aircraft in the feed:
; "id":["hex",lat,lon,track,altitude,speed,"squawk","radar","type",
;       "registration",time,"from","to","flight",on ground,vertical
;       speed,"callsign",0,"airline"]
FIELD_LAST       = 16               ; last field that is used
; Offsets of the used fields in Rec (each one null terminated)
REC_LAT          = 0                ; field 1
REC_LON          = 11               ; field 2
REC_ALT          = 22               ; field 4
REC_TYPE         = 28               ; field 8
REC_REG          = 33               ; field 9
REC_FROM         = 41               ; field 11
REC_TO           = 45               ; field 12
REC_FLIGHT       = 49               ; field 13
REC_CALL         = 57               ; field 16
REC_SIZE         = 65
CACHE_DIR        = 35               ; packed text bytes, then direction
CACHE_SIZE       = CACHE_DIR + 1

; Ultimate Command Interface
UCI_CONTROL      = $df1c            ; write
UCI_STATUS       = $df1c            ; read
UCI_CMD_DATA     = $df1d            ; write
UCI_IDENT        = $df1d            ; read ($c9)
UCI_RESP_DATA    = $df1e
UCI_STATUS_DATA  = $df1f
UCI_ID           = $c9
UCI_PUSH_CMD     = %00000001
UCI_DATA_ACC     = %00000010
UCI_ABORT        = %00000100
UCI_STATE        = %00110000        ; 00 idle, 01 busy, 10/11 data
UCI_STATE_BUSY   = %00010000
UCI_STAT_AV      = %01000000
UCI_TARGET_NET   = 3
NET_TCP_CONNECT  = $07
NET_SOCKET_CLOSE = $09
NET_SOCKET_READ  = $10
NET_SOCKET_WRITE = $11
READ_CHUNK       = 256

; WiC64 (user port)
WIC_DATA         = $dd01            ; port B: data
WIC_DDR          = $dd03
WIC_CTRL         = $dd00            ; PA2: high = C64 sends, low = receives
WIC_CTRL_DDR     = $dd02
WIC_PA2          = %00000100
WIC_ICR          = $dd0d            ; FLAG2: handshake of the WiC64
WIC_FLAG2        = %00010000
WIC_HTTP_GET     = $01
WIC_WAIT_SEND    = 2                ; timeouts in units of about 1.1 s:
WIC_WAIT_RECV    = 16               ; no WiC64 there / answer of the server

*=$b000
                jmp Init                        ; (at the end: used only once)

!zone Focus
; Keyboard input goes to the place input
FocusEdit       lda #CTRL_EDIT
                sta WindowFocCtrl
                jmp GUI_UpdateWindow

!zone WndProc
; Window Proc (event handler for window)
FR_WndProc      lda wndParam0                   ; route keys before GUI64's
                cmp #EC_KEYPRESS                ; default control processing
                bne +
                lda wndParam1
                bne +                           ; normal mode only
                php                             ; the IRQ can change the live
                sei                             ; key while controls are painted
                lda actkey
                sta EventKey
                lda key_shifted
                sta EventShift
                plp
                lda EventKey
                cmp #KEYCODE_CRSR_LR
                beq .crsr
                cmp #KEYCODE_CRSR_UD
                beq .crsr
                cmp #$fd                        ; backspace is an edit key
                beq .edit
                cmp #$f0                        ; other special keys, including
                bcs .crsr                       ; RETURN and no key: never insert
.edit           jsr FocusEdit
                lda #CTRL_EDIT
                !byte $2c                       ; (skip the next instruction)
.crsr           lda #CTRL_LIST
                jsr GUI_SelectControl
+               jsr GUI_StdWndProc              ; MUST always be called
                lda wndParam1                   ; ProgramMode
                bmi .leave                      ; leave in dialog mode
                beq .normal                     ; normal mode
                ; menu mode
                lda wndParam0                   ; event code
                cmp #EC_LBTNPRESS               ;
                bne .leave                      ;
                jsr GUI_IsInCurMenu             ; mouse in current menu?
                bcc .leave                      ;
                jsr GUI_GetCurMenuID            ;
                cmp #ID_MENU_RADAR              ;
                bne +                           ;
                jmp RadarMenuClicked            ;
+               jmp HelpMenuClicked             ;
.normal         lda wndParam0                   ; event code
                cmp #EC_KEYPRESS                ;
                bne +                           ;
                lda EventKey                    ; RETURN: fetch
                cmp #KEY_RETURN                 ; (other keys go to the
                bne ++                          ; place input)
                jmp DoFetch                     ;
++              jmp ScrollKey                   ; cursor keys: scroll
+               cmp #EC_LBTNPRESS               ; radio button clicked?
                bne +
                lda ControlIndex                ; (the clicked control must
                pha                             ; stay selected: GUI64 needs
                jsr SyncMode                    ; it for the release of a
                pla                             ; button and for the menu)
                jmp GUI_SelectControl
+               cmp #EC_LBTNRELEASE             ; left mouse button released?
                bne .leave
                jsr GUI_IsInCurControl          ; mouse in a control?
                bcc .focus
                lda ControlIndex
                cmp #CTRL_BUTTON                ; the button?
                bne +
                jmp DoFetch
.focus          jmp FocusEdit                   ; keys go to the input again
.leave          rts

; Two radio buttons side by side: GUI64 selects a clicked one (HilIndex
; 0), so if the one of the other mode got selected, switch the mode and
; deselect the one of the old mode
SyncMode        lda Mode
                eor #1
                clc
                adc #CTRL_MODE_NAME
                jsr GUI_SelectControl           ; the other mode's button
                lda ControlHilIndex
                bne .leave                      ; not clicked
                lda Mode                        ; deselect the old one
                clc
                adc #CTRL_MODE_NAME
                jsr GUI_SelectControl
                lda #1
                sta ControlHilIndex
                jsr GUI_UpdateControl
                lda Mode
                eor #1
                sta Mode
                ldx #<Msg_HintName
                ldy #>Msg_HintName
                lda Mode
                beq +
                ldx #<Msg_HintCoords
                ldy #>Msg_HintCoords
+               jmp ShowStatusFocus

; Cursor keys (A: latched key): left/right scrolls the columns;
; up/down moves the highlight, scrolling only at a visible edge.
ScrollKey       cmp #KEYCODE_CRSR_LR
                bne .upDown
                lda EventShift
                bne .left
                lda HScroll                     ; right
                cmp #SCROLL_STOPS-1
                bcs .rts
                inc HScroll
                jmp .show
.left           lda HScroll
                beq .rts
                dec HScroll
                jmp .show
.rts            rts
.upDown         cmp #KEYCODE_CRSR_UD
                bne .rts
                lda #CTRL_LIST
                jsr GUI_SelectControl
                jsr VisibleCount
                sta NavVisible
                beq .rts                        ; no flights to select
                lda ControlHilIndex
                cmp NavVisible
                bcc .selected
                lda #0                          ; no valid highlight yet
                jmp .select
.selected       lda EventShift
                bne .up
                lda ControlHilIndex
                clc
                adc #1
                cmp NavVisible
                bcs .downEdge
.select         sta ControlHilIndex
                jsr GUI_UpdateControl
                jmp ShowCount                   ; the row text has not changed
.downEdge       lda TopRow                      ; bottom: more buffered lines?
                clc
                adc Rows
                cmp Count
                bcs +
                inc TopRow
                jmp .show
+               lda Base                        ; more flights than the
                clc                             ; pages up to here?
                adc Count
                bcs .noPage
                cmp Total
                bcs .noPage
                inc Page                        ; overlapping window: keep the
                                                ; highlight at the bottom
                lda #0
                jmp .load
.noPage         rts
.up             lda ControlHilIndex
                beq .upEdge
                sec
                sbc #1
                jmp .select
.upEdge         lda TopRow
                beq +
                dec TopRow
                jmp .show
+               lda Page
                beq .noPage
                dec Page                        ; previous overlapping window
                lda #$ff                        ; (BuildList corrects it)
.load           sta TopRow
                jsr Refresh
                jmp FocusEdit
.show           jsr BuildList
                jmp ShowCount

ResetPage       lda #0
                sta Page
                sta Base
                sta TopRow
                lda #CTRL_LIST
                jsr GUI_SelectControl
                lda #0                          ; a new search starts at row 0
                sta ControlHilIndex
                jmp GUI_UpdateControl

; X is ControlType
CtrlAction      rts                             ; (events: see window proc)

; Paints the table header: inverted, i.e. chars of its own in the
; window color (GUI64's chars are always dark on the cell color)
; X is ControlType, FDFE points to the position of the control in the
; paint buffer, 0203 to the one in the color buffer
PaintCtrls      cpx #CT_FR_HEADER
                bne ++
                jsr GUI_GetCSTMWindowColor
                sta PaintClr
                ldy #LINE_LEN+1                 ; includes both black edge chars
-               lda HeaderPaintBuf,y
                sta (ZP_FD),y
                lda PaintClr
                sta ($02),y
                dey
                bpl -
++              rts

; Invoked when an item in the radar menu was clicked
RadarMenuClicked
                lda CurMenuItem                 ; 0: Refresh
                bne +
                jmp DoFetch
+               cmp #4
                bne +
                jsr GUI_KillCurWindow           ; 4: Quit
                jmp GUI_Repaint
+               sec                             ; 1-3: radius
                sbc #1
                sta RangeIdx
                jsr ResetPage
                lda HaveCoords
                bne +
                jmp DoFetch
+               jsr Refresh
                jmp FocusEdit

HelpMenuClicked lda CurMenuItem
                bne +
                ldx #<Str_Mess_Help             ; 0: Help
                ldy #>Str_Mess_Help
                jmp GUI_ShowMessage
+               ldx #<Str_Mess_About            ; 1: About
                ldy #>Str_Mess_About
                jmp GUI_ShowMessage

!zone DoFetch
; Looks up the entered place and loads its flights
DoFetch         jsr ReadInput
                lda InputLen
                bne +
                ldx #<Msg_EnterPlace
                ldy #>Msg_EnterPlace
                jmp ShowStatusFocus
+               lda #CTRL_MODE_NAME             ; mode as shown by the radio
                jsr GUI_SelectControl           ; buttons
                lda ControlHilIndex             ; 0: "Name" selected
                beq +
                lda #MODE_COORDS
+               sta Mode
                beq .byName
                jsr ParseCoords                 ; coordinates: no lookup
                bcs .found
.badCoords      ldx #<Msg_BadCoords
                ldy #>Msg_BadCoords
                jmp ShowStatusFocus
.byName         ldx #<Msg_Search
                ldy #>Msg_Search
                jsr ShowStatus
                ; 1st query: "ae", "oe", "ue" replaced by umlauts
                lda #0
                sta GeoFound
                lda #1
                jsr GeoQuery
                bcs .netError
                lda DidSubst                    ; nothing replaced: done
                beq .geoDone
                lda GeoFound                    ; found the place as typed
                beq +                           ; (except for the umlauts)?
                jsr NameMatches
                bcs .geoDone
+               ; 2nd query: as typed (e.g. "Soest")
                lda #0
                jsr GeoQuery
                bcs .netError
.geoDone        lda GeoFound
                bne .found
                ldx #<Msg_NotFound
                ldy #>Msg_NotFound
                jmp ShowStatusFocus
.found          jsr CalcBounds                  ; (C=0: not on earth)
                bcc .badCoords
                jsr ResetPage                   ; new place: first lines
                lda #1
                sta HaveCoords
                jsr Refresh
                jmp FocusEdit
.netError       ldx #<Msg_NetError
                ldy #>Msg_NetError
                jmp ShowStatusFocus

; Loads the flights around the found place
Refresh         ldx #<Msg_Load
                ldy #>Msg_Load
                jsr ShowStatus
                jsr CalcBounds                  ; (the radius may have changed)
                jsr BuildFlightReq
                lda #0                          ; the answer is parsed while
                sta PState                      ; it is received (see Feed)
                sta Count
                sta Total
                sta Base                        ; count the actual flights before
                                                ; this window in the new reply
                sta TieCnt
                lda #1
                sta RxMode
                ldx #<Host_Flights
                ldy #>Host_Flights
                jsr HttpGet
                lda #0
                sta RxMode
                bcc +
                ldx #<Msg_NetError
                ldy #>Msg_NetError
                bne .fail
+               lda PState                      ; no JSON received?
                bne +
                ldx #<Msg_NoData
                ldy #>Msg_NoData
.fail           txa
                pha
                tya
                pha
                jsr BuildList
                pla
                tay
                pla
                tax
                jmp ShowStatus
+               lda Total                       ; cap the representable range
                sec                             ; when Total saturates at 255
                sbc Base
                cmp Count
                bcs +
                sta Count
+               lda Count
                bne +
                lda Page                        ; old boundary no longer has
                beq +                           ; flights: recover from the top
                jsr ResetPage
                jmp Refresh
+               jsr BuildList
                ; Next cache window starts WindowStep flights later, leaving
                ; Rows-1 flights in common for a one-line scroll at the edge.
                ldx Count
                beq ShowCount
                cpx WindowStep
                bcc +
                ldx WindowStep
+
                ldy Page
                lda DistTab-1,x
                sta PgKm+1,y
                cmp PgKm,y
                bne +
                lda PgSkip,y
                !byte $2c                       ; (skip the next instruction)
+               lda #0
                sta PgSkip+1,y
-               lda DistTab-1,x
                cmp PgKm+1,y
                bne ShowCount
                lda PgSkip+1,y
                clc
                adc #1
                sta PgSkip+1,y
                dex
                bne -
                ; fall through
; Status line: "New York: 17-26/72, 50 km" (shown flights/all of them)
ShowCount       ldx #<StatusText
                ldy #>StatusText
                jsr OutInit
                ldx #0
-               cpx PlaceNameLen
                beq +
                cpx #NAME_SHOWN
                beq +
                lda PlaceName,x
                jsr Asc2Pet
                jsr OutCharX
                inx
                bne -
+               lda #":"
                jsr OutChar
                lda #" "
                jsr OutChar
                lda Count                       ; first shown one
                beq +
                lda Base
                sec
                adc TopRow
+               sta First
                jsr OutDec8
                lda #"-"
                jsr OutChar
                jsr VisibleCount                ; last shown one
                beq +
                sec
                sbc #1
+
                clc
                adc First
                jsr OutDec8
                lda #"/"
                jsr OutChar
                lda Total
                jsr OutDec8
                lda #","
                jsr OutChar
                lda #" "
                jsr OutChar
                ldx RangeIdx
                lda RangeKm,x
                jsr OutDec8
                ldx #<Txt_Km
                ldy #>Txt_Km
                jsr OutStr
                lda #TEXT_LEN
                jsr OutPad
                jmp GUI_RepaintCurWindow

; Shows the message at X/Y in the status line (and paints the window)
ShowStatus      stx .msg
                sty .msg+1
                ldx #<StatusText
                ldy #>StatusText
                jsr OutInit
                ldx .msg
                ldy .msg+1
                jsr OutStr
                lda #TEXT_LEN
                jsr OutPad
                jmp GUI_RepaintCurWindow
.msg            !word 0

ShowStatusFocus jsr ShowStatus
                jmp FocusEdit

; Copies the fixed and horizontally scrolled column titles.
; This also runs before the window exists, for its first paint.
BuildHeader     ldx HScroll
                lda ScrollTab,x
                sta ScrollOfs
                ldy #FIX_W-1                    ; header
-               lda HdrCodes,y
                sta HeaderBuf,y
                dey
                bpl -
                clc
                lda ScrollOfs
                adc #FIX_W
                tax
                ldy #FIX_W
-               lda HdrCodes,x
                sta HeaderBuf,y
                inx
                iny
                cpy #LINE_LEN
                bne -
                rts

; Restores only display fields; coordinates are not needed for painting.
; X is the sorted index. The row destination in FDFE is preserved.
RestoreFlight   lda DistTab,x
                sta Km
                ldy Order,x
                lda CacheLo,y
                sta ZP_FB
                lda CacheHi,y
                sta ZP_FC
                lda #0
                ldy #REC_SIZE - REC_ALT - 1
-               sta Rec+REC_ALT,y               ; field terminators and padding
                dey
                bpl -
                ldy #CACHE_DIR-1
-               ldx CacheOfs,y
                lda (ZP_FB),y
                sta Rec,x
                dey
                bpl -
                ldy #CACHE_DIR
                lda (ZP_FB),y
                sta Dir
                jmp FormatLine

; Number of valid flight rows currently visible.
VisibleCount    lda Count
                sec
                sbc TopRow
                cmp Rows
                bcc +
                lda Rows
+               ora #0                          ; Z reflects the returned count
                rts

; Copies the shown part of the table to the header and the list labels
; (flights sorted by distance): the first column and LINE_LEN - FIX_W
; chars from the horizontal scroll position on, Rows lines from TopRow on
BuildList       sec                             ; scrolled too far down for
                lda Count                       ; the flights of now?
                sbc Rows
                bcs +
                lda #0
+               cmp TopRow
                bcs +
                sta TopRow
+               jsr BuildHeader
                ldx #0
.row            stx Idx
                lda RowLo,x
                sta ZP_FD
                lda RowHi,x
                sta ZP_FE
                txa
                clc
                adc TopRow
                cmp Count
                bcs .blank
                tax
                jsr RestoreFlight               ; format this compact record
                lda #<LineBuf
                sta ZP_FB
                lda #>LineBuf
                sta ZP_FC
                ldy #FIX_W-1                    ; first column
-               lda (ZP_FB),y
                sta (ZP_FD),y
                dey
                bpl -
                clc                             ; the scrolled ones
                lda ZP_FB
                adc ScrollOfs
                sta ZP_FB
                bcc +
                inc ZP_FC
+               ldy #LINE_LEN-1
-               lda (ZP_FB),y
                sta (ZP_FD),y
                dey
                cpy #FIX_W-1
                bne -
                beq .next
.blank          ldy #LINE_LEN-1
                lda #" "
-               sta (ZP_FD),y
                dey
                bpl -
.next           ldx Idx
                inx
                cpx Rows
                bne .row
                lda #CTRL_LIST                  ; keep the highlight on a
                jsr GUI_SelectControl           ; valid flight after a refresh
                jsr VisibleCount
                sta NavVisible
                beq .noFlights
                lda ControlHilIndex
                cmp #$ff
                beq .firstRow
                cmp NavVisible
                bcc .applySelection
                lda NavVisible
                sec
                sbc #1
                bcs .applySelection
.firstRow       lda #0
                beq .applySelection
.noFlights      lda #$ff
.applySelection sta ControlHilIndex
                jmp GUI_UpdateControl

!zone Input
; Input length without trailing spaces in InputLen,
; the input as lower case ASCII in TypedLow
ReadInput       ldx #PLACE_LEN
-               lda EditBuf-1,x
                cmp #" "
                bne +
                dex
                bne -
+               stx InputLen
                lda #0                          ; end marker (ParseCoords)
                sta TypedLow,x
                dex
                bmi .done
-               lda EditBuf,x
                jsr Pet2AscLow
                sta TypedLow,x
                dex
                bpl -
.done           rts

; C=1 if the found name (umlauts as "ae", "oe", "ue", "ss") is the input
NameMatches     lda GeoNameLen
                cmp InputLen
                bne .no
                tax
-               dex
                bmi .yes
                lda GeoCmp,x
                cmp TypedLow,x
                beq -
.no             clc
                rts
.yes            sec
                rts

; Coordinates input "lat,lon" (separated by ",", ";" or spaces): takes
; them as place (the input as name, no country). C=1: ok
ParseCoords     lda #<TypedLow
                sta ZP_FB
                lda #>TypedLow
                sta ZP_FC
                jsr SkipSep
                ldx #<GeoLat
                ldy #>GeoLat
                jsr CopyNumber
                stx GeoLatLen
                txa
                beq .bad
                jsr PeekCh                      ; a separator must follow
                jsr IsSep
                bne .bad
                jsr SkipSep
                ldx #<GeoLon
                ldy #>GeoLon
                jsr CopyNumber
                stx GeoLonLen
                txa
                beq .bad
                jsr SkipSep
                jsr PeekCh                      ; nothing else may follow
                bne .bad
                ldx InputLen                    ; name: the input as typed
-               dex
                bmi +
                lda TypedLow,x
                sta GeoName,x
                jmp -
+               lda InputLen
                sta GeoNameLen
                jsr CommitPlace
                sec
                rts
.bad            clc
                rts

; Skips separators in the received data / input at ZP_FB/FC
SkipSep         jsr PeekCh
                jsr IsSep
                bne +
                jsr IncFB
                jmp SkipSep
+               rts

; Z=1 if A is a separator
IsSep           cmp #' '
                beq +
                cmp #','
                beq +
                cmp #';'
+               rts

!zone Geocoding
; Asks the geocoding API for the input. A=1: replace "ae", "oe", "ue"
; by umlauts (DidSubst=1 if something was replaced).
; C=1: network error. Found place (GeoFound=1) in Place*.
GeoQuery        sta Subst
                lda #0
                sta DidSubst
                ldx #<ReqBuf
                ldy #>ReqBuf
                jsr OutInit
                ldx #<Req_Geo1
                ldy #>Req_Geo1
                jsr OutStr
                lda #0
                sta UrlIdx
.char           ldx UrlIdx
                cpx InputLen
                bcs .end
                lda TypedLow,x
                inc UrlIdx
                ldy Subst                       ; umlaut?
                beq .plain
                ldy TypedLow+1,x
                cpy #'e'
                bne .plain
                inx
                cpx InputLen
                bcs .plain
                ldy #2
-               cmp UmlBase,y
                beq .umlaut
                dey
                bpl -
.plain          cmp #'a'                        ; a-z, 0-9, "-", "." as is
                bcc +
                cmp #'z'+1
                bcc .out
+               cmp #'0'
                bcc +
                cmp #'9'+1
                bcc .out
+               cmp #'-'
                beq .out
                cmp #'.'
                beq .out
                jsr OutHex                      ; everything else as %xx
                jmp .char
.out            jsr OutChar
                jmp .char
.umlaut         inc UrlIdx                      ; skip the "e"
                lda #1
                sta DidSubst
                lda #$c3                        ; UTF-8: $c3 $a4/$b6/$bc
                jsr OutHex
                lda UmlUtf,y
                jsr OutHex
                jmp .char
.end            ldx #<Req_Geo2
                ldy #>Req_Geo2
                jsr OutStr
                ldx #<Host_Geo
                ldy #>Host_Geo
                jsr HttpGet
                bcs .rts
                jsr ParseGeo
                bcc +
                jsr CommitPlace
+               clc
.rts            rts

; Writes A as "%xx"
OutHex          pha
                lda #'%'
                jsr OutChar
                pla
                pha
                lsr
                lsr
                lsr
                lsr
                tax
                lda HexDigits,x
                jsr OutChar
                pla
                and #$0f
                tax
                lda HexDigits,x
                jmp OutChar

; Takes the parsed place (GeoName, GeoLat, GeoLon)
CommitPlace     lda #1
                sta GeoFound
                ldx #NAME_MAX-1
-               lda GeoName,x
                sta PlaceName,x
                dex
                bpl -
                lda GeoNameLen
                sta PlaceNameLen
                ldx #NUM_MAX-1
-               lda GeoLat,x
                sta PlaceLat,x
                lda GeoLon,x
                sta PlaceLon,x
                dex
                bpl -
                lda GeoLatLen
                sta PlaceLatLen
                lda GeoLonLen
                sta PlaceLonLen
                rts

!zone ParseGeo
; Parses the JSON answer of the geocoding API. C=1: found
ParseGeo        ldx #<Pat_Lat
                ldy #>Pat_Lat
                jsr FindFromStart
                bcs +
                rts                             ; no results (C=0)
+               ldx #<GeoLat
                ldy #>GeoLat
                jsr CopyNumber
                stx GeoLatLen
                ldx #<Pat_Lon
                ldy #>Pat_Lon
                jsr FindFromStart
                bcc .rts
                ldx #<GeoLon
                ldy #>GeoLon
                jsr CopyNumber
                stx GeoLonLen
                lda #0
                sta GeoNameLen
                ldx #<Pat_Name
                ldy #>Pat_Name
                jsr FindFromStart
                bcc .ok
.name           jsr NextCh                      ; copy up to the closing quote
                beq .ok
                cmp #$22                        ; closing JSON quote
                beq .ok
                cmp #$c3                        ; UTF-8 umlaut?
                bne .plain
                jsr NextCh
                ldx #6
-               cmp UmlCode,x
                beq .umlaut
                dex
                bpl -
                bmi .name                       ; other chars are left out
.umlaut         stx UmlIdx
                lda UmlText1,x
                jsr NameChar
                ldx UmlIdx
                lda UmlText2,x
                jsr NameChar
                jmp .name
.plain          cmp #$80                        ; other non-ASCII bytes
                bcs .name                       ; are left out
                jsr NameChar
                jmp .name
.ok             sec
.rts            rts

; Appends A to GeoName and lower case A to GeoCmp
NameChar        ldx GeoNameLen
                cpx #NAME_MAX
                bcs +
                sta GeoName,x
                jsr LowerAsc
                sta GeoCmp,x
                inc GeoNameLen
+               rts

; Copies a number (digits, "-", ".") to the buffer at X/Y, length in X
CopyNumber      stx .dst+1
                sty .dst+2
                ldx #0
-               jsr PeekCh
                cmp #'-'
                beq +
                cmp #'.'
                beq +
                cmp #'0'
                bcc .done
                cmp #'9'+1
                bcs .done
+               cpx #NUM_MAX
                bcs .done
.dst            sta $ffff,x
                inx
                jsr IncFB
                jmp -
.done           rts

!zone Bounds
; Place (PlaceLat, PlaceLon) to 1/100 degrees (CLat, CLon), the cosine
; of its latitude and the size of the area that is asked for.
; C=1: ok, C=0: no valid coordinates
CalcBounds      ldx PlaceLatLen
                lda #0
                sta NumBuf,x
-               dex
                bmi +
                lda PlaceLat,x
                sta NumBuf,x
                jmp -
+               jsr ParseDeg
                bcs +
.bad1           clc
                rts
+               lda Deg
                sta CLat
                lda Deg+1
                sta CLat+1
                jsr AbsDeg
                lda Deg                         ; at most 90 degrees
                cmp #<9001
                lda Deg+1
                sbc #>9001
                bcs .bad1
                lda Deg                         ; cosine of the latitude
                sta DivLo                       ; (* 256)
                lda Deg+1
                sta DivHi
                lda #100
                jsr Div16
                ldx DivLo
                lda CosTab,x
                sta Cos
                ;
                ldx PlaceLonLen
                lda #0
                sta NumBuf,x
-               dex
                bmi +
                lda PlaceLon,x
                sta NumBuf,x
                jmp -
+               jsr ParseDeg
                bcc .bad
                lda Deg
                sta CLon
                lda Deg+1
                sta CLon+1
                jsr AbsDeg
                lda Deg                         ; at most 180 degrees
                cmp #<18001
                lda Deg+1
                sbc #>18001
                bcs .bad
                ; Half height of the area in 1/100 degrees of latitude,
                ; half width in 1/100 degrees of longitude (/ cosine)
                ldx RangeIdx
                lda LatHalfTab,x
                sta LatHalf
                sta DivHi
                lda #0
                sta DivLo
                lda Cos
                jsr Div16
                lda DivLo
                sta LonHalf
                lda DivHi
                sta LonHalf+1
                sec
                rts
.bad            clc
                rts

; Parses the null terminated number in NumBuf ("-12.3456") to signed
; 1/100 degrees in Deg. C=1: ok, C=0: more than 180 degrees
ParseDeg        ldx #0
                stx Deg
                stx Deg+1
                stx Neg
                lda NumBuf
                cmp #'-'
                bne .int
                inc Neg
                inx
.int            lda NumBuf,x                    ; integer part
                sec
                sbc #'0'
                cmp #10
                bcs .intEnd
                sta DegDigit
                jsr DegAddDigit
                lda Deg+1
                bne .over
                lda Deg
                cmp #181
                bcs .over
                inx
                bne .int
.intEnd         lda NumBuf,x
                cmp #'.'
                bne +
                inx
+               ldy #2                          ; two decimals (missing
.frac           lda NumBuf,x                    ; ones are 0)
                sec
                sbc #'0'
                cmp #10
                bcc +
                lda #0
                beq ++
+               inx
++              sta DegDigit
                jsr DegAddDigit
                dey
                bne .frac
                lda NumBuf,x                    ; third decimal: round
                cmp #'5'
                bcc +
                cmp #'9'+1
                bcs +
                inc Deg
                bne +
                inc Deg+1
+               lda Neg
                beq +
                jsr NegDeg
+               sec
                rts
.over            clc
                rts

; Deg = Deg * 10 + DegDigit (X, Y are preserved)
DegAddDigit     lda Deg+1
                sta DegTmp+1
                lda Deg
                sta DegTmp
                asl Deg                         ; * 2
                rol Deg+1
                asl Deg                         ; * 4
                rol Deg+1
                clc                             ; * 5
                lda Deg
                adc DegTmp
                sta Deg
                lda Deg+1
                adc DegTmp+1
                sta Deg+1
                asl Deg                         ; * 10
                rol Deg+1
                clc
                lda Deg
                adc DegDigit
                sta Deg
                bcc +
                inc Deg+1
+               rts

; Deg = |Deg|, A=1 (Z=0) if it was negative, otherwise A=0 (Z=1)
AbsDeg          lda Deg+1
                bpl +
                jsr NegDeg
                lda #1
                rts
+               lda #0
                rts

NegDeg          sec
                lda #0
                sbc Deg
                sta Deg
                lda #0
                sbc Deg+1
                sta Deg+1
                rts

; Builds the HTTP request for the flights in the area around the place
; ("bounds=" north, south, west, east)
BuildFlightReq  ldx #<ReqBuf
                ldy #>ReqBuf
                jsr OutInit
                ldx #<Req_Fl1
                ldy #>Req_Fl1
                jsr OutStr
                clc                             ; north
                lda CLat
                adc LatHalf
                sta Deg
                lda CLat+1
                adc #0
                sta Deg+1
                jsr OutDeg
                lda #','
                jsr OutChar
                sec                             ; south
                lda CLat
                sbc LatHalf
                sta Deg
                lda CLat+1
                sbc #0
                sta Deg+1
                jsr OutDeg
                lda #','
                jsr OutChar
                sec                             ; west
                lda CLon
                sbc LonHalf
                sta Deg
                lda CLon+1
                sbc LonHalf+1
                sta Deg+1
                jsr OutDeg
                lda #','
                jsr OutChar
                clc                             ; east
                lda CLon
                adc LonHalf
                sta Deg
                lda CLon+1
                adc LonHalf+1
                sta Deg+1
                jsr OutDeg
                ldx #<Req_Fl2
                ldy #>Req_Fl2
                jmp OutStr

; Writes Deg (1/100 degrees) as "-12.34"
OutDeg          jsr AbsDeg
                beq +
                lda #'-'
                jsr OutChar
+               lda Deg
                sta DivLo
                lda Deg+1
                sta DivHi
                lda #100
                jsr Div16
                pha                             ; decimals
                jsr OutDec16
                lda #'.'
                jsr OutChar
                pla
                sta DivLo
                lda #0
                sta DivHi
                lda #10
                jsr Div16
                pha
                lda DivLo
                ora #'0'
                jsr OutChar
                pla
                ora #'0'
                jmp OutChar

!zone Feed
; Parser of the flight feed: gets the received data byte by byte (in A)
; while it is received, as it is too long for a buffer. Collects the
; used fields of each aircraft in Rec.
; Must not change ZP_FB-ZP_FE (HttpGet).
Feed            ldx PState
                bne +
                cmp #'{'                        ; 0: HTTP header, wait for
                bne .rts                        ; the start of the JSON
                inc PState
.rts            rts
+               dex
                bne .inRec
                cmp #'['                        ; 1: wait for an aircraft
                bne .rts
                ldx #REC_SIZE-1
                lda #0
-               sta Rec,x
                dex
                bpl -
                sta Field
                sta FieldLen
                sta InQuote
                inc PState
                rts
.inRec          cmp #$22                        ; 2: in an aircraft (quote)
                bne +
                lda InQuote
                eor #1
                sta InQuote
                rts
+               ldx InQuote
                bne .store
                cmp #','                        ; next field
                bne +
                lda #0
                sta FieldLen
                inc Field
                bne .rts
                dec Field
                rts
+               cmp #']'                        ; end of the aircraft
                bne .store
                dec PState
                jmp EndRecord
.store          cmp #'!'                        ; no spaces
                bcc .rts
                sta FeedCh
                ldx Field
                cpx #FIELD_LAST+1
                bcs .rts
                lda FieldLen
                cmp FieldMax,x
                bcs .rts
                adc FieldOfs,x                  ; (C=0)
                tax
                lda FeedCh
                sta Rec,x
                inc FieldLen
                rts

; An aircraft is complete: if it is within the radius, it is counted
; and gets into the list of the nearest ones
EndRecord       lda Field
                cmp #FIELD_LAST
                bcc .skip
                ldx #REC_LAT                    ; distance to the north in
                jsr RecToNum                    ; 1/100 degrees of latitude
                jsr ParseDeg                    ; (1.11 km)
                bcc .skip
                sec
                lda Deg
                sbc CLat
                sta Deg
                lda Deg+1
                sbc CLat+1
                sta Deg+1
                jsr AbsDeg
                sta SignY                       ; 1: south
                lda Deg+1
                bne .skip
                lda Deg
                bmi .skip
                sta Ay
                ldx #REC_LON                    ; distance to the east in the
                jsr RecToNum                    ; same unit: degrees of
                jsr ParseDeg                    ; longitude * cosine
                bcc .skip
                sec
                lda Deg
                sbc CLon
                sta Deg
                lda Deg+1
                sbc CLon+1
                sta Deg+1
                jsr AbsDeg
                sta SignX                       ; 1: west
                lda Deg
                sta MulA
                lda Deg+1
                sta MulA+1
                lda Cos
                sta MulB
                jsr Mul16x8
                lda Prod+2
                bne .skip
                lda Prod                        ; (rounded)
                cmp #$80
                lda Prod+1
                adc #0
                bpl +
.skip           rts
+               sta Ax
                ldx #1                          ; X: east/west is longer
                ldy Ay
                cmp Ay
                bcs +
                dex
                tya
                ldy Ax
+               stx XIsMax
                sta Max
                sty Min
                ; Distance: square root of Ax^2 + Ay^2
                lda Ax
                jsr Square
                lda Prod
                sta Sum
                lda Prod+1
                sta Sum+1
                lda Ay
                jsr Square
                clc
                lda Sum
                adc Prod
                sta Sum
                lda Sum+1
                adc Prod+1
                sta Sum+1
                lda #1                          ; subtract 1, 3, 5, ...
                sta Odd
                lda #0
                sta Odd+1
                sta Tmp                         ; the root
-               lda Sum
                cmp Odd
                lda Sum+1
                sbc Odd+1
                bcc +
                lda Sum                         ; (C=1)
                sbc Odd
                sta Sum
                lda Sum+1
                sbc Odd+1
                sta Sum+1
                clc
                lda Odd
                adc #2
                sta Odd
                bcc ++
                inc Odd+1
++              inc Tmp
                bne -
+               lda Sum+1                       ; remainder > root: round up
                bne +
                lda Tmp
                cmp Sum
                bcs ++
+               inc Tmp
++              lda Tmp                         ; in km: * 1.11
                sta MulA                        ; (1 + 28/256, rounded)
                lda #0
                sta MulA+1
                lda #28
                sta MulB
                jsr Mul16x8
                lda Prod
                cmp #$80
                lda Prod+1
                adc Tmp
                sta Km
                ldx RangeIdx                    ; within the radius?
                lda RangeKm,x
                cmp Km
                bcs +
                rts
+               inc Total
                bne +
                dec Total
+               ; Direction
                lda #8                          ; (no distance: none)
                ldx Max
                beq .dirSet
                lda Min                         ; shorter side * 2.5 <
                asl                             ; longer side: N, O, S, W
                sta Tmp
                lda Min
                lsr
                clc
                adc Tmp
                bcs .diag
                cmp Max
                bcs .diag
                lda XIsMax
                beq .ns
                lda #2                          ; O
                ldx SignX
                beq .dirSet
                lda #6                          ; W
                bne .dirSet
.ns             lda #0                          ; N
                ldx SignY
                beq .dirSet
                lda #4                          ; S
                bne .dirSet
.diag           lda SignY
                asl
                ora SignX
                tax
                lda DiagTab,x
.dirSet         sta Dir
                ; Before this cache window (nearer than its start,
                ; or as near and one of the first with this distance)?
                ldx Page
                lda Km
                cmp PgKm,x
                bcc .beforeWindow
                bne +
                lda TieCnt
                cmp #$ff
                beq ++
                inc TieCnt
++              cmp PgSkip,x
                bcc .beforeWindow
+               ; Position in the list (sorted by distance)
                ldx #0
-               cpx Count
                beq +
                lda Km
                cmp DistTab,x
                bcc +
                inx
                bne -
+               stx Pos
                cpx #MAX_FLIGHTS
                bcs .skip2                      ; farther than all of them
                lda Count
                cmp #MAX_FLIGHTS
                bcc +
                lda Order+MAX_FLIGHTS-1         ; list is full: the last one
                ldx #MAX_FLIGHTS-1              ; is dropped, the line gets
                bne ++                          ; its slot
+               inc Count
                tax
++              sta Slot
-               cpx Pos                         ; move the farther ones down
                beq +
                lda Order-1,x
                sta Order,x
                lda DistTab-1,x
                sta DistTab,x
                dex
                bne -
+               lda Slot
                sta Order,x
                lda Km
                sta DistTab,x
                jmp CacheFlight
.beforeWindow   inc Base                        ; same reply as Total and Count
                bne .skip2
                dec Base                        ; saturate at 255, like Total
.skip2          rts

; Stores display fields without terminators, column padding or vendor text.
CacheFlight     ldx Slot
                lda CacheLo,x
                sta .cacheStore+1
                lda CacheHi,x
                sta .cacheStore+2
                ldy #CACHE_DIR
                lda Dir
                jmp .cacheStore
.cacheNext      ldx CacheOfs,y
                lda Rec,x
.cacheStore     sta $ffff,y                     ; preserve HttpGet's FB-FE
                dey
                bpl .cacheNext
                rts

; Formats a restored aircraft into the temporary line buffer:
; "LH184   Airbus   A321   31000  12 NO  FRA-BER DLH184  D-AIRX"
FormatLine      ldx #<LineBuf
                ldy #>LineBuf
                jsr OutInit
                jsr OutFlight
                jsr FindVendor                  ; manufacturer
                sta Tmp
                lda #0
                sta Tmp2
                asl Tmp                         ; * 8
                rol Tmp2
                asl Tmp
                rol Tmp2
                asl Tmp
                rol Tmp2
                clc
                lda Tmp
                adc #<VendorTxt
                sta .vendor+1
                lda Tmp2
                adc #>VendorTxt
                sta .vendor+2
                ldy #0
.vendor         lda $ffff,y
                jsr OutChar
                iny
                cpy #8
                bne .vendor
                lda #17
                jsr OutPad
                ldy #REC_TYPE                   ; type
                jsr OutRec
                ldx #0                          ; altitude (right aligned)
-               lda Rec+REC_ALT,x
                beq +
                inx
                bne -
+               stx Tmp
                lda #29
                sec
                sbc Tmp
                jsr OutPad
                ldy #REC_ALT
                jsr OutRec
                lda #33
                jsr OutKm
                lda #34
                jsr OutPad
                lda Dir                         ; direction
                asl
                tay
                lda DirTxt,y
                jsr Asc2Pet
                jsr OutChar
                lda DirTxt+1,y
                jsr Asc2Pet
                jsr OutChar
                lda #38
                jsr OutPad
                lda Rec+REC_FROM                ; airports (if known)
                ora Rec+REC_TO
                beq +
                ldy #REC_FROM
                jsr OutRec
                lda #41
                jsr OutPad
                lda #"-"
                jsr OutChar
                ldy #REC_TO
                jsr OutRec
+               lda #46
                jsr OutPad
                ldy #REC_CALL                   ; callsign
                jsr OutRec
                lda #54
                jsr OutPad
                ldy #REC_REG                    ; registration
                jsr OutRec
                lda #WIDE_LEN
                jmp OutPad

; Writes the first column (to the current line): flight number,
; otherwise callsign, otherwise registration
OutFlight       lda OutPos
                clc
                adc #8
                pha
                ldy #REC_FLIGHT
                lda Rec+REC_FLIGHT
                bne +
                ldy #REC_CALL
                lda Rec+REC_CALL
                bne +
                ldy #REC_REG
+               jsr OutRec
                pla
                jmp OutPad

; Writes the distance right aligned, so that it ends before column A
OutKm           sec
                sbc #1
                ldx Km
                cpx #10
                bcc +
                sbc #1
                cpx #100
                bcc +
                sbc #1
+               jsr OutPad
                lda Km
                jmp OutDec8

; Appends the field at offset Y of Rec
OutRec          lda Rec,y
                beq +
                jsr Asc2Pet
                jsr OutChar
                iny
                bne OutRec
+               rts

; Copies the field at offset X of Rec to NumBuf
RecToNum        ldy #0
-               lda Rec,x
                sta NumBuf,y
                beq +
                inx
                iny
                cpy #NUM_MAX
                bne -
                lda #0
                sta NumBuf,y
+               rts

; Manufacturer of the aircraft type (ICAO type designator) in Rec:
; index of VendorTxt in A (0: unknown). First matching entry of
; VendorPat wins.
FindVendor      lda #<VendorPat
                sta .get+1
                lda #>VendorPat
                sta .get+2
.entry          ldy #0
.char           jsr .get
                bmi .hit                        ; high-bit vendor ends a prefix
                cmp #0                          ; end of the table
                beq .hit
                cmp #'.'                        ; end of the designator
                bne +
                lda Rec+REC_TYPE,y
                beq .ok
                bne .nextEntry
+               cmp #'#'                        ; a digit
                bne +
                lda Rec+REC_TYPE,y
                cmp #'0'
                bcc .nextEntry
                cmp #'9'+1
                bcs .nextEntry
                bcc .ok
+               cmp Rec+REC_TYPE,y
                bne .nextEntry
.ok             iny
                bne .char
.hit            and #$7f
                rts
.nextEntry      jsr .get                        ; skip the remaining prefix
                bmi +
                iny
                bne .nextEntry
+               tya
                sec                             ; include the vendor byte
                adc .get+1
                sta .get+1
                bcc .entry
                inc .get+2
                bne .entry
.get            lda $ffff,y
                rts

!zone Math
; Prod (16 bits) = A * A
Square          sta MulA
                sta MulB
                lda #0
                sta MulA+1
                ; fall through
; Prod (24 bits) = MulA (16 bits) * MulB
Mul16x8         lda #0
                sta MulA+2
                sta Prod
                sta Prod+1
                sta Prod+2
                ldx #8
-               lsr MulB
                bcc +
                clc
                lda Prod
                adc MulA
                sta Prod
                lda Prod+1
                adc MulA+1
                sta Prod+1
                lda Prod+2
                adc MulA+2
                sta Prod+2
+               asl MulA
                rol MulA+1
                rol MulA+2
                dex
                bne -
                rts

; DivLo/DivHi = DivLo/DivHi / A, remainder in A
Div16           sta Divisor
                lda #0
                ldx #16
-               asl DivLo
                rol DivHi
                rol
                bcs +
                cmp Divisor
                bcc ++
+               sbc Divisor
                inc DivLo
++              dex
                bne -
                rts

; Writes A as decimal number
OutDec8         sta DivLo
                lda #0
                sta DivHi
                ; fall through
; Writes DivLo/DivHi as decimal number
OutDec16        lda #0
                sta Digits
-               lda #10
                jsr Div16
                pha
                inc Digits
                lda DivLo
                ora DivHi
                bne -
-               pla
                ora #"0"
                jsr OutChar
                dec Digits
                bne -
                rts

!zone Output
; Simple text output to the buffer at X/Y (OutPos = length)
OutInit         stx .sta+1
                sty .sta+2
                lda #0
                sta OutPos
                rts

; Appends A (X is preserved)
OutCharX        stx .x
                jsr OutChar
                ldx .x
                rts
.x              !byte 0

; Appends A (Y is preserved)
OutChar         ldx OutPos
.sta            sta $ffff,x
                inc OutPos
                rts

; Appends the null terminated string at X/Y
OutStr          stx ZP_FD
                sty ZP_FE
                ldy #0
-               lda (ZP_FD),y
                beq +
                jsr OutChar
                iny
                bne -
+               rts

; Fills up with spaces to length A (Y is preserved)
OutPad          sta .len
-               lda OutPos
                cmp .len
                bcs +
                lda #" "
                jsr OutChar
                jmp -
+               rts
.len            !byte 0

!zone Chars
; PETSCII (input) to lower case ASCII
Pet2AscLow      cmp #$41
                bcc +
                cmp #$5b
                bcs ++
                ora #$20                        ; $41-$5a: a-z
+               rts
++              cmp #$c1
                bcc +
                cmp #$db
                bcs +
                sbc #$5f                        ; $c1-$da: a-z (C=0: -$60)
+               rts

; ASCII to lower case ASCII
LowerAsc        cmp #'A'
                bcc +
                cmp #'Z'+1
                bcs +
                ora #$20
+               rts

; ASCII to PETSCII (X, Y are preserved)
Asc2Pet         cmp #'A'
                bcc +
                cmp #'Z'+1
                bcs ++
                ora #$80                        ; A-Z: $c1-$da
+               rts
++              cmp #'a'
                bcc +
                cmp #'z'+1
                bcs +
                and #$df                        ; a-z: $41-$5a
+               rts

!zone Search
; Searches the null terminated pattern at X/Y in the received data
; from the start. C=1: found, ZP_FB/FC points behind it
FindFromStart   lda #<RxBuf
                sta ZP_FB
                lda #>RxBuf
                sta ZP_FC
                ; fall through
; The same from ZP_FB/FC on
                stx ZP_FD
                sty ZP_FE
.try            ldy #0
-               lda (ZP_FD),y
                beq .found
                cmp (ZP_FB),y
                bne .next
                iny
                bne -
.next           ldy #0
                lda (ZP_FB),y                   ; end of data?
                beq .notFound
                jsr IncFB
                jmp .try
.found          tya
                clc
                adc ZP_FB
                sta ZP_FB
                bcc +
                inc ZP_FC
+               sec
                rts
.notFound       clc
                rts

; Next char of the received data in A (Z=1: end of data)
NextCh          jsr PeekCh
                beq +
                pha
                jsr IncFB
                pla
+               rts

PeekCh          ldy #0
                lda (ZP_FB),y
                rts

IncFB           inc ZP_FB
                bne +
                inc ZP_FC
+               rts

!zone WiC64
; HTTP GET with the WiC64 (see HttpGet): sends "W", the length of the
; whole request (low, high), the command and the URL "http://host/path",
; then receives a dummy byte, the length of the answer (high, low) and
; the answer (without HTTP header).
WicGet          lda WIC_CTRL_DDR                ; PA2 is an output
                ora #WIC_PA2
                sta WIC_CTRL_DDR
                lda WIC_CTRL                    ; PA2 high: the WiC64 receives
                ora #WIC_PA2
                sta WIC_CTRL
                lda #$ff                        ; port B is an output
                sta WIC_DDR
                lda WIC_ICR                     ; forget an old handshake
                lda #WIC_WAIT_SEND
                sta WicTime
                lda #'W'
                jsr WicOut
                bcs HttpFail                    ; no handshake: no WiC64
                ldy #$ff                        ; length: 4 + "http://" (7)
-               iny                             ; + host + path (OutPos - 4)
                lda (ZP_FD),y
                bne -
                tya
                clc
                adc OutPos
                adc #7
                jsr WicOut
                lda #0
                jsr WicOut
                lda #WIC_HTTP_GET
                jsr WicOut
                ldx #<Url_Http
                ldy #>Url_Http
                jsr SendStr
                jsr SendHost
                ldx #<(ReqBuf+4)                ; the path (behind "GET ")
                ldy #>(ReqBuf+4)
                jsr SendStr
                lda #0                          ; port B is an input
                sta WIC_DDR
                lda WIC_CTRL                    ; PA2 low: the WiC64 sends
                and #$ff-WIC_PA2
                sta WIC_CTRL
                lda #WIC_WAIT_RECV
                sta WicTime
                jsr WicIn                       ; (dummy byte)
                bcs HttpFail
                jsr WicIn                       ; length of the answer
                sta WicLen+1
                jsr WicIn
                sta WicLen
                ldx WicLen+1                    ; less than 3 bytes: an error
                bne .next                       ; ("!0")
                cmp #3
                bcc HttpFail
.next           lda WicLen
                bne +
                lda WicLen+1
                beq EndData
                dec WicLen+1
+               dec WicLen
                jsr WicIn
                bcs EndData
                jsr StoreByte
                jmp .next
                ; (EndData and HttpFail must stay in reach)

; End of the received data. C=0
EndData         ldy #0
                tya
                sta (ZP_FB),y
                clc
                rts

HttpFail        lda #0                          ; no data
                sta RxBuf
                sta WIC_DDR                     ; (port B is an input again)
                sec
                rts

!zone Http
; HTTP GET: sends the request in ReqBuf ("GET " and the path, length
; OutPos) to the host at X/Y (port 80) and receives the answer (until
; the server closes the connection): to RxBuf (null terminated) or, if
; RxMode is set, byte by byte to Feed.
; Uses the Ultimate Command Interface or, if there is none, a WiC64.
; C=1: no connection
HttpGet         stx ZP_FD
                sty ZP_FE
                ldx OutPos                      ; end of the request
                lda #0
                sta ReqBuf,x
                sta Tries
                sta Tries+1
                sta GotData
                lda #<RxBuf
                sta ZP_FB
                lda #>RxBuf
                sta ZP_FC
                lda UCI_IDENT                   ; Ultimate Command Interface?
                eor #UCI_ID
                beq +
                lda #$80                        ; no: WiC64
+               sta UseWic
                beq +
                jmp WicGet
+               lda #NET_TCP_CONNECT            ; connect to port 80 of the
                ldx #80                         ; host
                jsr UciCmd
                lda #0
                sta UCI_CMD_DATA
                jsr SendHost
                lda #0
                sta UCI_CMD_DATA
                sta StoreOn
                jsr UciPush
                jsr UciResult
                jsr ConnectOk
                bcs HttpFail
                lda Data0
                sta Socket
                ; Send the request: "GET /path HTTP/1.0", "Host: name"
                lda #NET_SOCKET_WRITE
                jsr UciSock
                ldx #<ReqBuf
                ldy #>ReqBuf
                jsr SendStr
                ldx #<Req_Tail
                ldy #>Req_Tail
                jsr SendStr
                jsr SendHost
                ldx #<Req_End
                ldy #>Req_End
                jsr SendStr
                jsr UciPush
                jsr UciResult
                ; Receive the answer
.read           lda #NET_SOCKET_READ
                jsr UciSock
                lda #<READ_CHUNK
                sta UCI_CMD_DATA
                lda #>READ_CHUNK
                sta UCI_CMD_DATA
                jsr UciPush
                lda #1
                sta StoreOn
                jsr UciResult
                lda #0
                sta StoreOn
                lda DataCnt+1                   ; at least the 2 length bytes?
                bne +
                lda DataCnt
                cmp #2
                bcc .wait
+               lda Data0                       ; $ffff: no data yet
                and Data1
                cmp #$ff
                beq .wait
                lda Data0                       ; 0: connection closed
                ora Data1
                bne .read                       ; data received: go on
                lda GotData                     ; closed (only after the
                bne .close                      ; first data, otherwise
                                                ; wait some more)
.wait           ldx #8                          ; ~10 ms
                ldy #0
-               dey
                bne -
                dex
                bne -
                inc Tries
                bne +
                inc Tries+1
+               lda Tries
                cmp #<READ_TRIES
                bne .read
                lda Tries+1
                cmp #>READ_TRIES
                bne .read
.close          lda #NET_SOCKET_CLOSE
                jsr UciSock
                jsr UciPush
                jsr UciResult
                jmp EndData

; Sends the host name (ZP_FD/FE) or the null terminated string at X/Y
; (both without the null) to the network device
SendHost        ldx ZP_FD
                ldy ZP_FE
SendStr         stx .src+1
                sty .src+2
                ldy #0
.src            lda $ffff,y
                beq +
                jsr NetOut
                iny
                bne .src
+               rts

; Sends A to the network device (X and Y are preserved)
NetOut          bit UseWic
                bmi WicOut
                sta UCI_CMD_DATA
                rts

; Sends A to the WiC64. C=1: no handshake
WicOut          sta WIC_DATA
                ; fall through
; Waits for the handshake of the WiC64. C=1: timeout
; (X and Y are preserved)
WicWait         lda WicTime
                sta WicCnt+2
-               lda WIC_ICR
                and #WIC_FLAG2
                bne +
                dec WicCnt
                bne -
                dec WicCnt+1
                bne -
                dec WicCnt+2
                bne -
                sec
                rts
+               clc
                rts

; Receives a byte from the WiC64 in A. C=1: timeout
WicIn           jsr WicWait
                lda WIC_DATA
                rts

!zone Uci
; C=0 if the connect command returned a socket number and status "00"
; (or no status)
ConnectOk       lda DataCnt                     ; socket number received?
                ora DataCnt+1
                beq .no
                lda StatCnt
                beq .yes
                lda Stat0
                cmp #'0'
                bne .no
                lda Stat1
                cmp #'0'
                bne .no
.yes            clc
                rts
.no             sec
                rts

; Ultimate Command Interface: starts the command A of the network
; target with the socket number or (UciCmd) X as its first parameter
UciSock         ldx Socket
UciCmd          pha
                jsr UciStart
                lda #UCI_TARGET_NET
                sta UCI_CMD_DATA
                pla
                sta UCI_CMD_DATA
                stx UCI_CMD_DATA
                rts

; Aborts a pending command
UciStart        lda UCI_STATUS
                and #UCI_STATE
                beq +
                lda #UCI_ABORT
                sta UCI_CONTROL
-               lda UCI_STATUS
                and #UCI_ABORT
                bne -
+               rts

; Pushes the command and waits until it is processed
UciPush         lda #UCI_PUSH_CMD
                sta UCI_CONTROL
-               lda UCI_STATUS
                and #UCI_STATE
                cmp #UCI_STATE_BUSY
                beq -
                rts

; Reads the response: first two data bytes to Data0/1, the rest (if
; StoreOn) to ZP_FB/FC (up to the end of RxBuf) or to Feed (RxMode),
; the first two status chars to Stat0/1. Then accepts the data.
UciResult       lda #0
                sta DataCnt
                sta DataCnt+1
                sta StatCnt
.data           lda UCI_STATUS
                bpl .status                     ; bit 7: data available
                lda UCI_RESP_DATA
                ldx DataCnt+1
                bne .store
                ldx DataCnt
                bne +
                sta Data0
                beq .count                      ; jmp
+               dex
                bne .store
                sta Data1
                jmp .count
.store          ldx StoreOn
                beq .count
                stx GotData
                jsr StoreByte
.count          inc DataCnt
                bne .data
                inc DataCnt+1
                jmp .data
.status         lda UCI_STATUS
                and #UCI_STAT_AV
                beq .accept
                lda UCI_STATUS_DATA
                ldx StatCnt
                cpx #2
                bcs +
                sta Stat0,x
                inc StatCnt
+               jmp .status
.accept         lda #UCI_DATA_ACC
                sta UCI_CONTROL
-               lda UCI_STATUS
                and #UCI_DATA_ACC
                bne -
                rts

; Takes the received byte A: to Feed (RxMode) or to ZP_FB/FC (up to the
; end of RxBuf)
StoreByte       ldx RxMode
                beq +
                jmp Feed
+               ldx ZP_FC
                cpx #>RxBufEnd
                bcs +                           ; buffer full
                ldy #0
                sta (ZP_FB),y
                inc ZP_FB
                bne +
                inc ZP_FC
+               rts

!zone Data
;----------------------------------------------------------------------
; Data
;----------------------------------------------------------------------
; Place prefilled in the input (loaded only on request), e.g.
; !pet "London",0
DefaultPlace    !pet 0

; Variables
Mode            !byte MODE_NAME
EventKey        !byte KEYCODE_NONE              ; stable copy for this event
EventShift      !byte 0
NavVisible      !byte 0                         ; valid rows on the screen
HScroll         !byte 0                         ; index of ScrollTab
ScrollOfs       !byte 0
TopRow          !byte 0                         ; first shown line
Rows            !byte ROWS                      ; shown lines
Page            !byte 0                         ; overlapping cache window index
Base            !byte 0                         ; preceding flights in this reply
WindowStep      !byte MAX_FLIGHTS - ROWS + 1
First           !byte 0
TieCnt          !byte 0
; Start of each overlapping window: distance and number of preceding
; flights at that distance. Sized for up to 255 flights in both designs.
PgKm            !fill MAX_WINDOWS,0
PgSkip          !fill MAX_WINDOWS,0
PaintClr        !byte 0                         ; (PaintCtrls only)
RangeIdx        !byte 1                         ; 0: 25 km, 1: 50, 2: 100
HaveCoords      !byte 0
InputLen        !byte 0
Subst           !byte 0
DidSubst        !byte 0
UrlIdx          !byte 0
UmlIdx          !byte 0
GeoFound        !byte 0
OutPos          !byte 0
UseWic          !byte 0                         ; $80: WiC64, 0: Ultimate
WicTime         !byte 0                         ; timeout of WicWait
WicCnt          !byte 0,0,0
WicLen          !word 0                         ; bytes still to receive
Socket          !byte 0
StoreOn         !byte 0
RxMode          !byte 0                         ; 1: received data to Feed
GotData         !byte 0
DataCnt         !word 0
Data0           !byte 0
Data1           !byte 0
StatCnt         !byte 0
Stat0           !byte 0
Stat1           !byte 0
Tries           !word 0
DivLo           !byte 0
DivHi           !byte 0
Divisor         !byte 0
Idx             !byte 0
Digits          !byte 0
; Place in 1/100 degrees, area
CLat            !word 0
CLon            !word 0
Cos             !byte 0                         ; cosine of CLat * 256
LatHalf         !byte 0
LonHalf         !word 0
Deg             !word 0
DegTmp          !word 0
DegDigit        !byte 0
Neg             !byte 0
MulA            !byte 0,0,0
MulB            !byte 0
Prod            !byte 0,0,0
; Feed parser
PState          !byte 0
Field           !byte 0
FieldLen        !byte 0
InQuote         !byte 0
FeedCh          !byte 0
SignX           !byte 0
SignY           !byte 0
XIsMax          !byte 0
Dir             !byte 0
Ax              !byte 0
Ay              !byte 0
Max             !byte 0
Min             !byte 0
Tmp             !byte 0
Tmp2            !byte 0
Sum             !word 0
Odd             !word 0
Km              !byte 0
Pos             !byte 0
Slot            !byte 0
Total           !byte 0                         ; aircraft within the radius
Count           !byte 0                         ; aircraft in the list
Order           !fill MAX_FLIGHTS,0             ; their slots and distances,
DistTab         !fill MAX_FLIGHTS,0             ; sorted by distance

EditBuf         !fill PLACE_LEN," "
                !byte 0
TypedLow        !fill PLACE_LEN+1,0
NumBuf          !fill NUM_MAX+1,0
GeoName         !fill NAME_MAX,0
GeoCmp          !fill NAME_MAX,0
GeoNameLen      !byte 0
GeoLat          !fill NUM_MAX,0
GeoLatLen       !byte 0
GeoLon          !fill NUM_MAX,0
GeoLonLen       !byte 0
GeoScratchEnd
; Geocoding is finished before cached flights are painted. Reuse its
; temporary fields for one formatted line; committed Place* stays intact.
LineBuf         = GeoName
!if (GeoScratchEnd - LineBuf) < WIDE_LEN {
                !error "Geocoding scratch is too small for LineBuf"
}
PlaceName       !fill NAME_MAX,0
PlaceNameLen    !byte 0
PlaceLat        !fill NUM_MAX,0
PlaceLatLen     !byte 0
PlaceLon        !fill NUM_MAX,0
PlaceLonLen     !byte 0

; Tables
HexDigits       !text "0123456789ABCDEF"
; "ae", "oe", "ue" in the input -> UTF-8 umlaut ($c3 + UmlUtf)
UmlBase         !text "aou"
UmlUtf          !byte $a4,$b6,$bc
; UTF-8 umlauts ($c3 + UmlCode) in names -> two ASCII chars
UmlCode         !byte $a4,$b6,$bc,$84,$96,$9c,$9f
UmlText1        !text "aouAOUs"
UmlText2        !text "eeeeees"
; Not allowed in the place input (would break the URL)
Forbidden       !byte $22,$23,$25,$26,$2b,$2f,$3d,$3f,0 ; " # % & + / = ?
; Radius in km and as 1/100 degrees of latitude
RangeKm         !byte 25,50,100
LatHalfTab      !byte 23,45,90
; Cosine * 256 of 0..90 degrees (at least 4)
CosTab          !byte 255,255,255,255,255,255,255,254,254,253
                !byte 252,251,250,249,248,247,246,245,243,242
                !byte 241,239,237,236,234,232,230,228,226,224
                !byte 222,219,217,215,212,210,207,204,202,199
                !byte 196,193,190,187,184,181,178,175,171,168
                !byte 165,161,158,154,150,147,143,139,136,132
                !byte 128,124,120,116,112,108,104,100,96,92
                !byte 88,83,79,75,71,66,62,58,53,49
                !byte 44,40,36,31,27,22,18,13,9,4
                !byte 4
; Used fields of an aircraft: offset in Rec and max. length (0: unused)
FieldOfs        !byte 0,REC_LAT,REC_LON,0,REC_ALT,0,0,0,REC_TYPE
                !byte REC_REG,0,REC_FROM,REC_TO,REC_FLIGHT,0,0,REC_CALL
FieldMax        !byte 0,10,10,0,5,0,0,0,4
                !byte 6,0,3,3,7,0,0,7
; Directions (ASCII): index * 2
DirTxt          !text "N NEE SES SWW NW  "
; Directions between north/south (SignY) and east/west (SignX)
DiagTab         !byte 1,7,3,5
; Addresses of the compact flight slots
CacheLo         !for .cacheIndex,0,MAX_FLIGHTS-1 { !byte <(Flights + .cacheIndex*CACHE_SIZE) }
CacheHi         !for .cacheIndex,0,MAX_FLIGHTS-1 { !byte >(Flights + .cacheIndex*CACHE_SIZE) }
; Raw field bytes retained in each slot; terminators are restored as zero.
CacheOfs        !for .cacheOffset,REC_ALT,REC_ALT+4 { !byte .cacheOffset }
                !for .cacheOffset,REC_TYPE,REC_TYPE+3 { !byte .cacheOffset }
                !for .cacheOffset,REC_REG,REC_REG+5 { !byte .cacheOffset }
                !for .cacheOffset,REC_FROM,REC_FROM+2 { !byte .cacheOffset }
                !for .cacheOffset,REC_TO,REC_TO+2 { !byte .cacheOffset }
                !for .cacheOffset,REC_FLIGHT,REC_FLIGHT+6 { !byte .cacheOffset }
                !for .cacheOffset,REC_CALL,REC_CALL+6 { !byte .cacheOffset }
CacheOfsEnd
!if (CacheOfsEnd - CacheOfs) != CACHE_DIR {
                !error "CacheOfs: packed flight fields"
}
; Horizontal scroll positions: first shown column behind the fixed one
; (manufacturer, type, altitude, distance, the rest)
ScrollTab       !byte 0,9,16,22,WIDE_LEN-LINE_LEN
; Column titles of the table as app chars (WIDE_LEN chars):
; "FLIGHT  VENDOR   MODEL    ALT RNG DIR FROM TO CALL    REG   "
HdrCodes        !byte APP_CHAR0+1,APP_CHAR0+2,APP_CHAR0+3,APP_CHAR0+4,APP_CHAR0+5,APP_CHAR0+6,APP_CHAR0+0,APP_CHAR0+0,APP_CHAR0+7,APP_CHAR0+8,APP_CHAR0+9,APP_CHAR0+10
                !byte APP_CHAR0+11,APP_CHAR0+12,APP_CHAR0+0,APP_CHAR0+0,APP_CHAR0+0,APP_CHAR0+13,APP_CHAR0+11,APP_CHAR0+10,APP_CHAR0+8,APP_CHAR0+2,APP_CHAR0+0,APP_CHAR0+0
                !byte APP_CHAR0+0,APP_CHAR0+0,APP_CHAR0+14,APP_CHAR0+2,APP_CHAR0+6,APP_CHAR0+0,APP_CHAR0+12,APP_CHAR0+9,APP_CHAR0+4,APP_CHAR0+0,APP_CHAR0+10,APP_CHAR0+3
                !byte APP_CHAR0+12,APP_CHAR0+0,APP_CHAR0+1,APP_CHAR0+12,APP_CHAR0+11,APP_CHAR0+13,APP_CHAR0+0,APP_CHAR0+6,APP_CHAR0+11,APP_CHAR0+0,APP_CHAR0+15,APP_CHAR0+14
                !byte APP_CHAR0+2,APP_CHAR0+2,APP_CHAR0+0,APP_CHAR0+0,APP_CHAR0+0,APP_CHAR0+0,APP_CHAR0+12,APP_CHAR0+8,APP_CHAR0+4,APP_CHAR0+0,APP_CHAR0+0,APP_CHAR0+0
; The shown part of them, with fixed black padding at both ends
HeaderPaintBuf  !byte GUI_BLACK_WIN
HeaderBuf       !fill LINE_LEN,APP_CHAR0
HeaderPadRight  !byte GUI_BLACK_WIN
; (MAX_ROWS entries)
RowLo           !byte <(RowBuf+0*(LINE_LEN+1)),<(RowBuf+1*(LINE_LEN+1)),<(RowBuf+2*(LINE_LEN+1)),<(RowBuf+3*(LINE_LEN+1)),<(RowBuf+4*(LINE_LEN+1)),<(RowBuf+5*(LINE_LEN+1))
                !byte <(RowBuf+6*(LINE_LEN+1)),<(RowBuf+7*(LINE_LEN+1)),<(RowBuf+8*(LINE_LEN+1)),<(RowBuf+9*(LINE_LEN+1)),<(RowBuf+10*(LINE_LEN+1))
RowHi           !byte >(RowBuf+0*(LINE_LEN+1)),>(RowBuf+1*(LINE_LEN+1)),>(RowBuf+2*(LINE_LEN+1)),>(RowBuf+3*(LINE_LEN+1)),>(RowBuf+4*(LINE_LEN+1)),>(RowBuf+5*(LINE_LEN+1))
                !byte >(RowBuf+6*(LINE_LEN+1)),>(RowBuf+7*(LINE_LEN+1)),>(RowBuf+8*(LINE_LEN+1)),>(RowBuf+9*(LINE_LEN+1)),>(RowBuf+10*(LINE_LEN+1))
; The shown lines of the table: string list of the list box (MAX_ROWS
; lines)
RowBuf
                !fill LINE_LEN," "
                !byte 0
                !fill LINE_LEN," "
                !byte 0
                !fill LINE_LEN," "
                !byte 0
                !fill LINE_LEN," "
                !byte 0
                !fill LINE_LEN," "
                !byte 0
                !fill LINE_LEN," "
                !byte 0
                !fill LINE_LEN," "
                !byte 0
                !fill LINE_LEN," "
                !byte 0
                !fill LINE_LEN," "
                !byte 0
                !fill LINE_LEN," "
                !byte 0
                !fill LINE_LEN," "
                !byte 0
RowBufEnd
!if (RowBufEnd - RowBuf) != (MAX_ROWS * (LINE_LEN + 1)) {
                !error "RowBuf: MAX_ROWS lines"
}

; Manufacturers (8 chars each)
V_AIRBUS        = 1
V_BOEING        = 2
V_EMBRAER       = 3
V_BOMBARDIER    = 4
V_ATR           = 5
V_CESSNA        = 6
V_PIPER         = 7
V_BEECH         = 8
V_GULFSTREAM    = 9
V_DASSAULT      = 10
V_FOKKER        = 11
V_ANTONOV       = 12
V_LEONARDO      = 13
V_BAE           = 14
V_LOCKHEED      = 15
V_MCDONNELL     = 16
V_DEHAVILLAND   = 17
V_PILATUS       = 18
V_CIRRUS        = 19
V_DIAMOND       = 20
V_SAAB          = 21
V_SUKHOI        = 22
V_BELL          = 23
V_EUROCOPTER    = 24
V_LEARJET       = 25
V_ROBINSON      = 26
V_DORNIER       = 27
V_HAWKER        = 28
V_SIKORSKY      = 29
V_COMAC         = 30
V_ILYUSHIN      = 31
V_TUPOLEV       = 32
V_DAHER         = 33
V_MOONEY        = 34
V_HONDA         = 35
V_DOUGLAS       = 36
V_ROBIN         = 37
V_EUROFIGHTER   = 38
VendorTxt       !pet "        "
                !pet "Airbus  "
                !pet "Boeing  "
                !pet "Embraer "
                !pet "Bombard."
                !pet "ATR     "
                !pet "Cessna  "
                !pet "Piper   "
                !pet "Beech   "
                !pet "Gulfstr."
                !pet "Dassault"
                !pet "Fokker  "
                !pet "Antonov "
                !pet "Leonardo"
                !pet "BAe     "
                !pet "Lockheed"
                !pet "McDonn.D"
                !pet "DeHavill"
                !pet "Pilatus "
                !pet "Cirrus  "
                !pet "Diamond "
                !pet "Saab    "
                !pet "Sukhoi  "
                !pet "Bell    "
                !pet "Eurocopt"
                !pet "Learjet "
                !pet "Robinson"
                !pet "Dornier "
                !pet "Hawker  "
                !pet "Sikorsky"
                !pet "Comac   "
                !pet "Ilyushin"
                !pet "Tupolev "
                !pet "Daher   "
                !pet "Mooney  "
                !pet "Honda   "
                !pet "Douglas "
                !pet "Robin   "
                !pet "Eurofigh"

; ICAO type prefix (ASCII) -> manufacturer. The first matching entry
; wins. "#": a digit, ".": end of the designator. Each prefix ends in
; a high-bit vendor byte; omitted trailing spaces match any remainder.
VendorPat       !text "A10"
                !byte $80 | V_LEONARDO
                !text "A119"
                !byte $80 | V_LEONARDO
                !text "A129"
                !byte $80 | V_LEONARDO
                !text "A139"
                !byte $80 | V_LEONARDO
                !text "A149"
                !byte $80 | V_LEONARDO
                !text "A169"
                !byte $80 | V_LEONARDO
                !text "A189"
                !byte $80 | V_LEONARDO
                !text "C27J"
                !byte $80 | V_LEONARDO
                !text "EH10"
                !byte $80 | V_LEONARDO
                !text "A124"
                !byte $80 | V_ANTONOV
                !text "A140"
                !byte $80 | V_ANTONOV
                !text "A148"
                !byte $80 | V_ANTONOV
                !text "A158"
                !byte $80 | V_ANTONOV
                !text "A225"
                !byte $80 | V_ANTONOV
                !text "AN"
                !byte $80 | V_ANTONOV
                !text "A#"
                !byte $80 | V_AIRBUS
                !text "BCS"
                !byte $80 | V_AIRBUS
                !text "C295"
                !byte $80 | V_AIRBUS
                !text "AT4"
                !byte $80 | V_ATR
                !text "AT7"
                !byte $80 | V_ATR
                !text "AS#"
                !byte $80 | V_EUROCOPTER
                !text "EC#"
                !byte $80 | V_EUROCOPTER
                !text "AJ27"
                !byte $80 | V_COMAC
                !text "C919"
                !byte $80 | V_COMAC
                !text "B190"
                !byte $80 | V_BEECH
                !text "B350"
                !byte $80 | V_BEECH
                !text "BE"
                !byte $80 | V_BEECH
                !text "PRM1"
                !byte $80 | V_BEECH
                !text "B06"
                !byte $80 | V_BELL
                !text "B212"
                !byte $80 | V_BELL
                !text "B222"
                !byte $80 | V_BELL
                !text "B230"
                !byte $80 | V_BELL
                !text "B40#"
                !byte $80 | V_BELL
                !text "B412"
                !byte $80 | V_BELL
                !text "B427"
                !byte $80 | V_BELL
                !text "B429"
                !byte $80 | V_BELL
                !text "B430"
                !byte $80 | V_BELL
                !text "B505"
                !byte $80 | V_BELL
                !text "B46#"
                !byte $80 | V_BAE
                !text "RJ"
                !byte $80 | V_BAE
                !text "JS"
                !byte $80 | V_BAE
                !text "B#"
                !byte $80 | V_BOEING
                !text "K35"
                !byte $80 | V_BOEING
                !text "E3TF"
                !byte $80 | V_BOEING
                !text "E3CF"
                !byte $80 | V_BOEING
                !text "E6."
                !byte $80 | V_BOEING
                !text "C17."
                !byte $80 | V_BOEING
                !text "P8."
                !byte $80 | V_BOEING
                !text "H47"
                !byte $80 | V_BOEING
                !text "H64"
                !byte $80 | V_BOEING
                !text "F15"
                !byte $80 | V_BOEING
                !text "F18"
                !byte $80 | V_BOEING
                !text "H25"
                !byte $80 | V_HAWKER
                !text "HA4T"
                !byte $80 | V_HAWKER
                !text "H60"
                !byte $80 | V_SIKORSKY
                !text "S61"
                !byte $80 | V_SIKORSKY
                !text "S76"
                !byte $80 | V_SIKORSKY
                !text "S92"
                !byte $80 | V_SIKORSKY
                !text "H#"
                !byte $80 | V_AIRBUS
                !text "EUFI"
                !byte $80 | V_EUROFIGHTER
                !text "C130"
                !byte $80 | V_LOCKHEED
                !text "C30J"
                !byte $80 | V_LOCKHEED
                !text "C5M"
                !byte $80 | V_LOCKHEED
                !text "L101"
                !byte $80 | V_LOCKHEED
                !text "F16"
                !byte $80 | V_LOCKHEED
                !text "F22"
                !byte $80 | V_LOCKHEED
                !text "F35"
                !byte $80 | V_LOCKHEED
                !text "P3."
                !byte $80 | V_LOCKHEED
                !text "C#"
                !byte $80 | V_CESSNA
                !text "CRJ"
                !byte $80 | V_BOMBARDIER
                !text "CL#"
                !byte $80 | V_BOMBARDIER
                !text "GLEX"
                !byte $80 | V_BOMBARDIER
                !text "GL#T"
                !byte $80 | V_BOMBARDIER
                !text "GLF"
                !byte $80 | V_GULFSTREAM
                !text "GA#C"
                !byte $80 | V_GULFSTREAM
                !text "G150"
                !byte $80 | V_GULFSTREAM
                !text "G280"
                !byte $80 | V_GULFSTREAM
                !text "GALX"
                !byte $80 | V_GULFSTREAM
                !text "LJ"
                !byte $80 | V_LEARJET
                !text "DH8"
                !byte $80 | V_DEHAVILLAND
                !text "DHC"
                !byte $80 | V_DEHAVILLAND
                !text "E#"
                !byte $80 | V_EMBRAER
                !text "FA"
                !byte $80 | V_DASSAULT
                !text "F900"
                !byte $80 | V_DASSAULT
                !text "F2TH"
                !byte $80 | V_DASSAULT
                !text "F#"
                !byte $80 | V_FOKKER
                !text "MD"
                !byte $80 | V_MCDONNELL
                !text "DC"
                !byte $80 | V_DOUGLAS
                !text "P28"
                !byte $80 | V_PIPER
                !text "P32"
                !byte $80 | V_PIPER
                !text "P46"
                !byte $80 | V_PIPER
                !text "PA"
                !byte $80 | V_PIPER
                !text "PC#"
                !byte $80 | V_PILATUS
                !text "SR2"
                !byte $80 | V_CIRRUS
                !text "S22T"
                !byte $80 | V_CIRRUS
                !text "SF50"
                !byte $80 | V_CIRRUS
                !text "SF34"
                !byte $80 | V_SAAB
                !text "SB20"
                !byte $80 | V_SAAB
                !text "SU"
                !byte $80 | V_SUKHOI
                !text "DA"
                !byte $80 | V_DIAMOND
                !text "DV20"
                !byte $80 | V_DIAMOND
                !text "DR"
                !byte $80 | V_ROBIN
                !text "D328"
                !byte $80 | V_DORNIER
                !text "J328"
                !byte $80 | V_DORNIER
                !text "D228"
                !byte $80 | V_DORNIER
                !text "DO"
                !byte $80 | V_DORNIER
                !text "IL"
                !byte $80 | V_ILYUSHIN
                !text "T#"
                !byte $80 | V_TUPOLEV
                !text "TBM"
                !byte $80 | V_DAHER
                !text "TB"
                !byte $80 | V_DAHER
                !text "R22"
                !byte $80 | V_ROBINSON
                !text "R44"
                !byte $80 | V_ROBINSON
                !text "R66"
                !byte $80 | V_ROBINSON
                !text "M20"
                !byte $80 | V_MOONEY
                !text "HDJT"
                !byte $80 | V_HONDA
                !byte 0                         ; end of the table

; HTTP (ASCII)
Host_Geo        !text "geocoding-api.open-meteo.com",0
Host_Flights    !text "data-cloud.flightradar24.com",0
Req_Geo1        !text "GET /v1/search?name=",0
Req_Geo2        !text "&count=1&language=en",0
Req_Fl1         !text "GET /zones/fcgi/feed.js?bounds=",0
Req_Fl2         !text "&gnd=0&vehicles=0&stats=0",0
; Rest of the request (Ultimate): Req_Tail, host name, Req_End
Req_Tail        !text " HTTP/1.0",13,10,"Host: ",0
Req_End         !text 13,10,13,10,0
; Start of the URL (WiC64)
Url_Http        !text "http://",0
; Search patterns (ASCII)
Pat_Name        !text $22,"name",$22,":",$22,0
Pat_Lat         !text $22,"latitude",$22,":",0
Pat_Lon         !text $22,"longitude",$22,":",0

Str_Title_App   !pet "Flight Radar",0

; Definition of app window
; type, bits, xpos, ypos, width, height, address of string in title bar, address of wnd proc
Wnd_FlightRadar !byte WT_FLIGHTRADAR, %00100001, 1, 1, LINE_LEN + 4, LIST_Y + ROWS + 5
                !byte <Str_Title_App, >Str_Title_App
                !byte <FR_WndProc, >FR_WndProc
; Followed by control definitions (necessary for call CreateWindowEx)
; type, xpos, ypos, width, height, control string (null terminated)
; (MAC: Init moves the upper controls up and adds a line to the list;
; the status line below the list stays in place)
                ;0
                !byte CT_MENUBAR, <FRMenubar, >FRMenubar, 0, 0
                !pet 0
                ;1
                !byte CT_LABEL, 1, 1, 6, 1
                !pet "Place:",0
                ;2 (CTRL_EDIT)
                !byte CT_EDIT_SL, 7, 0, PLACE_LEN + 3, 3
                !pet 0
                ;3 (CTRL_BUTTON)
                !byte CT_BUTTON, 29, 0, 8, 3
                !pet "Search",0
                ;4
                !byte CT_LABEL, 1, LIST_Y + ROWS + 1, TEXT_LEN, 1
StatusText      !pet "Enter place"
                !fill TEXT_LEN - (* - StatusText)," "
                !byte 0
                ;5 (CTRL_HEADER)
                !byte CT_FR_HEADER, 1, LIST_Y - 2, LINE_LEN + 2, 1
                !pet 0
                ;6 (CTRL_LIST): the shown lines of the flight table
                !byte CT_LISTBOX, 1, LIST_Y-1, LINE_LEN + 2, ROWS + 2
                !pet 0
                ;7 (CTRL_MODE_NAME)
                !byte CT_RADIOBUTTONGROUP, 1, 3, 6, 1
                !pet 0
                ;8 (CTRL_MODE_COORDS)
                !byte CT_RADIOBUTTONGROUP, 9, 3, 13, 1
                !pet 0
                ; closing zero byte
                !byte 0

; Status texts (at most TEXT_LEN chars)
Msg_EnterPlace  !pet "Please enter a place",0
Msg_HintName    !pet "Enter place",0
Msg_HintCoords  !pet "Enter lat,lon",0
Msg_BadCoords   !pet "Invalid coordinates",0
Msg_Search      !pet "Searching for place...",0
Msg_NotFound    !pet "Place not found",0
Msg_Load        !pet "Loading flights...",0
Msg_NetError    !pet "No connection (UCI/WiC64)",0
Msg_NoData      !pet "No data received",0
Txt_Km          !pet " km",0
Txt_Search      !pet " Search ",0

; Message boxes
Str_Mess_Help   !pet "CRSR left/right:",$1c,"more columns",$1c,"CRSR up/down:",$1c,"more rows.",0
Str_Mess_About  !pet "Flight Radar",$1c,"Nearby flights",$1c,"for GUI64",$1c,"Data: Flightradar24",$1c,"Net: Ultimate/WiC64",0

; Definition of menu bar
FRMenubar       !word Menu_FR_Radar, Menu_FR_Help
Str_FRMenubar   !pet "Radar",0,"Help",0
; Radio buttons of the input mode
Str_ModeName    !pet "Name",0
Str_ModeCoords  !pet "Coordinates",0
; Definition of menus
; Format: ID, max_str_len, item_count, StringList
Menu_FR_Radar   !pet ID_MENU_RADAR,14,5,"Refresh",0,"Radius 25 km",0,"Radius 50 km",0,"Radius 100 km",0,"Quit",0
Menu_FR_Help    !pet ID_MENU_HELP,6,2,"Help",0,"About",0

CodeEnd
!zone Init
;----------------------------------------------------------------------
; Start of the app. This code and the chars are used only once: the
; buffers (see below) overwrite them. (GUI64 loads and starts no app
; while one is running.)
;----------------------------------------------------------------------
Init            ldx #<CharList                  ; Register the chars of the
                ldy #>CharList                  ; table header
                lda #NUM_APP_CHARS
                jsr GUI_RegisterChars
                ldx #<CtrlAction                ; Behavior and look of the
                ldy #>CtrlAction                ; table header control
                jsr GUI_SetCtrlActionsRoutine
                ldx #<PaintCtrls
                ldy #>PaintCtrls
                jsr GUI_SetPaintCtrlsRoutine
                ; MAC: the menu bar is not in the window, so its line is
                ; free: the upper controls move one line up, and the table
                ; gets one line more. Its bottom and the status stay put.
                jsr GUI_GetDesign               ; Z=1: WIN, Z=0: MAC
                beq +
                lda #GUI_BLACK_MAC              ; built-in black header edges
                sta HeaderPaintBuf
                sta HeaderPadRight
                ; dec Def_Label+2                 ; (ypos)
                ; dec Def_Edit+2
                ; dec Def_Button+2
                ; dec Def_Header+2
                ; dec Def_List+2
                ; dec Def_ModeName+2
                ; dec Def_ModeCoords+2
                ; inc Def_List+4                  ; (height)
                ; inc Rows
                ; dec WindowStep                  ; one more row of overlap
+               jsr BuildHeader                 ; column titles before
                                                ; the window is first painted
                ldx #<Wnd_FlightRadar           ; Create the window with
                ldy #>Wnd_FlightRadar           ; its controls
                jsr GUI_CreateWindowEx          ;
                ;
                jsr GUI_GetDesign               ; Z=1: WIN, Z=0: MAC
                bne +
                dec WindowPosY                  ; WIN: top line of the screen,
                                                ; so that it ends above the
                                                ; task bar (skip the next one)
                jmp ++
+               ldy #2
                lda #(BIT_CTRL_DBLFRAME_TOP+BIT_CTRL_DBLFRAME_RGT)
                jsr GUI_SelectCtrl_AddBits
                lda #3
                jsr GUI_SelectControl
                lda #(BIT_CTRL_DBLFRAME_TOP+BIT_CTRL_DBLFRAME_RGT+BIT_CTRL_DBLFRAME_LFT)
                sta ControlBits
                dec ControlPosX
                inc ControlWidth
                inc ControlWidth
                ldx #<Txt_Search
                ldy #>Txt_Search
                jsr GUI_SetCtrlString
                jsr GUI_UpdateControl
                dec WindowHeight                ; MAC: the menu bar is not in
++              jsr GUI_UpdateWindow            ; the window
                ; Menu
                jsr GUI_SelectControl0          ; Associate the menu bar
                ldx #<Str_FRMenubar             ; strings with control 0
                ldy #>Str_FRMenubar             ;
                lda #2                          ; 2 strings
                jsr GUI_SetCtrlStringList       ;
                ; Table: the list box shows the lines in RowBuf
                lda #CTRL_LIST
                jsr GUI_SelectControl
                lda #$ff                        ; no line highlighted
                sta ControlHilIndex
                ldx #<RowBuf
                ldy #>RowBuf
                lda Rows
                jsr GUI_SetCtrlStringList
                ; Input mode: name (selected) or coordinates
                lda #CTRL_MODE_NAME
                jsr GUI_SelectControl
                lda #0
                sta ControlHilIndex
                ldx #<Str_ModeName
                ldy #>Str_ModeName
                lda #1
                jsr GUI_SetCtrlStringList
                lda #CTRL_MODE_COORDS
                jsr GUI_SelectControl
                lda #1
                sta ControlHilIndex
                ldx #<Str_ModeCoords
                ldy #>Str_ModeCoords
                lda #1
                jsr GUI_SetCtrlStringList
                ; Place input
                ldx #PLACE_LEN-1                ; preset with DefaultPlace
-               lda #" "                        ; (filled up with spaces)
                sta EditBuf,x
                dex
                bpl -
                ldx #0
-               lda DefaultPlace,x
                beq +
                sta EditBuf,x
                inx
                cpx #PLACE_LEN
                bne -
+               txa
                pha                             ; caret position
                lda #CTRL_EDIT
                jsr GUI_SelectControl
                lda #<Forbidden                 ; chars that would break
                sta ControlIndex+EditSL_Forbidden ; the URL
                lda #>Forbidden
                sta ControlIndex+EditSL_Forbidden+1
                ldx #<EditBuf
                ldy #>EditBuf
                jsr GUI_SetCtrlString
                pla
                ldx #PLACE_LEN
                jsr GUI_SetEditSLInfo
                jmp FocusEdit

; App chars: the inverted letters of the column titles
CharList        !byte $00,$00,$00,$00,$00,$00,$00,$00 ; blank
                !byte $00,$7e,$60,$7c,$60,$60,$60,$00 ; F
                !byte $00,$60,$60,$60,$60,$60,$7e,$00 ; L
                !byte $00,$7e,$18,$18,$18,$18,$7e,$00 ; I
                !byte $00,$3e,$60,$60,$6e,$66,$3e,$00 ; G
                !byte $00,$66,$66,$7e,$66,$66,$66,$00 ; H
                !byte $00,$7e,$18,$18,$18,$18,$18,$00 ; T
                !byte $00,$66,$66,$66,$66,$3c,$18,$00 ; V
                !byte $00,$7e,$60,$7c,$60,$60,$7e,$00 ; E
                !byte $00,$66,$76,$7e,$7e,$6e,$66,$00 ; N
                !byte $00,$78,$6c,$66,$66,$6c,$78,$00 ; D
                !byte $00,$3c,$66,$66,$66,$66,$3c,$00 ; O
                !byte $00,$7c,$66,$66,$7c,$6c,$66,$00 ; R
                !byte $00,$63,$77,$7f,$6b,$63,$63,$00 ; M
                !byte $00,$18,$3c,$66,$66,$7e,$66,$00 ; A
                !byte $00,$3c,$66,$60,$60,$66,$3c,$00 ; C
InitEnd

; Buffers behind the program
RX_SIZE         = $0300
RxBuf           = CodeEnd               ; answer of the geocoding API
RxBufEnd        = (RxBuf + RX_SIZE) & $ff00 ; (page aligned, see UciResult;
                                        ; +1 byte for the end marker)
; The request is sent completely before the answer is received, and the
; flight feed is not buffered, so they share the memory of RxBuf
ReqBuf          = RxBuf                 ; HTTP request (at most 255 bytes)
Rec             = RxBuf                 ; fields of an aircraft
Flights         = Rec + REC_SIZE        ; compact flight records
BuffersEnd      = Flights + MAX_FLIGHTS*CACHE_SIZE
!if (RxBufEnd + 1) > ($d000) {
                !error "RxBuf overlaps $d000"
}
!if (InitEnd) > ($d000) {
                !error "File overlaps $d000"
}
!if (BuffersEnd) > ($d000) {
                !error "Buffers overlap $d000"
}
