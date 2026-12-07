; Copy-only 1541/1571/1581 overlays. Normal drive images and the C64 core stay unchanged.
; Records are bank offset, byte count, payload. Build-Krill applies them to bank 7.
; The serial/GCR timing loops are not patched. No C64 RAM contains this code.
!source "build/krill/copy-drive-symbols.asm"
!cpu 6510
* = 0
 !word mdCopyImage-$8000-mdCopyBase+(mdCopyHash)
 !word PatchEnd0-PatchData0
PatchData0
 !pseudopc mdCopyHash {
                ldy $ef
                jmp mdCopyLoad
EOFEntry
                lda #1
                sta EndFlag+1
                jmp SourcePark
 !if * > mdCopyHashEnd { !error "Copy hash overlay too large" }
 }
PatchEnd0
 !word mdCopyImage-$8000-mdCopyBase+(mdCopyFind)
 !word PatchEnd1-PatchData1
PatchData1
 !pseudopc mdCopyFind {
SourceResume
EndFlag         lda #0
                beq SourcePort
                jmp mdCopyUninstall
SourcePort      lda #$13
                sta $1800
SourceX         ldx #0
SourceY         ldy #0
                jmp mdCopyWait+3
SourcePark      sei
                stx SourceX+1
                lda $1800
                sta SourcePort+1
                sty SourceY+1
                lda #2
                sta ParkData+1
                lda #0
                sta EdgeCount+1
                lda $1800
                and #$84
                sta Last+1
ParkLoop        lda $1800
                tax
                and #$80
                beq +
                lda #$10
ParkData
+               ora #2
                sta $1800
                txa
                and #$84
Last            cmp #0
                beq ParkStable
                sta Sample+1
                eor Last+1
                cmp #$80
                bne ParkReset
                inc EdgeCount+1
EdgeCount       lda #0
                cmp #4
                bcc ParkNext
Sample          lda #0
                and #4
                beq ParkRelease
                jmp SourceResume
ParkRelease     lda #0
                sta ParkData+1
                sta EdgeCount+1
                lda Sample+1
                jmp ParkNextNoPop
ParkReset       lda #0
                sta EdgeCount+1
ParkNext        lda Sample+1
ParkNextNoPop   sta Last+1
                jmp ParkLoop
ParkStable      beq ParkLoop
!fill mdCopyFindEnd-*,0
LoadStart
                ldx $f0
                dex
                stx $76
                jmp mdCopyHash
 !if * != mdCopyLoad { !error "Copy open overlay size differs" }
 }
PatchEnd1
 !word mdCopyImage-$8000-mdCopyBase+(mdCopyWait)
 !word PatchEnd2-PatchData2
PatchData2
 !pseudopc mdCopyWait {
 jmp BatchWait
NativeWait
 lda #4
 bit $1800
 bmi NativeWait
 bne mdCopyClose
 stx $1c05
 jmp mdCopyWaitEnd
 !if * > mdCopyWaitEnd { !error "Copy wait overlay too large" }
 }
PatchEnd2
 !word mdCopyImage-$8000-mdCopyBase+(mdCopyOpen)
 !word PatchEnd3-PatchData3
PatchData3
 !pseudopc mdCopyOpen {
 jmp mdCopyFindEnd
 nop
 }
PatchEnd3
 !word mdCopyImage-$8000-mdCopyBase+(mdCopySpec)
 !word PatchEnd4-PatchData4
PatchData4
 !pseudopc mdCopySpec {
 rts
Ordered
 ldx $5c
 lda $ef,x
 and #$1f
 sta $54
 clc
 adc $5e
 cmp $70
 beq Accept
 jmp mdCopyBlockLoop
Accept
 sec
 ldx $5c
 jmp mdCopyServe+3
InitCount
 sta $29
 sta $70
 lda #1
 sta $74
 sta CopyCancelEnabled+1
 lda #0
 ldy $ef
 jmp mdCopyLoad+4
NextTrackCount
 lda $70
 ldy $ee
 jmp mdCopyLoad+4
; Empty raw files have no block bytes. Send the regular EOF status instead
; of the stock last-block size $FF, which aliases FILE_NOT_FOUND in the core.
CopyControl
 ldy <mdCopyLinkTrack
 bne CopyNormalControl
 lda <mdCopyLinkSector
 cmp #1
 bne CopyNormalControl
 lda #0
 sta $ee
 tay
 jmp mdCopyEOF
CopyNormalControl
 lda #1
 ldx #1
 ldy #0
 jmp mdCopyControl+4
CopyReadCheck
CopyCancelEnabled
 lda #0
 beq CopyReadContinue
 bit $1800
 bmi CopyReadContinue
 jmp mdCopyUninstall ; host released ATN to abort a stalled disk read
CopyReadContinue
 lax $30
 sta $5c
 jmp mdCopyScan+4
BatchWait
                dec BatchLeft
                beq BatchPause
                jmp NativeWait
BatchPause      lda #20
                sta BatchLeft
                jmp SourcePark
BatchLeft       !byte 1 ; first packet parks, then one pause per 20 packets
 !if * > mdCopyHash { !error "Copy ordered overlay too large" }
 }
PatchEnd4
 !word mdCopyImage-$8000-mdCopyBase+(mdCopyServe)
 !word PatchEnd5-PatchData5
PatchData5
 !pseudopc mdCopyServe {
 jmp Ordered
 }
PatchEnd5
 !word mdCopyImage-$8000-mdCopyBase+(mdCopyLoad)
 !word PatchEnd6-PatchData6
PatchData6
 !pseudopc mdCopyLoad {
 jmp InitCount
 nop
 }
PatchEnd6
 !word mdCopyImage-$8000-mdCopyBase+(mdCopyInc)
 !word PatchEnd7-PatchData7
PatchData7
 !pseudopc mdCopyInc {
 inc $70
 }
PatchEnd7
 !word mdCopyImage-$8000-mdCopyBase+(mdCopyControl)
 !word PatchEnd8-PatchData8
PatchData8
 !pseudopc mdCopyControl {
 jmp CopyControl
 nop
 }
PatchEnd8
 !word mdCopyImage-$8000-mdCopyBase+(mdCopyFirst)
 !word PatchEnd9-PatchData9
PatchData9
 !pseudopc mdCopyFirst {
 nop
 nop
 nop
 nop
 }
PatchEnd9
 !word mdCopyImage-$8000-mdCopyBase+(mdCopyNext)
 !word PatchEnd10-PatchData10
PatchData10
 !pseudopc mdCopyNext {
 jmp NextTrackCount
 nop
 nop
 }
PatchEnd10
 !word mdCopyImage-$8000-mdCopyBase+(mdCopyCache)
 !word PatchEnd11-PatchData11
PatchData11
 !pseudopc mdCopyCache {
 jmp EOFEntry
 }
PatchEnd11
 !word mdCopyImage-$8000-mdCopyBase+mdCopyScan
 !word CopyScanEnd-CopyScanData
CopyScanData
 !pseudopc mdCopyScan {
 jmp CopyReadCheck
 nop
 }
CopyScanEnd
; The native serial/GCR loops stay intact. The 1571 follows sector links in
; order, because a copied file cannot be written in speculative block order.
!macro CopyPark .port, .mirror, .endflag, .uninstall {
; The packet header is already stored. The native sender reinitializes A/X/Y
; and its watchdog on return; the transfer timing loops stay unchanged.
                sei
                lda .port
                sta .restore+1
                lda #2
                sta .data+1
                lda #0
                sta .edges+1
                lda .port
                and #$84
                sta .last+1
.loop           lda .port
                tax
                and #$80
                beq +
                lda #.mirror
.data
+               ora #2
                sta .port
                txa
                and #$84
.last           cmp #0
                beq .loop
                sta .sample+1
                eor .last+1
                cmp #$80
                bne .reset
                inc .edges+1
.edges          lda #0
                cmp #4
                bcc .next
.sample         lda #0
                and #4
                bne .resume
                lda #0
                sta .data+1
.reset          lda #0
                sta .edges+1
.next           lda .sample+1
                sta .last+1
                jmp .loop
.resume         lda .endflag
                beq .restore
                jmp .uninstall
.restore        lda #0
                sta .port
                rts
}

 !word mdCopy71Image-$8000-mdCopy71Base+mdCopy71Load
 !word C71LoadEnd-C71LoadData
C71LoadData
 !pseudopc mdCopy71Load {
                bcc +
                lda #$ff
                bne C71Status
+               sta C71Sector+1
                sty C71Track+1
C71Read
                bit $1800
                bpl C71Abort
C71Sector       lda #0
C71Track        ldy #0
                jsr mdCopy71GetBlock
                bcs C71Read
                lda <mdCopy71LinkTrack
                sta C71NextTrack+1
                lda <mdCopy71LinkSector
                sta C71NextSector+1
                ldx #2
                ldy #$ff
                lda C71NextTrack+1
                bne C71Full
                inx
                ldy <mdCopy71LinkSector
                cpy #1
                beq C71EOF
                lda #0
                sec
                sbc <mdCopy71LinkSector
                jmp C71Header
C71Full
                lda #1 ; only a non-status marker is needed for ordered copying
C71Header       stx $0701
                jsr mdCopy71Send
                bcs C71Abort
C71NextTrack    lda #0
                beq C71EOF
                sta C71Track+1
C71NextSector   lda #0
                sta C71Sector+1
                jmp C71Read
C71EOF          lda #0
C71Status       ldy #0
                jsr mdCopy71Send
                lda #1
                sta C71End
                jmp C71Park
C71Abort        jmp mdCopy71Uninstall
 !if * > mdCopy71LoadEnd { !error "1571 copy loop too large" }
 }
C71LoadEnd
 !word mdCopy71Image-$8000-mdCopy71Base+mdCopy71Park
 !word C71ParkEnd-C71ParkData
C71ParkData
 !pseudopc mdCopy71Park {
C71Prefix       sta $0700
                sty $0b
                dec C71Batch
                bne +
                lda #20
                sta C71Batch
                jsr C71Park
+               jmp mdCopy71Send+5
C71Park         +CopyPark $1800, $10, C71End, mdCopy71Uninstall
C71Batch        !byte 1
C71End          !byte 0
 !if * > mdCopy71ParkEnd { !error "1571 copy park too large" }
 }
C71ParkEnd
 !word mdCopy71Image-$8000-mdCopy71Base+mdCopy71NoCache
 !word 3
                !byte $ea,$ea,$ea
 !word mdCopy71Image-$8000-mdCopy71Base+mdCopy71Send
 !word 5
 !pseudopc mdCopy71Send {
                jmp C71Prefix
                nop
                nop
 }

; The 1581 already reads sequentially. Bypass its directory hash lookup with
; the exact track/sector obtained through DOS, and use that space for parking.
 !word mdCopy81Image-$8000-mdCopy81Base+mdCopy81Find
 !word C81FindEnd-C81FindData
C81FindData
 !pseudopc mdCopy81Find {
                ldy mdCopy81Filename+1
                dey
                lda mdCopy81Filename
                jmp mdCopy81Start
C81BatchCall    dec C81Batch
                bne +
                lda #20
                sta C81Batch
                jsr C81Park
+               jmp mdCopy81Watchdog
C81EmptyCheck   cmp #0
                bne C81NotEmpty
                cpy #1
                bne C81NotEmpty
                clc
                jmp C81EOF
C81NotEmpty     cmp #0
                pha
                beq +
                ldy #$ff
+               jmp mdCopy81Header
C81ReadAttempt  bit $4001
                bmi +
                jmp mdCopy81Uninstall
+               jmp mdCopy81ReadBlock
C81Park         +CopyPark $4001, 0, C81End, mdCopy81Uninstall
C81Batch        !byte 1
C81End          !byte 0
 !if * > mdCopy81FindEnd { !error "1581 copy park too large" }
 }
C81FindEnd
 !word mdCopy81Image-$8000-mdCopy81Base+mdCopy81Count
 !word 2
                !byte $a9,1 ; never let an 8-bit block counter alias EOF/$FF
 !word mdCopy81Image-$8000-mdCopy81Base+mdCopy81Changed
 !word 8
                !fill 8,$ea ; removed directory-cache flag lives in the park overlay
 !word mdCopy81Image-$8000-mdCopy81Base+mdCopy81ReadChanged
 !word 8
                !fill 8,$ea
 !word mdCopy81Image-$8000-mdCopy81Base+mdCopy81Batch
 !word 3
                !byte $20
                !word C81BatchCall
 !word mdCopy81Image-$8000-mdCopy81Base+mdCopy81ReadWait
 !word 3
                !byte $20
                !word C81ReadAttempt
 !word mdCopy81Image-$8000-mdCopy81Base+mdCopy81Empty
 !word 3
                !byte $4c
                !word C81EmptyCheck
 !word mdCopy81Image-$8000-mdCopy81Base+mdCopy81EOF
 !word C81EOFEnd-C81EOFData
C81EOFData
 !pseudopc mdCopy81EOF {
C81EOF          jsr mdCopy81Send
                lda #1
                sta C81End
                jmp C81Park
 !if * > mdCopy81Closed { !error "1581 EOF overlay too large" }
 !fill mdCopy81Closed-*, $ea
                jmp mdCopy81Uninstall
 !if * > mdCopy81EOFEnd { !error "1581 EOF overlay reaches timer setup" }
 }
C81EOFEnd
 !word $ffff,0
