; Complete bank 4 at $8000-$9FFF: GUI64 load-image bytes, then free space.
; These bytes are copied to RAM; their execution addresses are in GUI64.asm.
BANK_4_ROMStart = *
MD_Bank4_Offset = 24576
!set MD_Bank4_Count = MD_IMAGE_SIZE - MD_Bank4_Offset
!if MD_Bank4_Count > $2000 { !set MD_Bank4_Count = $2000 }
!if MD_Bank4_Count > 0 {
    !ifdef MAC {
        !bin "build/GUI64.mac.cart.prg", MD_Bank4_Count, MD_Bank4_Offset + 2
    } else {
        !bin "build/GUI64.win.cart.prg", MD_Bank4_Count, MD_Bank4_Offset + 2
    }
}

; --- Free ROM space ---
BANK_4_ROMEnd = *
!if * > $a000 { !error "ROM bank 4 exceeds 8 KiB" }
                !fill $a000 - *, $ff
