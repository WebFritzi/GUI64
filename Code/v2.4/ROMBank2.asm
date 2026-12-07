; Complete bank 2 at $8000-$9FFF: GUI64 load-image bytes, then free space.
; These bytes are copied to RAM; their execution addresses are in GUI64.asm.
BANK_2_ROMStart = *
MD_Bank2_Offset = 8192
!set MD_Bank2_Count = MD_IMAGE_SIZE - MD_Bank2_Offset
!if MD_Bank2_Count > $2000 { !set MD_Bank2_Count = $2000 }
!if MD_Bank2_Count > 0 {
    !ifdef MAC {
        !bin "build/GUI64.mac.cart.prg", MD_Bank2_Count, MD_Bank2_Offset + 2
    } else {
        !bin "build/GUI64.win.cart.prg", MD_Bank2_Count, MD_Bank2_Offset + 2
    }
}

; --- Free ROM space ---
BANK_2_ROMEnd = *
!if * > $a000 { !error "ROM bank 2 exceeds 8 KiB" }
                !fill $a000 - *, $ff
