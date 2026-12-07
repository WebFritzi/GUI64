; Assemble eight complete Magic Desk ROM banks. Build with Build-MagicDesk.ps1.
; Bank 0: startup/copier and GUI64 ROM helpers. Banks 1..4: GUI64 RAM payload.
; Bank 5: installer/App control. Bank 6: startup/disk/game/Viewer/copy. Bank 7: copy loader.
; The GUI64 engine and its fixed API remain at their existing RAM addresses.

!source "build/krill/symbols.asm"

!ifndef MD_IMAGE_START { !error "Use Build-MagicDesk.ps1" }
!ifndef MD_IMAGE_SIZE  { !error "Use Build-MagicDesk.ps1" }
!ifndef MD_ENTRY       { !error "Use Build-MagicDesk.ps1" }

MD_IMAGE_END = MD_IMAGE_START + MD_IMAGE_SIZE
!if MD_IMAGE_START < $0300 { !error "GUI64 image overlaps boot workspace" }
!if MD_IMAGE_END > $8000 { !error "GUI64 image exceeds the supported RAM copy range" }
!if MD_IMAGE_SIZE < 1 { !error "Empty GUI64 image" }
!if MD_ENTRY < MD_IMAGE_START { !error "GUI64 entry precedes image" }
!if MD_ENTRY >= MD_IMAGE_END { !error "GUI64 entry exceeds image" }

; Physical output order: eight consecutive 8 KiB banks.
; Each bank's visible address range is $8000-$9FFF.
* = $0000

!if * != $0000 { !error "Unexpected output position for ROM bank 0" }
!pseudopc $8000 {
    !ifdef MAC {
        !bin "build/GUI64.mac.bank0.bin"
    } else {
        !bin "build/GUI64.win.bank0.bin"
    }
}
!if * != $2000 { !error "ROM bank 0 must contain exactly 8 KiB" }

!if * != $2000 { !error "Unexpected output position for ROM bank 1" }
!pseudopc $8000 {
                !source "ROMBank1.asm"
}
!if * != $4000 { !error "ROM bank 1 must contain exactly 8 KiB" }

!if * != $4000 { !error "Unexpected output position for ROM bank 2" }
!pseudopc $8000 {
                !source "ROMBank2.asm"
}
!if * != $6000 { !error "ROM bank 2 must contain exactly 8 KiB" }

!if * != $6000 { !error "Unexpected output position for ROM bank 3" }
!pseudopc $8000 {
                !source "ROMBank3.asm"
}
!if * != $8000 { !error "ROM bank 3 must contain exactly 8 KiB" }

!if * != $8000 { !error "Unexpected output position for ROM bank 4" }
!pseudopc $8000 {
                !source "ROMBank4.asm"
}
!if * != $a000 { !error "ROM bank 4 must contain exactly 8 KiB" }

!if * != $a000 { !error "Unexpected output position for ROM bank 5" }
!pseudopc $8000 {
    !ifdef MAC {
        !bin "build/GUI64.mac.bank5.bin"
    } else {
        !bin "build/GUI64.win.bank5.bin"
    }
}
!if * != $c000 { !error "ROM bank 5 must contain exactly 8 KiB" }

!if * != $c000 { !error "Unexpected output position for ROM bank 6" }
!pseudopc $8000 {
    !ifdef MAC {
        !bin "build/GUI64.mac.bank6.bin"
    } else {
        !bin "build/GUI64.win.bank6.bin"
    }
}
!if * != $e000 { !error "ROM bank 6 must contain exactly 8 KiB" }

!if * != $e000 { !error "Unexpected output position for ROM bank 7" }
!pseudopc $8000 {
    !ifdef MAC {
        !bin "build/GUI64.mac.bank7.bin"
    } else {
        !bin "build/GUI64.win.bank7.bin"
    }
}
; ACME's 16-bit program counter wraps after the final bank.
!if * != $0000 { !error "ROM bank 7 must contain exactly 8 KiB" }
