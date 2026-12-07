; Complete bank 7 at $8000-$9FFF: copy-specific Krill installer and drive code.
BANK_7_ROMStart = *
                !bin "build/krill/copy-bank.bin"

; --- Free ROM space ---
BANK_7_ROMEnd = *
!if * > $a000 { !error "ROM bank 7 exceeds 8 KiB" }
                !fill $a000 - *, $ff
