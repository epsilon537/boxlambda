\ --- MTIMER
\ --- 32-bit register bitfield accessors

begin-module MTIMER_REGS

bitfield import

$10020000 constant BASE_ADDR


\ MTIME - Machine-level time counter, low word.
BASE_ADDR $0 + constant MTIME_ADDR

\ -- Address Mask Offset
MTIME_ADDR $ffffffff #0 bitfield@ MTIME_VALUE@
MTIME_ADDR $ffffffff #0 bitfield! MTIME_VALUE!

\ MTIMEH - Machine-level time counter, high word.
BASE_ADDR $4 + constant MTIMEH_ADDR

\ -- Address Mask Offset
MTIMEH_ADDR $ffffffff #0 bitfield@ MTIMEH_VALUE@
MTIMEH_ADDR $ffffffff #0 bitfield! MTIMEH_VALUE!

\ MTIMECMP - Machine-level time compare, low word.
BASE_ADDR $8 + constant MTIMECMP_ADDR

\ -- Address Mask Offset
MTIMECMP_ADDR $ffffffff #0 bitfield@ MTIMECMP_VALUE@
MTIMECMP_ADDR $ffffffff #0 bitfield! MTIMECMP_VALUE!

\ MTIMECMPH - Machine-level time compare, high word.
BASE_ADDR $c + constant MTIMECMPH_ADDR

\ -- Address Mask Offset
MTIMECMPH_ADDR $ffffffff #0 bitfield@ MTIMECMPH_VALUE@
MTIMECMPH_ADDR $ffffffff #0 bitfield! MTIMECMPH_VALUE!

\ MTIMEBLK - Blocking time compare register.
BASE_ADDR $10 + constant MTIMEBLK_ADDR

\ -- Address Mask Offset
MTIMEBLK_ADDR $ff #0 bitfield@ MTIMEBLK_VALUE@
MTIMEBLK_ADDR $ff #0 bitfield! MTIMEBLK_VALUE!

end-module
