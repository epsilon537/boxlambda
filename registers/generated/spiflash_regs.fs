\ --- SPIFLASH
\ --- 32-bit register bitfield accessors

begin-module SPIFLASH_REGS

bitfield import

$100000c0 constant BASE_ADDR


\ CTRL - SPIFlash Control Register
BASE_ADDR $0 + constant CTRL_ADDR

\ -- Address Mask Offset
CTRL_ADDR $ff #0 bitfield@ CTRL_DATA@
CTRL_ADDR $ff #0 bitfield! CTRL_DATA!
CTRL_ADDR $100 #8 bitfield@ CTRL_CS_N@
CTRL_ADDR $100 #8 bitfield! CTRL_CS_N!

end-module
