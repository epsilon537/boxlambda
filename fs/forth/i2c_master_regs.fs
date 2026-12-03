\ --- I2C_MASTER
\ --- 32-bit register bitfield accessors

begin-module I2C_MASTER_REGS

bitfield import

$10000200 constant BASE_ADDR


\ CMD - I2C master command register
BASE_ADDR $0 + constant CMD_ADDR

\ -- Address Mask Offset
CMD_ADDR $ff #0 bitfield@ CMD_NUM_BYTES@
CMD_ADDR $ff #0 bitfield! CMD_NUM_BYTES!
CMD_ADDR $ff00 #8 bitfield@ CMD_START_ADDR@
CMD_ADDR $ff00 #8 bitfield! CMD_START_ADDR!
CMD_ADDR $10000 #16 bitfield@ CMD_RD_N_WR@
CMD_ADDR $10000 #16 bitfield! CMD_RD_N_WR!
CMD_ADDR $fe0000 #17 bitfield@ CMD_SLAVE_ADDR@
CMD_ADDR $fe0000 #17 bitfield! CMD_SLAVE_ADDR!
CMD_ADDR $40000000 #30 bitfield@ CMD_ERR@
CMD_ADDR $80000000 #31 bitfield@ CMD_BUSY@

\ SPD - Speed register
BASE_ADDR $4 + constant SPD_ADDR

\ -- Address Mask Offset
SPD_ADDR $fffff #0 bitfield@ SPD_VALUE@
SPD_ADDR $fffff #0 bitfield! SPD_VALUE!

\ ISR - Interrupt Status Register
BASE_ADDR $8 + constant ISR_ADDR

\ -- Address Mask Offset
ISR_ADDR $1 #0 bitfield@ ISR_BUSY@
ISR_ADDR $1 #0 bitfield! ISR_BUSY!

\ IEN - Interrupt Enable Register
BASE_ADDR $c + constant IEN_ADDR

\ -- Address Mask Offset
IEN_ADDR $1 #0 bitfield@ IEN_BUSY@
IEN_ADDR $1 #0 bitfield! IEN_BUSY!

end-module
