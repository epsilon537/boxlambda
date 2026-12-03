\ --- GPIO
\ --- 32-bit register bitfield accessors

begin-module GPIO_REGS

bitfield import

$10000100 constant BASE_ADDR


\ RGPIO_IN - Latched value of general-purpose input pins.
BASE_ADDR $0 + constant RGPIO_IN_ADDR

\ -- Address Mask Offset
RGPIO_IN_ADDR $ffffffff #0 bitfield@ RGPIO_IN_PINS@

\ RGPIO_OUT - General-purpose output pin values.
BASE_ADDR $4 + constant RGPIO_OUT_ADDR

\ -- Address Mask Offset
RGPIO_OUT_ADDR $ffffffff #0 bitfield@ RGPIO_OUT_PINS@
RGPIO_OUT_ADDR $ffffffff #0 bitfield! RGPIO_OUT_PINS!

\ RGPIO_OE - General-purpose pins output enables.
BASE_ADDR $8 + constant RGPIO_OE_ADDR

\ -- Address Mask Offset
RGPIO_OE_ADDR $ffffffff #0 bitfield@ RGPIO_OE_PINS@
RGPIO_OE_ADDR $ffffffff #0 bitfield! RGPIO_OE_PINS!

\ RGPIO_INTE - General-purpose pin interrupt enables.
BASE_ADDR $c + constant RGPIO_INTE_ADDR

\ -- Address Mask Offset
RGPIO_INTE_ADDR $ffffffff #0 bitfield@ RGPIO_INTE_PINS@
RGPIO_INTE_ADDR $ffffffff #0 bitfield! RGPIO_INTE_PINS!

\ RGPIO_PTRIG - Trigger IRQ on positive edge.
BASE_ADDR $10 + constant RGPIO_PTRIG_ADDR

\ -- Address Mask Offset
RGPIO_PTRIG_ADDR $ffffffff #0 bitfield@ RGPIO_PTRIG_PINS@
RGPIO_PTRIG_ADDR $ffffffff #0 bitfield! RGPIO_PTRIG_PINS!

\ RGPIO_CTRL_STATUS - GPIO control and status register
BASE_ADDR $18 + constant RGPIO_CTRL_STATUS_ADDR

\ -- Address Mask Offset
RGPIO_CTRL_STATUS_ADDR $1 #0 bitfield@ RGPIO_CTRL_STATUS_INTE@
RGPIO_CTRL_STATUS_ADDR $1 #0 bitfield! RGPIO_CTRL_STATUS_INTE!
RGPIO_CTRL_STATUS_ADDR $2 #1 bitfield@ RGPIO_CTRL_STATUS_INTS@

\ RGPIO_INTS - GPIO interrupt status register.
BASE_ADDR $1c + constant RGPIO_INTS_ADDR

\ -- Address Mask Offset
RGPIO_INTS_ADDR $ffffffff #0 bitfield@ RGPIO_INTS_PINS@
RGPIO_INTS_ADDR $ffffffff #0 bitfield! RGPIO_INTS_PINS!

\ RGPIO_ECLK - Latch on gp_clk input signal.
BASE_ADDR $20 + constant RGPIO_ECLK_ADDR

\ -- Address Mask Offset
RGPIO_ECLK_ADDR $ffffffff #0 bitfield@ RGPIO_ECLK_PINS@
RGPIO_ECLK_ADDR $ffffffff #0 bitfield! RGPIO_ECLK_PINS!

\ RGPIO_NEC - Latch on gp_clk negative edge. Relevant only if RGPIO_ECLK is set.
BASE_ADDR $24 + constant RGPIO_NEC_ADDR

\ -- Address Mask Offset
RGPIO_NEC_ADDR $ffffffff #0 bitfield@ RGPIO_NEC_PINS@
RGPIO_NEC_ADDR $ffffffff #0 bitfield! RGPIO_NEC_PINS!

end-module
