\ --- SDSPI
\ --- 32-bit register bitfield accessors

begin-module SDSPI_REGS

bitfield import

$10000020 constant BASE_ADDR


\ CMD - Command and status register
BASE_ADDR $0 + constant CMD_ADDR

\ -- Address Mask Offset
CMD_ADDR $ff #0 bitfield@ CMD_R1_CMD@
CMD_ADDR $ff #0 bitfield! CMD_R1_CMD!
CMD_ADDR $300 #8 bitfield@ CMD_ERESP@
CMD_ADDR $300 #8 bitfield! CMD_ERESP!

  #0 constant CMD_ERESP_R1_RESP \ Expect R1 response. 
  #1 constant CMD_ERESP_R1B_RESP \ Expect R1b response. 
  #2 constant CMD_ERESP_R2_R3_R7 \ Expect R2, R3, R7 32-bit response. 

CMD_ADDR $400 #10 bitfield@ CMD_WR@
CMD_ADDR $400 #10 bitfield! CMD_WR!
CMD_ADDR $800 #11 bitfield@ CMD_F@
CMD_ADDR $800 #11 bitfield! CMD_F!
CMD_ADDR $1000 #12 bitfield@ CMD_SEL@
CMD_ADDR $1000 #12 bitfield! CMD_SEL!
CMD_ADDR $4000 #14 bitfield@ CMD_BUSY@
CMD_ADDR $8000 #15 bitfield@ CMD_ERR@
CMD_ADDR $8000 #15 bitfield! CMD_ERR!
CMD_ADDR $40000 #18 bitfield@ CMD_REM@
CMD_ADDR $40000 #18 bitfield! CMD_REM!
CMD_ADDR $80000 #19 bitfield@ CMD_P@

\ DAT - Return data/argument register
BASE_ADDR $4 + constant DAT_ADDR

\ -- Address Mask Offset
DAT_ADDR $ffffffff #0 bitfield@ DAT_VALUE@
DAT_ADDR $ffffffff #0 bitfield! DAT_VALUE!

\ FIFO_0 - 128 word FIFO[0] data
BASE_ADDR $8 + constant FIFO_0_ADDR

\ -- Address Mask Offset
FIFO_0_ADDR $ffffffff #0 bitfield@ FIFO_0_VALUE@
FIFO_0_ADDR $ffffffff #0 bitfield! FIFO_0_VALUE!

\ FIFO_1 - 128 word FIFO[1] data
BASE_ADDR $c + constant FIFO_1_ADDR

\ -- Address Mask Offset
FIFO_1_ADDR $ffffffff #0 bitfield@ FIFO_1_VALUE@
FIFO_1_ADDR $ffffffff #0 bitfield! FIFO_1_VALUE!

\ ISR - Interrupt status register
BASE_ADDR $10 + constant ISR_ADDR

\ -- Address Mask Offset
ISR_ADDR $1 #0 bitfield@ ISR_BUSY@
ISR_ADDR $1 #0 bitfield! ISR_BUSY!
ISR_ADDR $2 #1 bitfield@ ISR_CARD_REMOVED@
ISR_ADDR $2 #1 bitfield! ISR_CARD_REMOVED!

\ IEN - Interrupt enable register
BASE_ADDR $14 + constant IEN_ADDR

\ -- Address Mask Offset
IEN_ADDR $1 #0 bitfield@ IEN_BUSY@
IEN_ADDR $1 #0 bitfield! IEN_BUSY!
IEN_ADDR $2 #1 bitfield@ IEN_CARD_REMOVED@
IEN_ADDR $2 #1 bitfield! IEN_CARD_REMOVED!

end-module
