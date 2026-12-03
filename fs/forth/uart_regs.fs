\ --- UART
\ --- 32-bit register bitfield accessors

begin-module UART_REGS

bitfield import

$10010000 constant BASE_ADDR


\ SETUP - Setup register
BASE_ADDR $0 + constant SETUP_ADDR

\ -- Address Mask Offset
SETUP_ADDR $ffffff #0 bitfield@ SETUP_BAUD_CLKS@
SETUP_ADDR $ffffff #0 bitfield! SETUP_BAUD_CLKS!

  #434 constant SETUP_BAUD_CLKS_B115200 \ 115200 baud 
  #5208 constant SETUP_BAUD_CLKS_B9600 \ 9600 baud 

SETUP_ADDR $7000000 #24 bitfield@ SETUP_PFT@
SETUP_ADDR $7000000 #24 bitfield! SETUP_PFT!

  #0 constant SETUP_PFT_P_NONE \ No parity 
  #4 constant SETUP_PFT_P_ODD \ Odd Parity 
  #5 constant SETUP_PFT_P_EVEN \ Even Parity 
  #6 constant SETUP_PFT_P_SPC \ Parity bit is a space 
  #7 constant SETUP_PFT_P_MK \ Parity bit is a mark 

SETUP_ADDR $8000000 #27 bitfield@ SETUP_S@
SETUP_ADDR $8000000 #27 bitfield! SETUP_S!

  #0 constant SETUP_S_STOP_1 \ One stop bit 
  #1 constant SETUP_S_STOP_2 \ Two stop bits 

SETUP_ADDR $30000000 #28 bitfield@ SETUP_N@
SETUP_ADDR $30000000 #28 bitfield! SETUP_N!

  #0 constant SETUP_N_BPW_8 \ 8 bits per word 
  #1 constant SETUP_N_BPW_7 \ 7 bits per word 
  #2 constant SETUP_N_BPW_6 \ 6 bits per word 
  #3 constant SETUP_N_BPW_5 \ 5 bits per word 

SETUP_ADDR $40000000 #30 bitfield@ SETUP_H@
SETUP_ADDR $40000000 #30 bitfield! SETUP_H!

  #0 constant SETUP_H_HFL_EN \ Hardware flow control enabled 
  #1 constant SETUP_H_HFL_DIS \ Hardware flow control disabled 


\ FIFO - Rx and Tx FIFO size and status
BASE_ADDR $4 + constant FIFO_ADDR

\ -- Address Mask Offset
FIFO_ADDR $1 #0 bitfield@ FIFO_RX_Z@
FIFO_ADDR $2 #1 bitfield@ FIFO_RX_H@
FIFO_ADDR $ffc #2 bitfield@ FIFO_RX_FILL@
FIFO_ADDR $f000 #12 bitfield@ FIFO_RX_LGLN@
FIFO_ADDR $10000 #16 bitfield@ FIFO_TX_Z@
FIFO_ADDR $20000 #17 bitfield@ FIFO_TX_H@
FIFO_ADDR $ffc0000 #18 bitfield@ FIFO_TX_AVL@
FIFO_ADDR $f0000000 #28 bitfield@ FIFO_TX_LGLN@

\ RXDATA - Rx data register.
BASE_ADDR $8 + constant RXDATA_ADDR

\ -- Address Mask Offset
RXDATA_ADDR $ff #0 bitfield@ RXDATA_RWORD@
RXDATA_ADDR $100 #8 bitfield@ RXDATA_S@

  #0 constant RXDATA_S_RWORD_VALID \ RWORD is valid. 
  #1 constant RXDATA_S_RWORD_INVALID \ RWORD is invalid. 

RXDATA_ADDR $200 #9 bitfield@ RXDATA_P@
RXDATA_ADDR $200 #9 bitfield! RXDATA_P!
RXDATA_ADDR $400 #10 bitfield@ RXDATA_F@
RXDATA_ADDR $400 #10 bitfield! RXDATA_F!
RXDATA_ADDR $800 #11 bitfield@ RXDATA_B@
RXDATA_ADDR $800 #11 bitfield! RXDATA_B!
RXDATA_ADDR $1000 #12 bitfield@ RXDATA_E@
RXDATA_ADDR $1000 #12 bitfield! RXDATA_E!

\ TXDATA - Tx data register.
BASE_ADDR $c + constant TXDATA_ADDR

\ -- Address Mask Offset
TXDATA_ADDR $ff #0 bitfield@ TXDATA_TWORD@
TXDATA_ADDR $ff #0 bitfield! TXDATA_TWORD!
TXDATA_ADDR $100 #8 bitfield@ TXDATA_S@
TXDATA_ADDR $200 #9 bitfield@ TXDATA_B@
TXDATA_ADDR $200 #9 bitfield! TXDATA_B!
TXDATA_ADDR $1000 #12 bitfield@ TXDATA_E@
TXDATA_ADDR $1000 #12 bitfield! TXDATA_E!
TXDATA_ADDR $2000 #13 bitfield@ TXDATA_Z@
TXDATA_ADDR $4000 #14 bitfield@ TXDATA_H@
TXDATA_ADDR $8000 #15 bitfield@ TXDATA_R@

\ ISR - Interrupt status register
BASE_ADDR $10 + constant ISR_ADDR

\ -- Address Mask Offset
ISR_ADDR $1 #0 bitfield@ ISR_RX_DATA_AVL@
ISR_ADDR $1 #0 bitfield! ISR_RX_DATA_AVL!
ISR_ADDR $2 #1 bitfield@ ISR_RX_FIFO_HALF_FULL@
ISR_ADDR $2 #1 bitfield! ISR_RX_FIFO_HALF_FULL!
ISR_ADDR $4 #2 bitfield@ ISR_TX_FIFO_EMPTY@
ISR_ADDR $4 #2 bitfield! ISR_TX_FIFO_EMPTY!
ISR_ADDR $8 #3 bitfield@ ISR_TX_FIFO_HALF_EMPTY@
ISR_ADDR $8 #3 bitfield! ISR_TX_FIFO_HALF_EMPTY!

\ IEN - Interrupt enable register
BASE_ADDR $14 + constant IEN_ADDR

\ -- Address Mask Offset
IEN_ADDR $1 #0 bitfield@ IEN_RX_DATA_AVL@
IEN_ADDR $1 #0 bitfield! IEN_RX_DATA_AVL!
IEN_ADDR $2 #1 bitfield@ IEN_RX_FIFO_HALF_FULL@
IEN_ADDR $2 #1 bitfield! IEN_RX_FIFO_HALF_FULL!
IEN_ADDR $4 #2 bitfield@ IEN_TX_FIFO_EMPTY@
IEN_ADDR $4 #2 bitfield! IEN_TX_FIFO_EMPTY!
IEN_ADDR $8 #3 bitfield@ IEN_TX_FIFO_HALF_EMPTY@
IEN_ADDR $8 #3 bitfield! IEN_TX_FIFO_HALF_EMPTY!

end-module
