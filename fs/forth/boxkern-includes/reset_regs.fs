\ --- RESET
\ --- 32-bit register bitfield accessors

begin-module RESET_REGS

bitfield import

$100000d0 constant BASE_ADDR


\ CONTROL - Reset control register
BASE_ADDR $0 + constant CONTROL_ADDR

\ -- Address Mask Offset
CONTROL_ADDR $7 #0 bitfield@ CONTROL_CTRL@
CONTROL_ADDR $7 #0 bitfield! CONTROL_CTRL!

  #1 constant CONTROL_CTRL_NDM_RESET \ Non-debug module reset 
  #2 constant CONTROL_CTRL_DM_RESET \ Debug module reset 
  #4 constant CONTROL_CTRL_USB_RESET \ Debug module reset 


\ REASON - Reset reason register
BASE_ADDR $4 + constant REASON_ADDR

\ -- Address Mask Offset
REASON_ADDR $1 #0 bitfield@ REASON_POR@
REASON_ADDR $2 #1 bitfield@ REASON_SW_NDM@
REASON_ADDR $4 #2 bitfield@ REASON_SW_DM@
REASON_ADDR $8 #3 bitfield@ REASON_NDM@
REASON_ADDR $10 #4 bitfield@ REASON_EXT@
REASON_ADDR $20 #5 bitfield@ REASON_SW_USB@

end-module
