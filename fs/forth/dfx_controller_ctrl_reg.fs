\ --- DFX_CTRL
\ --- 32-bit register bitfield accessors

begin-module DFX_CTRL_REGS

bitfield import

$10000400 constant BASE_ADDR


\ CONTROL - Control register.
BASE_ADDR $0 + constant CONTROL_ADDR

\ -- Address Mask Offset
CONTROL_ADDR $ff #0 bitfield@ CONTROL_CMD@
CONTROL_ADDR $ff #0 bitfield! CONTROL_CMD!

  #0 constant CONTROL_CMD_SHUTDOWN \ Shutdown. 
  #1 constant CONTROL_CMD_RESTART_NO_STAT \ Restart without status. 
  #2 constant CONTROL_CMD_RESTART_STAT \ Restart with status. 
  #3 constant CONTROL_CMD_PROCEED \ Proceed. 
  #4 constant CONTROL_CMD_USR_CTRL \ Proceed. 

CONTROL_ADDR $ff00 #8 bitfield@ CONTROL_BYTE@
CONTROL_ADDR $ff00 #8 bitfield! CONTROL_BYTE!
CONTROL_ADDR $ffff0000 #16 bitfield@ CONTROL_HALFWORD@
CONTROL_ADDR $ffff0000 #16 bitfield! CONTROL_HALFWORD!

end-module
