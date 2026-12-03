\ --- DFX
\ --- 32-bit register bitfield accessors

begin-module DFX_REGS

bitfield import

$10000400 constant BASE_ADDR


\ DFX STATUS - Status register.
BASE_ADDR $0 + constant DFX STATUS_ADDR

\ -- Address Mask Offset
DFX STATUS_ADDR $7 #0 bitfield@ DFX STATUS_STATE@

  #0 constant DFX STATUS_STATE_VS_EMPTY \ Virtual socket empty. 
  #1 constant DFX STATUS_STATE_HW_SHUTDOWN \ Hardware shutdown step. 
  #2 constant DFX STATUS_STATE_SW_SHUTDOWN \ Executing software shutdown step. 
  #4 constant DFX STATUS_STATE_LOADING \ Loading the new reconfigurable module. 
  #5 constant DFX STATUS_STATE_SW_STARTUP \ Executing software startup step. 
  #6 constant DFX STATUS_STATE_RM_RESET \ Executing reconfigurable module reset step. 
  #7 constant DFX STATUS_STATE_VS_FULL \ Virtual Socket is full. 

DFX STATUS_ADDR $78 #3 bitfield@ DFX STATUS_ERR@

  #0 constant DFX STATUS_ERR_NO_ERR \ No error. 
  #1 constant DFX STATUS_ERR_BAD_CONFIG \ Bad configuration error. 
  #2 constant DFX STATUS_ERR_BS \ Bitstream error. 
  #4 constant DFX STATUS_ERR_FETCH \ Fetch error. 
  #5 constant DFX STATUS_ERR_BS_FETCH \ Bitstream and fetch error. 
  #7 constant DFX STATUS_ERR_BAD_SIZE \ Bad size error. 
  #8 constant DFX STATUS_ERR_BAD_FORMAT \ Bad format error. 
  #15 constant DFX STATUS_ERR_UNKNOWN \ Unknown error. 

DFX STATUS_ADDR $80 #7 bitfield@ DFX STATUS_SHUTDOWN@
DFX STATUS_ADDR $ffff00 #8 bitfield@ DFX STATUS_RM_ID@

\ SW_TRIGGER - Software trigger register.
BASE_ADDR $4 + constant SW_TRIGGER_ADDR

\ -- Address Mask Offset
SW_TRIGGER_ADDR $1 #0 bitfield@ SW_TRIGGER_TRIGGER_ID@
SW_TRIGGER_ADDR $1 #0 bitfield! SW_TRIGGER_TRIGGER_ID!
SW_TRIGGER_ADDR $80000000 #31 bitfield@ SW_TRIGGER_TRIGGER_PENDING@

\ TRIGGER_0 - Trigger 0.
BASE_ADDR $20 + constant TRIGGER_0_ADDR

\ -- Address Mask Offset
TRIGGER_0_ADDR $ffffffff #0 bitfield@ TRIGGER_0_VALUE@
TRIGGER_0_ADDR $ffffffff #0 bitfield! TRIGGER_0_VALUE!

\ TRIGGER_1 - Trigger 1.
BASE_ADDR $24 + constant TRIGGER_1_ADDR

\ -- Address Mask Offset
TRIGGER_1_ADDR $ffffffff #0 bitfield@ TRIGGER_1_VALUE@
TRIGGER_1_ADDR $ffffffff #0 bitfield! TRIGGER_1_VALUE!

\ RM_BS_INDEX_0 - Row number in BS info register bank that holds info about the bitstream for Reconfigurable Module 0.
BASE_ADDR $40 + constant RM_BS_INDEX_0_ADDR

\ -- Address Mask Offset
RM_BS_INDEX_0_ADDR $ffff #0 bitfield@ RM_BS_INDEX_0_INDEX@
RM_BS_INDEX_0_ADDR $ffff #0 bitfield! RM_BS_INDEX_0_INDEX!

\ RM_CONTROL_0 - Control info for Reconfigurable Module 0.
BASE_ADDR $44 + constant RM_CONTROL_0_ADDR

\ -- Address Mask Offset
RM_CONTROL_0_ADDR $3 #0 bitfield@ RM_CONTROL_0_SHUTDOWN_REQUIRED@
RM_CONTROL_0_ADDR $3 #0 bitfield! RM_CONTROL_0_SHUTDOWN_REQUIRED!

  #0 constant RM_CONTROL_0_SHUTDOWN_REQUIRED_NO_SHUTDOWN \ No shutdown required. 
  #1 constant RM_CONTROL_0_SHUTDOWN_REQUIRED_HW_RM \ Hardware Reconfigurable Module shutdown required. 
  #2 constant RM_CONTROL_0_SHUTDOWN_REQUIRED_HW_THEN_SW \ Hardware then software shutdown required. 
  #3 constant RM_CONTROL_0_SHUTDOWN_REQUIRED_SW_THEN_HW \ Software then hardware shutdown required. 

RM_CONTROL_0_ADDR $4 #2 bitfield@ RM_CONTROL_0_STARTUP_REQUIRED@
RM_CONTROL_0_ADDR $4 #2 bitfield! RM_CONTROL_0_STARTUP_REQUIRED!
RM_CONTROL_0_ADDR $18 #3 bitfield@ RM_CONTROL_0_RST_REQUIRED@
RM_CONTROL_0_ADDR $18 #3 bitfield! RM_CONTROL_0_RST_REQUIRED!

  #0 constant RM_CONTROL_0_RST_REQUIRED_NO_RST \ No reset required. 
  #2 constant RM_CONTROL_0_RST_REQUIRED_ACTIVE_LO_RST \ Active low reset required. 
  #3 constant RM_CONTROL_0_RST_REQUIRED_ACTIVE_HI_RST \ Active high reset required. 

RM_CONTROL_0_ADDR $1fe0 #5 bitfield@ RM_CONTROL_0_RST_DURATION@
RM_CONTROL_0_ADDR $1fe0 #5 bitfield! RM_CONTROL_0_RST_DURATION!

\ RM_BS_INDEX_1 - Row number in BS info register bank that holds info about the bitstream for Reconfigurable Module 1.
BASE_ADDR $48 + constant RM_BS_INDEX_1_ADDR

\ -- Address Mask Offset
RM_BS_INDEX_1_ADDR $ffff #0 bitfield@ RM_BS_INDEX_1_INDEX@
RM_BS_INDEX_1_ADDR $ffff #0 bitfield! RM_BS_INDEX_1_INDEX!

\ RM_CONTROL_1 - Control info for Reconfigurable Module 1.
BASE_ADDR $4c + constant RM_CONTROL_1_ADDR

\ -- Address Mask Offset
RM_CONTROL_1_ADDR $3 #0 bitfield@ RM_CONTROL_1_SHUTDOWN_REQUIRED@
RM_CONTROL_1_ADDR $3 #0 bitfield! RM_CONTROL_1_SHUTDOWN_REQUIRED!

  #0 constant RM_CONTROL_1_SHUTDOWN_REQUIRED_NO_SHUTDOWN \ No shutdown required. 
  #1 constant RM_CONTROL_1_SHUTDOWN_REQUIRED_HW_RM \ Hardware Reconfigurable Module shutdown required. 
  #2 constant RM_CONTROL_1_SHUTDOWN_REQUIRED_HW_THEN_SW \ Hardware then software shutdown required. 
  #3 constant RM_CONTROL_1_SHUTDOWN_REQUIRED_SW_THEN_HW \ Software then hardware shutdown required. 

RM_CONTROL_1_ADDR $4 #2 bitfield@ RM_CONTROL_1_STARTUP_REQUIRED@
RM_CONTROL_1_ADDR $4 #2 bitfield! RM_CONTROL_1_STARTUP_REQUIRED!
RM_CONTROL_1_ADDR $18 #3 bitfield@ RM_CONTROL_1_RST_REQUIRED@
RM_CONTROL_1_ADDR $18 #3 bitfield! RM_CONTROL_1_RST_REQUIRED!

  #0 constant RM_CONTROL_1_RST_REQUIRED_NO_RST \ No reset required. 
  #2 constant RM_CONTROL_1_RST_REQUIRED_ACTIVE_LO_RST \ Active low reset required. 
  #3 constant RM_CONTROL_1_RST_REQUIRED_ACTIVE_HI_RST \ Active high reset required. 

RM_CONTROL_1_ADDR $1fe0 #5 bitfield@ RM_CONTROL_1_RST_DURATION@
RM_CONTROL_1_ADDR $1fe0 #5 bitfield! RM_CONTROL_1_RST_DURATION!

\ BS_ID_0 - Bitstream 0 ID.
BASE_ADDR $60 + constant BS_ID_0_ADDR

\ -- Address Mask Offset
BS_ID_0_ADDR $ffffffff #0 bitfield@ BS_ID_0_VALUE@
BS_ID_0_ADDR $ffffffff #0 bitfield! BS_ID_0_VALUE!

\ BS_ADDRESS_0 - Bitstream 0 byte address.
BASE_ADDR $64 + constant BS_ADDRESS_0_ADDR

\ -- Address Mask Offset
BS_ADDRESS_0_ADDR $ffffffff #0 bitfield@ BS_ADDRESS_0_VALUE@
BS_ADDRESS_0_ADDR $ffffffff #0 bitfield! BS_ADDRESS_0_VALUE!

\ BS_SIZE_0 - Bitstream 0 size in bytes.
BASE_ADDR $68 + constant BS_SIZE_0_ADDR

\ -- Address Mask Offset
BS_SIZE_0_ADDR $ffffffff #0 bitfield@ BS_SIZE_0_VALUE@
BS_SIZE_0_ADDR $ffffffff #0 bitfield! BS_SIZE_0_VALUE!

\ BS_ID_1 - Bitstream 1 ID.
BASE_ADDR $70 + constant BS_ID_1_ADDR

\ -- Address Mask Offset
BS_ID_1_ADDR $ffffffff #0 bitfield@ BS_ID_1_VALUE@
BS_ID_1_ADDR $ffffffff #0 bitfield! BS_ID_1_VALUE!

\ BS_ADDRESS_1 - Bitstream 1 byte address.
BASE_ADDR $74 + constant BS_ADDRESS_1_ADDR

\ -- Address Mask Offset
BS_ADDRESS_1_ADDR $ffffffff #0 bitfield@ BS_ADDRESS_1_VALUE@
BS_ADDRESS_1_ADDR $ffffffff #0 bitfield! BS_ADDRESS_1_VALUE!

\ BS_SIZE_1 - Bitstream 1 size in bytes.
BASE_ADDR $78 + constant BS_SIZE_1_ADDR

\ -- Address Mask Offset
BS_SIZE_1_ADDR $ffffffff #0 bitfield@ BS_SIZE_1_VALUE@
BS_SIZE_1_ADDR $ffffffff #0 bitfield! BS_SIZE_1_VALUE!

end-module
