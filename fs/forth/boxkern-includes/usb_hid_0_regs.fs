\ --- USB_HID_0
\ --- 32-bit register bitfield accessors

begin-module USB_HID_0_REGS

bitfield import

$10000040 constant BASE_ADDR


\ IEN - Interrupt Enable Register
BASE_ADDR $0 + constant IEN_ADDR

\ -- Address Mask Offset
IEN_ADDR $1 #0 bitfield@ IEN_USB_REPORT@
IEN_ADDR $1 #0 bitfield! IEN_USB_REPORT!
IEN_ADDR $2 #1 bitfield@ IEN_LED_REPORT@
IEN_ADDR $2 #1 bitfield! IEN_LED_REPORT!

\ ISR - Interrupt Status Register
BASE_ADDR $4 + constant ISR_ADDR

\ -- Address Mask Offset
ISR_ADDR $1 #0 bitfield@ ISR_USB_REPORT@
ISR_ADDR $1 #0 bitfield! ISR_USB_REPORT!
ISR_ADDR $2 #1 bitfield@ ISR_LED_REPORT@
ISR_ADDR $2 #1 bitfield! ISR_LED_REPORT!

\ STATUS - Status Register
BASE_ADDR $8 + constant STATUS_ADDR

\ -- Address Mask Offset
STATUS_ADDR $3 #0 bitfield@ STATUS_USB_TYP@
STATUS_ADDR $3 #0 bitfield! STATUS_USB_TYP!

  #0 constant STATUS_USB_TYP_NO_DEV \ No device 
  #1 constant STATUS_USB_TYP_KEYB \ Keyboard 
  #2 constant STATUS_USB_TYP_MOUSE \ Mouse 
  #3 constant STATUS_USB_TYP_GAME \ Game pad 

STATUS_ADDR $4 #2 bitfield@ STATUS_CONN_ERR@
STATUS_ADDR $4 #2 bitfield! STATUS_CONN_ERR!
STATUS_ADDR $8 #3 bitfield@ STATUS_BLOCK_REPORTS@
STATUS_ADDR $8 #3 bitfield! STATUS_BLOCK_REPORTS!

\ KEY_MODS - Key modifiers
BASE_ADDR $c + constant KEY_MODS_ADDR

\ -- Address Mask Offset
KEY_MODS_ADDR $1 #0 bitfield@ KEY_MODS_LCTRL@
KEY_MODS_ADDR $1 #0 bitfield! KEY_MODS_LCTRL!
KEY_MODS_ADDR $2 #1 bitfield@ KEY_MODS_LSHIFT@
KEY_MODS_ADDR $2 #1 bitfield! KEY_MODS_LSHIFT!
KEY_MODS_ADDR $4 #2 bitfield@ KEY_MODS_LALT@
KEY_MODS_ADDR $4 #2 bitfield! KEY_MODS_LALT!
KEY_MODS_ADDR $8 #3 bitfield@ KEY_MODS_LMETA@
KEY_MODS_ADDR $8 #3 bitfield! KEY_MODS_LMETA!
KEY_MODS_ADDR $10 #4 bitfield@ KEY_MODS_RCTRL@
KEY_MODS_ADDR $10 #4 bitfield! KEY_MODS_RCTRL!
KEY_MODS_ADDR $20 #5 bitfield@ KEY_MODS_RSHIFT@
KEY_MODS_ADDR $20 #5 bitfield! KEY_MODS_RSHIFT!
KEY_MODS_ADDR $40 #6 bitfield@ KEY_MODS_RALT@
KEY_MODS_ADDR $40 #6 bitfield! KEY_MODS_RALT!
KEY_MODS_ADDR $80 #7 bitfield@ KEY_MODS_RMETA@
KEY_MODS_ADDR $80 #7 bitfield! KEY_MODS_RMETA!

\ KEYS - Keys register
BASE_ADDR $10 + constant KEYS_ADDR

\ -- Address Mask Offset
KEYS_ADDR $ff #0 bitfield@ KEYS_KEY_0@
KEYS_ADDR $ff #0 bitfield! KEYS_KEY_0!
KEYS_ADDR $ff00 #8 bitfield@ KEYS_KEY_1@
KEYS_ADDR $ff00 #8 bitfield! KEYS_KEY_1!
KEYS_ADDR $ff0000 #16 bitfield@ KEYS_KEY_2@
KEYS_ADDR $ff0000 #16 bitfield! KEYS_KEY_2!
KEYS_ADDR $ff000000 #24 bitfield@ KEYS_KEY_3@
KEYS_ADDR $ff000000 #24 bitfield! KEYS_KEY_3!

\ MOUSE - Mouse register
BASE_ADDR $14 + constant MOUSE_ADDR

\ -- Address Mask Offset
MOUSE_ADDR $ff #0 bitfield@ MOUSE_DY@
MOUSE_ADDR $ff #0 bitfield! MOUSE_DY!
MOUSE_ADDR $ff00 #8 bitfield@ MOUSE_DX@
MOUSE_ADDR $ff00 #8 bitfield! MOUSE_DX!
MOUSE_ADDR $10000 #16 bitfield@ MOUSE_BTN_LEFT@
MOUSE_ADDR $10000 #16 bitfield! MOUSE_BTN_LEFT!
MOUSE_ADDR $20000 #17 bitfield@ MOUSE_BTN_RIGHT@
MOUSE_ADDR $20000 #17 bitfield! MOUSE_BTN_RIGHT!
MOUSE_ADDR $40000 #18 bitfield@ MOUSE_BTN_MIDDLE@
MOUSE_ADDR $40000 #18 bitfield! MOUSE_BTN_MIDDLE!

\ GAME - Game pad register
BASE_ADDR $18 + constant GAME_ADDR

\ -- Address Mask Offset
GAME_ADDR $ffffffff #0 bitfield@ GAME_VALUE@
GAME_ADDR $ffffffff #0 bitfield! GAME_VALUE!

\ REPORT_0 - USB report 0 register
BASE_ADDR $1c + constant REPORT_0_ADDR

\ -- Address Mask Offset
REPORT_0_ADDR $ffffffff #0 bitfield@ REPORT_0_VALUE@

\ REPORT_1 - USB report 1 register
BASE_ADDR $20 + constant REPORT_1_ADDR

\ -- Address Mask Offset
REPORT_1_ADDR $ffffffff #0 bitfield@ REPORT_1_VALUE@

\ LEDS - LED register
BASE_ADDR $24 + constant LEDS_ADDR

\ -- Address Mask Offset
LEDS_ADDR $1 #0 bitfield@ LEDS_NUM_LOCK@
LEDS_ADDR $1 #0 bitfield! LEDS_NUM_LOCK!
LEDS_ADDR $2 #1 bitfield@ LEDS_CAPS_LOCK@
LEDS_ADDR $2 #1 bitfield! LEDS_CAPS_LOCK!
LEDS_ADDR $4 #2 bitfield@ LEDS_SCROLL_LOCK@
LEDS_ADDR $4 #2 bitfield! LEDS_SCROLL_LOCK!
LEDS_ADDR $8 #3 bitfield@ LEDS_COMPOSE@
LEDS_ADDR $8 #3 bitfield! LEDS_COMPOSE!

\ ERR_CNT - USB report error counter
BASE_ADDR $28 + constant ERR_CNT_ADDR

\ -- Address Mask Offset
ERR_CNT_ADDR $ffffffff #0 bitfield@ ERR_CNT_VALUE@

end-module
