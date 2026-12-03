\ BoxLambda Forth
\ Mouse test suite.

mouse import

\ Start with clean slate
depth 0= ?assert

\ Use software test mode for automated testing.
true mouse-sw-test-mode
mouse-sw-test-mode? ?assert

\ Start with all at 0.
0 USB_HID_1_REGS :: MOUSE_ADDR !

\ Verify we can hook into mouse-event-hook

create mouse-test-event mouse-event-struct allot
0 variable mouse-event-fired

( event -- )
: mouse-event-test
  ." mouse-event-hook >>>" cr
  1 mouse-event-fired !
  \ Copy the received event.
  mouse-test-event mouse-event-struct move
  ." <<<mouse-event-hook" cr
;

' mouse-event-test mouse-event-hook !

USB_HID_1_REGS :: STATUS_USB_TYP_MOUSE USB_HID_1_REGS :: STATUS_USB_TYP!

10 USB_HID_1_REGS :: MOUSE_DY!

mouse-event-fired @ ?assert
0 mouse-event-fired !

mouse-test-event mouse-event.

mouse-test-event .dy sc@ 10 = ?assert
mouse-test-event .dx sc@ 0= ?assert
mouse-test-event .btnleft c@ 0 = ?assert
mouse-test-event .btnright c@ 0 = ?assert
mouse-test-event .btnmiddle c@ 0 = ?assert

0 USB_HID_1_REGS :: MOUSE_DY!
10 USB_HID_1_REGS :: MOUSE_DX!

mouse-event-fired @ ?assert
0 mouse-event-fired !

mouse-test-event mouse-event.

mouse-test-event .dx sc@ 10 = ?assert
mouse-test-event .dy sc@ 0= ?assert
mouse-test-event .btnleft c@ 0 = ?assert
mouse-test-event .btnright c@ 0 = ?assert
mouse-test-event .btnmiddle c@ 0 = ?assert

0 USB_HID_1_REGS :: MOUSE_DY!
0 USB_HID_1_REGS :: MOUSE_DX!
1 USB_HID_1_REGS :: MOUSE_BTN_LEFT!
1 USB_HID_1_REGS :: MOUSE_BTN_RIGHT!
1 USB_HID_1_REGS :: MOUSE_BTN_MIDDLE!

mouse-event-fired @ ?assert
0 mouse-event-fired !

mouse-test-event mouse-event.

mouse-test-event .dx sc@ 0= ?assert
mouse-test-event .dy sc@ 0= ?assert
mouse-test-event .btnleft c@ 1 = ?assert
mouse-test-event .btnright c@ 1 = ?assert
mouse-test-event .btnmiddle c@ 1 = ?assert

' nop mouse-event-hook !

\ Turn off software test mode
false mouse-sw-test-mode
mouse-sw-test-mode? 0= ?assert

\ End with clean slate
depth 0= ?assert

