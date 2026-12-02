\ BoxLambda Forth
\ Mouse driver.

begin-module mouse
  begin-structure mouse-event-struct
    cfield: .dy
    cfield: .dx
    cfield: .btnleft
    cfield: .btnright
    cfield: .btnmiddle
  end-structure

  \ Interrupt-level mouse event hook.
  \ ( mouse-event -- )
  ' drop variable mouse-event-hook

  \ Print the mouse event details
  ( mouse-event -- )
  : mouse-event.
    [ 1 0 stack-checker ]
    >r ( R: event )
    r@ .btnleft c@ r@ .btnright c@ r@ .btnmiddle c@ ( btnleft btnright btnmiddle R: event )
    s" Mouse event: btnmiddle/right/left: %n/%n/%n " printf ( R: raw-event )
    cr
    r@ .dy sc@ r@ .dx sc@ ( dy dx R: event )
    s"              dx/dy: %n/%n " printf ( R: event )
    cr
    rdrop
  ;

  begin-module mouse-internals
    0 variable report-count

    \ The mouse-event object referred to from the mouse-event-hook.
    create mouse-event mouse-event-struct allot

    \ Invoked by IRQ hander when a mouse report event has been received.
    ( -- )
    : process-mousereport
      [ 0 0 stack-checker ]
      USB_HID_1_MOUSE_DY@ mouse-event .dy c!
      USB_HID_1_MOUSE_DX@ mouse-event .dx c!
      USB_HID_1_MOUSE_BTN_LEFT@ mouse-event .btnleft c!
      USB_HID_1_MOUSE_BTN_RIGHT@ mouse-event .btnright c!
      USB_HID_1_MOUSE_BTN_MIDDLE@ mouse-event .btnmiddle c!
  
      mouse-event mouse-event-hook @ execute ( )
    ;

    \ The USB HID 1 interrupt handler.
    ( -- )
    : usb-hid-1-irq-handle
      [ 0 0 stack-checker ]
      \ Only consider USB reports (dismiss LED reports)
      USB_HID_1_ISR_USB_REPORT@ if
        \ Acknowledge the USB report interrupt in the USB core.
        1 USB_HID_1_ISR_USB_REPORT!
        USB_HID_1_STATUS_USB_TYP@ USB_HID_1_STATUS_USB_TYP_MOUSE = if
          1 report-count +!
          process-mousereport
        then
      then
    ;

    ' usb-hid-1-irq-handle irq-usb_hid_1 !

    ( -- )
    : test
      ['] mouse-event. mouse-event-hook !
    ;
  end-module

  \ Start the mouse driver
  ( -- )
  : mouse-start
    [ 0 0 stack-checker ]
    \ Clear the USB report interrupt in the USB core.
    1 USB_HID_1_ISR_USB_REPORT!
    1 USB_HID_1_IEN_USB_REPORT!
    mie irq-id-usb-hid-1 1<< or mie!
  ;

  \ Stop the mouse driver

  ( -- )
  : mouse-stop
    [ 0 0 stack-checker ]
    0 USB_HID_1_IEN_USB_REPORT!
    mie irq-id-usb-hid-0 1<< bic mie!
  ;

end-module

