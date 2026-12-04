\ BoxLambda Forth
\ Keyboard test suite.

scancodes import
ascii import
keyboard import

\ Start with clean slate
depth 0= ?assert

\ Use software test mode for automated testing.
true keyb-sw-test-mode
keyb-sw-test-mode? ?assert

\ No more reports incoming so keyb-present flag should go off.
2000 os-timer :: sleep
keyb-present @ 0= ?assert

\ Verify we can hook into key-event-raw-hook
key-event-raw-hook @ variable key-event-prev-raw-hook
0 variable key-event-raw-hook-test-fired

( event -- )
: key-event-raw-hook-test
  ." key-event-raw-hook >>>" cr
  dup keyb-event. cr
  dup .scancode c@ scancodes :: SCANCODE-P = ?assert
  dup .modifiers c@ KEYMOD-LCTRL = ?assert
  dup .upndown c@ 0= ?assert
  dup .flags c@ 0= ?assert

  1 key-event-raw-hook-test-fired +!

  \ Only use the hook for 1 event, then restore the original event hook.
  key-event-prev-raw-hook @ key-event-raw-hook !
  ." <<<key-event-raw-hook" cr
;

' key-event-raw-hook-test key-event-raw-hook !

USB_HID_0_REGS :: STATUS_USB_TYP_KEYB USB_HID_0_REGS :: STATUS_USB_TYP!
1 USB_HID_0_REGS :: KEY_MODS_LCTRL!

\ Compile as a lambda. Evaluation might be too slow and
\ cause repeat key events.
[:
  \ This write operation should trigger the hook
  scancodes :: SCANCODE-Q 8 lshift scancodes :: SCANCODE-P or USB_HID_0_REGS :: KEYS_ADDR !
  \ Verify the hook was invoked, once.
  key-event-raw-hook-test-fired @ 1 = ?assert

  \ The test hook intercepted the P keypress.
  \ The Q keypress should have ended up in the queue.
  keyb-get-raw-event ( event )
  dup keyb-event. cr
  dup .scancode c@ scancodes :: SCANCODE-Q = ?assert
  dup .modifiers c@ KEYMOD-LCTRL = ?assert
  dup .upndown c@ 0 = ?assert
  dup .flags c@ 0 = ?assert
  drop

  \ The queue should be empty now.
  keyb-poll-raw-event 0= ?assert

  \ Trigger key release of P and Q.
  0 USB_HID_0_REGS :: KEYS_ADDR !

  \ Verify we received both key release events.
  keyb-get-raw-event ( event )
  dup keyb-event. cr
  dup .scancode c@ scancodes :: SCANCODE-P = ?assert
  dup .modifiers c@ KEYMOD-LCTRL = ?assert
  dup .upndown c@ 0<> ?assert
  dup .flags c@ 0 = ?assert
  drop

  keyb-get-raw-event ( event )
  dup keyb-event. cr
  dup .scancode c@ scancodes :: SCANCODE-Q = ?assert
  dup .modifiers c@ KEYMOD-LCTRL = ?assert
  dup .upndown c@ 0<> ?assert
  dup .flags c@ 0= ?assert
  drop
;] execute

\ Lean on key A for 2s, should start repeating.
scancodes :: SCANCODE-A USB_HID_0_REGS :: KEYS_ADDR !
2000 os-timer :: sleep
0 USB_HID_0_REGS :: KEYS_ADDR !

." Keyboard events pending : "
keyb-#events-pending . cr

keyb-#events-pending 10 > ?assert

\ The 1st event is not a repeat event yet.
keyb-get-raw-event ( event )
dup keyb-event. cr
dup .scancode c@ scancodes :: SCANCODE-A = ?assert
dup .upndown c@ 0= ?assert
dup .flags c@ 0= ?assert
drop

\ The next events, up to the key release should be repeats.
[: 
  keyb-#events-pending 1- 0 do
    keyb-get-raw-event ( event )
    dup keyb-event. cr
    dup .scancode c@ scancodes :: SCANCODE-A = ?assert
    dup .upndown c@ 0= ?assert
    dup .flags c@ KEY-FLAG-REPEAT and ?assert
    drop
  loop
;] execute

\ The key release.
keyb-get-raw-event ( event )
dup keyb-event. cr
dup .scancode c@ scancodes :: SCANCODE-A = ?assert
dup .upndown c@ 0<> ?assert
dup .flags c@ 0= ?assert
drop

\ Queue should be empty now.
keyb-poll-raw-event 0= ?assert

\ Overflow queue with B keypress and releases.
[: 
  100 0 do
    scancodes :: SCANCODE-B USB_HID_0_REGS :: KEYS_ADDR !
    0 USB_HID_0_REGS :: KEYS_ADDR !
  loop
  \ These should not make it into the queue.
  100 0 do
    scancodes :: SCANCODE-B USB_HID_0_REGS :: KEYS_ADDR !
  loop
  0 USB_HID_0_REGS :: KEYS_ADDR !
;] execute

\ We should be in overflow state.
keyb-overflow? 0<> ?assert

." Keyboard events pending : "
keyb-#events-pending . cr

keyb-#events-pending 10 > ?assert

[: 
  keyb-#events-pending 1- 0 do
    keyb-get-raw-event ( event )
    dup keyb-event. cr ( event )
    dup .scancode c@ scancodes :: SCANCODE-B = ?assert ( event )
    dup .flags c@ 0= ?assert ( event )
    drop ( )
  loop
;] execute

\ Not empty yet, but no longer in overflow.
keyb-overflow? 0= ?assert

\ Fetch the last evetn.
keyb-get-raw-event ( event )
dup keyb-event. cr
dup .scancode c@ scancodes :: SCANCODE-B = ?assert
dup .upndown c@ 0<> ?assert
dup .flags c@ 0= ?assert
drop

\ Configure D, E, F and G as no-repeat keys. Insert duplicates to make sure they are ignored.
scancodes :: SCANCODE-D scancodes :: SCANCODE-D scancodes :: SCANCODE-E scancodes :: SCANCODE-E
scancodes :: SCANCODE-F scancodes :: SCANCODE-F scancodes :: SCANCODE-G scancodes :: SCANCODE-G
keyb-no-repeat-key+
keyb-no-repeat-key+
keyb-no-repeat-key+
keyb-no-repeat-key+
keyb-no-repeat-key+
keyb-no-repeat-key+
keyb-no-repeat-key+
keyb-no-repeat-key+

keyb-no-repeat-keys@
scancodes :: SCANCODE-D = ?assert
scancodes :: SCANCODE-E = ?assert
scancodes :: SCANCODE-F = ?assert
scancodes :: SCANCODE-G = ?assert

\ Try to add one too many
[: scancodes :: SCANCODE-H keyb-no-repeat-key+ ;] try ' x-no-repeat-key-overflow = ?assert

\ Lean on those keys for 2s.
scancodes :: SCANCODE-D #24 lshift scancodes :: SCANCODE-F #16 lshift 
scancodes :: SCANCODE-E 8 lshift scancodes :: SCANCODE-G or or or USB_HID_0_REGS :: KEYS_ADDR !
2000 os-timer :: sleep
0 USB_HID_0_REGS :: KEYS_ADDR !

\ Should trigger exactly 4 keypresses and 4 key releases, no repeats.
." Keyboard events pending : "
keyb-#events-pending . cr
keyb-#events-pending 8 = ?assert

keyb-get-raw-event ( event )
dup .scancode c@ scancodes :: SCANCODE-G = ?assert
dup .upndown c@ 0= ?assert
dup .flags c@ 0= ?assert
drop

keyb-get-raw-event ( event )
dup .scancode c@ scancodes :: SCANCODE-E = ?assert
dup .upndown c@ 0= ?assert
dup .flags c@ 0= ?assert
drop

keyb-get-raw-event ( event )
dup .scancode c@ scancodes :: SCANCODE-F = ?assert
dup .upndown c@ 0= ?assert
dup .flags c@ 0= ?assert
drop

keyb-get-raw-event ( event )
dup .scancode c@ scancodes :: SCANCODE-D = ?assert
dup .upndown c@ 0= ?assert
dup .flags c@ 0= ?assert
drop

keyb-get-raw-event ( event )
dup .scancode c@ scancodes :: SCANCODE-G = ?assert
dup .upndown c@ 0<> ?assert
dup .flags c@ 0= ?assert
drop

keyb-get-raw-event ( event )
dup .scancode c@ scancodes :: SCANCODE-E = ?assert
dup .upndown c@ 0<> ?assert
dup .flags c@ 0= ?assert
drop

keyb-get-raw-event ( event )
dup .scancode c@ scancodes :: SCANCODE-F = ?assert
dup .upndown c@ 0<> ?assert
dup .flags c@ 0= ?assert
drop

keyb-get-raw-event ( event )
dup .scancode c@ scancodes :: SCANCODE-D = ?assert
dup .upndown c@ 0<> ?assert
dup .flags c@ 0= ?assert
drop

\ Remove the no-repeat keys again
scancodes :: SCANCODE-D scancodes :: SCANCODE-E scancodes :: SCANCODE-F scancodes :: SCANCODE-G
keyb-no-repeat-key-
keyb-no-repeat-key-
keyb-no-repeat-key-
keyb-no-repeat-key-

keyb-no-repeat-keys@
0 = ?assert
0 = ?assert
0 = ?assert
0 = ?assert

\ Check if the keymods get picked up correctly:
0 USB_HID_0_REGS :: KEY_MODS_ADDR !

1 USB_HID_0_REGS :: KEY_MODS_LCTRL!
scancodes :: SCANCODE-H USB_HID_0_REGS :: KEYS_ADDR !
0 USB_HID_0_REGS :: KEYS_ADDR !

1 USB_HID_0_REGS :: KEY_MODS_LSHIFT!
scancodes :: SCANCODE-I USB_HID_0_REGS :: KEYS_ADDR !
0 USB_HID_0_REGS :: KEYS_ADDR !

1 USB_HID_0_REGS :: KEY_MODS_LALT!
scancodes :: SCANCODE-J USB_HID_0_REGS :: KEYS_ADDR !
0 USB_HID_0_REGS :: KEYS_ADDR !

\ 4 keymods are pressed now, along with the K key
1 USB_HID_0_REGS :: KEY_MODS_LMETA!
scancodes :: SCANCODE-K USB_HID_0_REGS :: KEYS_ADDR !
0 USB_HID_0_REGS :: KEYS_ADDR !

\ Pick up and check all the key events this generated.
keyb-get-raw-event ( event )
dup keyb-event. cr
dup .scancode c@ scancodes :: SCANCODE-H = ?assert
dup .upndown c@ 0= ?assert
dup .flags c@ 0= ?assert
dup .modifiers c@ KEYMOD-LCTRL = ?assert
drop

keyb-get-raw-event ( event )
dup keyb-event. cr
dup .upndown c@ 0<> ?assert
drop

keyb-get-raw-event ( event )
dup keyb-event. cr
dup .scancode c@ scancodes :: SCANCODE-I = ?assert
dup .upndown c@ 0= ?assert
dup .flags c@ 0= ?assert
dup .modifiers c@ KEYMOD-LCTRL KEYMOD-LSHIFT or = ?assert
drop

keyb-get-raw-event ( event )
dup keyb-event. cr
dup .upndown c@ 0<> ?assert
drop

keyb-get-raw-event ( event )
dup keyb-event. cr
dup .scancode c@ scancodes :: SCANCODE-J = ?assert
dup .upndown c@ 0= ?assert
dup .flags c@ 0= ?assert
dup .modifiers c@ KEYMOD-LCTRL KEYMOD-LSHIFT KEYMOD-LALT or or = ?assert
drop

keyb-get-raw-event ( event )
dup keyb-event. cr
dup .upndown c@ 0<> ?assert
drop

keyb-get-raw-event ( event )
dup keyb-event. cr
dup .scancode c@ scancodes :: SCANCODE-K = ?assert
dup .upndown c@ 0= ?assert
dup .flags c@ 0= ?assert
dup .modifiers c@ KEYMOD-LCTRL KEYMOD-LSHIFT KEYMOD-LALT KEYMOD-LWIN or or or = ?assert
drop

keyb-get-raw-event ( event )
dup keyb-event. cr
dup .upndown c@ 0<> ?assert
drop

\ Do the same thing with the right side key modifiers:
\
0 USB_HID_0_REGS :: KEY_MODS_ADDR !

1 USB_HID_0_REGS :: KEY_MODS_RCTRL!
scancodes :: SCANCODE-H USB_HID_0_REGS :: KEYS_ADDR !
0 USB_HID_0_REGS :: KEYS_ADDR !

1 USB_HID_0_REGS :: KEY_MODS_RSHIFT!
scancodes :: SCANCODE-I USB_HID_0_REGS :: KEYS_ADDR !
0 USB_HID_0_REGS :: KEYS_ADDR !

1 USB_HID_0_REGS :: KEY_MODS_RALT!
scancodes :: SCANCODE-J USB_HID_0_REGS :: KEYS_ADDR !
0 USB_HID_0_REGS :: KEYS_ADDR !

1 USB_HID_0_REGS :: KEY_MODS_RMETA!
scancodes :: SCANCODE-K USB_HID_0_REGS :: KEYS_ADDR !
0 USB_HID_0_REGS :: KEYS_ADDR !

keyb-get-raw-event ( event )
dup keyb-event. cr
dup .scancode c@ scancodes :: SCANCODE-H = ?assert
dup .upndown c@ 0= ?assert
dup .flags c@ 0= ?assert
dup .modifiers c@ KEYMOD-RCTRL = ?assert
drop

keyb-get-raw-event ( event )
dup keyb-event. cr
dup .upndown c@ 0<> ?assert
drop

keyb-get-raw-event ( event )
dup keyb-event. cr
dup .scancode c@ scancodes :: SCANCODE-I = ?assert
dup .upndown c@ 0= ?assert
dup .flags c@ 0= ?assert
dup .modifiers c@ KEYMOD-RCTRL KEYMOD-RSHIFT or = ?assert
drop

keyb-get-raw-event ( event )
dup keyb-event. cr
dup .upndown c@ 0<> ?assert
drop

keyb-get-raw-event ( event )
dup keyb-event. cr
dup .scancode c@ scancodes :: SCANCODE-J = ?assert
dup .upndown c@ 0= ?assert
dup .flags c@ 0= ?assert
dup .modifiers c@ KEYMOD-RCTRL KEYMOD-RSHIFT KEYMOD-RALT or or = ?assert
drop

keyb-get-raw-event ( event )
dup keyb-event. cr
dup .upndown c@ 0<> ?assert
drop

keyb-get-raw-event ( event )
dup keyb-event. cr
dup .scancode c@ scancodes :: SCANCODE-K = ?assert
dup .upndown c@ 0= ?assert
dup .flags c@ 0= ?assert
dup .modifiers c@ KEYMOD-RCTRL KEYMOD-RSHIFT KEYMOD-RALT KEYMOD-RWIN or or or = ?assert
drop

keyb-get-raw-event ( event )
dup keyb-event. cr
dup .upndown c@ 0<> ?assert
drop

\ Starting from empty queue, lean on A...
keyb-#events-pending 0= ?assert

\ And retrieve the events. The get-raw-event operation will be blocking between repeat events.
scancodes :: SCANCODE-A USB_HID_0_REGS :: KEYS_ADDR !
[: 30 0 do
    keyb-get-raw-event ( event )
    dup keyb-event. cr
    drop
  loop
;] execute
0 USB_HID_0_REGS :: KEYS_ADDR !

\ Test keyboard queue reset: push some events, then reset and check if queue is empty.
scancodes :: SCANCODE-B USB_HID_0_REGS :: KEYS_ADDR !
scancodes :: SCANCODE-C USB_HID_0_REGS :: KEYS_ADDR !
scancodes :: SCANCODE-D USB_HID_0_REGS :: KEYS_ADDR !
0 USB_HID_0_REGS :: KEYS_ADDR !

keyb-#events-pending 0> ?assert
keyb-reset
keyb-#events-pending 0= ?assert

\ Install a test keymap
SCANCODE-Q ASCII-LCASE-A ASCII-UCASE-A 0 keyb-keymap!
SCANCODE-CAPSLOCK 0 0 0 keyb-keymap!
SCANCODE-KEYPAD-1 KEY-END ASCII-DIGIT-1 keyb-keymap-numlockable!
SCANCODE-2 0 ASCII-DIGIT-2 ASCII-AT keyb-keymap!
SCANCODE-NUMLOCK 0 0 0 keyb-keymap!

SCANCODE-Q keyb-keymap@ ( unmodified shift altgr )
0 = ?assert
ASCII-UCASE-A = ?assert
ASCII-LCASE-A = ?assert

SCANCODE-KEYPAD-1 keyb-keymap-numlockable@ ( unmodified num-lock )
ASCII-DIGIT-1 = ?assert
KEY-END = ?assert

SCANCODE-2 keyb-keymap@ ( unmodified shift altgr )
ASCII-AT = ?assert
ASCII-DIGIT-2 = ?assert
0 = ?assert

\ Test mapping of key with caps-lock on and off.
0 USB_HID_0_REGS :: KEY_MODS_ADDR !

scancodes :: SCANCODE-Q USB_HID_0_REGS :: KEYS_ADDR !
0 USB_HID_0_REGS :: KEYS_ADDR !
scancodes :: SCANCODE-CAPSLOCK USB_HID_0_REGS :: KEYS_ADDR !
0 USB_HID_0_REGS :: KEYS_ADDR !
scancodes :: SCANCODE-Q USB_HID_0_REGS :: KEYS_ADDR !
0 USB_HID_0_REGS :: KEYS_ADDR !
scancodes :: SCANCODE-CAPSLOCK USB_HID_0_REGS :: KEYS_ADDR !
0 USB_HID_0_REGS :: KEYS_ADDR !
scancodes :: SCANCODE-Q USB_HID_0_REGS :: KEYS_ADDR !
0 USB_HID_0_REGS :: KEYS_ADDR !

keyb-get-keydown-event
dup keyb-event. cr
dup .scancode c@ scancodes :: SCANCODE-Q = ?assert
dup .upndown c@ 0= ?assert
dup .flags c@ KEY-FLAG-MAPPED-EVENT = ?assert
dup .key c@ ASCII-LCASE-A = ?assert
drop

keyb-get-keydown-event
dup keyb-event. cr
dup .scancode c@ scancodes :: SCANCODE-Q = ?assert
dup .upndown c@ 0= ?assert
dup .flags c@ KEY-FLAG-CAPS-LOCK and ?assert
dup .key c@ ASCII-UCASE-A = ?assert
drop

keyb-get-keydown-event
dup keyb-event. cr
dup .scancode c@ scancodes :: SCANCODE-Q = ?assert
dup .upndown c@ 0= ?assert
dup .flags c@ KEY-FLAG-MAPPED-EVENT = ?assert
dup .key c@ ASCII-LCASE-A = ?assert
drop

\ Test mapping of keypad keys with num-lock on and off.
scancodes :: SCANCODE-KEYPAD-1 USB_HID_0_REGS :: KEYS_ADDR !
0 USB_HID_0_REGS :: KEYS_ADDR !
scancodes :: SCANCODE-NUMLOCK USB_HID_0_REGS :: KEYS_ADDR !
100 os-timer :: sleep
USB_HID_0_REGS :: LEDS_NUM_LOCK@ 1 = ?assert
0 USB_HID_0_REGS :: KEYS_ADDR !
scancodes :: SCANCODE-KEYPAD-1 USB_HID_0_REGS :: KEYS_ADDR !
0 USB_HID_0_REGS :: KEYS_ADDR !
scancodes :: SCANCODE-NUMLOCK USB_HID_0_REGS :: KEYS_ADDR !
100 os-timer :: sleep
USB_HID_0_REGS :: LEDS_NUM_LOCK@ 0 = ?assert
0 USB_HID_0_REGS :: KEYS_ADDR !
scancodes :: SCANCODE-KEYPAD-1 USB_HID_0_REGS :: KEYS_ADDR !
0 USB_HID_0_REGS :: KEYS_ADDR !

keyb-get-keydown-event
dup keyb-event. cr
dup .scancode c@ scancodes :: SCANCODE-KEYPAD-1 = ?assert
dup .upndown c@ 0= ?assert
dup .flags c@ KEY-FLAG-MAPPED-EVENT = ?assert
dup .key c@ KEY-END = ?assert
drop

keyb-get-keydown-event
dup keyb-event. cr
dup .scancode c@ scancodes :: SCANCODE-KEYPAD-1 = ?assert
dup .upndown c@ 0= ?assert
dup .flags c@ KEY-FLAG-NUM-LOCK and ?assert
dup .key c@ ASCII-DIGIT-1 = ?assert
drop

keyb-get-keydown-event
dup keyb-event. cr
dup .scancode c@ scancodes :: SCANCODE-KEYPAD-1 = ?assert
dup .upndown c@ 0= ?assert
dup .flags c@ KEY-FLAG-MAPPED-EVENT = ?assert
dup .key c@ KEY-END = ?assert
drop

\ Test mapping of keys with shift pressed
\ and with shift+capslock pressed.
1 USB_HID_0_REGS :: KEY_MODS_LSHIFT!

scancodes :: SCANCODE-Q USB_HID_0_REGS :: KEYS_ADDR !
0 USB_HID_0_REGS :: KEYS_ADDR !
scancodes :: SCANCODE-CAPSLOCK USB_HID_0_REGS :: KEYS_ADDR !
100 os-timer :: sleep
USB_HID_0_REGS :: LEDS_CAPS_LOCK@ 1 = ?assert
0 USB_HID_0_REGS :: KEYS_ADDR !
scancodes :: SCANCODE-Q USB_HID_0_REGS :: KEYS_ADDR !
0 USB_HID_0_REGS :: KEYS_ADDR !
scancodes :: SCANCODE-CAPSLOCK USB_HID_0_REGS :: KEYS_ADDR !
100 os-timer :: sleep
USB_HID_0_REGS :: LEDS_CAPS_LOCK@ 0 = ?assert
0 USB_HID_0_REGS :: KEYS_ADDR !
scancodes :: SCANCODE-Q USB_HID_0_REGS :: KEYS_ADDR !
0 USB_HID_0_REGS :: KEYS_ADDR !

keyb-get-keydown-event
dup keyb-event. cr
dup .scancode c@ scancodes :: SCANCODE-Q = ?assert
dup .upndown c@ 0= ?assert
dup .flags c@ KEY-FLAG-MAPPED-EVENT = ?assert
dup .key c@ ASCII-UCASE-A = ?assert
drop

keyb-get-keydown-event
dup keyb-event. cr
dup .scancode c@ scancodes :: SCANCODE-Q = ?assert
dup .upndown c@ 0= ?assert
dup .flags c@ KEY-FLAG-CAPS-LOCK and ?assert
dup .key c@ ASCII-LCASE-A = ?assert
drop

keyb-get-keydown-event
dup keyb-event. cr
dup .scancode c@ scancodes :: SCANCODE-Q = ?assert
dup .upndown c@ 0= ?assert
dup .flags c@ KEY-FLAG-MAPPED-EVENT = ?assert
dup .key c@ ASCII-UCASE-A = ?assert
drop

\ Test keymapping with alt-gr.
0 USB_HID_0_REGS :: KEY_MODS_ADDR !
1 USB_HID_0_REGS :: KEY_MODS_RALT!

scancodes :: SCANCODE-2 USB_HID_0_REGS :: KEYS_ADDR !
0 USB_HID_0_REGS :: KEYS_ADDR !

keyb-get-keydown-event
dup keyb-event. cr
dup .scancode c@ scancodes :: SCANCODE-2 = ?assert
dup .upndown c@ 0= ?assert
dup .flags c@ KEY-FLAG-MAPPED-EVENT = ?assert
dup .key c@ ASCII-AT = ?assert
drop

\ Turn off software test mode
false keyb-sw-test-mode
keyb-sw-test-mode? 0= ?assert

\ End with clean slate
depth 0= ?assert

