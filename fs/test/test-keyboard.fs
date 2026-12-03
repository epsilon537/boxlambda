\ BoxLambda Forth
\ Keyboard test suite.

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
create KEYMAP-TST
( $00 ) 0 c, 0 c, 0 c, 0 c,
( $01 ) 0 c, 0 c, 0 c, 0 c,
( $02 ) 0 c, 0 c, 0 c, 0 c,
( $03 ) 0 c, 0 c, 0 c, 0 c,
( scancodes :: SCANCODE-A ) ASCII-LCASE-Q c, ASCII-UCASE-Q c, 0 c, 0 c,
( scancodes :: SCANCODE-B ) ASCII-LCASE-B c, ASCII-UCASE-B c, 0 c, 0 c,
( scancodes :: SCANCODE-C ) ASCII-LCASE-C c, ASCII-UCASE-C c, 0 c, 0 c,
( scancodes :: SCANCODE-D ) ASCII-LCASE-D c, ASCII-UCASE-D c, 0 c, 0 c,
( scancodes :: SCANCODE-E ) ASCII-LCASE-E c, ASCII-UCASE-E c, 0 c, 0 c,
( scancodes :: SCANCODE-F ) ASCII-LCASE-F c, ASCII-UCASE-F c, 0 c, 0 c,
( scancodes :: SCANCODE-G ) ASCII-LCASE-G c, ASCII-UCASE-G c, 0 c, 0 c,
( scancodes :: SCANCODE-H ) ASCII-LCASE-H c, ASCII-UCASE-H c, 0 c, 0 c,
( scancodes :: SCANCODE-I ) ASCII-LCASE-I c, ASCII-UCASE-I c, 0 c, 0 c,
( scancodes :: SCANCODE-J ) ASCII-LCASE-J c, ASCII-UCASE-J c, 0 c, 0 c,
( scancodes :: SCANCODE-K ) ASCII-LCASE-K c, ASCII-UCASE-K c, 0 c, 0 c,
( scancodes :: SCANCODE-L ) ASCII-LCASE-L c, ASCII-UCASE-L c, 0 c, 0 c,
( scancodes :: SCANCODE-M ) ASCII-COMMA c, ASCII-QUESTION c, 0 c, 0 c,
( scancodes :: SCANCODE-N ) ASCII-LCASE-N c, ASCII-UCASE-N c, 0 c, 0 c,
( scancodes :: SCANCODE-O ) ASCII-LCASE-O c, ASCII-UCASE-O c, 0 c, 0 c,
( scancodes :: SCANCODE-P ) ASCII-LCASE-P c, ASCII-UCASE-P c, 0 c, 0 c,
( scancodes :: SCANCODE-Q ) ASCII-LCASE-A c, ASCII-UCASE-A c, 0 c, 0 c,
( scancodes :: SCANCODE-R ) ASCII-LCASE-R c, ASCII-UCASE-R c, 0 c, 0 c,
( scancodes :: SCANCODE-S ) ASCII-LCASE-S c, ASCII-UCASE-S c, 0 c, 0 c,
( scancodes :: SCANCODE-T ) ASCII-LCASE-T c, ASCII-UCASE-T c, 0 c, 0 c,
( scancodes :: SCANCODE-U ) ASCII-LCASE-U c, ASCII-UCASE-U c, 0 c, 0 c,
( scancodes :: SCANCODE-V ) ASCII-LCASE-V c, ASCII-UCASE-V c, 0 c, 0 c,
( scancodes :: SCANCODE-W ) ASCII-LCASE-Z c, ASCII-UCASE-Z c, 0 c, 0 c,
( scancodes :: SCANCODE-X ) ASCII-LCASE-X c, ASCII-UCASE-X c, 0 c, 0 c,
( scancodes :: SCANCODE-Y ) ASCII-LCASE-Y c, ASCII-UCASE-Y c, 0 c, 0 c,
( scancodes :: SCANCODE-Z ) ASCII-LCASE-W c, ASCII-UCASE-W c, 0 c, 0 c,
( scancodes :: SCANCODE-1 ) ASCII-AMPERSAND c, ASCII-DIGIT-1 c, ASCII-PIPE c, 0 c,
( scancodes :: SCANCODE-2 ) 0 c, ASCII-DIGIT-2 c, ASCII-AT c, 0 c,
( scancodes :: SCANCODE-3 ) ASCII-QUOTE c, ASCII-DIGIT-3 c, ASCII-HASH c, 0 c,
( scancodes :: SCANCODE-4 ) ASCII-APOSTROPHE c, ASCII-DIGIT-4 c, ASCII-LBRACE c, 0 c,
( scancodes :: SCANCODE-5 ) ASCII-LPAREN c, ASCII-DIGIT-5 c, ASCII-LBRACKET c, 0 c,
( scancodes :: SCANCODE-6 ) 0 c, ASCII-DIGIT-6 c, ASCII-CARET c, 0 c,
( scancodes :: SCANCODE-7 ) 0 c, ASCII-DIGIT-7 c, 0 c, 0 c,
( scancodes :: SCANCODE-8 ) ASCII-EXCLAMATION c, ASCII-DIGIT-8 c, 0 c, 0 c,
( scancodes :: SCANCODE-9 ) 0 c, ASCII-DIGIT-9 c, ASCII-LBRACE c, 0 c,
( scancodes :: SCANCODE-0 ) 0 c, ASCII-DIGIT-0 c, ASCII-RBRACE c, 0 c,
( scancodes :: SCANCODE-ENTER ) ASCII-LF c, ASCII-LF c, 0 c, 0 c,
( scancodes :: SCANCODE-ESCAPE ) ASCII-ESC c, ASCII-ESC c, 0 c, 0 c,
( scancodes :: SCANCODE-BACKSPACE ) ASCII-BS c, ASCII-BS c, 0 c, 0 c,
( scancodes :: SCANCODE-TAB ) ASCII-HT c, ASCII-HT c, 0 c, 0 c,
( scancodes :: SCANCODE-SPACE ) ASCII-SPACE c, ASCII-SPACE c, 0 c, 0 c,
( scancodes :: SCANCODE-MINUS ) ASCII-RPAREN c, 0 c, 0 c, 0 c,
( scancodes :: SCANCODE-EQUAL ) ASCII-MINUS c, ASCII-UNDERSCORE c, 0 c, 0 c,
( scancodes :: SCANCODE-LEFTBRAKE ) ASCII-CARET c, 0 c, ASCII-LBRACKET c, 0 c,
( scancodes :: SCANCODE-RIGHTRACE ) ASCII-DOLLAR c, ASCII-ASTERISK c, ASCII-RBRACKET c, 0 c,
( scancodes :: SCANCODE-BACKSLASH ) 0 c, ASCII-BACKTICK c, 0 c, 0 c,
( scancodes :: SCANCODE-NONUS-HASH ) 0 c, 0 c, ASCII-BACKTICK c, 0 c,
( scancodes :: SCANCODE-SEMICOLON ) ASCII-LCASE-M c, ASCII-UCASE-M c, 0 c, 0 c,
( scancodes :: SCANCODE-APOSTROPHE ) 0 c, ASCII-PERCENT c, 0 c, 0 c,
( scancodes :: SCANCODE-GRAVE ) 0 c, 0 c, ASCII-BACKTICK c, 0 c,
( scancodes :: SCANCODE-COMMA ) ASCII-SEMICOLON c, ASCII-PERIOD c, 0 c, 0 c,
( scancodes :: SCANCODE-DOT ) ASCII-COLON c, ASCII-SLASH c, 0 c, 0 c,
( scancodes :: SCANCODE-SLASH ) ASCII-EQUAL c, ASCII-PLUS c, ASCII-TILDE c, 0 c,
( scancodes :: SCANCODE-CAPSLOCK ) 0 c, 0 c, 0 c, 0 c,
( scancodes :: SCANCODE-F1 ) KEY-F1 c, KEY-F1 c, KEY-F1 c, KEY-F1 c,
( scancodes :: SCANCODE-F2 ) KEY-F2 c, KEY-F2 c, KEY-F2 c, KEY-F2 c,
( scancodes :: SCANCODE-F3 ) KEY-F3 c, KEY-F3 c, KEY-F3 c, KEY-F3 c,
( scancodes :: SCANCODE-F4 ) KEY-F4 c, KEY-F4 c, KEY-F4 c, KEY-F4 c,
( scancodes :: SCANCODE-F5 ) KEY-F5 c, KEY-F5 c, KEY-F5 c, KEY-F5 c,
( scancodes :: SCANCODE-F6 ) KEY-F6 c, KEY-F6 c, KEY-F6 c, KEY-F6 c,
( scancodes :: SCANCODE-F7 ) KEY-F7 c, KEY-F7 c, KEY-F7 c, KEY-F7 c,
( scancodes :: SCANCODE-F8 ) KEY-F8 c, KEY-F8 c, KEY-F8 c, KEY-F8 c,
( scancodes :: SCANCODE-F9 ) KEY-F9 c, KEY-F9 c, KEY-F9 c, KEY-F9 c,
( scancodes :: SCANCODE-F10 ) KEY-F10 c, KEY-F10 c, KEY-F10 c, KEY-F10 c,
( scancodes :: SCANCODE-F11 ) KEY-F11 c, KEY-F11 c, KEY-F11 c, KEY-F11 c,
( scancodes :: SCANCODE-F12 ) KEY-F12 c, KEY-F12 c, KEY-F12 c, KEY-F12 c,
( scancodes :: SCANCODE-PRINTSCREEN ) KEY-PRTSCRN c, KEY-PRTSCRN c, KEY-PRTSCRN c, KEY-PRTSCRN c,
( scancodes :: SCANCODE-SCROLLLOCK ) KEY-SCROLL-LOCK c, KEY-SCROLL-LOCK c, KEY-SCROLL-LOCK c, KEY-SCROLL-LOCK c,
( scancodes :: SCANCODE-PAUSE ) KEY-PAUSE c, KEY-PAUSE c, KEY-PAUSE c, KEY-PAUSE c,
( scancodes :: SCANCODE-INSERT ) KEY-INSERT c, KEY-INSERT c, KEY-INSERT c, KEY-INSERT c,
( scancodes :: SCANCODE-HOME ) KEY-HOME c, KEY-HOME c, KEY-HOME c, KEY-HOME c,
( scancodes :: SCANCODE-PAGEUP ) KEY-PGUP c, KEY-PGUP c, KEY-PGUP c, KEY-PGUP c,
( scancodes :: SCANCODE-DELETE ) KEY-DELETE c, KEY-DELETE c, KEY-DELETE c, KEY-DELETE c,
( scancodes :: SCANCODE-END ) KEY-END c, KEY-END c, KEY-END c, KEY-END c,
( scancodes :: SCANCODE-PAGEDOWN ) KEY-PGDN c, KEY-PGDN c, KEY-PGDN c, KEY-PGDN c,
( scancodes :: SCANCODE-RIGHT ) KEY-RIGHT c, KEY-RIGHT c, KEY-RIGHT c, KEY-RIGHT c,
( scancodes :: SCANCODE-LEFT ) KEY-LEFT c, KEY-LEFT c, KEY-LEFT c, KEY-LEFT c,
( scancodes :: SCANCODE-DOWN ) KEY-DOWN c, KEY-DOWN c, KEY-DOWN c, KEY-DOWN c,
( scancodes :: SCANCODE-UP ) KEY-UP c, KEY-UP c, 0 c, 0 c,
( scancodes :: SCANCODE-NUMLOCK ) 0 c, 0 c, 0 c, 0 c,
( scancodes :: SCANCODE-KEYPAD-DIVIDE ) ASCII-SLASH c, ASCII-SLASH c, 0 c, 0 c,
( scancodes :: SCANCODE-KEYPAD-MULTIPLY ) ASCII-ASTERISK c, ASCII-ASTERISK c, 0 c, 0 c,
( scancodes :: SCANCODE-KEYPAD-MINUS ) ASCII-MINUS c, ASCII-MINUS c, 0 c, 0 c,
( scancodes :: SCANCODE-KEYPAD-PLUS ) ASCII-PLUS c, ASCII-PLUS c, 0 c, 0 c,
( scancodes :: SCANCODE-KEYPAD-ENTER ) ASCII-LF c, ASCII-LF c, 0 c, 0 c,

\ When a non-zero keyb-num-lock is configured, in the following section
\ the first column is the base key, the second column is the num-lock key,
\ the 3rd and fourth columns are not used.
\ When keyb-num-lock is set to 0, the same keymod to column mapping is used
\ as in the preceding section ( base, shift, altgr, the-rest )
( scancodes :: SCANCODE-KEYPAD-1 ) KEY-END c, ASCII-DIGIT-1 c, 0 c, 0 c,
( scancodes :: SCANCODE-KEYPAD-2 ) KEY-DOWN c, ASCII-DIGIT-2 c, 0 c, 0 c,
( scancodes :: SCANCODE-KEYPAD-3 ) KEY-PGDN c, ASCII-DIGIT-3 c, 0 c, 0 c,
( scancodes :: SCANCODE-KEYPAD-4 ) KEY-LEFT c, ASCII-DIGIT-4 c, 0 c, 0 c,
( scancodes :: SCANCODE-KEYPAD-5 ) 0 c, ASCII-DIGIT-5 c, 0 c, 0 c,
( scancodes :: SCANCODE-KEYPAD-6 ) KEY-RIGHT c, ASCII-DIGIT-6 c, 0 c, 0 c,
( scancodes :: SCANCODE-KEYPAD-7 ) KEY-HOME c, ASCII-DIGIT-7 c, 0 c, 0 c,
( scancodes :: SCANCODE-KEYPAD-8 ) KEY-UP c, ASCII-DIGIT-8 c, 0 c, 0 c,
( scancodes :: SCANCODE-KEYPAD-9 ) KEY-PGUP c, ASCII-DIGIT-9 c, 0 c, 0 c,
( scancodes :: SCANCODE-KEYPAD-0 ) KEY-INSERT c, ASCII-DIGIT-0 c, 0 c, 0 c,
( scancodes :: SCANCODE-KEYPAD-DOT ) KEY-DELETE c, ASCII-PERIOD c, 0 c, 0 c,

( scancodes :: SCANCODE-NONUS-BACKSLASH ) ASCII-LT c, ASCII-GT c, ASCII-BACKSLASH c, 0 c,
$ff c, $ff c, $ff c, $ff c, \ The keymap table must end with $ff-ff-ff-ff

KEYMAP-TST keyb-keymap!
scancodes :: SCANCODE-CAPSLOCK keyb-caps-lock-key!
scancodes :: SCANCODE-NUMLOCK keyb-num-lock-key!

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

