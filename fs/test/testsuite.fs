include /test/core-compat.fs
include /test/fph-ext.fs

\ Empty the interactive string pool. Normally the quit loop takes care of
\ that, but it's a long while yet before quit gets a chance to run.

istr-free-all

\ ------------------------------------------------------------------------
\  These definitions have a different behaviour in Mecrisp-Quintus:
\ ------------------------------------------------------------------------

:  variable ( -- ) 0 variable ;
: 2variable ( -- ) 0. 2variable ;

\ ------------------------------------------------------------------------
\ Interpreter hook stopping the testsuite if there's an exception
\ ------------------------------------------------------------------------

\ Interactive string printing word used by testsuite
: .( ( -- )
    [char] ) parse type cr
[immediate] ;

\ ------------------------------------------------------------------------
\ For testing of the ansification layer. Slightly changed, some parts are commented out.
\ See original at https://github.com/gerryjackson/forth2012-test-suite/tree/master
\ ------------------------------------------------------------------------

\ From: John Hayes S1I
\ Subject: tester.fr
\ Date: Mon, 27 Nov 95 13:10:09 PST

\ (C) 1995 JOHNS HOPKINS UNIVERSITY / APPLIED PHYSICS LABORATORY
\ MAY BE DISTRIBUTED FREELY AS LONG AS THIS COPYRIGHT NOTICE REMAINS.
\ VERSION 1.2

\ 24/11/2015 Replaced Core Ext word <> with = 0=
\ 31/3/2015 Variable #ERRORS added and incremented for each error reported.
\ 22/1/09 The words { and } have been changed to T{ and }T respectively to
\ agree with the Forth 200X file ttester.fs. This avoids clashes with
\ locals using { ... } and the FSL use of }

hex
.s

\ set the following flag to true for more verbose output; this may
\ allow you to tell which test caused your system to hang.
variable verbose
\   false verbose !
   true verbose !

: empty-stack   \ ( ... -- ) empty stack: handles underflowed stack too.
   depth ?dup if dup 0< if negate 0 do 0 loop else 0 do drop loop then then ;

variable #errors 0 #errors !

: error      \ ( c-addr u -- ) display an error message followed by
      \ the line that had the error.
   cr type source type       \ display line corresponding to error
   empty-stack               \ throw away every thing else
   #errors @ 1 + #errors !
   quit  \ *** uNCOMMENT THIS LINE TO quit ON AN ERROR
;

\ "text" -- )
: error"
  [char] " parse
  error
;

\ ( exception | 0 -- )
: ?except_error
  ?dup if
    execute
    s" Exception caught in: " error
  then
;

: ?assert ( f -- )
  0= if
    s" testsuite assert failed: " error
    quit
  then
;

VARIABLE ACTUAL-DEPTH         \ STACK RECORD
CREATE ACTUAL-RESULTS 20 CELLS ALLOT

: T{      \ ( -- ) SYNTACTIC SUGAR.
   ;

: ->      \ ( ... -- ) RECORD DEPTH AND CONTENT OF STACK.
   DEPTH DUP ACTUAL-DEPTH !      \ RECORD DEPTH
   ?DUP IF            \ IF THERE IS SOMETHING ON STACK
      0 DO ACTUAL-RESULTS I CELLS + ! LOOP \ SAVE THEM
   THEN ;

: }T      \ ( ... -- ) COMPARE STACK (EXPECTED) CONTENTS WITH SAVED
  \ (ACTUAL) CONTENTS.
  DEPTH ACTUAL-DEPTH @ = IF      \ IF DEPTHS MATCH
    DEPTH ?DUP IF         \ IF THERE IS SOMETHING ON THE STACK
      0 DO            \ FOR EACH STACK ITEM
        ACTUAL-RESULTS I CELLS + @   \ COMPARE ACTUAL WITH EXPECTED
        = 0= IF S" INCORRECT RESULT: " ERROR LEAVE THEN
      LOOP
    THEN
  ELSE               \ DEPTH MISMATCH
    S" WRONG NUMBER OF RESULTS: " ERROR
  THEN ;

: TESTING   \ ( -- ) TALKING COMMENT.
  SOURCE VERBOSE @
  IF DUP >R TYPE CR R> >IN !
  ELSE >IN ! DROP [CHAR] * EMIT
  THEN ;
\ From: John Hayes S1I
\ Subject: core.fr
\ Date: Mon, 27 Nov 95 13:10

\ (C) 1995 JOHNS HOPKINS UNIVERSITY / APPLIED PHYSICS LABORATORY
\ MAY BE DISTRIBUTED FREELY AS LONG AS THIS COPYRIGHT NOTICE REMAINS.
\ VERSION 1.2
\ THIS PROGRAM TESTS THE CORE WORDS OF AN ANS FORTH SYSTEM.
\ THE PROGRAM ASSUMES A TWO'S COMPLEMENT IMPLEMENTATION WHERE
\ THE RANGE OF SIGNED NUMBERS IS -2^(N-1) ... 2^(N-1)-1 AND
\ THE RANGE OF UNSIGNED NUMBERS IS 0 ... 2^(N)-1.
\ I HAVEN'T FIGURED OUT HOW TO TEST KEY, QUIT, ABORT, OR ABORT"...
\ I ALSO HAVEN'T THOUGHT OF A WAY TO TEST ENVIRONMENT?...

CR

\ -----------------------------------------------------------------------
TESTING BASIC ASSUMPTIONS

T{ -> }T               \ START WITH CLEAN SLATE
( TEST IF ANY BITS ARE SET; ANSWER IN BASE 1 )
T{ : BITSSET? IF 0 0 ELSE 0 THEN ; -> }T
T{  0 BITSSET? -> 0 }T      ( ZERO IS ALL BITS CLEAR )
T{  1 BITSSET? -> 0 0 }T      ( OTHER NUMBER HAVE AT LEAST ONE BIT )
T{ -1 BITSSET? -> 0 0 }T

\ ------------------------------------------------------------------------
TESTING BOOLEANS: INVERT AND OR XOR

T{ 0 0 AND -> 0 }T
T{ 0 1 AND -> 0 }T
T{ 1 0 AND -> 0 }T
T{ 1 1 AND -> 1 }T

T{ 0 INVERT 1 AND -> 1 }T
T{ 1 INVERT 1 AND -> 0 }T

0    CONSTANT 0S
0 INVERT CONSTANT 1S

T{ 0S INVERT -> 1S }T
T{ 1S INVERT -> 0S }T

T{ 0S 0S AND -> 0S }T
T{ 0S 1S AND -> 0S }T
T{ 1S 0S AND -> 0S }T
T{ 1S 1S AND -> 1S }T

T{ 0S 0S OR -> 0S }T
T{ 0S 1S OR -> 1S }T
T{ 1S 0S OR -> 1S }T
T{ 1S 1S OR -> 1S }T

T{ 0S 0S XOR -> 0S }T
T{ 0S 1S XOR -> 1S }T
T{ 1S 0S XOR -> 1S }T
T{ 1S 1S XOR -> 0S }T

\ ------------------------------------------------------------------------
TESTING QUEUE OBJECTS

T{ 4 queue-create testq -> }T
T{ testq queue-max-depth -> 3 }T
T{ testq queue-depth -> 0 }T
T{ testq queue-#free -> 3 }T

T{ 1 testq queue-push -> }T
T{ testq queue-max-depth -> 3 }T
T{ testq queue-depth -> 1 }T
T{ testq queue-#free -> 2 }T

2 testq queue-push
3 testq queue-push
[: 4 testq queue-push ;] try ' x-queue-obj-overflow = ?assert
T{ testq queue-max-depth -> 3 }T
T{ testq queue-depth -> 3 }T
T{ testq queue-#free -> 0 }T

T{ testq queue-pop -> 1 }T
T{ testq queue-pop -> 2 }T
T{ testq queue-pop -> 3 }T
[: testq queue-pop ;] try ' x-queue-obj-underflow = ?assert
T{ testq queue-max-depth -> 3 }T
T{ testq queue-depth -> 0 }T
T{ testq queue-#free -> 3 }T


1 testq queue-push
2 testq queue-push
3 testq queue-push

T{ testq queue-reset -> }T
T{ testq queue-max-depth -> 3 }T
T{ testq queue-depth -> 0 }T
T{ testq queue-#free -> 3 }T

\ ------------------------------------------------------------------------
TESTING STACK OBJECTS

T{ 4 stack-create teststack -> }T
T{ teststack stack-max-depth -> 4 }T
T{ teststack stack-depth -> 0 }T
T{ teststack stack-#free -> 4 }T
T{ teststack stack-base -> teststack stack-top }T

T{ 1 teststack stack-push -> }T
T{ teststack stack-max-depth -> 4 }T
T{ teststack stack-depth -> 1 }T
T{ teststack stack-#free -> 3 }T
T{ teststack stack-base 1 cells+ -> teststack stack-top }T

2 teststack stack-push
3 teststack stack-push
4 teststack stack-push
[: 5 teststack stack-push ;] try ' x-stack-obj-overflow = ?assert
T{ teststack stack-max-depth -> 4 }T
T{ teststack stack-depth -> 4 }T
T{ teststack stack-#free -> 0 }T
T{ teststack stack-base 4 cells+ -> teststack stack-top }T

T{ teststack stack-pop -> 4 }T
T{ teststack stack-pop -> 3 }T
T{ teststack stack-pop -> 2 }T
T{ teststack stack-pop -> 1 }T
[: teststack stack-pop ;] try ' x-stack-obj-underflow = ?assert
T{ teststack stack-max-depth -> 4 }T
T{ teststack stack-depth -> 0 }T
T{ teststack stack-#free -> 4 }T
T{ teststack stack-base -> teststack stack-top }T

1 teststack stack-push
2 teststack stack-push
3 teststack stack-push
4 teststack stack-push

4 teststack stack-find dup ?assert
T{ @ -> 4 }T
2 teststack stack-find dup ?assert
T{ @ -> 2 }T
1 teststack stack-find dup ?assert
T{ @ -> 1 }T

T{ 7 teststack stack-find -> 0 }T

2 teststack stack-find teststack >stack-top
T{ teststack stack-max-depth -> 4 }T
T{ teststack stack-depth -> 1 }T
T{ teststack stack-#free -> 3 }T
T{ teststack stack-base cell+ -> teststack stack-top }T

T{ teststack stack-base teststack >stack-top -> }T
T{ teststack stack-max-depth -> 4 }T
T{ teststack stack-depth -> 0 }T
T{ teststack stack-#free -> 4 }T
T{ teststack stack-base -> teststack stack-top }T

\ ------------------------------------------------------------------------
TESTING KEYBOARD

.s cr
\ Start with clean slate
T{ -> }T

\ Increase repeat start because stack checking enabled makes us slow.
200 keyb-repeat-start-ticks !

\ Use software test mode for automated testing.
true keyb-sw-test-mode
keyb-sw-test-mode? ?assert

\ No more reports incoming so keyb-present flag should go off.
1000 sleep
keyb-present @ 0= ?assert

\ Verify we can hook into key-event-raw-hook
variable key-event-prev-raw-hook
key-event-raw-hook @ key-event-prev-raw-hook !
variable key-event-raw-hook-test-fired

0 key-event-raw-hook-test-fired !

: key-event-raw-hook-test
  ." key-event-raw-hook >>>" cr
  key-event-raw keyb-event. cr
  key-event-raw .scancode c@ SCANCODE-P = ?assert
  key-event-raw .modifiers c@ KEYMOD-LCTRL = ?assert
  key-event-raw .upndown c@ 0= ?assert
  key-event-raw .flags c@ 0= ?assert

  1 key-event-raw-hook-test-fired +!

  \ Only use the hook for 1 event, then restore the original event hook.
  key-event-prev-raw-hook @ key-event-raw-hook !
  ." <<<key-event-raw-hook" cr
;

' key-event-raw-hook-test key-event-raw-hook !

USB_HID_0_STATUS_USB_TYP_KEYB USB_HID_0_STATUS_USB_TYP!
1 USB_HID_0_KEY_MODS_LCTRL!

\ This write operation should trigger the hook
SCANCODE-Q 8 lshift SCANCODE-P or USB_HID_0_KEYS_ADDR !
\ Verify the hook was invoked, once.
key-event-raw-hook-test-fired @ 1 = ?assert

\ The test hook intercepted the P keypress.
\ The Q keypress should have ended up in the queue.
keyb-get-raw-event ( event )
dup keyb-event. cr
dup .scancode c@ SCANCODE-Q = ?assert
dup .modifiers c@ KEYMOD-LCTRL = ?assert
dup .upndown c@ 0 = ?assert
dup .flags c@ 0 = ?assert
drop

\ The queue should be empty now.
keyb-poll-raw-event 0= ?assert

\ Trigger key release of P and Q.
0 USB_HID_0_KEYS_ADDR !

\ Verify we received both key release events.
keyb-get-raw-event ( event )
dup keyb-event. cr
dup .scancode c@ SCANCODE-P = ?assert
dup .modifiers c@ KEYMOD-LCTRL = ?assert
dup .upndown c@ 0<> ?assert
dup .flags c@ 0 = ?assert
drop

keyb-get-raw-event ( event )
dup keyb-event. cr
dup .scancode c@ SCANCODE-Q = ?assert
dup .modifiers c@ KEYMOD-LCTRL = ?assert
dup .upndown c@ 0<> ?assert
dup .flags c@ 0= ?assert
drop

\ Lean on key A for 2s, should start repeating.
SCANCODE-A USB_HID_0_KEYS_ADDR !
2000 sleep
0 USB_HID_0_KEYS_ADDR !

." Keyboard events pending : "
keyb-#events-pending . cr

keyb-#events-pending 10 > ?assert

\ The 1st event is not a repeat event yet.
keyb-get-raw-event ( event )
dup keyb-event. cr
dup .scancode c@ SCANCODE-A = ?assert
dup .upndown c@ 0= ?assert
dup .flags c@ 0= ?assert
drop

\ The next events, up to the key release should be repeats.
[: 
  keyb-#events-pending 1- 0 do
    keyb-get-raw-event ( event )
    dup keyb-event. cr
    dup .scancode c@ SCANCODE-A = ?assert
    dup .upndown c@ 0= ?assert
    dup .flags c@ KEY-FLAG-REPEAT and ?assert
    drop
  loop
;] execute

\ The key release.
keyb-get-raw-event ( event )
dup keyb-event. cr
dup .scancode c@ SCANCODE-A = ?assert
dup .upndown c@ 0<> ?assert
dup .flags c@ 0= ?assert
drop

\ Queue should be empty now.
keyb-poll-raw-event 0= ?assert

\ Overflow queue with B keypress and releases.
[: 
  100 0 do
    SCANCODE-B USB_HID_0_KEYS_ADDR !
    0 USB_HID_0_KEYS_ADDR !
  loop
  \ These should not make it into the queue.
  100 0 do
    SCANCODE-B USB_HID_0_KEYS_ADDR !
  loop
  0 USB_HID_0_KEYS_ADDR !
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
    dup .scancode c@ SCANCODE-B = ?assert ( event )
    dup .flags c@ 0= ?assert ( event )
    drop ( )
  loop
;] execute

\ Not empty yet, but no longer in overflow.
keyb-overflow? 0= ?assert

\ Fetch the last evetn.
keyb-get-raw-event ( event )
dup keyb-event. cr
dup .scancode c@ SCANCODE-B = ?assert
dup .upndown c@ 0<> ?assert
dup .flags c@ 0= ?assert
drop

\ Configure D, E, F and G as no-repeat keys. Insert duplicates to make sure they are ignored.
SCANCODE-D SCANCODE-D SCANCODE-E SCANCODE-E
SCANCODE-F SCANCODE-F SCANCODE-G SCANCODE-G
keyb-no-repeat-key+
keyb-no-repeat-key+
keyb-no-repeat-key+
keyb-no-repeat-key+
keyb-no-repeat-key+
keyb-no-repeat-key+
keyb-no-repeat-key+
keyb-no-repeat-key+

keyb-no-repeat-keys@
SCANCODE-D = ?assert
SCANCODE-E = ?assert
SCANCODE-F = ?assert
SCANCODE-G = ?assert

\ Try to add one too many
[: SCANCODE-H keyb-no-repeat-key+ ;] try ' x-no-repeat-key-overflow = ?assert

\ Lean on those keys for 2s.
SCANCODE-D #24 lshift SCANCODE-F #16 lshift SCANCODE-E 8 lshift SCANCODE-G or or or USB_HID_0_KEYS_ADDR !
2000 sleep
0 USB_HID_0_KEYS_ADDR !

\ Should trigger exactly 4 keypresses and 4 key releases, no repeats.
." Keyboard events pending : "
keyb-#events-pending . cr
keyb-#events-pending 8 = ?assert

keyb-get-raw-event ( event )
dup .scancode c@ SCANCODE-G = ?assert
dup .upndown c@ 0= ?assert
dup .flags c@ 0= ?assert
drop

keyb-get-raw-event ( event )
dup .scancode c@ SCANCODE-E = ?assert
dup .upndown c@ 0= ?assert
dup .flags c@ 0= ?assert
drop

keyb-get-raw-event ( event )
dup .scancode c@ SCANCODE-F = ?assert
dup .upndown c@ 0= ?assert
dup .flags c@ 0= ?assert
drop

keyb-get-raw-event ( event )
dup .scancode c@ SCANCODE-D = ?assert
dup .upndown c@ 0= ?assert
dup .flags c@ 0= ?assert
drop

keyb-get-raw-event ( event )
dup .scancode c@ SCANCODE-G = ?assert
dup .upndown c@ 0<> ?assert
dup .flags c@ 0= ?assert
drop

keyb-get-raw-event ( event )
dup .scancode c@ SCANCODE-E = ?assert
dup .upndown c@ 0<> ?assert
dup .flags c@ 0= ?assert
drop

keyb-get-raw-event ( event )
dup .scancode c@ SCANCODE-F = ?assert
dup .upndown c@ 0<> ?assert
dup .flags c@ 0= ?assert
drop

keyb-get-raw-event ( event )
dup .scancode c@ SCANCODE-D = ?assert
dup .upndown c@ 0<> ?assert
dup .flags c@ 0= ?assert
drop

\ Remove the no-repeat keys again
SCANCODE-D SCANCODE-E SCANCODE-F SCANCODE-G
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
0 USB_HID_0_KEY_MODS_ADDR !

1 USB_HID_0_KEY_MODS_LCTRL!
SCANCODE-H USB_HID_0_KEYS_ADDR !
0 USB_HID_0_KEYS_ADDR !

1 USB_HID_0_KEY_MODS_LSHIFT!
SCANCODE-I USB_HID_0_KEYS_ADDR !
0 USB_HID_0_KEYS_ADDR !

1 USB_HID_0_KEY_MODS_LALT!
SCANCODE-J USB_HID_0_KEYS_ADDR !
0 USB_HID_0_KEYS_ADDR !

\ 4 keymods are pressed now, along with the K key
1 USB_HID_0_KEY_MODS_LMETA!
SCANCODE-K USB_HID_0_KEYS_ADDR !
0 USB_HID_0_KEYS_ADDR !

\ Pick up and check all the key events this generated.
keyb-get-raw-event ( event )
dup keyb-event. cr
dup .scancode c@ SCANCODE-H = ?assert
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
dup .scancode c@ SCANCODE-I = ?assert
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
dup .scancode c@ SCANCODE-J = ?assert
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
dup .scancode c@ SCANCODE-K = ?assert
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
0 USB_HID_0_KEY_MODS_ADDR !

1 USB_HID_0_KEY_MODS_RCTRL!
SCANCODE-H USB_HID_0_KEYS_ADDR !
0 USB_HID_0_KEYS_ADDR !

1 USB_HID_0_KEY_MODS_RSHIFT!
SCANCODE-I USB_HID_0_KEYS_ADDR !
0 USB_HID_0_KEYS_ADDR !

1 USB_HID_0_KEY_MODS_RALT!
SCANCODE-J USB_HID_0_KEYS_ADDR !
0 USB_HID_0_KEYS_ADDR !

1 USB_HID_0_KEY_MODS_RMETA!
SCANCODE-K USB_HID_0_KEYS_ADDR !
0 USB_HID_0_KEYS_ADDR !

keyb-get-raw-event ( event )
dup keyb-event. cr
dup .scancode c@ SCANCODE-H = ?assert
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
dup .scancode c@ SCANCODE-I = ?assert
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
dup .scancode c@ SCANCODE-J = ?assert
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
dup .scancode c@ SCANCODE-K = ?assert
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
SCANCODE-A USB_HID_0_KEYS_ADDR !
[: 30 0 do
    keyb-get-raw-event ( event )
    dup keyb-event. cr
    drop
  loop
;] execute
0 USB_HID_0_KEYS_ADDR !

\ Test keyboard queue reset: push some events, then reset and check if queue is empty.
SCANCODE-B USB_HID_0_KEYS_ADDR !
SCANCODE-C USB_HID_0_KEYS_ADDR !
SCANCODE-D USB_HID_0_KEYS_ADDR !
0 USB_HID_0_KEYS_ADDR !

keyb-#events-pending 0> ?assert
keyb-reset
keyb-#events-pending 0= ?assert

create KEYMAP-TST
( $00 ) 0 c, 0 c, 0 c, 0 c,
( $01 ) 0 c, 0 c, 0 c, 0 c,
( $02 ) 0 c, 0 c, 0 c, 0 c,
( $03 ) 0 c, 0 c, 0 c, 0 c,
( SCANCODE-A ) ASCII-LCASE-Q c, ASCII-UCASE-Q c, 0 c, 0 c,
( SCANCODE-B ) ASCII-LCASE-B c, ASCII-UCASE-B c, 0 c, 0 c,
( SCANCODE-C ) ASCII-LCASE-C c, ASCII-UCASE-C c, 0 c, 0 c,
( SCANCODE-D ) ASCII-LCASE-D c, ASCII-UCASE-D c, 0 c, 0 c,
( SCANCODE-E ) ASCII-LCASE-E c, ASCII-UCASE-E c, 0 c, 0 c,
( SCANCODE-F ) ASCII-LCASE-F c, ASCII-UCASE-F c, 0 c, 0 c,
( SCANCODE-G ) ASCII-LCASE-G c, ASCII-UCASE-G c, 0 c, 0 c,
( SCANCODE-H ) ASCII-LCASE-H c, ASCII-UCASE-H c, 0 c, 0 c,
( SCANCODE-I ) ASCII-LCASE-I c, ASCII-UCASE-I c, 0 c, 0 c,
( SCANCODE-J ) ASCII-LCASE-J c, ASCII-UCASE-J c, 0 c, 0 c,
( SCANCODE-K ) ASCII-LCASE-K c, ASCII-UCASE-K c, 0 c, 0 c,
( SCANCODE-L ) ASCII-LCASE-L c, ASCII-UCASE-L c, 0 c, 0 c,
( SCANCODE-M ) ASCII-COMMA c, ASCII-QUESTION c, 0 c, 0 c,
( SCANCODE-N ) ASCII-LCASE-N c, ASCII-UCASE-N c, 0 c, 0 c,
( SCANCODE-O ) ASCII-LCASE-O c, ASCII-UCASE-O c, 0 c, 0 c,
( SCANCODE-P ) ASCII-LCASE-P c, ASCII-UCASE-P c, 0 c, 0 c,
( SCANCODE-Q ) ASCII-LCASE-A c, ASCII-UCASE-A c, 0 c, 0 c,
( SCANCODE-R ) ASCII-LCASE-R c, ASCII-UCASE-R c, 0 c, 0 c,
( SCANCODE-S ) ASCII-LCASE-S c, ASCII-UCASE-S c, 0 c, 0 c,
( SCANCODE-T ) ASCII-LCASE-T c, ASCII-UCASE-T c, 0 c, 0 c,
( SCANCODE-U ) ASCII-LCASE-U c, ASCII-UCASE-U c, 0 c, 0 c,
( SCANCODE-V ) ASCII-LCASE-V c, ASCII-UCASE-V c, 0 c, 0 c,
( SCANCODE-W ) ASCII-LCASE-Z c, ASCII-UCASE-Z c, 0 c, 0 c,
( SCANCODE-X ) ASCII-LCASE-X c, ASCII-UCASE-X c, 0 c, 0 c,
( SCANCODE-Y ) ASCII-LCASE-Y c, ASCII-UCASE-Y c, 0 c, 0 c,
( SCANCODE-Z ) ASCII-LCASE-W c, ASCII-UCASE-W c, 0 c, 0 c,
( SCANCODE-1 ) ASCII-AMPERSAND c, ASCII-DIGIT-1 c, ASCII-PIPE c, 0 c,
( SCANCODE-2 ) 0 c, ASCII-DIGIT-2 c, ASCII-AT c, 0 c,
( SCANCODE-3 ) ASCII-QUOTE c, ASCII-DIGIT-3 c, ASCII-HASH c, 0 c,
( SCANCODE-4 ) ASCII-APOSTROPHE c, ASCII-DIGIT-4 c, ASCII-LBRACE c, 0 c,
( SCANCODE-5 ) ASCII-LPAREN c, ASCII-DIGIT-5 c, ASCII-LBRACKET c, 0 c,
( SCANCODE-6 ) 0 c, ASCII-DIGIT-6 c, ASCII-CARET c, 0 c,
( SCANCODE-7 ) 0 c, ASCII-DIGIT-7 c, 0 c, 0 c,
( SCANCODE-8 ) ASCII-EXCLAMATION c, ASCII-DIGIT-8 c, 0 c, 0 c,
( SCANCODE-9 ) 0 c, ASCII-DIGIT-9 c, ASCII-LBRACE c, 0 c,
( SCANCODE-0 ) 0 c, ASCII-DIGIT-0 c, ASCII-RBRACE c, 0 c,
( SCANCODE-ENTER ) ASCII-LF c, ASCII-LF c, 0 c, 0 c,
( SCANCODE-ESCAPE ) ASCII-ESC c, ASCII-ESC c, 0 c, 0 c,
( SCANCODE-BACKSPACE ) ASCII-BS c, ASCII-BS c, 0 c, 0 c,
( SCANCODE-TAB ) ASCII-HT c, ASCII-HT c, 0 c, 0 c,
( SCANCODE-SPACE ) ASCII-SPACE c, ASCII-SPACE c, 0 c, 0 c,
( SCANCODE-MINUS ) ASCII-RPAREN c, 0 c, 0 c, 0 c,
( SCANCODE-EQUAL ) ASCII-MINUS c, ASCII-UNDERSCORE c, 0 c, 0 c,
( SCANCODE-LEFTBRAKE ) ASCII-CARET c, 0 c, ASCII-LBRACKET c, 0 c,
( SCANCODE-RIGHTRACE ) ASCII-DOLLAR c, ASCII-ASTERISK c, ASCII-RBRACKET c, 0 c,
( SCANCODE-BACKSLASH ) 0 c, ASCII-BACKTICK c, 0 c, 0 c,
( SCANCODE-NONUS-HASH ) 0 c, 0 c, ASCII-BACKTICK c, 0 c,
( SCANCODE-SEMICOLON ) ASCII-LCASE-M c, ASCII-UCASE-M c, 0 c, 0 c,
( SCANCODE-APOSTROPHE ) 0 c, ASCII-PERCENT c, 0 c, 0 c,
( SCANCODE-GRAVE ) 0 c, 0 c, ASCII-BACKTICK c, 0 c,
( SCANCODE-COMMA ) ASCII-SEMICOLON c, ASCII-PERIOD c, 0 c, 0 c,
( SCANCODE-DOT ) ASCII-COLON c, ASCII-SLASH c, 0 c, 0 c,
( SCANCODE-SLASH ) ASCII-EQUAL c, ASCII-PLUS c, ASCII-TILDE c, 0 c,
( SCANCODE-CAPSLOCK ) 0 c, 0 c, 0 c, 0 c,
( SCANCODE-F1 ) KEY-F1 c, KEY-F1 c, KEY-F1 c, KEY-F1 c,
( SCANCODE-F2 ) KEY-F2 c, KEY-F2 c, KEY-F2 c, KEY-F2 c,
( SCANCODE-F3 ) KEY-F3 c, KEY-F3 c, KEY-F3 c, KEY-F3 c,
( SCANCODE-F4 ) KEY-F4 c, KEY-F4 c, KEY-F4 c, KEY-F4 c,
( SCANCODE-F5 ) KEY-F5 c, KEY-F5 c, KEY-F5 c, KEY-F5 c,
( SCANCODE-F6 ) KEY-F6 c, KEY-F6 c, KEY-F6 c, KEY-F6 c,
( SCANCODE-F7 ) KEY-F7 c, KEY-F7 c, KEY-F7 c, KEY-F7 c,
( SCANCODE-F8 ) KEY-F8 c, KEY-F8 c, KEY-F8 c, KEY-F8 c,
( SCANCODE-F9 ) KEY-F9 c, KEY-F9 c, KEY-F9 c, KEY-F9 c,
( SCANCODE-F10 ) KEY-F10 c, KEY-F10 c, KEY-F10 c, KEY-F10 c,
( SCANCODE-F11 ) KEY-F11 c, KEY-F11 c, KEY-F11 c, KEY-F11 c,
( SCANCODE-F12 ) KEY-F12 c, KEY-F12 c, KEY-F12 c, KEY-F12 c,
( SCANCODE-PRINTSCREEN ) KEY-PRTSCRN c, KEY-PRTSCRN c, KEY-PRTSCRN c, KEY-PRTSCRN c,
( SCANCODE-SCROLLLOCK ) KEY-SCROLL-LOCK c, KEY-SCROLL-LOCK c, KEY-SCROLL-LOCK c, KEY-SCROLL-LOCK c,
( SCANCODE-PAUSE ) KEY-PAUSE c, KEY-PAUSE c, KEY-PAUSE c, KEY-PAUSE c,
( SCANCODE-INSERT ) KEY-INSERT c, KEY-INSERT c, KEY-INSERT c, KEY-INSERT c,
( SCANCODE-HOME ) KEY-HOME c, KEY-HOME c, KEY-HOME c, KEY-HOME c,
( SCANCODE-PAGEUP ) KEY-PGUP c, KEY-PGUP c, KEY-PGUP c, KEY-PGUP c,
( SCANCODE-DELETE ) KEY-DELETE c, KEY-DELETE c, KEY-DELETE c, KEY-DELETE c,
( SCANCODE-END ) KEY-END c, KEY-END c, KEY-END c, KEY-END c,
( SCANCODE-PAGEDOWN ) KEY-PGDN c, KEY-PGDN c, KEY-PGDN c, KEY-PGDN c,
( SCANCODE-RIGHT ) KEY-RIGHT c, KEY-RIGHT c, KEY-RIGHT c, KEY-RIGHT c,
( SCANCODE-LEFT ) KEY-LEFT c, KEY-LEFT c, KEY-LEFT c, KEY-LEFT c,
( SCANCODE-DOWN ) KEY-DOWN c, KEY-DOWN c, KEY-DOWN c, KEY-DOWN c,
( SCANCODE-UP ) KEY-UP c, KEY-UP c, 0 c, 0 c,
( SCANCODE-NUMLOCK ) 0 c, 0 c, 0 c, 0 c,
( SCANCODE-KEYPAD-DIVIDE ) ASCII-SLASH c, ASCII-SLASH c, 0 c, 0 c,
( SCANCODE-KEYPAD-MULTIPLY ) ASCII-ASTERISK c, ASCII-ASTERISK c, 0 c, 0 c,
( SCANCODE-KEYPAD-MINUS ) ASCII-MINUS c, ASCII-MINUS c, 0 c, 0 c,
( SCANCODE-KEYPAD-PLUS ) ASCII-PLUS c, ASCII-PLUS c, 0 c, 0 c,
( SCANCODE-KEYPAD-ENTER ) ASCII-LF c, ASCII-LF c, 0 c, 0 c,

\ When a non-zero keyb-num-lock is configured, in the following section
\ the first column is the base key, the second column is the num-lock key,
\ the 3rd and fourth columns are not used.
\ When keyb-num-lock is set to 0, the same keymod to column mapping is used
\ as in the preceding section ( base, shift, altgr, the-rest )
( SCANCODE-KEYPAD-1 ) KEY-END c, ASCII-DIGIT-1 c, 0 c, 0 c,
( SCANCODE-KEYPAD-2 ) KEY-DOWN c, ASCII-DIGIT-2 c, 0 c, 0 c,
( SCANCODE-KEYPAD-3 ) KEY-PGDN c, ASCII-DIGIT-3 c, 0 c, 0 c,
( SCANCODE-KEYPAD-4 ) KEY-LEFT c, ASCII-DIGIT-4 c, 0 c, 0 c,
( SCANCODE-KEYPAD-5 ) 0 c, ASCII-DIGIT-5 c, 0 c, 0 c,
( SCANCODE-KEYPAD-6 ) KEY-RIGHT c, ASCII-DIGIT-6 c, 0 c, 0 c,
( SCANCODE-KEYPAD-7 ) KEY-HOME c, ASCII-DIGIT-7 c, 0 c, 0 c,
( SCANCODE-KEYPAD-8 ) KEY-UP c, ASCII-DIGIT-8 c, 0 c, 0 c,
( SCANCODE-KEYPAD-9 ) KEY-PGUP c, ASCII-DIGIT-9 c, 0 c, 0 c,
( SCANCODE-KEYPAD-0 ) KEY-INSERT c, ASCII-DIGIT-0 c, 0 c, 0 c,
( SCANCODE-KEYPAD-DOT ) KEY-DELETE c, ASCII-PERIOD c, 0 c, 0 c,

( SCANCODE-NONUS-BACKSLASH ) ASCII-LT c, ASCII-GT c, ASCII-BACKSLASH c, 0 c,
$ff c, $ff c, $ff c, $ff c, \ The keymap table must end with $ff-ff-ff-ff

KEYMAP-TST keyb-keymap!
SCANCODE-CAPSLOCK keyb-caps-lock-key!
SCANCODE-NUMLOCK keyb-num-lock-key!

0 USB_HID_0_KEY_MODS_ADDR !

SCANCODE-Q USB_HID_0_KEYS_ADDR !
0 USB_HID_0_KEYS_ADDR !
SCANCODE-CAPSLOCK USB_HID_0_KEYS_ADDR !
0 USB_HID_0_KEYS_ADDR !
SCANCODE-Q USB_HID_0_KEYS_ADDR !
0 USB_HID_0_KEYS_ADDR !
SCANCODE-CAPSLOCK USB_HID_0_KEYS_ADDR !
0 USB_HID_0_KEYS_ADDR !
SCANCODE-Q USB_HID_0_KEYS_ADDR !
0 USB_HID_0_KEYS_ADDR !

keyb-get-keydown-event
dup keyb-event. cr
dup .scancode c@ SCANCODE-Q = ?assert
dup .upndown c@ 0= ?assert
dup .flags c@ KEY-FLAG-MAPPED-EVENT = ?assert
dup .key c@ ASCII-LCASE-A = ?assert
drop

keyb-get-keydown-event
dup keyb-event. cr
dup .scancode c@ SCANCODE-Q = ?assert
dup .upndown c@ 0= ?assert
dup .flags c@ KEY-FLAG-CAPS-LOCK and ?assert
dup .key c@ ASCII-UCASE-A = ?assert
drop

keyb-get-keydown-event
dup keyb-event. cr
dup .scancode c@ SCANCODE-Q = ?assert
dup .upndown c@ 0= ?assert
dup .flags c@ KEY-FLAG-MAPPED-EVENT = ?assert
dup .key c@ ASCII-LCASE-A = ?assert
drop

SCANCODE-KEYPAD-1 USB_HID_0_KEYS_ADDR !
0 USB_HID_0_KEYS_ADDR !
SCANCODE-NUMLOCK USB_HID_0_KEYS_ADDR !
100 sleep
USB_HID_0_LEDS_NUM_LOCK@ 1 = ?assert
0 USB_HID_0_KEYS_ADDR !
SCANCODE-KEYPAD-1 USB_HID_0_KEYS_ADDR !
0 USB_HID_0_KEYS_ADDR !
SCANCODE-NUMLOCK USB_HID_0_KEYS_ADDR !
100 sleep
USB_HID_0_LEDS_NUM_LOCK@ 0 = ?assert
0 USB_HID_0_KEYS_ADDR !
SCANCODE-KEYPAD-1 USB_HID_0_KEYS_ADDR !
0 USB_HID_0_KEYS_ADDR !

keyb-get-keydown-event
dup keyb-event. cr
dup .scancode c@ SCANCODE-KEYPAD-1 = ?assert
dup .upndown c@ 0= ?assert
dup .flags c@ KEY-FLAG-MAPPED-EVENT = ?assert
dup .key c@ KEY-END = ?assert
drop

keyb-get-keydown-event
dup keyb-event. cr
dup .scancode c@ SCANCODE-KEYPAD-1 = ?assert
dup .upndown c@ 0= ?assert
dup .flags c@ KEY-FLAG-NUM-LOCK and ?assert
dup .key c@ ASCII-DIGIT-1 = ?assert
drop

keyb-get-keydown-event
dup keyb-event. cr
dup .scancode c@ SCANCODE-KEYPAD-1 = ?assert
dup .upndown c@ 0= ?assert
dup .flags c@ KEY-FLAG-MAPPED-EVENT = ?assert
dup .key c@ KEY-END = ?assert
drop

1 USB_HID_0_KEY_MODS_LSHIFT!

SCANCODE-Q USB_HID_0_KEYS_ADDR !
0 USB_HID_0_KEYS_ADDR !
SCANCODE-CAPSLOCK USB_HID_0_KEYS_ADDR !
100 sleep
USB_HID_0_LEDS_CAPS_LOCK@ 1 = ?assert
0 USB_HID_0_KEYS_ADDR !
SCANCODE-Q USB_HID_0_KEYS_ADDR !
0 USB_HID_0_KEYS_ADDR !
SCANCODE-CAPSLOCK USB_HID_0_KEYS_ADDR !
100 sleep
USB_HID_0_LEDS_CAPS_LOCK@ 0 = ?assert
0 USB_HID_0_KEYS_ADDR !
SCANCODE-Q USB_HID_0_KEYS_ADDR !
0 USB_HID_0_KEYS_ADDR !

keyb-get-keydown-event
dup keyb-event. cr
dup .scancode c@ SCANCODE-Q = ?assert
dup .upndown c@ 0= ?assert
dup .flags c@ KEY-FLAG-MAPPED-EVENT = ?assert
dup .key c@ ASCII-UCASE-A = ?assert
drop

keyb-get-keydown-event
dup keyb-event. cr
dup .scancode c@ SCANCODE-Q = ?assert
dup .upndown c@ 0= ?assert
dup .flags c@ KEY-FLAG-CAPS-LOCK and ?assert
dup .key c@ ASCII-LCASE-A = ?assert
drop

keyb-get-keydown-event
dup keyb-event. cr
dup .scancode c@ SCANCODE-Q = ?assert
dup .upndown c@ 0= ?assert
dup .flags c@ KEY-FLAG-MAPPED-EVENT = ?assert
dup .key c@ ASCII-UCASE-A = ?assert
drop

0 USB_HID_0_KEY_MODS_ADDR !
1 USB_HID_0_KEY_MODS_RALT!

SCANCODE-2 USB_HID_0_KEYS_ADDR !
0 USB_HID_0_KEYS_ADDR !

keyb-get-keydown-event
dup keyb-event. cr
dup .scancode c@ SCANCODE-2 = ?assert
dup .upndown c@ 0= ?assert
dup .flags c@ KEY-FLAG-MAPPED-EVENT = ?assert
dup .key c@ ASCII-AT = ?assert
drop

\ Turn off software test mode
false keyb-sw-test-mode
keyb-sw-test-mode? 0= ?assert

.s cr
\ End with clean slate
T{ -> }T

quit

\ ------------------------------------------------------------------------
TESTING DICTIONARY UTILITIES

begin-module tst-dict-utils
  : dict-utils-foo ." Testing dict utils" cr ;
  variable dict-utils-var
end-module

tst-dict-utils import

T{ ' dict-utils-foo inside-code>link link>code -> ' dict-utils-foo }T
T{ ' dict-utils-foo code>link link>code -> ' dict-utils-foo }T
T{ ' dict-utils-foo inside-code>link link>wid -> tst-dict-utils }T
T{ ' dict-utils-foo inside-code>link link>name count s" dict-utils-foo" compare -> true }T
dict-utils-var variable>link link>name count s" dict-utils-var" compare -> true }T

tst-dict-utils unimport

\ -------------------------------------------------------------------------
TESTING WORDLISTS

[: rm ;] try tst_dir/* drop
[: rm ;] try tst_dir drop

mkdir tst_dir

max-order 1+ array testwids

: testwids-init
  max-order 1+ 0 do
    wordlist i testwids !
  loop
;

testwids-init

[: max-order 1+ 0 do i testwids @ loop max-order 1+ set-order ;] try ' x-order-overflow = ?assert

[: 0 set-order ;] try ' x-empty-search-order = ?assert

[: forth max-order 1- 0 do i testwids @ loop max-order set-order ;] try 0= ?assert

get-order max-order = ?assert

[: 0 max-order 2- do i testwids @ = ?assert -1 +loop ;] execute

T{ -> forth }T

0 testwids @ set-current
get-current 0 testwids @ = ?assert

: wid-foo 0 testwids @ ;
: this-wid wid-foo ;

1 testwids @ set-current
get-current 1 testwids @ = ?assert

: wid-goo 1 testwids @ ;
: this-wid wid-goo ;

forth 1 set-order

T{ token wid-foo find drop -> 0 }T
T{ token wid-goo find drop -> 0 }T

forth 0 testwids @ 2 set-order
wid-foo 0 testwids @ = ?assert
T{ token wid-goo find drop -> 0 }T

0 testwids @ forth 2 set-order
wid-foo 0 testwids @ = ?assert
T{ token wid-goo find drop -> 0 }T

forth 1 testwids @ 2 set-order
wid-goo 1 testwids @ = ?assert
T{ token wid-foo find drop -> 0 }T

1 testwids @ forth 2 set-order
wid-goo 1 testwids @ = ?assert
T{ token wid-foo find drop -> 0 }T

forth 0 testwids @ 1 testwids @ 3 set-order
wid-foo 0 testwids @ = ?assert
wid-goo 1 testwids @ = ?assert
this-wid 1 testwids @ = ?assert

forth 1 testwids @ 0 testwids @ 3 set-order
wid-foo 0 testwids @ = ?assert
wid-goo 1 testwids @ = ?assert
this-wid 0 testwids @ = ?assert

[: 0 testwids @ wordlist-list ;] >file tst_dir/testwid0.log
[: 1 testwids @ wordlist-list ;] >file tst_dir/testwid1.log

s" tst_dir/testwid0.log" s" test/testwid0.ref" f_cmp ?assert
s" tst_dir/testwid1.log" s" test/testwid1.ref" f_cmp ?assert

0 testwids @ .wordlist
1 testwids @ .wordlist

.order

forth 1 set-order
forth set-current

\ -----------------------------------------------------------------------
TESTING MODULES

begin-module testmod
  : testmodword 5368 ;
end-module  

testmod wordlist-name@ count s" testmod" compare ?assert

testmod continue-module
  begin-module nestmod
    : nestmodword 9633 ;
  end-module
end-module

T{ s" testmodword" find -> 0 0 }T
T{ s" nestmodword" find -> 0 0 }T
T{ s" nestmod" find -> 0 0 }T

testmod import
T{ testmodword -> 5368 }T
T{ s" nestmodword" find -> 0 0 }T

nestmod import
T{ testmodword -> 5368 }T
T{ nestmodword -> 9633 }T

nestmod unimport
T{ testmodword -> 5368 }T
T{ s" nestmodword" find -> 0 0 }T

testmod unimport
T{ s" testmodword" find -> 0 0 }T
T{ s" nestmodword" find -> 0 0 }T
T{ s" nestmod" find -> 0 0 }T

T{ testmod :: testmodword -> 5368 }T
T{ testmod ::' testmodword execute -> 5368 }T
T{ [: testmod ::['] testmodword execute ;] execute -> 5368 }T
T{ testmod :: nestmod :: nestmodword -> 9633 }T
[: testmod :: testmodword ;] execute 5368 = ?assert
[: testmod :: nestmod :: nestmodword ;] execute 9633 = ?assert

T{ s" testmodword" find -> 0 0 }T
T{ s" nestmodword" find -> 0 0 }T
T{ s" nestmod" find -> 0 0 }T

begin-module sibmod
  testmod import
  : sibmodword testmodword ;
end-module

T{ s" testmodword" find -> 0 0 }T
T{ s" nestmodword" find -> 0 0 }T
T{ s" sibmodword" find -> 0 0 }T
T{ s" nestmod" find -> 0 0 }T

sibmod import

T{ s" testmodword" find -> 0 0 }T
T{ sibmodword -> 5368 }T

sibmod unimport

\ ------------------------------------------------------------------------
TESTING Basic Utilities

create tst-vec $baba , $abba , $baab , $abab ,

T{ $abba tst-vec 4 find-in -> tst-vec cell+ }T
T{ $baba tst-vec 4 find-in -> tst-vec }T
T{ $abab tst-vec 4 find-in -> tst-vec 3 cells+ }T
T{ $b0b0 tst-vec 4 find-in -> 0 }T

T{ 0 log2 -> 0 }T
T{ 1 log2 -> 0 }T
T{ 2 log2 -> 1 }T
T{ $401 log2 -> #11 }T
T{ #1024 log2 -> #10 }T
T{ #1023 log2 -> #10 }T
T{ $ffffffff log2 -> #32 }T

T{ 8 8/ -> 1 }T
T{ #81 8/ -> #10 }T
T{ #80 8/ -> #10 }T
T{ #79 8/ -> 9 }T
T{ 8 4/ -> 2 }T
T{ #81 4/ -> #20 }T
T{ #80 4/ -> #20 }T
T{ #79 4/ -> #19 }T


variable treg
$deadbeef treg !

treg $ff00 8 bitfield@ tregb1@
treg $ff00 8 bitfield! tregb1!
treg $ff0000 #16 bitfield@ tregb2@
treg $ff0000 #16 bitfield! tregb2!

T{ tregb1@ -> $be }T
T{ tregb2@ -> $ad }T
T{ $ffffff54 tregb1! -> }T
T{ $ffffff45 tregb2! -> }T
T{ tregb1@ -> $54 }T
T{ tregb2@ -> $45 }T
T{ treg @ -> $de4554ef }T

$deadbeef treg !

$f000 #12 bitfield16@ n3@
$000f #0  bitfield16@ n0@
$f000 #12 bitfield16! n3!
$000f #0  bitfield16! n0!

T{ treg n3@ -> $b }T
T{ treg n0@ -> $f }T

$fff5 treg n3!
$fff4 treg n0!

T{ treg @ -> $dead5ee4 }T

\ ------------------------------------------------------------------------
TESTING vec2

\ 1. Basic Vector Packing & Unpacking

T{  #10  #20 vec2 -> $0014000A }T  \ 10 ($A) in lower 16-bits, 20 ($14) in upper 16-bits
T{  #0    #0 vec2 -> 0          }T
T{ $FFFF $FFFF vec2 -> $FFFFFFFF }T  \ Maximum unsigned limits

\ Field Extractor Verification
T{ $0014000A vec2.x  -> #10  }T
T{ $0014000A vec2.y  -> #20  }T
T{ $0014000A vec2.xy -> #10 #20 }T

\ 2. Vector Addition (`vec2+`)

\ Standard clean addition
T{ #10 #20 vec2  #5 #2 vec2 vec2+ -> #15 #22 vec2 }T

\ Lower 16-bit X Overflow (Should roll over cleanly, NOT bleed into Y)
\ $FFFF + $0001 = $0000 (with no carry propagated to Y)
T{ $FFFF #10 vec2   1  #5 vec2 vec2+ -> 0 #15 vec2 }T

\ Upper 16-bit Y Overflow (Should roll over cleanly at the cell boundary)
T{ #10 $FFFF vec2   #5  1 vec2 vec2+ -> #15 0 vec2 }T

\ Simultaneous X and Y Overflow
T{ $FFFF $FFFF vec2  1  1 vec2 vec2+ -> 0 0 vec2 }T

\ 3. Vector Subtraction (`vec2-`)

\ Standard clean subtraction
T{ #20 #40 vec2  #5 #10 vec2 vec2- -> #15 #30 vec2 }T

\ X Underflow (Should wrap to $FFFF without corrupting Y)
T{   0 #10 vec2   1   0 vec2 vec2- -> $FFFF #10 vec2 }T

\ Y Underflow (Should wrap to $FFFF)
T{ #10   0 vec2   0   1 vec2 vec2- -> #10 $FFFF vec2 }T

\ 4. Dot Product (`vec2dot`)

\ Standard dot product: (3*5) + (4*6) = 15 + 24 = 39
T{ #3 #4 vec2  #5 #6 vec2 vec2dot -> #39 }T

\ Zero properties
T{ 0 0 vec2  #10 #10 vec2 vec2dot -> 0 }T

\ Orthogonal vectors (Dot product must equal 0)
T{ #0 #5 vec2  #5 #0 vec2 vec2dot -> 0 }T

\ 5. Scalar Multiplication (`vec2*`)

\ Standard clean multiplication
T{ #2 #4 vec2  #3 vec2* -> #6 #12 vec2 }T

\ X Multiplication Overflow (Verifies it cuts off safely at $FFFF instead of bleeding into Y)
\ #20000 * #4 = 80000 -> 80000 AND $FFFF = 14464 ($3880)
T{ #20000 #5 vec2  #4 vec2* -> #14464 #20 vec2 }T

\ Y Multiplication Overflow (Verifies it wraps cleanly at the 32-bit cell border)
\ #20 * #4 = 80; #20000 * #4 = 80000 -> 80000 AND $FFFF = 14464 ($3880)
T{ #5 #20000 vec2  #4 vec2* -> #20 #14464 vec2 }T

\ 6. Console Print Verification

: test-print CR #10 #20 vec2 .vec2 CR ;
[: #10 #20 vec2 .vec2 ;] >file tst_dir/vec2.log
s" tst_dir/vec2.log" s" test/vec2.log" f_cmp ?assert

\ ------------------------------------------------------------------------
TESTING VRAM ALLOCATOR

vera import
vram import

vram-reset

\ --- Single block allocation -----------------------------------------------

T{ 1 vram-alloc -> VERA_VRAM_BASE }T

VERA_VRAM_BASE vram-free

\ --- Allocation rounds up ---------------------------------------------------

T{ BLOCK-SZ-BYTES vram-alloc -> VERA_VRAM_BASE }T
VERA_VRAM_BASE vram-free

T{ BLOCK-SZ-BYTES 1+ vram-alloc -> VERA_VRAM_BASE }T
VERA_VRAM_BASE vram-free

\ --- Consecutive allocations ------------------------------------------------

1 vram-alloc constant a1
1 vram-alloc constant a2
1 vram-alloc constant a3

T{ a1 -> VERA_VRAM_BASE }T
T{ a2 -> VERA_VRAM_BASE BLOCK-SZ-BYTES + }T
T{ a3 -> VERA_VRAM_BASE BLOCK-SZ-BYTES 2* + }T

a1 vram-free
a2 vram-free
a3 vram-free

\ --- Reuse freed block ------------------------------------------------------

1 vram-alloc constant b1
1 vram-alloc constant b2

b1 vram-free

T{ 1 vram-alloc -> b1 }T

b2 vram-free
b1 vram-free

\ --- Multi-block allocation -------------------------------------------------

T{ BLOCK-SZ-BYTES 3 * vram-alloc
   -> VERA_VRAM_BASE }T

VERA_VRAM_BASE vram-free

\ --- Hole is too small ------------------------------------------------------

1 vram-alloc constant c1
1 vram-alloc constant c2
1 vram-alloc constant c3

c2 vram-free

\ Two-block allocation should skip the one-block hole.
T{ BLOCK-SZ-BYTES 2 * vram-alloc
   -> VERA_VRAM_BASE BLOCK-SZ-BYTES 3 * + }T

c1 vram-free
c3 vram-free
VERA_VRAM_BASE BLOCK-SZ-BYTES 3 * + vram-free

\ --- Allocate entire VRAM ---------------------------------------------------

T{ VERA_VRAM_SIZE_BYTES vram-alloc -> VERA_VRAM_BASE }T

VERA_VRAM_BASE vram-free

\ --- Immediate utility words --------------------------------------------
$1234 immediate-constant tst-imm-const

: imm-const-tst tst-imm-const literal ;

T{ imm-const-tst -> $1234 }T

: tst-compile-or-exec [: ." In tst-compile-or-exec" $5678 ;] compile-or-execute [immediate] ;

T{ [: tst-compile-or-exec ;] execute -> $5678 }T
T{ tst-compile-or-exec -> $5678 }T

\ ------------------------------------------------------------------------
TESTING anonymous lists and iterators

[: l{ 1 , 2 , 3 }l ;] execute
3 = ?assert
dup @ 1 = ?assert
dup cell+ @ 2 = ?assert
dup 2 cells+ @ 3 = ?assert
drop

[: h{ 4 h, 5 h, 6 }h ;] execute
3 = ?assert
dup h@ 4 = ?assert
2+ dup h@ 5 = ?assert
2+ h@ 6 = ?assert

[: c{ 7 c, 8 c, 9 }c ;] execute
3 = ?assert
dup c@ 7 = ?assert
1+ dup c@ 8 = ?assert
1+ c@ 9 = ?assert

3 stack-create iterstack

[: l{ 1 , 2 , 3 }l [: iterstack stack-push ;] iter ;] execute

T{ iterstack stack-pop -> 3 }T
T{ iterstack stack-pop -> 2 }T
T{ iterstack stack-pop -> 1 }T

[: h{ 4 h, 5 h, 6 }h [: iterstack stack-push ;] hiter ;] execute

T{ iterstack stack-pop -> 6 }T
T{ iterstack stack-pop -> 5 }T
T{ iterstack stack-pop -> 4 }T

[: c{ 7 c, 8 c, 9 }c [: iterstack stack-push ;] citer ;] execute

T{ iterstack stack-pop -> 9 }T
T{ iterstack stack-pop -> 8 }T
T{ iterstack stack-pop -> 7 }T

\ ------------------------------------------------------------------------
TESTING 2* 2/ LSHIFT RSHIFT

( WE TRUST 1S, INVERT, AND BITSSET?; WE WILL CONFIRM RSHIFT LATER )
1S 1 RSHIFT INVERT CONSTANT MSB
T{ MSB BITSSET? -> 0 0 }T

T{ 0S 2* -> 0S }T
T{ 1 2* -> 2 }T
T{ 4000 2* -> 8000 }T
T{ 1S 2* 1 XOR -> 1S }T
T{ MSB 2* -> 0S }T

T{ 0S 2/ -> 0S }T
T{ 1 2/ -> 0 }T
T{ 4000 2/ -> 2000 }T
T{ 1S 2/ -> 1S }T            \ MSB PROPOGATED
T{ 1S 1 XOR 2/ -> 1S }T
T{ MSB 2/ MSB AND -> MSB }T

T{ 1 0 LSHIFT -> 1 }T
T{ 1 1 LSHIFT -> 2 }T
T{ 1 2 LSHIFT -> 4 }T
T{ 1 $F LSHIFT -> $8000 }T         \ BIGGEST GUARANTEED SHIFT
T{ 1S 1 LSHIFT 1 XOR -> 1S }T
T{ MSB 1 LSHIFT -> 0 }T

T{ 1 0 RSHIFT -> 1 }T
T{ 1 1 RSHIFT -> 0 }T
T{ 2 1 RSHIFT -> 1 }T
T{ 4 2 RSHIFT -> 1 }T
T{ $8000 $F RSHIFT -> 1 }T         \ BIGGEST
T{ MSB 1 RSHIFT MSB AND -> 0 }T      \ RSHIFT ZERO FILLS MSBS
T{ MSB 1 RSHIFT 2* -> MSB }T

\ ------------------------------------------------------------------------
TESTING COMPARISONS: 0= = 0< < > U< MIN MAX
0 INVERT         CONSTANT MAX-UINT
0 INVERT 1 RSHIFT      CONSTANT MAX-INT
0 INVERT 1 RSHIFT INVERT   CONSTANT MIN-INT
0 INVERT 1 RSHIFT      CONSTANT MID-UINT
0 INVERT 1 RSHIFT INVERT   CONSTANT MID-UINT+1

0S CONSTANT <FALSE>
1S CONSTANT <TRUE>

T{ 0 0= -> <TRUE> }T
T{ 1 0= -> <FALSE> }T
T{ 2 0= -> <FALSE> }T
T{ -1 0= -> <FALSE> }T
T{ MAX-UINT 0= -> <FALSE> }T
T{ MIN-INT 0= -> <FALSE> }T
T{ MAX-INT 0= -> <FALSE> }T

T{ 0 0 = -> <TRUE> }T
T{ 1 1 = -> <TRUE> }T
T{ -1 -1 = -> <TRUE> }T
T{ 1 0 = -> <FALSE> }T
T{ -1 0 = -> <FALSE> }T
T{ 0 1 = -> <FALSE> }T
T{ 0 -1 = -> <FALSE> }T

T{ 0 0< -> <FALSE> }T
T{ -1 0< -> <TRUE> }T
T{ MIN-INT 0< -> <TRUE> }T
T{ 1 0< -> <FALSE> }T
T{ MAX-INT 0< -> <FALSE> }T

T{ 0 1 < -> <TRUE> }T
T{ 1 2 < -> <TRUE> }T
T{ -1 0 < -> <TRUE> }T
T{ -1 1 < -> <TRUE> }T
T{ MIN-INT 0 < -> <TRUE> }T
T{ MIN-INT MAX-INT < -> <TRUE> }T
T{ 0 MAX-INT < -> <TRUE> }T
T{ 0 0 < -> <FALSE> }T
T{ 1 1 < -> <FALSE> }T
T{ 1 0 < -> <FALSE> }T
T{ 2 1 < -> <FALSE> }T
T{ 0 -1 < -> <FALSE> }T
T{ 1 -1 < -> <FALSE> }T
T{ 0 MIN-INT < -> <FALSE> }T
T{ MAX-INT MIN-INT < -> <FALSE> }T
T{ MAX-INT 0 < -> <FALSE> }T

T{ 0 1 > -> <FALSE> }T
T{ 1 2 > -> <FALSE> }T
T{ -1 0 > -> <FALSE> }T
T{ -1 1 > -> <FALSE> }T
T{ MIN-INT 0 > -> <FALSE> }T
T{ MIN-INT MAX-INT > -> <FALSE> }T
T{ 0 MAX-INT > -> <FALSE> }T
T{ 0 0 > -> <FALSE> }T
T{ 1 1 > -> <FALSE> }T
T{ 1 0 > -> <TRUE> }T
T{ 2 1 > -> <TRUE> }T
T{ 0 -1 > -> <TRUE> }T
T{ 1 -1 > -> <TRUE> }T
T{ 0 MIN-INT > -> <TRUE> }T
T{ MAX-INT MIN-INT > -> <TRUE> }T
T{ MAX-INT 0 > -> <TRUE> }T

T{ 0 1 U< -> <TRUE> }T
T{ 1 2 U< -> <TRUE> }T
T{ 0 MID-UINT U< -> <TRUE> }T
T{ 0 MAX-UINT U< -> <TRUE> }T
T{ MID-UINT MAX-UINT U< -> <TRUE> }T
T{ 0 0 U< -> <FALSE> }T
T{ 1 1 U< -> <FALSE> }T
T{ 1 0 U< -> <FALSE> }T
T{ 2 1 U< -> <FALSE> }T
T{ MID-UINT 0 U< -> <FALSE> }T
T{ MAX-UINT 0 U< -> <FALSE> }T
T{ MAX-UINT MID-UINT U< -> <FALSE> }T

T{ 0 1 MIN -> 0 }T
T{ 1 2 MIN -> 1 }T
T{ -1 0 MIN -> -1 }T
T{ -1 1 MIN -> -1 }T
T{ MIN-INT 0 MIN -> MIN-INT }T
T{ MIN-INT MAX-INT MIN -> MIN-INT }T
T{ 0 MAX-INT MIN -> 0 }T
T{ 0 0 MIN -> 0 }T
T{ 1 1 MIN -> 1 }T
T{ 1 0 MIN -> 0 }T
T{ 2 1 MIN -> 1 }T
T{ 0 -1 MIN -> -1 }T
T{ 1 -1 MIN -> -1 }T
T{ 0 MIN-INT MIN -> MIN-INT }T
T{ MAX-INT MIN-INT MIN -> MIN-INT }T
T{ MAX-INT 0 MIN -> 0 }T

T{ 0 1 MAX -> 1 }T
T{ 1 2 MAX -> 2 }T
T{ -1 0 MAX -> 0 }T
T{ -1 1 MAX -> 1 }T
T{ MIN-INT 0 MAX -> 0 }T
T{ MIN-INT MAX-INT MAX -> MAX-INT }T
T{ 0 MAX-INT MAX -> MAX-INT }T
T{ 0 0 MAX -> 0 }T
T{ 1 1 MAX -> 1 }T
T{ 1 0 MAX -> 1 }T
T{ 2 1 MAX -> 2 }T
T{ 0 -1 MAX -> 0 }T
T{ 1 -1 MAX -> 1 }T
T{ 0 MIN-INT MAX -> 0 }T
T{ MAX-INT MIN-INT MAX -> MAX-INT }T
T{ MAX-INT 0 MAX -> MAX-INT }T

\ ------------------------------------------------------------------------
TESTING STACK OPS: 2DROP 2DUP 2OVER 2SWAP ?DUP DEPTH DROP DUP OVER ROT SWAP

T{ 1 2 2DROP -> }T
T{ 1 2 2DUP -> 1 2 1 2 }T
T{ 1 2 3 4 2OVER -> 1 2 3 4 1 2 }T
T{ 1 2 3 4 2SWAP -> 3 4 1 2 }T
T{ 0 ?DUP -> 0 }T
T{ 1 ?DUP -> 1 1 }T
T{ -1 ?DUP -> -1 -1 }T
T{ DEPTH -> 0 }T
T{ 0 DEPTH -> 0 1 }T
T{ 0 1 DEPTH -> 0 1 2 }T
T{ 0 DROP -> }T
T{ 1 2 DROP -> 1 }T
T{ 1 DUP -> 1 1 }T
T{ 1 2 OVER -> 1 2 1 }T
T{ 1 2 3 ROT -> 2 3 1 }T
T{ 1 2 SWAP -> 2 1 }T

\ ------------------------------------------------------------------------
TESTING >R R> R@

T{ : GR1 >R R> ; -> }T
T{ : GR2 >R R@ R> DROP ; -> }T
T{ 123 GR1 -> 123 }T
T{ 123 GR2 -> 123 }T
T{ 1S GR1 -> 1S }T   ( RETURN STACK HOLDS CELLS )

\ ------------------------------------------------------------------------
TESTING ADD/SUBTRACT: + - 1+ 1- ABS NEGATE

T{ 0 5 + -> 5 }T
T{ 5 0 + -> 5 }T
T{ 0 -5 + -> -5 }T
T{ -5 0 + -> -5 }T
T{ 1 2 + -> 3 }T
T{ 1 -2 + -> -1 }T
T{ -1 2 + -> 1 }T
T{ -1 -2 + -> -3 }T
T{ -1 1 + -> 0 }T
T{ MID-UINT 1 + -> MID-UINT+1 }T

T{ 0 5 - -> -5 }T
T{ 5 0 - -> 5 }T
T{ 0 -5 - -> 5 }T
T{ -5 0 - -> -5 }T
T{ 1 2 - -> -1 }T
T{ 1 -2 - -> 3 }T
T{ -1 2 - -> -3 }T
T{ -1 -2 - -> 1 }T
T{ 0 1 - -> -1 }T
T{ MID-UINT+1 1 - -> MID-UINT }T

T{ 0 1+ -> 1 }T
T{ -1 1+ -> 0 }T
T{ 1 1+ -> 2 }T
T{ MID-UINT 1+ -> MID-UINT+1 }T

T{ 2 1- -> 1 }T
T{ 1 1- -> 0 }T
T{ 0 1- -> -1 }T
T{ MID-UINT+1 1- -> MID-UINT }T

T{ 0 NEGATE -> 0 }T
T{ 1 NEGATE -> -1 }T
T{ -1 NEGATE -> 1 }T
T{ 2 NEGATE -> -2 }T
T{ -2 NEGATE -> 2 }T

T{ 0 ABS -> 0 }T
T{ 1 ABS -> 1 }T
T{ -1 ABS -> 1 }T
T{ MIN-INT ABS -> MID-UINT+1 }T

\ ------------------------------------------------------------------------
TESTING MULTIPLY: S>D * M* UM*

T{ 0 S>D -> 0 0 }T
T{ 1 S>D -> 1 0 }T
T{ 2 S>D -> 2 0 }T
T{ -1 S>D -> -1 -1 }T
T{ -2 S>D -> -2 -1 }T
T{ MIN-INT S>D -> MIN-INT -1 }T
T{ MAX-INT S>D -> MAX-INT 0 }T

T{ 0 0 M* -> 0 S>D }T
T{ 0 1 M* -> 0 S>D }T
T{ 1 0 M* -> 0 S>D }T
T{ 1 2 M* -> 2 S>D }T
T{ 2 1 M* -> 2 S>D }T
T{ 3 3 M* -> 9 S>D }T
T{ -3 3 M* -> -9 S>D }T
T{ 3 -3 M* -> -9 S>D }T
T{ -3 -3 M* -> 9 S>D }T
T{ 0 MIN-INT M* -> 0 S>D }T
T{ 1 MIN-INT M* -> MIN-INT S>D }T
T{ 2 MIN-INT M* -> 0 1S }T
T{ 0 MAX-INT M* -> 0 S>D }T
T{ 1 MAX-INT M* -> MAX-INT S>D }T
T{ 2 MAX-INT M* -> MAX-INT 1 LSHIFT 0 }T
T{ MIN-INT MIN-INT M* -> 0 MSB 1 RSHIFT }T
T{ MAX-INT MIN-INT M* -> MSB MSB 2/ }T
T{ MAX-INT MAX-INT M* -> 1 MSB 2/ INVERT }T

T{ 0 0 * -> 0 }T            \ TEST IDENTITIES
T{ 0 1 * -> 0 }T
T{ 1 0 * -> 0 }T
T{ 1 2 * -> 2 }T
T{ 2 1 * -> 2 }T
T{ 3 3 * -> 9 }T
T{ -3 3 * -> -9 }T
T{ 3 -3 * -> -9 }T
T{ -3 -3 * -> 9 }T

T{ MID-UINT+1 1 RSHIFT 2 * -> MID-UINT+1 }T
T{ MID-UINT+1 2 RSHIFT 4 * -> MID-UINT+1 }T
T{ MID-UINT+1 1 RSHIFT MID-UINT+1 OR 2 * -> MID-UINT+1 }T

T{ 0 0 UM* -> 0 0 }T
T{ 0 1 UM* -> 0 0 }T
T{ 1 0 UM* -> 0 0 }T
T{ 1 2 UM* -> 2 0 }T
T{ 2 1 UM* -> 2 0 }T
T{ 3 3 UM* -> 9 0 }T

T{ MID-UINT+1 1 RSHIFT 2 UM* -> MID-UINT+1 0 }T
T{ MID-UINT+1 2 UM* -> 0 1 }T
T{ MID-UINT+1 4 UM* -> 0 2 }T
T{ 1S 2 UM* -> 1S 1 LSHIFT 1 }T
T{ MAX-UINT MAX-UINT UM* -> 1 1 INVERT }T

\ ------------------------------------------------------------------------
TESTING DIVIDE: FM/MOD SM/REM UM/MOD */ */MOD / /MOD MOD

T{ 0 S>D 1 FM/MOD -> 0 0 }T
T{ 1 S>D 1 FM/MOD -> 0 1 }T
T{ 2 S>D 1 FM/MOD -> 0 2 }T
T{ -1 S>D 1 FM/MOD -> 0 -1 }T
T{ -2 S>D 1 FM/MOD -> 0 -2 }T
T{ 0 S>D -1 FM/MOD -> 0 0 }T
T{ 1 S>D -1 FM/MOD -> 0 -1 }T
T{ 2 S>D -1 FM/MOD -> 0 -2 }T
T{ -1 S>D -1 FM/MOD -> 0 1 }T
T{ -2 S>D -1 FM/MOD -> 0 2 }T
T{ 2 S>D 2 FM/MOD -> 0 1 }T
T{ -1 S>D -1 FM/MOD -> 0 1 }T
T{ -2 S>D -2 FM/MOD -> 0 1 }T
T{  7 S>D  3 FM/MOD -> 1 2 }T
T{  7 S>D -3 FM/MOD -> -2 -3 }T
T{ -7 S>D  3 FM/MOD -> 2 -3 }T
T{ -7 S>D -3 FM/MOD -> -1 2 }T
T{ MAX-INT S>D 1 FM/MOD -> 0 MAX-INT }T
T{ MIN-INT S>D 1 FM/MOD -> 0 MIN-INT }T
T{ MAX-INT S>D MAX-INT FM/MOD -> 0 1 }T
T{ MIN-INT S>D MIN-INT FM/MOD -> 0 1 }T
T{ 1S 1 4 FM/MOD -> 3 MAX-INT }T
T{ 1 MIN-INT M* 1 FM/MOD -> 0 MIN-INT }T
T{ 1 MIN-INT M* MIN-INT FM/MOD -> 0 1 }T
T{ 2 MIN-INT M* 2 FM/MOD -> 0 MIN-INT }T
T{ 2 MIN-INT M* MIN-INT FM/MOD -> 0 2 }T
T{ 1 MAX-INT M* 1 FM/MOD -> 0 MAX-INT }T
T{ 1 MAX-INT M* MAX-INT FM/MOD -> 0 1 }T
T{ 2 MAX-INT M* 2 FM/MOD -> 0 MAX-INT }T
T{ 2 MAX-INT M* MAX-INT FM/MOD -> 0 2 }T
T{ MIN-INT MIN-INT M* MIN-INT FM/MOD -> 0 MIN-INT }T
T{ MIN-INT MAX-INT M* MIN-INT FM/MOD -> 0 MAX-INT }T
T{ MIN-INT MAX-INT M* MAX-INT FM/MOD -> 0 MIN-INT }T
T{ MAX-INT MAX-INT M* MAX-INT FM/MOD -> 0 MAX-INT }T

T{ 0 S>D 1 SM/REM -> 0 0 }T
T{ 1 S>D 1 SM/REM -> 0 1 }T
T{ 2 S>D 1 SM/REM -> 0 2 }T
T{ -1 S>D 1 SM/REM -> 0 -1 }T
T{ -2 S>D 1 SM/REM -> 0 -2 }T
T{ 0 S>D -1 SM/REM -> 0 0 }T
T{ 1 S>D -1 SM/REM -> 0 -1 }T
T{ 2 S>D -1 SM/REM -> 0 -2 }T
T{ -1 S>D -1 SM/REM -> 0 1 }T
T{ -2 S>D -1 SM/REM -> 0 2 }T
T{ 2 S>D 2 SM/REM -> 0 1 }T
T{ -1 S>D -1 SM/REM -> 0 1 }T
T{ -2 S>D -2 SM/REM -> 0 1 }T
T{  7 S>D  3 SM/REM -> 1 2 }T
T{  7 S>D -3 SM/REM -> 1 -2 }T
T{ -7 S>D  3 SM/REM -> -1 -2 }T
T{ -7 S>D -3 SM/REM -> -1 2 }T
T{ MAX-INT S>D 1 SM/REM -> 0 MAX-INT }T
T{ MIN-INT S>D 1 SM/REM -> 0 MIN-INT }T
T{ MAX-INT S>D MAX-INT SM/REM -> 0 1 }T
T{ MIN-INT S>D MIN-INT SM/REM -> 0 1 }T
T{ 1S 1 4 SM/REM -> 3 MAX-INT }T
T{ 2 MIN-INT M* 2 SM/REM -> 0 MIN-INT }T
T{ 2 MIN-INT M* MIN-INT SM/REM -> 0 2 }T
T{ 2 MAX-INT M* 2 SM/REM -> 0 MAX-INT }T
T{ 2 MAX-INT M* MAX-INT SM/REM -> 0 2 }T
T{ MIN-INT MIN-INT M* MIN-INT SM/REM -> 0 MIN-INT }T
T{ MIN-INT MAX-INT M* MIN-INT SM/REM -> 0 MAX-INT }T
T{ MIN-INT MAX-INT M* MAX-INT SM/REM -> 0 MIN-INT }T
T{ MAX-INT MAX-INT M* MAX-INT SM/REM -> 0 MAX-INT }T

T{ 0 0 1 UM/MOD -> 0 0 }T
T{ 1 0 1 UM/MOD -> 0 1 }T
T{ 1 0 2 UM/MOD -> 1 0 }T
T{ 3 0 2 UM/MOD -> 1 1 }T
T{ MAX-UINT 2 UM* 2 UM/MOD -> 0 MAX-UINT }T
T{ MAX-UINT 2 UM* MAX-UINT UM/MOD -> 0 2 }T
T{ MAX-UINT MAX-UINT UM* MAX-UINT UM/MOD -> 0 MAX-UINT }T

: IFFLOORED
   [ -3 2 / -2 = INVERT ] LITERAL IF POSTPONE \ THEN ;

: IFSYM
   [ -3 2 / -1 = INVERT ] LITERAL IF POSTPONE \ THEN ;

\ THE SYSTEM MIGHT DO EITHER FLOORED OR SYMMETRIC DIVISION.
\ SINCE WE HAVE ALREADY TESTED M*, FM/MOD, AND SM/REM WE CAN USE THEM IN TEST.

IFFLOORED : T/MOD  >R S>D R> FM/MOD ;
IFFLOORED : T/     T/MOD SWAP DROP ;
IFFLOORED : TMOD   T/MOD DROP ;
IFFLOORED : T*/MOD >R M* R> FM/MOD ;
IFFLOORED : T*/    T*/MOD SWAP DROP ;
IFSYM     : T/MOD  >R S>D R> SM/REM ;
IFSYM     : T/     T/MOD SWAP DROP ;
IFSYM     : TMOD   T/MOD DROP ;
IFSYM     : T*/MOD >R M* R> SM/REM ;
IFSYM     : T*/    T*/MOD SWAP DROP ;

T{ 0 1 /MOD -> 0 1 T/MOD }T
T{ 1 1 /MOD -> 1 1 T/MOD }T
T{ 2 1 /MOD -> 2 1 T/MOD }T
T{ -1 1 /MOD -> -1 1 T/MOD }T
T{ -2 1 /MOD -> -2 1 T/MOD }T
T{ 0 -1 /MOD -> 0 -1 T/MOD }T
T{ 1 -1 /MOD -> 1 -1 T/MOD }T
T{ 2 -1 /MOD -> 2 -1 T/MOD }T
T{ -1 -1 /MOD -> -1 -1 T/MOD }T
T{ -2 -1 /MOD -> -2 -1 T/MOD }T
T{ 2 2 /MOD -> 2 2 T/MOD }T
T{ -1 -1 /MOD -> -1 -1 T/MOD }T
T{ -2 -2 /MOD -> -2 -2 T/MOD }T
T{ 7 3 /MOD -> 7 3 T/MOD }T
T{ 7 -3 /MOD -> 7 -3 T/MOD }T
T{ -7 3 /MOD -> -7 3 T/MOD }T
T{ -7 -3 /MOD -> -7 -3 T/MOD }T
T{ MAX-INT 1 /MOD -> MAX-INT 1 T/MOD }T
T{ MIN-INT 1 /MOD -> MIN-INT 1 T/MOD }T
T{ MAX-INT MAX-INT /MOD -> MAX-INT MAX-INT T/MOD }T
T{ MIN-INT MIN-INT /MOD -> MIN-INT MIN-INT T/MOD }T

T{ 0 1 / -> 0 1 T/ }T
T{ 1 1 / -> 1 1 T/ }T
T{ 2 1 / -> 2 1 T/ }T
T{ -1 1 / -> -1 1 T/ }T
T{ -2 1 / -> -2 1 T/ }T
T{ 0 -1 / -> 0 -1 T/ }T
T{ 1 -1 / -> 1 -1 T/ }T
T{ 2 -1 / -> 2 -1 T/ }T
T{ -1 -1 / -> -1 -1 T/ }T
T{ -2 -1 / -> -2 -1 T/ }T
T{ 2 2 / -> 2 2 T/ }T
T{ -1 -1 / -> -1 -1 T/ }T
T{ -2 -2 / -> -2 -2 T/ }T
T{ 7 3 / -> 7 3 T/ }T
T{ 7 -3 / -> 7 -3 T/ }T
T{ -7 3 / -> -7 3 T/ }T
T{ -7 -3 / -> -7 -3 T/ }T
T{ MAX-INT 1 / -> MAX-INT 1 T/ }T
T{ MIN-INT 1 / -> MIN-INT 1 T/ }T
T{ MAX-INT MAX-INT / -> MAX-INT MAX-INT T/ }T
T{ MIN-INT MIN-INT / -> MIN-INT MIN-INT T/ }T

T{ 0 1 MOD -> 0 1 TMOD }T
T{ 1 1 MOD -> 1 1 TMOD }T
T{ 2 1 MOD -> 2 1 TMOD }T
T{ -1 1 MOD -> -1 1 TMOD }T
T{ -2 1 MOD -> -2 1 TMOD }T
T{ 0 -1 MOD -> 0 -1 TMOD }T
T{ 1 -1 MOD -> 1 -1 TMOD }T
T{ 2 -1 MOD -> 2 -1 TMOD }T
T{ -1 -1 MOD -> -1 -1 TMOD }T
T{ -2 -1 MOD -> -2 -1 TMOD }T
T{ 2 2 MOD -> 2 2 TMOD }T
T{ -1 -1 MOD -> -1 -1 TMOD }T
T{ -2 -2 MOD -> -2 -2 TMOD }T
T{ 7 3 MOD -> 7 3 TMOD }T
T{ 7 -3 MOD -> 7 -3 TMOD }T
T{ -7 3 MOD -> -7 3 TMOD }T
T{ -7 -3 MOD -> -7 -3 TMOD }T
T{ MAX-INT 1 MOD -> MAX-INT 1 TMOD }T
T{ MIN-INT 1 MOD -> MIN-INT 1 TMOD }T
T{ MAX-INT MAX-INT MOD -> MAX-INT MAX-INT TMOD }T
T{ MIN-INT MIN-INT MOD -> MIN-INT MIN-INT TMOD }T

T{ 0 2 1 */ -> 0 2 1 T*/ }T
T{ 1 2 1 */ -> 1 2 1 T*/ }T
T{ 2 2 1 */ -> 2 2 1 T*/ }T
T{ -1 2 1 */ -> -1 2 1 T*/ }T
T{ -2 2 1 */ -> -2 2 1 T*/ }T
T{ 0 2 -1 */ -> 0 2 -1 T*/ }T
T{ 1 2 -1 */ -> 1 2 -1 T*/ }T
T{ 2 2 -1 */ -> 2 2 -1 T*/ }T
T{ -1 2 -1 */ -> -1 2 -1 T*/ }T
T{ -2 2 -1 */ -> -2 2 -1 T*/ }T
T{ 2 2 2 */ -> 2 2 2 T*/ }T
T{ -1 2 -1 */ -> -1 2 -1 T*/ }T
T{ -2 2 -2 */ -> -2 2 -2 T*/ }T
T{ 7 2 3 */ -> 7 2 3 T*/ }T
T{ 7 2 -3 */ -> 7 2 -3 T*/ }T
T{ -7 2 3 */ -> -7 2 3 T*/ }T
T{ -7 2 -3 */ -> -7 2 -3 T*/ }T
T{ MAX-INT 2 MAX-INT */ -> MAX-INT 2 MAX-INT T*/ }T
T{ MIN-INT 2 MIN-INT */ -> MIN-INT 2 MIN-INT T*/ }T

T{ 0 2 1 */MOD -> 0 2 1 T*/MOD }T
T{ 1 2 1 */MOD -> 1 2 1 T*/MOD }T
T{ 2 2 1 */MOD -> 2 2 1 T*/MOD }T
T{ -1 2 1 */MOD -> -1 2 1 T*/MOD }T
T{ -2 2 1 */MOD -> -2 2 1 T*/MOD }T
T{ 0 2 -1 */MOD -> 0 2 -1 T*/MOD }T
T{ 1 2 -1 */MOD -> 1 2 -1 T*/MOD }T
T{ 2 2 -1 */MOD -> 2 2 -1 T*/MOD }T
T{ -1 2 -1 */MOD -> -1 2 -1 T*/MOD }T
T{ -2 2 -1 */MOD -> -2 2 -1 T*/MOD }T
T{ 2 2 2 */MOD -> 2 2 2 T*/MOD }T
T{ -1 2 -1 */MOD -> -1 2 -1 T*/MOD }T
T{ -2 2 -2 */MOD -> -2 2 -2 T*/MOD }T
T{ 7 2 3 */MOD -> 7 2 3 T*/MOD }T
T{ 7 2 -3 */MOD -> 7 2 -3 T*/MOD }T
T{ -7 2 3 */MOD -> -7 2 3 T*/MOD }T
T{ -7 2 -3 */MOD -> -7 2 -3 T*/MOD }T
T{ MAX-INT 2 MAX-INT */MOD -> MAX-INT 2 MAX-INT T*/MOD }T
T{ MIN-INT 2 MIN-INT */MOD -> MIN-INT 2 MIN-INT T*/MOD }T

\ ------------------------------------------------------------------------
TESTING HERE , @ ! CELL+ CELLS C, C@ C! CHARS 2@ 2! ALIGN ALIGNED +! ALLOT

HERE 1 ALLOT
HERE
CONSTANT 2NDA
CONSTANT 1STA
T{ 1STA 2NDA U< -> <TRUE> }T      \ HERE MUST GROW WITH ALLOT
T{ 1STA 1+ -> 2NDA }T         \ ... BY ONE ADDRESS UNIT
( MISSING TEST: NEGATIVE ALLOT )

\ Added by GWJ so that ALIGN can be used before , (comma) is tested
1 ALIGNED CONSTANT ALMNT   \ -- 1|2|4|8 for 8|16|32|64 bit alignment
ALIGN
T{ HERE 1 ALLOT ALIGN HERE SWAP - ALMNT = -> <TRUE> }T
\ End of extra test

HERE 1 ,
HERE 2 ,
CONSTANT 2ND
CONSTANT 1ST
T{ 1ST 2ND U< -> <TRUE> }T         \ HERE MUST GROW WITH ALLOT
T{ 1ST CELL+ -> 2ND }T         \ ... BY ONE CELL
T{ 1ST 1 CELLS + -> 2ND }T
T{ 1ST @ 2ND @ -> 1 2 }T
T{ 5 1ST ! -> }T
T{ 1ST @ 2ND @ -> 5 2 }T
T{ 6 2ND ! -> }T
T{ 1ST @ 2ND @ -> 5 6 }T
T{ 1ST 2@ -> 6 5 }T
T{ 2 1 1ST 2! -> }T
T{ 1ST 2@ -> 2 1 }T
T{ 1S 1ST !  1ST @ -> 1S }T      \ CAN STORE CELL-WIDE VALUE

HERE 1 C,
HERE 2 C,
CONSTANT 2NDC
CONSTANT 1STC
T{ 1STC 2NDC U< -> <TRUE> }T      \ HERE MUST GROW WITH ALLOT
T{ 1STC CHAR+ -> 2NDC }T         \ ... BY ONE CHAR
T{ 1STC 1 CHARS + -> 2NDC }T
T{ 1STC C@ 2NDC C@ -> 1 2 }T
T{ 3 1STC C! -> }T
T{ 1STC C@ 2NDC C@ -> 3 2 }T
T{ 4 2NDC C! -> }T
T{ 1STC C@ 2NDC C@ -> 3 4 }T

HERE 1 H,
HERE 2 H,
CONSTANT 2NDH
CONSTANT 1STH
T{ 1STH 2+ -> 2NDH }T

ALIGN 1 ALLOT HERE HALIGN HERE ALIGN HERE 3 CELLS ALLOT
CONSTANT A-ADDR CONSTANT HA-ADDR CONSTANT UA-ADDR
T{ UA-ADDR HALIGNED -> HA-ADDR }T
T{ UA-ADDR ALIGNED -> A-ADDR }T
T{ HA-ADDR ALIGNED -> A-ADDR }T
T{    1 A-ADDR C!  A-ADDR C@ ->    1 }T
T{ 1234 A-ADDR  !  A-ADDR  @ -> 1234 }T
T{ 123 456 A-ADDR 2!  A-ADDR 2@ -> 123 456 }T
T{ 2 A-ADDR CHAR+ C!  A-ADDR CHAR+ C@ -> 2 }T
T{ 3 A-ADDR CELL+ C!  A-ADDR CELL+ C@ -> 3 }T
T{ 1234 A-ADDR CELL+ !  A-ADDR CELL+ @ -> 1234 }T
T{ 123 456 A-ADDR CELL+ 2!  A-ADDR CELL+ 2@ -> 123 456 }T

: BITS ( X -- U )
   0 SWAP BEGIN DUP WHILE DUP MSB AND IF >R 1+ R> THEN 2* REPEAT DROP ;
( CHARACTERS >= 1 AU, <= SIZE OF CELL, >= 8 BITS )
T{ 1 CHARS 1 < -> <FALSE> }T
T{ 1 CHARS 1 CELLS > -> <FALSE> }T
( TBD: HOW TO FIND NUMBER OF BITS? )

( CELLS >= 1 AU, INTEGRAL MULTIPLE OF CHAR SIZE, >= 16 BITS )
T{ 1 CELLS 1 < -> <FALSE> }T
T{ 1 CELLS 1 CHARS MOD -> 0 }T
T{ 1S BITS 10 < -> <FALSE> }T

T{ 0 1ST ! -> }T
T{ 1 1ST +! -> }T
T{ 1ST @ -> 1 }T
T{ -1 1ST +! 1ST @ -> 0 }T

align here 0 c, halign here 0 c, halign here
constant 3rdha
constant 2ndha
constant 1stha
T{ 1stha 2+ -> 2ndha }T
T{ 2ndha 2+ -> 3rdha }T

align 0 c, here align here
constant 2ndal
constant 1stal
T{ 1stal 3 + -> 2ndal }T
T{ 2ndal 3 and -> 0 }T

\ ------------------------------------------------------------------------
TESTING CHAR [CHAR] [ ] BL S"

T{ BL -> $20 }T
T{ CHAR X -> $58 }T
T{ CHAR HELLO -> $48 }T
T{ : GC1 [CHAR] X ; -> }T
T{ : GC2 [CHAR] HELLO ; -> }T
T{ GC1 -> $58 }T
T{ GC2 -> $48 }T
T{ : GC3 [ GC1 ] LITERAL ; -> }T
T{ GC3 -> $58 }T
T{ : GC4 S" XY" ; -> }T
T{ GC4 SWAP DROP -> 2 }T
T{ GC4 DROP DUP C@ SWAP CHAR+ C@ -> $58 $59 }T

\ ------------------------------------------------------------------------
TESTING ' ['] FIND EXECUTE [immediate] COUNT LITERAL POSTPONE STATE

T{ : GT1 123 ; -> }T
T{ ' GT1 EXECUTE -> 123 }T
T{ : GT2 ['] GT1 ; [immediate] -> }T
T{ GT2 EXECUTE -> 123 }T

\ HERE 3 C, CHAR G C, CHAR T C, CHAR 1 C, CONSTANT GT1STRING
\ HERE 3 C, CHAR G C, CHAR T C, CHAR 2 C, CONSTANT GT2STRING
\ T{ GT1STRING FIND -> ' GT1 -1 }T
\ T{ GT2STRING FIND -> ' GT2 1 }T
\ ( HOW TO SEARCH FOR NON-EXISTENT WORD? )
\ T{ : GT3 GT2 LITERAL ; -> }T
\ T{ GT3 -> ' GT1 }T
\ T{ GT1STRING COUNT -> GT1STRING CHAR+ 3 }T

T{ : GT4 POSTPONE GT1 ; [immediate] -> }T
T{ : GT5 GT4 ; -> }T
T{ GT5 -> 123 }T
T{ : GT6 345 ; [immediate] -> }T
T{ : GT7 POSTPONE GT6 ; -> }T
T{ GT7 -> 345 }T

T{ : GT8 STATE @ ; [immediate] -> }T
T{ GT8 -> 0 }T
\ T{ : GT9 GT8 LITERAL ; -> }T
\ T{ GT9 0= -> <FALSE> }T

\ ------------------------------------------------------------------------
TESTING IF ELSE THEN BEGIN WHILE REPEAT UNTIL RECURSE

T{ : GI1 IF 123 THEN ; -> }T
T{ : GI2 IF 123 ELSE 234 THEN ; -> }T
T{ 0 GI1 -> }T
T{ 1 GI1 -> 123 }T
T{ -1 GI1 -> 123 }T
T{ 0 GI2 -> 234 }T
T{ 1 GI2 -> 123 }T
T{ -1 GI1 -> 123 }T

T{ : GI3 BEGIN DUP 5 < WHILE DUP 1+ REPEAT ; -> }T
T{ 0 GI3 -> 0 1 2 3 4 5 }T
T{ 4 GI3 -> 4 5 }T
T{ 5 GI3 -> 5 }T
T{ 6 GI3 -> 6 }T

T{ : GI4 BEGIN DUP 1+ DUP 5 > UNTIL ; -> }T
T{ 3 GI4 -> 3 4 5 6 }T
T{ 5 GI4 -> 5 6 }T
T{ 6 GI4 -> 6 7 }T

T{ : GI5 BEGIN DUP 2 >
         WHILE DUP 5 < WHILE DUP 1+ REPEAT 123 ELSE 345 THEN ; -> }T
T{ 1 GI5 -> 1 345 }T
T{ 2 GI5 -> 2 345 }T
T{ 3 GI5 -> 3 4 5 123 }T
T{ 4 GI5 -> 4 5 123 }T
T{ 5 GI5 -> 5 123 }T

T{ : GI6 ( N -- 0,1,..N ) DUP IF DUP >R 1- RECURSE R> THEN ; -> }T
T{ 0 GI6 -> 0 }T
T{ 1 GI6 -> 0 1 }T
T{ 2 GI6 -> 0 1 2 }T
T{ 3 GI6 -> 0 1 2 3 }T
T{ 4 GI6 -> 0 1 2 3 4 }T

\ ------------------------------------------------------------------------
TESTING DO LOOP +LOOP I J UNLOOP LEAVE EXIT

T{ : GD1 DO I LOOP ; -> }T
T{ 4 1 GD1 -> 1 2 3 }T
T{ 2 -1 GD1 -> -1 0 1 }T
T{ MID-UINT+1 MID-UINT GD1 -> MID-UINT }T

T{ : GD2 DO I -1 +LOOP ; -> }T
T{ 1 4 GD2 -> 4 3 2 1 }T
T{ -1 2 GD2 -> 2 1 0 -1 }T
T{ MID-UINT MID-UINT+1 GD2 -> MID-UINT+1 MID-UINT }T

T{ : GD3 DO 1 0 DO J LOOP LOOP ; -> }T
T{ 4 1 GD3 -> 1 2 3 }T
T{ 2 -1 GD3 -> -1 0 1 }T
T{ MID-UINT+1 MID-UINT GD3 -> MID-UINT }T

T{ : GD4 DO 1 0 DO J LOOP -1 +LOOP ; -> }T
T{ 1 4 GD4 -> 4 3 2 1 }T
T{ -1 2 GD4 -> 2 1 0 -1 }T
T{ MID-UINT MID-UINT+1 GD4 -> MID-UINT+1 MID-UINT }T

T{ : GD5 123 SWAP 0 DO I 4 > IF DROP 234 LEAVE THEN LOOP ; -> }T
T{ 1 GD5 -> 123 }T
T{ 5 GD5 -> 123 }T
T{ 6 GD5 -> 234 }T

T{ : GD6  ( PAT: T{0 0},{0 0}{1 0}{1 1},{0 0}{1 0}{1 1}{2 0}{2 1}{2 2} )
   0 SWAP 0 DO
      I 1+ 0 DO I J + 3 = IF I UNLOOP I UNLOOP EXIT THEN 1+ LOOP
    LOOP ; -> }T
T{ 1 GD6 -> 1 }T
T{ 2 GD6 -> 3 }T
T{ 3 GD6 -> 4 1 2 }T

\ ------------------------------------------------------------------------
TESTING DEFINING WORDS: : ; CONSTANT VARIABLE CREATE DOES> >BODY

T{ 123 CONSTANT X123 -> }T
T{ X123 -> 123 }T
T{ : EQU CONSTANT ; -> }T
T{ X123 EQU Y123 -> }T
T{ Y123 -> 123 }T

T{ VARIABLE V1 -> }T
T{ 123 V1 ! -> }T
T{ V1 @ -> 123 }T

\ T{ : NOP : POSTPONE ; ; -> }T
\ T{ NOP NOP1 NOP NOP2 -> }T
\ T{ NOP1 -> }T
\ T{ NOP2 -> }T

T{ : DOES1 DOES> @ 1 + ; -> }T
T{ : DOES2 DOES> @ 2 + ; -> }T
T{ CREATE CR1 -> }T
T{ CR1 -> HERE }T
T{ ' CR1 >BODY -> HERE }T
T{ 1 , -> }T
T{ CR1 @ -> 1 }T
T{ DOES1 -> }T
T{ CR1 -> 2 }T
T{ DOES2 -> }T
T{ CR1 -> 3 }T

T{ : WEIRD: CREATE DOES> 1 + DOES> 2 + ; -> }T
T{ WEIRD: W1 -> }T
T{ ' W1 >BODY -> HERE }T
T{ W1 -> HERE 1 + }T
T{ W1 -> HERE 2 + }T

\ ------------------------------------------------------------------------
TESTING EVALUATE

: GE1 S" 123" ; [immediate]
: GE2 S" 123 1+" ; [immediate]
: GE3 S" : GE4 345 ;" ;
: GE5 EVALUATE ; [immediate]

T{ GE1 EVALUATE -> 123 }T         ( TEST EVALUATE IN INTERP. STATE )
T{ GE2 EVALUATE -> 124 }T
T{ GE3 EVALUATE -> }T
T{ GE4 -> 345 }T

T{ : GE6 GE1 GE5 ; -> }T         ( TEST EVALUATE IN COMPILE STATE )
T{ GE6 -> 123 }T
T{ : GE7 GE2 GE5 ; -> }T
T{ GE7 -> 124 }T

\ ------------------------------------------------------------------------
TESTING SOURCE >IN WORD

: GS1 S" SOURCE" 2DUP EVALUATE
       >R SWAP >R = R> R> = ;
T{ GS1 -> <TRUE> <TRUE> }T

VARIABLE SCANS
: RESCAN?  -1 SCANS +! SCANS @ IF 0 >IN ! THEN ;

T{ 2 SCANS !
345 RESCAN?
-> 345 345 }T

: GS2  5 SCANS ! S" 123 RESCAN?" EVALUATE ;
T{ GS2 -> 123 123 123 123 123 }T

: GS3 WORD COUNT SWAP C@ ;
T{ BL GS3 HELLO -> 5 CHAR H }T
T{ CHAR " GS3 GOODBYE" -> 7 CHAR G }T
T{ BL GS3
DROP -> 0 }T            \ BLANK LINE RETURN ZERO-LENGTH STRING

: GS4 SOURCE >IN ! DROP ;
T{ GS4 123 456
-> }T

\ ------------------------------------------------------------------------
TESTING <# # #S #> HOLD SIGN BASE >NUMBER HEX DECIMAL

HEX

: S=  \ ( ADDR1 C1 ADDR2 C2 -- T/F ) COMPARE TWO STRINGS.
   >R SWAP R@ = IF         \ MAKE SURE STRINGS HAVE SAME LENGTH
      R> ?DUP IF         \ IF NON-EMPTY STRINGS
    0 DO
       OVER C@ OVER C@ - IF 2DROP <FALSE> UNLOOP EXIT THEN
       SWAP CHAR+ SWAP CHAR+
         LOOP
      THEN
      2DROP <TRUE>         \ IF WE GET HERE, STRINGS MATCH
   ELSE
      R> DROP 2DROP <FALSE>      \ LENGTHS MISMATCH
   THEN ;

: GP1  <# 41 HOLD 42 HOLD 0 0 #> S" BA" S= ;
T{ GP1 -> <TRUE> }T

: GP2  <# -1 SIGN 0 SIGN -1 SIGN 0 0 #> S" --" S= ;
T{ GP2 -> <TRUE> }T

: GP3  <# 1 0 # # #> S" 01" S= ;
T{ GP3 -> <TRUE> }T

: GP4  <# 1 0 #S #> S" 1" S= ;
T{ GP4 -> <TRUE> }T

24 CONSTANT MAX-BASE         \ BASE 2 .. 36
: COUNT-BITS
   0 0 INVERT BEGIN DUP WHILE >R 1+ R> 2* REPEAT DROP ;
COUNT-BITS 2* CONSTANT #BITS-UD      \ NUMBER OF BITS IN UD

: GP5
   BASE @ <TRUE>
   MAX-BASE 1+ 2 DO         \ FOR EACH POSSIBLE BASE
      I BASE !            \ TBD: ASSUMES BASE WORKS
      I 0 <# #S #> S" 10" S= AND
   LOOP
   SWAP BASE ! ;
T{ GP5 -> <TRUE> }T

: GP6
   BASE @ >R  2 BASE !
   MAX-UINT MAX-UINT <# #S #>      \ MAXIMUM UD TO BINARY
   R> BASE !            \ S: C-ADDR U
   DUP #BITS-UD = SWAP
   0 DO               \ S: C-ADDR FLAG
      OVER C@ [CHAR] 1 = AND      \ ALL ONES
      >R CHAR+ R>
   LOOP SWAP DROP ;
T{ GP6 -> <TRUE> }T

: GP7
   BASE @ >R    MAX-BASE BASE !
   <TRUE>
   A 0 DO
      I 0 <# #S #>
      1 = SWAP C@ I 30 + = AND AND
   LOOP
   MAX-BASE A DO
      I 0 <# #S #>
      1 = SWAP C@ 41 I A - + = AND AND
   LOOP
   R> BASE ! ;

T{ GP7 -> <TRUE> }T

\  \ >NUMBER TESTS
\  CREATE GN-BUF 0 C,
\  : GN-STRING   GN-BUF 1 ;
\  : GN-CONSUMED   GN-BUF CHAR+ 0 ;
\  : GN'      [CHAR] ' WORD CHAR+ C@ GN-BUF C!  GN-STRING ;
\
\  T{ 0 0 GN' 0' >NUMBER -> 0 0 GN-CONSUMED }T
\  T{ 0 0 GN' 1' >NUMBER -> 1 0 GN-CONSUMED }T
\  T{ 1 0 GN' 1' >NUMBER -> BASE @ 1+ 0 GN-CONSUMED }T
\  T{ 0 0 GN' -' >NUMBER -> 0 0 GN-STRING }T   \ SHOULD FAIL TO CONVERT THESE
\  T{ 0 0 GN' +' >NUMBER -> 0 0 GN-STRING }T
\  T{ 0 0 GN' .' >NUMBER -> 0 0 GN-STRING }T
\
\  : >NUMBER-BASED
\     BASE @ >R BASE ! >NUMBER R> BASE ! ;
\
\  T{ 0 0 GN' 2' 10 >NUMBER-BASED -> 2 0 GN-CONSUMED }T
\  T{ 0 0 GN' 2'  2 >NUMBER-BASED -> 0 0 GN-STRING }T
\  T{ 0 0 GN' F' 10 >NUMBER-BASED -> F 0 GN-CONSUMED }T
\  T{ 0 0 GN' G' 10 >NUMBER-BASED -> 0 0 GN-STRING }T
\  T{ 0 0 GN' G' MAX-BASE >NUMBER-BASED -> 10 0 GN-CONSUMED }T
\  T{ 0 0 GN' Z' MAX-BASE >NUMBER-BASED -> 23 0 GN-CONSUMED }T
\
\  : GN1   \ ( UD BASE -- UD' LEN ) UD SHOULD EQUAL UD' AND LEN SHOULD BE ZERO.
\     BASE @ >R BASE !
\     <# #S #>
\     0 0 2SWAP >NUMBER SWAP DROP      \ RETURN LENGTH ONLY
\     R> BASE ! ;
\  T{ 0 0 2 GN1 -> 0 0 0 }T
\  T{ MAX-UINT 0 2 GN1 -> MAX-UINT 0 0 }T
\  T{ MAX-UINT DUP 2 GN1 -> MAX-UINT DUP 0 }T
\  T{ 0 0 MAX-BASE GN1 -> 0 0 0 }T
\  T{ MAX-UINT 0 MAX-BASE GN1 -> MAX-UINT 0 0 }T
\  T{ MAX-UINT DUP MAX-BASE GN1 -> MAX-UINT DUP 0 }T

: GN2   \ ( -- 16 10 )
   BASE @ >R  HEX BASE @  DECIMAL BASE @  R> BASE ! ;
T{ GN2 -> 10 A }T

\ ------------------------------------------------------------------------
TESTING FILL MOVE

CREATE FBUF $00000000 , \ 00 C, 00 C, 00 C,
CREATE SBUF $00563412 , \ 12 C, 34 C, 56 C,
: SEEBUF FBUF C@  FBUF CHAR+ C@  FBUF CHAR+ CHAR+ C@ ;

T{ FBUF 0 20 FILL -> }T
T{ SEEBUF -> 00 00 00 }T

T{ FBUF 1 20 FILL -> }T
T{ SEEBUF -> 20 00 00 }T

T{ FBUF 3 20 FILL -> }T
T{ SEEBUF -> 20 20 20 }T

T{ FBUF FBUF 3 CHARS MOVE -> }T      \ BIZARRE SPECIAL CASE
T{ SEEBUF -> 20 20 20 }T

T{ SBUF FBUF 0 CHARS MOVE -> }T
T{ SEEBUF -> 20 20 20 }T

T{ SBUF FBUF 1 CHARS MOVE -> }T
T{ SEEBUF -> 12 20 20 }T

T{ SBUF FBUF 3 CHARS MOVE -> }T
T{ SEEBUF -> 12 34 56 }T

T{ FBUF FBUF CHAR+ 2 CHARS MOVE -> }T
T{ SEEBUF -> 12 12 34 }T

T{ FBUF CHAR+ FBUF 2 CHARS MOVE -> }T
T{ SEEBUF -> 12 34 34 }T

\ ------------------------------------------------------------------------
TESTING OUTPUT: . ." CR EMIT SPACE SPACES TYPE U.

: OUTPUT-TEST
   ." YOU SHOULD SEE THE STANDARD GRAPHIC CHARACTERS:" CR
   41 BL DO I EMIT LOOP CR
   61 41 DO I EMIT LOOP CR
   7F 61 DO I EMIT LOOP CR
   ." YOU SHOULD SEE 0-9 SEPARATED BY A SPACE:" CR
   9 1+ 0 DO I . LOOP CR
   ." YOU SHOULD SEE 0-9 (WITH NO SPACES):" CR
   [CHAR] 9 1+ [CHAR] 0 DO I 0 SPACES EMIT LOOP CR
   ." YOU SHOULD SEE A-G SEPARATED BY A SPACE:" CR
   [CHAR] G 1+ [CHAR] A DO I EMIT SPACE LOOP CR
   ." YOU SHOULD SEE 0-5 SEPARATED BY TWO SPACES:" CR
   5 1+ 0 DO I [CHAR] 0 + EMIT 2 SPACES LOOP CR
   ." YOU SHOULD SEE TWO SEPARATE LINES:" CR
   S" LINE 1" TYPE CR S" LINE 2" TYPE CR
   ." YOU SHOULD SEE THE NUMBER RANGES OF SIGNED AND UNSIGNED NUMBERS:" CR
   ."   SIGNED: " MIN-INT . MAX-INT . CR
   ." UNSIGNED: " 0 U. MAX-UINT U. CR
;

T{ OUTPUT-TEST -> }T


\ ------------------------------------------------------------------------
\ TESTING INPUT: ACCEPT
\
\ CREATE ABUF 50 CHARS ALLOT
\
\ : ACCEPT-TEST
\    CR ." PLEASE TYPE UP TO 80 CHARACTERS:" CR
\    ABUF 50 ACCEPT
\    CR ." RECEIVED: " [CHAR] " EMIT
\    ABUF SWAP TYPE [CHAR] " EMIT CR
\ ;
\
\ T{ ACCEPT-TEST -> }T
\
\ ------------------------------------------------------------------------
TESTING DICTIONARY SEARCH RULES

T{ : GDX   123 ; : GDX   GDX 234 ; -> }T

T{ GDX -> 123 234 }T

CR .( End of Core word set tests) CR


\ To test the ANS Forth Core Extension word set

\ This program was written by Gerry Jackson in 2006, with contributions from
\ others where indicated, and is in the public domain - it can be distributed
\ and/or modified in any way but please retain this notice.

\ This program is distributed in the hope that it will be useful,
\ but WITHOUT ANY WARRANTY; without even the implied warranty of
\ MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

\ The tests are not claimed to be comprehensive or correct

\ ------------------------------------------------------------------------------
\ Version 0.13 28 October 2015
\              Replace <FALSE> and <TRUE> with FALSE and TRUE to avoid
\              dependence on Core tests
\              Moved SAVE-INPUT and RESTORE-INPUT tests in a file to filetest.fth
\              Use of 2VARIABLE (from optional wordset) replaced with CREATE.
\              Minor lower to upper case conversions.
\              Calls to COMPARE replaced by S= (in utilities.fth) to avoid use
\              of a word from an optional word set.
\              UNUSED tests revised as UNUSED UNUSED = may return FALSE when an
\              implementation has the data stack sharing unused dataspace.
\              Double number input dependency removed from the HOLDS tests.
\              Minor case sensitivities removed in definition names.
\         0.11 25 April 2015
\              Added tests for PARSE-NAME HOLDS BUFFER:
\              S\" tests added
\              DEFER IS ACTION-OF DEFER! DEFER@ tests added
\              Empty CASE statement test added
\              [COMPILE] tests removed because it is obsolescent in Forth 2012
\         0.10 1 August 2014
\             Added tests contributed by James Bowman for:
\                <> U> 0<> 0> NIP TUCK ROLL PICK 2>R 2R@ 2R>
\                HEX WITHIN UNUSED AGAIN MARKER
\             Added tests for:
\                .R U.R ERASE PAD REFILL SOURCE-ID
\             Removed ABORT from NeverExecuted to enable Win32
\             to continue after failure of RESTORE-INPUT.
\             Removed max-intx which is no longer used.
\         0.7 6 June 2012 Extra CASE test added
\         0.6 1 April 2012 Tests placed in the public domain.
\             SAVE-INPUT & RESTORE-INPUT tests, position
\             of T{ moved so that tests work with ttester.fs
\             CONVERT test deleted - obsolete word removed from Forth 200X
\             IMMEDIATE VALUEs tested
\             RECURSE with :NONAME tested
\             PARSE and .( tested
\             Parsing behaviour of C" added
\         0.5 14 September 2011 Removed the double [ELSE] from the
\             initial SAVE-INPUT & RESTORE-INPUT test
\         0.4 30 November 2009  max-int replaced with max-intx to
\             avoid redefinition warnings.
\         0.3  6 March 2009 { and } replaced with T{ and }T
\                           CONVERT test now independent of cell size
\         0.2  20 April 2007 ANS Forth words changed to upper case
\                            Tests qd3 to qd6 by Reinhold Straub
\         0.1  Oct 2006 First version released
\ -----------------------------------------------------------------------------
\ The tests are based on John Hayes test program for the core word set

\ Words tested in this file are:
\     .( .R 0<> 0> 2>R 2R> 2R@ :NONAME <> ?DO AGAIN C" CASE COMPILE, ENDCASE
\     ENDOF ERASE FALSE HEX MARKER NIP OF PAD PARSE PICK REFILL
\     RESTORE-INPUT ROLL SAVE-INPUT SOURCE-ID TO TRUE TUCK U.R U> UNUSED
\     VALUE WITHIN [COMPILE]

\ Words not tested or partially tested:
\     \ because it has been extensively used already and is, hence, unnecessary
\     REFILL and SOURCE-ID from the user input device which are not possible
\     when testing from a file such as this one
\     UNUSED (partially tested) as the value returned is system dependent
\     Obsolescent words #TIB CONVERT EXPECT QUERY SPAN TIB as they have been
\     removed from the Forth 2012 standard

\ Results from words that output to the user output device have to visually
\ checked for correctness. These are .R U.R .(

\ -----------------------------------------------------------------------------
\ Assumptions & dependencies:
\     - tester.fr (or ttester.fs), errorreport.fth and utilities.fth have been
\       included prior to this file
\     - the Core word set available
\ -----------------------------------------------------------------------------
TESTING Core Extension words

DECIMAL

TESTING TRUE FALSE

T{ TRUE  -> 0 INVERT }T
T{ FALSE -> 0 }T

\ -----------------------------------------------------------------------------
TESTING <> U>   (contributed by James Bowman)

T{ 0 0 <> -> FALSE }T
T{ 1 1 <> -> FALSE }T
T{ -1 -1 <> -> FALSE }T
T{ 1 0 <> -> TRUE }T
T{ -1 0 <> -> TRUE }T
T{ 0 1 <> -> TRUE }T
T{ 0 -1 <> -> TRUE }T

T{ 0 1 U> -> FALSE }T
T{ 1 2 U> -> FALSE }T
T{ 0 MID-UINT U> -> FALSE }T
T{ 0 MAX-UINT U> -> FALSE }T
T{ MID-UINT MAX-UINT U> -> FALSE }T
T{ 0 0 U> -> FALSE }T
T{ 1 1 U> -> FALSE }T
T{ 1 0 U> -> TRUE }T
T{ 2 1 U> -> TRUE }T
T{ MID-UINT 0 U> -> TRUE }T
T{ MAX-UINT 0 U> -> TRUE }T
T{ MAX-UINT MID-UINT U> -> TRUE }T

\ -----------------------------------------------------------------------------
TESTING 0<> 0>   (contributed by James Bowman)

T{ 0 0<> -> FALSE }T
T{ 1 0<> -> TRUE }T
T{ 2 0<> -> TRUE }T
T{ -1 0<> -> TRUE }T
T{ MAX-UINT 0<> -> TRUE }T
T{ MIN-INT 0<> -> TRUE }T
T{ MAX-INT 0<> -> TRUE }T

T{ 0 0> -> FALSE }T
T{ -1 0> -> FALSE }T
T{ MIN-INT 0> -> FALSE }T
T{ 1 0> -> TRUE }T
T{ MAX-INT 0> -> TRUE }T

\ -----------------------------------------------------------------------------
TESTING NIP TUCK ROLL PICK   (contributed by James Bowman)

T{ 1 2 NIP -> 2 }T
T{ 1 2 3 NIP -> 1 3 }T

T{ 1 2 TUCK -> 2 1 2 }T
T{ 1 2 3 TUCK -> 1 3 2 3 }T

T{ : RO5 100 200 300 400 500 ; -> }T
T{ RO5 3 ROLL -> 100 300 400 500 200 }T
T{ RO5 2 ROLL -> RO5 ROT }T
T{ RO5 1 ROLL -> RO5 SWAP }T
T{ RO5 0 ROLL -> RO5 }T

T{ RO5 2 PICK -> 100 200 300 400 500 300 }T
T{ RO5 1 PICK -> RO5 OVER }T
T{ RO5 0 PICK -> RO5 DUP }T

\ -----------------------------------------------------------------------------
TESTING 2>R 2R@ 2R>   (contributed by James Bowman)

T{ : RR0 2>R 100 R> R> ; -> }T
T{ 300 400 RR0 -> 100 400 300 }T
T{ 200 300 400 RR0 -> 200 100 400 300 }T

T{ : RR1 2>R 100 2R@ R> R> ; -> }T
T{ 300 400 RR1 -> 100 300 400 400 300 }T
T{ 200 300 400 RR1 -> 200 100 300 400 400 300 }T

T{ : RR2 2>R 100 2R> ; -> }T
T{ 300 400 RR2 -> 100 300 400 }T
T{ 200 300 400 RR2 -> 200 100 300 400 }T

\ -----------------------------------------------------------------------------
TESTING HEX   (contributed by James Bowman)

T{ BASE @ HEX BASE @ DECIMAL BASE @ - SWAP BASE ! -> 6 }T

\ -----------------------------------------------------------------------------
TESTING WITHIN   (contributed by James Bowman)

T{ 0 0 0 WITHIN -> FALSE }T
T{ 0 0 MID-UINT WITHIN -> TRUE }T
T{ 0 0 MID-UINT+1 WITHIN -> TRUE }T
T{ 0 0 MAX-UINT WITHIN -> TRUE }T
T{ 0 MID-UINT 0 WITHIN -> FALSE }T
T{ 0 MID-UINT MID-UINT WITHIN -> FALSE }T
T{ 0 MID-UINT MID-UINT+1 WITHIN -> FALSE }T
T{ 0 MID-UINT MAX-UINT WITHIN -> FALSE }T
T{ 0 MID-UINT+1 0 WITHIN -> FALSE }T
T{ 0 MID-UINT+1 MID-UINT WITHIN -> TRUE }T
T{ 0 MID-UINT+1 MID-UINT+1 WITHIN -> FALSE }T
T{ 0 MID-UINT+1 MAX-UINT WITHIN -> FALSE }T
T{ 0 MAX-UINT 0 WITHIN -> FALSE }T
T{ 0 MAX-UINT MID-UINT WITHIN -> TRUE }T
T{ 0 MAX-UINT MID-UINT+1 WITHIN -> TRUE }T
T{ 0 MAX-UINT MAX-UINT WITHIN -> FALSE }T
T{ MID-UINT 0 0 WITHIN -> FALSE }T
T{ MID-UINT 0 MID-UINT WITHIN -> FALSE }T
T{ MID-UINT 0 MID-UINT+1 WITHIN -> TRUE }T
T{ MID-UINT 0 MAX-UINT WITHIN -> TRUE }T
T{ MID-UINT MID-UINT 0 WITHIN -> TRUE }T
T{ MID-UINT MID-UINT MID-UINT WITHIN -> FALSE }T
T{ MID-UINT MID-UINT MID-UINT+1 WITHIN -> TRUE }T
T{ MID-UINT MID-UINT MAX-UINT WITHIN -> TRUE }T
T{ MID-UINT MID-UINT+1 0 WITHIN -> FALSE }T
T{ MID-UINT MID-UINT+1 MID-UINT WITHIN -> FALSE }T
T{ MID-UINT MID-UINT+1 MID-UINT+1 WITHIN -> FALSE }T
T{ MID-UINT MID-UINT+1 MAX-UINT WITHIN -> FALSE }T
T{ MID-UINT MAX-UINT 0 WITHIN -> FALSE }T
T{ MID-UINT MAX-UINT MID-UINT WITHIN -> FALSE }T
T{ MID-UINT MAX-UINT MID-UINT+1 WITHIN -> TRUE }T
T{ MID-UINT MAX-UINT MAX-UINT WITHIN -> FALSE }T
T{ MID-UINT+1 0 0 WITHIN -> FALSE }T
T{ MID-UINT+1 0 MID-UINT WITHIN -> FALSE }T
T{ MID-UINT+1 0 MID-UINT+1 WITHIN -> FALSE }T
T{ MID-UINT+1 0 MAX-UINT WITHIN -> TRUE }T
T{ MID-UINT+1 MID-UINT 0 WITHIN -> TRUE }T
T{ MID-UINT+1 MID-UINT MID-UINT WITHIN -> FALSE }T
T{ MID-UINT+1 MID-UINT MID-UINT+1 WITHIN -> FALSE }T
T{ MID-UINT+1 MID-UINT MAX-UINT WITHIN -> TRUE }T
T{ MID-UINT+1 MID-UINT+1 0 WITHIN -> TRUE }T
T{ MID-UINT+1 MID-UINT+1 MID-UINT WITHIN -> TRUE }T
T{ MID-UINT+1 MID-UINT+1 MID-UINT+1 WITHIN -> FALSE }T
T{ MID-UINT+1 MID-UINT+1 MAX-UINT WITHIN -> TRUE }T
T{ MID-UINT+1 MAX-UINT 0 WITHIN -> FALSE }T
T{ MID-UINT+1 MAX-UINT MID-UINT WITHIN -> FALSE }T
T{ MID-UINT+1 MAX-UINT MID-UINT+1 WITHIN -> FALSE }T
T{ MID-UINT+1 MAX-UINT MAX-UINT WITHIN -> FALSE }T
T{ MAX-UINT 0 0 WITHIN -> FALSE }T
T{ MAX-UINT 0 MID-UINT WITHIN -> FALSE }T
T{ MAX-UINT 0 MID-UINT+1 WITHIN -> FALSE }T
T{ MAX-UINT 0 MAX-UINT WITHIN -> FALSE }T
T{ MAX-UINT MID-UINT 0 WITHIN -> TRUE }T
T{ MAX-UINT MID-UINT MID-UINT WITHIN -> FALSE }T
T{ MAX-UINT MID-UINT MID-UINT+1 WITHIN -> FALSE }T
T{ MAX-UINT MID-UINT MAX-UINT WITHIN -> FALSE }T
T{ MAX-UINT MID-UINT+1 0 WITHIN -> TRUE }T
T{ MAX-UINT MID-UINT+1 MID-UINT WITHIN -> TRUE }T
T{ MAX-UINT MID-UINT+1 MID-UINT+1 WITHIN -> FALSE }T
T{ MAX-UINT MID-UINT+1 MAX-UINT WITHIN -> FALSE }T
T{ MAX-UINT MAX-UINT 0 WITHIN -> TRUE }T
T{ MAX-UINT MAX-UINT MID-UINT WITHIN -> TRUE }T
T{ MAX-UINT MAX-UINT MID-UINT+1 WITHIN -> TRUE }T
T{ MAX-UINT MAX-UINT MAX-UINT WITHIN -> FALSE }T

T{ MIN-INT MIN-INT MIN-INT WITHIN -> FALSE }T
T{ MIN-INT MIN-INT 0 WITHIN -> TRUE }T
T{ MIN-INT MIN-INT 1 WITHIN -> TRUE }T
T{ MIN-INT MIN-INT MAX-INT WITHIN -> TRUE }T
T{ MIN-INT 0 MIN-INT WITHIN -> FALSE }T
T{ MIN-INT 0 0 WITHIN -> FALSE }T
T{ MIN-INT 0 1 WITHIN -> FALSE }T
T{ MIN-INT 0 MAX-INT WITHIN -> FALSE }T
T{ MIN-INT 1 MIN-INT WITHIN -> FALSE }T
T{ MIN-INT 1 0 WITHIN -> TRUE }T
T{ MIN-INT 1 1 WITHIN -> FALSE }T
T{ MIN-INT 1 MAX-INT WITHIN -> FALSE }T
T{ MIN-INT MAX-INT MIN-INT WITHIN -> FALSE }T
T{ MIN-INT MAX-INT 0 WITHIN -> TRUE }T
T{ MIN-INT MAX-INT 1 WITHIN -> TRUE }T
T{ MIN-INT MAX-INT MAX-INT WITHIN -> FALSE }T
T{ 0 MIN-INT MIN-INT WITHIN -> FALSE }T
T{ 0 MIN-INT 0 WITHIN -> FALSE }T
T{ 0 MIN-INT 1 WITHIN -> TRUE }T
T{ 0 MIN-INT MAX-INT WITHIN -> TRUE }T
T{ 0 0 MIN-INT WITHIN -> TRUE }T
T{ 0 0 0 WITHIN -> FALSE }T
T{ 0 0 1 WITHIN -> TRUE }T
T{ 0 0 MAX-INT WITHIN -> TRUE }T
T{ 0 1 MIN-INT WITHIN -> FALSE }T
T{ 0 1 0 WITHIN -> FALSE }T
T{ 0 1 1 WITHIN -> FALSE }T
T{ 0 1 MAX-INT WITHIN -> FALSE }T
T{ 0 MAX-INT MIN-INT WITHIN -> FALSE }T
T{ 0 MAX-INT 0 WITHIN -> FALSE }T
T{ 0 MAX-INT 1 WITHIN -> TRUE }T
T{ 0 MAX-INT MAX-INT WITHIN -> FALSE }T
T{ 1 MIN-INT MIN-INT WITHIN -> FALSE }T
T{ 1 MIN-INT 0 WITHIN -> FALSE }T
T{ 1 MIN-INT 1 WITHIN -> FALSE }T
T{ 1 MIN-INT MAX-INT WITHIN -> TRUE }T
T{ 1 0 MIN-INT WITHIN -> TRUE }T
T{ 1 0 0 WITHIN -> FALSE }T
T{ 1 0 1 WITHIN -> FALSE }T
T{ 1 0 MAX-INT WITHIN -> TRUE }T
T{ 1 1 MIN-INT WITHIN -> TRUE }T
T{ 1 1 0 WITHIN -> TRUE }T
T{ 1 1 1 WITHIN -> FALSE }T
T{ 1 1 MAX-INT WITHIN -> TRUE }T
T{ 1 MAX-INT MIN-INT WITHIN -> FALSE }T
T{ 1 MAX-INT 0 WITHIN -> FALSE }T
T{ 1 MAX-INT 1 WITHIN -> FALSE }T
T{ 1 MAX-INT MAX-INT WITHIN -> FALSE }T
T{ MAX-INT MIN-INT MIN-INT WITHIN -> FALSE }T
T{ MAX-INT MIN-INT 0 WITHIN -> FALSE }T
T{ MAX-INT MIN-INT 1 WITHIN -> FALSE }T
T{ MAX-INT MIN-INT MAX-INT WITHIN -> FALSE }T
T{ MAX-INT 0 MIN-INT WITHIN -> TRUE }T
T{ MAX-INT 0 0 WITHIN -> FALSE }T
T{ MAX-INT 0 1 WITHIN -> FALSE }T
T{ MAX-INT 0 MAX-INT WITHIN -> FALSE }T
T{ MAX-INT 1 MIN-INT WITHIN -> TRUE }T
T{ MAX-INT 1 0 WITHIN -> TRUE }T
T{ MAX-INT 1 1 WITHIN -> FALSE }T
T{ MAX-INT 1 MAX-INT WITHIN -> FALSE }T
T{ MAX-INT MAX-INT MIN-INT WITHIN -> TRUE }T
T{ MAX-INT MAX-INT 0 WITHIN -> TRUE }T
T{ MAX-INT MAX-INT 1 WITHIN -> TRUE }T
T{ MAX-INT MAX-INT MAX-INT WITHIN -> FALSE }T

\ -----------------------------------------------------------------------------
TESTING UNUSED  (contributed by James Bowman & Peter Knaggs)

VARIABLE UNUSED0
T{ UNUSED DROP -> }T
T{ ALIGN UNUSED UNUSED0 ! 0 , UNUSED CELL+ UNUSED0 @ = -> TRUE }T
\ T{ UNUSED UNUSED0 ! 0 C, UNUSED CHAR+ UNUSED0 @ =
\          -> TRUE }T  \ aligned -> unaligned
\ T{ UNUSED UNUSED0 ! 0 C, UNUSED CHAR+ UNUSED0 @ = -> TRUE }T  \ unaligned -> ?

\ -----------------------------------------------------------------------------
TESTING AGAIN   (contributed by James Bowman)

T{ : AG0 701 BEGIN DUP 7 MOD 0= IF EXIT THEN 1+ AGAIN ; -> }T
T{ AG0 -> 707 }T

\ -----------------------------------------------------------------------------
\          TESTING MARKER   (contributed by James Bowman)
\
\          T{ : MA? BL WORD FIND NIP 0<> ; -> }T
\          T{ MARKER MA0 -> }T
\          T{ : MA1 111 ; -> }T
\          T{ MARKER MA2 -> }T
\          T{ : MA1 222 ; -> }T
\          T{ MA? MA0 MA? MA1 MA? MA2 -> TRUE TRUE TRUE }T
\          T{ MA1 MA2 MA1 -> 222 111 }T
\          T{ MA? MA0 MA? MA1 MA? MA2 -> TRUE TRUE FALSE }T
\          T{ MA0 -> }T
\          T{ MA? MA0 MA? MA1 MA? MA2 -> FALSE FALSE FALSE }T
\
\ -----------------------------------------------------------------------------
TESTING ?DO

: QD ?DO I LOOP ;
T{ 789 789 QD -> }T
T{ -9876 -9876 QD -> }T
T{ 5 0 QD -> 0 1 2 3 4 }T

: QD1 ?DO I 10 +LOOP ;
T{ 50 1 QD1 -> 1 11 21 31 41 }T
T{ 50 0 QD1 -> 0 10 20 30 40 }T

: QD2 ?DO I 3 > IF LEAVE ELSE I THEN LOOP ;
T{ 5 -1 QD2 -> -1 0 1 2 3 }T

: QD3 ?DO I 1 +LOOP ;
T{ 4  4 QD3 -> }T
T{ 4  1 QD3 -> 1 2 3 }T
T{ 2 -1 QD3 -> -1 0 1 }T

: QD4 ?DO I -1 +LOOP ;
T{  4 4 QD4 -> }T
T{  1 4 QD4 -> 4 3 2 1 }T
T{ -1 2 QD4 -> 2 1 0 -1 }T

: QD5 ?DO I -10 +LOOP ;
T{   1 50 QD5 -> 50 40 30 20 10 }T
T{   0 50 QD5 -> 50 40 30 20 10 0 }T
T{ -25 10 QD5 -> 10 0 -10 -20 }T

VARIABLE ITERS
VARIABLE INCRMNT

: QD6 ( limit start increment -- )
   INCRMNT !
   0 ITERS !
   ?DO
      1 ITERS +!
      I
      ITERS @  6 = IF LEAVE THEN
      INCRMNT @
   +LOOP ITERS @
;

T{  4  4 -1 QD6 -> 0 }T
T{  1  4 -1 QD6 -> 4 3 2 1 4 }T
T{  4  1 -1 QD6 -> 1 0 -1 -2 -3 -4 6 }T
T{  4  1  0 QD6 -> 1 1 1 1 1 1 6 }T
T{  0  0  0 QD6 -> 0 }T
T{  1  4  0 QD6 -> 4 4 4 4 4 4 6 }T
T{  1  4  1 QD6 -> 4 5 6 7 8 9 6 }T
T{  4  1  1 QD6 -> 1 2 3 3 }T
T{  4  4  1 QD6 -> 0 }T
T{  2 -1 -1 QD6 -> -1 -2 -3 -4 -5 -6 6 }T
T{ -1  2 -1 QD6 -> 2 1 0 -1 4 }T
T{  2 -1  0 QD6 -> -1 -1 -1 -1 -1 -1 6 }T
T{ -1  2  0 QD6 -> 2 2 2 2 2 2 6 }T
T{ -1  2  1 QD6 -> 2 3 4 5 6 7 6 }T
T{  2 -1  1 QD6 -> -1 0 1 3 }T

\ -----------------------------------------------------------------------------
TESTING BUFFER:

T{ 8 BUFFER: BUF:TEST -> }T
T{ BUF:TEST DUP ALIGNED = -> TRUE }T
T{ 111 BUF:TEST ! 222 BUF:TEST CELL+ ! -> }T
T{ BUF:TEST @ BUF:TEST CELL+ @ -> 111 222 }T

\ -----------------------------------------------------------------------------
\    TESTING VALUE TO
\
\    T{ 111 VALUE VAL1 -999 VALUE VAL2 -> }T
\    T{ VAL1 -> 111 }T
\    T{ VAL2 -> -999 }T
\    T{ 222 TO VAL1 -> }T
\    T{ VAL1 -> 222 }T
\    T{ : VD1 VAL1 ; -> }T
\    T{ VD1 -> 222 }T
\    T{ : VD2 TO VAL2 ; -> }T
\    T{ VAL2 -> -999 }T
\    T{ -333 VD2 -> }T
\    T{ VAL2 -> -333 }T
\    T{ VAL1 -> 222 }T
\    T{ 123 VALUE VAL3 IMMEDIATE VAL3 -> 123 }T
\    T{ : VD3 VAL3 LITERAL ; VD3 -> 123 }T
\
\ -----------------------------------------------------------------------------
TESTING CASE OF ENDOF ENDCASE

: CS1 CASE 1 OF 111 ENDOF
           2 OF 222 ENDOF
           3 OF 333 ENDOF
           >R 999 R>
      ENDCASE
;

T{ 1 CS1 -> 111 }T
T{ 2 CS1 -> 222 }T
T{ 3 CS1 -> 333 }T
T{ 4 CS1 -> 999 }T

\ Nested CASE's

: CS2 >R CASE -1 OF CASE R@ 1 OF 100 ENDOF
                            2 OF 200 ENDOF
                           >R -300 R>
                    ENDCASE
                 ENDOF
              -2 OF CASE R@ 1 OF -99  ENDOF
                            >R -199 R>
                    ENDCASE
                 ENDOF
                 >R 299 R>
         ENDCASE R> DROP
;

T{ -1 1 CS2 ->  100 }T
T{ -1 2 CS2 ->  200 }T
T{ -1 3 CS2 -> -300 }T
T{ -2 1 CS2 -> -99  }T
T{ -2 2 CS2 -> -199 }T
T{  0 2 CS2 ->  299 }T

\ Boolean short circuiting using CASE

: CS3  ( N1 -- N2 )
   CASE 1- FALSE OF 11 ENDOF
        1- FALSE OF 22 ENDOF
        1- FALSE OF 33 ENDOF
        44 SWAP
   ENDCASE
;

T{ 1 CS3 -> 11 }T
T{ 2 CS3 -> 22 }T
T{ 3 CS3 -> 33 }T
T{ 9 CS3 -> 44 }T

\ Empty CASE statements with/without default

T{ : CS4 CASE ENDCASE ; 1 CS4 -> }T
T{ : CS5 CASE 2 SWAP ENDCASE ; 1 CS5 -> 2 }T
T{ : CS6 CASE 1 OF ENDOF 2 ENDCASE ; 1 CS6 -> }T
T{ : CS7 CASE 3 OF ENDOF 2 ENDCASE ; 1 CS7 -> 1 }T

\ -----------------------------------------------------------------------------
TESTING :NONAME RECURSE

VARIABLE NN1
VARIABLE NN2
:NONAME 1234 ; NN1 !
:NONAME 9876 ; NN2 !

T{ NN1 @ EXECUTE -> 1234 }T
T{ NN2 @ EXECUTE -> 9876 }T

T{ :NONAME ( n -- 0,1,..n ) DUP IF DUP >R 1- RECURSE R> THEN ;
   CONSTANT RN1 -> }T
T{ 0 RN1 EXECUTE -> 0 }T
T{ 4 RN1 EXECUTE -> 0 1 2 3 4 }T

:NONAME  ( n -- n1 )    \ Multiple RECURSEs in one definition
   1- DUP
   CASE 0 OF EXIT ENDOF
        1 OF 11 SWAP RECURSE ENDOF
        2 OF 22 SWAP RECURSE ENDOF
        3 OF 33 SWAP RECURSE ENDOF
        DROP ABS RECURSE EXIT
   ENDCASE
; CONSTANT RN2

T{  1 RN2 EXECUTE -> 0 }T
T{  2 RN2 EXECUTE -> 11 0 }T
T{  4 RN2 EXECUTE -> 33 22 11 0 }T
T{ 25 RN2 EXECUTE -> 33 22 11 0 }T

\ -----------------------------------------------------------------------------
\           TESTING C"
\
\           T{ : CQ1 C" 123" ; -> }T
\           T{ CQ1 COUNT EVALUATE -> 123 }T
\           T{ : CQ2 C" " ; -> }T
\           T{ CQ2 COUNT EVALUATE -> }T
\           T{ : CQ3 C" 2345"COUNT EVALUATE ; CQ3 -> 2345 }T
\
\ -----------------------------------------------------------------------------
TESTING COMPILE,

:NONAME DUP + ; CONSTANT DUP+
T{ : Q DUP+ COMPILE, ; -> }T
T{ : AS1 [ Q ] ; -> }T
T{ 123 AS1 -> 246 }T

\ -----------------------------------------------------------------------------
\ Cannot automatically test SAVE-INPUT and RESTORE-INPUT from a console source

\           TESTING SAVE-INPUT and RESTORE-INPUT with a string source
\
\           VARIABLE SI_INC 0 SI_INC !
\
\           : SI1
\              SI_INC @ >IN +!
\              15 SI_INC !
\           ;
\
\           : S$ S" SAVE-INPUT SI1 RESTORE-INPUT 12345" ;
\
\           T{ S$ EVALUATE SI_INC @ -> 0 2345 15 }T
\
\ -----------------------------------------------------------------------------
TESTING .(

CR CR .( Output from .()
T{ CR .( You should see -9876: ) -9876 . -> }T
T{ CR .( and again: ).( -9876)CR -> }T

CR CR .( On the next 2 lines you should see First then Second messages:)
T{ : DOTP  CR ." Second message via ." [CHAR] " EMIT    \ Check .( is immediate
     [ CR ] .( First message via .( ) ; DOTP -> }T
CR CR
\ T{ : IMM? BL WORD FIND NIP ; IMM? .( -> 1 }T

\ -----------------------------------------------------------------------------
TESTING .R and U.R - has to handle different cell sizes

\ Create some large integers just below/above MAX and Min INTs
MAX-INT 73 79 */ CONSTANT LI1
MIN-INT 71 73 */ CONSTANT LI2

LI1 0 <# #S #> NIP CONSTANT LENLI1

: (.R&U.R)  ( u1 u2 -- )  \ u1 <= string length, u2 is required indentation
   TUCK + >R
   LI1 OVER SPACES  . CR R@    LI1 SWAP  .R CR
   LI2 OVER SPACES  . CR R@ 1+ LI2 SWAP  .R CR
   LI1 OVER SPACES U. CR R@    LI1 SWAP U.R CR
   LI2 SWAP SPACES U. CR R>    LI2 SWAP U.R CR
;

: .R&U.R  ( -- )
   CR ." You should see lines duplicated:" CR
   ." indented by 0 spaces" CR 0      0 (.R&U.R) CR
   ." indented by 0 spaces" CR LENLI1 0 (.R&U.R) CR \ Just fits required width
   ." indented by 5 spaces" CR LENLI1 5 (.R&U.R) CR
;

CR CR .( Output from .R and U.R)
T{ .R&U.R -> }T

\ -----------------------------------------------------------------------------
TESTING PAD ERASE
\ Must handle different size characters i.e. 1 CHARS >= 1

100 BUFFER: PAD

84 CONSTANT CHARS/PAD      \ Minimum size of PAD in chars
CHARS/PAD CHARS CONSTANT AUS/PAD
: CHECKPAD  ( caddr u ch -- f )  \ f = TRUE if u chars = ch
   SWAP 0
   ?DO
      OVER I CHARS + C@ OVER <>
      IF 2DROP UNLOOP FALSE EXIT THEN
   LOOP
   2DROP TRUE
;

T{ PAD DROP -> }T
T{ 0 INVERT PAD C! -> }T
T{ PAD C@ CONSTANT MAXCHAR -> }T
T{ PAD CHARS/PAD 2DUP MAXCHAR FILL MAXCHAR CHECKPAD -> TRUE }T
T{ PAD CHARS/PAD 2DUP CHARS ERASE 0 CHECKPAD -> TRUE }T
T{ PAD CHARS/PAD 2DUP MAXCHAR FILL PAD 0 ERASE MAXCHAR CHECKPAD -> TRUE }T
T{ PAD 43 CHARS + 9 CHARS ERASE -> }T
T{ PAD 43 MAXCHAR CHECKPAD -> TRUE }T
T{ PAD 43 CHARS + 9 0 CHECKPAD -> TRUE }T
T{ PAD 52 CHARS + CHARS/PAD 52 - MAXCHAR CHECKPAD -> TRUE }T

\ Check that use of WORD and pictured numeric output do not corrupt PAD
\ Minimum size of buffers for these are 33 chars and (2*n)+2 chars respectively
\ where n is number of bits per cell

PAD CHARS/PAD ERASE
2 BASE !
MAX-UINT MAX-UINT <# #S CHAR 1 DUP HOLD HOLD #> 2DROP
DECIMAL
BL WORD 12345678123456781234567812345678 DROP
T{ PAD CHARS/PAD 0 CHECKPAD -> TRUE }T

\ -----------------------------------------------------------------------------
TESTING PARSE

T{ CHAR | PARSE 1234| DUP ROT ROT EVALUATE -> 4 1234 }T
T{ CHAR ^ PARSE  23 45 ^ DUP ROT ROT EVALUATE -> 7 23 45 }T
: PA1 [CHAR] $ PARSE DUP >R PAD SWAP CHARS MOVE PAD R> ;
T{ PA1 3456
   DUP ROT ROT EVALUATE -> 4 3456 }T
T{ CHAR A PARSE A SWAP DROP -> 0 }T
T{ CHAR Z PARSE
   SWAP DROP -> 0 }T
T{ CHAR " PARSE 4567 "DUP ROT ROT EVALUATE -> 5 4567 }T

\ -----------------------------------------------------------------------------
TESTING PARSE-NAME  (Forth 2012)
\ Adapted from the PARSE-NAME RfD tests

\ T{ PARSE-NAME abcd  STR1  S= -> TRUE }T        \ No leading spaces
\ T{ PARSE-NAME      abcde STR2 S= -> TRUE }T    \ Leading spaces

\ Test empty parse area, new lines are necessary
T{ PARSE-NAME
  NIP -> 0 }T
\ Empty parse area with spaces after PARSE-NAME
T{ PARSE-NAME
  NIP -> 0 }T

T{ : PARSE-NAME-TEST ( "name1" "name2" -- n )
    PARSE-NAME PARSE-NAME S= ; -> }T
T{ PARSE-NAME-TEST abcd abcd  -> TRUE }T
T{ PARSE-NAME-TEST abcd   abcd  -> TRUE }T  \ Leading spaces
T{ PARSE-NAME-TEST abcde abcdf -> FALSE }T
T{ PARSE-NAME-TEST abcdf abcde -> FALSE }T
T{ PARSE-NAME-TEST abcde abcde
   -> TRUE }T         \ Parse to end of line
T{ PARSE-NAME-TEST abcde           abcde
   -> TRUE }T         \ Leading and trailing spaces

\ -----------------------------------------------------------------------------
\           TESTING DEFER DEFER@ DEFER! IS ACTION-OF (Forth 2012)
\           \ Adapted from the Forth 200X RfD tests
\
\           T{ DEFER DEFER1 -> }T
\           T{ : MY-DEFER DEFER ; -> }T
\           T{ : IS-DEFER1 IS DEFER1 ; -> }T
\           T{ : ACTION-DEFER1 ACTION-OF DEFER1 ; -> }T
\           T{ : DEF! DEFER! ; -> }T
\           T{ : DEF@ DEFER@ ; -> }T
\
\           T{ ' * ' DEFER1 DEFER! -> }T
\           T{ 2 3 DEFER1 -> 6 }T
\           T{ ' DEFER1 DEFER@ -> ' * }T
\           T{ ' DEFER1 DEF@ -> ' * }T
\           T{ ACTION-OF DEFER1 -> ' * }T
\           T{ ACTION-DEFER1 -> ' * }T
\           T{ ' + IS DEFER1 -> }T
\           T{ 1 2 DEFER1 -> 3 }T
\           T{ ' DEFER1 DEFER@ -> ' + }T
\           T{ ' DEFER1 DEF@ -> ' + }T
\           T{ ACTION-OF DEFER1 -> ' + }T
\           T{ ACTION-DEFER1 -> ' + }T
\           T{ ' - IS-DEFER1 -> }T
\           T{ 1 2 DEFER1 -> -1 }T
\           T{ ' DEFER1 DEFER@ -> ' - }T
\           T{ ' DEFER1 DEF@ -> ' - }T
\           T{ ACTION-OF DEFER1 -> ' - }T
\           T{ ACTION-DEFER1 -> ' - }T
\
\           T{ MY-DEFER DEFER2 -> }T
\           T{ ' DUP IS DEFER2 -> }T
\           T{ 1 DEFER2 -> 1 1 }T
\
\           \ -----------------------------------------------------------------------------
\           TESTING HOLDS  (Forth 2012)
\
\           : HTEST S" Testing HOLDS" ;
\           : HTEST2 S" works" ;
\           : HTEST3 S" Testing HOLDS works 123" ;
\           T{ 0 0 <#  HTEST HOLDS #> HTEST S= -> TRUE }T
\           T{ 123 0 <# #S BL HOLD HTEST2 HOLDS BL HOLD HTEST HOLDS #>
\              HTEST3 S= -> TRUE }T
\           T{ : HLD HOLDS ; -> }T
\           T{ 0 0 <#  HTEST HLD #> HTEST S= -> TRUE }T
\
\           \ -----------------------------------------------------------------------------
\           TESTING REFILL SOURCE-ID
\           \ REFILL and SOURCE-ID from the user input device can't be tested from a file,
\           \ can only be tested from a string via EVALUATE
\
\           T{ : RF1  S" REFILL" EVALUATE ; RF1 -> FALSE }T
\           T{ : SID1  S" SOURCE-ID" EVALUATE ; SID1 -> -1 }T
\
\           \ ------------------------------------------------------------------------------
\           TESTING S\"  (Forth 2012 compilation mode)
\           \ Extended the Forth 200X RfD tests
\           \ Note this tests the Core Ext definition of S\" which has unedfined
\           \ interpretation semantics. S\" in interpretation mode is tested in the tests on
\           \ the File-Access word set
\
\           T{ : SSQ1 S\" abc" S" abc" S= ; -> }T  \ No escapes
\           T{ SSQ1 -> TRUE }T
\           T{ : SSQ2 S\" " ; SSQ2 SWAP DROP -> 0 }T    \ Empty string
\
\           T{ : SSQ3 S\" \a\b\e\f\l\m\q\r\t\v\x0F0\x1Fa\xaBx\z\"\\" ; -> }T
\           T{ SSQ3 SWAP DROP          ->  20 }T    \ String length
\           T{ SSQ3 DROP            C@ ->   7 }T    \ \a   BEL  Bell
\           T{ SSQ3 DROP  1 CHARS + C@ ->   8 }T    \ \b   BS   Backspace
\           T{ SSQ3 DROP  2 CHARS + C@ ->  27 }T    \ \e   ESC  Escape
\           T{ SSQ3 DROP  3 CHARS + C@ ->  12 }T    \ \f   FF   Form feed
\           T{ SSQ3 DROP  4 CHARS + C@ ->  10 }T    \ \l   LF   Line feed
\           T{ SSQ3 DROP  5 CHARS + C@ ->  13 }T    \ \m        CR of CR/LF pair
\           T{ SSQ3 DROP  6 CHARS + C@ ->  10 }T    \           LF of CR/LF pair
\           T{ SSQ3 DROP  7 CHARS + C@ ->  34 }T    \ \q   "    Double Quote
\           T{ SSQ3 DROP  8 CHARS + C@ ->  13 }T    \ \r   CR   Carriage Return
\           T{ SSQ3 DROP  9 CHARS + C@ ->   9 }T    \ \t   TAB  Horizontal Tab
\           T{ SSQ3 DROP 10 CHARS + C@ ->  11 }T    \ \v   VT   Vertical Tab
\           T{ SSQ3 DROP 11 CHARS + C@ ->  15 }T    \ \x0F      Given Char
\           T{ SSQ3 DROP 12 CHARS + C@ ->  48 }T    \ 0    0    Digit follow on
\           T{ SSQ3 DROP 13 CHARS + C@ ->  31 }T    \ \x1F      Given Char
\           T{ SSQ3 DROP 14 CHARS + C@ ->  97 }T    \ a    a    Hex follow on
\           T{ SSQ3 DROP 15 CHARS + C@ -> 171 }T    \ \xaB      Insensitive Given Char
\           T{ SSQ3 DROP 16 CHARS + C@ -> 120 }T    \ x    x    Non hex follow on
\           T{ SSQ3 DROP 17 CHARS + C@ ->   0 }T    \ \z   NUL  No Character
\           T{ SSQ3 DROP 18 CHARS + C@ ->  34 }T    \ \"   "    Double Quote
\           T{ SSQ3 DROP 19 CHARS + C@ ->  92 }T    \ \\   \    Back Slash
\
\           \ The above does not test \n as this is a system dependent value.
\           \ Check it displays a new line
\           CR .( The next test should display:)
\           CR .( One line...)
\           CR .( another line)
\           T{ : SSQ4 S\" \nOne line...\nanotherLine\n" type ; SSQ4 -> }T
\
\           \ Test bare escapable characters appear as themselves
\           T{ : SSQ5 S\" abeflmnqrtvxz" S" abeflmnqrtvxz" S= ; SSQ5 -> TRUE }T
\
\           T{ : SSQ6 S\" a\""2DROP 1111 ; SSQ6 -> 1111 }T \ Parsing behaviour
\
\           T{ : SSQ7  S\" 111 : SSQ8 s\\\" 222\" EVALUATE ; SSQ8 333" EVALUATE ; -> }T
\           T{ SSQ7 -> 111 222 333 }T
\           T{ : SSQ9  S\" 11 : SSQ10 s\\\" \\x32\\x32\" EVALUATE ; SSQ10 33" EVALUATE ; -> }T
\           T{ SSQ9 -> 11 22 33 }T
\
\ -----------------------------------------------------------------------------
\ CORE-EXT-ERRORS SET-ERROR-COUNT

CR .( End of Core Extension word tests) CR


\ Additional tests on the the ANS Forth Core word set

\ This program was written by Gerry Jackson in 2007, with contributions from
\ others where indicated, and is in the public domain - it can be distributed
\ and/or modified in any way but please retain this notice.

\ This program is distributed in the hope that it will be useful,
\ but WITHOUT ANY WARRANTY; without even the implied warranty of
\ MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

\ The tests are not claimed to be comprehensive or correct

\ ------------------------------------------------------------------------------
\ The tests are based on John Hayes test program for the core word set
\
\ This file provides some more tests on Core words where the original Hayes
\ tests are thought to be incomplete
\
\ Words tested in this file are:
\     DO I +LOOP RECURSE ELSE >IN IMMEDIATE FIND IF...BEGIN...REPEAT ALLOT DOES>
\ and
\     Parsing behaviour
\     Number prefixes # $ % and 'A' character input
\     Definition names
\ ------------------------------------------------------------------------------
\ Assumptions and dependencies:
\     - tester.fr or ttester.fs has been loaded prior to this file
\     - core.fr has been loaded so that constants <TRUE> MAX-INT, MIN-INT and
\       MAX-UINT are defined
\ ------------------------------------------------------------------------------

DECIMAL

TESTING DO +LOOP with run-time increment, negative increment, infinite loop
\ Contributed by Reinhold Straub

VARIABLE ITERATIONS
VARIABLE INCREMENT
: GD7 ( LIMIT START INCREMENT -- )
   INCREMENT !
   0 ITERATIONS !
   DO
      1 ITERATIONS +!
      I
      ITERATIONS @  6 = IF LEAVE THEN
      INCREMENT @
   +LOOP ITERATIONS @
;

T{  4  4 -1 GD7 -> 4 1 }T
T{  1  4 -1 GD7 -> 4 3 2 1 4 }T
T{  4  1 -1 GD7 -> 1 0 -1 -2 -3 -4 6 }T
T{  4  1  0 GD7 -> 1 1 1 1 1 1 6 }T
T{  0  0  0 GD7 -> 0 0 0 0 0 0 6 }T
T{  1  4  0 GD7 -> 4 4 4 4 4 4 6 }T
T{  1  4  1 GD7 -> 4 5 6 7 8 9 6 }T
T{  4  1  1 GD7 -> 1 2 3 3 }T
T{  4  4  1 GD7 -> 4 5 6 7 8 9 6 }T
T{  2 -1 -1 GD7 -> -1 -2 -3 -4 -5 -6 6 }T
T{ -1  2 -1 GD7 -> 2 1 0 -1 4 }T
T{  2 -1  0 GD7 -> -1 -1 -1 -1 -1 -1 6 }T
T{ -1  2  0 GD7 -> 2 2 2 2 2 2 6 }T
T{ -1  2  1 GD7 -> 2 3 4 5 6 7 6 }T
T{  2 -1  1 GD7 -> -1 0 1 3 }T
T{ -20 30 -10 GD7 -> 30 20 10 0 -10 -20 6 }T
T{ -20 31 -10 GD7 -> 31 21 11 1 -9 -19 6 }T
T{ -20 29 -10 GD7 -> 29 19 9 -1 -11 5 }T

\ ------------------------------------------------------------------------------
TESTING DO +LOOP with large and small increments

\ Contributed by Andrew Haley

MAX-UINT 8 RSHIFT 1+ CONSTANT USTEP
USTEP NEGATE CONSTANT -USTEP
MAX-INT 7 RSHIFT 1+ CONSTANT STEP
STEP NEGATE CONSTANT -STEP

VARIABLE BUMP

T{ : GD8 BUMP ! DO 1+ BUMP @ +LOOP ; -> }T

T{ 0 MAX-UINT 0 USTEP GD8 -> 256 }T
T{ 0 0 MAX-UINT -USTEP GD8 -> 256 }T

T{ 0 MAX-INT MIN-INT STEP GD8 -> 256 }T
T{ 0 MIN-INT MAX-INT -STEP GD8 -> 256 }T

\ Two's complement arithmetic, wraps around modulo wordsize
\ Only tested if the Forth system does wrap around, use of conditional
\ compilation deliberately avoided

MAX-INT 1+ MIN-INT = CONSTANT +WRAP?
MIN-INT 1- MAX-INT = CONSTANT -WRAP?
MAX-UINT 1+ 0=       CONSTANT +UWRAP?
0 1- MAX-UINT =      CONSTANT -UWRAP?

: GD9  ( n limit start step f result -- )
   >R IF GD8 ELSE 2DROP 2DROP R@ THEN -> R> }T
;

T{ 0 0 0  USTEP +UWRAP? 256 GD9
T{ 0 0 0 -USTEP -UWRAP?   1 GD9
T{ 0 MIN-INT MAX-INT  STEP +WRAP? 1 GD9
T{ 0 MAX-INT MIN-INT -STEP -WRAP? 1 GD9

\ ------------------------------------------------------------------------------
TESTING DO +LOOP with maximum and minimum increments

: (-MI) MAX-INT DUP NEGATE + 0= IF MAX-INT NEGATE ELSE -32767 THEN ;
(-MI) CONSTANT -MAX-INT

T{ 0 1 0 MAX-INT GD8  -> 1 }T
T{ 0 -MAX-INT NEGATE -MAX-INT OVER GD8  -> 2 }T

T{ 0 MAX-INT  0 MAX-INT GD8  -> 1 }T
T{ 0 MAX-INT  1 MAX-INT GD8  -> 1 }T
T{ 0 MAX-INT -1 MAX-INT GD8  -> 2 }T
T{ 0 MAX-INT DUP 1- MAX-INT GD8  -> 1 }T

T{ 0 MIN-INT 1+   0 MIN-INT GD8  -> 1 }T
T{ 0 MIN-INT 1+  -1 MIN-INT GD8  -> 1 }T
T{ 0 MIN-INT 1+   1 MIN-INT GD8  -> 2 }T
T{ 0 MIN-INT 1+ DUP MIN-INT GD8  -> 1 }T

\ ------------------------------------------------------------------------------
\ TESTING +LOOP setting I to an arbitrary value

\ The specification for +LOOP permits the loop index I to be set to any value
\ including a value outside the range given to the corresponding  DO.

\ SET-I is a helper to set I in a DO ... +LOOP to a given value
\ n2 is the value of I in a DO ... +LOOP
\ n3 is a test value
\ If n2=n3 then return n1-n2 else return 1
: SET-I  ( n1 n2 n3 -- n1-n2 | 1 )
   OVER = IF - ELSE 2DROP 1 THEN
;

: -SET-I ( n1 n2 n3 -- n1-n2 | -1 )
   SET-I DUP 1 = IF NEGATE THEN
;

: PL1 20 1 DO I 18 I 3 SET-I +LOOP ;
T{ PL1 -> 1 2 3 18 19 }T
: PL2 20 1 DO I 20 I 2 SET-I +LOOP ;
T{ PL2 -> 1 2 }T
: PL3 20 5 DO I 19 I 2 SET-I DUP 1 = IF DROP 0 I 6 SET-I THEN +LOOP ;
T{ PL3 -> 5 6 0 1 2 19 }T
: PL4 20 1 DO I MAX-INT I 4 SET-I +LOOP ;
T{ PL4 -> 1 2 3 4 }T
: PL5 -20 -1 DO I -19 I -3 -SET-I +LOOP ;
T{ PL5 -> -1 -2 -3 -19 -20 }T
: PL6 -20 -1 DO I -21 I -4 -SET-I +LOOP ;
T{ PL6 -> -1 -2 -3 -4 }T
: PL7 -20 -1 DO I MIN-INT I -5 -SET-I +LOOP ;
T{ PL7 -> -1 -2 -3 -4 -5 }T
: PL8 -20 -5 DO I -20 I -2 -SET-I DUP -1 = IF DROP 0 I -6 -SET-I THEN +LOOP ;
T{ PL8 -> -5 -6 0 -1 -2 -20 }T

\ ------------------------------------------------------------------------------
TESTING multiple RECURSEs in one colon definition

: ACK ( m n -- u )    \ Ackermann function, from Rosetta Code
   OVER 0= IF  NIP 1+ EXIT  THEN       \ ack(0, n) = n+1
   SWAP 1- SWAP                        ( -- m-1 n )
   DUP  0= IF  1+  RECURSE EXIT  THEN  \ ack(m, 0) = ack(m-1, 1)
   1- OVER 1+ SWAP RECURSE RECURSE     \ ack(m, n) = ack(m-1, ack(m,n-1))
;

T{ 0 0 ACK ->  1 }T
T{ 3 0 ACK ->  5 }T
T{ 2 4 ACK -> 11 }T

\ ------------------------------------------------------------------------------
TESTING multiple ELSE's in an IF statement
\ Discussed on comp.lang.forth and accepted as valid ANS Forth

: MELSE IF 1 ELSE 2 ELSE 3 ELSE 4 ELSE 5 THEN ;
T{ 0 MELSE -> 2 4 }T
T{ -1 MELSE -> 1 3 5 }T

\ ------------------------------------------------------------------------------
TESTING manipulation of >IN in interpreter mode

T{ 12345 DEPTH OVER 9 < 34 AND + 3 + >IN ! -> 12345 2345 345 45 5 }T
T{ 14145 8115 ?DUP 0= 34 AND >IN +! TUCK MOD 14 >IN ! GCD CALCULATION -> 15 }T

\ ------------------------------------------------------------------------------
\           TESTING IMMEDIATE with CONSTANT  VARIABLE and CREATE [ ... DOES> ]
\
\           T{ 123 CONSTANT IW1 IMMEDIATE IW1 -> 123 }T
\           T{ : IW2 IW1 LITERAL ; IW2 -> 123 }T
\           T{ VARIABLE IW3 IMMEDIATE 234 IW3 ! IW3 @ -> 234 }T
\           T{ : IW4 IW3 [ @ ] LITERAL ; IW4 -> 234 }T
\           T{ :NONAME [ 345 ] IW3 [ ! ] ; DROP IW3 @ -> 345 }T
\           T{ CREATE IW5 456 , IMMEDIATE -> }T
\           T{ :NONAME IW5 [ @ IW3 ! ] ; DROP IW3 @ -> 456 }T
\           T{ : IW6 CREATE , IMMEDIATE DOES> @ 1+ ; -> }T
\           T{ 111 IW6 IW7 IW7 -> 112 }T
\           T{ : IW8 IW7 LITERAL 1+ ; IW8 -> 113 }T
\           T{ : IW9 CREATE , DOES> @ 2 + IMMEDIATE ; -> }T
\           : FIND-IW BL WORD FIND NIP ;  ( -- 0 | 1 | -1 )
\           T{ 222 IW9 IW10 FIND-IW IW10 -> -1 }T   \ IW10 is not immediate
\           T{ IW10 FIND-IW IW10 -> 224 1 }T        \ IW10 becomes immediate
\
\ ------------------------------------------------------------------------------
TESTING that [immediate] doesn't toggle a flag

VARIABLE IT1 0 IT1 !
: IT2 1234 IT1 ! ; [immediate] [immediate]
\ T{ : IT3 IT2 ; IT1 @ -> 1234 }T

\ ------------------------------------------------------------------------------
TESTING parsing behaviour of S" ." and (
\ which should parse to just beyond the terminating character no space needed

T{ : GC5 S" A string"2DROP ; GC5 -> }T
T{ ( A comment)1234 -> 1234 }T
T{ : PB1 CR ." You should see 2345: "." 2345"( A comment) CR ; PB1 -> }T

\ ------------------------------------------------------------------------------
TESTING number prefixes # $ % and 'c' character input
\ Adapted from the Forth 200X Draft 14.5 document

VARIABLE OLD-BASE
DECIMAL BASE @ OLD-BASE !
T{ #1289 -> 1289 }T
T{ #-1289 -> -1289 }T
T{ $12eF -> 4847 }T
T{ $-12eF -> -4847 }T
T{ %10010110 -> 150 }T
T{ %-10010110 -> -150 }T
T{ 'z' -> 122 }T
T{ 'Z' -> 90 }T
\ Check BASE is unchanged
T{ BASE @ OLD-BASE @ = -> <TRUE> }T

\ Repeat in Hex mode
16 OLD-BASE ! 16 BASE !
T{ #1289 -> 509 }T
T{ #-1289 -> -509 }T
T{ $12eF -> 12EF }T
T{ $-12eF -> -12EF }T
T{ %10010110 -> 96 }T
T{ %-10010110 -> -96 }T
T{ 'z' -> 7a }T
T{ 'Z' -> 5a }T
\ Check BASE is unchanged
T{ BASE @ OLD-BASE @ = -> <TRUE> }T   \ 2

DECIMAL
\ Check number prefixes in compile mode
T{ : nmp  #8327 $-2cbe %011010111 ''' ; nmp -> 8327 -11454 215 39 }T

\ ------------------------------------------------------------------------------
TESTING definition names
\ should support {1..31} graphical characters
: !"#$%&'()*+,-./0123456789:;<=>? 1 ;
T{ !"#$%&'()*+,-./0123456789:;<=>? -> 1 }T
: @ABCDEFGHIJKLMNOPQRSTUVWXYZ[\]^ 2 ;
T{ @ABCDEFGHIJKLMNOPQRSTUVWXYZ[\]^ -> 2 }T
: _`abcdefghijklmnopqrstuvwxyz{|} 3 ;
T{ _`abcdefghijklmnopqrstuvwxyz{|} -> 3 }T
: _`abcdefghijklmnopqrstuvwxyz{|~ 4 ;     \ Last character different
T{ _`abcdefghijklmnopqrstuvwxyz{|~ -> 4 }T
T{ _`abcdefghijklmnopqrstuvwxyz{|} -> 3 }T

\ ------------------------------------------------------------------------------
\ TESTING FIND with a zero length string and a non-existent word
\
\ CREATE EMPTYSTRING 0 C,
\ : EMPTYSTRING-FIND-CHECK ( c-addr 0 | xt 1 | xt -1 -- t|f )
\     DUP IF ." FIND returns a TRUE value for an empty string!" CR THEN
\     0= SWAP EMPTYSTRING = = ;
\ T{ EMPTYSTRING FIND EMPTYSTRING-FIND-CHECK -> <TRUE> }T
\
\ CREATE NON-EXISTENT-WORD   \ Same as in exceptiontest.fth
\        15 C, CHAR $ C, CHAR $ C, CHAR Q C, CHAR W C, CHAR E C, CHAR Q C,
\    CHAR W C, CHAR E C, CHAR Q C, CHAR W C, CHAR E C, CHAR R C, CHAR T C,
\    CHAR $ C, CHAR $ C,
\ T{ NON-EXISTENT-WORD FIND -> NON-EXISTENT-WORD 0 }T

\ ------------------------------------------------------------------------------
TESTING IF ... BEGIN ... REPEAT (unstructured)

T{ : UNS1 DUP 0 > IF 9 SWAP BEGIN 1+ DUP 3 > IF EXIT THEN REPEAT ; -> }T
T{ -6 UNS1 -> -6 }T
T{  1 UNS1 -> 9 4 }T

\ ------------------------------------------------------------------------------
TESTING DOES> doesn't cause a problem with a CREATEd address

: MAKE-2CONST DOES> 2@ ;
T{ CREATE 2K 3 , 2K , MAKE-2CONST 2K -> ' 2K >BODY 3 }T

\ ------------------------------------------------------------------------------
TESTING ALLOT ( n -- ) where n <= 0

T{ HERE 5 ALLOT -5 ALLOT HERE = -> <TRUE> }T
T{ HERE 0 ALLOT HERE = -> <TRUE> }T

\ ------------------------------------------------------------------------------

CR .( End of additional Core tests) CR
\ To test the ANS Forth Double-Number word set and double number extensions

\ This program was written by Gerry Jackson in 2006, with contributions from
\ others where indicated, and is in the public domain - it can be distributed
\ and/or modified in any way but please retain this notice.

\ This program is distributed in the hope that it will be useful,
\ but WITHOUT ANY WARRANTY; without even the implied warranty of
\ MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

\ The tests are not claimed to be comprehensive or correct
\ ------------------------------------------------------------------------------
\ Version 0.13  Assumptions and dependencies changed
\         0.12  1 August 2015 test D< acts on MS cells of double word
\         0.11  7 April 2015 2VALUE tested
\         0.6   1 April 2012 Tests placed in the public domain.
\               Immediate 2CONSTANTs and 2VARIABLEs tested
\         0.5   20 November 2009 Various constants renamed to avoid
\               redefinition warnings. <TRUE> and <FALSE> replaced
\               with TRUE and FALSE
\         0.4   6 March 2009 { and } replaced with T{ and }T
\               Tests rewritten to be independent of word size and
\               tests re-ordered
\         0.3   20 April 2007 ANS Forth words changed to upper case
\         0.2   30 Oct 2006 Updated following GForth test to include
\               various constants from core.fr
\         0.1   Oct 2006 First version released
\ ------------------------------------------------------------------------------
\ The tests are based on John Hayes test program for the core word set

\ Words tested in this file are:
\     2CONSTANT 2LITERAL 2VARIABLE D+ D- D. D.R D0< D0= D2* D2/
\     D< D= D>S DABS DMAX DMIN DNEGATE M*/ M+ 2ROT DU<
\ Also tests the interpreter and compiler reading a double number
\ ------------------------------------------------------------------------------
\ Assumptions and dependencies:
\     - tester.fr (or ttester.fs), errorreport.fth and utilities.fth have been
\       included prior to this file
\     - the Core word set is available and tested
\ ------------------------------------------------------------------------------
\ Constant definitions

DECIMAL
0 INVERT        CONSTANT 1SD
1SD 1 RSHIFT    CONSTANT MAX-INTD   \ 01...1
MAX-INTD INVERT CONSTANT MIN-INTD   \ 10...0
MAX-INTD 2/     CONSTANT HI-INT     \ 001...1
MIN-INTD 2/     CONSTANT LO-INT     \ 110...1

\ ------------------------------------------------------------------------------
TESTING interpreter and compiler reading double numbers, with/without prefixes

T{ 1. -> 1 0 }T
T{ -2. -> -2 -1 }T
T{ : RDL1 3. ; RDL1 -> 3 0 }T
T{ : RDL2 -4. ; RDL2 -> -4 -1 }T

VARIABLE OLD-DBASE
DECIMAL BASE @ OLD-DBASE !
T{ #12346789. -> 12346789. }T
T{ #-12346789. -> -12346789. }T
T{ $12aBcDeF. -> 313249263. }T
T{ $-12AbCdEf. -> -313249263. }T
T{ %10010110. -> 150. }T
T{ %-10010110. -> -150. }T
\ Check BASE is unchanged
T{ BASE @ OLD-DBASE @ = -> <TRUE> }T

\ Repeat in Hex mode
16 OLD-DBASE ! 16 BASE !
T{ #12346789. -> BC65A5. }T
T{ #-12346789. -> -BC65A5. }T
T{ $12aBcDeF. -> 12AbCdeF. }T
T{ $-12AbCdEf. -> -12ABCDef. }T
T{ %10010110. -> 96. }T
T{ %-10010110. -> -96. }T
\ Check BASE is unchanged
T{ BASE @ OLD-DBASE @ = -> <TRUE> }T   \ 2

DECIMAL
\ Check number prefixes in compile mode
T{ : dnmp  #8327. $-2cbe. %011010111. ; dnmp -> 8327. -11454. 215. }T

\ ------------------------------------------------------------------------------
TESTING 2CONSTANT

T{ 1 2 2CONSTANT 2C1 -> }T
T{ 2C1 -> 1 2 }T
T{ : CD1 2C1 ; -> }T
T{ CD1 -> 1 2 }T
T{ : CD2 2CONSTANT ; -> }T
T{ -1 -2 CD2 2C2 -> }T
T{ 2C2 -> -1 -2 }T
\           T{ 4 5 2CONSTANT 2C3 IMMEDIATE 2C3 -> 4 5 }T
\           T{ : CD6 2C3 2LITERAL ; CD6 -> 4 5 }T

\ ------------------------------------------------------------------------------
\ Some 2CONSTANTs for the following tests

1SD MAX-INTD 2CONSTANT MAX-2INT  \ 01...1
0   MIN-INTD 2CONSTANT MIN-2INT  \ 10...0
MAX-2INT 2/  2CONSTANT HI-2INT   \ 001...1
MIN-2INT 2/  2CONSTANT LO-2INT   \ 110...0

\ ------------------------------------------------------------------------------
TESTING DNEGATE

T{ 0. DNEGATE -> 0. }T
T{ 1. DNEGATE -> -1. }T
T{ -1. DNEGATE -> 1. }T
T{ MAX-2INT DNEGATE -> MIN-2INT SWAP 1+ SWAP }T
T{ MIN-2INT SWAP 1+ SWAP DNEGATE -> MAX-2INT }T

\ ------------------------------------------------------------------------------
TESTING D+ with small integers

T{  0.  5. D+ ->  5. }T
T{ -5.  0. D+ -> -5. }T
T{  1.  2. D+ ->  3. }T
T{  1. -2. D+ -> -1. }T
T{ -1.  2. D+ ->  1. }T
T{ -1. -2. D+ -> -3. }T
T{ -1.  1. D+ ->  0. }T

TESTING D+ with mid range integers

T{  0  0  0  5 D+ ->  0  5 }T
T{ -1  5  0  0 D+ -> -1  5 }T
T{  0  0  0 -5 D+ ->  0 -5 }T
T{  0 -5 -1  0 D+ -> -1 -5 }T
T{  0  1  0  2 D+ ->  0  3 }T
T{ -1  1  0 -2 D+ -> -1 -1 }T
T{  0 -1  0  2 D+ ->  0  1 }T
T{  0 -1 -1 -2 D+ -> -1 -3 }T
T{ -1 -1  0  1 D+ -> -1  0 }T
T{ MIN-INTD 0 2DUP D+ -> 0 1 }T
T{ MIN-INTD S>D MIN-INTD 0 D+ -> 0 0 }T

TESTING D+ with large double integers

T{ HI-2INT 1. D+ -> 0 HI-INT 1+ }T
T{ HI-2INT 2DUP D+ -> 1SD 1- MAX-INTD }T
T{ MAX-2INT MIN-2INT D+ -> -1. }T
T{ MAX-2INT LO-2INT D+ -> HI-2INT }T
T{ HI-2INT MIN-2INT D+ 1. D+ -> LO-2INT }T
T{ LO-2INT 2DUP D+ -> MIN-2INT }T

\ ------------------------------------------------------------------------------
TESTING D- with small integers

T{  0.  5. D- -> -5. }T
T{  5.  0. D- ->  5. }T
T{  0. -5. D- ->  5. }T
T{  1.  2. D- -> -1. }T
T{  1. -2. D- ->  3. }T
T{ -1.  2. D- -> -3. }T
T{ -1. -2. D- ->  1. }T
T{ -1. -1. D- ->  0. }T

TESTING D- with mid-range integers

T{  0  0  0  5 D- ->  0 -5 }T
T{ -1  5  0  0 D- -> -1  5 }T
T{  0  0 -1 -5 D- ->  1  4 }T
T{  0 -5  0  0 D- ->  0 -5 }T
T{ -1  1  0  2 D- -> -1 -1 }T
T{  0  1 -1 -2 D- ->  1  2 }T
T{  0 -1  0  2 D- ->  0 -3 }T
T{  0 -1  0 -2 D- ->  0  1 }T
T{  0  0  0  1 D- ->  0 -1 }T
T{ MIN-INTD 0 2DUP D- -> 0. }T
T{ MIN-INTD S>D MAX-INTD 0 D- -> 1 1SD }T

TESTING D- with large integers

T{ MAX-2INT MAX-2INT D- -> 0. }T
T{ MIN-2INT MIN-2INT D- -> 0. }T
T{ MAX-2INT HI-2INT  D- -> LO-2INT DNEGATE }T
T{ HI-2INT  LO-2INT  D- -> MAX-2INT }T
T{ LO-2INT  HI-2INT  D- -> MIN-2INT 1. D+ }T
T{ MIN-2INT MIN-2INT D- -> 0. }T
T{ MIN-2INT LO-2INT  D- -> LO-2INT }T

\ ------------------------------------------------------------------------------
TESTING D0< D0=

T{ 0. D0< -> FALSE }T
T{ 1. D0< -> FALSE }T
T{ MIN-INTD 0 D0< -> FALSE }T
T{ 0 MAX-INTD D0< -> FALSE }T
T{ MAX-2INT  D0< -> FALSE }T
T{ -1. D0< -> TRUE }T
T{ MIN-2INT D0< -> TRUE }T

T{ 1. D0= -> FALSE }T
T{ MIN-INTD 0 D0= -> FALSE }T
T{ MAX-2INT  D0= -> FALSE }T
T{ -1 MAX-INTD D0= -> FALSE }T
T{ 0. D0= -> TRUE }T
T{ -1. D0= -> FALSE }T
T{ 0 MIN-INTD D0= -> FALSE }T

\ ------------------------------------------------------------------------------
TESTING D2* D2/

T{ 0. D2* -> 0. D2* }T
T{ MIN-INTD 0 D2* -> 0 1 }T
T{ HI-2INT D2* -> MAX-2INT 1. D- }T
T{ LO-2INT D2* -> MIN-2INT }T

T{ 0. D2/ -> 0. }T
T{ 1. D2/ -> 0. }T
T{ 0 1 D2/ -> MIN-INTD 0 }T
T{ MAX-2INT D2/ -> HI-2INT }T
T{ -1. D2/ -> -1. }T
T{ MIN-2INT D2/ -> LO-2INT }T

\ ------------------------------------------------------------------------------
TESTING D< D=

T{  0.  1. D< -> TRUE  }T
T{  0.  0. D< -> FALSE }T
T{  1.  0. D< -> FALSE }T
T{ -1.  1. D< -> TRUE  }T
T{ -1.  0. D< -> TRUE  }T
T{ -2. -1. D< -> TRUE  }T
T{ -1. -2. D< -> FALSE }T
T{ 0 1   1. D< -> FALSE }T  \ Suggested by Helmut Eller
T{ 1.  0 1  D< -> TRUE  }T
T{ 0 -1 1 -2 D< -> FALSE }T
T{ 1 -2 0 -1 D< -> TRUE  }T
T{ -1. MAX-2INT D< -> TRUE }T
T{ MIN-2INT MAX-2INT D< -> TRUE }T
T{ MAX-2INT -1. D< -> FALSE }T
T{ MAX-2INT MIN-2INT D< -> FALSE }T
T{ MAX-2INT 2DUP -1. D+ D< -> FALSE }T
T{ MIN-2INT 2DUP  1. D+ D< -> TRUE  }T
T{ MAX-INTD S>D 2DUP 1. D+ D< -> TRUE }T \ Ensure D< acts on MS cells

T{ -1. -1. D= -> TRUE  }T
T{ -1.  0. D= -> FALSE }T
T{ -1.  1. D= -> FALSE }T
T{  0. -1. D= -> FALSE }T
T{  0.  0. D= -> TRUE  }T
T{  0.  1. D= -> FALSE }T
T{  1. -1. D= -> FALSE }T
T{  1.  0. D= -> FALSE }T
T{  1.  1. D= -> TRUE  }T

T{ 0 -1 0 -1 D= -> TRUE  }T
T{ 0 -1 0  0 D= -> FALSE }T
T{ 0 -1 0  1 D= -> FALSE }T
T{ 0  0 0 -1 D= -> FALSE }T
T{ 0  0 0  0 D= -> TRUE  }T
T{ 0  0 0  1 D= -> FALSE }T
T{ 0  1 0 -1 D= -> FALSE }T
T{ 0  1 0  0 D= -> FALSE }T
T{ 0  1 0  1 D= -> TRUE  }T

T{ MAX-2INT MIN-2INT D= -> FALSE }T
T{ MAX-2INT 0. D= -> FALSE }T
T{ MAX-2INT MAX-2INT D= -> TRUE }T
T{ MAX-2INT HI-2INT  D= -> FALSE }T
T{ MAX-2INT MIN-2INT D= -> FALSE }T
T{ MIN-2INT MIN-2INT D= -> TRUE }T
T{ MIN-2INT LO-2INT  D=  -> FALSE }T
T{ MIN-2INT MAX-2INT D= -> FALSE }T

\ ------------------------------------------------------------------------------
TESTING 2LITERAL 2VARIABLE

\ T{ : CD3 [ MAX-2INT ] 2LITERAL ; -> }T
\ T{ CD3 -> MAX-2INT }T
T{ 2VARIABLE 2V1 -> }T
T{ 0. 2V1 2! -> }T
T{ 2V1 2@ -> 0. }T
T{ -1 -2 2V1 2! -> }T
T{ 2V1 2@ -> -1 -2 }T
T{ : CD4 2VARIABLE ; -> }T
T{ CD4 2V2 -> }T
T{ : CD5 2V2 2! ; -> }T
T{ -2 -1 CD5 -> }T
T{ 2V2 2@ -> -2 -1 }T
\           T{ 2VARIABLE 2V3 IMMEDIATE 5 6 2V3 2! -> }T
\           T{ 2V3 2@ -> 5 6 }T
\           T{ : CD7 2V3 [ 2@ ] 2LITERAL ; CD7 -> 5 6 }T
\           T{ : CD8 [ 6 7 ] 2V3 [ 2! ] ; 2V3 2@ -> 6 7 }T

\ ------------------------------------------------------------------------------
TESTING DMAX DMIN

T{  1.  2. DMAX -> 2. }T
T{  1.  0. DMAX -> 1. }T
T{  1. -1. DMAX -> 1. }T
T{  1.  1. DMAX -> 1. }T
T{  0.  1. DMAX -> 1. }T
T{  0. -1. DMAX -> 0. }T
T{ -1.  1. DMAX -> 1. }T
T{ -1. -2. DMAX -> -1. }T

T{ MAX-2INT HI-2INT  DMAX -> MAX-2INT }T
T{ MAX-2INT MIN-2INT DMAX -> MAX-2INT }T
T{ MIN-2INT MAX-2INT DMAX -> MAX-2INT }T
T{ MIN-2INT LO-2INT  DMAX -> LO-2INT  }T

T{ MAX-2INT  1. DMAX -> MAX-2INT }T
T{ MAX-2INT -1. DMAX -> MAX-2INT }T
T{ MIN-2INT  1. DMAX ->  1. }T
T{ MIN-2INT -1. DMAX -> -1. }T


T{  1.  2. DMIN ->  1. }T
T{  1.  0. DMIN ->  0. }T
T{  1. -1. DMIN -> -1. }T
T{  1.  1. DMIN ->  1. }T
T{  0.  1. DMIN ->  0. }T
T{  0. -1. DMIN -> -1. }T
T{ -1.  1. DMIN -> -1. }T
T{ -1. -2. DMIN -> -2. }T

T{ MAX-2INT HI-2INT  DMIN -> HI-2INT  }T
T{ MAX-2INT MIN-2INT DMIN -> MIN-2INT }T
T{ MIN-2INT MAX-2INT DMIN -> MIN-2INT }T
T{ MIN-2INT LO-2INT  DMIN -> MIN-2INT }T

T{ MAX-2INT  1. DMIN ->  1. }T
T{ MAX-2INT -1. DMIN -> -1. }T
T{ MIN-2INT  1. DMIN -> MIN-2INT }T
T{ MIN-2INT -1. DMIN -> MIN-2INT }T

\ ------------------------------------------------------------------------------
TESTING D>S DABS

T{  1234  0 D>S ->  1234 }T
T{ -1234 -1 D>S -> -1234 }T
T{ MAX-INTD  0 D>S -> MAX-INTD }T
T{ MIN-INTD -1 D>S -> MIN-INTD }T

T{  1. DABS -> 1. }T
T{ -1. DABS -> 1. }T
T{ MAX-2INT DABS -> MAX-2INT }T
T{ MIN-2INT 1. D+ DABS -> MAX-2INT }T

\ ------------------------------------------------------------------------------
TESTING M+ M*/

T{ HI-2INT   1 M+ -> HI-2INT   1. D+ }T
T{ MAX-2INT -1 M+ -> MAX-2INT -1. D+ }T
T{ MIN-2INT  1 M+ -> MIN-2INT  1. D+ }T
T{ LO-2INT  -1 M+ -> LO-2INT  -1. D+ }T

\ To correct the result if the division is floored, only used when
\ necessary i.e. negative quotient and remainder <> 0

: ?FLOORED [ -3 2 / -2 = ] LITERAL IF 1. D- THEN ;

T{  5.  7 11 M*/ ->  3. }T
T{  5. -7 11 M*/ -> -3. ?FLOORED }T    \ FLOORED -4.
T{ -5.  7 11 M*/ -> -3. ?FLOORED }T    \ FLOORED -4.
T{ -5. -7 11 M*/ ->  3. }T
T{ MAX-2INT  8 16 M*/ -> HI-2INT }T
T{ MAX-2INT -8 16 M*/ -> HI-2INT DNEGATE ?FLOORED }T  \ FLOORED SUBTRACT 1
T{ MIN-2INT  8 16 M*/ -> LO-2INT }T
T{ MIN-2INT -8 16 M*/ -> LO-2INT DNEGATE }T
T{ MAX-2INT MAX-INTD MAX-INTD M*/ -> MAX-2INT }T
T{ MAX-2INT MAX-INTD 2/ MAX-INTD M*/ -> MAX-INTD 1- HI-2INT NIP }T
T{ MIN-2INT LO-2INT NIP 1+ DUP 1- NEGATE M*/ -> 0 MAX-INTD 1- }T
T{ MIN-2INT LO-2INT NIP 1- MAX-INTD M*/ -> MIN-INTD 3 + HI-2INT NIP 2 + }T
T{ MAX-2INT LO-2INT NIP DUP NEGATE M*/ -> MAX-2INT DNEGATE }T
T{ MIN-2INT MAX-INTD DUP M*/ -> MIN-2INT }T

\ ------------------------------------------------------------------------------
TESTING D. D.R

\ Create some large double numbers
MAX-2INT 71 73 M*/ 2CONSTANT DBL1
MIN-2INT 73 79 M*/ 2CONSTANT DBL2

: D>ASCII  ( D -- CADDR U )
   DUP >R <# DABS #S R> SIGN #>    ( -- CADDR1 U )
   HERE SWAP 2DUP 2>R CHARS DUP ALLOT MOVE 2R>
;

DBL1 D>ASCII 2CONSTANT "DBL1"
DBL2 D>ASCII 2CONSTANT "DBL2"

: DOUBLEOUTPUT
   CR ." You should see lines duplicated:" CR
   5 SPACES "DBL1" TYPE CR
   5 SPACES DBL1 D. CR
   8 SPACES "DBL1" DUP >R TYPE CR
   5 SPACES DBL1 R> 3 + D.R CR
   5 SPACES "DBL2" TYPE CR
   5 SPACES DBL2 D. CR
   10 SPACES "DBL2" DUP >R TYPE CR
   5 SPACES DBL2 R> 5 + D.R CR
;

T{ DOUBLEOUTPUT -> }T

\ ------------------------------------------------------------------------------
TESTING 2ROT DU< (Double Number extension words)

T{ 1. 2. 3. 2ROT -> 2. 3. 1. }T
T{ MAX-2INT MIN-2INT 1. 2ROT -> MIN-2INT 1. MAX-2INT }T

T{  1.  1. DU< -> FALSE }T
T{  1. -1. DU< -> TRUE  }T
T{ -1.  1. DU< -> FALSE }T
T{ -1. -2. DU< -> FALSE }T
T{ 0 1   1. DU< -> FALSE }T
T{ 1.  0 1  DU< -> TRUE  }T
T{ 0 -1 1 -2 DU< -> FALSE }T
T{ 1 -2 0 -1 DU< -> TRUE  }T

T{ MAX-2INT HI-2INT  DU< -> FALSE }T
T{ HI-2INT  MAX-2INT DU< -> TRUE  }T
T{ MAX-2INT MIN-2INT DU< -> TRUE }T
T{ MIN-2INT MAX-2INT DU< -> FALSE }T
T{ MIN-2INT LO-2INT  DU< -> TRUE }T

\ ------------------------------------------------------------------------------
\           TESTING 2VALUE
\
\           T{ 1111 2222 2VALUE 2VAL -> }T
\           T{ 2VAL -> 1111 2222 }T
\           T{ 3333 4444 TO 2VAL -> }T
\           T{ 2VAL -> 3333 4444 }T
\           T{ : TO-2VAL TO 2VAL ; 5555 6666 TO-2VAL -> }T
\           T{ 2VAL -> 5555 6666 }T
\
\ ------------------------------------------------------------------------------

\ DOUBLE-ERRORS SET-ERROR-COUNT

CR .( End of Double-Number word tests) CR

\ To test the ANS Forth String word set

\ This program was written by Gerry Jackson in 2006, with contributions from
\ others where indicated, and is in the public domain - it can be distributed
\ and/or modified in any way but please retain this notice.

\ This program is distributed in the hope that it will be useful,
\ but WITHOUT ANY WARRANTY; without even the implied warranty of
\ MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

\ The tests are not claimed to be comprehensive or correct

\ ------------------------------------------------------------------------------
\ Version 0.13 13 Nov 2015 Interpretive use of S" replaced by $" from
\                          utilities.fth
\         0.11 25 April 2015 Tests for REPLACES SUBSTITUTE UNESCAPE added
\         0.6 1 April 2012 Tests placed in the public domain.
\         0.5 29 April 2010 Added tests for SEARCH and COMPARE with
\             all strings zero length (suggested by Krishna Myneni).
\             SLITERAL test amended in line with comp.lang.forth
\             discussion
\         0.4 30 November 2009 <TRUE> and <FALSE> replaced with TRUE
\             and FALSE
\         0.3 6 March 2009 { and } replaced with T{ and }T
\         0.2 20 April 2007 ANS Forth words changed to upper case
\         0.1 Oct 2006 First version released

\ ------------------------------------------------------------------------------
\ The tests are based on John Hayes test program for the core word set
\ and requires those files to have been loaded

\ Words tested in this file are:
\     -TRAILING /STRING BLANK CMOVE CMOVE> COMPARE SEARCH SLITERAL
\     REPLACES SUBSTITUTE UNESCAPE
\
\ ------------------------------------------------------------------------------
\ Assumptions, dependencies and notes:
\     - tester.fr (or ttester.fs), errorreport.fth and utilities.fth have been
\       included prior to this file
\     - the Core word set is available and tested
\     - COMPARE is case sensitive
\ ------------------------------------------------------------------------------

TESTING String word set

DECIMAL

T{ :  S1 S" abcdefghijklmnopqrstuvwxyz" ; -> }T
T{ :  S2 S" abc"   ; -> }T
T{ :  S3 S" jklmn" ; -> }T
T{ :  S4 S" z"     ; -> }T
T{ :  S5 S" mnoq"  ; -> }T
T{ :  S6 S" 12345" ; -> }T
T{ :  S7 S" "      ; -> }T
T{ :  S8 S" abc  " ; -> }T
T{ :  S9 S"      " ; -> }T
T{ : S10 S"    a " ; -> }T

\ ------------------------------------------------------------------------------
\ TESTING -TRAILING
\
\ T{  S1 -TRAILING -> S1 }T
\ T{  S8 -TRAILING -> S8 2 - }T
\ T{  S7 -TRAILING -> S7 }T
\ T{  S9 -TRAILING -> S9 DROP 0 }T
\ T{ S10 -TRAILING -> S10 1- }T

\ ------------------------------------------------------------------------------
TESTING /STRING

T{ S1  5 /STRING -> S1 SWAP 5 + SWAP 5 - }T
T{ S1 10 /STRING -4 /STRING -> S1 6 /STRING }T
T{ S1  0 /STRING -> S1 }T


\ ------------------------------------------------------------------------------
TESTING D<>

T{ -1. -1. D<> -> FALSE  }T
T{ -1.  0. D<> -> TRUE }T
T{ -1.  1. D<> -> TRUE }T
T{  0. -1. D<> -> TRUE }T
T{  0.  0. D<> -> FALSE  }T
T{  0.  1. D<> -> TRUE }T
T{  1. -1. D<> -> TRUE }T
T{  1.  0. D<> -> TRUE }T
T{  1.  1. D<> -> FALSE  }T

T{ 0 -1 0 -1 D<> -> FALSE  }T
T{ 0 -1 0  0 D<> -> TRUE }T
T{ 0 -1 0  1 D<> -> TRUE }T
T{ 0  0 0 -1 D<> -> TRUE }T
T{ 0  0 0  0 D<> -> FALSE  }T
T{ 0  0 0  1 D<> -> TRUE }T
T{ 0  1 0 -1 D<> -> TRUE }T
T{ 0  1 0  0 D<> -> TRUE }T
T{ 0  1 0  1 D<> -> FALSE  }T

T{ MAX-2INT MIN-2INT D<> -> TRUE }T
T{ MAX-2INT 0. D<> -> TRUE }T
T{ MAX-2INT MAX-2INT D<> -> FALSE }T
T{ MAX-2INT HI-2INT  D<> -> TRUE }T
T{ MAX-2INT MIN-2INT D<> -> TRUE }T
T{ MIN-2INT MIN-2INT D<> -> FALSE }T
T{ MIN-2INT LO-2INT  D<>  -> TRUE }T
T{ MIN-2INT MAX-2INT D<> -> TRUE }T

\ ------------------------------------------------------------------------------
TESTING D> D<= D>=

T{  0.  1. 2SWAP D> -> TRUE  }T
T{  0.  0. 2SWAP D> -> FALSE }T
T{  1.  0. 2SWAP D> -> FALSE }T
T{ -1.  1. 2SWAP D> -> TRUE  }T
T{ -1.  0. 2SWAP D> -> TRUE  }T
T{ -2. -1. 2SWAP D> -> TRUE  }T
T{ -1. -2. 2SWAP D> -> FALSE }T
T{ 0 1   1. 2SWAP D> -> FALSE }T  \ Suggested by Helmut Eller
T{ 1.  0 1  2SWAP D> -> TRUE  }T
T{ 0 -1 1 -2 2SWAP D> -> FALSE }T
T{ 1 -2 0 -1 2SWAP D> -> TRUE  }T
T{ -1. MAX-2INT 2SWAP D> -> TRUE }T
T{ MIN-2INT MAX-2INT 2SWAP D> -> TRUE }T
T{ MAX-2INT -1. 2SWAP D> -> FALSE }T
T{ MAX-2INT MIN-2INT 2SWAP D> -> FALSE }T
T{ MAX-2INT 2DUP -1. D+ 2SWAP D> -> FALSE }T
T{ MIN-2INT 2DUP  1. D+ 2SWAP D> -> TRUE  }T
T{ MAX-INTD S>D 2DUP 1. D+ 2SWAP D> -> TRUE }T \ Ensure 2SWAP D> acts on MS cells


T{  0.  1. 2SWAP D<= INVERT -> TRUE  }T
T{  0.  0. 2SWAP D<= INVERT -> FALSE }T
T{  1.  0. 2SWAP D<= INVERT -> FALSE }T
T{ -1.  1. 2SWAP D<= INVERT -> TRUE  }T
T{ -1.  0. 2SWAP D<= INVERT -> TRUE  }T
T{ -2. -1. 2SWAP D<= INVERT -> TRUE  }T
T{ -1. -2. 2SWAP D<= INVERT -> FALSE }T
T{ 0 1   1. 2SWAP D<= INVERT -> FALSE }T  \ Suggested by Helmut Eller
T{ 1.  0 1  2SWAP D<= INVERT -> TRUE  }T
T{ 0 -1 1 -2 2SWAP D<= INVERT -> FALSE }T
T{ 1 -2 0 -1 2SWAP D<= INVERT -> TRUE  }T
T{ -1. MAX-2INT 2SWAP D<= INVERT -> TRUE }T
T{ MIN-2INT MAX-2INT 2SWAP D<= INVERT -> TRUE }T
T{ MAX-2INT -1. 2SWAP D<= INVERT -> FALSE }T
T{ MAX-2INT MIN-2INT 2SWAP D<= INVERT -> FALSE }T
T{ MAX-2INT 2DUP -1. D+ 2SWAP D<= INVERT -> FALSE }T
T{ MIN-2INT 2DUP  1. D+ 2SWAP D<= INVERT -> TRUE  }T
T{ MAX-INTD S>D 2DUP 1. D+ 2SWAP D<= INVERT -> TRUE }T \ Ensure 2SWAP D<= INVERT acts on MS cells


T{  0.  1. D>= INVERT -> TRUE  }T
T{  0.  0. D>= INVERT -> FALSE }T
T{  1.  0. D>= INVERT -> FALSE }T
T{ -1.  1. D>= INVERT -> TRUE  }T
T{ -1.  0. D>= INVERT -> TRUE  }T
T{ -2. -1. D>= INVERT -> TRUE  }T
T{ -1. -2. D>= INVERT -> FALSE }T
T{ 0 1   1. D>= INVERT -> FALSE }T  \ Suggested by Helmut Eller
T{ 1.  0 1  D>= INVERT -> TRUE  }T
T{ 0 -1 1 -2 D>= INVERT -> FALSE }T
T{ 1 -2 0 -1 D>= INVERT -> TRUE  }T
T{ -1. MAX-2INT D>= INVERT -> TRUE }T
T{ MIN-2INT MAX-2INT D>= INVERT -> TRUE }T
T{ MAX-2INT -1. D>= INVERT -> FALSE }T
T{ MAX-2INT MIN-2INT D>= INVERT -> FALSE }T
T{ MAX-2INT 2DUP -1. D+ D>= INVERT -> FALSE }T
T{ MIN-2INT 2DUP  1. D+ D>= INVERT -> TRUE  }T
T{ MAX-INTD S>D 2DUP 1. D+ D>= INVERT -> TRUE }T \ Ensure D>= INVERT acts on MS cells


\ ------------------------------------------------------------------------------
TESTING D> D<= D>=

T{  1.  1. 2SWAP DU> -> FALSE }T
T{  1. -1. 2SWAP DU> -> TRUE  }T
T{ -1.  1. 2SWAP DU> -> FALSE }T
T{ -1. -2. 2SWAP DU> -> FALSE }T
T{ 0 1   1. 2SWAP DU> -> FALSE }T
T{ 1.  0 1  2SWAP DU> -> TRUE  }T
T{ 0 -1 1 -2 2SWAP DU> -> FALSE }T
T{ 1 -2 0 -1 2SWAP DU> -> TRUE  }T

T{ MAX-2INT HI-2INT  2SWAP DU> -> FALSE }T
T{ HI-2INT  MAX-2INT 2SWAP DU> -> TRUE  }T
T{ MAX-2INT MIN-2INT 2SWAP DU> -> TRUE }T
T{ MIN-2INT MAX-2INT 2SWAP DU> -> FALSE }T
T{ MIN-2INT LO-2INT  2SWAP DU> -> TRUE }T


T{  1.  1. 2SWAP DU<= INVERT -> FALSE }T
T{  1. -1. 2SWAP DU<= INVERT -> TRUE  }T
T{ -1.  1. 2SWAP DU<= INVERT -> FALSE }T
T{ -1. -2. 2SWAP DU<= INVERT -> FALSE }T
T{ 0 1   1. 2SWAP DU<= INVERT -> FALSE }T
T{ 1.  0 1  2SWAP DU<= INVERT -> TRUE  }T
T{ 0 -1 1 -2 2SWAP DU<= INVERT -> FALSE }T
T{ 1 -2 0 -1 2SWAP DU<= INVERT -> TRUE  }T

T{ MAX-2INT HI-2INT  2SWAP DU<= INVERT -> FALSE }T
T{ HI-2INT  MAX-2INT 2SWAP DU<= INVERT -> TRUE  }T
T{ MAX-2INT MIN-2INT 2SWAP DU<= INVERT -> TRUE }T
T{ MIN-2INT MAX-2INT 2SWAP DU<= INVERT -> FALSE }T
T{ MIN-2INT LO-2INT  2SWAP DU<= INVERT -> TRUE }T


T{  1.  1. DU>= INVERT -> FALSE }T
T{  1. -1. DU>= INVERT -> TRUE  }T
T{ -1.  1. DU>= INVERT -> FALSE }T
T{ -1. -2. DU>= INVERT -> FALSE }T
T{ 0 1   1. DU>= INVERT -> FALSE }T
T{ 1.  0 1  DU>= INVERT -> TRUE  }T
T{ 0 -1 1 -2 DU>= INVERT -> FALSE }T
T{ 1 -2 0 -1 DU>= INVERT -> TRUE  }T

T{ MAX-2INT HI-2INT  DU>= INVERT -> FALSE }T
T{ HI-2INT  MAX-2INT DU>= INVERT -> TRUE  }T
T{ MAX-2INT MIN-2INT DU>= INVERT -> TRUE }T
T{ MIN-2INT MAX-2INT DU>= INVERT -> FALSE }T
T{ MIN-2INT LO-2INT  DU>= INVERT -> TRUE }T

\ ------------------------------------------------------------------------------
TESTING UD.

: UDOUBLEOUTPUT
   CR ." You should see lines duplicated:" CR
   5 SPACES "DBL1" TYPE CR
   5 SPACES DBL1 UD. CR
;

T{ UDOUBLEOUTPUT -> }T

\ ------------------------------------------------------------------------------
TESTING DSHR DSHL

T{ 0. DSHL -> 0. DSHL }T
T{ MIN-INTD 0 DSHL -> 0 1 }T
T{ HI-2INT DSHL -> MAX-2INT 1. D- }T
T{ LO-2INT DSHL -> MIN-2INT }T

T{ 0. DSHR -> 0. }T
T{ 1. DSHR -> 0. }T
T{ 0 1 DSHR -> MIN-INTD 0 }T
T{ MAX-2INT DSHR -> HI-2INT }T

\ ------------------------------------------------------------------------------
TESTING NOT

T{ 0S NOT -> 1S }T
T{ 1S NOT -> 0S }T


\ ------------------------------------------------------------------------------
TESTING <= >=

T{ 0 1 >= INVERT -> <TRUE> }T
T{ 1 2 >= INVERT -> <TRUE> }T
T{ -1 0 >= INVERT -> <TRUE> }T
T{ -1 1 >= INVERT -> <TRUE> }T
T{ MIN-INT 0 >= INVERT -> <TRUE> }T
T{ MIN-INT MAX-INT >= INVERT -> <TRUE> }T
T{ 0 MAX-INT >= INVERT -> <TRUE> }T
T{ 0 0 >= INVERT -> <FALSE> }T
T{ 1 1 >= INVERT -> <FALSE> }T
T{ 1 0 >= INVERT -> <FALSE> }T
T{ 2 1 >= INVERT -> <FALSE> }T
T{ 0 -1 >= INVERT -> <FALSE> }T
T{ 1 -1 >= INVERT -> <FALSE> }T
T{ 0 MIN-INT >= INVERT -> <FALSE> }T
T{ MAX-INT MIN-INT >= INVERT -> <FALSE> }T
T{ MAX-INT 0 >= INVERT -> <FALSE> }T

T{ 0 1 <= INVERT -> <FALSE> }T
T{ 1 2 <= INVERT -> <FALSE> }T
T{ -1 0 <= INVERT -> <FALSE> }T
T{ -1 1 <= INVERT -> <FALSE> }T
T{ MIN-INT 0 <= INVERT -> <FALSE> }T
T{ MIN-INT MAX-INT <= INVERT -> <FALSE> }T
T{ 0 MAX-INT <= INVERT -> <FALSE> }T
T{ 0 0 <= INVERT -> <FALSE> }T
T{ 1 1 <= INVERT -> <FALSE> }T
T{ 1 0 <= INVERT -> <TRUE> }T
T{ 2 1 <= INVERT -> <TRUE> }T
T{ 0 -1 <= INVERT -> <TRUE> }T
T{ 1 -1 <= INVERT -> <TRUE> }T
T{ 0 MIN-INT <= INVERT -> <TRUE> }T
T{ MAX-INT MIN-INT <= INVERT -> <TRUE> }T
T{ MAX-INT 0 <= INVERT -> <TRUE> }T

\ ------------------------------------------------------------------------------
TESTING U<= U>= UMIN UMAX

T{ 0 1 U>= INVERT -> <TRUE> }T
T{ 1 2 U>= INVERT -> <TRUE> }T
T{ 0 MID-UINT U>= INVERT -> <TRUE> }T
T{ 0 MAX-UINT U>= INVERT -> <TRUE> }T
T{ MID-UINT MAX-UINT U>= INVERT -> <TRUE> }T
T{ 0 0 U>= INVERT -> <FALSE> }T
T{ 1 1 U>= INVERT -> <FALSE> }T
T{ 1 0 U>= INVERT -> <FALSE> }T
T{ 2 1 U>= INVERT -> <FALSE> }T
T{ MID-UINT 0 U>= INVERT -> <FALSE> }T
T{ MAX-UINT 0 U>= INVERT -> <FALSE> }T
T{ MAX-UINT MID-UINT U>= INVERT -> <FALSE> }T

T{ 0 1 SWAP U<= INVERT -> <TRUE> }T
T{ 1 2 SWAP U<= INVERT -> <TRUE> }T
T{ 0 MID-UINT SWAP U<= INVERT -> <TRUE> }T
T{ 0 MAX-UINT SWAP U<= INVERT -> <TRUE> }T
T{ MID-UINT MAX-UINT SWAP U<= INVERT -> <TRUE> }T
T{ 0 0 SWAP U<= INVERT -> <FALSE> }T
T{ 1 1 SWAP U<= INVERT -> <FALSE> }T
T{ 1 0 SWAP U<= INVERT -> <FALSE> }T
T{ 2 1 SWAP U<= INVERT -> <FALSE> }T
T{ MID-UINT 0 SWAP U<= INVERT -> <FALSE> }T
T{ MAX-UINT 0 SWAP U<= INVERT -> <FALSE> }T
T{ MAX-UINT MID-UINT SWAP U<= INVERT -> <FALSE> }T


T{ 0 1 UMIN -> 0 }T
T{ 1 2 UMIN -> 1 }T
T{ -1 0 UMIN -> 0 }T
T{ -1 1 UMIN -> 1 }T
T{ MIN-INT 0 UMIN -> 0 }T
T{ MIN-INT MAX-INT UMIN -> MAX-INT }T
T{ 0 MAX-INT UMIN -> 0 }T
T{ 0 0 UMIN -> 0 }T
T{ 1 1 UMIN -> 1 }T
T{ 1 0 UMIN -> 0 }T
T{ 2 1 UMIN -> 1 }T
T{ 0 -1 UMIN -> 0 }T
T{ 1 -1 UMIN -> 1 }T
T{ 0 MIN-INT UMIN -> 0 }T
T{ MAX-INT MIN-INT UMIN -> MAX-INT }T
T{ MAX-INT 0 UMIN -> 0 }T

T{ 0 1 UMAX -> 1 }T
T{ 1 2 UMAX -> 2 }T
T{ -1 0 UMAX -> -1 }T
T{ -1 1 UMAX -> -1 }T
T{ MIN-INT 0 UMAX -> MIN-INT }T
T{ MIN-INT MAX-INT UMAX -> MIN-INT }T
T{ 0 MAX-INT UMAX -> MAX-INT }T
T{ 0 0 UMAX -> 0 }T
T{ 1 1 UMAX -> 1 }T
T{ 1 0 UMAX -> 1 }T
T{ 2 1 UMAX -> 2 }T
T{ 0 -1 UMAX -> -1 }T
T{ 1 -1 UMAX -> -1 }T
T{ 0 MIN-INT UMAX -> MIN-INT }T
T{ MAX-INT MIN-INT UMAX -> MIN-INT }T
T{ MAX-INT 0 UMAX -> MAX-INT }T

\ ------------------------------------------------------------------------------
TESTING F* F/

T{ 2,0 1,0 F/ -> 2,0 }T
T{ 2,0 2,0 F/ -> 1,0 }T
T{ 2,0 4,0 F/ -> 0,5 }T
T{ 2,0 8,0 F/ -> 0,25 }T

T{ 2,0 -1,0 F/ -> -2,0 }T
T{ 2,0 -2,0 F/ -> -1,0 }T
T{ 2,0 -4,0 F/ -> -0,5 }T
T{ 2,0 -8,0 F/ -> -0,25 }T

T{ -2,0 1,0 F/ -> -2,0 }T
T{ -2,0 2,0 F/ -> -1,0 }T
T{ -2,0 4,0 F/ -> -0,5 }T
T{ -2,0 8,0 F/ -> -0,25 }T

T{ -2,0 -1,0 F/ -> 2,0 }T
T{ -2,0 -2,0 F/ -> 1,0 }T
T{ -2,0 -4,0 F/ -> 0,5 }T
T{ -2,0 -8,0 F/ -> 0,25 }T


T{ 0,25 1,0 F* -> 0,25 }T
T{ 0,25 2,0 F* -> 0,5 }T
T{ 0,25 4,0 F* -> 1,0 }T
T{ 0,25 8,0 F* -> 2,0 }T

T{ 0,25 -1,0 F* -> -0,25 }T
T{ 0,25 -2,0 F* -> -0,5 }T
T{ 0,25 -4,0 F* -> -1,0 }T
T{ 0,25 -8,0 F* -> -2,0 }T

T{ -0,25 1,0 F* -> -0,25 }T
T{ -0,25 2,0 F* -> -0,5 }T
T{ -0,25 4,0 F* -> -1,0 }T
T{ -0,25 8,0 F* -> -2,0 }T

T{ -0,25 -1,0 F* -> 0,25 }T
T{ -0,25 -2,0 F* -> 0,5 }T
T{ -0,25 -4,0 F* -> 1,0 }T
T{ -0,25 -8,0 F* -> 2,0 }T

\ ------------------------------------------------------------------------------
TESTING F. F.N

T{ 3,14159 F. -> }T
T{ 3,14159 3 F.N -> }T

T{ -3,14159 F. -> }T
T{ -3,14159 3 F.N -> }T

T{ 3,14159 0 F.N -> }T

\ ------------------------------------------------------------------------------
TESTING S>F

T{  0 S>F ->  0,0 }T
T{  1 S>F ->  1,0 }T
T{ -1 S>F -> -1,0 }T

\ ------------------------------------------------------------------------------
TESTING RDEPTH

T{ : RD0 RDEPTH RDEPTH SWAP - ; RD0 -> 0 }T
T{ : RD1 RDEPTH 0 >R RDEPTH RDROP SWAP - ; RD1 -> 1 }T
T{ : RD2 RDEPTH 0 >R 1 >R RDEPTH RDROP RDROP SWAP - ; RD2 -> 2 }T

\ ------------------------------------------------------------------------------
TESTING ARSHIFT

HEX

T{ 0S 1 ARSHIFT -> 0S }T
T{ 1 1 ARSHIFT -> 0 }T
T{ 4000 1 ARSHIFT -> 2000 }T
T{ 1S 1 ARSHIFT -> 1S }T            \ MSB PROPOGATED
T{ 1S 1 XOR 1 ARSHIFT -> 1S }T
T{ MSB 1 ARSHIFT MSB AND -> MSB }T

T{ 1 0 ARSHIFT -> 1 }T
T{ 1 1 ARSHIFT -> 0 }T
T{ 2 1 ARSHIFT -> 1 }T
T{ 4 2 ARSHIFT -> 1 }T

DECIMAL

\ ------------------------------------------------------------------------------
TESTING 2OR 2AND 2XOR

HEX

T{ 0S 0S 0S 0S 2OR -> 0S 0S }T
T{ 0S 0S 0S 1S 2OR -> 0S 1S }T
T{ 0S 0S 1S 0S 2OR -> 1S 0S }T
T{ 0S 0S 1S 1S 2OR -> 1S 1S }T

T{ 0S 1S 0S 0S 2OR -> 0S 1S }T
T{ 0S 1S 0S 1S 2OR -> 0S 1S }T
T{ 0S 1S 1S 0S 2OR -> 1S 1S }T
T{ 0S 1S 1S 1S 2OR -> 1S 1S }T

T{ 1S 0S 0S 0S 2OR -> 1S 0S }T
T{ 1S 0S 0S 1S 2OR -> 1S 1S }T
T{ 1S 0S 1S 0S 2OR -> 1S 0S }T
T{ 1S 0S 1S 1S 2OR -> 1S 1S }T

T{ 1S 1S 0S 0S 2OR -> 1S 1S }T
T{ 1S 1S 0S 1S 2OR -> 1S 1S }T
T{ 1S 1S 1S 0S 2OR -> 1S 1S }T
T{ 1S 1S 1S 1S 2OR -> 1S 1S }T


T{ 0S 0S 0S 0S 2AND -> 0S 0S }T
T{ 0S 0S 0S 1S 2AND -> 0S 0S }T
T{ 0S 0S 1S 0S 2AND -> 0S 0S }T
T{ 0S 0S 1S 1S 2AND -> 0S 0S }T

T{ 0S 1S 0S 0S 2AND -> 0S 0S }T
T{ 0S 1S 0S 1S 2AND -> 0S 1S }T
T{ 0S 1S 1S 0S 2AND -> 0S 0S }T
T{ 0S 1S 1S 1S 2AND -> 0S 1S }T

T{ 1S 0S 0S 0S 2AND -> 0S 0S }T
T{ 1S 0S 0S 1S 2AND -> 0S 0S }T
T{ 1S 0S 1S 0S 2AND -> 1S 0S }T
T{ 1S 0S 1S 1S 2AND -> 1S 0S }T

T{ 1S 1S 0S 0S 2AND -> 0S 0S }T
T{ 1S 1S 0S 1S 2AND -> 0S 1S }T
T{ 1S 1S 1S 0S 2AND -> 1S 0S }T
T{ 1S 1S 1S 1S 2AND -> 1S 1S }T


T{ 0S 0S 0S 0S 2XOR -> 0S 0S }T
T{ 0S 0S 0S 1S 2XOR -> 0S 1S }T
T{ 0S 0S 1S 0S 2XOR -> 1S 0S }T
T{ 0S 0S 1S 1S 2XOR -> 1S 1S }T

T{ 0S 1S 0S 0S 2XOR -> 0S 1S }T
T{ 0S 1S 0S 1S 2XOR -> 0S 0S }T
T{ 0S 1S 1S 0S 2XOR -> 1S 1S }T
T{ 0S 1S 1S 1S 2XOR -> 1S 0S }T

T{ 1S 0S 0S 0S 2XOR -> 1S 0S }T
T{ 1S 0S 0S 1S 2XOR -> 1S 1S }T
T{ 1S 0S 1S 0S 2XOR -> 0S 0S }T
T{ 1S 0S 1S 1S 2XOR -> 0S 1S }T

T{ 1S 1S 0S 0S 2XOR -> 1S 1S }T
T{ 1S 1S 0S 1S 2XOR -> 1S 0S }T
T{ 1S 1S 1S 0S 2XOR -> 0S 1S }T
T{ 1S 1S 1S 1S 2XOR -> 0S 0S }T

DECIMAL


\ ------------------------------------------------------------------------------
TESTING 2LSHIFT 2RSHIFT 2ARSHIFT

0    CONSTANT 0S
0 INVERT CONSTANT 1S

T{ 1 0 1 2LSHIFT -> 1 0 D2* }T
T{ 1 0 2 2LSHIFT -> 1 0 D2* D2* }T
T{ 1 0 3 2LSHIFT -> 1 0 D2* D2* D2* }T

T{ 0 1 1 2LSHIFT -> 0 1 D2* }T
T{ 0 1 2 2LSHIFT -> 0 1 D2* D2* }T
T{ 0 1 3 2LSHIFT -> 0 1 D2* D2* D2* }T

T{ 1S 0S 1 2LSHIFT -> 1S 0S D2* }T
T{ 1S 0S 2 2LSHIFT -> 1S 0S D2* D2* }T
T{ 1S 0S 3 2LSHIFT -> 1S 0S D2* D2* D2* }T

T{ 0S 1S 1 2LSHIFT -> 0S 1S D2* }T
T{ 0S 1S 2 2LSHIFT -> 0S 1S D2* D2* }T
T{ 0S 1S 3 2LSHIFT -> 0S 1S D2* D2* D2* }T


T{ 1 0 1 2ARSHIFT -> 1 0 D2/ }T
T{ 1 0 2 2ARSHIFT -> 1 0 D2/ D2/ }T
T{ 1 0 3 2ARSHIFT -> 1 0 D2/ D2/ D2/ }T

T{ 0 1 1 2ARSHIFT -> 0 1 D2/ }T
T{ 0 1 2 2ARSHIFT -> 0 1 D2/ D2/ }T
T{ 0 1 3 2ARSHIFT -> 0 1 D2/ D2/ D2/ }T

T{ 1S 0S 1 2ARSHIFT -> 1S 0S D2/ }T
T{ 1S 0S 2 2ARSHIFT -> 1S 0S D2/ D2/ }T
T{ 1S 0S 3 2ARSHIFT -> 1S 0S D2/ D2/ D2/ }T

T{ 0S 1S 1 2ARSHIFT -> 0S 1S D2/ }T
T{ 0S 1S 2 2ARSHIFT -> 0S 1S D2/ D2/ }T
T{ 0S 1S 3 2ARSHIFT -> 0S 1S D2/ D2/ D2/ }T


T{ 1 0 1 2RSHIFT -> 1 0 D2/ }T
T{ 1 0 2 2RSHIFT -> 1 0 D2/ D2/ }T
T{ 1 0 3 2RSHIFT -> 1 0 D2/ D2/ D2/ }T

T{ 0 1 1 2RSHIFT -> 0 1 D2/ }T
T{ 0 1 2 2RSHIFT -> 0 1 D2/ D2/ }T
T{ 0 1 3 2RSHIFT -> 0 1 D2/ D2/ D2/ }T

T{ 1S 0S 1 2RSHIFT -> 1S 0S D2/ }T
T{ 1S 0S 2 2RSHIFT -> 1S 0S D2/ D2/ }T
T{ 1S 0S 3 2RSHIFT -> 1S 0S D2/ D2/ D2/ }T

T{ 0S MAX-INT 1 2RSHIFT -> 0S MAX-INT D2/ }T
T{ 0S MAX-INT 2 2RSHIFT -> 0S MAX-INT D2/ D2/ }T
T{ 0S MAX-INT 3 2RSHIFT -> 0S MAX-INT D2/ D2/ D2/ }T

T{ 0 MAX-INT  1 CELLS 8 * 2ARSHIFT -> MAX-INT  0  }T
T{ 0 MAX-UINT 1 CELLS 8 * 2ARSHIFT -> MAX-UINT 1S }T

\ ------------------------------------------------------------------------------
TESTING UD/MOD

T{ 0. 2. UD/MOD -> 0. 0. }T
T{ 1. 2. UD/MOD -> 1. 0. }T
T{ 2. 2. UD/MOD -> 0. 1. }T
T{ 3. 2. UD/MOD -> 1. 1. }T
T{ 4. 2. UD/MOD -> 0. 2. }T

T{  3.  2. UD/MOD ->  1.                 1.  }T
T{ -3.  2. UD/MOD ->  1. MAX-UINT 1- MAX-INT }T
T{  3. -2. UD/MOD ->  3.                 0.  }T
T{ -3. -2. UD/MOD -> -3.                 0.  }T

\ ------------------------------------------------------------------------------
TESTING COMPILETOIMEM/EMEM

T{ ramvar-here 256 1024 * < -> <TRUE> }T
T{ compiletoimem compiletoemem? -> <FALSE> }T
T{ here ramvar-here < -> <TRUE> }T
: imemword 1479 ;
compiletoemem
T{ here $20000000 > -> <TRUE> }T
T{ here 1024 1024 * 256 * $20000000 + < -> <TRUE> }T
T{ compiletoemem? -> <TRUE> }T
: ememword 9753 ;
T{ imemword -> 1479 }T
T{ ememword -> 9753 }T
T{ ' imemword ramvar-here < -> <TRUE> }T
T{ ' ememword $20000000 > -> <TRUE> }T
T{ ' ememword 1024 1024 * 256 * $20000000 + < -> <TRUE> }T
T{ compiletoemem? -> <TRUE> }T
compileto> dup 0<> ?assert ( compileto )
compiletoimem ( compileto )
compileto> 0= ?assert ( compileto )
>compileto ( )
T{ compileto> -> <TRUE> }T
compiletoemem
compileto-save
  compiletoimem
  compileto-save
    compiletoemem
  compileto-restore
  T{ compiletoemem? -> <FALSE> }T
compileto-restore
T{ compiletoemem? -> <TRUE> }T

\ ------------------------------------------------------------------------------
TESTING INTERRUPTS

0 1 nvariable timer-irq-received
0 1 nvariable saved-mcause
0 1 nvariable saved-mip

: mtime-irq-handle
  mip mie and saved-mip !
  mcause saved-mcause !
  ." IRQ mip : " mip hex. cr
  ." IRQ mcause : " mcause hex. cr
  -1 s>d mtimecmp64! \ Disable timer
  ." MTIMER IRQ received." cr true timer-irq-received ! ;

: wait-for-timer-irq
  ." Waiting for MTIME IRQ..." cr begin timer-irq-received @ until ;

dint
0 mie!
' mtime-irq-handle irq-timer !
T{ mie -> 0 }T
T{ eint? -> 0 }T

-1 s>d mtimecmp64! \ Disable timer
1 irq-id-timer lshift mie! eint

T{ mie -> $80 }T
T{ eint? -> <TRUE> }T

50000000 6 * set-raw-time-cmp
wait-for-timer-irq
dint
T{ eint? -> <FALSE> }T
T{ saved-mip @ -> $80 }T
T{ saved-mcause @ -> $80000007 }T

\ ------------------------------------------------------------------------------
TESTING STRUCTS

\ Reverting to original begin-structure defintion for testing purposes.
\ rttc-struct has this redefined.
: begin-structure
  create here
    0 4 allot does> @
;

begin-structure tstruct
  cfield: bytefield1
  cfield: bytefield2
  cfield: bytefield3
  hfield: hfield1
  hfield: hfield2
  hfield: hfield3
  field:  cellfield
  2field: doublefield
  cfield: bytefield4
  10 +field: plusfield
  cfield: bytefield5
end-structure

create tstructinst tstruct allot

T{ tstructinst bytefield1 tstructinst - -> 0 }T
T{ tstructinst bytefield2 tstructinst - -> 1 }T
T{ tstructinst bytefield3 tstructinst - -> 2 }T
T{ tstructinst hfield1 tstructinst - -> 4 }T
T{ tstructinst hfield2 tstructinst - -> 6 }T
T{ tstructinst hfield3 tstructinst - -> 8 }T
T{ tstructinst cellfield tstructinst - -> 12 }T
T{ tstructinst doublefield tstructinst - -> 16 }T
T{ tstructinst bytefield4 tstructinst - -> 24 }T
T{ tstructinst plusfield tstructinst - -> 25 }T
T{ tstructinst bytefield5 tstructinst - -> 35 }T
T{ tstruct -> 36 }T

\ ------------------------------------------------------------------------
TESTING EXCEPTIONS

: x-test-exception-1 ." Test exception 1." cr ;
: x-test-exception-2 ." Test exception 2." cr ;

: throws-exception-2
  true averts x-test-exception-1
  true triggers x-test-exception-2

  S" Exception-2 not thrown" ERROR
;

: throws-exception-1
  false triggers x-test-exception-2
  false averts x-test-exception-1

  S" Exception-1 not thrown" ERROR
;

: no-throw
  cr ." Not throwing exception" cr
  \ Just return something to indicate we got here.
  decimal #2785
;

: try-throw-exception-1
  ['] throws-exception-1 try
;

: try-throw-exception-2
  ['] throws-exception-2 try
;

: try-no-throw
  ['] no-throw try
;

: throw-1-suppress-2
  ['] throws-exception-1 try suppress x-test-exception-2
;

: throw-2-suppress-2
  ['] throws-exception-2 try suppress x-test-exception-2
;

.s

T{ try-throw-exception-1 -> ' x-test-exception-1 }T
T{ try-throw-exception-2 -> ' x-test-exception-2 }T
T{ try-throw-exception-2 -> ' x-test-exception-2 }T
T{ try-no-throw -> #2785 0 }T
T{ throw-1-suppress-2 -> ' x-test-exception-1 }T
T{ throw-2-suppress-2 -> 0 }T

T{ ' throws-exception-1 try -> ' x-test-exception-1 }T
T{ ' throws-exception-2 try -> ' x-test-exception-2 }T
T{ ' no-throw try -> #2785 0  }T
T{ ' throws-exception-1 try suppress x-test-exception-2 -> ' x-test-exception-1 }T
T{ ' throws-exception-2 try suppress x-test-exception-2 -> 0 }T

\ ------------------------------------------------------------------------------
TESTING LAMBDA

: test-lambda [: + ;] ;

T{ test-lambda 23 24 rot execute -> 47  }T
T{ [: + ;] 23 24 rot execute -> 47  }T

\ ------------------------------------------------------------------------
TESTING HEAP

8 256 heap-size constant test-heap-size
T{ test-heap-size 8 256 * 2dup > -rot 2 * < -> <TRUE> <TRUE> }T ( Between requested size and twice requested size )
create test-heap test-heap-size allot
here constant test-heap-end
8 256 test-heap init-heap

test-heap-size 128 / 2+ constant max-allocations
max-allocations array allocations[]
0 1 nvariable num-allocations

\ Compiling a function so we can use loops.
\ ( blocksize -- )
: test-heap-alloc
  \ Allocate blocks until exhausted.
  max-allocations 0 do
    dup ( blocksize blocksize )
    [: test-heap allocate ;] try ( blocksize addr exception-code )
    0= if ( blocksize addr )
      i allocations[] ! ( blocksize addr )
    else ( blocksize )
      drop
      0 i allocations[] !
      ." test-heap exhausted. OK." cr
      leave
    then
    i 1+ num-allocations ! ( blocksize )
  loop
  drop
;

: test-heap-free-all
  num-allocations @ 0 do
    i allocations[] @ test-heap free
  loop
  0 num-allocations !
;

.( Allocate check )

512 test-heap-alloc
T{ num-allocations @ 0> -> <TRUE> }T
T{ num-allocations @ max-allocations < -> <TRUE> }T

.( Address range check )

: test-heap-addr-check
  num-allocations @ 0 do
    \ within heap address range
    i allocations[] @ test-heap <= if
      S" Allocation out of range 1, idx: " i . ERROR
      leave
    then

    i allocations[] @ test-heap-end >= if
      S" Allocation out of range 2, idx: " i . ERROR
      leave
    then

    \ At least 512 apart
    i 0> if
      i allocations[] @ i 1- allocations[] @ - 512 < if
        S" Allocation spacing error, idx: " i . ERROR
        leave
      then
    then
  loop
;

test-heap-addr-check

.( Free-realloc check )

num-allocations @ 1 nvariable saved-num-allocations

test-heap-free-all
\ Reallocate all again, using small blocks
128 test-heap-alloc

T{ num-allocations @ saved-num-allocations @ >= -> <TRUE> }T
T{ num-allocations @ 128 * test-heap-size <= -> <TRUE> }T

test-heap-free-all
\ Reallocate all again, using again the 512 sized blocks.
512 test-heap-alloc
T{ num-allocations @ saved-num-allocations @ = -> <TRUE> }T

.( Resize check )

: test-heap-resize-alloc-0
  0 allocations[] @ test-heap resize
;

\ Attempt to resize allocation 0 to 1K. This should fail.
T{ 1024 ' test-heap-resize-alloc-0 try ' x-allocate-failed = nip -> <TRUE> }T

\ Free allocation 1 then retry the resize...
1 allocations[] @ test-heap free
\ Now it should work, without changing the address.
T{ 1024 ' test-heap-resize-alloc-0 try swap 0 allocations[] @ = -> 0 <TRUE> }T
\ Free the resized block so we have a 1K space to allocate again.
0 allocations[] @ test-heap free

\ Allocate 2 small blocks
256 test-heap allocate 0 allocations[] !
256 test-heap allocate 1 allocations[] !
\ Now resizing the first block to 300 should work, but with a new address.
T{ 300 ' test-heap-resize-alloc-0 try swap 0 allocations[] @ <> -> 0 <TRUE> }T

\ ------------------------------------------------------------------------
TESTING pool

16 array test-pool-allocations[]

create test-pool pool-size allot
8 test-pool init-pool

create test-pool-memory 32 allot
test-pool-memory 32 test-pool add-pool

: test-pool-alloc-all
  test-pool allocate-pool 0 test-pool-allocations[] !
  test-pool allocate-pool 1 test-pool-allocations[] !
  test-pool allocate-pool 2 test-pool-allocations[] !
  test-pool allocate-pool 3 test-pool-allocations[] !
;

T{ test-pool pool-block-size -> 8 }T
T{ test-pool pool-free-count -> 4 }T

T{ ' test-pool-alloc-all try -> 0 }T
T{ 0 test-pool-allocations[] @ test-pool-memory 0 + = -> <TRUE> }T
T{ 1 test-pool-allocations[] @ test-pool-memory 8 + = -> <TRUE> }T
T{ 2 test-pool-allocations[] @ test-pool-memory 16 + = -> <TRUE> }T
T{ 3 test-pool-allocations[] @ test-pool-memory 24 + = -> <TRUE> }T

T{ test-pool pool-free-count -> 0 }T
T{ test-pool pool-total-count -> 4 }T

T{ test-pool ' allocate-pool try nip ' x-pool-allocate-failed = -> <TRUE> }T


0 test-pool-allocations[] @ test-pool free-pool
1 test-pool-allocations[] @ test-pool free-pool
2 test-pool-allocations[] @ test-pool free-pool
3 test-pool-allocations[] @ test-pool free-pool

T{ test-pool pool-free-count -> 4 }T

T{ ' test-pool-alloc-all try -> 0 }T

create test-pool-memory-2 32 allot
test-pool-memory 32 test-pool add-pool

T{ test-pool pool-free-count -> 4 }T

\ ------------------------------------------------------------------------
TESTING temp allocator

temp-space temp-mark> = ?assert

variable saved-mark
temp-mark> saved-mark !

256 [: saved-mark @ = ?assert ;] with-temp-allot
temp-mark> saved-mark @ = ?assert

temp-mark>
256 temp-allot ( mark )
dup temp-mark> swap - 256 = ?assert ( mark )
>temp-mark ( )
temp-mark> saved-mark @ = ?assert

3000 temp-allot
[: 3000 temp-allot ;] try ' x-temp-allot-failed = ?assert

temp-allot-reset
temp-mark> saved-mark @ = ?assert

\ ------------------------------------------------------------------------
TESTING /STRING

: s1 s" /string test" ;

T{ s1  5 /STRING -> s1 SWAP 5 + SWAP 5 - }T
T{ s1 10 /STRING -4 /STRING -> s1 6 /STRING }T
T{ s1  0 /STRING -> s1 }T

\ ------------------------------------------------------------------------
TESTING >NUMBER

hex

CREATE GN-BUF 0 C,
: GN-STRING GN-BUF 1 ;
: GN-CONSUMED GN-BUF CHAR+ 0 ;
: GN' [CHAR] ' WORD CHAR+ C@ GN-BUF C! GN-STRING ;
T{ 0 0 GN' 0' >NUMBER ->         0 0 GN-CONSUMED }T
T{ 0 0 GN' 1' >NUMBER ->         1 0 GN-CONSUMED }T
T{ 1 0 GN' 1' >NUMBER -> BASE @ 1+ 0 GN-CONSUMED }T
\ FOLLOWING SHOULD FAIL TO CONVERT
T{ 0 0 GN' -' >NUMBER ->         0 0 GN-STRING   }T
T{ 0 0 GN' +' >NUMBER ->         0 0 GN-STRING   }T
T{ 0 0 GN' .' >NUMBER ->         0 0 GN-STRING   }T

: >NUMBER-BASED
   BASE @ >R BASE ! >NUMBER R> BASE ! ;

T{ 0 0 GN' 2'       10 >NUMBER-BASED ->  2 0 GN-CONSUMED }T
T{ 0 0 GN' 2'        2 >NUMBER-BASED ->  0 0 GN-STRING   }T
T{ 0 0 GN' F'       10 >NUMBER-BASED ->  F 0 GN-CONSUMED }T
T{ 0 0 GN' G'       10 >NUMBER-BASED ->  0 0 GN-STRING   }T
\ T{ 0 0 GN' G' MAX-BASE >NUMBER-BASED -> 10 0 GN-CONSUMED }T
\ T{ 0 0 GN' Z' MAX-BASE >NUMBER-BASED -> 23 0 GN-CONSUMED }T

: GN1 ( UD BASE -- UD' LEN )
   \ UD SHOULD EQUAL UD' AND LEN SHOULD BE ZERO.
   BASE @ >R BASE !
   <# #S #>
   0 0 2SWAP >NUMBER SWAP DROP    \ RETURN LENGTH ONLY
   R> BASE ! ;

T{        0   0        2 GN1 ->        0   0 0 }T
T{ MAX-UINT   0        2 GN1 -> MAX-UINT   0 0 }T
T{ MAX-UINT DUP        2 GN1 -> MAX-UINT DUP 0 }T
\ T{        0   0 MAX-BASE GN1 ->        0   0 0 }T
\ T{ MAX-UINT   0 MAX-BASE GN1 -> MAX-UINT   0 0 }T
\ T{ MAX-UINT DUP MAX-BASE GN1 -> MAX-UINT DUP 0 }T

\ ------------------------------------------------------------------------
TESTING INTERPRETED STRINGS (istr.fs)

s" 123"
T{ evaluate -> 123 }T
s" 456"
T{ evaluate -> 456 }T

: istr-test s" 789" ;
istr-test
T{ evaluate -> 789 }T

T{ istr-dump -> }T

( ptr -- idx )
: pool-ptr>idx
  str-pool-mem - str-pool-entry /
;

( -- addr )
: find-allocated-pool-ptr
  str-pool-mem ( pool-ptr )
  max-strings 0 do
    dup istr-allocated? if ( pool-ptr )
      unloop
      exit
    then
    str-pool-entry +
  loop
  false ?assert
;

variable pool-ptr

find-allocated-pool-ptr pool-ptr !

T{ pool-ptr @ istr-allocated? -> <TRUE> }T
T{ pool-ptr @ str-pool-entry 1 * + istr-allocated? -> <TRUE> }T
pool-ptr @ pool-ptr>idx 1+ istr-free
T{ pool-ptr @ istr-allocated? -> <TRUE> }T
T{ pool-ptr @ str-pool-entry 1 * + istr-allocated? -> <FALSE> }T
pool-ptr @ pool-ptr>idx istr-free
T{ pool-ptr @ istr-allocated? -> <FALSE> }T
T{ pool-ptr @ str-pool-entry 1 * + istr-allocated? -> <FALSE> }T

\ ------------------------------------------------------------------------
TESTING SPRINTF

hex

0 INVERT 1 RSHIFT           CONSTANT MID-UINT
0 INVERT 1 RSHIFT INVERT    CONSTANT MID-UINT+1

1024 buffer: pad

\ empty string
T{ s" " pad sprintf s" " compare -> <TRUE> }T

\ hai
T{ s" hai" pad sprintf s" hai" compare -> <TRUE> }T

\ test %c
T{ 'r' 'a' 'h' 'c' s" %c%c%c%c" pad sprintf s" char" compare -> <TRUE> }T

\ test %%
T{ s" %%" pad sprintf s" %" compare -> <TRUE> }T

max-uint ffffffffffffffff = constant 64-bit

\ test %n
T{ 0 s" %n" pad sprintf s" 0" compare -> <TRUE> }T
T{ max-uint s" %n" pad sprintf s" -1" compare -> <TRUE> }T
\ test %u
T{ 0 s" %u" pad sprintf s" 0" compare -> <TRUE> }T
\ test %dn
T{ 0 0 s" %dn" pad sprintf s" 0" compare -> <TRUE> }T
T{ max-uint max-uint s" %dn" pad sprintf s" -1" compare -> <TRUE> }T
\ test %du
T{ 0 0 s" %du" pad sprintf s" 0" compare -> <TRUE> }T
\ test %s
T{ s" bar" s" foo" s" %s%s" pad sprintf s" foobar" compare -> <TRUE> }T

\ right justify
T{ 0 s" %2n" pad sprintf s"  0" compare -> <TRUE> }T
T{ 'a' s" %2c" pad sprintf s"  a" compare -> <TRUE> }T
T{ s" %2%" pad sprintf s"  %" compare -> <TRUE> }T
T{ s" bar" s" %6s" pad sprintf s"    bar" compare -> <TRUE> }T
T{ s" foobar" s" %3s" pad sprintf s" foobar" compare -> <TRUE> }T
T{ 1 s" %02n" pad sprintf s" 01" compare -> <TRUE> }T
T{ 'a' s" %02c" pad sprintf s" 0a" compare -> <TRUE> }T
T{ s" %02%" pad sprintf s" 0%" compare -> <TRUE> }T
T{ s" bar" s" %06s" pad sprintf s" 000bar" compare -> <TRUE> }T
T{ s" foobar" s" %03s" pad sprintf s" foobar" compare -> <TRUE> }T

\ left justify
T{ 0 s" %-2n" pad sprintf s" 0 " compare -> <TRUE> }T
T{ 'a' s" %-2c" pad sprintf s" a " compare -> <TRUE> }T
T{ s" %-2%" pad sprintf s" % " compare -> <TRUE> }T
T{ s" bar" s" %-6s" pad sprintf s" bar   " compare -> <TRUE> }T
T{ s" foobar" s" %-3s" pad sprintf s" foobar" compare -> <TRUE> }T
T{ 1 s" %-02n" pad sprintf s" 1 " compare -> <TRUE> }T
T{ 'a' s" %-02c" pad sprintf s" a " compare -> <TRUE> }T
T{ s" %-02%" pad sprintf s" % " compare -> <TRUE> }T
T{ s" bar" s" %-06s" pad sprintf s" bar   " compare -> <TRUE> }T
T{ s" foobar" s" %-03s" pad sprintf s" foobar" compare -> <TRUE> }T

\ ------------------------------------------------------------------------
TESTING C STRINGS

#256 buffer: test-buf
test-buf s" Hello" cstr ( addr )
test-buf s0len ( len )
T{ 5 = -> <TRUE> }T

T{ test-buf s0len -> 5 }T

test-buf s0>s ( addr len )
T{ s" Hello" compare -> <true> }T

: cstr-test
  s0" Hello"
;

T{ cstr-test s0>s s" Hello" compare -> <true> }T

#256 buffer: test-buf2
test-buf2 cstr" Hello"
test-buf2 s0len ( len )
T{ 5 = -> <TRUE> }T

test-buf2 s0>s ( addr len )
T{ s" Hello" compare -> <true> }T

\ Negative testing

[: test-buf2 0 256 cstr ;] try ' x-string-too-long = ?assert

\ ------------------------------------------------------------------------
TESTING FILESYSTEM

#256 buffer: fs-buf

\ Basics:
T{ AM_RDO -> $1 }T
T{ AM_HID -> $2 }T
T{ AM_SYS -> $4 }T
T{ AM_DIR -> $10 }T
T{ AM_ARC -> $20 }T

\ Check AM_* values

\ Check FA mode values
T{ FA_READ -> $1 }T
T{ FA_WRITE -> $2 }T
T{ FA_OPEN_EXISTING -> $0 }T
T{ FA_CREATE_NEW -> $4 }T
T{ FA_CREATE_ALWAYS -> $8 }T
T{ FA_OPEN_ALWAYS -> $10 }T
T{ FA_OPEN_APPEND -> $30 }T

\ Check FR IOR values
T{ FR_OK -> $0 }T
T{ FR_DISK_ERR -> $1 }T
T{ FR_INT_ERR -> $2 }T
T{ FR_NOT_READY -> $3 }T
T{ FR_NO_FILE -> $4 }T
T{ FR_NO_PATH -> $5 }T
T{ FR_INVALID_NAME -> $6 }T
T{ FR_DENIED -> $7 }T
T{ FR_EXIST -> $8 }T
T{ FR_INVALID_OBJECT -> $9 }T
T{ FR_WRITE_PROTECTED -> $A }T
T{ FR_INVALID_DRIVE -> $B }T
T{ FR_NOT_ENABLED -> $C }T
T{ FR_NO_FILESYSTEM -> $D }T
T{ FR_MKFS_ABORTED -> $E }T
T{ FR_TIMEOUT -> $F }T
T{ FR_LOCKED -> $10 }T
T{ FR_NOT_ENOUGH_CORE -> $11 }T
T{ FR_TOO_MANY_OPEN_FILES -> $12 }T
T{ FR_INVALID_PARAMETER -> $13 }T

\ Check ior>exception mapping
T{ FR_DISK_ERR ior>exception -> ' x-fr-disk-err }T
T{ FR_INT_ERR ior>exception -> ' x-fr-int-err }T
T{ FR_NOT_READY ior>exception -> ' x-fr-not-ready }T
T{ FR_NO_FILE ior>exception -> ' x-fr-no-file }T
T{ FR_NO_PATH ior>exception -> ' x-fr-no-path }T
T{ FR_INVALID_NAME ior>exception -> ' x-fr-invalid-name }T
T{ FR_DENIED ior>exception -> ' x-fr-denied }T
T{ FR_EXIST ior>exception -> ' x-fr-exist }T
T{ FR_INVALID_OBJECT ior>exception -> ' x-fr-invalid-object }T
T{ FR_WRITE_PROTECTED ior>exception -> ' x-fr-write-protected }T
T{ FR_INVALID_DRIVE ior>exception -> ' x-fr-invalid-drive }T
T{ FR_NOT_ENABLED ior>exception -> ' x-fr-not-enabled }T
T{ FR_NO_FILESYSTEM ior>exception -> ' x-fr-no-filesystem }T
T{ FR_MKFS_ABORTED ior>exception -> ' x-fr-mkfs-aborted }T
T{ FR_TIMEOUT ior>exception -> ' x-fr-timeout }T
T{ FR_LOCKED ior>exception -> ' x-fr-locked }T
T{ FR_NOT_ENOUGH_CORE ior>exception -> ' x-fr-not-enough-core }T
T{ FR_TOO_MANY_OPEN_FILES ior>exception -> ' x-fr-too-many-open-files }T
T{ FR_INVALID_PARAMETER ior>exception -> ' x-fr-invalid-parameter }T

\ Check f_open, f_close, f_read, f_write
[: s" fs_test.txt" FA_CREATE_ALWAYS FA_WRITE or f_open ;] try ?except_error ( fil )
dup [: s" Hello World!" f_write ;] try ?except_error ( fil nbw )
\ 12 bytes written
#12 = ?assert ( fil )
dup [: f_sync ;] try ?except_error ( fil )
[: f_close ;] try ?except_error ( )

[: s" fs_test.txt" FA_OPEN_EXISTING FA_READ or f_open ;] try ?except_error ( fil )
dup [: fs-buf #256 f_read ;] try ?except_error ( fil numbytes )
dup #12 = ?assert ( fil numbytes )
fs-buf swap ( fil fs-buf len )
s" Hello World!" compare ?assert
[: f_close ;] try ?except_error ( )

\ Check f_lseek, f_tell, f_eof and f_size
[: s" fs_test.txt" FA_OPEN_EXISTING FA_READ or f_open ;] try ?except_error ( fil )
dup [: f_eof ;] try ?except_error 0= ?assert ( fil )
dup [: f_size ;] try ?except_error #12 = ?assert ( fil )
dup [: 6 f_lseek ;] try ?except_error ( fil )
dup [: f_eof ;] try ?except_error 0= ?assert ( fil )
dup [: f_tell ;] try ?except_error ( fil pos )
6 = ?assert ( fil )
dup [: fs-buf #256 f_read ;] try ?except_error ( fil numbytes )
dup 6 = ?assert ( fil numbytes )
fs-buf swap ( fil fs-buf len )
s" World!" compare ?assert
dup [: f_eof ;] try ?except_error ?assert ( fil )
[: f_close ;] try ?except_error ( )

\ Check truncate
[: s" fs_test.txt" FA_OPEN_EXISTING FA_READ FA_WRITE or or f_open ;] try ?except_error ( fil )
dup [: 5 f_lseek ;] try ?except_error ( fil )
dup [: f_truncate ;] try ?except_error ( fil )
dup [: 0 f_lseek ;] try ?except_error ( fil )
dup [: fs-buf #256 f_read ;] try ?except_error ( fil numbytes )
dup 5 = ?assert ( fil numbytes )
fs-buf swap ( fil fs-buf len )
s" Hello" compare ?assert
[: f_close ;] try ?except_error ( )

\ Check f_putc
[: s" fs_test.txt" FA_OPEN_EXISTING FA_WRITE or f_open ;] try ?except_error ( fil )
dup [: f_truncate ;] try ?except_error ( fil )
dup [: $42 f_putc ;] try ?except_error ( fil )
[: f_close ;] try ?except_error ( )
[: s" fs_test.txt" FA_OPEN_EXISTING FA_READ or f_open ;] try ?except_error ( fil )
dup [: fs-buf #256 f_read ;] try ?except_error ( fil numbytes )
1 = ?assert ( fil )
fs-buf c@ $42 = ?assert ( fil )
[: f_close ;] try ?except_error ( )

\ Check f_gets
[: s" fs_test.txt" FA_OPEN_EXISTING FA_WRITE or f_open ;] try ?except_error ( fil )
dup [: f_truncate ;] try ?except_error ( fil )
dup [: esc-s" \'Hello World\',\nForth shouted happily." f_write ;] try ?except_error ( fil nbw )
\ 37 bytes written
#37 = ?assert ( fil )
[: f_close ;] try ?except_error ( )
[: s" fs_test.txt" FA_OPEN_EXISTING FA_READ or f_open ;] try ?except_error ( fil )
dup [: fs-buf #256 f_gets ;] try ?except_error ( fil addr len )
dup #15 = ?assert ( fil addr len )
esc-s" \'Hello World\',\n" compare ?assert ( fil )
dup [: fs-buf #256 f_gets ;] try ?except_error ( fil addr len )
2drop
dup [: fs-buf #256 f_gets ;] try ?except_error ( fil addr len )
dup 0= ?assert ( fil addr len )
2drop
[: f_close ;] try ?except_error ( )

\ Negative testing:

\ Check too many open files
\ and check f_open exception

MAX_NUM_OPEN_FILES 1+ array fils[]

0 fils[] MAX_NUM_OPEN_FILES 1+ cells 0 fill

[:
  MAX_NUM_OPEN_FILES 1+ 0 do
    [: i s" fs_tst%n.txt" pad sprintf f_unlink ;] try drop
  loop
;] execute

[:
  MAX_NUM_OPEN_FILES 1+ 0 do
    i s" fs_tst%n.txt" pad sprintf FA_CREATE_ALWAYS FA_WRITE or f_open
    i fils[] !
  loop
;] try ' x-pool-allocate-failed = ?assert

[:
  MAX_NUM_OPEN_FILES 0 do
    i fils[] @ ?dup if
      f_close
    then
  loop
;] try ?except_error

\ Check f_close exception
[: 1000 f_close ;] try 0<> ?assert

\ Check f_read exception
[: 1000 fs-buf 1 f_read ;] try 0<> ?assert

\ Check f_write exception
[: 1000 fs-buf 1 f_write ;] try 0<> ?assert

\ Check f_lseek exception
[: 1000 0 f_lseek ;] try 0<> ?assert

\ Check truncate exception
[: 1000 f_truncate ;] try 0<> ?assert

\ Check f_sync exception.
[: 1000 f_sync ;] try 0<> ?assert

\ Check f_gets exception.
[: 1000 fs-buf 10 f_gets ;] try 0<> ?assert

\ Check f_putc exception.
[: 1000 0 f_putc ;] try 0<> ?assert

\ Make directory, cd into it, make a files and a subdir, list the dir, check the entries' attributes,
\ close the directory, remove the files, remove the directory.

\ Preparation
[: s" test_dir" f_chdir ;] try drop \ cd into test_dir if it exists
[: s" test_subdir" f_unlink ;] try drop \ remove test_subdir if it already exists.
[: s" fs_test.txt" f_unlink ;] try drop \ remove fs_test.txt if it already exists.
[: s" fs_test_renamed.txt" 0 AM_RDO f_chmod ;] try drop
[: s" fs_test_renamed.txt" f_unlink ;] try drop \ remove fs_test_renamed.txt if it already exists.
[:
  MAX_NUM_OPEN_DIRS 1+ 0 do
    [: i s" dir_tst%n" pad sprintf f_unlink ;] try drop ( )
  loop
;] execute
[: s" .." f_chdir ;] try drop
[: s" test_dir" f_unlink ;] try drop \ remove test_dir if it already exists.

[: s" test_dir" f_mkdir ;] try ?except_error
[: s" test_dir" f_stat ;] try ?except_error
filinfo.fname s" test_dir" compare ?assert
filinfo.fattrib AM_DIR and 0> ?assert
[: s" test_dir" f_chdir ;] try ?except_error
[: f_getcwd ;] try ?except_error s" ram:/test_dir" compare ?assert

[: s" test_subdir" f_mkdir ;] try ?except_error \ create a subdir

[: s" fs_test.txt" FA_CREATE_ALWAYS FA_WRITE or f_open ;] try ?except_error ( fil ) \ create a file
dup [: s" Hello World!" f_write ;] try ?except_error ( fil nbw )
\ 12 bytes written
#12 = ?assert ( fil )
dup [: f_sync ;] try ?except_error ( fil )
[: f_close ;] try ?except_error ( )

[: s" .." f_chdir ;] try ?except_error
[: s" test_dir" f_opendir ;] try ?except_error ( dir )

dup [: f_readdir ;] try ?except_error
filinfo.fname s" test_subdir" compare ?assert
filinfo.fattrib AM_DIR and 0> ?assert

dup [: f_readdir ;] try ?except_error
filinfo.fname s" fs_test.txt" compare ?assert
filinfo.fsize #12 = ?assert

dup [: f_readdir ;] try ?except_error
filinfo.fname s" " compare ?assert

[: f_closedir ;] try ?except_error

\ cd into the test_dir and rename the file
[: s" test_dir" f_chdir ;] try ?except_error
[: s" fs_test.txt" s" fs_test_renamed.txt" f_rename ;] try ?except_error
[: s" fs_test_renamed.txt" f_stat ;] try ?except_error

\ do an ls *.txt on the current dir
[: s" ." s" *.txt" f_findfirst ;] try ?except_error
filinfo.fname s" fs_test_renamed.txt" compare ?assert
dup [: f_findnext ;] try ?except_error
filinfo.fname s" " compare ?assert
[: f_closedir ;] try ?except_error

\ Change the file's timestamp and make it read-only
#11 #02 #2033 filinfo.setfdate
#10 #20 #30 filinfo.setftime
[: s" fs_test_renamed.txt" f_utime ;] try ?except_error
[: s" fs_test_renamed.txt" AM_RDO AM_RDO f_chmod ;] try ?except_error
[: s" fs_test_renamed.txt" f_stat ;] try ?except_error
filinfo.fattrib AM_RDO and 0> ?assert
T{ filinfo.getfdate -> #11 #02 #2033 }T
T{ filinfo.getftime -> #10 #20 #30 }T

\ Total should be larger than free
[: s" ram:" f_getfree ;] try ?except_error > ?assert

\ dirname and basename
s" 123/abc/def" dirname s" 123/abc/" compare ?assert
s" 123/abc/def" basename s" def" compare ?assert
s" abc" dirname s" ./" compare ?assert
s" abc" basename s" abc" compare ?assert
s" " dirname s" ./" compare ?assert
s" " basename s" " compare ?assert
s" /" dirname s" /" compare ?assert
s" /" basename s" " compare ?assert
s" .." dirname s" ../" compare ?assert
s" .." basename s" " compare ?assert
s" ." dirname s" ./" compare ?assert
s" ." basename s" " compare ?assert

256 buffer: pathbuf
s" ./" s" abc" pathbuf pathname s" ./abc" compare ?assert
s" /" s" abc" pathbuf pathname s" /abc" compare ?assert
s" abc/" s" def" pathbuf pathname s" abc/def" compare ?assert
s" abc" s" def" pathbuf pathname s" abc/def" compare ?assert

\ Negative testing

\ Check too many open dirs

MAX_NUM_OPEN_DIRS 1+ array dirs[]

[:
  MAX_NUM_OPEN_DIRS 1+ 0 do
    i s" dir_tst%n" pad sprintf ( addr len )
    2dup f_mkdir
    f_opendir ( dir )
    i dirs[] !
  loop
;] try ' x-pool-allocate-failed = ?assert

[:
  MAX_NUM_OPEN_DIRS 0 do
    i dirs[] @ f_closedir
  loop
;] try ?except_error

[: s" non-existing-dir" f_opendir ;] try 0> ?assert
[: 1000 f_closedir ;] try 0> ?assert
[: 1000 f_readdir ;] try 0> ?assert
[: s" non-existing-dir" s" *.*" f_findfirst ;] try 0> ?assert
[: 1000 f_findnext ;] try 0> ?assert
[: s" non-existing-dir" f_stat ;] try 0> ?assert
[: s" non-existing-dir" f_unlink ;] try 0> ?assert
[: s" non-existing-dir" s" doesntmatter" f_rename ;] try 0> ?assert
[: s" non-existing-dir" 0 0 f_chmod ;] try 0> ?assert
[: s" non-existing-dir" f_utime ;] try 0> ?assert

[: s" .." f_chdir ;] try ?except_error
[: s" test_dir" f_mkdir ;] try 0> ?assert

\ ------------------------------------------------------------------------
TESTING FS REDIRECTION
[: hook-emit @ hook-emit? @ ;] >null ?assert ' drop = ?assert
hook-emit @ ' serial-emit = ?assert
hook-emit? @ ' serial-emit? = ?assert

[: ." fs-redirection test" cr ;] &>file redirout.txt

[: s" redirout.txt" FA_OPEN_EXISTING FA_READ or f_open ;] try ?except_error ( fil )
dup [: fs-buf #256 f_gets ;] try ?except_error ( fil addr len )
dup #20 = ?assert ( fil addr len )
esc-s" fs-redirection test\n" compare ?assert ( fil )
dup [: fs-buf #256 f_gets ;] try ?except_error ( fil addr len )
dup 0= ?assert ( fil addr len )
2drop
[: f_close ;] try ?except_error ( )

[: ." appending..." cr ;] &>>file redirout.txt

[: s" redirout.txt" FA_OPEN_EXISTING FA_READ or f_open ;] try ?except_error ( fil )
dup [: fs-buf #256 f_gets ;] try ?except_error ( fil addr len )
dup #20 = ?assert ( fil addr len )
esc-s" fs-redirection test\n" compare ?assert ( fil )
dup [: fs-buf #256 f_gets ;] try ?except_error ( fil addr len )
dup #13 = ?assert ( fil addr len )
esc-s" appending...\n" compare ?assert ( fil )
[: f_close ;] try ?except_error ( )

\ ------------------------------------------------------------------------
TESTING SHELL

\ ls, cd and pwd test
[: rm ;] try tst_dir/* drop
[: rm ;] try tst_dir drop
mkdir tst_dir
[: ." ls tst_dir" cr ;] >file tst_dir/ls.log
[: ls ;] >>file tst_dir/ls.log tst_dir
[: ." cd tst_dir " cr ;] >>file tst_dir/ls.log
cd tst_dir
[: ." pwd" cr ;] >>file ls.log
[: pwd ;] >>file ls.log
[: ." Creating some files... " cr ;] >>file ls.log
[: ." a file" ;] >file file0.tst
cp file0.tst file1.tst
cp file1.tst pile.tst
[: ." ls ./*" cr ;] >>file ls.log
[: ls ;] >>file ls.log ./*
[: ." ls file*" cr ;] >>file ls.log
[: ls ;] >>file ls.log file*
[: ." cd .." cr ;] >>file ls.log
cd ..
[: ." pwd" cr ;] >>file tst_dir/ls.log
[: pwd ;] >>file tst_dir/ls.log
s" tst_dir/ls.log" s" test/ls.log" f_cmp ?assert

\ chdrv test
[: ." chdrv sd0:" cr ;] >file ram:/tst_dir/chdrv.log
chdrv sd0:
[: ." pwd" cr ;] >>file ram:/tst_dir/chdrv.log
[: pwd ;] >>file ram:/tst_dir/chdrv.log
[: ." chdrv ram:" cr ;] >>file ram:/tst_dir/chdrv.log
chdrv ram:
[: ." pwd" cr ;] >>file ram:/tst_dir/chdrv.log
[: pwd ;] >>file ram:/tst_dir/chdrv.log
s" tst_dir/chdrv.log" s" test/chdrv.log" f_cmp ?assert
[: ." umount sd0:" cr ;] >file ram:/tst_dir/mount.log
[: umount ;] >>file ram:/tst_dir/mount.log sd0:
[: ." chdrv sd0:" cr ;] >>file ram:/tst_dir/mount.log
[: chdrv ;] >>file ram:/tst_dir/mount.log sd0:
[: ." pwd to trigger exception" cr ;] >>file ram:/tst_dir/mount.log
[: pwd ;] try 0> ?assert
[: ." mount sd0:" cr ;] >>file ram:/tst_dir/mount.log
[: mount ;] >>file ram:/tst_dir/mount.log sd0:
[: ." pwd success" cr ;] >>file ram:/tst_dir/mount.log
[: pwd ;] >>file ram:/tst_dir/mount.log
[: ." chdrv ram:" cr ;] >>file ram:/tst_dir/mount.log
[: chdrv ;] >>file ram:/tst_dir/mount.log ram:
[: pwd ;] >>file ram:/tst_dir/mount.log
[: ." chdrv ram:" cr ;] >>file ram:/tst_dir/mount.log

s" tst_dir/mount.log" s" test/mount.log" f_cmp ?assert

\ df test
: dfcheck
  [: s" ram:/tst_dir/df.log" FA_OPEN_EXISTING FA_READ or f_open ;] try ?except_error ( fil )
  dup [: fs-buf #256 f_gets ;] try ?except_error ( fil addr len )
  2drop ( fil )
  dup [: fs-buf #256 f_gets ;] try ?except_error ( fil addr len )
  2dup type ( fil addr len )
  source 2>r ( fil addr len )
  setsource ( fil )
  >in dup @ >r 0 swap ! ( fil )
  token s" Free:" compare ?assert
  token number 1 = ?assert drop
  token s" KB" compare ?assert
  token s" Total:" compare ?assert
  token number 1 = ?assert drop
  r> >in ! ( fil )
  2r> setsource ( fil )
  f_close ( )
;
[: df ;] >file ram:/tst_dir/df.log ram:
dfcheck

\ rm and mkdir test
cd tst_dir
[: ." mkdir torm" cr ;] >file ram:/tst_dir/rm.log
[: mkdir ;] >>file ram:/tst_dir/rm.log torm
[: ." mkdir torm/torm0" cr ;] >>file ram:/tst_dir/rm.log
[: mkdir ;] >>file ram:/tst_dir/rm.log torm/torm0
[: ." mkdir torm/torm1" cr ;] >>file ram:/tst_dir/rm.log
[: mkdir ;] >>file ram:/tst_dir/rm.log torm/torm1
[: ." ls ./torm/*" cr ;] >>file ram:/tst_dir/rm.log
[: ls ;] >>file ram:/tst_dir/rm.log ./torm/*
[: ." rm torm/torm*" cr ;] >>file ram:/tst_dir/rm.log
[: rm ;] >>file ram:/tst_dir/rm.log torm/torm*
[: ." ls ./torm/*" cr ;] >>file ram:/tst_dir/rm.log
[: ls ;] >>file ram:/tst_dir/rm.log ./torm/*
[: ." ls ./torm" cr ;] >>file ram:/tst_dir/rm.log
[: ls ;] >>file ram:/tst_dir/rm.log ./torm
[: ." rm torm" cr ;] >>file ram:/tst_dir/rm.log
[: rm ;] >>file ram:/tst_dir/rm.log torm
[: ." ls ./torm" cr ;] >>file ram:/tst_dir/rm.log
[: ls ;] >>file ram:/tst_dir/rm.log ./torm
cd ..

s" tst_dir/rm.log" s" test/rm.log" f_cmp ?assert

\ cat test
[: cat ;] >file ram:/tst_dir/cat.log ram:/tst_dir/rm.log

s" tst_dir/cat.log" s" test/cat.log" f_cmp ?assert

\ fdump test
false paging-enabled !

[: fdump ;] >file ram:/tst_dir/fdump.log ram:/tst_dir/rm.log

s" tst_dir/fdump.log" s" test/fdump.log" f_cmp ?assert

true paging-enabled !

\ cp test
cp ram:/test/cpdir/cpfile0 ram:/tst_dir/cpfile0.cp
s" /test/cpdir/cpfile0" s" ram:/tst_dir/cpfile0.cp" f_cmp ?assert
rm ram:/tst_dir/cpfile0.cp
cp ram:/test/cpdir/* ram:/tst_dir
[: s" /test/cpdir/cpfile0" s" ram:/tst_dir/cpfile0" f_cmp ;] try ?except_error ?assert
[: s" /test/cpdir/cpfile1" s" ram:/tst_dir/cpfile1" f_cmp ;] try ?except_error ?assert
rm ram:/tst_dir/cpfile*

\ mv test
[: ." mv test/cpdir/* tst_dir" cr ;] >file ram:/tst_dir/mv.log
[: mv ;] >>file ram:/tst_dir/mv.log test/cpdir/* tst_dir
[: ." ls tst_dir/cpfile*" cr ;] >>file ram:/tst_dir/mv.log
[: ls ;] >>file ram:/tst_dir/mv.log tst_dir/cpfile*
[: ." ls test/cpdir/*" cr ;] >>file ram:/tst_dir/mv.log
[: ls ;] >>file ram:/tst_dir/mv.log test/cpdir/*
s" tst_dir/mv.log" s" test/mv.log" f_cmp ?assert
mv tst_dir/cpfile* /test/cpdir

\ chmod test
[: ." chmod test/cpdir/*0 +rdo" cr ;] >>file ram:/tst_dir/chmod.log
[: chmod ;] >>file ram:/tst_dir/chmod.log test/cpdir/*0 +rdo
[: ." ls test/cpdir/*" cr ;] >>file ram:/tst_dir/chmod.log
[: ls ;] >>file ram:/tst_dir/chmod.log test/cpdir/*

[: ." chmod test/cpdir/*0 -rdo" cr ;] >>file ram:/tst_dir/chmod.log
[: chmod ;] >>file ram:/tst_dir/chmod.log test/cpdir/*0 -rdo
[: ." ls test/cpdir/*" cr ;] >>file ram:/tst_dir/chmod.log
[: ls ;] >>file ram:/tst_dir/chmod.log test/cpdir/*

[: ." chmod test/cpdir/*0 -arc" cr ;] >>file ram:/tst_dir/chmod.log
[: chmod ;] >>file ram:/tst_dir/chmod.log test/cpdir/*0 -arc
[: ." ls test/cpdir/*" cr ;] >>file ram:/tst_dir/chmod.log
[: ls ;] >>file ram:/tst_dir/chmod.log test/cpdir/*

[: ." chmod test/cpdir/*0 +arc" cr ;] >>file ram:/tst_dir/chmod.log
[: chmod ;] >>file ram:/tst_dir/chmod.log test/cpdir/*0 +arc
[: ." ls test/cpdir/*" cr ;] >>file ram:/tst_dir/chmod.log
[: ls ;] >>file ram:/tst_dir/chmod.log test/cpdir/*

[: ." chmod test/cpdir/*0 +sys" cr ;] >>file ram:/tst_dir/chmod.log
[: chmod ;] >>file ram:/tst_dir/chmod.log test/cpdir/*0 +sys
[: ." ls test/cpdir/*" cr ;] >>file ram:/tst_dir/chmod.log
[: ls ;] >>file ram:/tst_dir/chmod.log test/cpdir/*

[: ." chmod test/cpdir/*0 -sys" cr ;] >>file ram:/tst_dir/chmod.log
[: chmod ;] >>file ram:/tst_dir/chmod.log test/cpdir/*0 -sys
[: ." ls test/cpdir/*" cr ;] >>file ram:/tst_dir/chmod.log
[: ls ;] >>file ram:/tst_dir/chmod.log test/cpdir/*

[: ." chmod test/cpdir/*0 +hid" cr ;] >>file ram:/tst_dir/chmod.log
[: chmod ;] >>file ram:/tst_dir/chmod.log test/cpdir/*0 +hid
[: ." ls test/cpdir/*" cr ;] >>file ram:/tst_dir/chmod.log
[: ls ;] >>file ram:/tst_dir/chmod.log test/cpdir/*

[: ." chmod test/cpdir/*0 -hid" cr ;] >>file ram:/tst_dir/chmod.log
[: chmod ;] >>file ram:/tst_dir/chmod.log test/cpdir/*0 -hid
[: ." ls test/cpdir/*" cr ;] >>file ram:/tst_dir/chmod.log
[: ls ;] >>file ram:/tst_dir/chmod.log test/cpdir/*

[: ." chmod test/cpdir/*0 +bla" cr ;] >>file ram:/tst_dir/chmod.log
[: chmod ;] >>file ram:/tst_dir/chmod.log test/cpdir/*0 +bla
[: ." chmod test/cpdir/*0 bla" cr ;] >>file ram:/tst_dir/chmod.log
[: chmod ;] >>file ram:/tst_dir/chmod.log test/cpdir/*0 bla
[: ." chmod test/cpdir/*0" cr ;] >>file ram:/tst_dir/chmod.log
[: chmod ;] >>file ram:/tst_dir/chmod.log test/cpdir/*0

s" tst_dir/chmod.log" s" test/chmod.log" f_cmp ?assert

\ include test
include /test/testinc.fs
s" testinc" find drop 0> ?assert
s" testincinc" find drop ?assert

\ Negative testing
\ Invalid volume names
[: chdrv ;] try bogus: ?assert
[: mount ;] try bogus: ?assert
[: umount ;] try bogus: ?assert
[: df ;] try bogus: ?assert
[: ls ;] try bogus:/* ?assert
[: include ;] try notexisting.fs 0> ?assert
[: mv ;] try /test/mv.log 0> ?assert
[: mv ;] try /tst_dir/doesntexist /tst_dir/alsnot 0> ?assert
[: s" /tst_dir/alsnot" f_stat ;] try 0> ?assert
[: mv ;] try /tst_dir/* /tst_dir/doesnotexist 0> ?assert
[: s" /tst_dir/doesnotexist" f_stat ;] try 0> ?assert
[: mv ;] try /tst_dir /tst_dir2 0> ?assert
[: s" /tst_dir/tst_dir2" f_stat ;] try 0> ?assert
[: cp ;] try /tst_dir/doesntexist /tst_dir/alsnot 0> ?assert
[: s" /tst_dir/alsnot" f_stat ;] try 0> ?assert
[: cp ;] try /tst_dir/* /tst_dir/doesnotexist 0> ?assert
[: s" /tst_dir/doesnotexist" f_stat ;] try 0> ?assert
[: cp ;] try /tst_dir /tst_dir2 0> ?assert
[: s" /tst_dir/tst_dir2" f_stat ;] try 0> ?assert
[: cat ;] try doesntexist 0> ?assert
[: mkdir ;] try /tst_dir 0> ?assert
[: cd ;] try bogus 0> ?assert

\ ------------------------------------------------------------------------

TESTING ESCAPED STRINGS

[: .esc-s" a\tb\nc\r\\\'" ;] >file ram:/tst_dir/escstr.log
s" tst_dir/escstr.log" s" test/escstr.log" f_cmp ?assert

\ ------------------------------------------------------------------------
TESTING CONDITIONAL COMPILATION

false [if]
create false-if
[else]
create false-else
[then]
s" false-if" find drop 0= ?assert
s" false-else" find drop 0> ?assert

true [if]
create true-if
[else]
create true-else
[then]
s" true-if" find drop 0> ?assert
s" true-else" find drop 0= ?assert

[ifdef] IFDEFFLAG
create false-ifdef
[else]
create false-ifdef-else
[then]
s" false-ifdef" find drop 0= ?assert
s" false-ifdef-else" find drop 0> ?assert

[ifndef] IFDEFFLAG
create ifndef-if
[else]
create ifndef-else
[then]
s" ifndef-if" find drop 0> ?assert
s" ifndef-else" find drop 0= ?assert

create IFDEFFLAG
[ifdef] IFDEFFLAG
create ifdef-if
[else]
create ifdef-else
[then]
s" ifdef-if" find drop 0> ?assert
s" ifdef-else" find drop 0= ?assert

TESTING COMPLETE

\ words
.s

