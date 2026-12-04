\ BoxLambda Forth
\ init.fs executes after fastboot has completed or, in case of slowboot,
\ after evaulating slowboot-includes.fs.

0 mie!
eint
os-timer :: os-timer-start

keyboard :: keyb-start

." Loading keymap... "
ascii import
scancodes import
keyboard import
include /forth/keymap-azerty-be.fs
\ include /forth/keymap-qwerty-us.fs
keyboard unimport
ascii unimport
scancodes unimport
." Done." cr

mouse :: mouse-start

vera import
vera-init

[ifdef] FORTH_CORE_TEST
include /test/test-top-level.fs
[then]

\ a:f's flamingo as a the welcome message.
: Flamingo cr
  ."      _" cr
  ."     ^-)" cr
  ."      (.._          .._" cr
  ."       \`\\        (\`\\        (" cr
  ."        |>         ) |>        |)" cr
  ." ______/|________ (7 |` ______\|/_______a:f" cr
;

: welcome ( -- )
  cr
  Flamingo
  cr
;

Flamingo cr
." Ready." cr

quit_w_cwd

