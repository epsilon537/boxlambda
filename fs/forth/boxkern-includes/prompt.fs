compileto-save
compiletoimem

hook-interpret @ variable prompt-prev-interpret

: interpret-w-except-trace
  prompt-prev-interpret @ try ?dup if ( exc )
   ." ***Uncaught Exception***" cr
   execute
   ." Raised by: " raised-by @ traceinside.
   ." Backtrace: " cr
   traceback-except
   quit
  then
;

' interpret-w-except-trace hook-interpret !

\ A quit loop that prints the cwd as a prompt
: quit_w_cwd ( -- )
  \ Invoke on-quit hook to invoke custom clean-ups
  \ before entering loop.
  hook-on-quit @ execute

  begin
    cr f_getcwd type s" > " type
    query
    cr
    interpret
    istr-free-all
  again
;

\ Update the quit hook so that if quit is called,
\ we get back into the quit_w_cwd loop.
' quit_w_cwd hook-quit !

compileto-restore

