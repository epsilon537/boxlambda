\ BoxLambda Forth

create fastboot-path 32 allot
s" ram:/boxkern-forth.img" fastboot-path str>path ( ) \ Convert to C string

\ Fastboot helper Word:
\ Save forth imem and emem up to here to file boxkern-forth.img
( -- )
: fastboot-save
  compileto-save
  compiletoemem
  \ Create some extra space on RAM disk by wiping out boxkern-includes.
  s" rm ram:/forth/boxkern-includes/*" evaluate
  here fastboot-path forth-save-state ( )
  compileto-restore
  $00000001 memmap :: SDRAM_BASE ! \ Indicate to host that compilation is complete
  ." Boxkern Forth compilation complete." cr
;




