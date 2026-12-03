\ BoxLambda Forth
\ LED driver

begin-module led

\ Create a led setter Word. The given mask value specifies the GPIO bit to use.
: led! ( mask "name" -- )
  create
    \ compile-time: store the parameter in the dictionary body
    ,
  does> ( f pfa )
    @ ( f mask )
    swap if ( mask )
       GPIO_REGS :: RGPIO_OUT_ADDR @ or  GPIO_REGS :: RGPIO_OUT_ADDR ! ( )
    else
      not  GPIO_REGS :: RGPIO_OUT_ADDR @ and  GPIO_REGS :: RGPIO_OUT_ADDR ! ( )
    then
;

\ Create a led getter Word. The given mask value specifies the GPIO bit to use.
: led@ ( mask "name" -- )
  create
    \ compile-time: store the parameter in the dictionary body
    ,
  does> ( pfa )
    @ ( mask )
     GPIO_REGS :: RGPIO_OUT_ADDR @ and 0<>
;

1 led! led-keyboard-detect!
\ The following leds don't have a fixed purpose yet.
2 led! led-5!
4 led! led-6!
8 led! led-7!

1 led@ led-keyboard-detect@
\ The following leds don't have a fixed purpose yet.
2 led@ led-5@
4 led@ led-6@
8 led@ led-7@

end-module

