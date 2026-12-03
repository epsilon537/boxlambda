\ --- VERA
\ --- 32-bit register bitfield accessors

begin-module VERA_REGS

bitfield import

$12000000 constant BASE_ADDR


\ CTRL_STATUS - Control/Status register.
BASE_ADDR $0 + constant CTRL_STATUS_ADDR

\ -- Address Mask Offset
CTRL_STATUS_ADDR $1 #0 bitfield@ CTRL_STATUS_SBNK@
CTRL_STATUS_ADDR $1 #0 bitfield! CTRL_STATUS_SBNK!
CTRL_STATUS_ADDR $2 #1 bitfield@ CTRL_STATUS_CAPTURE_EN@
CTRL_STATUS_ADDR $2 #1 bitfield! CTRL_STATUS_CAPTURE_EN!

\ DC_BORDERCOLOR - Display composer border color register.
BASE_ADDR $4 + constant DC_BORDERCOLOR_ADDR

\ -- Address Mask Offset
DC_BORDERCOLOR_ADDR $ff #0 bitfield@ DC_BORDERCOLOR@
DC_BORDERCOLOR_ADDR $ff #0 bitfield! DC_BORDERCOLOR!

\ IEN - Interrupt enable register.
BASE_ADDR $8 + constant IEN_ADDR

\ -- Address Mask Offset
IEN_ADDR $7 #0 bitfield@ IEN@
IEN_ADDR $7 #0 bitfield! IEN!

  #1 constant IEN_VAL_VSYNC \ Vertical sync interrupt enable. 
  #2 constant IEN_VAL_LINE \ Line interrupt enable. 
  #4 constant IEN_VAL_SPRCOL \ Sprite collision interrupt enable. 


\ ISR - Interrupt status register.
BASE_ADDR $c + constant ISR_ADDR

\ -- Address Mask Offset
ISR_ADDR $7 #0 bitfield@ ISR_ISR@
ISR_ADDR $7 #0 bitfield! ISR_ISR!
ISR_ADDR $f0 #4 bitfield@ ISR_SPR_COLLISIONS@

\ IRQLINE - Interrupt line register.
BASE_ADDR $10 + constant IRQLINE_ADDR

\ -- Address Mask Offset
IRQLINE_ADDR $3ff #0 bitfield@ IRQLINE@
IRQLINE_ADDR $3ff #0 bitfield! IRQLINE!

\ SCANLINE - Scanline register
BASE_ADDR $14 + constant SCANLINE_ADDR

\ -- Address Mask Offset
SCANLINE_ADDR $3ff #0 bitfield@ SCANLINE@

\ DC_VIDEO - Display composer video register.
BASE_ADDR $18 + constant DC_VIDEO_ADDR

\ -- Address Mask Offset
DC_VIDEO_ADDR $3 #0 bitfield@ DC_VIDEO_OUTPUT_MODE@
DC_VIDEO_ADDR $3 #0 bitfield! DC_VIDEO_OUTPUT_MODE!

  #0 constant DC_VIDEO_OUTPUT_MODE_DIS \ Video disabled. 
  #1 constant DC_VIDEO_OUTPUT_MODE_VGA \ VGA output enabled. 

DC_VIDEO_ADDR $10 #4 bitfield@ DC_VIDEO_L0_ENABLE@
DC_VIDEO_ADDR $10 #4 bitfield! DC_VIDEO_L0_ENABLE!
DC_VIDEO_ADDR $20 #5 bitfield@ DC_VIDEO_L1_ENABLE@
DC_VIDEO_ADDR $20 #5 bitfield! DC_VIDEO_L1_ENABLE!
DC_VIDEO_ADDR $40 #6 bitfield@ DC_VIDEO_SPR_ENABLE@
DC_VIDEO_ADDR $40 #6 bitfield! DC_VIDEO_SPR_ENABLE!

\ DC_HSCALE - Display composer horizontal scale register.
BASE_ADDR $20 + constant DC_HSCALE_ADDR

\ -- Address Mask Offset
DC_HSCALE_ADDR $ff #0 bitfield@ DC_HSCALE@
DC_HSCALE_ADDR $ff #0 bitfield! DC_HSCALE!

\ DC_VSCALE - Display composer vertical scale register.
BASE_ADDR $24 + constant DC_VSCALE_ADDR

\ -- Address Mask Offset
DC_VSCALE_ADDR $ff #0 bitfield@ DC_VSCALE@
DC_VSCALE_ADDR $ff #0 bitfield! DC_VSCALE!

\ DC_HSTART - Display composer horizontal start register.
BASE_ADDR $28 + constant DC_HSTART_ADDR

\ -- Address Mask Offset
DC_HSTART_ADDR $3ff #0 bitfield@ DC_HSTART@
DC_HSTART_ADDR $3ff #0 bitfield! DC_HSTART!

\ DC_HSTOP - Display composer horizontal stop register.
BASE_ADDR $2c + constant DC_HSTOP_ADDR

\ -- Address Mask Offset
DC_HSTOP_ADDR $3ff #0 bitfield@ DC_HSTOP@
DC_HSTOP_ADDR $3ff #0 bitfield! DC_HSTOP!

\ DC_VSTART - Display composer vertical start register.
BASE_ADDR $30 + constant DC_VSTART_ADDR

\ -- Address Mask Offset
DC_VSTART_ADDR $3ff #0 bitfield@ DC_VSTART@
DC_VSTART_ADDR $3ff #0 bitfield! DC_VSTART!

\ DC_VSTOP - Display composer vertical stop register.
BASE_ADDR $34 + constant DC_VSTOP_ADDR

\ -- Address Mask Offset
DC_VSTOP_ADDR $3ff #0 bitfield@ DC_VSTOP@
DC_VSTOP_ADDR $3ff #0 bitfield! DC_VSTOP!

\ L0_CONFIG - Layer 0 Configuration register.
BASE_ADDR $40 + constant L0_CONFIG_ADDR

\ -- Address Mask Offset
L0_CONFIG_ADDR $3 #0 bitfield@ L0_CONFIG_COLORDEPTH@
L0_CONFIG_ADDR $3 #0 bitfield! L0_CONFIG_COLORDEPTH!

  #0 constant L0_CONFIG_COLORDEPTH_ONE_BPP \ 1 bpp. 
  #1 constant L0_CONFIG_COLORDEPTH_TWO_BPP \ 2 bpp. 
  #2 constant L0_CONFIG_COLORDEPTH_FOUR_BPP \ 4 bpp. 
  #3 constant L0_CONFIG_COLORDEPTH_EIGHT_BPP \ 8 bpp. 

L0_CONFIG_ADDR $4 #2 bitfield@ L0_CONFIG_BITMAPMODE@
L0_CONFIG_ADDR $4 #2 bitfield! L0_CONFIG_BITMAPMODE!
L0_CONFIG_ADDR $8 #3 bitfield@ L0_CONFIG_T256C@
L0_CONFIG_ADDR $8 #3 bitfield! L0_CONFIG_T256C!
L0_CONFIG_ADDR $30 #4 bitfield@ L0_CONFIG_MAP_WIDTH@
L0_CONFIG_ADDR $30 #4 bitfield! L0_CONFIG_MAP_WIDTH!

  #0 constant L0_CONFIG_MAP_WIDTH_W32 \ 32 tiles wide. 
  #1 constant L0_CONFIG_MAP_WIDTH_W64 \ 64 tiles wide. 
  #2 constant L0_CONFIG_MAP_WIDTH_W128 \ 128 tiles wide. 
  #3 constant L0_CONFIG_MAP_WIDTH_W256 \ 256 tiles wide. 

L0_CONFIG_ADDR $c0 #6 bitfield@ L0_CONFIG_MAP_HEIGHT@
L0_CONFIG_ADDR $c0 #6 bitfield! L0_CONFIG_MAP_HEIGHT!

  #0 constant L0_CONFIG_MAP_HEIGHT_H32 \ 32 tiles high. 
  #1 constant L0_CONFIG_MAP_HEIGHT_H64 \ 64 tiles high. 
  #2 constant L0_CONFIG_MAP_HEIGHT_H128 \ 128 tiles high. 
  #3 constant L0_CONFIG_MAP_HEIGHT_H256 \ 256 tiles high. 


\ L0_MAPBASE - Layer 0 map base register.
BASE_ADDR $44 + constant L0_MAPBASE_ADDR

\ -- Address Mask Offset
L0_MAPBASE_ADDR $ff #0 bitfield@ L0_MAPBASE@
L0_MAPBASE_ADDR $ff #0 bitfield! L0_MAPBASE!

\ L0_TILEBASE - Layer 0 tile base register.
BASE_ADDR $48 + constant L0_TILEBASE_ADDR

\ -- Address Mask Offset
L0_TILEBASE_ADDR $1 #0 bitfield@ L0_TILEBASE_TILE_BITMAP_WIDTH@
L0_TILEBASE_ADDR $1 #0 bitfield! L0_TILEBASE_TILE_BITMAP_WIDTH!

  #0 constant L0_TILEBASE_TILE_BITMAP_WIDTH_W_8_320 \ 8 pixel tile width, 320 pixels bitmap width. 
  #1 constant L0_TILEBASE_TILE_BITMAP_WIDTH_W_16_640 \ 16 pixel tile width, 640 pixels bitmap width. 

L0_TILEBASE_ADDR $2 #1 bitfield@ L0_TILEBASE_TILE_HEIGHT@
L0_TILEBASE_ADDR $2 #1 bitfield! L0_TILEBASE_TILE_HEIGHT!

  #0 constant L0_TILEBASE_TILE_HEIGHT_H8 \ 8 pixel tile height. 
  #1 constant L0_TILEBASE_TILE_HEIGHT_H16 \ 16 pixel tile height. 

L0_TILEBASE_ADDR $fc #2 bitfield@ L0_TILEBASE_TILE_BASEADDR@
L0_TILEBASE_ADDR $fc #2 bitfield! L0_TILEBASE_TILE_BASEADDR!

\ L0_HSCROLL - Layer 0 horizontal scroll register.
BASE_ADDR $50 + constant L0_HSCROLL_ADDR

\ -- Address Mask Offset
L0_HSCROLL_ADDR $ff #0 bitfield@ L0_HSCROLL_HSCROLL_7_0@
L0_HSCROLL_ADDR $ff #0 bitfield! L0_HSCROLL_HSCROLL_7_0!
L0_HSCROLL_ADDR $f00 #8 bitfield@ L0_HSCROLL_HSCROLL_11_8_PALOFFSET@
L0_HSCROLL_ADDR $f00 #8 bitfield! L0_HSCROLL_HSCROLL_11_8_PALOFFSET!

\ L0_VSCROLL - Layer 0 vertical scroll register.
BASE_ADDR $54 + constant L0_VSCROLL_ADDR

\ -- Address Mask Offset
L0_VSCROLL_ADDR $fff #0 bitfield@ L0_VSCROLL@
L0_VSCROLL_ADDR $fff #0 bitfield! L0_VSCROLL!

\ L1_CONFIG - Layer 1 Configuration register.
BASE_ADDR $80 + constant L1_CONFIG_ADDR

\ -- Address Mask Offset
L1_CONFIG_ADDR $3 #0 bitfield@ L1_CONFIG_COLORDEPTH@
L1_CONFIG_ADDR $3 #0 bitfield! L1_CONFIG_COLORDEPTH!

  #0 constant L1_CONFIG_COLORDEPTH_ONE_BPP \ 1 bpp. 
  #1 constant L1_CONFIG_COLORDEPTH_TWO_BPP \ 2 bpp. 
  #2 constant L1_CONFIG_COLORDEPTH_FOUR_BPP \ 4 bpp. 
  #3 constant L1_CONFIG_COLORDEPTH_EIGHT_BPP \ 8 bpp. 

L1_CONFIG_ADDR $4 #2 bitfield@ L1_CONFIG_BITMAPMODE@
L1_CONFIG_ADDR $4 #2 bitfield! L1_CONFIG_BITMAPMODE!
L1_CONFIG_ADDR $8 #3 bitfield@ L1_CONFIG_T256C@
L1_CONFIG_ADDR $8 #3 bitfield! L1_CONFIG_T256C!
L1_CONFIG_ADDR $30 #4 bitfield@ L1_CONFIG_MAP_WIDTH@
L1_CONFIG_ADDR $30 #4 bitfield! L1_CONFIG_MAP_WIDTH!

  #0 constant L1_CONFIG_MAP_WIDTH_W32 \ 32 tiles wide. 
  #1 constant L1_CONFIG_MAP_WIDTH_W64 \ 64 tiles wide. 
  #2 constant L1_CONFIG_MAP_WIDTH_W128 \ 128 tiles wide. 
  #3 constant L1_CONFIG_MAP_WIDTH_W256 \ 256 tiles wide. 

L1_CONFIG_ADDR $c0 #6 bitfield@ L1_CONFIG_MAP_HEIGHT@
L1_CONFIG_ADDR $c0 #6 bitfield! L1_CONFIG_MAP_HEIGHT!

  #0 constant L1_CONFIG_MAP_HEIGHT_H32 \ 32 tiles high. 
  #1 constant L1_CONFIG_MAP_HEIGHT_H64 \ 64 tiles high. 
  #2 constant L1_CONFIG_MAP_HEIGHT_H128 \ 128 tiles high. 
  #3 constant L1_CONFIG_MAP_HEIGHT_H256 \ 256 tiles high. 


\ L1_MAPBASE - Layer 1 map base register.
BASE_ADDR $84 + constant L1_MAPBASE_ADDR

\ -- Address Mask Offset
L1_MAPBASE_ADDR $ff #0 bitfield@ L1_MAPBASE@
L1_MAPBASE_ADDR $ff #0 bitfield! L1_MAPBASE!

\ L1_TILEBASE - Layer 1 tile base register.
BASE_ADDR $88 + constant L1_TILEBASE_ADDR

\ -- Address Mask Offset
L1_TILEBASE_ADDR $1 #0 bitfield@ L1_TILEBASE_TILE_BITMAP_WIDTH@
L1_TILEBASE_ADDR $1 #0 bitfield! L1_TILEBASE_TILE_BITMAP_WIDTH!

  #0 constant L1_TILEBASE_TILE_BITMAP_WIDTH_W_8_320 \ 8 pixel tile width, 320 pixels bitmap width. 
  #1 constant L1_TILEBASE_TILE_BITMAP_WIDTH_W_16_640 \ 16 pixel tile width, 640 pixels bitmap width. 

L1_TILEBASE_ADDR $2 #1 bitfield@ L1_TILEBASE_TILE_HEIGHT@
L1_TILEBASE_ADDR $2 #1 bitfield! L1_TILEBASE_TILE_HEIGHT!

  #0 constant L1_TILEBASE_TILE_HEIGHT_H8 \ 8 pixel tile height. 
  #1 constant L1_TILEBASE_TILE_HEIGHT_H16 \ 16 pixel tile height. 

L1_TILEBASE_ADDR $fc #2 bitfield@ L1_TILEBASE_TILE_BASEADDR@
L1_TILEBASE_ADDR $fc #2 bitfield! L1_TILEBASE_TILE_BASEADDR!

\ L1_HSCROLL - Layer 1 horizontal scroll register.
BASE_ADDR $90 + constant L1_HSCROLL_ADDR

\ -- Address Mask Offset
L1_HSCROLL_ADDR $ff #0 bitfield@ L1_HSCROLL_HSCROLL_7_0@
L1_HSCROLL_ADDR $ff #0 bitfield! L1_HSCROLL_HSCROLL_7_0!
L1_HSCROLL_ADDR $f00 #8 bitfield@ L1_HSCROLL_HSCROLL_11_8_PALOFFSET@
L1_HSCROLL_ADDR $f00 #8 bitfield! L1_HSCROLL_HSCROLL_11_8_PALOFFSET!

\ L1_VSCROLL - Layer 1 vertical scroll register.
BASE_ADDR $94 + constant L1_VSCROLL_ADDR

\ -- Address Mask Offset
L1_VSCROLL_ADDR $fff #0 bitfield@ L1_VSCROLL@
L1_VSCROLL_ADDR $fff #0 bitfield! L1_VSCROLL!

end-module
