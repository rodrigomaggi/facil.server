#include "inkey.ch"

Procedure main()
local c:= space(30)
set key K_ALT_N to inskey()
@ 5,5 Say "X:" get c
Read
? hb_oemtoansi(c)
? hb_ansitooem(c)
inkey(5)
Return

Function inskey()
local scr:= saveScreen()
local getlist:= {}
local xnro:= 0
@ 1,1 Say "ALT-" Get xnro
read
if xnro>0
   HB_KEYPUT(xnro)
endif
restore screen from scr
Return
