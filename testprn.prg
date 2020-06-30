
lpt:= "\\server\laser\ppp.prn"

/*
Set Console Off
Set Print On
Set Print to &lpt
Set Device To Printer

for i:= 1 to 50
   ? "*********************",i
endfor
eject


Set Console On
Set Print Off
Set Print to
Set Device To Screen
*/

/////////

lp:= 0
while lp==0
   lp:= fOpen(lpt,18)
enddo


