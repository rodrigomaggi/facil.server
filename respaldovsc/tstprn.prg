procedure main()
xfile:= time()+'.prn'
set console off
set print on
set print to &xfile
set device to printer
? "hola"
eject
set console on
set print off
set print to
set device to screen
__run("lpr -P laser "+xfile)
return 