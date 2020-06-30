@echo off
del prg.zi9
ren prg.zi8 prg.zi9
ren prg.zi7 prg.zi8
ren prg.zi6 prg.zi7
ren prg.zi5 prg.zi6
ren prg.zi4 prg.zi5
ren prg.zi3 prg.zi4
ren prg.zi2 prg.zi3
ren prg.zi1 prg.zi2
ren prg.zip prg.zi1
pkzip prg -s1403 *.prg *.bat *.rmk *.lnk *.ch -r -p
