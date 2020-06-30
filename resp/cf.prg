
Procedure Main()
Local fec
Local arch
carred(.f.)
fec:= myDate()
nRecu(5,5,7,70)
@ 6,6 Say "Fecha:" Get Fec 
Read
if lastkey()<>27
   arch:= lnetname()+".day"
   if Fec==date()
      //borrar archivo
      ferase(arch)
   else
      memowrit(arch,dtoc(Fec))      
   endif
endif
return