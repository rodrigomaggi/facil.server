ol_autoyield(.t.)
set date to british
aDia:= {"Domingo","Lunes","Martes","Miercoles","Jueves","Viernes","Sabado"}
spdia:= Upper(aDia[dow(date())])
dia:= Upper(left(alltrim(spdia),8))
dir:= directory("e:\respaldo\*.*","D")
use respa
dbappend()
respa->fecha:= date()
respa->time:= time()
if aScan(dir,{|x| x[1]==dia})>0
   ? "espere un momento copiando en zip",spdia
   copy file c:\respaldo\dbf.zip to ("e:\respaldo\"+dia+"\prbases.zip")
   if file("e:\respaldo\"+dia+"\prbases.zip")
      aDir:= Directory("e:\respaldo\"+dia+"\prbases.zip")
      respa->fecfin := aDir[1,3]
      respa->timefin:= aDir[1,4]
      ? "copia en zip finalizada",spdia
   else
      ? "error copia en zip finalizada",spdia
   endif
   close data
else
   ? "error copia en zip finalizada",spdia
endif
return
