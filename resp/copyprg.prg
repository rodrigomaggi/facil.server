ol_autoyield(.t.)
set date to british
xarch:= "e:\respaldo\"+dtos(date())+".zip"
if !file(xarch)
   ? "espere un momento copiando en zip",xarch
   copy file c:\respaldo\prg.zip to (xarch)
   if file(xarch)
      ? "copia en zip finalizada",xarch
   else
      ? "error copia en zip finalizada",xarch
   endif
   close data
else
   ? "respaldo ya echo",xarch
endif
return
