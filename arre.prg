carred(.f.)

select cuil
dbgotop()
while !eof()
   xdni:= cuil->dni
   xsexo:= cuil->sexo
   hfile := alltrim(cuil->html)
   h:= fopen(hfile,0)
   if h>0
      xl:= fseek(h,0,2)
      fseek(h,0,0)
      buff:= space(xl)
      fread(h,@buff,xl)
      fclose(h)
      xnombre:= ""
      posnomb:= at("lblApellidoNombre>",buff)
      if posnomb>0
         xnombre:= substr(buff,posnomb+18)
         posnomb:= at("</SPAN>",xnombre)
         if posnomb==0
            xnombre:= ""
         else
            xnombre:= left(xnombre,posnomb-1)
            cuil->(nrlock())
            cuil->nombre:= xnombre
         endif
      endif
   endif
   dbskip()
enddo
