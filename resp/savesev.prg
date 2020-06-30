#include "error.ch"
#INCLUDE "INKEY.CH"
#INCLUDE "PRINT.CH"
#include "button.ch"   // Menu definitions

Procedure savesev(xdni,xsexo)

Carred(.f.)

xnombre:= ""
xcuil:= ""
poscuit:= 0
xseconds:= seconds()+200
idir:= "c:\ati\archiv~1\content.ie5\"
while .t.
   aDir := Directory(idir+"*.*","HSD")
   xtime:= ""
   xfecha:= ctod("")
   ultarch:= ""
   For i:= 1 to len(aDir)
      aSubDir:= Directory(idir+aDir[i,1]+"\*.*","HSD")
      for j:= 1 to len(aSubDir)
         auxi:= upper(alltrim(aSubDir[j,1]))
         if Left(auxi,6)=="INFDET"
            hfile:= idir+aDir[i,1]+"\"+aSubDir[j,1]
            h:= fopen(hfile,0)
            if h>0
               xl:= fseek(h,0,2)
               fseek(h,0,0)
               buff:= space(xl)
               fread(h,@buff,xl)
               fclose(h)
               if xdni$buff .and. ">"+upper(xsexo)+"<"$buff
                  //ver sexo
                  if aSubDir[j,3]==date() .and. (empty(xtime) .or. xtime > dtoc(aSubDir[j,3])+aSubDir[j,4])
                     ultarch:= hfile
                     xfecha:= aSubDir[j,3]
                     xtime:= dtoc(aSubDir[j,3])+aSubDir[j,4]
                     poscuit:= at("cuit=",buff)
                     if poscuit>0
                        xcuil:= substr(buff,poscuit+5,11)
                        if val(substr(xcuil,3,8))<>val(xdni)
                           xcuil:= ""
                        endif
                     endif
                     posnomb:= at("lblApellidoNombre>",buff)
                     if posnomb>0
                        xnombre:= substr(buff,posnomb+18)
                        posnomb:= at("</SPAN>",xnombre)
                        if posnomb==0
                           xnombre:= ""
                        else
                           xnombre:= left(xnombre,posnomb-1)
                        endif
                     endif
                  endif
               endif
            endif
         endif
         work()
      endfor
   endfor
   if !empty(ultarch)
      //crear el directorio con la fecha
      xdia:= xfecha-ctod("01/01/"+str(year(xfecha),4))
      copy file (ultarch) to ("f:\html\"+xsexo+"\"+str(year(xfecha),4)+"\"+xdni+"."+strzero(xdia,3))
      if !empty(xcuil)
         if !cuil->(dbSeek(str(val(xdni),8)+xsexo,.f.))
            cuil->(ndbappend())
            cuil->dni:= val(xdni)
            cuil->sexo:= xsexo
            cuil->cuil:= xcuil
         else
            cuil->(nrlock())
         endif
         if empty(cuil->nombre)
            cuil->nombre:= xnombre
         endif
         cuil->fecha:= date()
         cuil->hora:= time()
         cuil->html:= "f:\html\"+xsexo+"\"+str(year(xfecha),4)+"\"+xdni+"."+strzero(xdia,3)
         cuil->(dbunlock())
         cuil->(dbcommit())
      endif
      exit
   endif
enddo
return
