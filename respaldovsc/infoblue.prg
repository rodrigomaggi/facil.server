
#include "error.ch"
#INCLUDE "INKEY.CH"
#INCLUDE "PRINT.CH"
carred(.f.)
estatarj()
return

function estatarj()
Select btarjeta
go top
h:= 1
startprn(,1)
While !Eof()
   if dni==titular
      sjudi := en_ajt(titular,,btarjeta->(cmpreturn(btarjeta->titular,{|| ntarj},1,.f.,.t.)))
      if !sjudi
         if !moroso->(dbSeek(strtran(str(btarjeta->titular),' ','0'),.f.))
            //ver si tuvo liquidaciones en desde el 97
            conmov:= .f.
            bcta_tar->(dbSeek(str(btarjeta->titular)+"19970101",.t.))
            While bcta_tar->(!Eof() .and. titular==btarjeta->titular)
               if bcta_tar->codint==1 .or. bcta_tar->codint==2
                  conmov:= .t.
                  exit
               endif
               bcta_Tar->(dbSkip())
            enddo
            if conmov
               if mae_cli->(dbSeek(btarjeta->titular,.f.))
                  if h==1 .or. prow()>60
                     if h>1
                        eject
                     endif
                     ? "Listados de Tarjetas FACIL CARD  ",date(),"   Hoja N§",Str(h++,3)
                     ?
                     SetComp(.t.)
                     ? "     DNI TARJ. CLIENTE                                  DOMICILIO"
//                      12345678 FACIL 1234567890123456789012345678901234567890
                     SetComp(.f.)
                  endif
                  fc:= .f.
                  if tarjetas->(cmpreturn(btarjeta->titular,,1,.f.))
                     fc:= .t.
                  endif
                  SetComp(.t.)
                  ? btarjeta->titular,;
                    if(fc,"FACIL","     "),;
                    mae_cli->nombre,GetDomicilio()
                  SetComp(.f.)
               endif
            endif
         endif
      endif
   endif
   select btarjeta
   skip
   work()
enddo
eject
endprn()
return

Function en_AJT(titu,fec,xtarj)
local rta:= .f.
ifnil(@fec,date())
bcaj_tar->(ordSetFocus(1))
bcaj_tar->(cmpReturn(titu+1,,1,.t.))
bcaj_tar->(dbSkip(-1))
if bcaj_tar->titular==titu
   ifnil(@xTarj,bcaj_tar->ntarj)
   rta:= .t.
   if !empty(bcaj_tar->cancela)
      rta:= .f.
      if bcaj_tar->ntarj==xTarj
         rta:=.t.
      else
         rta:= .f.
      endif
   else
      rta:= .t.
   endif
else
   //mando al eof()
   bcaj_tar->(dbGoto(lastrec()+1))
endif
Return rta

Function GetDomicilio()
Local rta:= ""
rta+= AllTrim(mae_cli->domicilio)
if barrios->(cmpreturn(mae_cli->barrio,,1,.f.))
   rta+= " "+Alltrim(barrios->descrip)
endif
rta+= " ("+alltrim(str(mae_cli->codpost))+") "+alltrim(mae_cli->localidad)
return padr(rta,70)
