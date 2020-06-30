#include "error.ch"
#INCLUDE "INKEY.CH"
#INCLUDE "PRINT.CH"

Procedure prntkt(pto,arch,remoto)
Public nPuertoPrint:=1
Public vLpt:= .f.
//remoto 192.168.100.112 nrg
cls
ifnil(@arch,"TKT.TXT")
if pto<>nil
   nPuertoPrint:= val(pto)
endif
Seteo_Impresora(9600,"N",8,1)
Seg:= 10
fhl:= 0
while fhl==0
   if !File("TKT.LOG")
      fhl:= FCreate("TKT.LOG")
   else
      fhl:= FOpen("TKT.LOG",66)
   endif
enddo
FSeek(fhl,0,2)
fhnl:= 0
while fhnl==0
   if !File("TKT.NLO")
      fhnl:= FCreate("TKT.NLO")
   else
      fhnl:= FOpen("TKT.NLO",66)
   endif
enddo
FSeek(fhnl,0,2)

alineas:= {}
/*
letra grande chr(27)+"!0" texto chr(27)+"!"+chr(2)
letra chica  chr(27)+"!"+chr(1) texto chr(27)+"!"+chr(2)
*/
While .t.
   @ 1,1 Say time()
   tecla:= nInkey(3)
   if tecla==K_F10
      exit
   endif
   if remoto<>nil
      buscoarch(remoto)
   endif
   fh:= FOpen(ARCH,16) //MODO EXCLUSIVO
   if fh>0
      cls
      @ 2,1 Say ""
      xError:= ""
      //tengo un archivo que procesar
      aLin:= {}
      fl:= FSeek(fh,0,2)
      FSeek(fh,0,0)
      ft:= Space(fl)
      fAux:= ""
      if FRead(fh,@ft,fl)==fl
         fAux:= ft
         nolog:= left(ft,1)=="~"
         if nolog
            ft:= substr(ft,2)
         endif
         While len(ft)>0
            pos:= at("",ft)
            if pos==0
               exit
            endif
            lin:= left(ft,pos-1)
            aAdd(aLin,lin)
            ft:= substr(ft,pos+3)
            ? lin
         enddo
         if len(aLin)>0
            PrintTkt(aLin)
         else
            xError:= "Error No hay lineas para imprimir"
         endif
      else
         xError:= "Error de Lectura de Datos"
      endif
      ? xError
      fClose(fh)
      if !nolog
         fWrite(fhl,dtoc(date())+" "+time()+chr(13)+chr(10)+fAux+chr(13)+chr(10)+xError+chr(13)+chr(10))
      else
         fWrite(fhnl,dtoc(date())+" "+time()+chr(13)+chr(10)+fAux+chr(13)+chr(10)+xError+chr(13)+chr(10))
      endif
      fErase(ARCH)
   endif
EndDo
fClose(fhl)
fClose(fhnl)
return

Function PrintTkt(aLineas)
for xreng:= 1 to len(alineas)
   nCom_Send(nPuertoPrint,alineas[xreng]+chr(10))
endFor
nCom_Send(nPuertoPrint,chr(10))
nCom_Send(nPuertoPrint,chr(10))
nCom_Send(nPuertoPrint,chr(10))
nCom_Send(nPuertoPrint,chr(10))
nCom_Send(nPuertoPrint,chr(12)+chr(10))
nCom_Send(nPuertoPrint,chr(27)+"i"+chr(10))
FinalImpresion()
Return

Procedure BuscoArch(remoto)
run("psftp -b copia.txt -l sistema -pw 123789 "+remoto)
Return

