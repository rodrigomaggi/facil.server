#include "print.ch"

Procedure main()
cls
_sourcedbf:= '/datos'
if !empty(getenv('SDBF'))
    _sourcedbf:= alltrim(getenv('SDBF'))
endif

xcapi := 0
xctas := 0
xtasa := 0
xtmd  := 0
While .t.
   @ 5,5 Say " Capital:" Get xcapi Picture "9999999.99"
   @ 6,5 Say "  Cuotas:" Get xctas Picture "999"
   @ 7,5 Say "Tasa Mens Directa:" Get xTMD Picture "99.9999999" valid cal(xTMD,xcapi,xctas,@xTasa,1)
   @ 8,5 Say "Tasa Int. S.Fran.:" Get xTasa Picture "99.9999999" valid cal(@xTMD,xcapi,xctas,xTasa,2)
   read
   if lastkey()==27
      exit
   endif
   xTotInt := TotInter(xCapi,xTasa/100,xCtas)
   @ 9,5 Say "Total  Interes: "+Str(xTotInt,10,2)
   @10,5 Say "Total Prestamo: "+Str(xTotInt+xCapi,10,2)
   @11,5 Say "Valor de cuota: "+Str((xTotInt+xCapi)/xctas,10,2)
   @12,5 Say "Interes Direc.: "+Str(((((xTotInt+xCapi) / xCapi) - 1) * 100) / xctas,10,7)

   verSF(xCapi,xCtas,(xTotInt+xCapi)/xctas,xTasa/100,xTotInt)
enddo
Return

Function cal(xTMD,xcapi,xctas,xTasa,xmodo)
if xmodo==1
   xtasa:= tem(xcapi,(xcapi*(1+(xTMD*xctas/100)))/xctas,xctas)*100
   @ 7,40 Say "Total: "+str((xcapi*(1+(xTMD*xctas/100))),10,2)
   @ 8,40 Say "M.Cta: "+str((xcapi*(1+(xTMD*xctas/100)))/xctas,10,2)
else
   xTotInt := TotInter(xCapi,xTasa/100,xCtas)
   xTMD    := ((((xTotInt+xCapi) / xCapi) - 1) * 100) / xctas
   @ 7,40 Say "Total: "+str((xcapi*(1+(xTMD*xctas/100))),10,2)
   @ 8,40 Say "M.Cta: "+str((xcapi*(1+(xTMD*xctas/100)))/xctas,10,2)
endif
redrawget(getlist)
Return .t.

Function VerSF(xCapi,xCtas,xMC,xTasa,xTotInt)
StartPrn(,1)
xtot1:= xtot2:= xtot3:= 0
? nNegrita("Desarrollo de Credito Segun Sistema Frances de Cuota Fija")
? "Fecha:",date()
? "Capital: "+Str(xCapi,10,2)
? "Interes: "+Str(xTotInt,10,2)
? "  Total: "+Str(xTotInt+xCapi,10,2)
? "  cuota: "+Str(xMC,10,2)
? "Int.Dir.Mens: %"+Str(((((xTotInt+xCapi) / xCapi) - 1) * 100) / xctas,10,7)
? "Int.S.F.Mens: %"+Str(xTasa*100,10,7)
?
? "     ct      monto    capital    interes"
for iii:= 1 to xCtas
   xint:= getinter(iii,xCapi,xTasa,xMC)
   xtot1+= xMC
   xtot2+= xMC-xint
   xtot3+= xint
   ? "    ",str(iii,2),str(xMC,10,2),str(xMC-xint,10,2),str(xint,10,2)
endfor
? "     ->",str(xtot1,10,2),str(xtot2,10,2),str(xtot3,10,2),Str(xtot2+xtot3,10,2)
eject
EndPrn()
Return

****************************
Function GetInter(cta,xCapi,xTasa,xMC)
/*
devuelve el interes de cuota de la cuota "cta"
segun el sistema frances de interes sobre saldo.
*/
Local rtaInter:= 0
Local vCapTotal:= 0
Local vCta:= 0
Local vTasaInt:= 0
vCapTotal:= xCapi
vTasaInt:=  xTasa
For vCta:= 1 to cta
   rtaInter:= vCapTotal*vTasaInt
   vCapTotal-= xMC-rtaInter
EndFor
Return Round(rtaInter,2)

****************************
Function TotInter(Cap,Tas,Ctas)
/*
devuelve el total de intereses hasta la cuota "ctas"
segun el sistema frances de interes sobre saldo para un capital "Cap"
para una tasa "Tas"
*/
Local rtaInter:= 0
Local vCapTotal:= 0
Local vCta:= 0
Local vTasaInt:= 0
Local Rta:= 0
Local MCuot:= Cap/Ctas
Local vInc:= mCuot*.10
Local xContador:= 0
While xContador<=200
   Rta:= 0
   vCapTotal:= Cap
   vTasaInt:=  Tas
   For vCta:= 1 to ctas
      rtaInter:= vCapTotal*vTasaInt
      rta+= rtaInter
      vCapTotal-= MCuot-rtaInter
   EndFor
   if Abs(vCapTotal)<=0.001
      Exit
   endif
   if vCapTotal>0
      MCuot+= vInc
   else
      vInc:= vInc*.75
      MCuot-= vInc
   endif
   xContador++
EndDo
Return Rta

****************************
Function TEM(Cap,MCta,Ctas)
/*
devuelve la tasa efectiva mensual para un capital "cap" con un monto
de cuota "MCta" en x cuotas "Ctas".
*/
Local rtaInter:= 0
Local vCapTotal:= 0
Local Tas:= ((mcta*ctas/Cap)-1)
Local vCta:= 0
Local vTasaInt:= 0
Local Rta:= 0
Local MCuot:= MCta
Local vInc:= .10
Local xContador:= 0
While xContador<=50000
   Rta:= 0
   vCapTotal:= Cap
   vTasaInt:=  Tas
   Rta:= Tas
   For vCta:= 1 to ctas
      rtaInter:= vCapTotal*vTasaInt
      vCapTotal-= MCuot-rtaInter
   EndFor
   if Abs(vCapTotal)<=0.0000001
      Exit
   endif
   if vCapTotal>0
      uTas:= Tas
      Tas-= Tas*vInc
   else
      Tas:= uTas
      vInc:= vInc/2
      Tas-= Tas*vInc
   endif
   xContador++
EndDo
Return Rta
