Carred(.f.)
empresa   := EmpDat("EMPRESA")
Telef     := EmpDat("TELEFONO")
Direcc    := EmpDat("DOMICILIO")
mcuit     := EmpDat("CUIT")
mingbru   := EmpDat("INGBR")
Competencia:= EmpDat("COMPETENCIA")
FecIniAct:= EmpDat("FECINIACT")
StrFec :=Str(Day(Date()),2)+' de '+AllTrim(tMes(Month(date())))+' de '+Str(year(date()),4)+'.'

Select moracred
set order to 0
goto 1545
While !Eof()
   cod := codop
   cre := nrocred
   mae_cred->(dbSetOrder(3))
   mae_cred->(dbSeek(cod+str(cre,10),.f.))
   ImpreMora()
   select moracred
   set order to 0
   dbskip()
enddo
return


************************************************
Function ImpreMora(cod,cre)

xmodot:= 0
xmodoc:= 0

      garcred:= 0
      gartarj:= 0

      cod:= mae_Cred->codop
      cre:= mae_Cred->nrocred
      garcred:= mae_cred->codGara

xFect      := ctod('')
xMontoTAR  := 0
xFecc      := moracred->fecven
xMontoCR   := moracred->montoCR
xMontoCR   := moracred->PLAN_A
TITU       := mae_cred->codsolic
cred2:= .t.
tarj2:= .f.
saldotr:= 0
saldocr:= 0
if cred2
   saldocr:= Cal_Cred(cod,cre)
   saldocr:= saldocr[1]
endif
xCartaMoraNue(cod,cre,titu,0,0,"C",saldocr,0,xfecc,ctod(''))
if garcred>0
   xCartaMoraNue(cod,cre,titu,garcred,0,"C",saldocr,0,xfecc,ctod(''))
endif
Return nil

Function Redo(x)
local t:= val(right(str(x*100,10),3))
local r:= val(left(str(x*100,10),7))
do case
   case rangos(t,0,250)
      t:= r*10
   case rangos(t,251,750)
      t:= (r*10)+5
   case rangos(t,751,999)
      t:= (r*10)+10
endcase
Return Int(t)


*******************************
Function xCartaMoraNue(cod,Cre,titu,garcred,gartarj,modo,saldocr,saldotr,xfecc,xfect)
local xNomb,xmoneda:= "$"
mae_cli->(cmpReturn(titu,,1,.f.))
tituNombre:= mae_cli->nombre
do case
   case garcred==gartarj .and. garcred>0
      mae_cli->(cmpReturn(garcred,,1,.f.))
   case garcred>0
      mae_cli->(cmpReturn(garcred,,1,.f.))
   case gartarj>0
      mae_cli->(cmpReturn(gartarj,,1,.f.))
endcase
xfecven:= ctod('')
if xfecc==xfect
   xfecven:= dtoc(xfecc)
else
   if (!empty(xfecc) .and. !empty(xfect))
      xfecven:= dtoc(xfect)+"-"+dtoc(xfecc)
   else
      if empty(xfecc)
         xfecven:= dtoc(xfect)
      else
         xfecven:= dtoc(xfecc)
      endif
   endif
endif
Startprint(,1)
?
?
? nExpande(empresa)
? nNegrita("Pr‚stamos personales")
? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
? nComprime(direcc+" - "+telef)
?
?
? nNegrita(PADL("CORDOBA, "+upper(strFec),70))
?
?
? "                               Ref.: PLAN DE REFINANCIACION DE DEUDA"
? "                                          CON QUITA DE INTERESES    "
? "Se¤or/a:",mae_cli->nombre,if(garcred+gartarj>0,"  GARANTIA DE "+titunombre,"")
? "        ",mae_cli->domicilio
? "        ",barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
? "        ",mae_cli->localidad
? "        ",mae_cli->codpost
?
?
? "DE NUESTRA CONSIDERACION:"
? "                         Ponemos a  su  dispocici¢n, la  posibilidad"
? "de cancelar su deuda, benefici ndose de lo siguiente:"
?
? "                          A* Condonaci¢n de Inter‚s, Recargos y Puni-"
? "                             torios a la fecha."
?
? "                          B* Evitar gastos judiciales, Embargos de"
? "                             sueldos y liberaci¢n en el seven"
?
? "Como ver  es una oportunidad, que si la acepta en los distintos planes"
? "detallados al pie, podr  beneficiarse con un importante descuento. Para"
? "ello deber  abonar antes del d¡a "+xfecven+" el o los importes detallados."
?
? "DETALLE DE LA DEUDA ORIGINAL"
?
xplana:= .t.
xplanb:= .f.
xMoneda:= "$"
mae_oper->(cmpreturn(cod,,1,.f.))
if mae_oper->moneda==2
   //dolar
   xmoneda:= "U$S"
   xplanb:= .f.
else
   xmoneda:= "$"
endif
if mae_oper->moneda==3
   xmoneda:= "›"
   xplanb:= .f.
endif
IF cod$"^J  ^L  ^L2 ^"
   xplanb:= .f.
endif
if modo$"AC"
   ? "            CREDITO N§ "+cod+"-"+str(cre,10)+"      DEUDA A LA FECHA",xmoneda,Str(saldocr,10,2)
   ?
endif
if modo$"AT"
   ? "            TARJETA FACIL CARD             DEUDA A LA FECHA $",Str(saldotr,10,2)
   ? "       ",tarjetas->ntarj
endif
? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
? "PLANES OFRECIDOS EN MORATORIA"
?
do case
   case modo=="A"
       ? '                                CREDITO        TARJETA'
       ? 'PLAN "A" CONTADO EFECTIVO    '+xmoneda+' '+str(moracred->montoCR)+'   $ '+str(moratarj->montoTAR)
   case modo=="T"
       ? '                                TARJETA'
       ? 'PLAN "A" CONTADO EFECTIVO    $ '+str(moratarj->montoTAR)
   case modo=="C"
       ? '                                CREDITO'
       ? 'PLAN "A" CONTADO EFECTIVO    '+xmoneda+' '+str(moracred->montoCR)
endcase
if moracred->montoCR>=300
   ? 'PLAN "C" HASTA EN 10 CUOTAS IGUALES CON MINIMO INTERES'
else
   ?
endif
?
? "Solicite informaci¢n en nuestro local de "+direcc+".-"
? "o al "+telef
?
? "Es nuestro deber informarle que ante su negativa nos veremos obligados a"
? "iniciar sin m s tr mites el juicio detallado en su deuda ORIGINAL, sin"
? "descuentos."
?
? "               A la espera de su visita saludamosle con la mayor estima."
?
?
?
?
? "                                                ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
? "                                                  "+empresa
Eject
EndPrint()
Return nil
