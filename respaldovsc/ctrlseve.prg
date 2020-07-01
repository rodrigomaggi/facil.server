#include "print.ch"

carred(.f.)

startprn(,1)
xfecseven:= ctod('18/01/2001')
contador:= 0
select moroso
go top
while !Eof()
   if adh=="1813"
      contador++
      xdni:= val(doc)
      xtgar:= 0
      xttit:= 0
      aCred:= verCredito(xdni)
      aTarj:= tconsulta(xdni)
      if len(aCred)==0 .and. len(aTarj)==0
         ? str(xdni,8),cred,ape
      else
         if (xttit<>0 .and. AllTrim(str(xttit,8))$cred) .or. (xtgar<>0 .and. AllTrim(str(xtgar,8))$cred)
            //es una tarjeta
            if len(aTarj)==0
               ? str(xdni,8),"Error en tarjeta",cred,ape
            endif
         else
            //es un credito
            if len(aCred)==0
               ? str(xdni,8),"Error en credito",cred,ape
            endif
         endif
      endif
   endif
   skip
   work()
enddo
?
? "Total de personas en el seven por Facil S.A.",str(contador,10)
eject
endprn()
return

Function tconsulta(xdni)
local scr:= saveScreen(),xopcion:= 0,alineas:= {},xlinea1:= 1,xtotreng:= 9,xlinea2:= 5
local xtitu:= 0,getlist:= {},aTarj:= {}
if !tarjetas->(cmpreturn(xdni,,1,.f.))
   //no es titular ni adicional
   if !tarjetas->(cmpreturn(xdni,,4,.f.))
      //ni es garante
      return aTarj
   endif
endif
xtgar:= tarjetas->garante
xttit:= tarjetas->titular
xtitu:= tarjetas->titular
if !tarjetas->(cmpreturn(xtitu,,1,.f.))
   return aTarj
endif
if en_AJT(xtitu) .and. (empty(caj_tarj->cancela) .or. caj_tarj->cancela>=xfecseven)
   aAdd(aTarj,{tarjetas->ntarj,"AJ"})
   return aTarj
endif
xSaldoahoy:= 0
datostarj(xtitu,@xSaldoahoy)
if xSaldoahoy>0
   aAdd(aTarj,{tarjetas->ntarj,"AC"})
endif
Restore Screen From Scr
Return aTarj

function datostarj(xdni,xSaldoahoy)
xSaldoaHoy:= 0
ttotimp:= 0
liquida->(ordSetFocus(2))
liquida->(dbSeek(str(tarjetas->titular+1,8),.t.))
liquida->(dbSkip(-1))
liquida->(ordSetFocus(1))
if liquida->Titular==tarjetas->titular .and. liquida->feccierre<date()
   dano:= liquida->ano
   dmes:= liquida->mes
   cierres->(cmpReturn(str(dano,4)+str(dmes,2),,1,.f.))
   cierres->(dbSkip(-1))
   dCierreAct:= cierres->fecCierre
   cierres->(dbSkip(-1))
   if !cierres->(bof())
      dCierreAnt:= cierres->fecCierre
      dVencAnt:= cierres->fecVenc
      cierres->(dbSkip())
   else
      dCierreAnt:= ctod('')
      dVencAnt:= ctod('')
   endif

   fcact:= dCierreAct
   fvant:= dVencAnt
   sant:= liquida->sald_ant
   sell:= liquida->sellados
   exce:= liquida->exceso
   gast:= liquida->gastos
   inte:= liquida->(intereses+interescob)
   desc:= liquida->descuentos
   ajus:= liquida->ajuste
   snue:= liquida->sald_act
   fvnue:= liquida->fecvenc

   dano:= liquida->ano
   dmes:= liquida->mes
   cierres->(cmpReturn(str(dano,4)+str(dmes,2),,1,.f.))
   cierres->(dbSkip(-1))
   dCierreAct:= cierres->fecCierre
   cierres->(dbSkip(-1))
   if !cierres->(bof())
      dCierreAnt:= cierres->fecCierre
      dVencAnt:= cierres->fecVenc
      cierres->(dbSkip())
   else
      dCierreAnt:= ctod('')
      dVencAnt:= ctod('')
   endif
   Cta_Tarj->(ordSetFocus(1))
   Cta_Tarj->(cmpReturn(Str(liquida->titular,8)+DToS(dCierreAnt+1),,1,.t.))
   dano:= liquida->ano
   dmes:= liquida->mes
   cierres->(cmpReturn(str(dano,4)+str(dmes,2),,1,.f.))
   dCierreAct:= cierres->fecCierre
   cierres->(dbSkip(-1))
   if !cierres->(bof())
      dCierreAnt:= cierres->fecCierre
      dVencAnt:= cierres->fecVenc
      cierres->(dbSkip())
   else
      dCierreAnt:= ctod('')
      dVencAnt:= ctod('')
   endif
   xAjuste:= 0
   xUltPago:= dCierreAnt
   xSaldo:=liquida->sald_act
   xDescuAcu:= 0
   xInteres:= 0
   xIntCob:= 0
   xCobroGast:= 0
   xOtrosGastos:= 0
   dPagosAcu:= 0
   dTasa:= param->Tasa_Tar/30
   Cta_Tarj->(ordSetFocus(1))
   Cta_Tarj->(cmpReturn(Str(liquida->titular,8)+DToS(dCierreAnt+1),,1,.t.))
   While Cta_Tarj->(!Eof() .and. Titular==liquida->Titular .and. fecmov<=xfecseven)  //date()
       do case
       Case cta_tarj->codint==2 .or. cta_tarj->codint==10
          if Cta_Tarj->fecMov>dVencAnt .and. Round(xSaldo,2)>0
             xdias:= Cta_Tarj->fecmov-xUltPago
             xInteres+= Round(xSaldo*(dTasa*xdias),2)
             xSaldo+=Round(xSaldo*(dTasa*xDias),2)
             xUltPago:= Cta_Tarj->FecMov
          else
             xdias:= 0
          endif
          dPagosAcu+=Round(Cta_Tarj->(Haber-Debe),2)
          xSaldo-=Round(Cta_Tarj->(Haber-Debe),2)
          if Cta_Tarj->codint==10
             xCobroGast+= Round(Cta_Tarj->(Haber-Debe),2)
          endif
       case Cta_Tarj->CodInt==6 // int cobrados
          xIntCob+=Round(Cta_Tarj->(Debe-Haber),2)
       case Cta_Tarj->CodInt==8 // otros gastos
          xOtrosGastos+=Round(Cta_Tarj->(Debe-Haber),2)
          xSaldo+= Round(Cta_Tarj->(Debe-Haber),2) //revisar 3/1/95
       case Cta_Tarj->CodInt==12 // descuentos
          xSaldo-= Round(Cta_tarj->(Haber-Debe),2)
          xDescuAcu+= Round(Cta_tarj->(Haber-Debe),2)
       case Cta_Tarj->CodInt==13 // ajuste
          xAjuste+= Round(Cta_tarj->(Debe-Haber),2)
          xSaldo+= Round(Cta_tarj->(Debe-Haber),2)
       EndCase
       Cta_Tarj->(dbSkip())
   EndDo
   xDias:= 0
   if Round(xSaldo,2)>0 .and. date()>dVencAnt
      xdias:= xfecseven-xUltPago
      xInteres+= Round(xSaldo*(dTasa*xdias),2)
   endif
   dSaldoAlDia:= Round(liquida->sald_act-dPagosAcu+xInteres+xOtrosGastos-xDescuAcu+xAjuste,2)
   dano:= liquida->ano
   dmes:= liquida->mes
   dmes++
   if dmes>12
      dmes:= 1
      dano++
   endif
   xSaldoaHoy:= ttotimp+dSaldoAlDia
endif
Return

Function verCredito(xDni)
local lcred,crta:= .f.,crta1,crta2,aStr:= {},cc:= {},scr:= saveScreen()
if xDni>0
   //ver creditos
   lcred:= ""
   crta:= .f.
   crta1:= mae_Cred->(cmpReturn(xDni,,1,.f.))
   // me fijo por garante
   crta2:= mae_Cred->(cmpReturn(xDni,,2,.f.))
   if crta1 .or. crta2
      //existen credito personales
      if crta1
         mae_Cred->(cmpReturn(xDni,,1,.f.))
         mae_cred->(ordSetFocus(1))
         While mae_cred->(!Eof()) .and. mae_Cred->codSolic==xDni
            if mae_Cred->propio$"S "
               if en_ajc(mae_cred->codop,mae_cred->nrocred)
                  if empty(caj_cred->cancela) .or. caj_cred->cancela>=xfecseven
                     aAdd(cc,{mae_cred->codop,mae_Cred->nrocred})
                     crta:= .t.
                  endif
               else
                  if mae_cred->cuotAdeu>0 .or. feccancela() >= xfecseven
                     aAdd(cc,{mae_cred->codop,mae_Cred->nrocred})
                     crta:= .t.
                  endif
               endif
            endif
            mae_Cred->(dbSkip())
         EndDo
      endif
      if crta2
         mae_Cred->(cmpReturn(xDni,,2,.f.))
         mae_cred->(ordSetFocus(2))
         While mae_cred->(!Eof()) .and. mae_Cred->codGara==xDni
            if mae_Cred->propio$"S "
               if en_ajc(mae_cred->codop,mae_cred->nrocred)
                  if empty(caj_cred->cancela) .or. caj_cred->cancela>=xfecseven
                     aAdd(cc,{mae_cred->codop,mae_Cred->nrocred})
                     crta:= .t.
                  endif
               else
                  if mae_cred->cuotAdeu>0 .or. feccancela() >= xfecseven
                     aAdd(cc,{mae_cred->codop,mae_Cred->nrocred})
                     crta:= .t.
                  endif
               endif
            endif
            mae_Cred->(dbSkip())
         EndDo
      endif
   endif
endif
restore Screen From Scr
Return cc

Function feccancela()
local rta:= ctod('')
if mae_cred->cuotAdeu==0
   if !empty(mae_Cred->cancelado)
      rta:= mae_Cred->cancelado
   else
      cta_cte->(dbSeek(mae_cred->(codop+str(nrocred+1,10)),.t.))
      cta_Cte->(dbskip(-1))
      if cta_cte->(CODOP+STR(NROCRED,10)) == mae_Cred->(CODOP+STR(NROCRED,10))
         rta:= cta_cte->fecalt
      endif
   endif
endif
return rta

*****************
Function en_AJC(cod,cre)
Return CAJ_Cred->(cmpReturn(COD+STR(CRE,10),,1,.f.))

Function en_AJT(titu,fec,xtarj)
local rta:= .f.
local btarj
btarj:= {|| !PROPIO$NOPROPIO}
ifnil(@fec,myDate())
CAJ_Tarj->(ordSetFocus(1))
CAJ_Tarj->(cmpReturn(titu+1,,1,.t.))
CAJ_Tarj->(dbSkip(-1))
if CAJ_Tarj->titular==titu
   rta:= .t.
   if !empty(caj_Tarj->cancela)
      if xtarj<>nil
         if val(substr(caj_tarj->ntarj,4,2))<50
	    //si la que fue a legales es 00 o 01 etc
	    if val(substr(xtarj,4,2))>=50
	       //y la que estoy controlando es 50 0 51 etc
	       //entonces no esta en legales
	       rta:= .f.
	    endif	 
	 else
            if val(substr(caj_tarj->ntarj,4,2))<val(substr(xtarj,4,2))
	       rta:= .f.
	    endif	 
	 endif                  
      endif	
   endif
else
   //mando al eof()
   caj_tarj->(dbGoto(lastrec()+1))
endif
Return rta

