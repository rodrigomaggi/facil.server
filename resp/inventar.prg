#include "print.ch"

Procedure Main(t)

cls

_sourcedbf:= '/datos'
if !empty(getenv('SDBF'))
    _sourcedbf:= alltrim(getenv('SDBF'))
endif

carred(.f.)

plaser:= GetPRN("LASER")
if upper(alltrim(lnetname()))$"^:10.0^:13.0^:14.0^"
   pLaser:= "hp1600" //"/datos/sistema/spooler/"
   pFacturas:= "hp1600" //"/datos/sistema/spooler/"
   pCreditos:= "hp1600" //"/datos/sistema/spooler/"
endif
if upper(alltrim(lnetname()))$"^:11.0^:15.0^"
   pLaser:= "xerox3125"
   pFacturas:= "xerox3125" 
   pCreditos:= "xerox3125" 
endif

prndef(plaser)

nRecu(5,5,14,70,"INVENTARIOS")
l1:= " "
l2:= " "
l3:= " "
l4:= " "
xmoneda:= "A"
fechatope:= date()
@ 8,6 Say "Fecha:" Get fechatope
@ 9,6 Say "Creditos Act:" Get l1 Picture "!" valid l1$"SN"
@10,6 Say "         Leg:" Get l2 Picture "!" valid l2$"SN"
@11,6 Say "Tarjetas Act:" Get l3 Picture "!" valid l3$"SN"
@12,6 Say "         Leg:" Get l4 Picture "!" valid l4$"SN"
@13,6 Say "Moneda (PDA):" Get xmoneda Picture "!" valid xmoneda$"PDA"
Read
if lastkey()==27 .or. l1+l2+l3+l4=="NNNN"
   return
endif
vdetalla:= confirm("Detallado",{"No","Si"})==2
if lastkey()==27
   return
endif
banco:= .f.
vimpresora:= confirm("Por Impresora",{"No","Si","Archivo"})
if vimpresora==2
   vImpresora:= .t.
else
   if vImpresora==3
      banco:= .t.
      vImpresora:= .t.
   else
      vImpresora:= .f.
   endif
endif
if lastkey()==27
   return
endif
Select Secretar
dbgotop()
dbSkip(5)

/*
si pido hasta el 31 de mayo
no informo los cupones de primer vencimiento junio... 
es decir que se cargaron con fecha 22 de abril en adelante
y quito los intereses de los cupones que entran junio

si pido hasta el 3 de junio
no informo los cupones de primer vencimiento julio...
es decir que se cargaron a partir del 22 de mayo en adelante
y quito los intereses de los cupones que entran en julio
*/

Select Cierres
Set Order To 1
dbseek(str(year(fechatope),4)+str(month(fechatope),2),.f.)
dbskip(-1)
xxcierre:= cierres->feccierre
dbskip(2)
xxTope:= cierres->(str(ano)+str(mes))


/*
Select Cierres
Set Order To 2
dBSeek(fechatope,.t.)
dbskip(-2)
xxcierre:= cierres->feccierre
dbSkip(3)
xxTope:= cierres->(str(ano)+str(mes))
*/
error("en Tarjetas, no se incluyen intereses a partir de "+xxtope+" inclusive")
Error("en tarjeta no se incluyen cupones a partir de "+dtoc(xxcierre+1),"inclusive")
if t<>nil
   xxdni:= val(t)
else
   xxdni:= 0
endif

if banco
   StartPrn(!vimpresora,4)
else
   StartPrn(!vimpresora,1)
endif
if l1=="S"
   Inven()
endif
if l2=="S"
   JudInven()
endif
if l3=="S"
   tInven()
endif
if l4=="S"
   tJInven()
endif

if banco
   EndPrn(1, .f.,,,,'/datos/sistema/bcra'+dtos(fechatope),.t.)
else
   EndPrn()
endif
Return

Function getempjub(x)
local rta:= "EMPLEADO"
if x>0
   if empresas->(cmpreturn(x,,1,.f.))
      if empresas->rubro==3
         rta:= "JUBILADO"
      endif
   endif
endif
Return rta


Procedure Inven()
local rta:= 0
local saldacum:= 0
local h:= 1
local par:= .f.
avto:= {}
stope:= round(1201531.10,2)
Select mae_cred
dbsetorder(0)
Go bottom
While !Bof()
   if propio$"S "
      if xmoneda<>"A"
         mae_oper->(dbSeek(mae_cred->codop,.f.))
         if mae_oper->moneda==2
            xok:= xmoneda=="D"
         else
            xok:= xmoneda=="P"
         endif
      else
         xok:= .t.
      endif
      if mae_cred->codop$"^NP ^NH ^LP ^LR ^"
         xok:= .f.
      endif
      if xok
         intvenc:= 0
         if Caj_Cred->(dbSeek(mae_Cred->(CODOP+STR(NROCRED)),.f.))
            if Caj_cred->fecha<=fechatope
               xok:= .f. //en extrajudicial antes del cierre
            endif
            if (!Empty(Caj_Cred->Cancela) .and. Caj_cred->Cancela<=fechatope)
               xok:= .f. //cancelado antes del cierre
            elseif (!Empty(Caj_Cred->Fec2) .and. Caj_cred->Fec2<=fechatope)
               xok:= .f. //en juicio antes del cierre
            elseif (!Empty(Caj_Cred->Fec3) .and. Caj_cred->Fec3<=fechatope)
               xok:= .f. //en incobrable antes del cierre
            endif
         endif
         if xok
            rta:= CredSaldo(codop,nrocred,.f.)
         else
            rta:= 0
         endif
      else
         rta:= 0
      endif
      Select mae_cred
      if round(rta,2)>0.01
         if stope>0
            xdife:= round(stope-saldacum,2)
            if abs(rta-xdife)<10
               rta:= xdife
            endif
         endif
         if stope==0 .or. round(saldacum+rta,2)<=round(stope,2)
            if !par
               setCourier(.t.,12)
               titinvent(@h)
               setCourier(.t.,22)
            endif
            if vdetalla
               mae_cli->(dbSeek(mae_cred->codsolic,.f.))
               if par
                  ?? " � ",codop,nrocred,mae_cli->nombre,str(rta,10,2) //,str(intvenc,10,2)
               else
                  ? "    ",codop,nrocred,mae_cli->nombre,str(rta,10,2) //,str(intvenc,10,2)
               endif
            endif
            par:= !par
            saldacum+= rta
            SAY("CREDITOS ACTIVOS:"+str(saldacum,12,2),20, 5)
            if stope>0
               if round(saldacum,2)>=round(stope,2)
                  exit
               endif
            endif
         endif
      endif
   endif
   dbSkip(-1)
   work()
EndDo
setCourier(.t.,12)
?
? "     TOTAL GENERAL:",str(saldacum,12,2)
/*
xtotint:= 0
For iii:= 1 to len(aVto)
   ? aVto[iii,1],aVto[iii,2],aVto[iii,3]
   xtotint+= aVto[iii,3]
endFor
? "   INTERES VENCIDO:",str(xtotint,12,2)
*/
if vdetalla
   eject
endif
Return

Function TitInvent(h)
if h==1 .or. prow()>55
   if h>1
      eject
   endif
   ? "     FACIL S.A.                                       HOJA N�",Str(h,4)
   ?
   ? "                   INVENTARIO DE CREDITOS ACTIVOS AL",fechatope
   ?
   setCourier(.t.,22)
   ? "     컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴    컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴"
   ? "       CREDITO      TITULAR                                       SALDO      CREDITO      TITULAR                                       SALDO"
   ? "     컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴    컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴"
   setCourier(.t.,12)
   h++
endif
Return


Procedure JUDInven()
local rta:= 0
local saldacum:= 0
local saldacumej:= 0
local h:= 1
local par:= .f.
stope:= 0 //round(698238.64,2)
avto:= {}
Select gastoscr
set order to 2
select infabog
index on codop+str(nrocredito) to xxx for !empty(nrosecreta)
Select mae_cred
dbSetOrder(0)
Go bottom
While !Bof()
   IF Propio$"S "
      if xmoneda<>"A"
         mae_oper->(dbSeek(mae_cred->codop,.f.))
         if mae_oper->moneda==2
            xok:= xmoneda=="D"
         else
            xok:= xmoneda=="P"
         endif
      else
         xok:= .t.
      endif
      if mae_cred->codop$"^NP ^NH ^LP ^LR ^"
         xok:= .f.
      endif
      if xok
         intvenc:= 0
         if Caj_Cred->(dbSeek(mae_Cred->(CODOP+STR(NROCRED)),.f.)) ;
            .AND. Caj_cred->fecha<=fechatope ;
            .AND. (!Empty(Caj_Cred->Fec2) .and. Caj_cred->Fec2<=fechatope) ;
            .AND. (Empty(Caj_Cred->Fec3) .or. Caj_cred->Fec3>fechatope) ;
            .AND. (Empty(Caj_Cred->Cancela) .or. Caj_cred->Cancela>fechatope)

            rta:= CredSaldo(codop,nrocred,.t.)
         else
            rta:= 0
         endif
      else
         rta:= 0
      endif
      Select mae_cred
      if round(rta,2)>0.01
         if stope>0
            xdife:= round(stope-saldacum,2)
            if abs(rta-xdife)<10
               rta:= xdife
            endif
         endif
         if stope==0 .or. round(saldacum+rta,2)<=round(stope,2)
            Select mae_cred
            JUDtitinvent(@h)
            xsecret:= GetJuzgado(mae_cred->(codop+str(nrocred)))
            if vdetalla
               mae_cli->(dbSeek(mae_cred->codsolic,.f.))
               setcomp(.t.)
               ? "    ",codop,nrocred,mae_cli->nombre,str(rta,10,2)
               if xsecret <> nil
                  ?? "",max(min(caj_cred->fec2,fechatope),caj_cred->fecha)
                  ?? "",xsecret
               endif
               setcomp(.f.)
            endif
            if xsecret <> nil
               saldacum+= rta
            else
               saldacumej+= rta
            endif
            SAY("CREDITOS LEGALES:"+str(saldacum,12,2)+"  CREDITOS EX.JUD:"+str(saldacumej,12,2),21, 5)
            if stope>0
               if round(saldacum,2)>=round(stope,2)
                  exit
               endif
            endif
         endif
      endif
   endif
   dbSkip(-1)
   work()
EndDo
?
? "     TOTAL EN JUDICIALES:",str(saldacum,12,2)
? "     TOTAL EN EXT.JUDIC.:",str(saldacumej,12,2)
? "           TOTAL GENERAL:",str(saldacum+saldacumej,12,2)
if vdetalla
   eject
endif
Return

Function JUDTitInvent(h)
if h==1 .or. prow()>55
   if h>1
      eject
   endif
   ? "     FACIL S.A.                                       HOJA N�",Str(h,4)
   ?
   ? "          INVENTARIO DE CREDITOS EN DEPARTAMENTO LEGALES AL",fechatope
   ?
   setComp(.t.)
   ? "     컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴�"
   ? "       CREDITO      TITULAR                                       SALDO  FECHA  JUZGADO"
   ? "     컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴"
   setComp(.f.)
   h++
endif
Return


Function CredSaldo(cod,cred,enjud)
local mSald:= 0
local mLSald:= 0
local barg
local dfound
local xpos
intvenc:= 0
select cta_cte
set order to 1
barg=cod+str(cred,10)
dfound=dbSeek(barg,.f.)
if !dfound
    return 0
endif
mSald:=0
mLSald:= 0
while !EOF() .and. codop+str(nrocred)==barg
   if fecalt<=fechatope
      if codint=1                            //monto doc
         if enjud
            mlsald+= mae_cred->capital
            //mlsald+= debe-haber
         else
            mlsald+= mae_cred->capital
         endif
      endif
      if codint=2                            //2 - pagos
         mlsald+=debe-haber
      endif
   endif
   dbskip()
enddo

if enjud
   /*
   gastoscr->(dbSeek(barg+dtos(caj_cred->fec2),.t.))
   while gastoscr->(!eof() .and. codop+str(nrocred)==barg .and. fecha<=fechatope)
      mlsald += gastoscr->monto
      gastoscr->(dbSkip())
   enddo
   */
endif

if mlsald<0
   mlsald:= 0
endif
return mlSald

Procedure TInven()
local rta:= 0
local saldacum:= 0
local h:= 1
local par:= .f.
local stope:= round(140000.00,2)
Select tarjetas
if xxdni>0
   dbSetOrder(1)
   dbseek(xxdni,.f.)
else
   dbSetOrder(0)
   Go top
endif
While !Eof()
   if dni==titular
      if Caj_Tarj->(dbSeek(tarjetas->titular,.f.)) .AND. Caj_tarj->fecha<=fechatope
         rta:= 0
      else
         rta:= TarjSaldo(titular)
      endif
      Select tarjetas
      if round(rta,2)>0.01
         if stope>0
            xdife:= round(stope-saldacum,2)
            if abs(rta-xdife)<10
               rta:= xdife
            endif
         endif
         if stope==0 .or. round(saldacum+rta,2)<=round(stope,2)
	    if !banco
               if !par
                  setCourier(.t.,12)
                  ttitinvent(@h)
                  setCourier(.t.,22)
               endif
               if vdetalla
                  mae_cli->(dbSeek(tarjetas->titular,.f.))
                  if par
                     ?? " � ",NTARJ,mae_cli->nombre,str(rta,10,2)
                  else
                     ? "    ",NTARJ,mae_cli->nombre,str(rta,10,2)
                  endif
               endif
	    else
               if vdetalla
                  mae_cli->(dbSeek(tarjetas->titular,.f.))
                  ? "    ",NTARJ,mae_cli->codigo,mae_cli->nombre,getempjub(MAE_CLI->EMPRECOD),1,str(rta,10,2)
               endif
	    endif
            par:= !par
            saldacum+= rta
            SAY("TARJETAS ACTIVAS:"+str(saldacum,12,2),22, 5)
            if stope>0
               if round(saldacum,2)>=round(stope,2)
                  exit
               endif
            endif
         endif
      endif
   endif
   if xxdni>0
      exit
   else
      dbSkip()
      work()
   endif
EndDo
if !banco
   setCourier(.t.,12)
   ?
   ? "     TOTAL GENERAL:",str(saldacum,12,2)
   if vdetalla
      eject
   endif
endif
Return

Function tTitInvent(h)
if h==1 .or. prow()>55
   if h>1
      eject
   endif
   ? "     FACIL S.A.                                       HOJA N�",Str(h,4)
   ?
   ? "                   INVENTARIO DE TARJETAS ACTIVAS AL",fechatope
   ?
   setCourier(.t.,22)
   ? "     컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴�    컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴�"
   ? "       TARJETA           TITULAR                                       SALDO      TARJETA           TITULAR                                       SALDO"
   ? "     컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴�    컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴�"
   setCourier(.t.,12)
   h++
endif
Return


Function TarjSaldo(titu)
local mSald:= 0
local barg
local dfound
select cupones
set order to 2
select cup_item
set order to 2
select cta_tarj
set order to 1
barg=str(titu,8)
dfound=dbSeek(barg,.f.)
if !dfound
    return 0
endif
mcupdolar:= 0
mcuppesos:= 0
mpagos:= 0
mSald:=0
while !EOF() .and. titular==titu .and. fecmov<=fechatope+10
   if fecalt<=fechatope
      if codint==1 .and. fecalt<=xxcierre
         if cupones->(dbSeek(cta_tarj->cupon,.f.))
	    /*
	    xcta:= 0
	    if cup_item->(dbSeek(str(cta_tarj->cupon),.f.))
	       while cup_item->(!eof() .and. nrocupon==cta_tarj->cupon)
	          if cup_item->(str(ano)+str(mes))<xxtope
		     xcta++
		  endif
	          cup_item->(dbskip())
	       enddo 
	    endif
	    montocup:= cupones->impcuota*xcta
	    */
	    
	    montocup:= capcup(cta_tarj->cupon)
	    
            if cupones->moneda=="D"
               mcupdolar+= montocup
            else
               mcuppesos+= montocup
            endif
            msald+= montocup
	    if xxdni>0
	       ? cta_tarj->cupon,str(montocup,10,2)
	    endif
	    
	    /*
            if empty(cupones->plan)
               //plan de comercio
               if cupones->moneda=="D"
                  mcupdolar+=debe-haber
               else
                  mcuppesos+=debe-haber
               endif
               msald+=debe-haber
            else
               //plan con interes operaciones 3000, etc
               if cupones->moneda=="D"
                  mcupdolar+=debe-haber
               else
                  mcuppesos+=debe-haber
               endif
               msald+=debe-haber
               //if cup_item->(dbSeek(str(cta_tarj->cupon)+xxtope,.f.))
                  ctas:= cupones->cuotas //-cup_item->cuota
                  CapCuo:=cupones->(impcuota/(1+comision))
                  xInteres:=(cupones->ImpCuota-CapCuo)/(1.21)
                  xIvaInt:=xInteres*.21
                  if cupones->moneda=="D"
                     mcupdolar-=((xInteres+xIvaInt)*ctas)
                  else
                     mcuppesos-=((xInteres+xIvaInt)*ctas)
                  endif
                  msald-=((xInteres+xIvaInt)*ctas)
               //endif
            endif
	    */
         endif
      else
         if codint==2 .or. codint==10 .or. codint==12
            msald+=debe-haber
            mpagos+=haber-debe
	    if xxdni>0
	       ? cta_tarj->nrorec,space(10),str(haber-debe,10,2)
	    endif
         endif
      endif
   endif
   dbskip()
enddo
if xxdni>0
   ? "saldo",str(msald,10,2)
endif
if msald<0
   msald:= 0
endif
mpsald:= 0
mdsald:= 0
if mSald>0
   if mpagos > mcuppesos
      mpagos -= mcuppesos
      mPSald := 0
   else
      mPSald := mcuppesos - mpagos
      mpagos := 0
   endif
   if mpagos > mcupdolar
      mpagos -= mcupdolar
      mDSald := 0
   else
      mDSald := mcupdolar - mpagos
      mpagos := 0
   endif
endif
if xmoneda=="D"
   msald:= mdsald
endif
if xmoneda=="P"
   msald:= mpsald
endif
return mSald

Procedure capcup(dNroCupon)
local rta:= 0 //aca tomo el capital del cupon y le resto el interes futuro >= xxtope
local msubtot
local mtotal
local mcomision
local manticli
local auxi
local xsuma

   do case
   case "^"+alltrim(str(cupones->comercio))+"^"$"^98^99^100^101^103^106^"
      msubtot:=cupones->total
      mtotal=msubtot/(1+(cupones->comision/100))
      mcomision=msubtot-mtotal
   case cupones->comercio==3000 .or. cupones->comercio==3001
      if cupones->plan<>"MAR"
         if cupones->fecalt>ctod("21/01/2005") .and. cupones->fecalt<=ctod("31/01/2012")
            msubtot=cupones->total
            mtotal=msubtot/(1+cupones->comision)
            mcomision=round((msubtot-mtotal),2)
            manticli:= mcomision
            if cupones->fecalt>ctod("12/11/2007")
               mtotal:= int(cupones->total-(mcomision*0.70))
	    else   
               mtotal:= int(cupones->total-(mcomision/2))
	    endif   
            if cupones->fecalt>=ctod("26/09/2006")
               //redondear el capital de 5 en 5
               auxi:= val(substr(str(mtotal,10,2),7,1))
               do case
               case auxi==0
                  xsuma:= 0
               case auxi==1
                  xsuma:= -1
               case auxi==2
                  xsuma:= -2
               case auxi==3
                  xsuma:= 2
               case auxi==4
                  xsuma:= 1
               case auxi==5
                  xsuma:= 0
               case auxi==6
                  xsuma:= -1
               case auxi==7
                  xsuma:= -2
               case auxi==8
                  xsuma:= 2
               case auxi==9
                  xsuma:= 1
               endcase
            else
               xsuma:= 0
            endif
            mtotal+= xsuma
            mcomision= round(msubtot-mtotal,2)
         else
            msubtot=cupones->total
            mtotal=msubtot/(1+cupones->comision)
            mcomision=msubtot-mtotal
         endif
      else
         msubtot=cupones->total
         mtotal=0
         mcomision=msubtot
      endif
   otherwise
      mcomision:= cupones->total-cupones->montobase
      mtotal:= cupones->montobase
   endcase
   /*
   ? "       Capital:",str(mtotal,10,2)
   ? "       Interes:",str(mcomision,10,2)
   */
   rta:= round(mtotal+mcomision,2)
   if mcomision<>0
      tcap:= 0
      tint:= 0
      //mostrar el devengamiento
      /*
      ? "Devengamiento"
      ? "Periodo Ct    Capital    Interes"
      ? "컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴"
      */
      if cupones->coddev==1
         Cup_Item->(CmpReturn(Str(dNroCupon,8),,2,.f.))
         Cup_Item->(ordSetFocus(2))
         While Cup_Item->(!Eof() .and. nrocupon==dNroCupon)
            //? Cup_item->mes,Cup_item->ano,Cup_item->cuota
            if cupones->impcuota<=mtotal
               cCap:= cupones->impcuota
            else
               cCap:= mtotal
            endif
            cInt:= cupones->impcuota-cCap
            //?? "",str(cCap,10,2),str(cInt,10,2)
            tCap+= cCap
            tInt+= cInt
            mTotal-= cCap
	    if cup_item->(str(ano)+str(mes))>=xxtope
	       rta-= cInt
	    endif
            Cup_Item->(dbSkip())
         EndDo
      else
         cCap:= mTotal/cupones->cuotas
         cInt:= cupones->impcuota-cCap
         Cup_Item->(CmpReturn(Str(dNroCupon,8),,2,.f.))
         Cup_Item->(ordSetFocus(2))
         While Cup_Item->(!Eof() .and. nrocupon==dNroCupon)
            //? Cup_item->mes,Cup_item->ano,Cup_item->cuota
            //?? "",str(cCap,10,2),str(cInt,10,2)
            tCap+= cCap
            tInt+= cInt
            mTotal-= cCap
	    if cup_item->(str(ano)+str(mes))>=xxtope
	       rta-= cInt
	    endif
            Cup_Item->(dbSkip())
         EndDo
      endif
      //? "    Total:",str(tCap,10,2),str(tInt,10,2)
   endif

return rta

Procedure tjInven()
local rta:= 0
local saldacum:= 0
local saldacumej:= 0
local h:= 1
local par:= .f.
local stope:= 0 //round(406672.25,2)
select gastostr
set order to 2
select infabog
index on tarjeta to xxx for !empty(nrosecreta)
Select caj_tarj
index on fecha to ppp for fecha<=fechatope .and. (Empty(Caj_Tarj->Cancela) .or. Caj_Tarj->Cancela>fechatope) .and. (Empty(Caj_Tarj->Fec3) .or. Caj_Tarj->Fec3>fechatope) //.AND. (!Empty(Caj_Tarj->Fec2) .and. Caj_Tarj->Fec2<=fechatope)
if xxdni>0
   locate for titular==xxdni
   if !found()
      return
   endif
else
   Go bottom
endif
While !Bof()
   select tarjetas
   set order to 1
   tarjetas->(dbSeek(caj_tarj->titular))
   rta:= tjTarjSaldo(titular)
   Select tarjetas
   if round(rta,2)>0.01
      if stope>0
         xdife:= round(stope-saldacum,2)
         if abs(rta-xdife)<10
            rta:= xdife
         endif
      endif
      if stope==0 .or. round(saldacum+rta,2)<=round(stope,2)
         if !banco
            tjtitinvent(@h)
         endif	    
         xsecret:= TGetJuzgado(tarjetas->ntarj)
         if vdetalla
            mae_cli->(dbSeek(tarjetas->titular,.f.))
	    if !banco
               SetComp(.t.)
               ? "    ",NTARJ,mae_cli->nombre,str(rta,10,2)
               if xsecret <> nil
                  ?? "",max(min(caj_tarj->fec2,fechatope),caj_tarj->fecha)
                  ?? "",xsecret
               endif
               SetComp(.f.)
	    else
   	       ///
	       nsit:= 2
               ? "    ",NTARJ,mae_cli->codigo,mae_cli->nombre,getempjub(MAE_CLI->EMPRECOD),NSIT,str(rta,10,2)
	       ////
	    endif
         endif
         if xsecret <> nil
            saldacum+= rta
         else
            saldacumej+= rta
         endif
         SAY("TARJETAS LEGALES:"+str(saldacum,12,2)+"  TARJETAS EXT.JUD.:"+str(saldacumej,12,2),23, 5)
         if stope>0
            if round(saldacum,2)>=round(stope,2)
               exit
            endif
         endif
      endif
   endif
   select caj_tarj
   if xxdni>0
      exit
   else
      dbSkip(-1)
      work()
   endif
EndDo
if !banco
   ?
   ? "     TOTAL EN JUDICIALES:",str(saldacum,12,2)
   ? "     TOTAL EN EXT.JUDIC.:",str(saldacumej,12,2)
   ? "           TOTAL GENERAL:",str(saldacum+saldacumej,12,2)
   if vdetalla
      eject
   endif
endif
Return

Function tjTitInvent(h)
if h==1 .or. prow()>55
   if h>1
      eject
   endif
   ? "     FACIL S.A.                                       HOJA N�",Str(h,4)
   ?
   ? "                INVENTARIO DE TARJETAS EN LEGALES AL",fechatope
   ?
   SetComp(.t.)
   ? "     컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴"
   ? "       TARJETA           TITULAR                                       SALDO  FECHA  JUZGADO"
   ? "     컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴"
   SetComp(.f.)
   h++
endif
Return


Function tjTarjSaldo(titu)
local mSald:= 0
local mLSald:= 0
local barg
local dfound
local saldoini:= TarjSaldo(titu)
if caj_tarj->abogado==4 .or. caj_tarj->abogado==5 .or. caj_tarj->abogado==0
   return saldoini
endif
select aj_tarj
set order to 1
barg=str(titu,8)
dfound=dbSeek(barg,.f.)
if !dfound
    return 0
endif
mSald:= 0
mlSald:= saldoini
while !EOF() .and. titular==titu
   if fecmov<=fechatope
      //if str(codint,2)$"^ 2^ 1"
      if str(codint,2)$"^ 2^ 4^"      
         if xxdni>0
	    ? padr("B"+str(sucursal,1)+"-"+alltrim(str(recibo,8)),10),str(haber-debe,10,2)
	 endif
         mlsald+=debe-haber
      endif
      msald+=debe-haber
   endif
   dbskip()
enddo
/*
gastostr->(dbSeek(str(titu,8)+dtos(caj_tarj->fec2),.t.))
while gastostr->(!eof() .and. titular==titu .and. fecha<=fechatope)
   mlsald+= gastostr->monto
   gastostr->(dbSkip())
enddo
*/
if xxdni>0
   ? "msald",str(msald,10,2),"mlsald",str(mlsald,10,2)
endif
if msald<>0
   msald:= max(mlSald,0)
endif
return mSald

Procedure GetJuzgado(xbuscar)
   local rta:= nil
   if !empty(caj_cred->fec3) .and. caj_cred->fec3 <= fechatope
      rta:= "INCOBRABLE"
   else
      rta:= secretar->SECRETARIA
      infabog->(dbSetOrder(1))
      if infabog->(dbSeek(xbuscar,.f.))
         SECRETAR->(cmpReturn(infabog->nrosecreta,,1,.f.))
         rta:= secretar->SECRETARIA
      endif
   endif
Return rta

Procedure tGetJuzgado(xbuscar)
   local rta:= nil
   if !empty(caj_tarj->fec3) .and. caj_tarj->fec3 <= fechatope
      rta:= "INCOBRABLE"
   else
      rta:= secretar->SECRETARIA
      infabog->(dbSetOrder(1))
      if infabog->(dbSeek(xbuscar,.f.))
         SECRETAR->(cmpReturn(infabog->nrosecreta,,1,.f.))
         rta:= secretar->SECRETARIA
      endif
   endif
Return rta

