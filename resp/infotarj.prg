#include "error.ch"
#INCLUDE "inkey.ch"
#INCLUDE "print.ch"

Procedure main()
_sourcedbf:= '/datos'
if !empty(getenv('SDBF'))
    _sourcedbf:= alltrim(getenv('SDBF'))
endif

carred(.f.)
plaser:= GetPRN("LASER")
prndef(plaser)
nRecu(5,5,10,70)
xper:= fstday(mydate())-1
xfc:= ctod("")
cierres->(dbsetorder(1))
cierres->(dbseek(str(year(xper),4)+str(month(xper),2),.f.))
//cierres->(dbskip(1))
xfc:= cierres->feccierre
@ 6,6 Say "Fecha Cierre:" Get xfc
read
if lastkey()==27
   return
endif
auxntx:= getnomdbfaux("modi",".ntx")
select modibole
index on ntarj+dtos(fecmod)+horamod to (auxntx) for fecmod<=xfc
estatarj()
return

function estatarj()
// ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ¿
// ³            LEGALES     ACTIVOS³
// ³ BOLETINÚÄÄÄÄÄÄÄÄÄÄÄÄÄ¿ÚÄÄÄÄÄÄ¿³
// ³ ÚÄÄÄÄÄÄÅÄÄÄÄÄÄ¿BBBBBB³³NNNNNN³³
// ³ ³AAAAAA³AAABBB³      ³ÀÄÄÄÄÄÄÙ³
// ³ÚÅÄÄÄÄÄÄÅÄÄÄÄÄÄÅ¿     ³        ³
// ³³³AAACCC³ABCABC³³     ³        ³
// ³³ÀÄÄÄÄÄÄÅÄÄÄÄÄÄÙ³     ³        ³
// ³³ CCCCCC³BBBCCC ³     ³        ³
// ³³       ÀÄÄÄÄÄÄÄÅÄÄÄÄÄÙ        ³
// ³ÀÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÙ              ³
// ³VENCIDAS                       ³
// ÀÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÙ
local ;
tAAAAAA:= 0,;
tBBBBBB:= 0,;
tCCCCCC:= 0,;
tAAABBB:= 0,;
tAAACCC:= 0,;
tBBBCCC:= 0,;
tABCABC:= 0,;
tNNNNNN:= 0,;
aAAAAAA:= 0,;
aBBBBBB:= 0,;
aCCCCCC:= 0,;
aAAABBB:= 0,;
aAAACCC:= 0,;
aBBBCCC:= 0,;
aABCABC:= 0,;
aNNNNNN:= 0,;
cancleg:= 0,;
incob  := 0,;
exjudi := 0,;
judi   := 0,;
exfama := 0,;
tottitu:= 0,;
totadi := 0,;
totbole:= 0

Select Tarjetas
go top
tAAAAAA:= 0
tBBBBBB:= 0
tCCCCCC:= 0
tAAABBB:= 0
tAAACCC:= 0
tBBBCCC:= 0
tABCABC:= 0
tNNNNNN:= 0
aAAAAAA:= 0
aBBBBBB:= 0
aCCCCCC:= 0
aAAABBB:= 0
aAAACCC:= 0
aBBBCCC:= 0
aABCABC:= 0
aNNNNNN:= 0
cancleg:= 0
incob  := 0
exjudi := 0
judi   := 0
exfama := 0
xreact2judi:= 0
xjudi2react:= 0
aTitu:= {}
aAdi:= {}

gastosa  := 0
gastosl  := 0
comicoma := 0
comicoml := 0
comi3000a:= 0
comi3000l:= 0
capcoml  := 0
cap3000l := 0
capcoma  := 0
cap3000a := 0

cupones->(dbsetorder(2))
xdetalle:= confirm("imprime listado detallado",{"No","Si"})==2
aStru:= {}
aAdd(aStru,{"TA","C",1,0})
aAdd(aStru,{"DNI","N",8,0})
aAdd(aStru,{"REC","N",7,0})
aAdd(aStru,{"BOLE","L",1,0})
aAdd(aStru,{"JUDI","L",1,0})
aAdd(aStru,{"VENC","L",1,0})
aAdd(aStru,{"GASTOS","N",10,2})
aAdd(aStru,{"COMI3000","N",10,2})
aAdd(aStru,{"COMICOM","N",10,2})
aAdd(aStru,{"CAP3000","N",10,2})
aAdd(aStru,{"CAPCOM","N",10,2})
tmpdbf:= getnomdbfaux("INF")
dbcreate(tmpdbf,astru)
nuse(tmpdbf,{},.t.,.t.,,"TEMPO")
tmpntx:= getnomdbfaux("INF",".NTX")
index on ta+str(dni) to (tmpntx)
cta_tarj->(dbsetorder(1))
gastostr->(dbsetorder(2))
select tarjetas
startprn(,1)
? "TARJETAS QUE ESTAN EN LEGALES Y NO ESTAN EN BOLETIN",DATE()
? "----------------------------------------------------------------------------"
While !Eof()
   if tarjetas->fecalta<=xfc
   //lstBoletin:= {}
   sbolet:= boletin(ntarj,titular)//,,)//@lstBoletin)
   sjudi := en_ajt(titular,xfc,tarjetas->(cmpreturn(tarjetas->titular,{|| ntarj},1,.f.,.t.)))
   svenc := vencida(xfc) 
   if dni==titular
      tempo->(ndbappend())
      tempo->TA := "T"
      tempo->dni:= titular
      tempo->rec:= recno()
      tempo->bole:= sbolet
      tempo->judi:= sjudi
      tempo->venc:= svenc
      //aAdd(aTitu,{titular,tarjetas->(recno()),sbolet,sjudi,svenc})
      do case
      case sbolet .and. sjudi .and. svenc
         tABCABC++
      case sbolet .and. sjudi .and. !svenc
         tAAABBB++
      case sbolet .and. !sjudi .and. svenc
         tAAACCC++
      case sbolet .and. !sjudi .and. !svenc
         tAAAAAA++
      case !sbolet .and. sjudi .and. svenc
         tBBBCCC++
         ? tarjetas->ntarj,tarjetas->titular,tarjetas->dni
      case !sbolet .and. sjudi .and. !svenc
         tBBBBBB++
         ? tarjetas->ntarj,tarjetas->titular,tarjetas->dni,"****"
      case !sbolet .and. !sjudi .and. svenc
         tCCCCCC++
      case !sbolet .and. !sjudi .and. !svenc
         tNNNNNN++
      endcase
      //ver si no es una tarjeta reactivada
      if haj_tarj->(cmpreturn(tarjetas->titular,,1,.f.,.t.))
         if sjudi
            //tarjeta paso de reactivada a judicial
            xreact2judi++
         else
            //tarjeta paso de judicial a reactivada
            xjudi2react++
         endif
      endif
      if sjudi
         if !empty(caj_tarj->cancela) .and. caj_tarj->cancela<=xfc
            cancleg++
         else
            do case
            case !empty(caj_tarj->fec3) .and. caj_tarj->fec3<=xfc
               incob++
            case !empty(caj_tarj->fec2) .and. !empty(caj_tarj->fec1)
               if caj_tarj->fec1>=caj_tarj->fec2
                  exjudi++
               else
                  judi++
               endif
            case !empty(caj_tarj->fec2) .and. caj_tarj->fec2<=xfc
               judi++
            case !empty(caj_tarj->fec1) .and. caj_tarj->fec1<=xfc
               exjudi++
            otherwise
               exfama++
            endcase
         endif
      endif
      //INFORMACION DE GASTOS COMISIONES 3000 Y COMISIONES PARA TITULARES
      xcap3000:= 0
      xcapcom:= 0
      xcomi3000:= 0
      xcomicom:= 0
      xgastos:= 0
      if gastostr->(dbseek(str(tarjetas->titular),.f.))
         //ojo estos son los gastos judiciales
         while gastostr->(!eof() .and. titular==tarjetas->titular)
	    if gastostr->fecha<=xfc
               xgastos+= gastostr->monto
	    endif
            gastostr->(dbskip())
         enddo
      endif
      if cta_tarj->(dbseek(str(tarjetas->titular),.f.))
         //los gastos de emision de resumen salen de la cuenta corriente
         while cta_tarj->(!eof() .and. titular==tarjetas->titular)
	    if cta_tarj->fecmov<=xfc
             if cta_tarj->codint==8
               xgastos+= cta_tarj->(debe-haber)
             endif
             if cta_tarj->codint==1
               cupones->(dbseek(cta_tarj->cupon,.f.))
               //comisiones
               if !"^"+alltrim(str(cupones->comercio))+"^"$"^98^99^100^101^103^106^3000^3001^"
                  if empty(Cupones->Plan)
                     dTotal:=Cupones->MontoBase
                     dTotComi:=Cupones->(MontoBase*(Comision/100))
                  else
                     dTotal:=Round(Cupones->(Total/(1+comision)),2)
                     dTotComi:= 0
                  endif
                  xcomicom+= dTotComi
                  xcapcom+= dTotal
               else
                  if cupones->comercio==3000 .or. cupones->comercio==3001
                     if cupones->plan=="MAR"
                        msubtot := cupones->total
                        mtotal := 0
                     else
                        msubtot := cupones->total
                        mtotal := msubtot/(1+cupones->comision)
                     endif
                     xcomi3000 += msubtot-mtotal
                     xcap3000+= mtotal
                  else
                     if "^"+alltrim(str(cupones->comercio))+"^"$"^98^99^100^101^103^106^" //ojo 103
                        msubtot := cupones->total
                        mtotal := msubtot/(1+(cupones->comision/100))
                        xcomi3000 += msubtot-mtotal
                        xcap3000+= mtotal
                     endif
                  endif
               endif
             endif
	    endif
            cta_tarj->(dbskip())
         enddo
      endif
      tempo->gastos  := xgastos
      tempo->comi3000:= xcomi3000
      tempo->comicom := xcomicom
      tempo->cap3000:= xcap3000
      tempo->capcom := xcapcom

      if sjudi
         gastosl  += xgastos
         comicoml += xcomicom
         comi3000l+= xcomi3000
         capcoml  += xcapcom
         cap3000l += xcap3000
      else
         gastosa  += xgastos
         comicoma += xcomicom
         comi3000a+= xcomi3000
         capcoma  += xcapcom
         cap3000a += xcap3000
      endif

   else
      tempo->(ndbappend())
      tempo->TA := "A"
      tempo->dni:= dni
      tempo->rec:= recno()
      tempo->bole:= sbolet
      tempo->judi:= sjudi
      tempo->venc:= svenc
      //aAdd(aAdi,{dni,tarjetas->(recno()),sbolet,sjudi,svenc})
      do case
      case sbolet .and. sjudi .and. svenc
         aABCABC++
      case sbolet .and. sjudi .and. !svenc
         aAAABBB++
      case sbolet .and. !sjudi .and. svenc
         aAAACCC++
      case sbolet .and. !sjudi .and. !svenc
         aAAAAAA++
      case !sbolet .and. sjudi .and. svenc
         aBBBCCC++
         ? tarjetas->ntarj,tarjetas->titular,tarjetas->dni
      case !sbolet .and. sjudi .and. !svenc
         aBBBBBB++
         ? tarjetas->ntarj,tarjetas->titular,tarjetas->dni
      case !sbolet .and. !sjudi .and. svenc
         aCCCCCC++
      case !sbolet .and. !sjudi .and. !svenc
         aNNNNNN++
      endcase
   endif
   endif
   select tarjetas
   skip
   work()
enddo
eject
? "SITUACION DE TARJETAS FACIL CARD AL",date(),"CIERRE:",xfc
?
? "     TITULARES DE TARJETAS:"+STR(tAAAAAA+tBBBBBB+tCCCCCC+tAAABBB+tAAACCC+tBBBCCC+tABCABC+tNNNNNN,6,0)
? "     ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ¿"
? "     ³            LEGALES     ACTIVOS³"
? "     ³ BOLETINÚÄÄÄÄÄÄÄÄÄÄÄÄÄ¿ÚÄÄÄÄÄÄ¿³"
? "     ³ ÚÄÄÄÄÄÄÅÄÄÄÄÄÄ¿"+Str(tBBBBBB,6,0)+"³³"+Str(tNNNNNN,6,0)+"³³"
? "     ³ ³"+Str(tAAAAAA,6,0)+"³"+Str(tAAABBB,6,0)+"³      ³ÀÄÄÄÄÄÄÙ³"
? "     ³ÚÅÄÄÄÄÄÄÅÄÄÄÄÄÄÅ¿     ³        ³"
? "     ³³³"+Str(tAAACCC,6,0)+"³"+Str(tABCABC,6,0)+"³³     ³        ³"
? "     ³³ÀÄÄÄÄÄÄÅÄÄÄÄÄÄÙ³     ³        ³"
? "     ³³ "+Str(tCCCCCC,6,0)+"³"+Str(tBBBCCC,6,0)+" ³     ³        ³"
? "     ³³       ÀÄÄÄÄÄÄÄÅÄÄÄÄÄÙ        ³"
? "     ³ÀÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÙ              ³"
? "     ³VENCIDAS                       ³"
? "     ÀÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÙ"
? "     ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ¿"
? "     ³ACTIVOS            "+Str(tNNNNNN,6)+"      ³"
? "     ³LEGALES            "+Str(tAAABBB+tBBBBBB+tBBBCCC+tABCABC,6)+"      ³"
? "     ³BOLETIN            "+Str(tAAAAAA+tAAABBB+tAAACCC+tABCABC,6)+"      ³"
? "     ³VENCIDAS           "+Str(tAAACCC+tCCCCCC+tBBBCCC+tABCABC,6)+"      ³"
? "     ÀÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÙ"
?
? "     ADICIONALES DE TARJETAS:"+STR(aAAAAAA+aBBBBBB+aCCCCCC+aAAABBB+aAAACCC+aBBBCCC+aABCABC+aNNNNNN,6,0)
? "     ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ¿"
? "     ³            LEGALES     ACTIVOS³"
? "     ³ BOLETINÚÄÄÄÄÄÄÄÄÄÄÄÄÄ¿ÚÄÄÄÄÄÄ¿³"
? "     ³ ÚÄÄÄÄÄÄÅÄÄÄÄÄÄ¿"+Str(aBBBBBB,6,0)+"³³"+Str(aNNNNNN,6,0)+"³³"
? "     ³ ³"+Str(aAAAAAA,6,0)+"³"+Str(aAAABBB,6,0)+"³      ³ÀÄÄÄÄÄÄÙ³"
? "     ³ÚÅÄÄÄÄÄÄÅÄÄÄÄÄÄÅ¿     ³        ³"
? "     ³³³"+Str(aAAACCC,6,0)+"³"+Str(aABCABC,6,0)+"³³     ³        ³"
? "     ³³ÀÄÄÄÄÄÄÅÄÄÄÄÄÄÙ³     ³        ³"
? "     ³³ "+Str(aCCCCCC,6,0)+"³"+Str(aBBBCCC,6,0)+" ³     ³        ³"
? "     ³³       ÀÄÄÄÄÄÄÄÅÄÄÄÄÄÙ        ³"
? "     ³ÀÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÙ              ³"
? "     ³VENCIDAS                       ³"
? "     ÀÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÙ"
? "     ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ¿"
? "     ³ACTIVOS            "+Str(aNNNNNN,6)+"      ³"
? "     ³LEGALES            "+Str(aAAABBB+aBBBBBB+aBBBCCC+aABCABC,6)+"      ³"
? "     ³BOLETIN            "+Str(aAAAAAA+aAAABBB+aAAACCC+aABCABC,6)+"      ³"
? "     ³VENCIDAS           "+Str(aAAACCC+aCCCCCC+aBBBCCC+aABCABC,6)+"      ³"
? "     ÀÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÙ"
?
? "     TARJETAS REACTIVADAS.:",str(xjudi2react,10)
? "     REACTIVADAS A LEGALES:",str(xreact2judi,10)
?
? "     COMPOSICION DE TARJETAS EN LEGALES"
? "     ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ¿"
? "     ³CANCELADOS         "+Str(CancLeg,6)+"      ³"
? "     ³EXTRAFACIL         "+Str(exfama ,6)+"      ³"
? "     ³EXTRAJUDICIAL      "+Str(exjudi ,6)+"      ³"
? "     ³JUICIOS            "+Str(judi   ,6)+"      ³"
? "     ³INCOBRABLES        "+Str(incob  ,6)+"      ³"
? "     ³                               ³"
? "     ³TOTAL GENERAL      "+Str(CancLeg+exfama+exjudi+judi+incob  ,6)+"      ³"
? "     ÀÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÙ"
?
? "                    ACTIVOS    LEGALES"
? "         GASTOS:",str(gastosa,10,2),str(gastosl,10,2)
? "     COMIS.COM.:",str(comicoma,10,2),str(comicoml,10,2)
? "     COMIS.3000:",str(comi3000a,10,2),str(comi3000l,10,2)
? "     CAP.COM...:",str(capcoma,10,2),str(capcoml,10,2)
? "     CAP.3000..:",str(cap3000a,10,2),str(cap3000l,10,2)

aDat:= {}
cantnoact:= 0
Boletin->(dbSetOrder(1))
Boletin->(dbGoTop())
While Boletin->(!Eof())
   if !tarjetas->(cmpreturn(boletin->ntarj,,3,.f.))
      cantnoact++
   endif
   pos:= aScan(aDat,{|x| x[1]==Boletin->Codigo})
   if pos==0
      aAdd(aDat,{Boletin->Codigo,0})
      pos:= len(aDat)
   endif
   aDat[pos,2]++
   Boletin->(dbSkip())
EndDo
eject
?
? "     COMPOSICION DE BOLETIN PROTECTIVO"
aDat:= aSort(aDat,,,{|x,y| x[1] < y[1]})
tot:= 0
For pos:= 1 to len(aDat)
   ? aDat[pos,1],mot_bole->(cmpreturn(aDat[pos,1],{|| descrip},1,.f.)),str(aDat[pos,2],10)
   tot+= aDat[pos,2]
EndFor
? "                   Total:",str(tot,10)
? "                      *1:",str(cantnoact,10)
? "                         ",str(tot-cantnoact,10)
? "*1: Son plasticos que estan en boletin pero no existen mas en el arch."
? "    de tarjetas activas. Ej. un plastico extraviado y se entrega un plasti."
? "    co nuevo con un nuevo numero de tarjeta."
eject
if xdetalle
   h:= 1
   xcol:= 1
   xren:= 1
   aHoja:= {}
   for xx:= 1 to 60
      aAdd(aHoja,{"                  ","                  ","                  "})
   endfor
   sinimpri:= .f.
   Select tempo
   dbSeek("T",.f.)
   while !eof() .and. TA=="T"
      sinimpri:= .t.
      sbolet:= tempo->bole
      sjudi := tempo->judi
      svenc := tempo->venc
      tarjetas->(dbgoto(tempo->rec))
      aHoja[xren,xcol]:= Str(tempo->dni,8)+" "+str(month(tarjetas->venc),2)+"/"+right(str(year(tarjetas->venc),4),2)+" "+if(sbolet,"B",".")+if(sjudi,"L",".")+if(svenc,"V",".")
      xcol++
      if xcol>3
         xcol:= 1
         xren++
         if xren>60
            //imprimo hoja
            sinimpri:= .f.
            ? "Listado de tarjetas titulares   Hoja:",str(h++,3)
            for r:= 1 to 60
               ? "³"
               for c:= 1 to 3
                  ?? aHoja[r,c]+"³"
               endfor
            endfor
            eject
            xren:= 1
            aHoja:= {}
            for xx:= 1 to 60
               aAdd(aHoja,{"                  ","                  ","                  "})
            endfor
         endif
      endif
      tempo->(dbSkip())
   enddo
   if sinimpri
      ? "Listado de tarjetas titulares   Hoja:",str(h++,3)
      for r:= 1 to 60
         ? "³"
         for c:= 1 to 3
            ?? aHoja[r,c]+"³"
         endfor
      endfor
      eject
   endif
   sinimpri:= .f.
   h:= 1
   xcol:= 1
   xren:= 1
   aHoja:= {}
   for xx:= 1 to 60
      aAdd(aHoja,{"                  ","                  ","                  "})
   endfor
   dbSeek("A",.f.)
   while !eof() .and. TA=="A"
      sinimpri:= .t.
      sbolet:= tempo->bole
      sjudi := tempo->judi
      svenc := tempo->venc
      tarjetas->(dbgoto(tempo->rec))
      aHoja[xren,xcol]:= Str(tempo->dni,8)+" "+str(month(tarjetas->venc),2)+"/"+right(str(year(tarjetas->venc),4),2)+" "+if(sbolet,"B",".")+if(sjudi,"L",".")+if(svenc,"V",".")
      xcol++
      if xcol>3
         xcol:= 1
         xren++
         if xren>60
            //imprimo hoja
            sinimpri:= .f.
            ? "Listado de tarjetas adicionales   Hoja:",str(h++,3)
            for r:= 1 to 60
               ? "³"
               for c:= 1 to 3
                  ?? aHoja[r,c]+"³"
               endfor
            endfor
            eject
            xren:= 1
            aHoja:= {}
            for xx:= 1 to 60
               aAdd(aHoja,{"                  ","                  ","                  "})
            endfor
         endif
      endif
      tempo->(dbskip())
   enddo
   if sinimpri
      ? "Listado de tarjetas adicionales   Hoja:",str(h++,3)
      for r:= 1 to 60
         ? "³"
         for c:= 1 to 3
            ?? aHoja[r,c]+"³"
         endfor
      endfor
      eject
   endif
endif
endprn()
return

Function en_AJT(titu,fec,xtarj)
local rta:= .f.
local btarj
btarj:= {|| !PROPIO$NOPROPIO}
ifnil(@fec,myDate())
CAJ_Tarj->(ordSetFocus(1))
CAJ_Tarj->(cmpReturn(titu+1,,1,.t.))
CAJ_Tarj->(dbSkip(-1))
if CAJ_Tarj->titular==titu .and. caj_tarj->fecha<=fec
   rta:= .t.
   if !empty(caj_Tarj->cancela) .and. caj_Tarj->cancela<=fec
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

Function Boletin(tarj,titu)//,aInfo)//,lstBoletin)
local rta:= .f.
ifnil(@titu,val(subStr(right(allTrim(tarj),11),1,8)))
//aInfo:= {}
//lstBoletin:= {'',ctod(''),''}

if modibole->(dbseek(tarj,.f.,.t.))
   rta:= modibole->operacion$"AM"
endif      

/*
if Boletin->(cmpReturn(titu,,2,.f.))
   boletin->(ordSetFocus(2))
   while boletin->(!eof() .and. titular==titu)
      if boletin->ntarj==tarj
         aAdd(aInfo,{boletin->ntarj,boletin->fecha,boletin->motivo})
         if lstBoletin[2]<boletin->fecha
            lstBoletin[1]:= boletin->ntarj
            lstBoletin[2]:= boletin->fecha
            lstBoletin[3]:= boletin->motivo
         endif
         rta:= .t.
      endif
      boletin->(dbSkip())
   enddo
   boletin->(ordSetFocus(1))
endif
*/
Return rta

Procedure vencida(xfc)
//ya esta posicionado el archivo de tarjetas
local rta:= venc<=lstday(xfc)
local auxvenc:= ctod("")
if !rta
   //si no esta vencida
   //ver si antes de xfc estaba vencida
   //controlar con el archivo de sol_tarjetas
   //buscamos la ultima activacion la fecha y si esa fecha es posterior a xfc
   //entonces estaba vencida
   if titular==dni
      sol_tarj->(dbsetorder(3)) //por titular
      sol_tarj->(dbseek(tarjetas->titular,.f.))
      while sol_tarj->(!eof() .and. titular==tarjetas->titular)
         if sol_tarj->codint==7 .and. sol_tarj->fecha <= xfc
	    if auxvenc < sol_tarj->venc
	       auxvenc:= sol_tarj->venc
	    endif
	 endif
         sol_tarj->(dbskip())
      enddo
      if !empty(auxvenc)
         rta:= auxvenc<=lstday(xfc)
      endif
   else
      sol_tarj->(dbsetorder(4)) //por adicional
      sol_tarj->(dbseek(tarjetas->dni,.f.))
      while sol_tarj->(!eof() .and. adicional==tarjetas->dni)
         if sol_tarj->codint==7 .and. sol_tarj->fecha <= xfc
	    if auxvenc < sol_tarj->venc
	       auxvenc:= sol_tarj->venc
	    endif
	 endif
         sol_tarj->(dbskip())
      enddo
      if !empty(auxvenc)
         rta:= auxvenc<=lstday(xfc)
      endif
   endif
endif
return rta