#include "print.ch"
#include "inkey.ch"

Procedure LstSacaIncob()
   Local scr:= savescreen()
   xfec1:= xfec2:= mydate()
   xAbog:= 0
   while .t.
      nRecu(5,5,10,70)
      @ 6,6 Say "Fecha desde:"  color ngetcolor(6) get xfec1
      @ 7,6 Say "      hasta:"  color ngetcolor(6) get xfec2 valid xfec1<=xfec2
      @ 8,6 Say "    Abogado:"  color ngetcolor(6) Get xAbog  Picture "999" Valid {|| x:= AyuAbogado(@xAbog),say(abogado->nombre,8,44),x}
      Read
      if lastkey()==27
         exit
      endif
      h:= 1
      startprn(,1)
      infabog->(dbsetorder(2))
      infabog->(dbseek(dtos(xFec1),.t.))
      while infabog->(!eof() .and. fecha<=xfec2)
         if alltrim(infabog->obs1)="SACADO DE INCOBRABLE POR"
            xok:= .f.
            if empty(infabog->codop)
               if en_ajt(infabog->dni)
                  xok:= caj_tarj->(abogado==xabog .and. empty(fec3))
               endif   	
            else
               if en_ajc(infabog->codop,infabog->nrocredito)
                  xok:= caj_cred->(abogado==xabog .and. empty(fec3))
               endif
            endif
            if xok
               if h==1 .or. prow()>60
                  if h>1
                     eject
                  endif
                  ? "Listado de Tarjetas y Creditos Sacados de Incobrables.",mydate()
                  ? "Periodo:",xfec1,xfec2,"                 Hoja:",str(h++,3)
                  SetComp(.t.)
                  ? "Fecha    DNI      NOMBRE                                   CUENTA              OBS"
                  SetComp(.f.)
               endif
               setcomp(.t.)
               ? infabog->fecha,;
                  infabog->dni,;
                  mae_cli->(cmpreturn(infabog->dni,{|| nombre},1,.f.))
               if empty(infabog->codop)
                  ?? "",infabog->tarjeta
               else
                  ?? "",infabog->(padr(alltrim(codop)+"/"+alltrim(str(nrocredito)),19))
               endif
               ?? "",infabog->obs1
               setcomp(.f.)
            endif
         endif
         infabog->(dbskip())
      enddo
      eject
      endprn()
   enddo
   restore screen from scr
return



Procedure LstTSinGtos()
   Local scr:= savescreen()
   xfec1:= xfec2:= mydate()
   while .t.
      h:= 1
      startprn(,1)
      gtores->(dbsetorder(1))
      gtores->(dbgotop())
      while gtores->(!eof())
         xxxdni:= gtores->titular
         gtores->(dbseek(str(xxxdni,8),.f.,.t.))
         if h==1 .or. prow()>60
            if h>1
               eject
            endif
            ? "Tarjetas que no se cobra gasto de emision de Resumen"
            ? "Periodo",xfec1,xfec2,"               Hoja N§",str(h++,3)
            ? "---------------------------------------------------------------------"
            ? "FECHA    DNI      NOMBRE                                      IMPORTE"
            ? "---------------------------------------------------------------------"
         endif
         ? gtores->fecha,gtores->titular,mae_cli->(cmpreturn(gtores->titular,{|| nombre},1,.f.)),gtores->importe
         gtores->(dbSkip())
      enddo
      gtores->(dbSetOrder(1))
      eject
      endprn()
      exit
   enddo
   restore screen from scr
return

Procedure LstConfPend()
   Local scr:= savescreen()
   xfec1:= xfec2:= mydate()
   while .t.
      nRecu(5,5,10,70)
      @ 6,6 Say "Fecha desde:" get xfec1
      @ 7,6 Say "      hasta:" get xfec2 valid xfec1<=xfec2
      Read
      if lastkey()==27
         exit
      endif
      h:= 1
      startprn(,1)
      select confdat
      set filter to tipoconf!="A"
      confdat->(dbsetorder(3))
      confdat->(dbSeek(dtos(xfec1),.t.))
      while confdat->(!eof() .and. fecha<=xfec2)
         //con esto quitamos los que se otorgo el credito y se anulo
         if confdat->status=="C" .and. empty(confdat->codop) .and. !("N"$confdat->(datosok+datosokemp)) .and. empty(confdat->horaotor)
            if h==1 .or. prow()>60
               if h>1
                  eject
               endif
               ? "Listado de confirmaciones pendientes de otorgamiento del credito"
               ? "Periodo",xfec1,xfec2,"               Hoja N§",str(h++,3)
               ? "-----------------------------------------------------------------------------"
               ? "Fecha    DNI      NOMBRE                      Dom. Emp. Mail Rechazo"
               ? "-----------------------------------------------------------------------------"
            endif
            ? confdat->fecha,confdat->dni,confdat->nombre,confdat->datosok,confdat->datosokemp
            if mailchk->(cmpreturn(str(confdat->dni),,1,.f.))
               ?? "    Conf"
            else
               ?? "        "
            endif
            if !empty(confdat->frechazo)
               setcomp(.t.)
               ?? "",getmotrechazo(confdat->mrechazo),n_whoami(confdat->urechazo),confdat->frechazo
               setcomp(.f.)
            endif
         endif
         confdat->(dbSkip())
      enddo
      select confdat
      set filter to
      confdat->(dbSetOrder(1))
      eject
      endprn()
   enddo
   restore screen from scr
return

Procedure Dia2Madre() //872
   local rrr
   local lok
   h:= 1
   liquida->(dbsetorder(2))
   ctrlcart->(dbSetOrder(3))
   mae_cli->(dbSetOrder(1))
   select mae_cred
   dbsetOrder(4)
   dbSeek(Dtos(mydate()-(365*3)),.t.)
   While !eof()
      cod:= mae_cred->codop
      cre:= mae_cred->nrocred
      mae_cli->(dbSeek(mae_cred->codsolic,.f.))
      if mae_cli->sexo=="F"
         rrr:= mae_cred->(recno())
         xdni:= mae_cred->codsolic
         lok:= .t.
         mae_cred->(dbSetOrder(1))
         mae_cred->(dbSeek(xdni,.f.))
         while mae_cred->(!eof() .and. codsolic==xdni)
            if en_ajc(cod,cre)
               if !str(caj_cred->abogado,1)$"045"
                  lok:= .f.
                  exit
               endif
            endif
            mae_cred->(dbskip())
         enddo
         mae_cred->(dbSetOrder(4))
         mae_cred->(dbGoto(rrr))
         if lok
            if en_ajt(mae_cred->codsolic)
               if T_en_Abo()
                  lok:= .f.
               endif
            endif
         endif
         if lok
            //veo que no haya tenido resumen
            if !liquida->(dbSeek(str(mae_cred->codsolic)+"200310",.f.))
               //veo que no haya tendido carta
               if !ctrlcart->(dbseek(str(mae_cred->codsolic)+"DIAMADRE",.F.))
                  param->(nrlock())
                  ncar:= param->numcarta+1
                  param->numcarta:= ncar
                  param->(dbunlock())
                  param->(dbcommit())
                  AddCarta(ncar,mae_cli->codigo,"DIAMADRE",cod,cre,0,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,,"DIA DE LA MADRE")
               endif
            endif
         endif
      endif
      select mae_cred
      dbSkip()
      work()
   enddo
   eject
   Endprn()
Return

Procedure DiaMadre()
   h:= 1
   liquida->(dbsetorder(2))
   cupones->(dbSetOrder(1))
   mae_cli->(dbSetOrder(1))
   select tarjetas
   dbGoTop()
   While !eof()
      if titular==dni
         //es un titular
         mae_cli->(dbSeek(tarjetas->titular,.f.))
         if mae_cli->sexo=="F" .and. (!(en_ajt(titular,,ntarj) .and. T_en_Abo()))
            //ver si tuvo compras en los ultimos meses 180 dias
            xcompra:= .f.
            if cupones->(dbSeek(str(tarjetas->titular),.f.))
               while cupones->(!eof() .and. titular==tarjetas->titular)
                  if cupones->fecalt >= mydate()-(365*3)
                     xcompra:= .t.
                     exit
                  endif
                  cupones->(dbSkip())
               enddo
            endif
            if xcompra
               //veo que no haya tenido resumen
               if !liquida->(dbSeek(str(tarjetas->titular)+"200310",.f.))
                  param->(nrlock())
                  ncar:= param->numcarta+1
                  param->numcarta:= ncar
                  param->(dbunlock())
                  param->(dbcommit())
                  AddCarta(ncar,mae_cli->codigo,"DIAMADRE","",0,tarjetas->titular,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,,"DIA DE LA MADRE")
               endif
            endif
         endif
      endif
      select tarjetas
      dbSkip()
      work()
   enddo
   eject
   Endprn()
Return

Procedure TarjCpaSev()
   Startprn(,1)
   h:= 1
   cta_tarj->(dbsetorder(1))
   cupones->(dbSetOrder(1))
   select tarjetas
   dbGoTop()
   While !eof()
      if titular==dni
         //es un titular
         if !en_ajt(titular,,ntarj)
            //ver si tuvo compras en los ultimos meses 180 dias
            xcompra:= .f.
            if cupones->(dbSeek(str(tarjetas->titular),.f.))
               while cupones->(!eof() .and. titular==tarjetas->titular)
                  if cupones->fecalt >= mydate()-180
                     xcompra:= .t.
                     exit
                  endif
                  cupones->(dbSkip())
               enddo
            endif
            if xcompra
               xpago:= .f.
               cta_tarj->(dbSeek(str(tarjetas->titular)+dtos(mydate()-180),.t.))
               while cta_tarj->(!eof() .and. titular==tarjetas->titular)
                  if cta_tarj->codint==2
                     xpago:= .t.
                  endif
                  cta_tarj->(dbSkip())
               enddo
               if xpago
                  titCpaSev(@h)
                  //veo seven
                  xsexo:= ""
                  docu:= rdni(tarjetas->titular,@xsexo)
                  cantseven:= iSeven(val(docu),xsexo,,.t.)
                  mae_cli->(cmpreturn(tarjetas->titular,,1,.f.))
                  ? tarjetas->titular,mae_cli->nombre,tarjetas->limcre,tarjetas->limcom
                  if cantseven[1]<0
                     ?? " ERROR SEVEN "
                  else
                     if cantseven[1]+cantseven[2]>0
                        ?? " EN SEVEN "
                        if cantseven[1]>0
                           ?? "MASC."+str(cantseven[3],2)+"/"+str(cantseven[1],2)+" "
                        endif
                        if cantseven[2]>0
                           ?? "FEM."+str(cantseven[4],2)+"/"+str(cantseven[2],2)+" "
                        endif
                     endif
                  endif
               endif
            endif
         endif
      endif
      dbSkip()
      work()
   enddo
   eject
   Endprn()
Return

Procedure TitCpaSev(h)
   if h==1 .or. prow()>60
      if h>1
         eject
      endif
      ? space(40),"Hoja N§ "+str(h++,3)
      setcomp(.t.)
      ? "Listado de tarjetas con movimientos de compras y pagos en los ultimos 180 dias que no esten en legales."
      setcomp(.f.)
      ? "titular cliente                            lim.cre.   lim.com.  Seven"
   endif
return


Procedure LstTarjOk()

   Local aDatos:= {}

   startprn(,1)
   SetOrientation(1)
   h:= 1
   xFec1:= fstday(mydate()-365)
   aCre:= {}

   cta_cte->(ordSetFocus(1))
   Cupones->(ordSetFocus(2))
   Cup_Item->(ordSetFocus(3))
   Cta_Tarj->(ordSetFocus(1))
   cierres->(dbSetOrder(2))
   liquida->(dbSetOrder(2))
   Select tarjetas
   dbGoTop()
   While !eof()
   if titular==dni
   //es un titular
   if !en_ajt(titular,,ntarj)
   //no esta en legales
   xsen:= .f.
   xok:= .t.
   aDatos  := {{0,0,0,0,0,0,0,0,0,0,0,0},;
      {0,0,0,0,0,0,0,0,0,0,0,0},;
      {0,0,0,0,0,0,0,0,0,0,0,0},;
      {0,0,0,0,0,0,0,0,0,0,0,0},;
      {0,0,0,0,0,0,0,0,0,0,0,0}}  //monto de credito
   xok:= .t.
   xPer:= xFec1
   aCre:= {}
   For xmes:= 1 to 12
   cierres->(dbSeek(xPer,.t.))
   cierres->(dbSkip(-1))
   xPeri:= str(year(xPer),4)+str(month(xPer),2)
   xPer:= lstday(xPer)+1
   xPeri2:= str(year(xPer),4)+str(month(xPer),2)
   dCierreAnt:= cierres->feccierre
   cierres->(dbSkip())
   dCierreAct:= cierres->feccierre
   if liquida->(dbSeek(str(tarjetas->titular)+xPeri,.f.))
      xsr:= liquida->(sald_act+dsald_act)
      if !xsen
         xsen:= liquida->(sald_act+dsald_act) >= 10
      endif
   else
      xsr:= 0
   endif
   aDatos[1,xmes]:= xsr
   xpago:= 0
   Cta_Tarj->(cmpReturn(Str(tarjetas->Titular,8)+DToS(dCierreAnt+1),,1,.t.))
   While Cta_Tarj->(!Eof() .and. Titular==tarjetas->Titular .and. fecmov<=dCierreAct)
      if Cta_Tarj->CodInt==2 .or. Cta_Tarj->CodInt==10 // pagos y Cartas
         xpago+= Cta_tarj->(Haber-Debe)
      endif
      Cta_Tarj->(dbSkip())
   EndDo
   aDatos[2,xmes]:= xpago
   xcompras:= 0
   Cup_Item->(dbSeek(Str(tarjetas->Titular,8)+xperi2,.f.))
   While Cup_Item->(!Eof() .and. titular==tarjetas->titular)
      if Cupones->(dbSeek(cup_item->nroCupon,.f.))
         if cupones->fecalt<=dCierreAct
            xcompras+= cupones->impcuota
         endif
      endif
      Cup_Item->(dbSkip())
   EndDo
   aDatos[3,xmes]:= xcompras
   aDatos[4,xmes]:= xsr+xcompras-xpago
   if xsr > 10 .and. xpago < xsr*0.40
      xok:= .f.
      exit
   endif
   //ver credito
   mae_cred->(dbSetOrder(1))
   mae_cred->(dbSeek(tarjetas->titular,.f.))
   while mae_cred->(!eof() .and. codsolic==tarjetas->titular)
      if mae_cred->propio$" S"
         xpos:= aScan(aCre,{|x| x[1]==mae_cred->(codop+str(nrocred))})
         if xpos==0
            xsaldocre:= 0
            cta_cte->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
            aAdd(aCre,{mae_cred->(codop+str(nrocred)),0,cta_cte->(recno())})
            xpos:= len(aCre)
         else
            xsaldocre:= aCre[xpos,2]
            cta_cte->(dbGoto(aCre[xpos,3]))
         endif
         While cta_cte->(!eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nrocred)))
            if cta_cte->fecmov<=xper-1
               xsaldocre+= cta_cte->(debe-haber)
            else
               exit
            endif
            cta_cte->(dbSkip())
         enddo
         aCre[xpos,2]:= xsaldocre
         aCre[xpos,3]:= cta_cte->(recno())
         aDatos[5,xmes]+= xsaldocre
         aDatos[4,xmes]+= xsaldocre
      endif
      mae_cred->(dbSkip())
   enddo
   mae_cred->(dbSetOrder(2))
   mae_cred->(dbSeek(tarjetas->titular,.f.))
   while mae_cred->(!eof() .and. codgara==tarjetas->titular)
      if mae_cred->propio$" S"
         xpos:= aScan(aCre,{|x| x[1]==mae_cred->(codop+str(nrocred))})
         if xpos==0
            xsaldocre:= 0
            cta_cte->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
            aAdd(aCre,{mae_cred->(codop+str(nrocred)),0,cta_cte->(recno())})
            xpos:= len(aCre)
         else
            xsaldocre:= aCre[xpos,2]
            cta_cte->(dbGoto(aCre[xpos,3]))
         endif
         While cta_cte->(!eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nrocred)))
            if cta_cte->fecmov<=xper-1
               xsaldocre+= cta_cte->(debe-haber)
            else
               exit
            endif
            cta_cte->(dbSkip())
         enddo
         aCre[xpos,2]:= xsaldocre
         aCre[xpos,3]:= cta_cte->(recno())
         aDatos[5,xmes]+= xsaldocre
         aDatos[4,xmes]+= xsaldocre
      endif
      mae_cred->(dbSkip())
   enddo
   EndFor
   if xok .and. xsen
   titTarjok(@h,xfec1)
   setcomp(.t.)
   //resumen
   ? tarjetas->titular,tarjetas->limcre,tarjetas->limcom,"RES"
   xmin:= 0
   xmax:= 0
   xcount:= 0
   xtotal:= 0
   For xmes:= 1 to 12
   ?? "|"+str(aDatos[1,xmes],7,2)
   if aDatos[1,xmes]>0
      xcount++
      xtotal+= aDatos[1,xmes]
      if aDatos[1,xmes]>xmax
         xmax:= aDatos[1,xmes]
      endif
      if xmin==0 .or. aDatos[1,xmes]<xmin
         xmin:= aDatos[1,xmes]
      endif
   endif
   EndFor
   ?? "|"+Str(xtotal/xcount,7,2)
   ?? "|"+Str(xmin,7,2)
   ?? "|"+Str(xmax,7,2)
   ?? "|"+Str((xmin+xmax)/2,7,2)
   //compras
   ? space(30),"FUT"
   xmin:= 0
   xmax:= 0
   xcount:= 0
   xtotal:= 0
   For xmes:= 1 to 12
   ?? "|"+str(aDatos[3,xmes],7,2)
   if aDatos[3,xmes]>0
      xcount++
      xtotal+= aDatos[3,xmes]
      if aDatos[3,xmes]>xmax
         xmax:= aDatos[3,xmes]
      endif
      if xmin==0 .or. aDatos[3,xmes]<xmin
         xmin:= aDatos[3,xmes]
      endif
   endif
   EndFor
   ?? "|"+Str(xtotal/xcount,7,2)
   ?? "|"+Str(xmin,7,2)
   ?? "|"+Str(xmax,7,2)
   ?? "|"+Str((xmin+xmax)/2,7,2)
   //saldo credito
   ? space(30),"CRE"
   xmin:= 0
   xmax:= 0
   xcount:= 0
   xtotal:= 0
   For xmes:= 1 to 12
   ?? "|"+str(aDatos[5,xmes],7,2)
   if aDatos[5,xmes]>0
      xcount++
      xtotal+= aDatos[5,xmes]
      if aDatos[5,xmes]>xmax
         xmax:= aDatos[5,xmes]
      endif
      if xmin==0 .or. aDatos[5,xmes]<xmin
         xmin:= aDatos[5,xmes]
      endif
   endif
   EndFor
   ?? "|"+Str(xtotal/xcount,7,2)
   ?? "|"+Str(xmin,7,2)
   ?? "|"+Str(xmax,7,2)
   ?? "|"+Str((xmin+xmax)/2,7,2)
   //pagos
   ? space(30),"PAG"
   xmin:= 0
   xmax:= 0
   xcount:= 0
   xtotal:= 0
   For xmes:= 1 to 12
   ?? "|"+str(aDatos[2,xmes],7,2)
   if aDatos[2,xmes]>0
      xcount++
      xtotal+= aDatos[2,xmes]
      if aDatos[2,xmes]>xmax
         xmax:= aDatos[2,xmes]
      endif
      if xmin==0 .or. aDatos[2,xmes]<xmin
         xmin:= aDatos[2,xmes]
      endif
   endif
   EndFor
   ?? "|"+Str(xtotal/xcount,7,2)
   ?? "|"+Str(xmin,7,2)
   ?? "|"+Str(xmax,7,2)
   ?? "|"+Str((xmin+xmax)/2,7,2)
   //saldo comprometido
   ? space(30),"SAL"
   xmin:= 0
   xmax:= 0
   xcount:= 0
   xtotal:= 0
   For xmes:= 1 to 12
   ?? "|"+str(aDatos[4,xmes],7,2)
   if aDatos[4,xmes]>0
      xcount++
      xtotal+= aDatos[4,xmes]
      if aDatos[4,xmes]>xmax
         xmax:= aDatos[4,xmes]
      endif
      if xmin==0 .or. aDatos[4,xmes]<xmin
         xmin:= aDatos[4,xmes]
      endif
   endif
   EndFor
   ?? "|"+Str(xtotal/xcount,7,2)
   ?? "|"+Str(xmin,7,2)
   ?? "|"+Str(xmax,7,2)
   ?? "|"+Str((xmin+xmax)/2,7,2)
   setcomp(.f.)
   endif
   endif
   endif
   dbSkip()
   enddo
   SetOrientation(0)
   eject
   endprn()
Return

Procedure titTarjok(h,xFec1)
   local xper
   local xmes
   if h==1 .or. prow()>40
   if h>1
      eject
   endif
   ? "Listado de Control     Hoja",str(h++,3)
   setComp(.t.)
   ? "TITULAR   Lim.Cred. Lim.Compra    "
   xPer:= xFec1
   For xmes:= 1 to 12
   ?? "|"+left(cmonth(xPer),3)+str(year(xPer),4)
   xPer:= lstday(xPer)+1
   EndFor
   ?? "|Promed.| Minimo| Maximo|  Media"
   setComp(.f.)
   endif
Return

Procedure CtrlCtas()
   Select mae_cred
   dbGoTop()
   While !Eof()
      if propio$" S"
         xkey:= codop+str(nrocred)
         xcuotadeu:= cuotas
         xultcuota:= 9999
         select cta_cte
         dbSeek(xkey,.f.)
         while !Eof() .and. codop+str(nrocred)==xkey
            if cuota>0
               xcuota:= cuota
               xsaldo:= mae_cred->impcuota
               while !Eof() .and. codop+str(nrocred)==xkey .and. cuota==xcuota
                  xsaldo += debe-haber
                  dbSkip()
               enddo
               if abs(xsaldo)<0.01
                  xcuotadeu--
                  if xcuota>xultcuota
                     Error(xkey+" Error Cta",str(xcuota,5))
                  endif
               else
                  xultcuota:= xcuota
               endif
            else
               dbSkip()
            endif
         enddo
         if xcuotAdeu<>mae_Cred->CuotAdeu
            Error(xkey,str(xcuotadeu,5),str(mae_Cred->CuotAdeu))
         endif
         select mae_cred
      endif
      dbSkip()
   EndDo
Return

Procedure CobrosAbog()
   xfec1:= xfec2:= mydate()
   while .t.
   startprn(,1)
   aInfo:= {}
   select caj_cred
   dbSetOrder(1)
   dbGoTop()
   While !Eof()
   if abogado==20 .or. aboant==20
   if !empty(renuncia)
      fectope:= renuncia
   else
      fectope:= mydate()
   endif
   fecini:= fecabog
   totcap:= 0
   tothon:= 0
   tothon2:= 0
   aFechas:= {}
   cta_cte->(dbSeek(caj_cred->(codop+str(nrocred)),.f.))
   while cta_cte->(!Eof() .and. codop==caj_cred->codop .and. nrocred==caj_cred->nrocred)
      if cta_cte->codint==2 ;
            .and. left(cta_cte->recibo,2)$"^B3^B5^" ;
            .and. cta_cte->fecalt>=fecini .and. cta_cte->fecalt<=fectope
         totcap+= cta_cte->(haber-debe)
         if cta_cte->(haber-debe)>0
            xpos:= aScan(aFechas,{|x| x[1]==cta_cte->fecalt})
            if xpos==0
               aAdd(aFechas,{cta_cte->fecalt,cta_cte->(haber-debe),0,0})
            else
               aFechas[xpos,2]+= cta_cte->(haber-debe)
            endif
         endif
      endif
      cta_cte->(dbSkip())
      work()
   enddo
   honocred->(dbSeek(caj_cred->(codop+str(nrocred)),.f.))
   while honocred->(!Eof() .and. codop==caj_cred->codop .and. nrocred==caj_cred->nrocred)
      if honocred->abogado==20
         if honocred->monto>0
            if honocred->reciboh<=0
               tothon2+= honocred->monto
               xpos:= aScan(aFechas,{|x| x[1]==honocred->fecpago})
               if xpos==0
                  aAdd(aFechas,{honocred->fecpago,0,0,honocred->monto})
               else
                  aFechas[xpos,4]+= honocred->monto
               endif
            else
               tothon+= honocred->monto
               xpos:= aScan(aFechas,{|x| x[1]==honocred->fecpago})
               if xpos==0
                  aAdd(aFechas,{honocred->fecpago,0,honocred->monto,0})
               else
                  aFechas[xpos,3]+= honocred->monto
               endif
            endif
         endif
      endif
      honocred->(dbSkip())
      work()
   enddo
   if !(tothon>0 .or. tothon2>0 .or. totcap>0)
      mae_cred->(cmpreturn(caj_cred->(codop+str(nrocred)),,3,.f.))
      mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
      aAdd(aInfo,{mae_cli->nombre,mae_cred->codsolic,caj_cred->codop,caj_cred->nrocred,totcap,tothon,tothon2,{}})
      xpos:= len(aInfo)
      for j:= 1 to len(aFechas)
      xfec:= aFechas[j,1]
      xtot1:= aFechas[j,2]
      xtot2:= aFechas[j,3]
      xtot3:= aFechas[j,4]
      aAdd(aInfo[xpos,8],{xfec,xtot1,xtot2,xtot3})
      endfor
   endif
   endif
   dbSkip()
   EndDo
   aInfo:= aSort(aInfo,,,{|x,y| x[1]<y[1]})
   h:= 1
   for i:= 1 to len(aInfo)
   if h==1 .or. prow()>60
      if h>1
         eject
      endif
      ? "Cobranzas Abogado 20            Hoja",str(h++,3)
      ?
      ? "Cliente             Dni   Credito"
      ? " Fecha     Cob.Cap.  Cob.Hono. Cob.Aju.H."
      ? "-----------------------------------------"
   endif
   // nombre,dni,credito,totcap,tothon,tothon2
   ? aInfo[i,1],aInfo[i,2],aInfo[i,3],str(aInfo[i,4],10)
   for j:= 1 to len(aInfo[i,8])
      ? aInfo[i,8,j,1],str(aInfo[i,8,j,2],10,2),str(aInfo[i,8,j,3],10,2),str(aInfo[i,8,j,4],10,2)
      endfor
      ? "  Total:",str(aInfo[i,5],10,2),str(aInfo[i,6],10,2),str(aInfo[i,7],10,2)
      endfor
      eject
      endprn()
   exit
   enddo

Return

Procedure SaldoActas()

   fec:= mydate()
   while .t.
      @ 1,1 Say "fecha:" get fec
      read

      startprn(,1)
      ? nNegrita("SALDO DE ACTAS DE DOLARES")
      totActaSF:= 0
      totActaFI:= 0
      totActaCA:= 0
      diaActaSF:= 0
      diaActaFI:= 0
      diaActaCA:= 0
      totDeuda:= 0
      diaDeuda:= 0
      totcob:= 0
      diacob:= 0
      cardolar->(dbSetOrder(2))
      cardolar->(dbGotop())
      while cardolar->(!Eof() .and. Fecha<=Fec)
         if cardolar->deuda==0
            if cardolar->Fecha<Fec
               totActaSF++
            else
               diaActaSF++
            endif
         else
            if cardolar->FecActa<Fec
               totActaFI++
               totDeuda+= cardolar->deuda
            else
               if cardolar->FecActa==Fec
                  diaActaFI++
                  diaDeuda+= cardolar->deuda
               endif
            endif
         endif
         cardolar->(dbSkip())
      enddo
      cardolar->(dbSetOrder(1))
      cobdolar->(dbSetOrder(1))
      cobdolar->(dbGoTop())
      while cobdolar->(!eof())
         xcre:= cobdolar->(codop+str(nrocred))
         cardolar->(dbSeek(xcre,.f.,.t.))
         auxtotcob:= 0
         auxdiacob:= 0
         while cobdolar->(!eof() .and. codop+str(nrocred)==xcre)
            if cobdolar->Fecha<Fec
               totcob+= cobdolar->total
               auxtotcob+= cobdolar->total
            else
               if cobdolar->Fecha==Fec
                  diacob+= cobdolar->total
                  auxdiacob+= cobdolar->total
               endif
            endif
            cobdolar->(dbSkip())
         enddo
         if cardolar->deuda-(auxtotcob+auxdiacob)<=0
            if auxdiacob==0
               totActaCA++
            else
               diaActaCA++
            endif
         endif
      enddo
      ? "                             Firmadas Sin Firmar      Total Canceladas"
      ? "Total de Actas al",fec-1,Str(totActaFI,10,2),Str(totActaSF,10,2),Str(totActaSF+totActaFI,10,2),Str(totActaCA,10,2)
      ? "         Actas el",fec,Str(diaActaFI,10,2),Str(diaActaSF,10,2),Str(diaActaSF+diaActaFI,10,2),Str(diaActaCA,10,2)
      ? "                 ","Total   ",Str(totActaFI+diaActaFI,10,2),Str(totActaSF+diaActaSF,10,2),Str((totActaSF+totActaFI+diaActaSF+diaActaFI),10,2),Str(totActaCA+diaActaCA,10,2)
      ?
      ? "Saldo de Actas al",fec-1,":",Str(totDeuda-totCob,10,2),"(Deudas:",AllTrim(Str(totDeuda,10,2)),"Cobr.:",AllTrim(Str(totCob,10,2))+")"
      ? "             Firma de Actas:",Str(diaDeuda,10,2)
      ? "          Cobranza de Actas:",Str(diacob,10,2)
      ? "Saldo de Actas al",fec,":",Str((totDeuda+diadeuda)-(totCob+diacob),10,2)
      eject
      endprn()
   enddo
return

Procedure lstMoraActas()
   h:= 1
   xdias:= 30
   tsaldov:= 0
   tsaldof:= 0
   startprn(,1)
   cobdolar->(dbSetOrder(1))
   cardolar->(dbSetOrder(1))
   cardolar->(dbGotop())
   While cardolar->(!eof())
   xcre:= cardolar->(codop+str(nrocred))
   xxok:= .t.
   if en_ajc(cardolar->codop,cardolar->nrocred)
      if !empty(caj_cred->cancela)
         xxok:= .f.
      else
         if !str(caj_cred->abogado,1)$"0456"
            xxok:= .f.
         else
            if !empty(caj_cred->fec3)
               xxok:= .f.
            endif
         endif
      endif
   endif
   if xxok .and. cardolar->deuda>0
      auxtotcob:= 0
      xdeuda := cardolar->deuda
      xcuotas:= cardolar->cuotas
      xvto   := cardolar->vto
      xsaldo := cardolar->deuda
      fup:= ctod("")
      xtotpago:= 0
      cobdolar->(dbSeek(xcre,.f.))
      while cobdolar->(!eof() .and. codop+str(nrocred)==xcre)
         xtotpago+= cobdolar->total
         if cobdolar->fecha>=fup
            fup:= cobdolar->fecha
         endif
         cobdolar->(dbSkip())
      enddo

      auxpago:= xtotpago
      xpvto:= ctod('')
      xsaldovenc:= 0
      For i:= 1 to xcuotas
      xsalcta:= round(xdeuda/xcuotas,2)
      if auxpago>xsalcta
         auxpago-=xsalcta
         xsalcta:= 0
      else
         xsalcta-= auxpago
         auxpago:= 0
      endif
      xsalcta:= round(xsalcta,2)
      if xsalcta>0 .and. xvto<=mydate()-xdias
         if empty(xpvto)
            xpvto:= xvto
         endif
         xsaldovenc+= xsalcta
      endif
      xvto:= incmonth(xvto,1)
      EndFor
      if round(xdeuda-xtotpago,2)>0 //!empty(xpvto)
         if h==1 .or. prow()>60
            if h>1
               eject
            endif
            ? "Listado de Saldo de Actas     Fecha",mydate(),"     Hoja",str(h++,3)
            ?
            setcomp(.t.)
            ? "Credito             DNI NOMBRE                         VENCIM.  SAL.VENC.  SAL.A VEN.      PAGOS FEC.PAGO"
            // 123 1234567890 12345678 123456789012345678901234568790 12345678 1234567890 1234567890 1234567890 12345678
            setcomp(.f.)
         endif
         setcomp(.t.)
         mae_cred->(cmpreturn(cardolar->(codop+str(nrocred)),,3,.f.))
         mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
         ? cardolar->codop,cardolar->nrocred,mae_cli->nombre,xpvto,str(xsaldovenc,10,2),str((xdeuda-xtotpago)-xsaldovenc,10,2),str(xtotpago,10,2),fup
         tsaldov+= xsaldovenc
         tsaldof+= (xdeuda-xtotpago)-xsaldovenc
         xdni:= mae_cred->codsolic
         rdni:= rdni(xdni)
         xcred:= mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop))
         if estaEnSeven(xdni,xcred)
            ?? " Esta en seven"
         else
            //mandocred()
         endif
         setcomp(.f.)
      endif
   endif
   cardolar->(dbSkip())
   enddo
   ? "Total Vencido (30 dias):",str(tsaldov,10,2)
   ? "               a vencer:",str(tsaldof,10,2)
   ? "                  Total:",str(tsaldov+tsaldof,10,2)
   eject
   endprn()
return

Procedure LstCarHipo()
   local scr:= saveScreen()
   xfec1:= xfec2:= mydate()
   While .t.
      nRecu(5,5,10,70)
      @ 6,6 Say "Fecha desde:" Get xFec1 valid !empty(xFec1)
      @ 7,6 Say "      hasta:" Get xFec2 valid xFec2>=xFec1
      Read
      if lastkey()==27
         exit
      endif
      startprn(,1)
      h:= 1
      carhipo->(dbSetOrder(2))
      carhipo->(dbSeek(xfec1,.t.))
      while carhipo->(!eof() .and. fecha<=xfec2)
         titcarhipo(@h)
         mae_cred->(cmpreturn(carhipo->codop+str(carhipo->nrocred,10),,3,,.f.))
         mae_cli->(cmpreturn(mae_cred->codsolic,,1,,.f.))
         setcomp(.t.)
         ? carhipo->fecha,carhipo->codop,carhipo->nrocred,mae_cred->codsolic,mae_cli->nombre
         setcomp(.f.)
         carhipo->(dbSkip())
      enddo
      setcomp(.t.)
      ? "---------------------------------------------------------------------------------"
      setcomp(.f.)
      eject
      endprn()
   enddo
   restore Screen From scr
Return

Procedure titcarhipo(h)
   if h==1 .or. prow()>60
      if h>1
         eject
      endif
      ? "Listado de cartas Creditos Hipotecarios"
      ? "Periodo:",xfec1,xfec2,"                     Fecha:",mydate(),"Hoja:",str(h++,3)
      setcomp(.t.)
      ? "-------------------------------------------------------------------------"
      ? "Fecha    Cod.Credito         DNI NOMBRE                                  "
      ? "-------------------------------------------------------------------------"
      setcomp(.f.)
      //    12345678 123 1234567890 12345678 1234567890123456789012345678901234567890
   endif
return

Procedure LstCarMora()
   local scr:= saveScreen()
   xfec1:= xfec2:= mydate()
   While .t.
      nRecu(5,5,10,70)
      @ 6,6 Say "Fecha desde:" Get xFec1 valid !empty(xFec1)
      @ 7,6 Say "      hasta:" Get xFec2 valid xFec2>=xFec1
      Read
      if lastkey()==27
         exit
      endif
      startprn(,1)
      h:= 1
      carmora->(dbSetOrder(2))
      carmora->(dbSeek(xfec1,.t.))
      while carmora->(!eof() .and. fecha<=xfec2)
         titCarMora(@h)
         mae_cred->(cmpreturn(carmora->codop+str(carmora->nrocred,10),,3,,.f.))
         mae_cli->(cmpreturn(mae_cred->codsolic,,1,,.f.))
         setcomp(.t.)
         ? carmora->fecha,carmora->codop,carmora->nrocred,mae_cred->codsolic,mae_cli->nombre,carmora->fecven,carmora->importe
         if mae_cred->codgara>0
            mae_cli->(cmpreturn(mae_cred->codgara,,1,,.f.))
            ? space(13),"Garante:",mae_cred->codgara,mae_cli->nombre
         endif
         setcomp(.f.)
         carmora->(dbSkip())
      enddo
      carmtar->(dbSetOrder(2))
      carmtar->(dbSeek(xfec1,.t.))
      while carmtar->(!eof() .and. fecha<=xfec2)
         titCarMora(@h)
         tarjetas->(cmpreturn(carmtar->titular,,1,,.f.))
         mae_cli->(cmpreturn(carmtar->titular,,1,,.f.))
         setcomp(.t.)
         ? carmtar->fecha,carmtar->titular,mae_cli->nombre,carmtar->fecven,carmtar->importe
         if tarjetas->garante>0
            mae_cli->(cmpreturn(tarjetas->garante,,1,,.f.))
            ? space(13),"Garante:",tarjetas->garante,mae_cli->nombre
         endif
         setcomp(.f.)
         carmtar->(dbSkip())
      enddo
      setcomp(.t.)
      ? "---------------------------------------------------------------------------------------------"
      setcomp(.f.)
      eject
      endprn()
   enddo
   restore Screen From scr
Return

Procedure titcarmora(h)
   if h==1 .or. prow()>60
      if h>1
         eject
      endif
      ? "Listado de cartas de moratoria:",xfec1,xfec2,"  Fecha:",mydate(),"Hoja:",str(h++,3)
      setcomp(.t.)
      ? "---------------------------------------------------------------------------------------------"
      ? "Fecha    Cod.Credito         DNI NOMBRE                                   VENCIM.     IMPORTE"
      ? "---------------------------------------------------------------------------------------------"
      setcomp(.f.)
      //    12345678 123 1234567890 12345678 1234567890123456789012345678901234567890 12345678 1234567890
   endif
return

Procedure LstCarDolar()
   local scr:= saveScreen()
   xfec1:= xfec2:= mydate()
   While .t.
      nRecu(5,5,10,70)
      @ 6,6 Say "Fecha desde:" Get xFec1 valid !empty(xFec1)
      @ 7,6 Say "      hasta:" Get xFec2 valid xFec2>=xFec1
      Read
      if lastkey()==27
         exit
      endif
      startprn(,1)
      h:= 1
      cardolar->(dbSetOrder(2))
      cardolar->(dbSeek(xfec1,.t.))
      while cardolar->(!eof() .and. fecha<=xfec2)
         titcardolar(@h)
         mae_cred->(cmpreturn(cardolar->codop+str(cardolar->nrocred,10),,3,,.f.))
         mae_cli->(cmpreturn(mae_cred->codsolic,,1,,.f.))
         setcomp(.t.)
         ? cardolar->fecha,cardolar->codop,cardolar->nrocred,mae_cred->codsolic,mae_cli->nombre,cardolar->cotiza
         setcomp(.f.)
         cardolar->(dbSkip())
      enddo
      setcomp(.t.)
      ? "---------------------------------------------------------------------------------"
      setcomp(.f.)
      eject
      endprn()
   enddo
   restore Screen From scr
Return

Procedure titcardolar(h)
   if h==1 .or. prow()>60
      if h>1
         eject
      endif
      ? "Listado de cartas Creditos en Dolar"
      ? "Periodo:",xfec1,xfec2,"                     Fecha:",mydate(),"Hoja:",str(h++,3)
      setcomp(.t.)
      ? "---------------------------------------------------------------------------------"
      ? "Fecha    Cod.Credito         DNI NOMBRE                                   COTIZA."
      ? "---------------------------------------------------------------------------------"
      setcomp(.f.)
      //    12345678 123 1234567890 12345678 1234567890123456789012345678901234567890 1234567
   endif
return

Procedure LstActSF()
   local scr:= saveScreen()
   local xok
   local xCS
   local aRta
   xfec1:= xfec2:= mydate()
   While .t.
      xCS:= " "
      xModo:= " "
      nRecu(5,5,10,70)
      @ 6,6 Say "Fecha desde:" Get xFec1 valid !empty(xFec1)
      @ 7,6 Say "      hasta:" Get xFec2 valid xFec2>=xFec1
      @ 8,6 Say "Con Saldo (S/N/A):" Get xCS Picture "!" valid xCS$"SNA"
      @ 9,6 Say "[A]ctivos/[E]xtrajudiciales/[L]egales/[I]ncobrables:" Get xModo Picture "!" valid xModo$"AELI"
      Read
      if lastkey()==27
         exit
      endif
      startprn(,1)
      h:= 1
      cardolar->(dbSetOrder(2))
      cardolar->(dbSeek(xfec1,.t.))
      while cardolar->(!eof() .and. fecha<=xfec2)
         if cardolar->deuda==0
            titActSF(@h,xmodo)
            mae_cred->(cmpreturn(cardolar->codop+str(cardolar->nrocred,10),,3,,.f.))
            if en_ajc(mae_cred->codop,mae_cred->nrocred)
               if !empty(caj_cred->fec3)
                  mok:= xModo=="I"
               else
                  if str(caj_cred->abogado,1)$"045" .or. caj_cred->abogado==30
                     mok:= xModo=="E"
                  else
                     mok:= xModo=="L"
                  endif
               endif
               if mok
                  if !empty(caj_cred->cancela)
                     mok:= .f.
                  endif
               endif
            else
               mok:= xModo=="A"
            endif
            if mok
               aRta:= Cal_Cred(mae_cred->codop,mae_cred->nrocred)
               xok:= .f.
               do case
                  case xCS=="A"
                     xok:= .t.
                  case xCS=="S"
                     if en_ajc(mae_cred->codop,mae_cred->nrocred)
                        if !empty(caj_cred->cancela)
                           xok:= .f.
                        else
                           xok:= round(aRta[1],2)>0
                        endif
                     else
                        xok:= round(aRta[1],2)>0
                     endif
                  case xCS=="N"
                     if en_ajc(mae_cred->codop,mae_cred->nrocred)
                        if !empty(caj_cred->cancela)
                           xok:= .t.
                        else
                           xok:= round(aRta[1],2)<=0
                        endif
                     else
                        xok:= round(aRta[1],2)<=0
                     endif
               endcase
            else
               xok:= .f.
            endif
            if xok
               mae_cli->(cmpreturn(mae_cred->codsolic,,1,,.f.))
               setcomp(.t.)
               ? cardolar->fecha,cardolar->codop,cardolar->nrocred,mae_cred->codsolic,mae_cli->nombre
               //ver saldo de credito
               if en_ajc(mae_cred->codop,mae_cred->nrocred)
                  ? "    +--",Left(Abogado->(cmpReturn(caj_cred->abogado,{|| Nombre},1,.f.)),10)
                  if !empty(caj_cred->cancela)
                     //credito cancelado en legales
                     ?? " CANCELADO"
                  else
                     if xCS<>"N"
                        ?? " Saldo:"+Str(aRta[1],8,2)
                     endif
                  endif
               else
                  ?? " CART.ACT. "
                  if xCS<>"N"
                     ?? " Saldo:"+Str(aRta[1],8,2)
                  endif
               endif
               xdni:= mae_cred->codsolic
               rdni:= rdni(xdni)
               xcred:= mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop))
               if estaEnSeven(xdni,xcred)
                  ?? " Esta en seven"
               else
                  //mandocred()
               endif
               setcomp(.f.)
            endif
         endif
         cardolar->(dbSkip())
      enddo
      setcomp(.t.)
      ? "---------------------------------------------------------------------------------"
      setcomp(.f.)
      eject
      endprn()
   enddo
   restore Screen From scr
Return

Procedure titActSF(h,xmodo)
   if h==1 .or. prow()>60
      if h>1
         eject
      endif
      ? "Listado de Actas Sin Firmar   "
      do case
         case xmodo=="A"
            ?? "Activos"
         case xmodo=="E"
            ?? "Extrajudiciales"
         case xmodo=="L"
            ?? "Legales"
         case xmodo=="I"
            ?? "Incobrables"
      endcase
      ? "Periodo:",xfec1,xfec2,"                     Fecha:",mydate(),"Hoja:",str(h++,3)
      setcomp(.t.)
      ? "---------------------------------------------------------------------------------"
      ? "Fecha    Cod.Credito         DNI NOMBRE                                     Saldo"
      ? "---------------------------------------------------------------------------------"
      setcomp(.f.)
      //    12345678 123 1234567890 12345678 1234567890123456789012345678901234567890 12345678
   endif
return


Procedure ActasCanc()
   local scr:= saveScreen()
   local xpos
   local i
   local acred
   local h
   //listado de actas canceladas
   xfec1:= xfec2:= mydate()
   while .t.
   nrecu(5,5,10,50)
   @ 6,6 Say "Canceladas desde:" get xfec1 valid !empty(xfec1)
   @ 7,6 Say "           hasta:" get xfec2 valid xfec2>=xfec1
   read
   if lastkey()==27
      exit
   endif
   startprn(,1)
   aCred:= {}
   cobdolar->(dbSetOrder(2))
   cobdolar->(dbSeek(dtos(xfec1),.t.))
   while cobdolar->(!Eof() .and. fecha<=xfec2)
      xpos:= aScan(aCred,{|x| x[1] == cobdolar->codop .and. x[2] == cobdolar->nrocred})
      if xpos==0
         aAdd(aCred,{cobdolar->codop,cobdolar->nrocred,cobdolar->fecha})
      else
         aCred[xpos,3]:= cobdolar->fecha
      endif
      cobdolar->(dbSkip())
   enddo
   h:= 1
   aCred:= aSort(aCred,,,{|x,y| dtos(x[3])+x[1]+str(x[2],10) <= dtos(y[3])+y[1]+str(y[2],10)})
   cardolar->(dbSetOrder(1))
   mae_cred->(dbSetOrder(3))
   For i:= 1 to len(aCred)
   if cardolar->(dbSeek(aCred[i,1]+str(aCred[i,2],10),.f.))
      if cardolar->deuda>0
         //controlar saldo de carta en dolar
         xsaldoacta := cardolar->deuda
         mae_cred->(dbSeek(aCred[i,1]+str(aCred[i,2],10),.f.))
         cobdolar->(dbSetOrder(1))
         cobdolar->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
         while cobdolar->(!eof() .and. codop==mae_cred->codop .and. nrocred==mae_cred->nrocred)
            if cobdolar->fecha<=xfec2
               xsaldoacta-= cobdolar->total
            endif
            cobdolar->(dbSkip())
         enddo
         xsaldoacta:= round(xsaldoacta,2)
         if xsaldoacta<=0
            mae_cli->(cmpreturn(mae_cred->codsolic,,1,,.f.))
            titActCanc(@h)
            ? mae_cred->codop,mae_cred->nrocred,mae_cli->nombre,aCred[i,3]
         endif
      endif
   endif
   EndFor
   eject
   endprn()
   enddo
   restore Screen From Scr
Return

Procedure titActCanc(h)
   if h==1 .or. prow()>60
      if h>1
         eject
      endif
      ? nNegrita("Listado de Actas Canceladas")
      ? "Periodo:",xfec1,xfec2,"                  Hoja N§",Str(h++,3)
   endif
return

Procedure Listados(co)
   local pa,sl
   ifnil(@co,"CA")
   sl=select()
   save screen to pa
   do case
      case co=="CA" // creditos dados de alta
         if !n_Login()
            Return
         endif
         if !(Autorizado("SUPER") .OR. Autorizado("AUDITOR") .OR. Autorizado("SUPLENTE"))
            Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
            Return
         endif
         lcredal()
      case co=="AC" // autorizaciones de creditos a comercios
         if !n_Login()
            Return
         endif
         if !(Autorizado("SUPER") .OR. Autorizado("AUDITOR") .OR. Autorizado("SUPLENTE"))
            Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
            Return
         endif
         lautcre()
      case co=="AT" // autorizaciones de Tarjetas de creditos a comercios
         if !n_Login()
            Return
         endif
         if !(Autorizado("SUPER") .OR. Autorizado("AUDITOR"))
            Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
            Return
         endif
         lauttarcre()
      case co=="CC" // cuenta corriente de un credito
         lcuecorr()
      case co=="SC" // resumen de las c. corrientes
         if !n_Login()
            Return
         endif
         if !(Autorizado("SUPER") .OR. Autorizado("AUDITOR"))
            Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
            Return
         endif
         lrescuecorr()
      case co=="TC" // tabla de monto de cuotas
         if !n_Login()
            Return
         endif
         if !(Autorizado("SUPER") .OR. Autorizado("AUDITOR"))
            Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
            Return
         endif
         tablamontocuota()
      case co=="RE" // recibos emitidos
         if !n_Login()
            Return
         endif
         if !(Autorizado({"SUPER","SUPLENTE"}) .OR. Autorizado("AUDITOR"))
            Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
            Return
         endif
         //lrecibos()
         LstReci("N")
      case co=="REI" // recibos emitidos
         if !n_Login()
            Return
         endif
         if !(Autorizado("SUPER") .OR. Autorizado("AUDITOR"))
            Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
            Return
         endif
         //lrecibos()
         LstReci("S")
      case co=="REM" // recibos emitidos
         if !n_Login()
            Return
         endif
         if !(Autorizado("SUPER") .OR. Autorizado("AUDITOR"))
            Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
            Return
         endif
         //lrecibos()
         LstReci("M")
   endcase
   restore scree from pa
   select (sl)
return

Procedure infCompFiscales(cod,cred)
   local barg:=cod+str(cred,10)
   local h
   local aRecCta
   rec_fac->(dbsetorder(1))
   cta_cte->(dbsetorder(1))
   if !cta_cte->(cmpreturn(barg,,1,.f.))
      if mae_cred->(codop+str(cred))==barg .and. !Empty(mae_cred->cancelado)
         error("Cuenta con saldo 0 !!!")
      else
         error("Posible error en Indices, verifique...")
      endif
      return
   endif
   h:= 1
   StartPrn(,1)
   ? "FACTURAS ELECTRONICAS"
   ? "Credito",cod,cred
   ? "-----------------------------------------------------------------"
   ? "     Fecha    Comprobante            Importe"
   ? "-----------------------------------------------------------------"
   aRecCta:= {}
   while cta_cte->(!EOF() .and.((codop+str(nrocred))=barg))
      if cta_cte->codint==2 .and. !empty(cta_cte->recibo)
         if rec_fac->(dbseek(cta_cte->(dtos(fecmov)+recibo),.f.))
            if !empty(rec_fac->fiscal)
               jj:= aScan(aRecCta,{|x| x[2]==rec_fac->fiscal})
               if jj==0
                  aAdd(aRecCta,{cta_cte->fecmov,rec_fac->fiscal,cta_cte->(haber-debe)})
               else
                  aRecCta[jj,3]+= cta_cte->(haber-debe)
               endif
            endif
         endif
      endif
      cta_cte->(dbskip())
   enddo
   aRecCta:= aSort(aRecCta,,,{|x,y| dtos(x[1])+x[2]<dtos(y[1])+y[2]})
   for jj:= 1 to len(aRecCta)
   ? "    ",aRecCta[jj,1],aRecCta[jj,2],str(aRecCta[jj,3],15,2)
   end for
   EJECT
   Endprn()
Return


Procedure InfCueCor(cod,cred)
   local pa,abimpr,osel,iord,oreg,dfound,barg
   local jj
   local aRecCta
   LOCAL H:=1
   save screen to pa
   private subtit
   osel=select()
   select con_res
   nit=lastrec()
   private t[nit],l:={}
   afill(t,0)
   go top
   do while !eof()
      aadd(l,alltrim(descrip))
      skip
   enddo
   select cta_cte
   iord=indexord()
   oreg=recno()
   set order to 1
   barg=cod+str(cred,10)
   dfound=cmpreturn(barg,,1,.f.)
   if !dfound
      if mae_cred->(codop+str(cred))==barg .and. !Empty(mae_cred->cancelado)
         error("Cuenta con saldo 0 !!!")
      else
         error("Posible error en Indices, verifique...")
      endif
      rest scree from pa
      select cta_cte
      set order to iord
      go (oreg)
      select (osel)
      return
   endif
   StartPrn(,1)
   imtitanic(@h,,cod,cred)
   aRecCta:= {}
   while (!EOF()).and.((codop+str(nrocred))=barg)
      aAdd(aRecCta,{recno(),dtos(fecalt)+recibo+str(recno())})
      dbskip()
   enddo
   aRecCta:= aSort(aRecCta,,,{|x,y| x[2]<y[2]})

   aCSV:= ""
   tab:= chr(9)
   cr:= chr(10)
   aCSV+= tab+"CUENTA CORRIENTE CREDITO"+cr
   aCSV+= "NOMBRE"+tab+mae_cli->nombre+cr
   aCSV+= "DNI"+tab+str(mae_cli->codigo)+cr
   aCSV+= "CREDITO"+tab+alltrim(cod)+" "+alltrim(str(cred))+cr
   aCSV+= "FECHA"+tab+"DETALLE"+tab+"DEBE"+tab+"HABER"+tab+"SALDO"+cr
   /* capital + interes por sistema frances
aCSV+= dtoc(mae_cred->fecalta)+tab+"CAPITAL"+tab+strtran(Transform(mae_cred->capital,"9999999.99"),".",",")+tab+tab+strtran(Transform(mae_cred->capital,"9999999.99"),".",",")+cr
auxSaldo:= mae_cred->capital
int_cuota:= round(mae_cred->(impcuota-(capital/cuotas)),2)
redondeo:= round((mae_cred->(impcuota*cuotas))-((int_cuota*9)+mae_cred->capital),2)
dCorte:= nil
if en_ajc(cod,cred)
   if !empty(caj_cred->fec2)
      dCorte:= fstday(caj_cred->fec2)
   endif
endif
for cc:= 1 to mae_cred->cuotas
   dVto:= fstday(VencimCuot(cc))
   if dcorte==nil .or. dVto<=dcorte
      auxSaldo+= int_cuota+redondeo
      aCSV+= dtoc(dVto)+tab+"INTERES COMPENSATORIO"+tab+strtran(Transform(int_cuota+redondeo,"9999999.99"),".",",")+tab+tab+strtran(Transform(auxSaldo,"9999999.99"),".",",")+cr
      redondeo:= 0
   endif
end for
*/
   mSald=0
   mDebe= 0
   mHaber=0
   abimpr=.f.
   aResumen:={}
   for jj:= 1 to len(aRecCta)
   cta_cte->(dbgoto(aRecCta[jj,1]))
   xpos:= aScan(aResumen,{|x| x[1]==cta_cte->codint})
   if xpos==0
      aAdd(aResumen,{cta_cte->codint,0,0})
      xpos:= len(aResumen)
   endif
   aResumen[xpos,2]+= cta_cte->debe
   aResumen[xpos,3]+= cta_cte->haber
   xcyo:= .f.
   //if codint<>1 //sf
   aCSV+= dtoc(fecmov)+tab
   //endif
   ? dtoc(fecmov)+" "
   if USERID="SEG"
      if codint==2
         des:= "PAGO SEG... "
      else
         des:= "SEG. VIDA.. "
      endif
   else
      if USERID="CER"
         des="ACT. X CER. "
      else
         des=con_res->(cmpreturn(cta_cte->codint,{||alltrim(descrip)},1,.f.))
      endif
   endif
   do case
      case codint=1
         des+=" (F. "+alltrim(mae_cred->(cmpreturn(barg,{||factura},3,,.f.)))+")"
      case codint>=2
         if USERID="SEG" .and. mae_cred->fecalta>=ctod("13/03/2013")
            des+=" "+alltrim(str(cuota+1))+" "+alltrim(recibo)
         else
            des+=" "+alltrim(str(cuota))+" "+alltrim(recibo)
         endif
         if !empty(recibo2) .and. recibo<>recibo2
            des+="/"+alltrim(recibo2)
         endif
         if rec_fac->(dbseek(cta_cte->(dtos(fecmov)+recibo),.f.))
            if rec_fac->aboco==-1
               xcyo:= .t.		   
            endif
         endif
   endcase
   //if codint<>1 //SF
   aCSV+= AllTrim(des)+tab
   //endif
   ?? PadR(AllTrim(des),36)
   if round(debe,3)<>0.000
      //if codint<>1 //SF               1234567890
      aCSV+= strtran(Transform(debe,"999999999.99"),".",",")+tab+tab
      //endif
      ??Transform(debe,"999999999.99")+space(13)
      msald=msald+debe
      t[codint]+=debe
   else
      //if codint<>1 //SF
      aCSV+= tab+strtran(Transform(haber,"999999999.99"),".",",")+tab
      //endif
      ??space(13)+Transform(haber,"999999999.99")
      msald=msald-haber
      t[codint]-=haber
   endif
   mDebe+=debe
   mhaber+=haber
   //if codint<>1 //SF
   aCSV+= strtran(Transform(msald,"999999999.99"),".",",")+cr
   //endif
   ??Transform(msald,"999999999.99")
   if xcyo
      ?? " ADRIANA BLANCO"
   endif
   imtitanic(@H,ObtUltLin()-2,cod,cred)
   end for
   If abimpr
   ClosePrn()
   op:=0
   else
   ?
   ? "RESUMEN"
   tdebe:= thaber:= 0
   For I:= 1 to len(aResumen)
   des=con_res->(cmpreturn(aResumen[i,1],{||alltrim(descrip)},1,.f.))
   ? des,str(aResumen[i,2],14,2),str(aResumen[i,3],14,2)
   tdebe+= aResumen[i,2]
   thaber+= aResumen[i,3]
   EndFor
   ? space(12),str(tdebe,14,2),str(thaber,14,2),str(tdebe-thaber,14,2)
   Eject
   EndPrn()
   endif
   rest scree from pa
   select cta_cte
   set order to iord
   go (oreg)
   select (osel)
   print2excel(aCSV)
return

function print2excel(aCSV)
   if confirm("Exportar a Planilla de Calculo",{"No","Si"})==2
      __run("chmod 777 ctacte.csv")
      memowrit("ctacte.csv",aCSV)
      __run("chmod 777 ctacte.csv")
      __run("libreoffice --nologo --calc ctacte.csv")
   endif
return

static Procedure imtitanic(hoja,lph,cod,cred)
   if lph==nil
      xz3imptit(@hoja,cod,cred)
      return
   endif
   if !prdev()
      if prow()>lph
         xz3imptit(@hoja,cod,cred)
      endif
   endif
return

static procedure xz3imptit(h,cod,cred)
   local s
   if h>1
      eject
   endif
   ? nExpande("CUENTA CORRIENTE DE UN CREDITO")
   s="Credito: "+cod+" - "+alltrim(str(cred,10))
   subtit="Credito: "+cod+" - "+alltrim(str(cred,10))
   s+=" Solicitante:"
   nn=mae_cred->(cmpreturn(cod+str(cred,10),{||codsolic},3,,.f.))
   s+=alltrim(nn)+"  "
   s+=mae_cli->(cmpreturn(mae_cred->codsolic,{||nombre},1,,.f.))
   s+="  Hoja:"+Transform(h,"999")
   ? s
   ?
   ?empresa
   ? direcc+" "+telef
   ?replicate("-",80)
   ?"  FECHA DESCRIPCION DEL MOVIMIENTO                  DEBE        HABER        SALDO"
   ?REPLICATE("-",80)
   h++
return

static procedure lcredal
   local rx:=24,ry:=13
   private cop1,cop2,fec1,fec2,fact
   private hoja:=1
   //senvir(1)
   cajas(ry-1,rx-2,ry+4,rx+52)
   fec1=fec2:=mydate()
   cop1="   "
   cop2="   "
   do while .t.
      @ry,rx say   "Listar desde el dia:" color ngetcolor(6) get fec1
      @ry+1,rx say "       hasta el dia:" color ngetcolor(6) get fec2;
         valid (fec1<=fec2).or.(lastkey()=K_UP)
      @ry+2,rx say "Listar desde cod.op:" Color nGetColor(6) Get cop1;
         picture "@!"  valid {|| xx:= ayuCodOper(cop1),;
         Say(MAE_OPER->DESCRIP,ry+2,rx+25),xx}
      @ry+3,rx say "       hasta cod.op:" Color nGetColor(6) Get cop2;
         Picture "@!"  valid {|| xx:= ayuCodOper(cop2),;
         Say(MAE_OPER->DESCRIP,ry+3,rx+25),xx.and.(cop2>=cop1);
         .or.(lastkey()=K_UP)}
      read
      if (lastkey()=27)
         exit
      endif
      imlcreda()
   enddo
   //senvir(0)
return

function cotidolar(_fecha)
   if _fecha>=ctod("07/04/2026") //dia que se dio el primer credito en dolares
      cotifec->(dbseek(_fecha,.t.)) //para que se posicione en el siguiente
      cotifec->(dbskip(-1))                       
      return cotifec->cotidol 
   endif
return nil


static procedure imlcreda()
   local pa,abimpr:=.f.
   local tops,topcar,topc,topt,topi,tfec,tfei,tfet,tgec,tgei,tges,tgecar,tget,nocred,nfcred,ntcred
   private nind1
   hoja:=1
   save screen to pa
   fact=fec1
   naux=GetNomDbfAux("CRED")
   dbcreate(naux,{{"fecha","D",8,0},{"CODOP","C",3,0},{"NROCRED","N",10,0},;
      {"HORA","N",5,2},;
      {"codis","N",8,0},;
      {"codig","N",8,0},;
      {"fecvto","D",8,0}})
   nind1=GetNomDbfAux("CRED",OrdBagExt())
   nUse(naux,{},.f.,.t.) // noshare & new
   index on dtos(fecha)+codop+str(nrocred) to (nind1)
   narea=select()
   select mae_cred
   omcred=indexord()
   set order to 4
   DBSeek(Dtos(fec1),.t.)
   do while !EOF() .and. fecalta<=fec2 .and.!abimpr
   if codop>=cop1 .and. codop<=cop2
      (narea)->(Ndbappend())
      replace (narea)->fecha with fecalta, (narea)->codop with codop,;
         (narea)->nrocred with nrocred,(narea)->hora with horaalta,;
         (narea)->codis with codsolic,(narea)->codig with codgara,;
         (narea)->FecVto with FecVto
   endif
   skip
   if(lastkey()=27,abimpr:=.t.,0)
   work()
   enddo
   select (narea)
   go top
   if eof() .or. abimpr
      error("No hay creditos que listar")
      imlcasal()
      restore screen from pa
      return
   endif
   startprn(,1)
   if !PrDev()
      addproceso("SUBDIARIO ALTAS","SUBDIARIO ALTAS "+dtoc(fec1)+"-"+dtoc(fec2)+" "+cop1+"-"+cop2)
      _xp:= procesos->(recno())
   else
      _xp:= 0
   endif

   aResult:= {}

   fact=fecha
   copact=codop
   totgseg:= 0
   tgec=0
   tgeche= 0
   tgei=0
   tget=0
   tges=0
   tgecar=0
   tgeseg:= 0
   ntcred=0
   do while !eof().and.!abimpr
   imlcatit(@hoja)
   tfes=0
   tfecar=0
   tfeseg:= 0
   tfec=0
   totchef=0
   tfei=0
   tfet=0
   nfcred=0
   do while !eof() .and. fact==fecha .and. !abimpr
      imlcatit(@hoja,60)
      ?
      ?nnegrita("CODIGO DE OPERACION: "+copact+" ";
         +mae_oper->(cmpreturn(copact,{||descrip},1,,.t.)))
      ?
      topcar:= 0
      topseg:= 0
      segcob:= 0
      tops=0
      totche=0
      topc=0
      topi=0
      topt=0
      nocred=0
      enDolares:= val(mae_oper->(cmpreturn(copact,{|| str(moneda)},1,,.t.)))==2
      do while !eof() .and. codop==copact .and. fact==fecha .and. !abimpr
         barg=codop+str(nrocred)
         ?dtoc(fecha)+" "+SubStr(dtoc(FecVto),4)+"  "+codop+"- ";
            +transform(nrocred,"@B 999999")
         ??""+mae_cli->(cmpreturn((narea)->codis,{||Str(CODIGO)+" "+NOMBRE},1,.f.,.t.))
         select mae_cred
         ??" "+cmpreturn(barg,{||str(capital,09,0)},3,.f.)
         ??transform(cuotas," 99 ")
         ??Str(impcuota,08,0)+" "
         ??transform(cuotas*impcuota,"999999999")+" "
         ??transform(sellado,"9999999")
         ??transform(cargos,"9999999")
         ??transform(seguro*(cuotas-(if(fact<ctod("13/03/2013"),1,0))),"9999999")
         if !(nArea)->codig==0
            ? "   Gar."+mae_cli->(cmpreturn((narea)->codig,{||Str(CODIGO)+" "+NOMBRE},1,.f.,.t.))
         endif

         if !empty(cheque)
            ? "        operacion con cheque n§:"+AllTrim(cheque)+" $"+alltrim(str(pagado,10,2))
            totche+= pagado
         endif
         topc+=capital
         topi+=impcuota
         topt+=cuotas*impcuota
         tops+=Sellado
         topcar+= cargos
         topseg+= seguro*(cuotas-(if(fact<ctod("13/03/2013"),1,0)))
         if fact>=ctod("13/03/2013")
            segcob+= seguro
            totgseg+= seguro
         endif
         nocred++
   
         xxsuc:= val(substr(mae_cred->factura,2,1))
   
         xxpos:= aScan(aResult,{|x| x[1]==xxsuc})
         if xxpos==0
            aAdd(aResult,{xxsuc,0,0,0,0,0})
            xxpos:= len(aResult)
         endif
         aResult[xxpos,2]++
         aResult[xxpos,3]+= capital
         if fact>=ctod("13/03/2013")
            aResult[xxpos,4]+= seguro
         endif
         aResult[xxpos,5]+= cargos
         aResult[xxpos,6]+= sellado
	  
         select (narea)
         skip
         if(lastkey()=27,abimpr:=.t.,0)
         work()
         imlcatit(hoja,60)
         enddo
     
         ?replicate("-",131)
         ?"Totales del Codigo de Operacion --->"+" Numero de creditos: ";
            +str(nocred,4)+space(53-39)
         ??transform(topc,"99999999999")
         ??"    "
         ??transform(topi,"99999999")+" "
         ??transform(topt,"999999999")+" "
         ??transform(tops,"9999999")
         ??transform(topcar,"9999999")
         ??transform(topseg,"9999999")
         if topseg>0
            ? "        total de seguro cobrado con el credito"+str(segcob,10,0)
         endif
         if totche>0
            ? "        total op. con cheque:"+transform(totche,"9999999999")
         endif
         ?
         if enDolares
            //buscar cotizacion del dia anterior
            _coti:= cotidolar(fact)
            if _coti<>nil
               ? PadR("Creditos en Dolares Pesificados: Cotizacion "+alltrim(str(_coti,10,2)),75)
               ??transform(topc*_coti,"99999999999")                                           
               ??"    "                                                                  
               ??transform(topi*_coti,"99999999")+" "
               ??transform(topt*_coti,"999999999")+" "
               ??transform(tops*_coti,"9999999")
               ??transform(topcar*_coti,"9999999")
               ??transform(topseg*_coti,"9999999")
               if topseg>0
                  ? "        total de seguro cobrado con el credito"+str(segcob*_coti,10,0)
               endif
               if totche>0
                  ? "        total op. con cheque:"+transform(totche*_coti,"9999999999")
               endif
            endif
         endif
         imlcatit(@hoja,60)
         if !enDolares
            tfes+=tops
            tfecar+= topcar
            tfeseg+= topseg
            tfec+=topc
            totchef+= totche
            tfei+=topi
            tfet+=topt
         endif
         nfcred+=nocred
         copact=codop
      enddo
      ?"Totales de la Fecha --------------->"+" Numero de creditos: ";
         +str(nfcred,4)+space(53-39)
      ??transform(tfec,"99999999999")
      ??"    "
      ??transform(tfei,"99999999")+" "
      ??transform(tfet,"999999999")+" "
      ??transform(tfes,"9999999")
      ??transform(tfecar,"9999999")
      ??transform(tfeseg,"9999999")
      if totchef>0
         ? "        total op. con cheque:"+transform(totchef,"9999999999")
      endif
      tgec+=tfec
      tgei+=tfei
      tget+=tfet
      tges+=tfes
      tgecar+= tfecar
      tgeseg+= tfeseg
      tgeche+= totchef
      ntcred+=nfcred
      fact=fecha
   enddo
   ?
   ?"TOTALES GENERALES ----------------->"+" Numero de creditos: ";
      +str(ntcred,4)+SPACE(53-40)
   ??transform(tgec,"999999999999")
   ??space(10)
   ??transform(tget,"999999999999")+" "
   ??transform(tges,"9999999")
   ??transform(tgecar,"9999999")
   ??transform(tgeseg,"9999999")
   if tgeche>0
      ? "        total op. con cheque:"+transform(tgeche,"9999999999")
   endif
   setcomp(.f.)
   //sumar el total de infocome del dia
   xtotic:= 0
   xtoticsv:= 0
   xtoticok:= 0
   xtoticmal:= 0
   infocome->(dbSetOrder(2))
   infocome->(dbSeek(dtos(fec1),.t.))
   while infocome->(!Eof() .and. fecha<=fec2)
      if infocome->status=="V"
         xtoticsv++
      else
         if infocome->datosok=="S"
            xtoticok++
         else
            xtoticmal++
         endif
      endif
      xtotic++
      infocome->(dbSkip())
   enddo
   ? "TOTAL DE INFOCOME:",str(xtotic,4)
   ? "    SIN CONFIRMAR:",str(xtoticsv,4)
   ? "       RECHAZADOS:",str(xtoticmal,4)
   ? "            APTOS:",str(xtoticok,4)
   ?
   //informe de actas firmadas
   totActaFI:= 0
   totDeuda:= 0
   xxpv:= .t.
   cardolar->(dbSetOrder(2))
   cardolar->(dbGotop())
   while cardolar->(!Eof() .and. Fecha<=Fec2)
      if cardolar->deuda>0
         if cardolar->FecActa>=Fec1 .and. cardolar->FecActa<=Fec2
            if xxpv
               ? nNegrita("Actas Firmadas")
               xxpv:= .f.
            endif
            mae_cred->(cmpreturn(cardolar->codop+str(cardolar->nrocred,10),,3,,.f.))
            mae_cli->(cmpreturn(mae_cred->codsolic,,1,,.f.))
            setcomp(.t.)
            ? cardolar->fecActa,cardolar->fecha,cardolar->codop,cardolar->nrocred,mae_cred->codsolic,mae_cli->nombre,cardolar->deuda
            setcomp(.f.)
            totActaFI++
            totDeuda+= cardolar->deuda
         endif
      endif
      cardolar->(dbSkip())
   enddo
   if !xxpv
      ? "Total de Actas Firmadas:",str(totActaFI,10)," por $",str(totDeuda,10,2)
   endif
   ?
   ? "Resumen por sucursal:"
   SetComp(.t.)
   for xxpos:= 1 to len(aResult)
   ? "Sucursal: "+str(aResult[xxpos,1],2),"Creditos: "+str(aResult[xxpos,2],4),"Capital:"+str(aResult[xxpos,3],14,2),"Sellados:"+str(aResult[xxpos,6],12,2),"Seguro:"+str(aResult[xxpos,4],9,2),"Cargos:"+str(aResult[xxpos,5],5,2)
   endfor
   SetComp(.f.)
   eject
   endprn(,,,,,pSubdiarios)
   restore screen from pa
   if _xp>0
      endproceso(,_xp)
   endif
   imlcasal()
return

static procedure imlcasal
   select (narea)
   nuse()
   fErase(naux)
   fErase(nind1)
   select mae_cred
   set order to (omcred)
return

static procedure imlcatit(h,lph)
   if lph==nil
      xximptit(@h)
      return
   endif
   if !prdev()
      if prow()>lph
         xximptit(@h)
      endif
   endif
return

static procedure xximptit(h)
   local s
   if h>1
      eject
   endif
   if prdev()
      ?
      ?
      ?
   endif
   setcomp(.f.)
   ? nExpande("LISTADO DE CREDITOS DADOS DE ALTA")
   ? nNegrita("Desde el "+DtoC(fec1)+" al "+DtoC(fec2))
   ? nNegrita("Codigos de op.: "+allTrim(cop1)+" al "+allTrim(cop2))
   ??"                      Hoja:"+Transform(h,"999")
   ?
   ? nNegrita(empresa)
   ?? "    Movimientos del dia: "+nNegrita(Dtoc(fact))
   setcomp(.t.)
   ?replicate("-",131)
   ?"FECHA   1§VTO    CREDITO     NOMBRE DEL SOLICITANTE         "
   ??"                    CAPITAL  #C  MONTO C.  TOTAL  SELLADO CARGOS SEG."
   ?REPLICATE("-",131)
   h++
return



//**** AUTORIZACIONES DE CREDITOS ***** ........................................

static procedure lautcre()
   local rx:=34,ry:=11
   private fec1,fec2,come1,come2,fact
   private hoja:=1
   //senvir(1)
   cajas(ry-1,rx-2,ry+4,rx+32)
   fec1=fec2:=mydate()
   come1=0
   come2=0
   do while .t.
      @ry,rx say   "Listar desde el dia..:" color ngetcolor(6) get fec1
      @ry+1,rx say "       hasta el dia..:" color ngetcolor(6) get fec2 ;
         valid (fec1<=fec2).or.(lastkey()=K_UP)
      @ry+2,rx say "Listar desde comercio:" color ngetcolor(6) get come1;
         picture "99999" valid {|| xx:= ayuComercios(@come1),xx}
      @ry+3,rx say "       hasta comercio:" color ngetcolor(6) get come2;
         picture "99999" valid {|| xx:= ayuComercios(@come2),xx .and. come2>=come1;
         .OR. LASTKEY()=K_UP}
      read
      if (lastkey()=27)
         exit
      endif
      imlautcre()
   enddo
return

static procedure imlautcre()
   local pa,abimpr:=.f.
   local tfec,tfeta,tfet,tgec,tgeta,tget
   local tcoc,tcota,tcot
   local nfau,ncau,ntau
   private ract
   private fact,cact
   hoja:=1
   save screen to pa
   fact=fec1
   naux=GetNomDbfAux("LAUTO")
   work()
   select mae_cli
   ract=recno()
   select autoriza
   COPY STRUCT to &naux
   work()
   nUse(naux,{},.f.,.t.) // noshare & new
   work()
   index on dtos(fecha)+str(comercio) to (left(naux,8))
   work()
   set index to (left(naux,8))
   narea=select()
   select autoriza
   omcred=indexord()
   set order to 2
   go top
   do while !EOF().and.!abimpr
   if fecha>=fec1 .and. fecha<=fec2
      (narea)->(Ndbappend())
      replace (narea)->fecha with fecha, (narea)->nautor with nautor,;
         (narea)->comercio with comercio,(narea)->moneda with moneda,;
         (narea)->CUOTAS with CUOTAS,(narea)->hora with hora,;
         (narea)->codigo with codigo,(narea)->tasaint with tasaint,;
         (narea)->codop with codop,(narea)->seven with seven,;
         (narea)->montotar with montotar,(narea)->montocred with montocred,;
         (narea)->userid with userid,(narea)->total with total,;
         (narea)->capital with capital
   endif
   skip
   if(lastkey()=27,abimpr:=.t.,0)
   work()
   enddo
   select (narea)
   go top
   if eof() .or. abimpr
      error("No hay autorizaciones que listar")
      imlausal()
      restore screen from pa
      return
   endif
   startprn(,1)
   fact=fecha
   cact=comercio
   tgec=0  // t. gral de capital
   tgeta=0 // t. gral de monto de cuota
   tget=0  // t. gral de columna 'total'
   ntau=0  // num tot de aut.

   tfec=0
   tfeta=0
   tfet=0
   nfau=0

   tcoc=0
   tcota=0
   tcot=0
   ncau=0

   do while !eof().and.!abimpr
   imlautit()
   do while fact==fecha .and. cact==comercio .and. !abimpr
      ?str(nautor)+"  "+str(codigo)+" "
      if mae_cli->(cmpreturn((narea)->codigo,,1,.f.))
         ??left(mae_cli->nombre,28)
      else
         ??space(28)
      endif
      ??" "+str(capital)
      ??transform(cuotas," 99  ")
      ??str(total/cuotas,10,2)
      ??" "
      ??str(total)+"  "
      ??Left(n_WhoAmI(UserID),10)
      tcoc+=capital
      tcota+=total/cuotas
      tcot+=total
      ncau++
      tfec+=capital
      tfeta+=total/cuotas
      tfet+=total
      nfau++
      ntau++
      skip
      if(lastkey()=27,abimpr:=.t.,0)
      work()
      imlautit(hoja,ObtUltLin()-4)
      enddo
      if cact!=comercio .or. fact!=fecha
         ?replicate("-",96)
      endif
      if (cact!=comercio).OR.(fact!=fecha)
         tgec+=tcoc
         tgeta+=tcota
         tget+=tcot
         ?
         ?"Totales del Comercio --->"+" N§ de autoriz.:"
         ??str(ncau,4)
         ??transform(tcoc,"9999999999.99")
         ??transform(tcota,"999999999999.99")
         ??transform(tcot,"99999999.99")
         tcoc=0
         tcota=0
         tcot=0
         ncau=0
         cact=comercio
      endif
      if fact!=fecha
         tgec+=tfec
         tgeta+=tfeta
         tget+=tfet
         ?
         ?"Totales de la Fecha ---->"+" N§ de autoriz.:"
         ??str(nfau,4)
         ??transform(tfec,"9999999999.99")
         ??transform(tfeta,"999999999999.99")
         ??transform(tfet,"99999999.99")
         tfec=0
         tfeta=0
         tfet=0
         nfau=0
         fact=fecha
      endif
   enddo
   ?
   ?"TOTALES GENERALES ------>"+" N§ de autoriz.:"
   ??str(ntau,4)
   ??transform(tgec,"9999999999.99")
   ??transform(tgeta,"999999999999.99")
   ??transform(tget,"99999999.99")
   if !prdev()
      ??chr(27)+"P"
   endif
   eject
   endprn()
   restore screen from pa
   imlausal()
return

static procedure imlausal
   select mae_cli
   go (ract)
   select (narea)
   set index to
   nuse()
   delete file &naux.
   delete file (left(naux,8)+OrdBagExt())
return

static procedure imlautit(h,lph)
   if lph==nil
      xx2imptit(@hoja)
      return
   endif
   if !prdev()
      if prow()>lph
         xx2imptit(@h)
      endif
   endif
return

static procedure xx2imptit(h)
   local s
   if h>1
      eject
   endif
   if prdev()
      ?
      ?
      ?
   endif
   setcomp(.f.)
   s="LISTADO DE AUTORIZACIONES"
   if !prdev()
      ??chr(27)+"P"
   endif
   ??space(38-len(s))+nexpande(s)
   s="Desde el "+DtoC(fec1)+" al "+DtoC(fec2)+" ; Comercios: "
   s+=ltrim(str(come1))+" al "+ltrim(str(come2))
   ?space((76-len(s))/2)+s+space((76-len(s))/2-4)
   ??"Hoja:"+Transform(h,"999")
   ?
   ?empresa
   ??space(25-len(empresa))+nsubraya("Hoja actual")+":     dia: "+Dtoc(fact)
   s=direcc+" "+telef
   ?ncomprime(s)+space(30-len(s)/2)+"    comercio: "+ltrim(str(cact))+" - "+comercio->(cmpreturn(cact,{||nombre},1,,.f.))
   IF !PRDEV()
      ??chr(27)+"M"
   endif
   ?replicate("-",96)
   ?"NUM.AUTOR.  COD.CLI. NOMBRE DEL CLIENTE              CAPITAL #C"
   ??"    MONTO C.    TOTAL    OPERADOR"
   ?REPLICATE("-",96)
   h++
return


//**** AUTORIZACIONES DE TARJETAS DE CREDITOS ***** ........................................

static procedure lauttarcre()
   local rx:=34,ry:=11
   private fec1,fec2,come1,come2,fact
   private hoja:=1
   cajas(ry-1,rx-2,ry+4,rx+32)
   fec1=fec2:=mydate()
   come1=0
   come2=0
   do while .t.
      @ry,rx say   "Listar desde el dia..:" color ngetcolor(6) get fec1
      @ry+1,rx say "       hasta el dia..:" color ngetcolor(6) get fec2 ;
         valid (fec1<=fec2).or.(lastkey()=K_UP)
      @ry+2,rx say "Listar desde comercio:" color ngetcolor(6) get come1;
         picture "99999" valid {|| xx:= ayuComercios(@come1),xx}
      @ry+3,rx say "       hasta comercio:" color ngetcolor(6) get come2;
         picture "99999" valid {|| xx:= ayuComercios(@come2),xx .and. come2>=come1;
         .OR. LASTKEY()=K_UP}
      read
      if (lastkey()=27)
         exit
      endif
      imlauttar()
   enddo
return

static procedure imlauttar()
   local pa,abimpr:=.f.
   local tfec,tfeta,tfet,tgec,tgeta,tget
   local tcoc,tcota,tcot
   local nfau,ncau,ntau
   private ract
   private fact,cact
   hoja:=1
   save screen to pa
   fact=fec1
   naux=GetNomDbfAux("LAUTO")
   work()
   select mae_cli
   ract=recno()
   select auto_cup
   COPY STRUCT to &naux
   work()
   nUse(naux,{},.f.,.t.) // noshare & new
   work()
   index on dtos(fecha)+str(comercio) to (left(naux,8))
   work()
   set index to (left(naux,8))
   narea=select()
   select auto_cup
   omcred=indexord()
   set order to 1
   go top
   do while !EOF().and.!abimpr
   if (fecha>=fec1 .and. fecha<=fec2) .and. (comercio>=come1 .and. comercio<=come2) .and. !anulado
      (narea)->(Ndbappend())
      replace (narea)->fecha with fecha, (narea)->nautor with nautor,;
         (narea)->comercio with comercio,(narea)->ntarj with ntarj,;
         (narea)->CUOTAS with CUOTAS,(narea)->hora with hora,;
         (narea)->codigo with codigo,(narea)->userid with userid,;
         (narea)->total with total,(narea)->impcuota with impcuota,;
         (narea)->nrocupon with nrocupon
   endif
   skip
   if(lastkey()=27,abimpr:=.t.,0)
   work()
   enddo
   select (narea)
   go top
   if eof() .or. abimpr
      error("No hay autorizaciones que listar")
      imlausaltar()
      restore screen from pa
      return
   endif
   startprn(,1)
   fact=fecha
   cact=comercio
   tgeta=0 // t. gral de monto de cuota
   tget=0  // t. gral de columna 'total'
   ntau=0  // num tot de aut.

   tfeta=0
   tfet=0
   nfau=0

   tcota=0
   tcot=0
   ncau=0

   do while !eof().and.!abimpr
   imlautittar()
   do while fact==fecha .and. cact==comercio .and. !abimpr
      ?str(nautor)+"  "+str(codigo)+" "
      if mae_cli->(cmpreturn((narea)->codigo,,1,.f.))
         ??left(mae_cli->nombre,28)
      else
         ??space(28)
      endif
      ??transform(cuotas," 99  ")
      ??str(total/cuotas,10,2)
      ??" "
      ??str(total)+"  "
      ??n_WhoAmi(userid)
      tcota+=total/cuotas
      tcot+=total
      ncau++
      tfeta+=total/cuotas
      tfet+=total
      nfau++
      ntau++
      skip
      if(lastkey()=27,abimpr:=.t.,0)
      work()
      imlautittar(hoja,ObtUltLin()-4)
      enddo
      if cact!=comercio .or. fact!=fecha
         ?replicate("-",96)
      endif
      if (cact!=comercio).OR.(fact!=fecha)
         tgeta+=tcota
         tget+=tcot
         ?
         ?"Totales del Comercio --->"+" N§ de autoriz.:"
         ??str(ncau,4)
         ??transform(tcota,"999999999999.99")
         ??transform(tcot,"99999999.99")
         tcota=0
         tcot=0
         ncau=0
         cact=comercio
      endif
      if fact!=fecha
         tgeta+=tfeta
         tget+=tfet
         ?
         ?"Totales de la Fecha ---->"+" N§ de autoriz.:"
         ??str(nfau,4)
         ??transform(tfeta,"999999999999.99")
         ??transform(tfet,"99999999.99")
         tfeta=0
         tfet=0
         nfau=0
         fact=fecha
      endif
   enddo
   ?
   ?"TOTALES GENERALES ------>"+" N§ de autoriz.:"
   ??str(ntau,4)
   ??transform(tgeta,"999999999999.99")
   ??transform(tget,"99999999.99")
   if !prdev()
      ??chr(27)+"P"
   endif
   eject
   endprn()
   restore screen from pa
   imlausaltar()
return

static procedure imlausaltar
   select mae_cli
   go (ract)
   select (narea)
   set index to
   nuse()
   delete file &naux.
   delete file (left(naux,8)+OrdBagExt())
return

static procedure imlautittar(h,lph)
   if lph==nil
      xx2imptittar(@hoja)
      return
   endif
   if !prdev()
      if prow()>lph
         xx2imptittar(@h)
      endif
   endif
return

static procedure xx2imptittar(h)
   local s
   if h>1
      eject
   endif
   if prdev()
      ?
      ?
      ?
   endif
   setcomp(.f.)
   s="LISTADO DE AUTORIZACIONES DE TARJETAS DE CREDITOS"
   if !prdev()
      ??chr(27)+"P"
   endif
   ??space(38-len(s))+nexpande(s)
   s="Desde el "+DtoC(fec1)+" al "+DtoC(fec2)+" ; Comercios: "
   s+=ltrim(str(come1))+" al "+ltrim(str(come2))
   ?space((76-len(s))/2)+s+space((76-len(s))/2-4)
   ??"Hoja:"+Transform(h,"999")
   ?
   ?empresa
   ??space(25-len(empresa))+nsubraya("Hoja actual")+":     dia: "+Dtoc(fact)
   s=direcc+" "+telef
   ?ncomprime(s)+space(30-len(s)/2)+"    comercio: "+ltrim(str(cact))+" - "+comercio->(cmpreturn(cact,{||nombre},1,,.f.))
   IF !PRDEV()
      ??chr(27)+"M"
   endif
   ?replicate("-",96)
   ?"NUM.AUTOR.  COD.CLI. NOMBRE DEL CLIENTE            #C"
   ??"    MONTO C.    TOTAL    OPERADOR"
   ?REPLICATE("-",96)
   h++
return




//**** CUENTA CORRIENTE DE UN CREDITO ***** ..................................

static procedure lcuecorr()
   local rx:=28,ry:=14
   local pa
   private ncodop,nrocrr
   private hoja:=1
   save screen to pa
   fec1=fec2:=mydate()
   do while .t.
      ncodop="   "
      nrocrr=0
      cajas(ry-1,rx-2,ry+2,rx+34)
      @ry,rx say "Ingrese Credito:" color ngetcolor(6) Get ncodop Picture "@!" Valid {|| xx:= ayuCodOper(nCodop),Say(MAE_OPER->DESCRIP,ry+1,rx),xx}
      @ry,rx+21 say "-" color ngetcolor(6) Get nrocrr Picture "9999999999" Valid mae_cred->(cmpreturn(nCodOp+Str(nroCrr,10),,3,.f.))
      Read
      if (lastkey()=27)
         exit
      endif
      nCodop:= mae_cred->codop
      Mae_oper->(cmpReturn(nCodop,,1,.f.))
      infcuecor(ncodop,nrocrr)
      rest scree from pa
   enddo
   rest scree from pa
return


//**** RESUMEN DE CUENTAS CORRIENTES ***** ..................................

static procedure lrescuecorr()
   local rx:=28,ry:=15
   local pa
   private ncod1,ncod2,decide
   decide=" "
   private hoja:=1
   //senvir(1)
   save screen to pa
   do while .t.
      ncod1="   "
      ncod2="   "
      deta:= "N"
      cajas(ry-1,rx-2,ry+4,rx+40)
      @ry,rx say   "Listar desde Codigo de Operacion:    " color ngetcolor(6)
      @ry+1,rx say "       hasta Codigo de Operacion:    " color ngetcolor(6)
      @ ry,rx+34 Get ncod1 picture "@!" Valid {|| xx:= ayuCodOper(ncod1),xx} color ngetcolor(6)
      @ ry+1,rx+34 Get ncod2 picture "@!" Valid {|| xx:= ayuCodOper(ncod2),(xx .and. ncod2>=ncod1 ).or. lastkey()=K_UP} color ngetcolor(6)
      @ry+2,rx say "Detallado [S/N]:" color nGetColor(6) get Deta Picture "!" valid deta$"SN"
      Read
      if deta="S"
         @ry+3,rx say "Lista Saldos Nulos: " get decide Pict "!" valid decide$"SN"
         read
      endif
      if (lastkey()=27)
         exit
      endif
      infrescc(ncod1,ncod2,deta=="S")
      rest scree from pa
   enddo
   rest scree from pa
   //senvir(0)
return

function cual
return iif(decide="N",round(msald,2)!=0,.t.)

Procedure InfResCC(ncod1,ncod2,deta)
   local pa,abimpr,osel,iord,oreg,dfound,barg
   LOCAL H:=1,codact,ncredact
   private subtit
   osel=select()
   select con_res
   nit=lastrec()
   private t[nit+1],TT[NIT+1],tg[nit+1],l:={}
   afill(t,0)
   go top
   do while !eof()
      aadd(l,alltrim(descrip))
      skip
   enddo
   mae_cred->(ordSetFocus(3)) // para que no lo haga en cada ciclo
   select cta_cte
   iord=indexord()
   oreg=recno()
   set order to 1
   cred=0
   barg=ncod1
   dfound=cmpreturn(barg,,1,.f.)
   if EOF().or.(codop>ncod2)
      error("No hay creditos que listar")
      rest scree from pa
      select cta_cte
      set order to iord
      go (oreg)
      select (osel)
      return
   endif
   codact=codop
   ncredact=nrocred
   StartPrn(,1)
   abimpr=.f.
   afill(tg,0)
   do while (!EOF()).and.(!Abimpr).and.rangos(codop,,ncod2)
   imtitina(@h,ncod1,ncod2,deta,!deta)
   afill(tt,0)
   do while !eof().and.!abimpr.and.codop==codact
   imtitina(@h,ncod1,ncod2,deta,.t.)
   msald=0
   afill(t,0)
   mae_cred->(dbseek(codAct+str(ncredact,10),.f.)) // el orden debe ser 3 ojo
   if caj_cred->(cmpReturn(mae_cred->(codop+Str(nrocred)),,1,.f.))
   cta_cte->(dbseek(codAct+str(ncredact+1,10),.t.))
   work()
   if(lastkey()=27,abimpr:=.t.,0)
      ncredact=nrocred
   else
      if !(decide="N" .and. mae_cred->cuotadeu=0)
         do while !eof().and.!abimpr.and.nrocred==ncredact
            if round(debe,3)<>0.000
               msald=msald+debe
               t[codint]+=debe
            else
               msald=msald-haber
               t[codint]-=haber
            endif
            skip
         enddo
         t[nit+1]=msald
         if deta
            setComp(.t.)
            ss=codact+"-"+alltrim(str(ncredact),10)
            ?ss+space(13-len(ss))
         endif
         for i=1 to nit+1
            if deta
               ?? transform(abs(t[i]),"999999999.99 ")
            endif
            tt[i]+=abs(t[i])
         next
         if deta
            ?? mae_cred->(Str(CuotAdeu)+"/"+Str(Cuotas))
            setComp(.f.)
         endif
      else
         cta_cte->(dbseek(codAct+str(ncredact+1,10),.t.))
      endif
   endif
   work()
   if(lastkey()=27,abimpr:=.t.,0)
   ncredact=nrocred
   enddo
   SetComp(.t.)
   if deta
      ?replicate('-',80)
      ?'SUBTOTAL:'
   else
      ?mae_oper->(cmpreturn(codact,{|| Descrip},1,.f.)) ':'
   endif
   for i=1 to nit+1
      ?? transform(tt[i],"9999999999.99")
      tg[i]+=tt[i]
   next
   SetComp(.f.)
   ?
   codact:=codop
   enddo
   mae_cred->(ordSetFocus(1))
   ?replicate('-',80)
   SetComp(.t.)
   if deta
      ?'TOTAL...:'
   else
      ?'TOTAL GENERAL ...........:'
   endif
   for i=1 to nit+1
      ?? transform(tg[i],"9999999999.99")
   next
   SetComp(.f.)
   Eject
   If abimpr
      ClosePrn()
   else
      EndPrn()
   endif
   /*op=Confirm("Grafica: ",{"SI","NO"})
if (op=1).and.!(lastkey()=27)
     for i=2 to len(tg)
        tg[i]:=abs(tg[i])
     next
     // mover el saldo al primer lugar, reemplaz. al cap.
     cp=tg[1] // capital
     tg[1]=tg[nit+1]
     l[1]:="Saldo"
     sw=tg[2]
     swl=l[2]
     tg[2]=tg[3]
     l[2]=l[3]
     tg[3]=sw
     l[3]:=swl
     private tn[nit]
     tp:=0
     for i=1 to nit
        tn[i]=tg[i]
        tp+=tg[i]
     next
     subtit="Del Cod. de Oper. "+ncod1+" al "+ncod2
     cuecorgra("Composicion de las C. C.",subtit,tn,l,cp,tp)
endif*/
   rest scree from pa
   select cta_cte
   set order to iord
   go (oreg)
   select (osel)
return


static Procedure imtitina(hoja,cod1,cod2,deta,sen)
   if sen
      //controlar el prow()
      if hoja>1 .and. prow()<(ObtUltLin()-6)
         Return
      endif
   endif
   if hoja>=1
      eject
   endif
   if hoja==1 .or. !prdev()
      ?nNegrita(empresa)
      ?nexpande("SALDOS DE LAS CUENTAS CORRIENTES")
      ?"Desde el codigo "+cod1+"-"+mae_oper->(cmpreturn(cod1,{|| descrip},1,.f.,.t.))
      ?"Hasta el codigo "+cod2+"-"+mae_oper->(cmpreturn(cod2,{|| descrip},1,.f.,.t.))
      ??space(10)+"Hoja:"+Transform(hoja,"999")
   endif
   ?replicate("-",80)
   if deta
      SetComp(.t.)
      ?"   CREDITO "
      for i=1 to con_res->(lastrec())
         ?? "  "
         ??con_res->(cmpreturn(i,{||left(descrip,12)},1,.f.))
      next
      ??"  SALDO"
      SetComp(.f.)
   else
      SetComp(.t.)
      ?"      CODIGOS DE OPERACION    "
      for i=1 to con_res->(lastrec())
         ??" "
         ??con_res->(cmpreturn(i,{||left(descrip,12)},1,.f.))
      next
      ??" SALDO  CUOTAS"
      SetComp(.f.)
   endif
   ?REPLICATE("-",80)
   hoja++
return


//***************************************************************
Procedure TablaMontoCuota
   // Genera tabla de monto de cuotas

   local sl:=select()
   local rx:=24,ry:=17
   private cop,paso,pasopordef
   cajas(ry-1,rx-2,ry+5,rx+52)
   cop="   "
   paso=100
   print:= "L"
   aTasas:= {}
   cambiat:= "N"
   do while .t.
      @ry,rx say " Codigo de operacion:" Color nGetColor(6) Get cop;
         picture "@!"  valid {|| aTasas:= {},tablicod(cop,ry,rx)}
      @ry+1,rx say "               Rango:" Color nGetColor(6) Get paso;
         Picture "99999.99"  valid paso>0
      @ry+2,rx say "        Cambia Tasas:" Color nGetColor(6) Get cambiat Picture "!" valid cambiatas(cambiat,aTasas,cop)
      @ry+4,rx say "L->Laser   M->Matriz de Punto:" Color nGetColor(6) Get print Picture "!" Valid print$"LM"
      read
      if (lastkey()=27)
         exit
      endif
      if empty(aTasas)
         aTasas:= nil
      endif
      imtablacuota(cop,paso,if(print=='L',1,0),aTasas)
   enddo
   select (sl)
return

Function CambiaTas(x,aTasas,codiop)
   local aStr:= {},i,op:= 1,scr:= saveScreen(),GetList:= {},ScrAux
   if x=="S"
   if Empty(aTasas)
      mae_tas->(dbgotop())
      mae_tas->(CmpReturn(codiop,,1,.f.))
      if !(mae_tas->codop==codiop)
         error("No se tienen Tasas para el codigo")
         return .f.
      endif
      do while mae_tas->codop==codiop  .and. mae_tas->(!eof())
         aadd(atasas,mae_tas->({cuotas,tasaint}))
         mae_tas->(dbskip())
      enddo
   endif
   aStr:= {}
   For I:= 1 to len(aTasas)
   aAdd(aStr,str(aTasas[i,1],2)+'|'+str(aTasas[i,2],7,4))
   EndFor
   while .t.
      op:= Confirm("Seleccione:",aStr,5,5,"M",.t.,op)
      if op==0
         exit
      else
      Save Screen To ScrAux
      nRecu(10,10,15,50)
      xTasa:= aTasas[op,2]
      @ 11,11 Say "Tasa:" color nGetColor(6) Get xTasa Picture "99.9999"
      Read
      Restore Screen From ScrAux
      if lastkey()!=27
         aTasas[op,2]:= xTasa
         aStr:= {}
         For I:= 1 to len(aTasas)
         aAdd(aStr,str(aTasas[i,1],2)+'|'+str(aTasas[i,2],7,4))
         EndFor
      endif
      endif
   EndDo
   else
   aTasas:= {}
   endif
   Restore Screen From Scr
Return x$"SN"

Function tablicod(cop,ry,rx)
   local xx
   xx:= ayuCodOper(cop)
   if mae_Oper->(!eof())
      Say(MAE_OPER->DESCRIP,ry,rx+26)
   else
      say(space(25),ry,rx+26)
   endif
   pasopordef:=ObtRango(cop)
   if(pasopordef#0,paso:=pasopordef,0)
   if pasopordef#0
      keyboard chr(13)
   endif
return xx

procedure imtablacuota
   // imprime la tabla de cuotas
   parameters codiop,paso,print,aTasas
   local i,f
   private colancho:=11 //ancho de las columnas en caracteres
   private m_cuotas,m_tasaint,m_npasos,ncol
   private m_cap,m_endcap,m_startcap,nhojas:=1
   private portrait:=.f. //a lo largo?

   // leer las tasas en un array
   private Tasas:={}
   if aTasas==Nil
      mae_tas->(dbgotop())
      mae_tas->(CmpReturn(codiop,,1,.f.))
      if !(mae_tas->codop==codiop)
         error("No se tienen Tasas para el codigo")
         return
      endif
      do while mae_tas->codop==codiop  .and. mae_tas->(!eof())
         aadd(tasas,mae_tas->({cuotas,tasaint}))
         mae_tas->(dbskip())
      enddo
   else
      Tasas:= aTasas
   endif


   if(paso=0,paso:=0.01,0) //evitar error de division o loop infinito
   m_cuotas=len(Tasas)
   m_startcap=mae_oper->capmin
   m_endcap=mae_oper->capmax

   //determinar numero de files (-1) de la tabla
   m_cap=m_startcap
   m_npasos=0
   do while m_cap<m_endcap
      m_npasos++
      m_cap+=paso
   enddo
   m_cap=m_startcap

   //determinar numero de columnas de impresion
   ncol=(m_cuotas+1)*colancho
   postacol=ncol  // el ncol posta,posta (original)

   //calcular dimensiones y orientacion
   if ncol/(m_npasos+1) < 2
      portrait=.t. // entonces va vertical
   else
      portrait=.f.
   endif


   if portrait
      if (m_npasos>150 .or. ncol>120)
         error("La tabla no cabe en una hoja,","aumente el rango...")
         return
      endif
   else
      originalcol=ncol
      do while ncol>220  //reducir el numero de columnas hasta que entren
         nhojas++
         originalcol+=colancho //agregar columna de capital a cada nueva hoja
         ncol=originalcol/nhojas
      enddo
      if (m_npasos>78)
         error("La tabla no cabe en una hoja","aumente el rango...")
         return
      endif
   endif

   //calcular numero de "columnas-cuotas" por hoja
   ncolcuo=int( (ncol/11) )

   // impresion propiamente dicha
   if portrait
      portralis(print)
   else
      landscapis(print)
   endif
return


procedure landscapis(print)
   local i,f
   startprn(,print)
   inits=""
   finis=""
   if !prdev() .and. print==1
      INITS:=chr(27)+"&l1O"
      FINIS:=chr(27)+"&l0O"
   endif

   st:="-----------"
   sb:="----------+"
   ste:="----------+"
   sbe:="----------|"
   sbot:="+-----------"
   sbott:="-----------"
   sbote:="----------+"
   procecuo:=0 //numero de cuotas procesadas

   // strings de inicio y fin de letra para cuadros
   for i=1 to nhojas
      sxx:="Codigo de Operacion: "+alltrim(codiop)+" - "+rtrim(mae_oper->(CmpReturn(codiop,{||descrip},1,.f.)))
      ?inits+nexpande(empresa)+space(20)+NEXPANDE("TABLA DE MONTO DE CUOTA")
      if m_npasos<34
         ?
      endif
      ?"+------------------+"+space(4)+"+"+replicate("-",74)+"+"
      ?"| Fecha de Emision |"+space(4)+"|"+padc(sxx,74)+"|"+space(6)+"Hoja:"+str(i,2)
      ?"|     "+dtoc(mydate())+"     |"+space(4)+"|"+"  Activo  Sucursal  Moneda Firmas Jubilado Mutual Comercio Corte Vencim.  |"
      ?"+------------------+"+space(4)+"|"+mae_oper->("    "+  if(activo,"SI","NO")+"      "+xtos(sucursal)+"     "+IF(moneda=1 .or. moneda=3,"  Pesos  "," Dolares ")+str(firmas,4))
      ??mae_oper->("     "+if(jubilado," SI "," NO ")+"    "+if(mutual," SI "," NO ")+"    ")
      ??mae_oper->(if(comercio," SI "," NO ")+str(diacorte,6))
      ??mae_oper->(str(diavenc,7))+"    |"
      ? "                    "+SPACE(4)+"|  Tasa Int.   Cap.Min.   Cap.Max.  Rango  Imp.Carta  Max.Cuotas  Periodo  |"
      ?mae_oper->("                    "+SPACE(4)+"|"+"  "+str(tasaint)+"   "+str(capmin)+"    "+str(capmax)+""+str(rango)+"   "+str(impcarta)+str(maxcuotas,9)+str(periodo,11))+"     |"
      ?space(24)+"+"+replicate("-",74)+"+"
      if m_npasos<34
         ?
      endif
      s1:="+-----------"
      s2:="| Capital  |"
      s3:="+----------+"
      //determinacion de tipo de letra y margen
      do case
         case Rangos(ncol,124,156)
            //setelite(.t.) //\\
            margen=(156-ncol)/2
         case Rangos(ncol,157,221)
            margen=(220-ncol)/2
            otherwise
            margen=(124-ncol)/2
      endcase
      margen:= 0
      mm=space(margen)
      do case
         case Rangos(m_npasos,38,51)
            //setlpi(8) //\\
            setcomp(.t.)
            setlpi(12)
            setNegrita(.t.)
         case Rangos(m_npasos,51,999)
            setcomp(.t.)
            setlpi(12)
            otherwise
            setcomp(.t.)
            setlpi(12)
            setNegrita(.t.)
      endcase
      for c=1 to ncolcuo-1
         acuota=procecuo+c
         if acuota<=m_cuotas
            s1=s1+if(acuota=m_cuotas,ste,st)
            s2=s2+padc("Cuotas "+alltrim(str(Tasas[acuota,1],3)),10)+"|"
            s3=s3+if(acuota=m_cuotas,sbe,sb)
         endif
      next
      ?mm+s1   //impresion del encabezado
      ?mm+s2
      ?mm+s3
      m_cap:=m_startcap
      for f=1 to m_npasos+1 //loop de filas
         if m_cap>m_endcap
            m_cap=m_endcap
         endif
         ?mm+"|"+str(m_cap,9,2)+" |"
         for c=1 to ncolcuo-1    //loop de columna
            acuota=procecuo+c
            if acuota<=m_cuotas //si es una cuota valida
               valcuo:= getcuota(m_cap,codiop,Tasas[acuota,1])
               //valcuo:=Round( (m_cap*(1+( (Tasas[acuota,1])*Tasas[acuota,2]) ))/(Tasas[acuota,1]),2)
               ??if(valcuo=0,"  - n/d -",str(valcuo,9,2))+" |"
            endif
         next
         m_cap+=paso
      next
      ?mm+sbot
      for c=1 to ncolcuo-1    //loop de columna
         acuota=procecuo+c
         if acuota<m_cuotas //si es una cuota valida
            ??sbott
         endif
      next
      ??sbote+finis     //desactivacion tipo de letra
      do case
         case Rangos(ncol,124,156)
            //setelite(.f.) //\\
            setcomp(.f.)
            setNegrita(.f.)
         case Rangos(ncol,157,221).or.Rangos(m_npasos,51,999)
            setcomp(.f.)
            otherwise
            setcomp(.f.)
            setNegrita(.f.)
      endcase
      setlpi()
      procecuo+=ncolcuo //actualizar numero de cuotas procesadas
      eject
   next
   endprn()
return

procedure portralis(print)
   // impresion vertical de la tabla
   local i,f
   startprn(,print)
   inits=""
   finis=""
   if !prdev() .and. print==1    // codigos de inicializacion
      INITS:=chr(27)+"&l0O"
      FINIS:=chr(27)+"&l0O"
   endif

   st:="-----------"
   sb:="----------+"
   ste:="----------+"
   sbe:="----------|"
   sbot:="+-----------"
   sbott:="-----------"
   sbote:="----------+"
   procecuo:=0 //numero de cuotas procesadas

   // strings de inicio y fin de letra para cuadros
   for i=1 to nhojas

      sxx:="Codigo de Operacion: "+alltrim(codiop)+" - "+rtrim(mae_oper->(CmpReturn(codiop,{||descrip},1,.f.)))
      ?inits
      setelite(.t.)
      ??nexpande(empresa)+space(4)+NEXPANDE("TABLA DE MONTO DE CUOTA")
      ?
      ?space(58)+"Fecha de Emision:"+dtoc(mydate())+space(3)+"Hoja:"+str(i,2)
      ?space(8)+"+"+replicate("-",74)+"+"
      ?space(8)+"|"+padc(sxx,74)+"|"
      ?space(8)+"|"+"  Activo  Sucursal  Moneda Firmas Jubilado Mutual Comercio Corte Vencim.  |"
      ?space(8)+"|"+mae_oper->("    "+  if(activo,"SI","NO")+"      "+xtos(sucursal)+"     "+IF(moneda=1 .or. moneda=3,"  Pesos  "," Dolares ")+str(firmas,4))
      ??mae_oper->("     "+if(jubilado," SI "," NO ")+"    "+if(mutual," SI "," NO ")+"    ")
      ??mae_oper->(if(comercio," SI "," NO ")+str(diacorte,6))
      ??mae_oper->(str(diavenc,7))+"    |"
      ?space(8)+"|  Tasa Int.   Cap.Min.   Cap.Max.  Rango  Imp.Carta  Max.Cuotas  Periodo  |"
      ?mae_oper->(SPACE(8)+"|"+"  "+str(tasaint)+"   "+str(capmin)+"    "+str(capmax)+""+str(rango)+"   "+str(impcarta)+str(maxcuotas,9)+str(periodo,11))+"     |"
      ?space(8)+"+"+replicate("-",74)+"+"
      setelite(.f.)
      ?
      s1:="+-----------"
      s2:="| Capital  |"
      s3:="+----------+"
      do case
         case Rangos(ncol,76,90)
            //setelite(.t.) //\\
            setcomp(.t.)
            setNegrita(.t.)
            margen=(90-ncol)/2
         case Rangos(ncol,91,999)
            setcomp(.t.)
            margen=(120-ncol)/2
            otherwise
            setcomp(.t.)
            setNegrita(.t.)
            margen=abs((76-ncol))/2
      endcase
      margen:= 0
      mm=space(margen)
      do case
         case Rangos(m_npasos,58,102)
            //setlpi(8) //\\
            setcomp(.t.)
            setNegrita(.t.)
            setlpi(12)
         case Rangos(m_npasos,103,999)
            setcomp(.t.)
            setlpi(12)
            otherwise
            setcomp(.t.)
            setNegrita(.t.)
            setlpi(12)
      endcase
      for c=1 to ncolcuo-1
         acuota=procecuo+c
         if acuota<=m_cuotas
            s1=s1+if(acuota=m_cuotas,ste,st)
            s2=s2+padc(alltrim(str(Tasas[acuota,1],3))+" Cuotas",10)+"|"
            s3=s3+if(acuota=m_cuotas,sbe,sb)
         endif
      next
      ?mm+s1
      ?mm+s2
      ?mm+s3
      m_cap:=m_startcap
      for f=1 to m_npasos+1 //loop de filas
         if m_cap>m_endcap
            m_cap=m_endcap
         endif
         ?mm+"|"+str(m_cap,9,2)+" |"
         for c=1 to ncolcuo-1    //loop de columna
            acuota=procecuo+c     //determinar numero exacto de la cuota
            if acuota<=m_cuotas //si es una cuota valida
               valcuo:=Round( (m_cap*(1+( (Tasas[acuota,1])*Tasas[acuota,2]) ))/(Tasas[acuota,1]),2)
               ??if(valcuo=0,"  - n/d -",str(valcuo,9,2))+" |"
            endif
         next
         m_cap+=paso
      next
      ?mm+sbot
      for c=1 to ncolcuo-1    //loop de columna
         acuota=procecuo+c
         if acuota<m_cuotas //si es una cuota valida
            ??sbott
         endif
      next
      ??sbote
      do case
         case Rangos(ncol,124,156)
            //setelite(.f.) //\\
            setcomp(.f.)
            setNegrita(.f.)
         case Rangos(ncol,157,221).or.Rangos(m_npasos,103,999)
            setcomp(.f.)
            otherwise
            setcomp(.f.)
            setNegrita(.f.)
      endcase
      setlpi()
      procecuo+=ncolcuo   //incremento del numero de cuotas procesadas
      //por la cantidad de columnas de la hoja
      eject
   next
   endprn()
return


Function ObtRango(coper)
   // devuelve el rango de un codigo de operacion
return val(mae_Oper->(Cmpreturn(coper,{||rango},1,.f.)))



static Function CalcDife(i)
   // genera 'columna' de diferencias
   local haydife:=""
   if rdif(naltasdia[i],acMaeCred[i,1])
      haydife+="1"
   endif
   if rdif(naltas[i],acMaeCred[i,2])
      haydife+="2"
   endif
   if rdif(m_dia[i,1],acMaeCred[i,3])
      haydife+="3"
   endif
   if rdif(m_acu[i,1],acMaeCred[i,4])
      haydife+="4"
   endif
return haydife

static Function rdif(a,b)
return !(abs(Round(a-b,2))<0.05) // esto es porque hay veces en que la cuenta
// corriente y el maestro de creditos tienen
// diferencias de centavos.

Function LstReci(xIVA)
   Local Scr:= SaveScreen(),xFec1:= xFec2:= mydate(),aux,aux1,auxu,h:= 1
   xxiva:= xIVA
   aux=left(GetNomDbfAux("reci"),8)
   aux1=aux
   auxu:={;
      {"CODOP","C",3 ,0},;
      {"NROCRED","N",10,0},;
      {"CAPITAL","N",12,2},;
      {"INTERES","N",12,2},;
      {"GASTOS","N",12,2},;
      {"PUNIT" ,"N",12,2},;
      {"DESCUEN","N",12,2},;
      {"TOTAL"  ,"N",12,2},;
      {"FECALT","D",8 ,0},;
      {"RECIBO","C",14,0},;
      {"RECIBO2","C",14,0},;
      {"CUOTAINI","N",2,0},;
      {"CUOTAFIN","N",2,0},;
      {"TCAPITAL","N",12,2},;
      {"TINTERES","N",12,2},;
      {"TGASTOS","N",12,2},;
      {"TPUNIT","N",12,2},;
      {"TDESCUEN","N",12,2},;
      {"TTOTAL","N",12,2},;
      {"TANTIC","N",12,2},;
      {"TACTA" ,"N",12,2},;
      {"CTPESOS","N",12,2},;
      {"CTDOLAR","N",12,2},;
      {"CTBONOS","N",12,2},;
      {"CTLECOP","N",12,2},;
      {"TITULAR","N",8,0},;
      {"ABOGADO","N",2,0},;
      {"CTRLCTA","N",12,2},;
      {"FISCAL","C",14,0},;
      {"BANCO","C",3,0},;
      {"USERID","C",8 ,0}}
   dbcreate(aux,auxu)
   nuse(aux,,.f.,.t.,,"auxrec")
   index on recibo to (aux1)
   While .t.
   arrRec:= {}
   totAbog:= {}
   auxRec->(ndbZap())
   select auxrec
   index on recibo to (aux1)
   nRecu(10,10,20,70)
   @ 11,11 Say "Fecha desde:" Get xFec1 valid !Empty(xFec1)
   @ 12,11 Say "Fecha hasta:" Get xFec2 valid xFec2>=xFec1
   Read
   if lastkey()==27
      exit
   endif
   Select ImpuPago
   dbSetOrder(2)
   if xFec1==xFec2
      dbSeek(dtos(fstday(xFec1)),.t.)
   else
      dbSeek(dtos(xFec1),.t.)
   endif
   While !eof() .and. Fecha<=xFec2
      iok:= .t.
      if xIVA$"SM"
         pCre:= CodOp+str(nrocred)
         mae_cred->(cmpreturn(pCre,,3,.f.))
         iok:= mae_cred->exento<>"S"
      endif
      if iok
         if Left(impupago->Recibo,1)=="X"
            xRecibo:= SubStr(impupago->Recibo,2)
         else
            xRecibo:= impupago->Recibo
         endif
         if impupago->fecha>=xfec1
            if !auxRec->(dbSeek(xRecibo,.f.))
               auxRec->(ndbAppend())
               Replace auxRec->Codop with impupago->codop
               Replace auxRec->nrocred with impupago->nrocred
               replace auxRec->cuotaini with impupago->cuota
               replace auxRec->cuotafin with impupago->cuota
               replace auxRec->Recibo with xRecibo
               replace auxRec->Recibo2 with impupago->Recibo
               Replace auxRec->fecAlt  with impupago->Fecha
               if rec_Fac->(cmpreturn(auxrec->(dtos(fecalt)+recibo),,1,.f.))
                  auxrec->fiscal:= rec_Fac->fiscal
                  auxrec->banco:= rec_fac->banco
               endif

               auxabo:= enqueAbo(,auxrec->fecalt,auxrec->codop,auxrec->nrocred)
               if en_ajc(auxrec->codop,auxrec->nrocred)
                  if !empty(caj_cred->fec3)
                     //incobrable
                     if caj_cred->fec3<=auxrec->fecalt 
                        //incobrable antes del recibo
                        if !empty(caj_cred->fec2)
                           //tambien tiene juicio
                           if caj_cred->fec2<=caj_cred->fec3
                              //esta en juicio antes que incobrable
                              auxabo:= 6			
                           else	
                              if caj_cred->fec2>impupago->fecha
                                 //esta en juicio pero luego del pago
                                 auxabo:= 6		
                              endif			  
                           endif
                        else    
                           auxabo:= 6
                        endif	
                     endif
                  endif
               endif	  
               Replace auxRec->abogado  with auxabo
            else
               auxabo:= auxrec->abogado
            endif
            replace auxrec->capital with auxrec->capital+impupago->capital
            replace auxrec->interes with auxrec->interes+impupago->interes
            replace auxrec->gastos  with auxrec->gastos+impupago->gastosrec
            replace auxrec->punit with auxrec->punit+impupago->punitorios
            replace auxrec->descuen with auxrec->descuen+impupago->descuentos
            replace auxrec->total with auxrec->total+impupago->(capital+interes+gastosrec+punitorios-descuentos)
            if auxRec->cuotaini>impupago->cuota
               replace auxRec->cuotaini with impupago->cuota
            endif
            if auxRec->cuotafin<impupago->cuota
               replace auxRec->cuotafin with impupago->cuota
            endif
         else
            auxabo:= enqueAbo(,impupago->fecha,impupago->codop,impupago->nrocred)
            if en_ajc(impupago->codop,impupago->nrocred)
               if !empty(caj_cred->fec3)
                  //incobrable
                  if caj_cred->fec3<=impupago->fecha
                     //incobrable antes del recibo
                     if !empty(caj_cred->fec2)
                        //tambien tiene juicio
                        if caj_cred->fec2<caj_cred->fec3
                           //esta en juicio antes que incobrable
                           auxabo:= 6		
                        else	
                           if caj_cred->fec2>impupago->fecha
                              //esta en juicio pero luego del pago
                              auxabo:= 6		
                           endif			  
                        endif
                     else    
                        auxabo:= 6
                     endif	
                  endif
               endif
            endif	  
         endif
         if left(xrecibo,2)$"B3B5"
            xposabo:= ascan(totabog,{|x| x[1]==auxabo})
            if xposabo==0
               aAdd(totabog,{auxabo,0,0,0,0}) //2 Total 3 Credito 4 Tarjeta 5 Acum
               xposabo:= len(totabog)
            endif
            if impupago->fecha>=xfec1
               totabog[xposabo,2]+= impupago->(capital+interes+gastosrec+punitorios-descuentos)
               totabog[xposabo,3]+= impupago->(capital+interes+gastosrec+punitorios-descuentos)
            endif 	       
            totabog[xposabo,5]+= impupago->(capital+interes+gastosrec+punitorios-descuentos)
         endif
         if ascan(arrrec,{|x| x[1]==xrecibo})==0
            aAdd(arrrec,{xrecibo,impupago->fecha})
         endif
      endif	
      skip
   endDo
   dbSetOrder(1)
   totseguro:= 0
   Select Cta_cte
   dbSetOrder(2)
   dbSeek(dtos(xFec1),.t.)
   While !eof() .and. FecAlt<=xFec2
      if codint==5 .and. alltrim(userid)=="SEG" .and. debe-haber<>0
         totseguro+= cta_cte->(debe-haber)
      endif
      if codint==2
         if Left(cta_cte->Recibo,1)=="X"
            xRecibo:= SubStr(cta_cte->Recibo,2)
         else
            xRecibo:= cta_cte->Recibo
         endif
         if auxRec->(dbSeek(xRecibo,.f.))
            auxrec->(nrlock())
            auxrec->ctrlcta+= cta_cte->(haber-debe)
         endif
      endif
      dbskip()
   enddo
   dbSetOrder(1)
   select auxrec
   dbgotop()
   while !eof()
      xrecibo:= auxrec->recibo
      xtotal1:= 0
      xtotal2:= 0
      while !eof() .and. recibo==xrecibo
         if !empty(codop)
            xtotal1+= total
            xtotal2+= ctrlcta
         endif
         dbskip()
      enddo      
      if abs(xtotal1-xtotal2)>=0.01
         //? xrecibo,xtotal1,xtotal2,xtotal1-xtotal2,"Diferencia en imputacion de pago"
      endif
   enddo
   Select Cta_Tarj
   dbSetOrder(4)
   if xFec1==xFec2
      dbSeek(dtos(fstday(xFec1)),.t.)
   else
      dbSeek(dtos(xFec1),.t.)
   endif
   While !eof() .and. FecAlt<=xFec2
      if alltrim(cta_tarj->userid)=="CSGV"
         cta_tarj->(dbskip())
         loop
      endif
      if !Empty(cta_tarj->nroRec)
         if Left(cta_tarj->nroRec,1)=="X"
            xRecibo:= SubStr(cta_tarj->nroRec,2)
         else
            xRecibo:= cta_tarj->nroRec
         endif
         if cta_tarj->fecalt>=xfec1
            if !auxRec->(dbSeek(xRecibo,.f.))
               auxRec->(ndbAppend())
               Replace auxRec->titular with cta_tarj->titular
               Replace auxRec->recibo  with xRecibo
               Replace auxRec->recibo2  with cta_tarj->nroRec
               Replace auxRec->fecAlt  with cta_tarj->fecAlt
               if rec_Fac->(cmpreturn(auxrec->(dtos(fecalt)+recibo),,1,.f.))
                  auxrec->fiscal:= rec_Fac->fiscal
                  auxrec->banco:= rec_fac->banco
               endif
               auxabo:= enqueAbo(,auxrec->fecalt,,,auxRec->titular)
               Replace auxRec->abogado  with auxabo
            else
               auxabo:= auxrec->abogado
            endif
            Replace auxRec->titular with cta_tarj->titular
            xtotpago:= 0
            do case
               case cta_tarj->codint==2
                  replace auxrec->ttotal   with auxrec->ttotal+cta_tarj->haber
                  xtotpago:= cta_tarj->haber
               case cta_Tarj->codint==6
                  if xiva<>"M"
                     replace auxrec->tpunit   with auxrec->tpunit+cta_tarj->debe
                  endif
               case cta_tarj->codint==10
                  if xiva<>"M"
                     replace auxrec->tgastos  with auxrec->tgastos+cta_tarj->haber
                  endif
                  replace auxrec->ttotal   with auxrec->ttotal+cta_tarj->haber
                  xtotpago:= cta_tarj->haber
               case cta_tarj->codint==12
                  replace auxrec->tdescuen with auxrec->tdescuen+cta_tarj->haber
            endCase
            if xiva=="M"
               if auxrec->tpunit==0 .and. auxrec->tgastos==0
                  buscaenimputarj(cta_tarj->titular,cta_tarj->nrorec,cta_tarj->fecalt)
               endif
            endif
         else
            auxabo:= enqueAbo(,cta_tarj->fecalt,,,cta_tarj->titular)
            xtotpago:= 0
            do case
               case cta_tarj->codint==2
                  xtotpago:= cta_tarj->haber
               case cta_tarj->codint==10
                  xtotpago:= cta_tarj->haber
            endCase
         endif    
         if left(xrecibo,2)$"B3B5"
            xposabo:= ascan(totabog,{|x| x[1]==auxabo})
            if xposabo==0
               aAdd(totabog,{auxabo,0,0,0,0}) //2 Total 3 Credito 4 Tarjeta 5 Acum
               xposabo:= len(totabog)
            endif
            if cta_tarj->fecalt>=xfec1
               totabog[xposabo,2]+= xtotpago
               totabog[xposabo,4]+= xtotpago
            endif 	       
            totabog[xposabo,5]+= xtotpago
         endif
         if ascan(arrrec,{|x| x[1]==xrecibo})==0
            aAdd(arrrec,{xrecibo,cta_tarj->fecalt})
         endif
      endif
      skip
   endDo
   dbSetOrder(1)
   Select Aj_Tarj
   dbSetOrder(2)
   if xFec1==xFec2
      dbSeek(dtos(fstday(xFec1)),.t.)
   else
      dbSeek(dtos(xFec1),.t.)
   endif
   While !eof() .and. FecMov<=xFec2
      if !Empty(aj_tarj->Recibo)
         xrecibo:= 'B'+str(aj_tarj->sucursal,1)+'-'+AllTrim(Str(aj_tarj->Recibo))
         if aj_tarj->fecmov>=xFec1
            if !auxRec->(dbSeek('B'+str(aj_tarj->sucursal,1)+'-'+AllTrim(Str(aj_tarj->Recibo)),.f.))
               auxRec->(ndbAppend())
               Replace auxRec->titular with aj_tarj->titular
               Replace auxRec->recibo  with 'B'+str(aj_tarj->sucursal,1)+'-'+AllTrim(Str(aj_tarj->Recibo))
               Replace auxRec->recibo2  with 'B'+str(aj_tarj->sucursal,1)+'-'+AllTrim(Str(aj_tarj->Recibo))
               Replace auxRec->fecAlt  with aj_tarj->fecMov
               if rec_Fac->(cmpreturn(auxrec->(dtos(fecalt)+recibo),,1,.f.))
                  auxrec->fiscal:= rec_Fac->fiscal
                  auxrec->banco:= rec_fac->banco
               endif
               auxabo:= enqueAbo(,auxrec->fecalt,,,auxrec->titular)
               Replace auxRec->abogado  with auxabo
            else
               auxabo:= auxrec->abogado
            endif
            Replace auxRec->titular with aj_tarj->titular
            xtotpago:= 0
            do case
               case aj_Tarj->codint==2
                  replace auxrec->ttotal   with auxrec->ttotal+aj_tarj->haber
                  xtotpago:= aj_tarj->haber
               case aj_Tarj->codint==7
                  replace auxrec->tpunit   with auxrec->tpunit+aj_tarj->debe
               case aj_Tarj->codint==4
                  replace auxrec->tdescuen with auxrec->tdescuen+aj_tarj->haber
            endCase
         else
            auxabo:= enqueAbo(,aj_tarj->fecmov,,,aj_tarj->titular)
            xtotpago:= 0
            if aj_Tarj->codint==2
               xtotpago:= aj_tarj->haber
            endif   
         endif    
         if left(xrecibo,2)$"B3B5"
            xposabo:= ascan(totabog,{|x| x[1]==auxabo})
            if xposabo==0
               aAdd(totabog,{auxabo,0,0,0,0}) //2 Total 3 Credito 4 Tarjeta 5 Acum
               xposabo:= len(totabog)
            endif
            if aj_tarj->fecmov>=xfec1
               totabog[xposabo,2]+= xtotpago
               totabog[xposabo,4]+= xtotpago
            endif 	       
            totabog[xposabo,5]+= xtotpago
         endif
         if ascan(arrrec,{|x| x[1]==xrecibo})==0
            aAdd(arrrec,{xrecibo,aj_tarj->fecmov})
         endif
      endif
      skip
   endDo
   Select Cupones
   dbSetOrder(4)
   if xFec1==xFec2
      dbSeek(dtos(fstday(xFec1)),.t.)
   else
      dbSeek(dtos(xFec1),.t.)
   endif
   While !eof() .and. FecPres<=xFec2
      if !Empty(RecAnti)
         xrecibo:= cupones->recanti
         if FecPres>=xFec1
            if !auxRec->(dbSeek(AllTrim(cupones->RecAnti),.f.))
               auxRec->(ndbAppend())
               Replace auxRec->titular with cupones->titular
               Replace auxRec->recibo  with AllTrim(cupones->RecAnti)
               Replace auxRec->recibo2  with AllTrim(cupones->RecAnti)
               Replace auxRec->fecAlt  with cupones->fecPres
               if rec_Fac->(cmpreturn(auxrec->(dtos(fecalt)+recibo),,1,.f.))
                  auxrec->fiscal:= rec_Fac->fiscal
                  auxrec->banco:= rec_fac->banco
               endif
               auxabo:= enqueAbo(,auxrec->fecalt,,,auxrec->titular)
               Replace auxRec->abogado  with auxabo
            else
               auxabo:= auxrec->abogado
            endif
            Replace auxRec->titular with cupones->titular
            replace auxrec->tantic   with auxrec->tantic+cupones->anticipo
         else
            auxabo:= enqueAbo(,cupones->fecpres,,,cupones->titular)
         endif
         if left(xrecibo,2)$"B3B5"
            xposabo:= ascan(totabog,{|x| x[1]==auxabo})
            if xposabo==0
               aAdd(totabog,{auxabo,0,0,0,0}) //2 Total 3 Credito 4 Tarjeta 5 Acum
               xposabo:= len(totabog)
            endif
            if cupones->fecpres>=xfec1
               totabog[xposabo,2]+= cupones->anticipo
               totabog[xposabo,4]+= cupones->anticipo
            endif 	       
            totabog[xposabo,5]+= cupones->anticipo
         endif	 
         if ascan(arrrec,{|x| x[1]==xrecibo})==0
            aAdd(arrrec,{xrecibo,cupones->fecpres})
         endif
      endif
      skip
   endDo
   dbSetOrder(1)

   Select Rec_Dol
   dbSetOrder(1)
   if xFec1==xFec2
      dbSeek(dtos(fstday(xFec1)),.t.)
   else
      dbSeek(dtos(xFec1),.t.)
   endif
   While !eof() .and. Fecha<=xFec2
      xrecibo:= alltrim(rec_dol->recibo)
      if rec_dol->fecha>=xfec1
         if !auxRec->(dbSeek(AllTrim(rec_dol->Recibo),.f.))
            auxRec->(ndbAppend())
            Replace auxRec->recibo  with AllTrim(rec_dol->Recibo)
            Replace auxRec->recibo2  with AllTrim(rec_dol->Recibo)
            Replace auxRec->fecAlt  with rec_dol->fecha
            if rec_Fac->(cmpreturn(auxrec->(dtos(fecalt)+recibo),,1,.f.))
               auxrec->fiscal:= rec_Fac->fiscal
               auxrec->banco:= rec_fac->banco
            endif
         endif
         Replace auxRec->codop   with rec_dol->codop
         Replace auxRec->nrocred with rec_dol->nrocred
         replace auxrec->tacta   with auxrec->tacta+rec_dol->total
         replace auxrec->Ctpesos  with auxrec->Ctpesos+rec_dol->pesos
         replace auxrec->Ctdolar  with auxrec->Ctdolar+rec_dol->dolar
         replace auxrec->Ctbonos  with auxrec->Ctbonos+rec_dol->bonos
         replace auxrec->CtLECOP  with auxrec->CtLECOP+rec_dol->lecop
      endif	 
      if ascan(arrrec,{|x| x[1]==xrecibo})==0
         aAdd(arrrec,{xrecibo,rec_dol->fecha})
      endif
      skip
   endDo
   dbSetOrder(1)

   StartPrn(,1)
   if !PrDev()
      addproceso("SUBDIARIO RECIBOS","SUBDIARIO RECIBOS "+Dtoc(xfec1)+" "+dtoc(xfec2))
      _xp:= procesos->(recno())
   else
      _xp:= 0
   endif

   Select AuxRec

   if xiva=="M"
      xmonto:= 0
      if iibb->(cmpreturn(dtos(xfec1),,1,.f.))
         xmonto:= iibb->monto*1.21
      endif
      xbasecred:= 0
      xmontotrasp:= 0
      xmontodesc:= 0

      dbgotop()
      while !eof()
         if !empty(codop)
            if auxrec->fecalt<=ctod("31/05/2017")
               __auxok:= val(subStr(auxrec->Recibo,2,1))==2
            else
               __auxok:= .t.
            endif
            if __auxok
               xbasecred+= auxrec->(interes+gastos+punit-descuen)
               if mae_cred->(cmpreturn(auxrec->(codop+str(nrocred)),,3,.f.))
                  if tarjetas->(cmpreturn(mae_cred->codsolic,,1,.f.))
                     xmontotrasp+= auxrec->(interes+gastos+punit)
                     xmontodesc+= auxrec->(descuen)
                  endif
               endif
            endif
         endif
         dbskip()
      enddo
      dbgotop()

      xbase:= xmonto
      xtraspasar:= xbasecred-xmonto

      xtopedesc:= nil

      if xtraspasar>xmontotrasp-xmontodesc

         xdif:= xtraspasar-(xmontotrasp-xmontodesc)

         if xdif<=xmontodesc
            xtopedesc:= xmontodesc-xdif
         endif

      endif

      if xtraspasar>0

         xmonto:= xtraspasar
         xfindesc:= .f.

         xbasecred:= 0
         xtotdesc:= 0

         dbgotop()
         while !eof()
            if auxrec->fecalt<=ctod("31/05/2017")
               __auxok:= !empty(codop) .and. val(subStr(auxrec->Recibo,2,1))==2
            else
               __auxok:= !empty(codop)
            endif

            if __auxok

               if mae_cred->(cmpreturn(auxrec->(codop+str(nrocred)),,3,.f.))
                  if tarjetas->(cmpreturn(mae_cred->codsolic,,1,.f.))
                     xbasecred+= auxrec->(interes+gastos+punit-descuen)
                     if xbasecred>xmonto
                        xdif:= xbasecred-xmonto
                        x100:= auxrec->(interes+gastos+punit-descuen)
                        xporc:= 1-((100/x100*xdif)/100)
                        xfin:= .t.
                     else
                        xporc:= 1
                        xfin:= .f.
                     endif

                     auxrec->(nrlock())

                     if auxrec->interes>0
                        xtrasp:= auxrec->interes*xporc
                        if xtrasp>0
                           auxrec->titular:= tarjetas->titular
                           auxrec->tinteres+= xtrasp //auxrec->interes
                           auxrec->ttotal+= xtrasp //auxrec->interes
                           auxrec->total-= xtrasp //auxrec->interes
                           auxrec->interes-= xtrasp
                           auxrec->(dbcommit())
                        endif
                     endif

                     if auxrec->gastos>0
                        xtrasp:= auxrec->gastos*xporc
                        if xtrasp>0
                           auxrec->titular:= tarjetas->titular
                           auxrec->tgastos+= xtrasp //auxrec->interes
                           auxrec->ttotal+= xtrasp //auxrec->interes
                           auxrec->total-= xtrasp //auxrec->interes
                           auxrec->gastos-= xtrasp
                           auxrec->(dbcommit())
                        endif
                     endif

                     if auxrec->punit>0
                        xtrasp:= auxrec->punit*xporc
                        if xtrasp>0
                           auxrec->titular:= tarjetas->titular
                           auxrec->tpunit+= xtrasp //auxrec->interes
                           auxrec->ttotal+= xtrasp //auxrec->interes
                           auxrec->total-= xtrasp //auxrec->interes
                           auxrec->punit-= xtrasp
                           auxrec->(dbcommit())
                        endif
                     endif


                     if !xfindesc
                        if auxrec->descuen>0
                           if auxrec->titular<>0
                              xtrasp:= auxrec->descuen*xporc
                              if xtrasp>0
                                 if xtopedesc<>nil
                                    if xtotdesc+xtrasp<xtopedesc
                                       xtotdesc+= xtrasp
                                       auxok:= .t.
                                    else
                                       xtrasp:= xtrasp-((xtotdesc+xtrasp)-xtopedesc)
                                       xtotdesc+= xtrasp
                                       auxok:= .t.
                                       xfindesc:= .t.
                                    endif
                                 else
                                    auxok:= .t.
                                 endif
                                 if auxok
                                    xbasecred+= auxrec->descuen
                                    xbasecred-= xtrasp
                                    auxrec->titular:= tarjetas->titular
                                    auxrec->tdescuen+= xtrasp //auxrec->interes
                                    auxrec->ttotal-= xtrasp //auxrec->interes
                                    auxrec->total+= xtrasp //auxrec->interes
                                    auxrec->descuen-= xtrasp
                                    auxrec->(dbcommit())
                                 else
                                    xbasecred+= auxrec->descuen
                                 endif
                              endif
                           else
                              xbasecred+= auxrec->descuen
                           endif
                        endif
                     else
                        xbasecred+= auxrec->descuen
                     endif

                     if auxrec->titular<>0 .and. auxrec->capital>0
                        if auxrec->total-auxrec->capital>=0
                           auxrec->tcapital+= auxrec->capital
                           auxrec->ttotal+= auxrec->capital
                           auxrec->total-= auxrec->capital
                           auxrec->capital:= 0
                           auxrec->(dbcommit())
                        else
                           if auxrec->ttotal<0
                              xxxx:= -auxrec->ttotal
                              auxrec->tcapital+= xxxx
                              auxrec->ttotal+= xxxx
                              auxrec->total-= xxxx
                              auxrec->capital-= xxxx
                              auxrec->(dbcommit())
                           endif
                        endif
                     endif

                     if auxrec->total==0
                        auxrec->codop:= ""
                     endif

                     auxrec->(dbunlock())
                     auxrec->(dbcommit())
                     if xfin
                        exit
                     endif
                  endif
               endif
            endif
            dbskip()
         enddo
      endif
      if xfec1>=ctod("01/06/2017")
         index on fiscal+recibo to (aux1)
      endif
      dbgotop()
   endif

   _tot_macro:= 0
   _tot_roela:= 0
   _tot_mp:= 0

   dCapital:= 0
   dInteres:= 0
   dGastos:= 0
   dPunit:= 0
   dDescuen:= 0
   dtActa:= 0

   Go Top
   h:= 1
   tTot1:= tTot2:= tTot3:= tTot4:= 0
   cTot1:= cTot2:= cTot3:= cTot4:= cTot5:= cTot6:= 0
   tASTotI:= tASTot1:= tASTot2:= tASTot3:= tASTot4:= 0
   cASTot1:= cASTot2:= cASTot3:= cASTot4:= cASTot5:= cASTot6:= 0
   tESTotI:= tESTot1:= tESTot2:= tESTot3:= tESTot4:= 0
   cESTot1:= cESTot2:= cESTot3:= cESTot4:= cESTot5:= cESTot6:= 0
   tLSTotI:= tLSTot1:= tLSTot2:= tLSTot3:= tLSTot4:= 0
   cLSTot1:= cLSTot2:= cLSTot3:= cLSTot4:= cLSTot5:= cLSTot6:= 0
   totAnti:= 0
   stotAnti:= 0
   totACta:= 0
   stotACta:= 0
   tsbonos:= 0
   tslecop:= 0
   tspesos:= 0
   tsbolso:= 0
   tsdolar:= 0
   tsdifcot:= 0
   tdifcot:= 0
   dtsdifcot:= 0
   dtdifcot:= 0
   tbonos:= 0
   tlecop:= 0
   tpesos:= 0
   tdolar:= 0
   tbolso:= 0
   While !Eof()
      numsuc:= val(subStr(Recibo,2,1))
      tSTotI:= tSTot1:= tSTot2:= tSTot3:= tSTot4:= 0
      cSTot1:= cSTot2:= cSTot3:= cSTot4:= cSTot5:= cSTot6:= 0
      stotAnti:= 0
      stotACta:= 0
      EncaReci3(numsuc,xFec1,xFec2,@h,.t.)
      xfecant:= ctod("")
      reciant:= 0
      tsdifcot:= 0
      dtsdifcot:= 0
      tsbonos:= 0
      tslecop:= 0
      tspesos:= 0
      tsdolar:= 0
      tsbolso:= 0
      if xiva<>"M"
         //poner en reciant el ultimo recibo Val(subStr(Recibo,4))
         xfecult:= auxrec->fecalt
         while .t.
            xfecult--
            if rec_fac->(dbseek(dtos(xfecult),.f.))
               while rec_fac->(!eof() .and. fecha==xfecult)
                  if numsuc==val(subStr(rec_Fac->Recibo,2,1))
                     if Val(subStr(rec_Fac->Recibo,4))>reciant
                        reciant:= Val(subStr(rec_Fac->Recibo,4))
                     endif
                  endif
                  rec_fac->(dbskip())
               enddo
            endif
            if reciant>0
               exit
            endif
         enddo
      endif

      if xiva=="M" .and. xfec1>=ctod("01/06/2017")
         bbloq:= {|| .t. }
      else
         bbloq:= {|| val(subStr(Recibo,2,1))==numsuc }
      endif

      While !Eof() .and. eval(bbloq)
         if xiva<>"M"
            if reciant>0 .and. Val(subStr(Recibo,4))!=ReciAnt+1
               EncaReci3(numsuc,xFec1,xFec2,@h,.f.)
               ? "Error en correlatividad de numeros de recibos",reciant
            endif
         endif
         if xfecant<>fecalt
            ? "**** Fecha:",fecalt
            xfecant:= fecalt
         endif
         ctrl1:= 0
         if !Empty(codop)

            ld:= enDolares2(codop, nrocred)

            EncaReci3(numsuc,xFec1,xFec2,@h,.f.)
            SetComp(.t.)
            ctrl1:= Total+tACta
            __recibo:= left(Recibo,10)
            if xiva=="M" 
               if fecalt>=ctod("01/06/2017")
                  __recibo:= padr(left(fiscal,1)+alltrim(str(val(substr(fiscal,2,4))))+"-"+alltrim(str(val(substr(fiscal,7,8)))),10)
               else
                  __recibo:= left(__recibo,1)+substr(__recibo,3)+" "
               endif
            endif
            // listo
            if ld
               _xaux:= " USD"
               dCapital+= capital
               dInteres+= interes
               dGastos+= gastos
               dPunit+= punit
               dDescuen+= descuen
               dtActa+= tActa
            else
               _xaux:= ""
            endif
            ? PadR(CodOp+' '+Str(NroCred)+_xaux,19),__recibo,Str(Capital,10,0),Str(Interes,10,0),Str(Gastos,10,0),Str(Punit,10,0),Str(Descuen,10,0),Str(tActa,7,0),Str(Total+tACta,12,2)
            _bco:= " "
            if banco=="810"
               _bco:= "M"
               _tot_macro+= Total+tACta
            endif
            if banco=="840"
               _bco:= "R"
               _tot_roela+= Total+tACta
            endif
            if banco=="870"
               _bco:= "P"
               _tot_mp+= Total+tACta
            endif
            ?? _bco
            if xiva<>"M"
               if left(recibo,2)=="B3"
                  ?? "      "
               else
                  ?? "",CuotaIni,''
                  if CuotaFin>CuotaIni
                     ?? CuotaFin
                  else
                     ?? "  "
                  endif
               endif
            endif
            fecrec:= FecAlt
            num_rec:= Recibo2
            if xiva<>"M"
               if morapag->(cmpreturn(dtos(fecRec)+num_rec,,3,.f.)) .or. moratpag->(cmpreturn(dtos(fecRec)+num_rec,,3,.f.)) .or. moracpag->(cmpreturn(dtos(fecRec)+num_rec,,3,.f.))
                  ?? "*M*"
               else
                  ?? "   "
               endif
            endif
            pCre:= CodOp+str(nrocred)
            mae_cred->(cmpreturn(pCre,,3,.f.))
            /*
            if xiva<>"M"
               if !left(recibo,2)=="B3"
                  ?? "",vencimcuot(cuotaIni)
                  if cuotafin<>cuotaini
                     ?? "",vencimcuot(cuotafin)
                  endif
               endif
            endif
            */
            SetComp(.f.)
            if !ld
               cSTot1+= Gastos
               cSTot2+= Punit
               cSTot3+= Descuen
               cSTot4+= Total
               cSTot5+= Capital
               cSTot6+= Interes
               if numsuc==2 .or. numsuc==4
                  cASTot1+= Gastos
                  cASTot2+= Punit
                  cASTot3+= Descuen
                  cASTot4+= Total
                  cASTot5+= Capital
                  cASTot6+= Interes
               endif		
               if numsuc==3 .or. numsuc==5
                  if str(abogado,1)$"0456"
                     cESTot1+= Gastos
                     cESTot2+= Punit
                     cESTot3+= Descuen
                     cESTot4+= Total
                     cESTot5+= Capital
                     cESTot6+= Interes
                  else
                     cLSTot1+= Gastos
                     cLSTot2+= Punit
                     cLSTot3+= Descuen
                     cLSTot4+= Total
                     cLSTot5+= Capital
                     cLSTot6+= Interes
                  endif
               endif
               totACta+= tacta
               stotACta+= tacta
            endif
         endif
         if !Empty(Titular)
            EncaReci3(numsuc,xFec1,xFec2,@h,.f.)
            tarjetas->(cmpReturn(auxRec->titular,,2,.f.))
            SetComp(.t.)
            __recibo:= left(Recibo,10)
            if xiva=="M" 
               if fecalt>=ctod("01/06/2017")
                  __recibo:= padr(left(fiscal,1)+alltrim(str(val(substr(fiscal,2,4))))+"-"+alltrim(str(val(substr(fiscal,7,8)))),10)
               else
                  __recibo:= left(__recibo,1)+substr(__recibo,3)+" "
               endif
            endif
            ? tarjetas->ntarj,__Recibo,Str(tTotal-(tInteres+tGastos+tPunit-tDescuen),10,0),Str(tInteres,10,0),Str(tGastos,10,0),str(tPunit,10,0),str(tDescuen,10,0),Str(tAntic,7,0),Str(tTotal+tAntic,12,2)
            _bco:= " "
            if banco=="810"
               _bco:= "M"
               _tot_macro+= tTotal+tAntic
            endif
            if banco=="840"
               _bco:= "R"
               _tot_roela+= tTotal+tAntic
            endif
            if banco=="870"
               _bco:= "P"
               _tot_mp+= tTotal+tAntic
            endif
            ?? _bco
            fecrec:= FecAlt
            num_rec:= Recibo2
            if xiva<>"M"
               if morapag->(cmpreturn(dtos(fecRec)+num_rec,,3,.f.)) .or. moratpag->(cmpreturn(dtos(fecRec)+num_rec,,3,.f.)) .or. moracpag->(cmpreturn(dtos(fecRec)+num_rec,,3,.f.))
                  ?? "     *M* "
               else
                  ?? "         "
               endif
            endif
            SetComp(.f.)
            tStotI+= tInteres
            tSTot1+= tGastos
            tSTot2+= tPunit
            tSTot3+= tDescuen
            tSTot4+= tTotal
            if numsuc==2 .or. numsuc==4
               tASTotI+= tInteres
               tASTot1+= tGastos
               tASTot2+= tPunit
               tASTot3+= tDescuen
               tASTot4+= tTotal
            endif
            if numsuc==3 .or. numsuc==5
               if str(abogado,1)$"045"
                  tESTotI+= tInteres
                  tESTot1+= tGastos
                  tESTot2+= tPunit
                  tESTot3+= tDescuen
                  tESTot4+= tTotal
               else
                  tLSTotI+= tInteres
                  tLSTot1+= tGastos
                  tLSTot2+= tPunit
                  tLSTot3+= tDescuen
                  tLSTot4+= tTotal
               endif
            endif
            totAnti+= tantic
            stotAnti+= tantic
            Ctrl1+= tTotal+tAntic
         endif
         SetComp(.t.)
         if rec_Fac->(cmpreturn(dtos(fecRec)+num_rec,,1,.f.))
            xdifcot:= 0
            xbonos:= 0
            xlecop:= 0
            xpesos:= 0
            xdolar:= 0
            xbolso:= 0
            xbonos:= auxrec->Ctbonos
            xlecop:= auxrec->Ctlecop
            xpesos:= auxrec->Ctpesos
            xdolar:= auxrec->Ctdolar
            xdifcot:= auxrec->((Ctbonos+Ctlecop+Ctpesos+Ctdolar)-(tacta))
            dtsdifcot+= xdifcot
            dtdifcot+= xdifcot
            xdifcot:= 0
            xdap:= ""
            tdap:= 0
            while rec_fac->(!Eof() .and. fecha==fecRec .and. Recibo==num_rec)
               xlecop+= rec_fac->lecop
               xbonos+= rec_fac->bonos
               xpesos+= rec_Fac->pesos
               xdolar+= rec_Fac->dolar
               if rec_fac->totp<>0 .or. rec_fac->totd<>0 .or. rec_fac->totb<>0
                  xdifcot+= rec_fac->((bonos+pesos+dolar+lecop)-(totp+totd+totb))
               endif
               xbolso+= rec_Fac->bolso
               if rec_fac->ctrldesc<>0
                  xdap:= rec_fac->userid
                  tdap+= rec_fac->ctrldesc
               endif
               rec_fac->(dbSkip())
            enddo
            tsdifcot+= xdifcot
            tdifcot+= xdifcot
            tsbonos+= xbonos
            tslecop+= xlecop
            tbonos+= xbonos
            tlecop+= xlecop
            tspesos+= xpesos
            tsbolso+= xbolso
            tpesos+= xpesos
            tsdolar+= xdolar
            tdolar+= xdolar
            tbolso+= xbolso
            if tdap<>0
               ? "   ***** Descuento Autorizado por *****",n_WhoAmi(xdap),str(tdap,10,2)
            endif
            /*
		    IF abs(auxrec->(ttotal+total)-xpesos)>0.10
				? "   \---->DIF: ",auxrec->total,auxrec->total,xpesos
		    endif
			*/
         else
            xbonos:= auxrec->Ctbonos
            xlecop:= auxrec->Ctlecop
            xpesos:= auxrec->Ctpesos
            xdolar:= auxrec->Ctdolar
            xdifcot:= auxrec->((Ctbonos+ctlecop+Ctpesos+Ctdolar)-(tacta))
            dtsdifcot+= xdifcot
            dtdifcot+= xdifcot
            tsbonos+= xbonos
            tslecop+= xlecop
            tbonos+= xbonos
            tlecop+= xlecop
            tspesos+= xpesos
            tpesos+= xpesos
            tsdolar+= xdolar
            tdolar+= xdolar
         endif
         if audit->(cmpreturn(padr(num_rec,20),,1,.f.)) .and. left(audit->mensaje,9)=="DESC.CRED"
            if !alltrim(str(tdap,10,2))$audit->mensaje
               ? "   ***** Descuento Autorizado por *****",alltrim(audit->operador),alltrim(audit->mensaje)
            endif
         endif
         SetComp(.f.)
         reciant:= Val(SubStr(Recibo,4))
         Skip
      EndDo
      ? Replicate('-',80)
      SetComp(.t.)
      ? "Subtotal Creditos ->  "+Space(6),Str(cSTot5,11,1),Str(cSTot6,11,1),Str(cSTot1,10,1),Str(cSTot2,10,1),Str(cSTot3,10,1),Str(0,7,1),Str(cSTot4,12,2)
      ? "Subtotal Tarjetas ->  "+Space(6),Str(tSTot4-(tStotI+tStot1+tStot2-tStot3),11,1),Str(tStotI,11,1),Str(tSTot1,10,1),Str(tSTot2,10,1),Str(tSTot3,10,1),Str(0,7,1),Str(tSTot4,12,2)
      ? "Subtotal Imp y Ser->  "+Space(6),Str(0,11,1),Str(0,11,1),Str(0,10,1),Str(0,10,1),Str(0,10,1),Str(stotAnti,7,1),Str(stotAnti,12,2)
      ? "Subtotal a Cuenta ->  "+Space(6),Str(0,11,1),Str(0,11,1),Str(0,10,1),Str(0,10,1),Str(0,10,1),Str(stotACta,7,1),Str(stotACta,12,2)
      ? "Subtotal Sucursal ->  "+Space(6),Str(cSTot5+(tSTot4-(tStot1+tStot2-tStot3)),11,1),Str(cSTot6,11,1),Str(cSTot1+tSTot1,10,1),Str(cSTot2+tSTot2,10,1),Str(cSTot3+tSTot3,10,1),Str(stotACta+stotAnti,7,1),Str(stotACta+stotAnti+cSTot4+tSTot4,12,2)
      ? "Subtotal Pesos ->",str(tspesos,14,2)
      if tsdolar<>0
         ? "Subtotal Dolar ->",str(tsdolar,14,2)
      endif
      if tsdifcot<>0
         ? "Subtotal Cambio->",str(tsdifcot,14,2)
      endif
      if dtsdifcot<>0
         ? "ST. Cambio a Ct->",str(dtsdifcot,14,2)
      endif
      if tsbolso<>0
         ? "Subtotal Bolsos->",str(tsbolso ,14,2)
      endif
      SetComp(.f.)
      tTot1+= tSTot1
      tTot2+= tSTot2
      tTot3+= tSTot3
      tTot4+= tSTot4
      cTot1+= cSTot1
      cTot2+= cSTot2
      cTot3+= cSTot3
      cTot4+= cSTot4
      cTot5+= cSTot5
      cTot6+= cSTot6
      if xiva=="M"
         //error(str(xbase,12,2),Str(cSTot6+cSTot1+cSTot2-cSTot3,12,2),"xdif: "+str(xbase-(cSTot6+cSTot1+cSTot2-cSTot3),12,2))
         exit
      endif
   EndDo
   if xiva<>"M"
   ? Replicate('-',80)
   SetComp(.t.)
   ? "Total Creditos ----> "+Space(6),Str(cTot5,11,1),Str(cTot6,11,1),Str(cTot1,10,1),Str(cTot2,10,1),Str(cTot3,10,1),Str(0,7,1),Str(cTot4,12,2)
   ? "Total Tarjetas ----> "+Space(6),Str(tTot4-(tTot1+tTot2-tTot3),11,1),Str(0,11,1),Str(tTot1,10,1),Str(tTot2,10,1),Str(tTot3,10,1),Str(0,7,1),Str(tTot4,12,2)
   ? "Total Imp y Ser----> "+Space(6),Str(0,11,1),Str(0,11,1),Str(0,10,1),Str(0,10,1),Str(0,10,1),Str(totAnti,7,1),Str(totAnti,12,2)
   ? "Total a Cuenta ----> "+Space(6),Str(0,11,1),Str(0,11,1),Str(0,10,1),Str(0,10,1),Str(0,10,1),Str(totACta,7,1),Str(totACta,12,2)
   ? "Total General  ----> "+Space(6),Str(cTot5+(tTot4-(tTot1+tTot2-tTot3)),11,1),Str(cTot6,11,1),Str(cTot1+tTot1,10,1),Str(cTot2+tTot2,10,1),Str(cTot3+tTot3,10,1),Str(totACta+totAnti,7,1),Str(totACta+totanti+cTot4+tTot4,12,2)
   ? "Total Pesos ->",str(tpesos,12,2)
   ? "Total Dolar ->",str(tdolar,12,2)
   ? "Total Cambio->",str(tdifcot,12,2)
   ? "T.Camb.A Cta->",str(dtdifcot,12,2)
   ? "Total Bolsos->",str(tbolso ,12,2)
   SetComp(.f.)
   ?
   ? Replicate('=',80)
   SetComp(.t.)
   ? "Total Creditos ACT->  "+Space(6),Str(cASTot5,11,1),Str(cASTot6,11,1),Str(cASTot1,10,1),Str(cASTot2,10,1),Str(cASTot3,10,1),Str(0,7,1),Str(cASTot4,12,2)
   ? "Total Tarjetas ACT->  "+Space(6),Str(tASTot4-(tASTot1+tASTot2-tASTot3),11,1),Str(0,11,1),Str(tASTot1,10,1),Str(tASTot2,10,1),Str(tASTot3,10,1),Str(0,7,1),Str(tASTot4,12,2)
   ? "Total Creditos EXJ->  "+Space(6),Str(cESTot5,11,1),Str(cESTot6,11,1),Str(cESTot1,10,1),Str(cESTot2,10,1),Str(cESTot3,10,1),Str(0,7,1),Str(cESTot4,12,2)
   ? "Total Tarjetas EXJ->  "+Space(6),Str(tESTot4-(tESTot1+tESTot2-tESTot3),11,1),Str(0,11,1),Str(tESTot1,10,1),Str(tESTot2,10,1),Str(tESTot3,10,1),Str(0,7,1),Str(tESTot4,12,2)
   ? "Total Creditos JUD->  "+Space(6),Str(cLSTot5,11,1),Str(cLSTot6,11,1),Str(cLSTot1,10,1),Str(cLSTot2,10,1),Str(cLSTot3,10,1),Str(0,7,1),Str(cLSTot4,12,2)
   ? "Total Tarjetas JUD->  "+Space(6),Str(tLSTot4-(tLSTot1+tLSTot2-tLSTot3),11,1),Str(0,11,1),Str(tLSTot1,10,1),Str(tLSTot2,10,1),Str(tLSTot3,10,1),Str(0,7,1),Str(tLSTot4,12,2)

   ? "Creditos Cart.Act ",Str(cASTot4-totseguro,12,2)
   ? "Creditos Legales  ",Str(cESTot4+cLSTot4,12,2)
   for auxabo:= 1 to len(totabog)
   if totabog[auxabo,3]<>0
      abogado->(cmpreturn(totabog[auxabo,1],,1,.f.))
      ?? "|"+left(abogado->nombre,8)+":",alltrim(str(totabog[auxabo,3],11,2))
   endif
   endfor
   ? "Tarjetas Cart.Act ",Str(tASTot4,12,2)
   ? "Tarjetas ExtraJud ",Str(tESTot4,12,2)
   ? "Tarjetas Abogado  ",Str(tLSTot4,12,2)
   for auxabo:= 1 to len(totabog)
   if totabog[auxabo,4]<>0 .and. !str(totabog[auxabo,1],1)$"045"
      abogado->(cmpreturn(totabog[auxabo,1],,1,.f.))
      ?? "|"+left(abogado->nombre,8)+":",alltrim(str(totabog[auxabo,4],12,2))
   endif
   endfor
   /// a¤adir cobranza por primer cuota del credito
   segcred:= 0
   mae_cred->(dbsetorder(4))
   mae_cred->(dbseek(dtos(max(xfec1,ctod("13/03/2013"))),.t.))
   while mae_cred->(!eof() .and. fecalta<=xfec2)
      segcred+= mae_cred->seguro
      mae_cred->(dbskip())
   enddo
   ///
   SetComp(.t.)
   ? "Total Cobranza de Seguros:",Str(totseguro,12,2),"Anticipo Seguro:",str(segcred,12,2),"Total:",str(totseguro+segcred,12,2)
   SetComp(.f.)
   ?
   ? "ABOGADO                               TOTAL      CREDITO      TARJETA    ACU.MENS."
   xtot1:= xtot2:= xtot3:= xtot4:= 0
   for auxabo:= 1 to len(totabog)
   abogado->(cmpreturn(totabog[auxabo,1],,1,.f.))
   ? abogado->nombre,;
      str(totabog[auxabo,2],12,2),;
      str(totabog[auxabo,3],12,2),;
      str(totabog[auxabo,4],12,2),;
      str(totabog[auxabo,5],12,2)
   xtot1+= totabog[auxabo,2]
   xtot2+= totabog[auxabo,3]
   xtot3+= totabog[auxabo,4]
   xtot4+= totabog[auxabo,5]
   endfor
   ? padr("Total:",30),;
      str(xtot1,12,2),;
      str(xtot2,12,2),;
      str(xtot3,12,2),;
      str(xtot4,12,2)
     
   totb2:= totb3:= totb4:= totb5:= 0     
   acub2:= acub3:= acub4:= acub5:= 0     
   for jjj:= 1 to len(arrrec)
   if arrrec[jjj,2]>=xfec1
      do case
         case left(arrrec[jjj,1],2)=="B2"
            totb2++
         case left(arrrec[jjj,1],2)=="B3"
            totb3++
         case left(arrrec[jjj,1],2)=="B4"
            totb4++
         case left(arrrec[jjj,1],2)=="B5"
            totb5++
      endcase
   endif
   do case
      case left(arrrec[jjj,1],2)=="B2"
         acub2++
      case left(arrrec[jjj,1],2)=="B3"
         acub3++
      case left(arrrec[jjj,1],2)=="B4"
         acub4++
      case left(arrrec[jjj,1],2)=="B5"
         acub5++
   endcase
   endfor        
   ?
   ? "              DIA  ACUM"
   ? "RECIBOS B2:",str(totb2,5,0),str(acub2,5,0)
   ? "RECIBOS B3:",str(totb3,5,0),str(acub3,5,0)
   ? "RECIBOS B4:",str(totb4,5,0),str(acub4,5,0)
   ? "RECIBOS B5:",str(totb5,5,0),str(acub5,5,0)
   ?
   ? "TOTAL 810:",str(_tot_macro,15,2)
   ? "TOTAL 840:",str(_tot_roela,15,2)
   ? "TOTAL 870:",str(_tot_mp,15,2)

   ? "Cobros Creditos en Dolares"
   ? "Capital...:",str(dCapital,12,2)
   ? "Interes...:",str(dInteres,12,2)
   ? "Gastos....:",str(dGastos,12,2)
   ? "Punitorios:",str(dPunit,12,2)
   ? "Descuentos:",str(dDescuen,12,2)
   ? "Acuenta...:",str(dtActa,12,2)

   //honorarios a cuenta
   ximptot:= 0
   ximptotp:= 0
   ximptotd:= 0
   ximptotb:= 0
   ximptotbn:= 0
   honocred->(dbSetOrder(2))
   if honocred->(DBSeek(Dtos(xfec1),.t.))
      ? Replicate('-',80)
      setComp(.t.)
      ? "REC.HONOR.    CREDITO         RECIBO B3      MONTO   DESCUENTO      PESOS         DOLAR ABOGADO"
      setComp(.f.)
      ? Replicate('-',80)
      while honocred->(!EOF() .and. fecpago<=xfec2)
         setComp(.t.)
         ? honocred->reciboh,honocred->codop,honocred->nrocred,honocred->Recibo,honocred->monto,honocred->descu,honocred->pesos/*,honocred->bonos,honocred->lecop*/,honocred->dolar,honocred->abogado
         setComp(.f.)
         ximptot+= honocred->monto
         ximptotp+= honocred->pesos
         ximptotd+= honocred->dolar
         ximptotb+= honocred->bonos
         ximptotbn+= honocred->lecop
         honocred->(dbSkip())
      enddo
      ? "Total de Honorarios a Pagar:",Str(ximptot,11,2)
      ? "                      Pesos:",Str(ximptotp,11,2)
      ? "                      Dolar:",Str(ximptotd,11,2)
      //? "                      Bonos:",Str(ximptotb,11,2)
      //? "                      Lecop:",Str(ximptotbn,11,2)
   endif
   //ACTAS
   ximptot:= 0
   xp:= 0
   xb:= 0
   xl:= 0
   xd:= 0
   cobdolar->(dbSetOrder(2))
   if cobdolar->(DBSeek(Dtos(xfec1),.t.))
      ? Replicate('-',80)
      setComp(.t.)
      ? "RECIBO        CREDITO         TOTAL   PESOS      DOLAR "
      setComp(.f.)
      ? Replicate('-',80)
      while cobdolar->(!EOF() .and. fecha<=xfec2)
         setComp(.t.)
         ? cobdolar->recibo,cobdolar->codop,cobdolar->nrocred,cobdolar->total,cobdolar->pesos/*,cobdolar->bonos,cobdolar->lecop*/,cobdolar->dolar
         setComp(.f.)
         ximptot+= cobdolar->total
         xp+= cobdolar->pesos
         xb+= cobdolar->bonos
         xl+= cobdolar->lecop
         xd+= cobdolar->dolar
         cobdolar->(dbSkip())
      enddo
      ? "Total de Cobranzas de Actas:",Str(ximptot,11,2)
      ? "                      Pesos:",Str(xp,11,2)
      //? "                      Bonos:",Str(xb,11,2)
      //? "                      Lecop:",Str(xl,11,2)
      ? "                      Dolar:",Str(xd,11,2)
   endif
   endif
   Eject
   endprn(,,,,,pSubdiarios)
   if _xp>0
      endproceso(,_xp)
   endif
   EndDo
   select auxrec
   nUse()
   fErase(aux+'.dbf')
   fErase(aux+'.ntx')
   Restore Screen From Scr
Return

function buscaenimputarj(xtitular,xnrorec,xfecha)
   if auxrec->tpunit==0 .and. auxrec->tgastos==0
      imputarj->(dbsetorder(1)) 
      imputarj->(dbseek(str(xtitular,8)+dtos(xfecha)))
      while imputarj->(!eof() .and. titular==xtitular .and. fecha==xfecha)
         if imputarj->recibo==xnrorec
            if imputarj->interes<0
               auxrec->tinteres+= -imputarj->interes
            endif
            if imputarj->punitorios<0
               auxrec->tpunit+= -imputarj->punitorios
            endif
            if imputarj->gastos<0
               auxrec->tgastos+= -imputarj->gastos
            endif
         endif
         imputarj->(dbskip())
      enddo
   endif
return


Procedure EncaReci3(nomsuc,Fec1,Fec2,hoja,cambiosuc)
   ifnil(@cambiosuc,.f.)
   if hoja==1 .or. prow()>60 .or. cambiosuc
      if hoja>1
         eject
      endif
      if xxiva=="M"
         ?nExpande("Listado de Recibos - TARJETAS Y CREDITOS")
         setcomp(.t.)
         ?empresa,"",direcc,"",telef,'    Periodo:',fec1,'-',fec2,'       Hoja:'+str(hoja,2)
         ?replicate("-",116)
         ?"Num.Credito         Recibo        Capital    Interes     Gastos   Punitor.     Descu.  Antic.        Total"
         ?"  Tarjeta "
         ?replicate("-",116)
      else
         ?nExpande("Listado de Recibos Emitidos"),"Sucursal "+Str(nomsuc,1)
         setcomp(.t.)
         ?empresa,"",direcc,"",telef,'    Periodo:',fec1,'-',fec2,'       Hoja:'+str(hoja,2)
         ?replicate("-",116)
         ?"Num.Credito         Recibo        Capital    Interes     Gastos   Punitor.     Descu.  Antic.        Total   Cuotas"
         ?"  Tarjeta "
         ?replicate("-",116)
         setcomp(.f.)
      endif
      hoja++
   endif
return

Function ListaMens()
   Local Scr:= SaveScreen()
   Local xcol
   xFec1:= xFec2:= mydate()
   xmodo:= " "
   xPlantilla:= -1
   xAbog:= -1
   xMPR:= " "
   xMen:= ""
   While .t.
   if xabog==0
      xabog:= -1
   endif
   if xplantilla==0
      xplantilla:= -1
   endif
   xMPR:= " "
   nRecu(5,5,11,70)
   @ 6,6 Say "Fecha desde:" Get xFec1
   @ 7,6 Say "      hasta:" Get xFec2 Valid xFec2>=xFec1
   @ 8,6 Say "Abogado:" Get xAbog Picture "99" Valid xAbog==-1 .or. AyuAbogado(@xAbog)
   @ 9,6 Say "Plantilla:" Get xPlantilla Picture "999" valid ayuplantilla(@xPlantilla,@xmen)
   @10,6 Say "Mensaje por registro:" Get xMPR Picture "!" valid xMPR$"SN" when xplantilla>=100
   Read
   if lastkey()==27
      exit
   endif
   if xplantilla<100
      xMPR:= "S"
   endif
   if xplantilla==-1
      xplantilla:= 0
   endif
   if xabog==-1
      xabog:= 0
   endif
   StartPrn(,1)
   Select mensajes
   mensajes->(dbSetOrder(2))
   mensajes->(dbSeek(dtos(xFec1),.t.))
   tmpntx:= getnomdbfaux("mens",".ntx")
   auxi:= "'"+dtos(xFec2)+"'"
   index on str(id)+str(recno()) to (tmpntx) for codint==xplantilla .and. abogado==xabog while dtos(fecha)<=&auxi.
   h:= 1
   mensajes->(dbgotop())
   while mensajes->(!Eof())
   if h==1 .or. prow()>55
   if h>1
      eject
   endif
   ? nNegrita(empresa)
   ? "Fecha:",mydate()
   ? "Listado por fecha de carga"
   ? "Periodo:",xfec1,xfec2,"                      Hoja N§",Str(h++,3)
   if xAbog>0
      ? "Abogado:",abogado->nombre
   endif
   if xPlantilla>=100
      if xMPR=="N"
         xmen:= planti->mensaje
         _ml:= mlcount( xmen , 35 , 4)
         for _lin:= 1 to _ml
         xren:= memoLine(xmen,35,_lin,4,.t.)
         if !empty(xren)
            ? xren
         endif
         endfor
      endif
      endif
   endif
   xcod:= mensajes->codigo
   SetComp(.t.)
   ? mensajes->codigo,mae_cli->(cmpreturn(mensajes->codigo,{|| nombre},1,.f.)),""
   SetComp(.f.) 
   auxfecha:= mensajes->FECHA
   auxid:= mensajes->id

   if xMPR=="S"
      xcol:= pcol()-1
      xpv:=  .t.
      auxmensaje:= ""
      while mensajes->(!Eof() .and. codigo==xcod .and. id==auxid)
         auxmensaje+= alltrim(mensajes->MENSAJE)+" "
         mensajes->(dbSkip())
      enddo
      _ml:= mlcount( auxmensaje , 70 , 4)
      for _lin:= 1 to _ml
      xren:= memoLine(auxmensaje,70,_lin,4,.t.)
      if !empty(xren)
         if h==1 .or. prow()>55
            if h>1
               eject
            endif
            ? nNegrita(empresa)
            ? "Fecha:",mydate()
            ? "Listado por fecha de carga"
            ? "Periodo:",xfec1,xfec2,"                      Hoja N§",Str(h++,3)
            if xAbog>0
               ? "Abogado:",abogado->nombre
            endif
         endif
         SetComp(.t.)
         if xpv
            ?? alltrim(xren)
         else
            ? space(xcol),alltrim(xren)
         endif
         xpv:= .f.
         SetComp(.f.)
      endif
      endfor
   else
      while mensajes->(!Eof() .and. codigo==xcod .and. id==auxid)
         mensajes->(dbSkip())
      enddo
      if xMPR=="N" .and. mensvar->(dbseek(str(auxid,10)))
         SetComp(.t.)
         _pv:= .t.
         while mensvar->(!eof() .and. id==auxid)
            if !_pv
               ?? "/"
            endif
            _pv:= .f.
            ?? alltrim(mensvar->var)+": "+abr_var(mensvar->var,alltrim(mensvar->val))
            mensvar->(dbskip())
         enddo
         ?? " | "
         SetComp(.f.)
      endif
   endif
      
   //agregar fecha de ultimo pago
   //busco en mae_cred
   //busco en tarjetas
   if xabog>0
      SetComp(.t.)
      mae_cred->(dbSetOrder(1))
      mae_cred->(dbSeek(xcod,.f.))
      while mae_cred->(!eof() .and. codsolic==xcod)
         if en_ajc(mae_cred->codop,mae_cred->nrocred)
            if caj_cred->abogado==xabog 
               if empty(caj_cred->cancela) .or. caj_cred->cancela>auxfecha
                  ?? " "+strtran(mae_cred->(codop+"/"+str(nrocred))," ","")
               endif     
            endif
         endif
         mae_cred->(dbskip())
      enddo
      if en_ajt(xcod)
         if caj_tarj->abogado==xabog
            if empty(caj_tarj->cancela) .or. caj_tarj->cancela>auxfecha
               ?? " "+alltrim(caj_tarj->ntarj)
            endif
         endif
      endif
      SetComp(.f.)
   endif
   ? "--------------------------------------------------------------------------------"
   EndDo
   mensajes->(nuse())
   ferase(tmpntx)
   eject
   EndPrn()
   EndDo
   Restore Screen From Scr
Return

function abr_var(v,m)
   do case
      case alltrim(v)=="FUP"
         m:= strtran(m,"ULTIMO PAGO DE CREDITO: ","")
         m:= strtran(m,"ULTIMO PAGO DE CREDITO ","")
         m:= strtran(m,"CREDITO ","")

         m:= strtran(m,"ULTIMO PAGO DE TARJETA: ","")
         m:= strtran(m,"TARJETA ","TARJ")
      case alltrim(v)=="FPA"
         m:= strtran(m,"PASADO EL ","")
         m:= strtran(m,"TARJETA PASADA EL ","TARJ ")
         m:= strtran(m,"CREDITO ","")
   endcase
return m

Function ListaPromesa()
   Local Scr:= SaveScreen()
   Local xcol
   xFec1:= xFec2:= mydate()
   xmodo:= " "
   While .t.
   //listar los que prometieron venir y no vinieron
   //y que no tienen promesas futuras
   //desde fecha xx
   nRecu(5,5,10,70)
   @ 6,6 Say "Fecha desde:" Get xFec1
   Read
   if lastkey()==27
      exit
   endif
   StartPrn(,1)
   Select promesas
   promesas->(dbSetOrder(4))
   promesas->(dbSeek(dtos(xFec1),.t.))
   h:= 1
   aDNI:= {}
   while promesas->(!Eof())
      xpos := aScan(aDNI,{|x|x[1]==promesas->codigo})
      if xpos==0
         aAdd(aDNI,{promesas->codigo,promesas->fecpago,promesas->recibo,promesas->(recno())})
         xpos:= len(aDNI)
      else
         aDNI[xpos,2]:= promesas->fecpago
         aDNI[xpos,3]:= promesas->recibo
         aDNI[xpos,4]:= promesas->(recno())
      endif
      promesas->(dbSkip())
   EndDo
   aDNI:= aSort(aDNI,,,{|x,y| x[2]<y[2] })
   mensajes->(dbSetOrder(1))
   For xpos:= 1 to len(aDNI)
   if aDNI[xpos,2] < mydate() .and. empty(aDNI[xpos,3])
      //mensajes->(dbSeek(str(aDNI[xpos,1],8)+dtos(xFec1),.t.))
      //if mensajes->codigo<>aDNI[xpos,1]
      if h==1 .or. prow()>55
         if h>1
            eject
         endif
         ? nNegrita(empresa)
         ? "Fecha:",mydate()
         ? "Listado de Promesas por fecha de promesa de pago"
         ? "Desde:",xfec1,"                      Hoja N§",Str(h++,3)
         SetComp(.t.)
         ? "Fec.Car.   DNI    NOMBRE                                   TELEFONO       PROMETIO CARGADO POR"
         SetComp(.f.)
         // 12345678 12345678 1234567890123456789012345678901234567890 123456789012345
      endif
      promesas->(dbGoto(aDNI[xpos,4]))
      SetComp(.t.)
      ? promesas->fecha,promesas->codigo,mae_cli->(cmpreturn(promesas->codigo,{|| nombre+' '+telefono},1,.f.)),;
         promesas->fecpago,n_WhoAmi(promesas->userid)
      SetComp(.f.)
      //endif
   endif
   EndFor
   eject
   EndPrn()
   EndDo
   Restore Screen From Scr
Return

Function LstCambDomi()
   Local Scr:= SaveScreen()
   xFec1:= xFec2:= mydate()
   if !n_Login()
      Return
   endif
   if !Autorizado({"SUPER","SUPLENTE"})
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
   While .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "Fecha desde:" Get xFec1
   @ 7,6 Say "      hasta:" Get xFec2 Valid xFec2>=xFec1
   Read
   if lastkey()==27
      exit
   endif
   StartPrn(,1)
   if !PrDev()
      addproceso("SUBD. CAMB.DOMI.","SUBDIARIO CAMBIO DE DOMICILIOS "+dtoc(xfec1)+"-"+dtoc(xfec2))
      _xp:= procesos->(recno())
   else
      _xp:= 0
   endif
   h:= 1
   Select domic
   dbSetOrder(2)
   dbSeek(dtos(xFec1),.t.)
   while !Eof() .and. Fecha<=xFec2
      if domic->impreso=="S"
         if h==1 .or. prow()>55
            if h>1
               eject
            endif
            ? nNegrita(empresa)
            ? "Fecha:",mydate()
            ? "Listado de Cambios de Domicilios"
            ? "Periodo:",xfec1,xfec2,"                      Hoja N§",Str(h++,3)
            ? "Fecha      DNI    NOMBRE                                   USUARIO"
            // 12345678 12345678 1234567890123456789012345678901234567890
         endif
         ? fecha,codigo,mae_cli->(cmpreturn(domic->codigo,{|| nombre},1,.f.)),n_WhoAmi(domic->userid)
      endif
      dbSkip()
   EndDo
   //agregar listado de plazos fijos
   lstPlazoFijo(xfec1,xfec2,@h)
   /*
   titPF(@h,"CREDITOS RM")
   ctarm(xfec1,xfec2,@h)
   */
   titPF(@h,"CAMBIOS DE SALARIOS QUE AFECTAN LOS LIMITES")
   ?
   ? nNegrita("CAMBIOS DE SALARIOS QUE AFECTAN LOS LIMITES")

   ?
   ? "   DNI     FECHA     SALARIO   SAL.ANT.  LIM.CRED.  LIM.COMP."
   ? "-------------------------------------------------------------"
   //12345678 12345678 1234567890 1234567890 1234567890 1234567890
   aCambios:= {}
   salario->(dbsetorder(2))
   salario->(dbSeek(dtos(xfec1),.t.))
   while salario->(!eof() .and. fecha<=xFec2)
      auxirn:= salario->(recno())
      dniauxi:= salario->dni
      if !en_ajt(dniauxi)
         salauxi:= salario->sueldo
         fecauxi:= salario->fecha
         if limcre->(dbseek(str(dniauxi,8),.f.,.t.))
            salario->(dbsetorder(1))
            salario->(dbskip(-1))
            while salario->(!bof() .and. dni==dniauxi)
               if salario->sueldo <> salauxi
                  exit
               endif
               salario->(dbskip(-1))
            enddo
            if salario->dni==dniauxi
               if salauxi >= salario->sueldo*1.20
                  salant:= salario->sueldo
                  salario->(dbgoto(auxirn))
                  salario->(dbskip(1))
                  if !(salario->dni==dniauxi .and. fecha<=xFec2)
                     //
                     xok:= .f.
                     if limcre->fecha<fecauxi
                        xdif :=  (salauxi*0.6) - limcre->limcre
                        if xdif > 30 .and. xdif > limcre->limcre*0.05
                           xok:= .t.
                        else
                           xok:= .f.
                        endif
                        xdif :=  (salauxi*2) - limcre->limcom
                        if xdif > 30 .and. xdif > limcre->limcom*0.05
                           xok:= .t.
                        else
                           xok:= .f.
                        endif
                        if salant < limcre->limcre
                           xok:= .f.
                        endif
                        if xok
                           //agregado el 8/3/07
                           if limcre->limcre > salauxi*0.6 .and. limcre->limcom > salauxi*2
                              xok:= .f.
                           endif
                        endif
                     endif
                     if xok
                        aAdd(aCambios,{dniauxi,auxirn,salant})
                     endif
                  endif
               endif
            endif
         endif
      endif
      salario->(dbsetorder(2))
      salario->(dbgoto(auxirn))
      salario->(dbskip())
   enddo
   aCambios:= aSort(aCambios,,,{|x,y| x[1]<y[1] })
   for i:= 1 to len(aCambios)
   salario->(dbgoto(aCambios[i,2]))
   limcre->(dbseek(str(salario->dni,8),.f.,.t.))
   titPF(@h,"CAMBIOS DE SALARIOS QUE AFECTAN LOS LIMITES")
   ? salario->dni,salario->fecha,salario->sueldo,str(aCambios[i,3],11,2),limcre->limcre,limcre->limcom
   endfor
   titPF(@h,"LIMITES CARGADOS POR SUPERVISOR")
   ?
   ? nNegrita("LIMITES CARGADOS POR SUPERVISOR")
   ?
   SetComp(.t.)
   ? "DNI      NOMBRE                                       LIM.CRE       LIM.COM      SALARIO USUARIO"
   ? "------------------------------------------------------------------------------------------------"
   select limcre
   dbsetorder(1)
   set filter to fecha>=xfec1 .and. fecha<=xfec2
   dbgotop()
   while !eof()
      xdni:= dni
      lcom:= 0
      lcre:= 0
      auxfec:= fecha
      while !eof() .and. dni==xdni
         lcre:= limcre
         lcom:= limcom
         usr:= userid
         auxfec:= fecha
         dbskip()
      enddo
      if usr=="13000003" .or. usr=="17000001"
         salario->(dbsetorder(1))
         if salario->(dbseek(str(xdni,8)+dtos(auxfec),.f.,.t.))
            xsal:= salario->sueldo
         else
            xsal:= 0
         endif
         mae_cli->(cmpreturn(xdni,,1,.f.))
         ? str(xdni,8),mae_cli->nombre,str(lcre,12,2),str(lcom,12,2),str(xsal,12,2),n_whoami(usr)
      endif
   enddo
   SetComp(.f.)

    
    
   titPF(@h,"RECHAZOS DE SEGURO DE VIDA")
   ?
   ? nNegrita("RECHAZOS DE SEGURO DE VIDA")
   setcomp(.t.)
   ? "DNI      NOMBRE                                   GESTION      USUARIO   FECHA DE RECHAZO"
   ? "-----------------------------------------------------------------------------------------"
   setcomp(.f.)
   select segvida
   tmpntx:= getnomdbfaux("svid",".ntx")
   index on fh to (tmpntx) for !empty(fh)
   dbseek(dtos(xfec1),.t.)
   while !eof()
      titPF(@h,"RECHAZOS DE SEGURO DE VIDA")
      setcomp(.t.)
      ? dni,mae_cli->(cmpreturn(segvida->dni,{|| nombre },1,.f.)),"Nro:",id,padr(n_whoami(userid),10),s2d(left(segvida->fh,8))+" "+h2h(substr(segvida->fh,10))
      if !empty(segvida->solic)
         ?? " N.Sol.:",str(segvida->solic,8)
      endif	  
      setcomp(.f.)
      dbskip()
   enddo
   titPF(@h,"ALQUILERES")
   ?
   ? nNegrita("ALQUILERES")
   setcomp(.t.)
   if xfec1<ctod("29/04/2015")
      ? "---------------------------------------------------------------------------------------------------------------------------------"
      ? "FECHA    RECIBO         PROPIEDAD    DEPTO    PERIODO  ALQUILER EXPENSA    AGUA     LUZ PUNITO.  GASTOS DESCU.  A CUENTA    TOTAL"
      ? "---------------------------------------------------------------------------------------------------------------------------------"
      // 12/12/12 11234-12345678 1234567890 1234567890 12/12/12 12345678 1234567 1234567 1234567 1234567 1234567 1234567 12345678 12345678
   else
      ? "----------------------------------------------------------------------------------------------------------"
      ? "FECHA    RECIBO         PROPIEDAD    DEPTO    PERIODO      ALQUILER     A CUENTA    DESCUENTO        TOTAL"
      ? "----------------------------------------------------------------------------------------------------------"
      // 12/12/12 11234-12345678 1234567890 1234567890 12/12/12 123456789012 123456789012 123456789012 123456789012
   endif
   setcomp(.f.)
   ?
   xalq:= 0
   xotros:= 0
   nuse("ALQ/RECIBOS",{"ALQ/RECIBOS1","ALQ/RECIBOS2","ALQ/RECIBOS3"},.T.,.T.)
   nuse("ALQ/CONTRATO",{"ALQ/CONTRAT1","ALQ/CONTRAT2","ALQ/CONTRAT3","ALQ/CONTRAT4","ALQ/CONTRAT5"},.T.,.T.)
   recibos->(dbSetOrder(3))
   recibos->(dbSeek(dtos(xfec1),.t.))
   while recibos->(!eof() .and. fecha<=xfec2)

      if recibos->fecha<ctod("29/04/2015")
         xok:= .t.
         xrecibo:= recibos->recibo
      else
         xok:= !empty(recibos->oficial) .or. recibos->contrato==318 //Galpon
         if recibos->contrato==318
            xrecibo:= recibos->recibo 
         else
            xrecibo:= recibos->oficial 
         endif
      endif
	
      if xok

         titPF(@h,"ALQUILERES")
         contrato->(dbSeek(recibos->contrato,.F.))
         setcomp(.t.)
         

         if recibos->anulado
            ?  recibos->fecha,;
               xrecibo,;
               contrato->prop_id,;
               contrato->depto_id,;
               recibos->periodo,;
               " **** ANULADO **** "
         else
            ?  recibos->fecha,;
               xrecibo,;
               contrato->prop_id,;
               contrato->depto_id,;
               recibos->periodo,;
               str(recibos->alquiler,12,2)
            if recibos->fecha>=ctod("29/04/2015") .and. recibos->contrato<>318
               ?? "",;
                  str(recibos->acuentaalq,12,2),;
                  str(recibos->desc_alq,12,2),;
                  str(recibos->(alquiler+acuentaalq-desc_alq),12,2)
            else
               xxx:= pcol()
               ?? "",;
                  str(recibos->acuentaalq,12,2),;
                  str(recibos->desc_alq,12,2),;
                  str(recibos->(alquiler+impuestos+expensas+agua+luz+punitorios+gastos+acuenta-descuento),12,2)
               ? space(xxx)
               if recibos->expensas<>0
                  ?? " Exp:",alltrim(str(recibos->expensas,12,2))
               endif
               if recibos->agua<>0
                  ?? " Agua:",alltrim(str(recibos->agua,12,2))
               endif
               if recibos->luz<>0
                  ?? " Luz",alltrim(str(recibos->luz,12,2))
               endif
               if recibos->punitorios<>0
                  ?? " Pun:",alltrim(str(recibos->punitorios,12,2))
               endif
               if recibos->gastos<>0
                  ?? " Gas:",alltrim(str(recibos->gastos,12,2))
               endif
               if recibos->desc_otr<>0
                  ?? " Desc Otros:",alltrim(str(recibos->desc_otr,12,2))
               endif
               if recibos->acuentaotr<>0
                  ?? " A Cta Otros:",alltrim(str(recibos->acuentaotr,12,2))
               endif                  
            endif
            if recibos->fecha>=ctod("29/04/2015") .and. recibos->contrato<>318
               xalq+= recibos->(alquiler+acuentaalq-desc_alq)
            else
               xalq+= recibos->(alquiler+impuestos+expensas+agua+luz+punitorios+gastos+acuenta-descuento)
            endif
         endif
         setcomp(.f.)
      endif
      recibos->(dbSkip())
   enddo
   setComp(.t.)
   if xfec1<ctod("29/04/2015")
      ? "---------------------------------------------------------------------------------------------------------------------------------"
      ? "                                                                                                 Total de Cobrado:",str(xalq,14,2)
      ? "---------------------------------------------------------------------------------------------------------------------------------"
   else
      ? "----------------------------------------------------------------------------------------------------------"
      ? "                                                                          Total de Cobrado:",str(xalq,14,2)
      ? "----------------------------------------------------------------------------------------------------------"
   endif
   setComp(.f.)
   recibos->(ndbclosearea())
   contrato->(ndbclosearea())
   eject
   endprn(,,,,,pSubdiarios)
   if _xp>0
      endproceso(,_xp)
   endif
   EndDo
   Restore Screen From Scr
Return

Procedure InfAntiCta()
   Startprn(,1)
   ? "Listado de Saldos de Anticipos al:",mydate(),time()
   ?
   Select Rec_dol
   dbSetOrder(2)
   dbGoTop()
   while rec_dol->(!Eof())
      cod:= codop
      cre:= nrocred
      tanticipo:= 0
      while rec_dol->(!Eof() .and. codop==cod .and. nrocred==cre)
         if rec_dol->(total-tomado)>0
            tanticipo+= rec_dol->(total-tomado)
         endif
         rec_dol->(dbSkip())
      enddo
      if tanticipo>0
         mae_cred->(cmpreturn(cod+str(cre,10),,3,.f.))
         mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
         ? cod,cre,mae_cred->codsolic,mae_cli->nombre,str(tanticipo,11,2)
      endif
   EndDo
   Eject
   EndPrn()
Return

Procedure CredJudSP() //revisar ctabanc
   //creditos en judiciales sin pagos
   local xfec1
   local xfec2
   local xabog
   local xtp
   local xop
   xfec1:= xfec2:= mydate()
   xabog:= 0
   xtp:= ctod('')
   While .t.
      nRecu(5,5,10,70)
      xfec2:= mydate()-180
      xccb:= " "
      xtp:= ctod('')
      @ 6,6 Say "Abogado:"  color ngetcolor(6) Get xAbog  Picture "999" Valid {|| x:= AyuAbogado(@xAbog),say(abogado->nombre,6,40),x}
      @ 7,6 Say "Pases a Juicio hasta el:" color ngetcolor(6) Get xFec2 Valid !empty(xFec2)
      @ 8,6 Say "    Con Cuenta Bancaria:" color ngetcolor(6) Get xccb Picture "!" valid xccb$"SN"
      @ 9,6 Say "     Sin Pagos desde el:" color ngetcolor(6) Get xtp
      read
      h:=1
      if lastkey()==27
         exit
      endif
      if empty(xtp)
         xop:= 1
      else
         xop:= 2
      endif
      infabog->(dbSetOrder(1))
      mae_cred->(dbSetOrder(3))
      cta_cte->(dbSetOrder(1))
      ctajud->(dbSetOrder(2))
      select caj_cred
      set filter to !empty(fec2) .and. fec2 <= xfec2 .and. abogado==xabog .and. propio$"S " .and. empty(cancela) .and. empty(fec3)
      startprn(,1)
      dbGotop()
      While !Eof()
         xok:= .f.
         xctaban:= ""
         if xccb=="S"
            xok:= ctajud->(dBSeek(caj_cred->(CODOP+STR(NROCRED,10)),.f.))
            while ctajud->(!Eof() .and. codop==caj_cred->codop .and. nrocred==caj_cred->nrocred)
               xctaban+= alltrim(ctajud->ctabanc)+" - "
               ctajud->(dbSkip())
            enddo
         else
            xok:= !ctajud->(dBSeek(caj_cred->(CODOP+STR(NROCRED,10)),.f.))
         endif
         if xok
            //ver fecha de pedido de informes.
            xbuscar:= space(19)+codop+str(nrocred,10)
            xfecaux:= ctod('')
            xfecinfo:= ctod('')
            if infabog->(dbSeek(xbuscar,.f.))
               while infabog->(!Eof() .and. xbuscar == tarjeta+codop+str(nrocredito))
                  if !empty(infabog->fechainfo)
                     if empty(xfecinfo)
                        xfecaux:= infabog->fecha
                     else
                        if xfecinfo <> infabog->fechainfo
                           xfecaux:= infabog->fecha
                        endif
                     endif
                     xfecinfo := infabog->fechainfo
                  endif
                  infabog->(dbSkip())
               enddo
            endif
            conpagoaux:= .f.
            xpago:= 0
            fultpago:= ctod('')
            cta_cte->(dBSeek(caj_cred->(CODOP+STR(NROCRED,10)),.f.))
            while cta_cte->(!Eof() .and. codop==caj_cred->codop .and. nrocred==caj_cred->nrocred)
               if cta_cte->codint==2 .and. cta_cte->fecalt>=fec2 .and. left(cta_cte->recibo,2)$"^B3^B5^"
                  if cta_cte->fecalt>fultpago
                     fultpago:= cta_cte->fecalt
                  endif
                  if !empty(xfecaux) .and. cta_cte->fecalt>=xfecaux
                     conpagoaux:= .t.
                  endif
                  xpago+= cta_cte->(haber-debe)
               endif
               cta_cte->(dbskip())
            enddo
            xok:= .f.
            if empty(xfecinfo)
               xok:= .t.
            else
               if xfecinfo>mydate()
                  xok:= .t.
               else
                  xok:= conpagoaux
               endif
            endif
            if xok
               xok:= .f.
               if empty(xtp)
                  xok:= xpago==0
               else
                  if xpago>0
                     if fultpago <= xtp
                        xok:= .t.
                     endif
                  endif
               endif
               if xok
                  titsp(@h,xfec2,xabog,xtp)
                  //no pago nada
                  mae_cred->(dBSeek(caj_cred->(CODOP+STR(NROCRED,10)),.f.))
                  setComp(.t.)
                  ? "    ",codop,nrocred,mae_cli->(cmpreturn(mae_cred->codsolic,{|| nombre},1,.f.))
                  if empty(xtp)
                     ?? "",fec2
                  else
                     ?? "",fultpago
                  endif
                  ?? "",xctaban
                  setComp(.f.)
               endif
            endif
         endif
         dbSkip()
      enddo
      aj_tarj->(dbSetOrder(1))
      ctajud->(dbSetOrder(3))
      select caj_tarj
      set filter to !empty(fec2) .and. fec2 <= xfec2 .and. abogado==xabog .and. propio$"S " .and. empty(cancela) .and. empty(fec3)
      dbGotop()
      While !Eof()
         xok:= .f.
         xctaban:= ""
         if xccb=="S"
            xok:= ctajud->(dBSeek(caj_tarj->(STR(TITULAR)),.f.))
            while ctajud->(!Eof() .and. Titular==caj_tarj->titular)
               xctaban+= alltrim(ctajud->ctabanc)+" - "
               ctajud->(dbSkip())
            enddo
         else
            xok:= !ctajud->(dBSeek(caj_tarj->(STR(TITULAR)),.f.))
         endif
         if xok
            //ver fecha de pedido de informes.
            xbuscar:= caj_tarj->ntarj+space(3)+str(0,10)
            xfecaux:= ctod('')
            xfecinfo:= ctod('')
            if infabog->(dbSeek(xbuscar,.f.))
               while infabog->(!Eof() .and. xbuscar == tarjeta+codop+str(nrocredito))
                  if !empty(infabog->fechainfo)
                     if empty(xfecinfo)
                        xfecaux:= infabog->fecha
                     else
                        if xfecinfo <> infabog->fechainfo
                           xfecaux:= infabog->fecha
                        endif
                     endif
                     xfecinfo := infabog->fechainfo
                  endif
                  infabog->(dbSkip())
               enddo
            endif
            conpagoaux:= .f.
            xpago:= 0
            fultpago:= ctod('')
            aj_tarj->(dBSeek(str(caj_tarj->titular),.f.))
            while aj_tarj->(!Eof() .and. titular==caj_tarj->titular)
               if aj_tarj->codint==2 .and. aj_tarj->fecmov>=fec2
                  if aj_tarj->fecmov>fultpago
                     fultpago:= aj_tarj->fecmov
                  endif
                  if !empty(xfecaux) .and. aj_tarj->fecmov>=xfecaux
                     conpagoaux:= .t.
                  endif
                  xpago+= aj_tarj->(haber-debe)
               endif
               aj_Tarj->(dbskip())
            enddo
            xok:= .f.
            if empty(xfecinfo)
               xok:= .t.
            else
               if xfecinfo>mydate()
                  xok:= .t.
               else
                  xok:= conpagoaux
               endif
            endif
            if xok
               xok:= .f.
               if empty(xtp)
                  xok:= xpago==0
               else
                  if xpago>0
                     if fultpago <= xtp
                        xok:= .t.
                     endif
                  endif
               endif
               if xok
                  titsp(@h,xfec2,xabog,xtp)
                  //no pago nada
                  tarjetas->(dBSeek(caj_tarj->titular,.f.))
                  setComp(.t.)
                  ? caj_tarj->ntarj,mae_cli->(cmpreturn(caj_tarj->titular,{|| nombre},1,.f.))
                  if empty(xtp)
                     ?? "",fec2
                  else
                     ?? "",fultpago
                  endif
                  ?? "",xctaban
                  setComp(.f.)
               endif
            endif
         endif
         dbSkip()
      enddo
      eject
      endprn()
   enddo
Return

Procedure cFlujoFondo()
   local scr:= saveScreen(),xpos
   local _caja:= 0
   xfec1:= xfec2:= mydate()
   xfiltro:= space(30)
   While .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "Fecha desde:" get xfec1
   @ 7,6 Say "      hasta:" get xfec2
   //@ 8,6 Say "        Suc:" get _caja Picture "99" valid rangos(_caja,1,2)
   @ 8,6 Say "Filtro:" Get xFiltro Picture "@!"
   read
   if lastkey()==27
      exit
   endif
   aDatos:= {}
   select arqueos
   dbsetorder(1)
   select salCaj
   dbSetOrder(1)
   //set relation to id into arqueos
   //set filter to arqueos->caja==_caja
   salCaj->(dbSeek(dtos(xfec1),.t.))
   salCaj->(dbSkip(-1))
   if salCaj->(bof())
      error("error en fecha de inicio","no hay datos")
      Loop
   endif
   auxfec:= salcaj->fecha
   xsalini:= 0
   xpsalini:= xdsalini:= xesalini:= 0
   while salCaj->(!bof() .and. fecha==auxfec)
      xsalini+= salCaj->Saldo
      xpsalini+= salCaj->PSaldo
      xdsalini+= salCaj->DSaldo
      xesalini+= salCaj->ESaldo
      salcaj->(dbskip(-1))
   enddo
   salCaj->(dbGoBottom())
   if salcaj->fecha<xfec2
      error("error en fecha final","no hay datos")
      Loop
   endif
   startprn(,1)
   mcdeta->(dbSetOrder(1))
   select arqueos
   dbSetOrder(2)
   dbSeek(dtos(xfec1),.t.)
   While !Eof() .and. fecha<=xfec2
      //if arqueos->caja==_caja
      mcdeta->(dbSeek(arqueos->id,.f.))
      while mcdeta->(!eof() .and. id==arqueos->id)
         if empty(xfiltro) .or. alltrim(xfiltro)$upper(mcdeta->nota)
            xpos:= aScan(aDatos,{|x| x[1]==mcdeta->nota})
            if xpos==0
               aAdd(aDatos,{mcdeta->nota,0,0,0,0,0,0,0,0})
               xpos:= len(aDatos)
            endif
            aDatos[xpos,2]+= mcdeta->debe
            aDatos[xpos,3]+= mcdeta->haber
            aDatos[xpos,4]+= mcdeta->(debe-(ddebe+edebe))
            aDatos[xpos,5]+= mcdeta->(haber-(dhaber+ehaber))
            aDatos[xpos,6]+= mcdeta->ddebe
            aDatos[xpos,7]+= mcdeta->dhaber
            aDatos[xpos,8]+= mcdeta->edebe
            aDatos[xpos,9]+= mcdeta->ehaber
         endif
         mcdeta->(dbSkip())
         work()
      enddo
      //endif
      dbSkip()
      work()
   enddo
   aDatos:= aSort(aDatos,,,{|x,y| x[1]<y[1]})
   ? nNegrita(empresa),"         ",mydate()
   ?
   ? "Periodo:",xfec1,xfec2
   ?
   ? nExpande("Saldo inicial: "+str(xsalini,12,2)+" $:"+alltrim(str(xpsalini,12,2))+" U$S:"+alltrim(str(xdsalini,12,2))+" EUROS:"+alltrim(str(xesalini,12,2)))
   ?
   ? nExpande("INGRESOS")
   ?
   xtot:= 0
   xptot:= 0
   xdtot:= 0
   xetot:= 0
   For xpos:= 1 to len(aDatos)
   if aDatos[xpos,2]<>0
      //? mcdesc->(cmpreturn(aDatos[xpos,1],{|| descrip},1,.f.)),str(aDatos[xpos,2],12,2)
      ? aDatos[xpos,1],str(aDatos[xpos,2],12,2)
      xsalini+= aDatos[xpos,2]
      xpsalini+= aDatos[xpos,4]
      xdsalini+= aDatos[xpos,6]
      xesalini+= aDatos[xpos,8]
      xtot+= aDatos[xpos,2]
      xptot+= aDatos[xpos,4]
      xdtot+= aDatos[xpos,6]
      xetot+= aDatos[xpos,8]
   endif
   EndFor
   ?
   ? PadR("Total de ingresos:",50),str(xtot,12,2)
   if xptot<>0
      ? PadR("Total de ingresos:",49),"$"+str(xptot,12,2)
   endif
   if xdtot<>0
      ? PadR("Total de ingresos:",47),"U$S"+str(xdtot,12,2)
   endif
   if xetot<>0
      ? PadR("Total de ingresos:",45),"EUROS"+str(xetot,12,2)
   endif
   ?
   ? nExpande("EGRESOS")
   ?
   xtot:= 0
   xptot:= 0
   xdtot:= 0
   xetot:= 0
   For xpos:= 1 to len(aDatos)
   if aDatos[xpos,3]<>0
      //? mcdesc->(cmpreturn(aDatos[xpos,1],{|| descrip},1,.f.)),str(aDatos[xpos,3],12,2)
      ? aDatos[xpos,1],str(aDatos[xpos,3],12,2)
      xsalini-= aDatos[xpos,3]
      xpsalini-= aDatos[xpos,5]
      xdsalini-= aDatos[xpos,7]
      xesalini-= aDatos[xpos,8]
      xtot+= aDatos[xpos,3]
      xptot+= aDatos[xpos,5]
      xdtot+= aDatos[xpos,7]
      xetot+= aDatos[xpos,9]
   endif
   EndFor
   ?
   ? PadR("Total de egresos:",50),str(xtot,12,2)
   if xptot<>0
      ? PadR("Total de egresos:",49),"$"+str(xptot,12,2)
   endif
   if xdtot<>0
      ? PadR("Total de egresos:",47),"U$S"+str(xdtot,12,2)
   endif
   if xetot<>0
      ? PadR("Total de egresos:",45),"EUROS"+str(xetot,12,2)
   endif
   ?
   ? nExpande("Saldo Final: "+str(xsalini,12,2)+" $:"+alltrim(str(xpsalini,12,2))+" U$S:"+alltrim(str(xdsalini,12,2))+" EUROS:"+alltrim(str(xesalini,12,2)))
   eject
   endprn()
   select salCaj
   //set relation to
   //set filter to
   EndDo
   restore Screen From Scr
Return

Procedure vFlujoFondo()
   local scr:= saveScreen(),xpos
   xfec1:= xfec2:= mydate()
   xacum:= " "
   xl:= 35
   While .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "Fecha desde:" get xfec1
   @ 7,6 Say "      hasta:" get xfec2
   @ 8,6 Say "Acumulados:" get xacum Picture "!" valid xacum$"SN"
   read
   if lastkey()==27
      exit
   endif
   aDatos:= {}
   select salCaj
   salCaj->(dbSetOrder(1))
   salCaj->(dbSeek(dtos(xfec1),.t.))
   salCaj->(dbSkip(-1))
   if salCaj->(bof())
      error("error en fecha de inicio","no hay datos")
      Loop
   endif
   xsaldoi:= salCaj->Saldo
   xsalini:= salCaj->Saldo
   salCaj->(dbGoBottom())
   if salcaj->fecha<xfec2
      error("error en fecha final","no hay datos")
      Loop
   endif
   startprn(,1)
   mcdeta->(dbSetOrder(1))
   select arqueos
   dbSetOrder(2)
   dbSeek(dtos(xfec1),.t.)
   While !Eof() .and. fecha<=xfec2
      mcdeta->(dbSeek(arqueos->id,.f.))
      while mcdeta->(!eof() .and. id==arqueos->id)
         xpos:= aScan(aDatos,{|x| x[1]==mcdeta->codint .and. x[4]==arqueos->fecha})
         if xpos==0
            aAdd(aDatos,{mcdeta->codint,0,0,arqueos->fecha})
            xpos:= len(aDatos)
         endif
         aDatos[xpos,2]+= mcdeta->debe
         aDatos[xpos,3]+= mcdeta->haber
         mcdeta->(dbSkip())
         work()
      enddo
      dbSkip()
      work()
   enddo
   aHoja:= {}
   aTotalI:= {}
   xtot:= 0
   mcdesc->(dbGotop())
   While mcdesc->(!Eof())
      xpos:= aScan(aDatos,{|x| x[1]==mcdesc->codint .and. x[2]<>0})
      if xpos>0
         aAdd(aHoja,{left(mcdesc->descrip,xl)})
         hojapos:= len(aHoja)
         xst:= 0
         contcol:= 0
         xfecha:= xfec1
         while xfecha<=xfec2
            xpos:= aScan(aDatos,{|x| x[4]==xfecha})
            if xpos>0
               xpos:= aScan(aDatos,{|x| x[1]==mcdesc->codint .and. x[4]==xfecha .and. x[2]<>0})
               tpos:= aScan(aTotalI,{|x| x[1]==xfecha})
               if tpos==0
                  aAdd(aTotalI,{xfecha,0,0})
                  tpos:= len(aTotalI)
               endif
               if xpos>0
                  xsalini+= aDatos[xpos,2]
                  xtot+= aDatos[xpos,2]
                  aTotalI[tpos,2]+= aDatos[xpos,2]
                  xst+= aDatos[xpos,2]
                  aTotalI[tpos,3]+= xst
                  aAdd(aHoja[hojapos],{aDatos[xpos,2],xst})
               else
                  aAdd(aHoja[hojapos],{0,xst})
                  aTotalI[tpos,3]+= xst
               endif
            endif
            xfecha++
         Enddo
      endif
      mcdesc->(dbSkip())
   EndDo
   xReng:= len(aHoja)
   aTotalE:= {}
   xtot:= 0
   mcdesc->(dbGotop())
   While mcdesc->(!Eof())
      xpos:= aScan(aDatos,{|x| x[1]==mcdesc->codint .and. x[3]<>0})
      if xpos>0
         aAdd(aHoja,{left(mcdesc->descrip,xl)})
         hojapos:= len(aHoja)
         xst:= 0
         xfecha:= xfec1
         while xfecha<=xfec2
            xpos:= aScan(aDatos,{|x| x[4]==xfecha})
            if xpos>0
               tpos:= aScan(aTotalE,{|x| x[1]==xfecha})
               if tpos==0
                  aAdd(aTotalE,{xfecha,0,0})
                  tpos:= len(aTotalE)
               endif
               xpos:= aScan(aDatos,{|x| x[1]==mcdesc->codint .and. x[4]==xfecha .and. x[3]<>0})
               if xpos>0
                  xsalini-= aDatos[xpos,3]
                  xtot+= aDatos[xpos,3]
                  aTotalE[tpos,2]+= aDatos[xpos,3]
                  xst+= aDatos[xpos,3]
                  aTotalE[tpos,3]+= xst
                  aAdd(aHoja[hojapos],{aDatos[xpos,3],xst})
               else
                  aAdd(aHoja[hojapos],{0,xst})
                  aTotalE[tpos,3]+= xst
               endif
            endif
            xfecha++
         Enddo
      endif
      mcdesc->(dbSkip())
   EndDo
   h:= 1
   xcol:= 1
   While xcol<=len(aTotalI)
      xcolaux:= xcol
      SetOrientation(1)
      ? nNegrita(empresa),"         ",mydate(),"        Hoja:",str(h,3)
      if h==1
         ?
         ? nExpande("Saldo inicial: "+str(xsaldoi,12,2))
         ?
      endif
      h++
      xcol:= xcolaux
      xcontcol:= 1
      setComp(.t.)
      setlpi(12)
      ? padr("INGRESOS",xl-10)+"     FECHA|"
      While xcol<=len(aTotalI) .and. xcontcol<=15
         ?? " "+dtoc(aTotalI[xcol,1])+"|"
         xcontcol++
         xcol++
      enddo
      For hojapos:= 1 to len(aHoja)
      xcol:= xcolaux
      xcontcol:= 1
      ? aHoja[hojapos,1]+"|"
      While xcol<=len(aTotalI) .and. xcontcol<=15
         ?? str(aHoja[hojapos,xcol+1,1],9,2)+"|"
         xcontcol++
         xcol++
      enddo
      if xacum=="S"
         xcol:= xcolaux
         xcontcol:= 1
         ? padl("Acumulado:",xl)+"|"
         While xcol<=len(aTotalI) .and. xcontcol<=15
            ?? str(aHoja[hojapos,xcol+1,2],9,2)+"|"
            xcontcol++
            xcol++
         enddo
      endif
      if hojapos==xreng
         //imprimo total de ingresos
         xcol:= xcolaux
         xcontcol:= 1
         ? padr("TOTAL DE INGRESOS",xl)+"|"
         While xcol<=len(aTotalI) .and. xcontcol<=15
            ?? str(aTotalI[xcol,2],9,2)+"|"
            xcontcol++
            xcol++
         enddo
         if xacum=="S"
            xcol:= xcolaux
            xcontcol:= 1
            ? padl("Acumulado",xl)+"|"
            While xcol<=len(aTotalI) .and. xcontcol<=15
               ?? str(aTotalI[xcol,3],9,2)+"|"
               xcontcol++
               xcol++
            enddo
         endif
         xcol:= xcolaux
         xcontcol:= 1
         ?
         ? padr("EGRESOS",xl-10)+"     FECHA|"
         While xcol<=len(aTotalE) .and. xcontcol<=15
            ?? " "+dtoc(aTotalE[xcol,1])+"|"
            xcontcol++
            xcol++
         enddo
      endif
      if hojapos==len(aHoja)
         //imprimo total de egresos
         xcol:= xcolaux
         xcontcol:= 1
         ? padr("TOTAL DE EGRESOS",xl)+"|"
         While xcol<=len(aTotalE) .and. xcontcol<=15
            ?? str(aTotalE[xcol,2],9,2)+"|"
            xcontcol++
            xcol++
         enddo
         if xacum=="S"
            xcol:= xcolaux
            xcontcol:= 1
            ? padl("Acumulado",xl)+"|"
            While xcol<=len(aTotalE) .and. xcontcol<=15
               ?? str(aTotalE[xcol,3],9,2)+"|"
               xcontcol++
               xcol++
            enddo
         endif
      endif
      EndFor
      setlpi(6)
      setcomp(.f.)
      if xcol>len(aTotalI)
         ?
         ? nExpande("Saldo Final: "+str(xsalini,12,2))
      endif
      eject
      EndDo
      endprn()
   EndDo
   restore Screen From Scr
Return

Procedure FlujoFondo()
   local scr:= saveScreen(),xpos
   local _caja:= 0
   xfec1:= xfec2:= mydate()
   xacum:= " "
   xl:= 35
   While .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "Fecha desde:" get xfec1
   @ 7,6 Say "      hasta:" get xfec2
   @ 8,6 Say "Acumulados:" get xacum Picture "!" valid xacum$"SN"
   //   @ 9,6 Say "      Caja:" get _caja Picture "99" valid rangos(_caja,1,2)
   read
   if lastkey()==27
      exit
   endif
   aDatos:= {}
   select arqueos
   dbsetorder(1)
   select salCaj
   dbSetOrder(1)
   //set relation to id into arqueos
   //set filter to arqueos->caja==_caja
   salCaj->(dbSeek(dtos(xfec1),.t.))
   salCaj->(dbSkip(-1))
   if salCaj->(bof())
      error("error en fecha de inicio","no hay datos")
      Loop
   endif
   auxfec:= salcaj->fecha
   xsalini:= 0
   xsaldoi:= 0
   while salCaj->(!bof() .and. fecha==auxfec)
      xsalini+= salCaj->Saldo
      xsaldoi+= salCaj->Saldo
      salcaj->(dbskip(-1))
   enddo

   salCaj->(dbGoBottom())
   if salcaj->fecha<xfec2
      error("error en fecha final","no hay datos")
      Loop
   endif
   startprn(,1)
   aCodigos:= {}
   mcdeta->(dbSetOrder(1))
   select arqueos
   dbSetOrder(2)
   dbSeek(dtos(xfec1),.t.)
   While !Eof() .and. fecha<=xfec2
      //if arqueos->caja==_caja
      mcdeta->(dbSeek(arqueos->id,.f.))
      while mcdeta->(!eof() .and. id==arqueos->id)
         xpos:= aScan(aDatos,{|x| x[1]==mcdeta->nota .and. x[4]==arqueos->fecha})
         if xpos==0
            aAdd(aDatos,{mcdeta->nota,0,0,arqueos->fecha})
            xpos:= len(aDatos)
         endif
         aDatos[xpos,2]+= mcdeta->debe
         aDatos[xpos,3]+= mcdeta->haber
         xpos:= aScan(aCodigos,mcdeta->nota)
         if xpos==0
            aAdd(aCodigos,mcdeta->nota)
         endif
         mcdeta->(dbSkip())
         work()
      enddo
      //endif
      dbSkip()
      work()
   enddo
   aHoja:= {}
   aTotalI:= {}
   xtot:= 0
   For cPos:= 1 to len(aCodigos)
   xpos:= aScan(aDatos,{|x| x[1]==aCodigos[cPos] .and. x[2]<>0})
   if xpos>0
      aAdd(aHoja,{left(aCodigos[cPos],xl)})
      hojapos:= len(aHoja)
      xst:= 0
      contcol:= 0
      xfecha:= xfec1
      while xfecha<=xfec2
         xpos:= aScan(aDatos,{|x| x[4]==xfecha})
         if xpos>0
            xpos:= aScan(aDatos,{|x| x[1]==aCodigos[cPos] .and. x[4]==xfecha .and. x[2]<>0})
            tpos:= aScan(aTotalI,{|x| x[1]==xfecha})
            if tpos==0
               aAdd(aTotalI,{xfecha,0,0})
               tpos:= len(aTotalI)
            endif
            if xpos>0
               xsalini+= aDatos[xpos,2]
               xtot+= aDatos[xpos,2]
               aTotalI[tpos,2]+= aDatos[xpos,2]
               xst+= aDatos[xpos,2]
               aTotalI[tpos,3]+= xst
               aAdd(aHoja[hojapos],{aDatos[xpos,2],xst})
            else
               aAdd(aHoja[hojapos],{0,xst})
               aTotalI[tpos,3]+= xst
            endif
         endif
         xfecha++
      Enddo
   endif
   EndFor
   xReng:= len(aHoja)
   aTotalE:= {}
   xtot:= 0
   For cPos:= 1 to len(aCodigos)
   xpos:= aScan(aDatos,{|x| x[1]==aCodigos[cPos] .and. x[3]<>0})
   if xpos>0
      aAdd(aHoja,{left(aCodigos[cPos],xl)})
      hojapos:= len(aHoja)
      xst:= 0
      xfecha:= xfec1
      while xfecha<=xfec2
         xpos:= aScan(aDatos,{|x| x[4]==xfecha})
         if xpos>0
            tpos:= aScan(aTotalE,{|x| x[1]==xfecha})
            if tpos==0
               aAdd(aTotalE,{xfecha,0,0})
               tpos:= len(aTotalE)
            endif
            xpos:= aScan(aDatos,{|x| x[1]==aCodigos[cPos] .and. x[4]==xfecha .and. x[3]<>0})
            if xpos>0
               xsalini-= aDatos[xpos,3]
               xtot+= aDatos[xpos,3]
               aTotalE[tpos,2]+= aDatos[xpos,3]
               xst+= aDatos[xpos,3]
               aTotalE[tpos,3]+= xst
               aAdd(aHoja[hojapos],{aDatos[xpos,3],xst})
            else
               aAdd(aHoja[hojapos],{0,xst})
               aTotalE[tpos,3]+= xst
            endif
         endif
         xfecha++
      Enddo
   endif
   EndFor
   h:= 1
   xcol:= 1
   While xcol<=len(aTotalI)
      xcolaux:= xcol
      SetOrientation(1)
      ? nNegrita(empresa)," ",mydate(),"    Hoja:",str(h,3)
      if h==1
         ?
         ? nExpande("Saldo inicial: "+str(xsaldoi,12,2))
         ?
      endif
      h++
      xcol:= xcolaux
      xcontcol:= 1
      setComp(.t.)
      setlpi(12)
      ? padr("INGRESOS",xl-10)+"     FECHA|"
      While xcol<=len(aTotalI) .and. xcontcol<=15
         ?? " "+dtoc(aTotalI[xcol,1])+"|"
         xcontcol++
         xcol++
      enddo
      For hojapos:= 1 to len(aHoja)
      xcol:= xcolaux
      xcontcol:= 1
      ? aHoja[hojapos,1]+"|"
      While xcol<=len(aTotalI) .and. xcontcol<=15
         ?? str(aHoja[hojapos,xcol+1,1],9,2)+"|"
         xcontcol++
         xcol++
      enddo
      if xacum=="S"
         xcol:= xcolaux
         xcontcol:= 1
         ? padl("Acumulado:",xl)+"|"
         While xcol<=len(aTotalI) .and. xcontcol<=15
            ?? str(aHoja[hojapos,xcol+1,2],9,2)+"|"
            xcontcol++
            xcol++
         enddo
      endif
      if hojapos==xreng
         //imprimo total de ingresos
         xcol:= xcolaux
         xcontcol:= 1
         ? padr("TOTAL DE INGRESOS",xl)+"|"
         While xcol<=len(aTotalI) .and. xcontcol<=15
            ?? str(aTotalI[xcol,2],9,2)+"|"
            xcontcol++
            xcol++
         enddo
         if xacum=="S"
            xcol:= xcolaux
            xcontcol:= 1
            ? padl("Acumulado",xl)+"|"
            While xcol<=len(aTotalI) .and. xcontcol<=15
               ?? str(aTotalI[xcol,3],9,2)+"|"
               xcontcol++
               xcol++
            enddo
         endif
         xcol:= xcolaux
         xcontcol:= 1
         ?
         ? padr("EGRESOS",xl-10)+"     FECHA|"
         While xcol<=len(aTotalE) .and. xcontcol<=15
            ?? " "+dtoc(aTotalE[xcol,1])+"|"
            xcontcol++
            xcol++
         enddo
      endif
      if hojapos==len(aHoja)
         //imprimo total de egresos
         xcol:= xcolaux
         xcontcol:= 1
         ? padr("TOTAL DE EGRESOS",xl)+"|"
         While xcol<=len(aTotalE) .and. xcontcol<=15
            ?? str(aTotalE[xcol,2],9,2)+"|"
            xcontcol++
            xcol++
         enddo
         if xacum=="S"
            xcol:= xcolaux
            xcontcol:= 1
            ? padl("Acumulado",xl)+"|"
            While xcol<=len(aTotalE) .and. xcontcol<=15
               ?? str(aTotalE[xcol,3],9,2)+"|"
               xcontcol++
               xcol++
            enddo
         endif
      endif
      EndFor
      setlpi(6)
      setcomp(.f.)
      if xcol>len(aTotalI)
         ?
         ? nExpande("Saldo Final: "+str(xsalini,12,2))
      endif
      eject
      EndDo
      endprn()
      select salCaj
      //   set relation to
      //   set filter to
   EndDo
   restore Screen From Scr
Return
