#include "print.ch"
#include "inkey.ch"

Function Mensajescr()
local scr:= savescreen()
if !n_Login()
   return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   return
endif
xmen1:= xmen2:= xmen3:= xmen4:= space(70)
menscr->(dbsetorder(1))
if menscr->(dbseek(mae_cred->(codop+str(nrocred)),.f.))
   startprn(,1)
   while menscr->(!eof() .and. codop==mae_cred->codop .and. nrocred==mae_cred->nrocred)
      ? menscr->fecha,menscr->hora,n_whoami(menscr->userid)
      if !empty(menscr->mens1)
         ? menscr->mens1
      endif
      if !empty(menscr->mens2)
         ? menscr->mens2
      endif
      if !empty(menscr->mens3)
         ? menscr->mens3
      endif
      if !empty(menscr->mens4)
         ? menscr->mens4
      endif
      ? "--------------------------------------------------------------------------"
      menscr->(dbskip())
   enddo
   eject
   endprn()
endif
nRecu(3,5,10,78,"MENSAJE")
@ 6,6 Get xMen1 Picture "@!" valid !empty(xMen1)
@ 7,6 Get xMen2 Picture "@!"
@ 8,6 Get xMen3 Picture "@!"
@ 9,6 Get xMen4 Picture "@!"
read
if lastkey()==K_ENTER
   if confirm("Graba Mensaje",{"Si","No"})==1
      menscr->(ndbappend())
      menscr->fecha:= mydate()
      menscr->hora:= time()
      menscr->codop:= mae_cred->codop
      menscr->nrocred:= mae_cred->nrocred
      menscr->userid:= n_UserId()
      menscr->mens1:= xMen1
      menscr->mens2:= xMen2
      menscr->mens3:= xMen3
      menscr->mens4:= xMen4
      menscr->(dbunlock())
      menscr->(dbcommit())
   endif
endif
restore screen from scr
Return

Procedure CerCanc(pRec,xTotRec,xTotGas)
StartPrint(pFacturas,1)
?
?
? nExpande(empresa)
? nNegrita("Préstamos personales")
? "---------------------------------------------------------------------------"
? nComprime(direcc+" - "+telef)
?
?
?
? nNegrita(PADL("CORDOBA, "+upper(strFec),70))
?
? nExpande("CERTIFICADO DE CANCELACION")
?
? nNegrita("CREDITO: "+mae_cred->(codop+" "+str(nrocred))+"   RECIBO REF:"+pRec)
? 
? nNegrita("CLIENTE: "+mae_cli->nombre+" DNI:"+str(mae_cli->codigo))
?
? "Por la presente certificamos que en el dia de la fecha el Sr(a)"
?
? padr(alltrim(mae_cli->nombre),50,"_"),"ha cancelado"
?
? "en su totalidad el credito de referencia, no  adeudandose  suma"
?
? "alguna bajo ningun concepto.-"
?
? 
?
?
?
?
? "                                       -----------------------"
? "                                       Sello y firma de Cajero"
?
?
?
?
?
?
? "---------------------------------------------------------------"
? 
? nNegrita("CREDITO: "+mae_cred->(codop+" "+str(nrocred))+"   FECHA:"+dtoc(mydate()))
? 
? "Composicion de Cancelacion:                     Para Caja"
?
? "Por Recibo Nro:",pRec,"$",Str(xTotRec,10,2)
?
? "            Gastos Cancelacion $",Str(xTotGas,10,2)
?
? "                Total a Abonar $",nNegrita(Str(xTotGas+xTotRec,10,2))
Eject()
EndPrint()
Return

Procedure Nh65()
//recorrer la cuenta corriente
return
rt:= {}
select mae_cred
dbsetorder(3)
dbseek("NH         65")
select cta_cte
dbseek("NH         65")
aCuenta:= {}
While !eof() .and. codop=="NH " .and. nrocred==55
   if !empty(recibo)
      aAdd(aCuenta,{recno(),left(recibo,2)+str(val(substr(recibo,4)),10),cuota})
      nrlock()
      dbdelete()
   endif
   dbskip()
enddo
aCuenta:= aSort(aCuenta,,,{|x,y| x[2]+str(x[3],2)+str(x[1],8)<=y[2]+str(y[3],2)+str(y[1],8)})
fin:= .f.
xsi:= 1
while !fin
   dbgoto(aCuenta[xsi,1])
   __recibo:= recibo
   __cta:= cuota
   __fecha:= fecalt
   error(__recibo,str(__cta),dtos(__fecha))
   if left(recibo,2)$"^B2^B4^"
      xxx:= aCuenta[xsi,2]+str(aCuenta[xsi,3],2)
      while xxx == aCuenta[xsi,2]+str(aCuenta[xsi,3],2)
         dbgoto(aCuenta[xsi,1])
         nrlock()
         recall
         xsi++
      enddo
      ImputaPagos(__Recibo,.f.,__cta,__fecha)
   else
      xxx:= aCuenta[xsi,2]
      while xxx == aCuenta[xsi,2]
         dbgoto(aCuenta[xsi,1])
         nrlock()
         recall
         xsi++
      enddo
      ImputaPagos(__Recibo,.t.,0,__fecha)
   endif
   select cta_cte
enddo
Return

Procedure vieImpuPagoaCta()
Local Scr:= SaveScreen()
Local I,ADatos:= {},punitAux:= 0,tDias:= tPunit:= tSaldo:= carta:= saldCuot:= 0
return

   aDatos:= {}
   Cod:= mae_cred->codop
   cre:= mae_cred->nrocred
   Mae_Oper->(cmpReturn(cod,,1,.f.))
   en_AJC(cod,cre)
   xCER:= GetCER()
   MontoCER:= 0 //round(mae_cred->impcuota*xCER,2)
   xgastos:= mae_cred->gastos
   //Agarro cuota por cuota
   aPagos:= {}
   rec_dol->(dbSetOrder(2))
   rec_dol->(dbSeek(cod+str(cre,10),.f.))
   while rec_dol->(!Eof() .and. codop==cod .and. nrocred==cre)
      if rec_dol->(total-tomado)>0
                            //  1              2                3             4                         5      6
         aAdd(aPagos,{rec_dol->(recno()),rec_dol->total,rec_dol->tomado,rec_dol->fecha,rec_dol->(total-tomado),{}})
      endif
      rec_dol->(dbSkip())
   enddo
   if len(aPagos)>0
      aCuotas:= {}
      ultcanc:= 0
      //For I:= 1 to mae_cred->cuotas
      I:= 15
      saldoCuot:= 0 //SaldoCuota(I)
 	   xgastos:= 512.04
          if .t.
             aAdd(aCuotas,{I,saldoCuot+MontoCER+xGastos,UltPago(I),vencimcuot(I),{},xGastos})
             xGastos:= 0
             subind:= len(aCuotas)
             xcancela:= .f.
             For p:= 1 to len(aPagos)
                sintomar:= round(aPagos[p,5],2)
 		          error(str(sintomar))
                if sintomar>0
                   dp:= 0
                   xpuni:= 0
                   auxvto:= max(aCuotas[subind,3],aCuotas[subind,4])
                   xfecha:= aPagos[p,4]
                   if auxvto<xfecha
                      dp:= xfecha-auxvto
                      xtasa:= mae_oper->TasaInt/30*dp
                      //xpuni:= round((aCuotas[subind,2]-aCuotas[subind,6])*xtasa,2)
                   endif
                   aCuotas[subind,2]+= xpuni
                   aCuotas[subind,3]+= xfecha
                   if round(aCuotas[subind,2],2)>sintomar
                      tomar:= sintomar
                   else
                      tomar:= round(aCuotas[subind,2],2)
                   endif
		   error(str(tomar))
                   aCuotas[subind,2]-= tomar
                   aAdd(aCuotas[subind,5],{p,xpuni,tomar,aCuotas[subind,6]})
                   aCuotas[subind,6]:= 0
                   aPagos[p,5]-= tomar
                endif
                if round(aCuotas[subind,2],2)<=0
                   //la cuota quedo cancelada
                   xcancela:= .t.
                   ultcanc:= I
                   exit
                endif
             EndFor
             if !xcancela
                //exit
             endif
          else
             ultcanc:= I
          endif
      //endFor
      For subind:= 1 to len(aCuotas)
         error(str(subind),str(acuotas[subind,2]),str(acuotas[subind,1],2))
         if round(aCuotas[subind,2],2)<=0 .or. acuotas[subind,1]==15
            //es una cuota cancelada
            i:= aCuotas[subind,1]
            subpag:= len(aCuotas[subind,5])
            p:= aCuotas[subind,5,subpag,1]
            rec_dol->(dbGoto(aPagos[p,1]))
            xuf:= aPagos[p,4]
            xur:= rec_dol->recibo
            For subpag:= 1 to len(aCuotas[subind,5])
                p:= aCuotas[subind,5,subpag,1]
                rec_dol->(dbGoto(aPagos[p,1]))
                xpuni  := aCuotas[subind,5,subpag,2]
                xpagos := aCuotas[subind,5,subpag,3]
                xgastos:= aCuotas[subind,5,subpag,4]
                xFecha := xuf
                xrecibo:= xur
                xFecha2:= aPagos[p,4]
                xrecibo2:= strtran(rec_dol->recibo,"."," ")
                //////
                rec_dol->(nrlock())
                porc_tomado:= xpagos/rec_dol->total
                rec_dol->tomado:= rec_dol->tomado+xpagos
                xp:= rec_dol->pesos*porc_tomado
                xd:= rec_dol->dolar*porc_tomado
                xb:= rec_dol->bonos*porc_tomado
                tp:= rec_dol->totp*porc_tomado
                td:= rec_dol->totd*porc_tomado
                tb:= rec_dol->totb*porc_tomado
                rec_dol->(ndbAppend())
                replace rec_dol->codop   with mae_cred->codop
                replace rec_dol->nrocred with mae_cred->nrocred
                replace rec_dol->recibo  with alltrim(xrecibo)
                replace rec_dol->fecha   with xfecha
                replace rec_dol->recibo2  with alltrim(xrecibo2)
                replace rec_dol->fecha2   with xfecha2
                replace rec_dol->total   with -xpagos
                replace rec_dol->tomado  with -xpagos
                replace rec_dol->totp    with -tp
                replace rec_dol->totd    with -td
                replace rec_dol->totb    with -tb
                replace rec_dol->pesos   with -xp
                replace rec_dol->dolar   with -xd
                replace rec_dol->bonos   with -xb
                rec_fac->(ndbAppend())
                replace rec_fac->codop   with mae_cred->codop
                replace rec_fac->nrocred with mae_cred->nrocred
                replace rec_fac->recibo  with xrecibo
                replace rec_fac->fecha   with xfecha
                replace rec_fac->recibo2  with xrecibo2
                replace rec_fac->fecha2   with xfecha2
                replace rec_fac->total   with xpagos
                replace rec_fac->totp    with tp
                replace rec_fac->totd    with td
                replace rec_fac->totb    with tb
                replace rec_fac->pesos   with xp
                replace rec_fac->dolar   with xd
                replace rec_fac->bonos   with xb
                /////
                //agregar punitorios
                if xpuni<>0
                   cta_cte->(ndbAppend())
                   replace cta_cte->CODIGO  with mae_cred->codsolic
                   replace cta_cte->DEBE    with xpuni
                   replace cta_cte->HABER   with 0
                   replace cta_cte->CODOP   with mae_Cred->codop
                   replace cta_cte->NROCRED with mae_cred->nrocred
                   replace cta_cte->CUOTA   with I
                   replace cta_cte->FECALT  with xfecha
                   replace cta_cte->FECMOV  with xfecha
                   replace cta_cte->CODINT  with 3
                   replace cta_cte->RECIBO  with xRecibo
                   replace cta_cte->RECIBO2 with xRecibo2
                   replace cta_cte->FECHA2  with xFecha2
                   cta_cte->(ndbunlock())
                   aDR:= cta_cte->(getafield2())
                   imp_dol->(putafield2(aDR,1))
                endif
                if xgastos<>0
                   //gastos cta. devengado
                   cta_cte->(ndbAppend())
                   replace cta_cte->CODIGO  with mae_cred->codsolic
                   replace cta_cte->DEBE    with xgastos
                   replace cta_cte->HABER   with 0
                   replace cta_cte->CODOP   with mae_Cred->codop
                   replace cta_cte->NROCRED with mae_cred->nrocred
                   replace cta_cte->CUOTA   with I
                   replace cta_cte->FECALT  with xfecha
                   replace cta_cte->FECMOV  with xfecha
                   replace cta_cte->CODINT  with 5
                   replace cta_cte->RECIBO  with xRecibo
                   replace cta_cte->RECIBO2 with xRecibo2
                   replace cta_cte->FECHA2  with xFecha2
                   cta_cte->(ndbunlock())
                   aDR:= cta_cte->(getafield2())
                   imp_dol->(putafield2(aDR,1))
                endif
                if xpagos>0
                   //pago de cuota
                   cta_cte->(ndbAppend())
                   replace cta_cte->CODIGO  with mae_cred->codsolic
                   replace cta_cte->DEBE    with 0
                   replace cta_cte->HABER   with xpagos
                   replace cta_cte->CODOP   with mae_Cred->codop
                   replace cta_cte->NROCRED with mae_cred->nrocred
                   replace cta_cte->CUOTA   with I
                   replace cta_cte->FECALT  with xfecha
                   replace cta_cte->FECMOV  with xfecha
                   replace cta_cte->CODINT  with 2
                   replace cta_cte->RECIBO  with xRecibo
                   replace cta_cte->RECIBO2 with xRecibo2
                   replace cta_cte->FECHA2  with xFecha2
                   cta_cte->(ndbunlock())
                   aDR:= cta_cte->(getafield2())
                   imp_dol->(putafield2(aDR,1))
                endif
                if subpag == len(aCuotas[subind,5])
                   if MontoCER>0
                      //cargo el CER
                      cta_cte->(ndbAppend())
                      replace cta_cte->CODIGO  with mae_cred->codsolic
                      replace cta_cte->DEBE    with MontoCER
                      replace cta_cte->HABER   with 0
                      replace cta_cte->CODOP   with mae_Cred->codop
                      replace cta_cte->NROCRED with mae_cred->nrocred
                      replace cta_cte->CUOTA   with I
                      replace cta_cte->FECALT  with xfecha
                      replace cta_cte->FECMOV  with xfecha
                      replace cta_cte->CODINT  with 5
                      replace cta_cte->RECIBO  with xRecibo
                      replace cta_cte->RECIBO2 with xRecibo2
                      replace cta_cte->FECHA2  with xFecha2
                      replace cta_cte->USERID  with "CER" //parche para decir que este monto es el recargo por CER
                      cta_cte->(ndbunlock())
                      aDR:= cta_cte->(getafield2())
                      imp_dol->(putafield2(aDR,1))
                      gastoscr->(ndbAppend())
                      gastoscr->CODOP   := mae_cred->codop
                      gastoscr->NROCRED := mae_cred->nrocred
                      gastoscr->MONTO   := montoCER
                      gastoscr->FECHA   := xfecha
                      gastoscr->CODIGO  := 12
                      gastoscr->GXIJ    := .f.
                   endif
                endif
                ImputaPagos(xRecibo,.f.,I,xFecha)
            EndFor
          //  mae_cred->(nrlock())
          //  mae_cred->gastos:= 0
          //  mae_cred->cuotadeu:= mae_cred->cuotadeu-1
         EndIf
      EndFor
   endif
return

Procedure ImpuPagoaCta()
Local Scr:= SaveScreen()
Local I,ADatos:= {},punitAux:= 0,tDias:= tPunit:= tSaldo:= carta:= saldCuot:= 0

//return
   aDatos:= {}
   Cod:= mae_cred->codop
   cre:= mae_cred->nrocred
   Mae_Oper->(cmpReturn(cod,,1,.f.))
   en_AJC(cod,cre)
   xCER:= GetCER()
   MontoCER:= 0 //round(mae_cred->impcuota*xCER,2)
   xCVS:= GetCVS(myDate())
   MontoCVS:= mae_cred->impcuota*xCVS
   xgastos:= mae_cred->gastos
   //Agarro cuota por cuota
   aPagos:= {}
   rec_dol->(dbSetOrder(2))
   rec_dol->(dbSeek(cod+str(cre,10),.f.))
   while rec_dol->(!Eof() .and. codop==cod .and. nrocred==cre)
      if rec_dol->(total-tomado)>0
                            //  1              2                3             4                         5      6
         aAdd(aPagos,{rec_dol->(recno()),rec_dol->total,rec_dol->tomado,rec_dol->fecha,rec_dol->(total-tomado),{}})
      endif
      rec_dol->(dbSkip())
   enddo
   if len(aPagos)>0
      aCuotas:= {}
      ultcanc:= 0
      For I:= 1 to mae_cred->cuotas
          saldoCuot:= SaldoCuota(I)
          if saldocuot>0
  	          error(str(i),str(saldocuot+MontoCer+Montocvs+xGastos))
             aAdd(aCuotas,{I,saldoCuot+MontoCER+montocvs+xGastos,UltPago(I),vencimcuot(I),{},xGastos})
             xGastos:= 0
             subind:= len(aCuotas)
             xcancela:= .f.
             For p:= 1 to len(aPagos)
                sintomar:= round(aPagos[p,5],2)
		          error(str(sintomar))
                if sintomar>0
                   dp:= 0
                   xpuni:= 0
                   auxvto:= max(aCuotas[subind,3],aCuotas[subind,4])
                   xfecha:= aPagos[p,4]
                   if auxvto<xfecha
                      dp:= xfecha-auxvto
                      xtasa:= mae_oper->TasaInt/30*dp
                      xpuni:= round((aCuotas[subind,2]-aCuotas[subind,6])*xtasa,2)
                   endif
                   aCuotas[subind,2]+= xpuni
                   aCuotas[subind,3]+= xfecha
                   if round(aCuotas[subind,2],2)>sintomar
                      tomar:= sintomar
                   else
                      tomar:= round(aCuotas[subind,2],2)
                   endif
		             error(str(tomar))
                   aCuotas[subind,2]-= tomar
                   aAdd(aCuotas[subind,5],{p,xpuni,tomar,aCuotas[subind,6]})
                   aCuotas[subind,6]:= 0
                   aPagos[p,5]-= tomar
                endif
                if round(aCuotas[subind,2],2)<=0
                   //la cuota quedo cancelada
                   xcancela:= .t.
                   ultcanc:= I
                   exit
                endif
             EndFor
             if !xcancela
                exit
             endif
          else
             ultcanc:= I
          endif
      endFor
      For subind:= 1 to len(aCuotas)
         //error(str(subind),str(acuotas[subind,2]),"1111")
         if round(aCuotas[subind,2],2)<=0
            //es una cuota cancelada
            i:= aCuotas[subind,1]
            subpag:= len(aCuotas[subind,5])
            p:= aCuotas[subind,5,subpag,1]
            rec_dol->(dbGoto(aPagos[p,1]))
            xuf:= aPagos[p,4]
            xur:= rec_dol->recibo
            For subpag:= 1 to len(aCuotas[subind,5])
                p:= aCuotas[subind,5,subpag,1]
                rec_dol->(dbGoto(aPagos[p,1]))
                xpuni  := aCuotas[subind,5,subpag,2]
                xpagos := aCuotas[subind,5,subpag,3]
                xgastos:= aCuotas[subind,5,subpag,4]
                xFecha := xuf
                xrecibo:= xur
                xFecha2:= aPagos[p,4]
                xrecibo2:= strtran(rec_dol->recibo,"."," ")
                //////
                rec_dol->(nrlock())
                porc_tomado:= xpagos/rec_dol->total
                rec_dol->tomado:= rec_dol->tomado+xpagos
                xp:= rec_dol->pesos*porc_tomado
                xd:= rec_dol->dolar*porc_tomado
                xb:= rec_dol->bonos*porc_tomado
                tp:= rec_dol->totp*porc_tomado
                td:= rec_dol->totd*porc_tomado
                tb:= rec_dol->totb*porc_tomado
                rec_dol->(ndbAppend())
                replace rec_dol->codop   with mae_cred->codop
                replace rec_dol->nrocred with mae_cred->nrocred
                replace rec_dol->recibo  with alltrim(xrecibo)
                replace rec_dol->fecha   with mydate() //xfecha
                replace rec_dol->recibo2  with alltrim(xrecibo2)
                replace rec_dol->fecha2   with xfecha2
                replace rec_dol->total   with -xpagos
                replace rec_dol->tomado  with -xpagos
                replace rec_dol->totp    with -tp
                replace rec_dol->totd    with -td
                replace rec_dol->totb    with -tb
                replace rec_dol->pesos   with -xp
                replace rec_dol->dolar   with -xd
                replace rec_dol->bonos   with -xb
                rec_fac->(ndbAppend())
                replace rec_fac->codop   with mae_cred->codop
                replace rec_fac->nrocred with mae_cred->nrocred
                replace rec_fac->recibo  with xrecibo
                replace rec_fac->fecha   with mydate() //xfecha
                replace rec_fac->recibo2  with xrecibo2
                replace rec_fac->fecha2   with xfecha2
                replace rec_fac->total   with xpagos
                replace rec_fac->totp    with tp
                replace rec_fac->totd    with td
                replace rec_fac->totb    with tb
                replace rec_fac->pesos   with xp
                replace rec_fac->dolar   with xd
                replace rec_fac->bonos   with xb
                /////
                //agregar punitorios
                if xpuni<>0
                   cta_cte->(ndbAppend())
                   replace cta_cte->CODIGO  with mae_cred->codsolic
                   replace cta_cte->DEBE    with xpuni
                   replace cta_cte->HABER   with 0
                   replace cta_cte->CODOP   with mae_Cred->codop
                   replace cta_cte->NROCRED with mae_cred->nrocred
                   replace cta_cte->CUOTA   with I
                   replace cta_cte->FECALT  with mydate() //xfecha
                   replace cta_cte->FECMOV  with mydate() //xfecha
                   replace cta_cte->CODINT  with 3
                   replace cta_cte->RECIBO  with xRecibo
                   replace cta_cte->RECIBO2 with xRecibo2
                   replace cta_cte->FECHA2  with xFecha2
                   cta_cte->(ndbunlock())
                   aDR:= cta_cte->(getafield2())
                   imp_dol->(putafield2(aDR,1))
                endif
                if xgastos<>0
                   //gastos cta. devengado
                   cta_cte->(ndbAppend())
                   replace cta_cte->CODIGO  with mae_cred->codsolic
                   replace cta_cte->DEBE    with xgastos
                   replace cta_cte->HABER   with 0
                   replace cta_cte->CODOP   with mae_Cred->codop
                   replace cta_cte->NROCRED with mae_cred->nrocred
                   replace cta_cte->CUOTA   with I
                   replace cta_cte->FECALT  with mydate() //xfecha
                   replace cta_cte->FECMOV  with mydate() //xfecha
                   replace cta_cte->CODINT  with 5
                   replace cta_cte->RECIBO  with xRecibo
                   replace cta_cte->RECIBO2 with xRecibo2
                   replace cta_cte->FECHA2  with xFecha2
                   cta_cte->(ndbunlock())
                   aDR:= cta_cte->(getafield2())
                   imp_dol->(putafield2(aDR,1))
                endif
                if xpagos>0
                   //pago de cuota
                   cta_cte->(ndbAppend())
                   replace cta_cte->CODIGO  with mae_cred->codsolic
                   replace cta_cte->DEBE    with 0
                   replace cta_cte->HABER   with xpagos
                   replace cta_cte->CODOP   with mae_Cred->codop
                   replace cta_cte->NROCRED with mae_cred->nrocred
                   replace cta_cte->CUOTA   with I
                   replace cta_cte->FECALT  with mydate() //xfecha
                   replace cta_cte->FECMOV  with mydate() //xfecha
                   replace cta_cte->CODINT  with 2
                   replace cta_cte->RECIBO  with xRecibo
                   replace cta_cte->RECIBO2 with xRecibo2
                   replace cta_cte->FECHA2  with xFecha2
                   cta_cte->(ndbunlock())
                   aDR:= cta_cte->(getafield2())
                   imp_dol->(putafield2(aDR,1))
                endif
                if subpag == len(aCuotas[subind,5])
                   if MontoCVS>0
                      //cargo el CVS
                      cta_cte->(ndbAppend())
                      replace cta_cte->CODIGO  with mae_cred->codsolic
                      replace cta_cte->DEBE    with MontoCVS
                      replace cta_cte->HABER   with 0
                      replace cta_cte->CODOP   with mae_Cred->codop
                      replace cta_cte->NROCRED with mae_cred->nrocred
                      replace cta_cte->CUOTA   with I
                      replace cta_cte->FECALT  with mydate() //xfecha
                      replace cta_cte->FECMOV  with mydate() //xfecha
                      replace cta_cte->CODINT  with 5
                      replace cta_cte->RECIBO  with xRecibo
                      replace cta_cte->RECIBO2 with xRecibo2
                      replace cta_cte->FECHA2  with xFecha2
                      replace cta_cte->USERID  with "CVS" //parche para decir que este monto es el recargo por CER
                      cta_cte->(ndbunlock())
                      aDR:= cta_cte->(getafield2())
                      imp_dol->(putafield2(aDR,1))
                      gastoscr->(ndbAppend())
                      gastoscr->CODOP   := mae_cred->codop
                      gastoscr->NROCRED := mae_cred->nrocred
                      gastoscr->MONTO   := montoCVS
                      gastoscr->FECHA   := mydate() //xfecha
                      gastoscr->CODIGO  := 12
                      gastoscr->GXIJ    := .f.
                   endif
                endif
                ImputaPagos(xRecibo,.f.,I,mydate()) //xFecha)
            EndFor
            mae_cred->(nrlock())
            mae_cred->gastos:= 0
            mae_cred->cuotadeu:= mae_cred->cuotadeu-1
         EndIf
      EndFor
   endif
return


Procedure CambioTasa()
   if !n_Login()
      return
   endif
   if !Autorizado("EXTRASUP")
       Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
       return
   endif
   xxt:= cpparam->bcra
   xxtm:= cpparam->bcram
   nRecu(5,5,10,70)
   @ 6,6 Say "Tasa BCRA.:" get xxt  Picture "9999.9999"
   @ 7,6 Say "Tasa Mutuo:" get xxtm Picture "9999.9999"
   read
   if lastkey()<>27
      cpparam->(nrlock())
      cpparam->bcra:= xxt
      cpparam->bcram:= xxtm
      cpparam->(dbunlock())
      cpparam->(dbcommit())
   endif
return


Function Consulta(pCre,conCobro)
Local Scr:= SaveScreen(),Cod:= '   ',Cre:= 0,oldColor:= SetColor(nGetColor(6))
Local I,ADatos:= {},aStr:= {},aColor:= {},punitAux:= 0,tDias:= tPunit:= tSaldo:= tSaldoPPC:= carta:= saldCuot:= 0
Local aSeguro:= {},abonaseg:= 0,saldoseg:= 0,pnv:= .t.
Local tarje:= 0,dtarje:= 0,rechono:= phono:= thono:= 0,abona:= 0,descu:= 0,gasto:= 0,descuTarj:= gastotarj:=0,_numrec,xMarti:= ImpreJu:= " ",totalAux,gastoAux,descuAux,abonaAux,aAux,xCancela:= " ",xPuniJ:= 0
Local nDS3:= 0, xdescds3:= 0
local oldkey2,oldkey3,oldkey5,oldkey6,oldkey7,oldkey8,okaf8,oldkey9,oldkey10,oldkeyas,fin:= .f.,wTarje,xInteres,xSalGast,xIntCob,xNroLiq,xCartas
local capiant:= inteant:= 0,xmodo:= 0,smora:= .t.,pvez:= .t.,stmora:= 0,rtamorato:= {.f.}
Local xDInteres,xDIntCob,wDTarje
Local dCierreAnt
Local __Recibo
Local cobdni
Local GetList:= {}
local f
local gastosjudi:= 0
local gsuc:= ""
local amsg
local auxmsg:= {}
local mp
local descauto:= 0
Local aNaipes:= {}
Local aTeams:= {}
Local gascanant:= 0
Local autorizaxca:= .f.
local tienetarjeta:= .f.

ifnil(@concobro,.f.)
While .t.
   aTeams:= {}
   aNaipes:= {}
   concer:= .t.
   lsalida:= .f.
   __Recibo:= ""
   auddescu:= .f.
   xSalGast:= 0
   if fin
      exit
   else
      if pcre!=nil
         fin:= .t.
      endif
   endif
   xLetra:= "B"
   gascanant:= 0
   autorizaxca:= .f.
   tDias:= tPunit:= tSaldo:= tSaldoPPC:= 0
   tarje:= 0
   nDS3:= 0
   dtarje:= 0
   xDInteres:= 0
   xDIntCob:= 0
   xInteres:= 0
   xIntCob:= 0
   xInteresF:= 0
   xIntCobF:= 0
   xInteresP:= 0
   xIntCobP:= 0
   abona:= 0
   rechono:= 0
   phono:= 0
   thono:= 0
   descu:= 0
   descauto:= 0
   auddescu:= .f.
   gasto:= 0
   gastosjudi:= 0
   gastoTarj:= 0
   descuTarj:= 0
   xCartas:= 0
   carta:= 0
   aDatos:= {}
   aSeguro:= {}
   pnv:= .t.
   abonaseg:= 0
   saldoseg:= 0
   sumar:= 0
   sumarseg:= 0
   sinseguro:= .f.
   tienetarjeta:= .f.
   aStr:= {}
   aFP:= {}
   aColor:= {}
   SetPos(0,0)
Text
 ÚDNI:            ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ¿
 ³CODIGO:    CREDITO:                 DESCRIPCION:                           ³
 ÃÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ´
 ³SOLICITANTE:                                         TE:                   ³
 ³GARANTE....:                                         TE:                   ³
 ÃÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÂÄÄÂÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÂÄÄÄÄÂÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄ´
 ³Fecha Liquidación:               ³CT³ VENCIM.³ULT.PAGO³SEG.³PUNITO.³ SALDO ³
 ³Monto Cuota......:               ³  ³        ³        ³    ³       ³       ³
 ³Cuotas...........:               ³  ³        ³        ³    ³       ³       ³
 ³Cuotas adeudadas.:               ³  ³        ³        ³    ³       ³       ³
 ³1º Vencimiento...:               ³  ³        ³        ³    ³       ³       ³
 ³Mora.............:               ³  ³        ³        ³    ³       ³       ³
 ³Gastos...........:               ³  ³        ³        ³    ³       ³       ³
 ³Capital..........:               ³  ³        ³        ³    ³       ³       ³
 ³ ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ¿ ³  ³        ³        ³    ³       ³       ³
 ³ ³ IMPORTE ABONADO:            ³ ³  ³        ³        ³    ³       ³       ³
 ³ ³ GASTOS ..:        SEG:      ³ ³  ³        ³        ³    ³       ³       ³
 ³ ³ DESCUENTO......:            ³ ³  ³        ³        ³    ³       ³       ³
 ³ ³ TARJ.: $         USD        ³ ³  ³        ³        ³    ³       ³       ³
 ³ ³         CARTAS.:            ³ ³  ³        ³        ³    ³       ³       ³
 ³ ³       DESCUENTO:            ³ ³  ³        ³        ³    ³       ³       ³
 ÃÄÙ TOTAL GENERAL  :            ÀÄÁÄÄÁÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÅÄÄÄÄÅÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄ´
 ³                                                TOTAL ³    ³       ³       ³
 À                                                      ÀÄÄÄÄÁÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÙ
EndText
   if pCre==Nil
      xdni:= _UltDni
      @ 1,10 Get xDni  Valid {|| AyuCli(@xdni), verCredito(xDni,@Cre,@Cod), .t. } Picture "99999999"
      @ 2,10 Get Cod Picture "@!" Valid ayudaCred(@Cre,@Cod,1)
      @ 2,22 Get Cre Picture "9999999999" Valid ayudaCred(@Cre,@Cod,2)
      Read
      if LastKey()<>13
         exit
      endif
   else
      Cre:= Val(SubStr(pCre,4))
      Cod:= Left(pCre,3)
      if !mae_cred->(cmpreturn(pCre,,3,.f.))
         exit
      endif
      if concobro==.t.
         pCre:= nil
      endif
   endif


   impreju:= "S"
   Cod:= mae_cred->codop
   @ 2,10 Say Cod Picture "@!"
   @ 2,22 Say Cre Picture "9999999999"
   @ 2,51 Say Mae_oper->(cmpReturn(Cod,{|| descrip },1,.f.)) Picture "@!"
   if mae_cred->comercio>0
      @ 3,30 Say " COMERCIO: "+Comercio->(cmpReturn(mae_cred->comercio,{|| nombre },1,.f.))
   endif
   if ctrlpag->(dbseek(mae_cred->(codop+str(nrocred)),.f.))
      @ 3,02 Say "*PS*"
   endif
   if menscr->(dbseek(mae_cred->(codop+str(nrocred)),.f.))
      @ 3,06 Say "*MENS*"
   endif
   if statpag->(dbseek(mae_cred->(codop+str(nrocred)),.f.))
      do case
      case statpag->codint==1
         @ 3,7 Say "Pag. Entr."+dtoc(statpag->fecha)+" "+alltrim(statpag->obs)+" "+alltrim(n_whoami(statpag->userid))
      case statpag->codint==2
         @ 3,7 Say "Pag. Destr. "+dtoc(statpag->fecha)+" "+alltrim(statpag->obs)+" "+alltrim(n_whoami(statpag->userid))
      endcase
   endif   
   @ 4,15 Say Mae_Cli->(cmpreturn(Mae_cred->codsolic,{|| str(codigo)+' '+left(nombre,30)},1,.f.)) Picture "@!"
   @ 4,59 Say Mae_Cli->Telefono
   @ 5,15 Say Mae_Cli->(cmpreturn(Mae_cred->codgara ,{|| str(codigo)+' '+left(nombre,30)},1,.f.)) Picture "@!"
   @ 5,59 Say Mae_Cli->Telefono


   if pCre==Nil
      if mae_cred->codgara<>0 .and. mae_cred->codgara==xdni
         cobdni:= mae_cred->codgara
      else
         cobdni:= mae_cred->codsolic
      endif
   else
      cobdni:= mae_cred->codsolic
   endif

   xvariacion:= 0
   xtasaorig:= mae_cred->tasabcra //2.75
   xtasavar:= xtasaorig>0 //(mae_cred->codop=="AC " .and. mae_cred->nrocred>=3) .or. (mae_cred->codop=="NP " .and. mae_cred->nrocred==26)
   if xtasavar
      Error("Tasa Actual del BCRA:"+alltrim(str(cpparam->bcra,10,6)),;
            "Tasa Original del BCRA:"+alltrim(str(xtasaorig,10,6)))
      if cpparam->bcra > xtasaorig
         /*
         if mae_cred->codop=="NP "
            xtanual:= 5
         else
            xtanual:= 8.25
         endif
	 */
	 xtanual:= mae_cred->tasaanual
         if cpparam->bcra>xtasaorig
            xtanual+= cpparam->bcra
         else
            xtanual+= xtasaorig
         endif
         xtanual:= (xtanual*1.21)/12
         xcuotanue:= calsf(mae_cred->capital,mae_cred->cuotas,xtanual)
         xvariacion := xcuotanue - mae_cred->impcuota
      endif
   endif

   xcarmora:= .f.

   if mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))

      if pcre==nil
         xcarta := buscoCarta(mae_cred->codsolic,"GASTOS D","   ",0,mae_cred->codsolic,,.t.)
         if xcarta > 0
            Error("Carta de Gastos de Resumen Nº"+str(xcarta,8))
         endif
         verSolTarj(mae_cred->codsolic)
         VerCheques(mae_cred->codsolic)
         //VerMensajes(mae_cred->codsolic)
      endif

   endif
   if mae_cred->codgara<>0 .and. mae_cli->(cmpreturn(mae_cred->codgara,,1,.f.))

      if pcre==nil
         verSolTarj(mae_cred->codgara)
         VerCheques(mae_cred->codgara)
      endif

   endif
   
   
   xsegurook:= .f.
   //aca ver el tema del seguro... fijarse si el credito tiene seguro
   defunc->(dbsetorder(1))
   if defunc->(dbseek(mae_cred->codsolic,.f.))
      if defunc->codop==mae_cred->codop .and. defunc->nrocred==mae_cred->nrocred
         __saldo:= 0
         cta_cte->(dbSetOrder(1))
         if cta_cte->(dbSeek(defunc->(codop+str(nrocred,10)),.f.))
            while cta_cte->(!Eof() .and. codop==defunc->codop .and. nrocred==defunc->nrocred)
               __saldo += cta_cte->(debe-haber)
               cta_cte->(dbSkip())
            enddo
         endif
	 if round(__saldo,2)>0
            Error("El cliente tiene seguro de vida para este credito","Confeccionar recibo con descuento del total adeudado","Total Adeudado:"+str(__saldo,10,2))
	 endif    
	 xsegurook:= .t.
      else
         Error("El cliente ha fallecido pero no se cubre el seguro")	 
      endif
   endif
   

   aMsg:= {}
   mp:= 0
   AddMsg(@aMsg,pcre)
   //agregar ver acta
   verActaCred(2,@aMsg)
   //fin de ver acta
   if en_AJC(cod,cre)
      xmmm:= if(!Empty(Caj_cred->Cancela),"Canc. "+dtoc(caj_Cred->Cancela),"")
      xmmm+= if(!Empty(Caj_cred->Fec1)," Ex.J. "+dtoc(caj_Cred->Fec1),"")
      xmmm+= if(!Empty(Caj_cred->Fec3)," Inc. "+dtoc(caj_Cred->Fec3),"")
      xmmm+= if(!Empty(Caj_cred->Fec2)," Jud. "+dtoc(caj_Cred->Fec2),"")
      aAdd(aMsg,{"ATENCION CREDITO EN LEGALES",;
                 "ABOGADO:"+Abogado->(cmpReturn(caj_cred->abogado,{|| Nombre},1,.f.)),;
                  xmmm})
      //agregar los cambios de abogado
      cam_abo->(dbSetOrder(2))
      if cam_abo->(dbSeek(cod+str(cre,10),.f.))
         auxMSG:= {"CAMBIOS DE ABOGADO"}
         while cam_abo->(!eof() .and. codop==cod .and. nrocred==cre)
            aAdd(auxMSG,"ABOGADO:"+Abogado->(cmpReturn(cam_abo->abognue,{|| Nombre},1,.f.))+" "+dtoc(cam_abo->fecha))
            cam_abo->(dbSkip())
         enddo
         if len(auxMSG)>2
            aAdd(aMsg,aClone(auxmsg))
         endif
         auxMSG:= {}
      endif
      //agregar cobranza de honorarios
      if caj_cred->abogado>0 //rangos(caj_cred->abogado,20,40)
         saldoh:= getHono(cod,cre) //caj_cred->hono
         for ha:= 1 to len(saldoh)
            auxMsg:= {"HONORARIOS CARGADOS: "+str(saldoh[ha,1],3,0)}
            Cta_Hono->(dbSetOrder(2))
            Cta_Hono->(dbSeek(COD+STR(CRE,10),.f.))
            While Cta_Hono->(!Eof() .and. codop==cod .and. nrocred==cre)
               if Cta_Hono->Abogado==saldoh[ha,1]
                  aAdd(auxMsg,dtoc(Cta_Hono->fecha)+" "+tiphono->(cmpreturn(Cta_Hono->codint,{|| descrip},1,.f.))+" $"+AllTrim(Str(Cta_Hono->Monto)))
               endif
               Cta_Hono->(dbSkip())
            enddo
            Cta_Hono->(dbSetOrder(1))
            HonoCred->(dbSetOrder(1))
            HonoCred->(dbSeek(COD+STR(CRE,10),.f.))
            While HonoCred->(!Eof() .and. codop==cod .and. nrocred==cre)
               if HonoCred->Abogado==saldoh[ha,1]
                  aAdd(auxMsg,dtoc(honocred->fecpago)+" "+Str(honocred->reciboh)+" $"+Str(honocred->Monto,8,2)+" Desc. "+Str(honocred->Descu,6,2)+" Obs:"+AllTrim(honocred->obs))
               endif
               HonoCred->(dbSkip())
            enddo
            aAdd(auxMsg,"Saldo de Honorarios: "+str(saldoh[ha,5],10,2))
            aAdd(aMsg,aClone(auxmsg))
         endfor
      endif
      auxmsg:= {}
      @ 6,02 Say "EN LEGALES" color nGetColor(14)
      xbuscar:= space(19)+cod+str(cre,10)
      //veo si tiene tarjeta y si tiene saldo
      if tarjetas->(cmpReturn(Mae_cred->codsolic,,2,.f.))
         if en_ajt(tarjetas->titular)
            if empty(caj_tarj->cancela)
               if str(caj_tarj->abogado,1)$"045"
                  std:= 0
                  stp:= saldo_tarj(tarjetas->titular,0,0,0,0,0,,,,,0,.t.,0,0,@std)
                  if stp<>0 .or. std<>0
                     aAdd(aMsg,{"TARJETA DE CREDITO EN EX.JUD. CON SALDO $ "+alltrim(str(stp,10,2))+" U$S "+alltrim(str(std,10,2))})
                  else
                     aAdd(aMsg,{"TARJETA DE CREDITO EN EX.JUD."})
                  endif
               else
                  aAdd(aMsg,{"TARJETA DE CREDITO EN ABOGADO "+Abogado->(cmpReturn(caj_tarj->abogado,{|| Nombre},1,.f.))})
               endif
            else
               aAdd(aMsg,{"TARJETA DE CREDITO EN LEGALES CANCELADA EL "+dtoc(caj_tarj->cancela)})
            endif
         else
            std:= 0
            stp:= saldo_tarj(tarjetas->titular,0,0,0,0,0,,,,,0,,0,0,@std)
            if stp<>0 .or. std<>0
               aAdd(aMsg,{"TARJETA DE CREDITO CON SALDO $"+alltrim(str(stp,10,2))+" U$S"+alltrim(str(std,10,2))})
            else
               aAdd(aMsg,{"TARJETA DE CREDITO SIN SALDO"})
            endif
         endif
      endif
      //fin tarjeta
      //veo cuentas bancarias
      ctajud->(dbSetOrder(2))
      if ctajud->(dbSeek(cod+str(cre,10),.f.))
         auxMsg:= {"CTA.BANC.DEP.JUDICIALES:"}
         while ctajud->(!Eof() .and. codop==cod .and. nrocred==cre)
            aAdd(auxMsg,"CTA:"+alltrim(ctajud->ctabanc)+" Fec.Alta:"+dtoc(ctajud->fecha))
            ctajud->(dbSkip())
         enddo
         depjud->(dbSetOrder(1))
         if depjud->(dbSeek(cod+str(cre,10),.f.))
            while depjud->(!Eof() .and. codop==cod .and. nrocred==cre)
               aAdd(auxMsg,"SALDO AL:"+dtoc(depjud->fecha)+" "+alltrim(depjud->ctabanc)+" "+str(depjud->importe,10,2))
               xfecant:= depjud->fecha
               xfectop:= myDate()
               depjud->(dbSkip())
               xmostrar:= .f.
               if depjud->(!Eof() .and. codop==cod .and. nrocred==cre)
                  if depjud->fecha <> xfecant
                     //mostrar pagos entre fechas
                     xfectop:= depjud->fecha-1
                     xmostrar:= .t.
                  endif
               else
                  xmostrar:= .t.
               endif
               if xmostrar
                  xpagos:= 0
                  cta_cte->(dbSetOrder(1))
                  if cta_cte->(dbSeek(cod+str(cre,10),.f.))
                     while cta_cte->(!Eof() .and. codop==cod .and. nrocred==cre)
                        if cta_cte->codint==2
                           if cta_cte->fecalt >= xfecant .and. cta_cte->fecalt <= xfectop
                              //sumo los pagos
                              xpagos += cta_cte->(haber-debe)
                           endif
                        endif
                        cta_cte->(dbSkip())
                     enddo
                  endif
                  aAdd(auxMsg," *** PAGOS:"+str(xpagos,10,2))
               endif
            enddo
         endif
         aAdd(aMsg,aClone(auxmsg))
      endif
   endif
   //agregar gastos
   Gastoscr->(dbSetOrder(2))
   if Gastoscr->(dbSeek(cod+Str(Cre,10),.f.))
      auxmsg:= {"CONTROL DE GASTOS"}
      While Gastoscr->(!Eof() .and. codop==cod .and. nrocred==cre)
         aAdd(auxMsg,DTOC(Gastoscr->fecha)+" "+Str(gastoscr->monto,10,2)+" "+mot_gast->(cmpreturn(gastoscr->codigo,{|| descrip },1,.f.)))
         Gastoscr->(dbSkip())
      EndDo
      aAdd(aMsg,aClone(auxmsg))
   endif
   //fin agregar gastos
   vermsgcred(aMsg)
   //ConsRec(cod,cre,,.t.)
   if en_AJC(cod,cre)
      lstInformeAbo(xbuscar,Mae_cred->codsolic,0,.t.)
      Mae_oper->(cmpReturn(Cod,,1,.f.))
      //calcular el monto para cancelar
      if empty(caj_cred->cancela) .and. !rangos(caj_cred->abogado,20,40) .and. !str(caj_cred->abogado,1)$"0456" .and. !empty(caj_cred->fec2) .and. caj_cred->fec3<caj_cred->fec2
         nnPagos:= nnGastos:= nnDeudaIni:= 0
	 xda:= 0
	 xfda:= ctod("")
	 xuda:= ""
         xPuniJ:= JPunitorios(if(caj_cred->fec2>ctod('22/10/2008'),0.01,mae_oper->TasaJInt),@nnPagos,@nnGastos,@nnDeudaIni,,,@xda,@xfda,@xuda)
         if !empty(xfda) 
	    if xfda>=mydate()
	       _mc:= xda
  	       Error("Monto para cancelar: "+str(xda,10,2),"Autorizado por: "+n_whoami(xuda))
	    else
	       if nnDeudaIni+nnGastos+xPuniJ-nnPagos>xda
  	          _mc:= nnDeudaIni+nnGastos+xPuniJ-nnPagos
	       else
	          _mc:= xda
		  Error("Monto para cancelar: "+str(xda,10,2),"Autorizado por: "+n_whoami(xuda))
	       endif
	    endif   
	 else
	    _mc:= nnDeudaIni+nnGastos+xPuniJ-nnPagos
	 endif	    	 
	 if _mc<mae_cred->gastos
	    Error("Monto para cancelar inferior a los gastos sin cobrar","Gastos:"+str(mae_cred->gastos,10,2),"monto para cancelar:"+str(_mc,10,2))
	    _mc:= mae_cred->gastos
	 endif
         //Error("Credito en Abogado:"+Abogado->(cmpReturn(caj_cred->abogado,{|| Nombre},1,.f.)),"Monto para cancelar "+AllTrim(Str(_mc,10,2)))
         Error("Deuda Inicial: "+AllTrim(Str(nnDeudaIni,10,2)),;
               "Punitorios: "+AllTrim(Str(xPuniJ,10,2))+" Gastos: "+AllTrim(Str(nnGastos,10,2)),;
               "Pagos: "+AllTrim(Str(nnPagos,10,2))+" Monto Canc:: "+AllTrim(Str(_mc,10,2)))
      endif
   endif
   Mae_oper->(cmpReturn(Cod,,1,.f.))
   if mae_cred->propio$NOPROPIO
      f:= feciniact
   else
      f:= myDate()
   endif

   topeb:= 0
   do case
   case mae_oper->moneda==1
      if empty(mae_cred->cheque)
         topeb:= 0.50
      else
         IF AllTrim(mae_cred->cheque)<>"BONOS"
            topeb:= 0
         else
            topeb:= 1
         EndIf
      endif
   case mae_oper->moneda==2
      topeb:= 0
   case mae_oper->moneda==3
      topeb:= 1
   endcase
   //@ 1,60 Say "Bonos: %"+Str(topeb*100,3)
   @ 7,21 Say DToC(Mae_Cred->FecAlta)+' '+Str(Mae_Cred->HoraAlta)
   @ 8,21 Say Mae_Cred->ImpCuota Picture "9999999.99"
   @ 9,21 Say Mae_Cred->Cuotas   Picture "99"
   @10,21 Say Mae_Cred->CuotAdeu Picture "99"
   @11,21 Say Mae_Cred->FecVto
   @12,21 Say GetMora() Picture "999"
   @13,21 Say Mae_Cred->Gastos  Picture "9999999.99"
   @14,21 Say Mae_Cred->Capital Picture "9999999.99"
   capcuot:= mae_cred->capital/mae_cred->cuotas
   tinter:= 0
   tcapit:= 0
   tasadesc:= 4
   cuotasAdeuCtrl:= 0
   tanticipo:= 0
   aPagos:= {}
   aCuotas:= {}
   auxigastos:= 0
   CVS:= .f.
   CERVU:= .f.
   saldoAnti:= ConsRec(cod,cre,,.t.)
   if carhipo->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
      if empty(carhipo->fecinfo)
         CERVU:= .t.
      else
         if carhipo->VU=="S"
            CERVU:= .f.
            CVS:= .t.
         else
            CERVU:= .t.
         endif
      endif
      /*
      if CERVU .or. CVS
         //ConsRec(cod,cre,,.t.)
      endif
      */
      if en_AJC(cod,cre)
         if !(str(caj_cred->abogado,1)$"0456" .or. (caj_cred->abogado==30))
            CERVU:= .f.
            CVS:= .f.
         endif
      endif
   else
      if mae_oper->moneda==2
         if str(statusacta(),1)$"023" //sin acta o con acta firmada o cancelada
            CVS:= .f.
         else //acta sin firmar
            CVS:= .t.
            if en_AJC(cod,cre)
               if !(str(caj_cred->abogado,1)$"0456" .or. (caj_cred->abogado==30))
                  cvs:= .f.
               endif
            endif
         endif
      endif
   endif
   if mae_cred->cuotadeu==0
      cvs:= .f.
      cervu:= .f.
   endif
   xpagocon:= 0
   if CERVU .or. cvs .or. saldoanti>0
      xpagocon:= 1
       ///////////////////////////////////////
      if xpagocon==1
         MontoCER:= 0
         MontoCVS:= 0
         XCER:= 0
         xCVS:= 0
         if CERVU
            xCER:= GetCER(myDate())
            MontoCER:= mae_cred->impcuota*xCER
         else
            if CVS
               xCVS:= GetCVS(myDate())
               MontoCVS:= mae_cred->impcuota*xCVS
            endif
         endif
         xgastos:= mae_cred->gastos
         auxigastos:= mae_cred->gastos
      else
         xCVS:= 0
         xCER:= 0
         MontoCER:= 0
         MontoCVS:= 0
         xgastos:= 0
         auxigastos:= 0
      endif
      aPagos:= {}
      rec_dol->(dbSetOrder(2))
      rec_dol->(dbSeek(cod+str(cre,10),.f.))
      while rec_dol->(!Eof() .and. codop==cod .and. nrocred==cre)
         if rec_dol->(total-tomado)>0
            aAdd(aPagos,{rec_dol->(recno()),rec_dol->total,rec_dol->tomado,rec_dol->fecha,rec_dol->(total-tomado),{}})
            tanticipo+= rec_dol->(total-tomado)
         endif
         rec_dol->(dbSkip())
      enddo

      aCuotas:= {}
      ultcanc:= 0
      For I:= 1 to mae_cred->cuotas
          saldoCuot:= SaldoCuota(I)
          if round(saldocuot,2)>0
             aAdd(aCuotas,{I,saldoCuot+MontoCER+MontoCVS+xGastos,UltPago(I),vencimcuot(I),{},xGastos})
             xGastos:= 0
             subind:= len(aCuotas)
             lcancela:= .f.
             For p:= 1 to len(aPagos)
                sintomar:= round(aPagos[p,5],2)
                if sintomar>0
                   dp:= 0
                   xpuni:= 0
		   if mae_oper->diavenc2==0
                      auxvto:= aCuotas[subind,4]
		   else
                      auxvto:= fstday(aCuotas[subind,4])
		   endif
                   if auxvto==fstDay(myDate()) .or. mae_oper->diavenc2>=17
                      auxvto:= auxvto+mae_oper->diavenc2 // el dia 7 del mes en curso
                   endif
                   if aCuotas[subind,3]>aCuotas[subind,4]
                      auxvto:= aCuotas[subind,3]
                   endif
                   xfecha:= aPagos[p,4]
                   if auxvto<xfecha
                      dp:= xfecha-auxvto
                      xtasa:= mae_oper->TasaInt/30*dp
                      xpuni:= round((aCuotas[subind,2]-(aCuotas[subind,6]+montocer+montoCVS))*xtasa,2)
                   endif
                   aCuotas[subind,2]+= xpuni
                   aCuotas[subind,3]:= xfecha
                   if round(aCuotas[subind,2],2)>sintomar
                      tomar:= sintomar
                   else
                      tomar:= round(aCuotas[subind,2],2)
                   endif
                   aCuotas[subind,2]-= tomar
                   aAdd(aCuotas[subind,5],{p,xpuni,tomar,aCuotas[subind,6]})
                   aCuotas[subind,6]:= 0
                   aPagos[p,5]-= tomar
                endif
                if round(aCuotas[subind,2],2)<=0
                   //la cuota quedo cancelada
                   lcancela:= .t.
                   ultcanc:= I
                   exit
                endif
             EndFor
          else
             ultcanc:= I
          endif
      endFor
      ///////////////////////////////////////
   else
      xCER:= 0
      MontoCER:= 0
      xCVS:= 0
      MontoCVS:= 0
   endif
   For I:= 1 To Mae_Cred->Cuotas
       sinpunit:= .f.
       if Empty(mae_Cred->cancelado)
          if !en_AJC(cod,cre)
             punitAux:= Punitorios(I,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,mae_oper->TasaInt/30))
          else
             if !empty(caj_Cred->fec2) .and. caj_cred->fec3<caj_cred->fec2
	        //si esta en juicio o bien si de incobrable paso a juicio
                punitAux:= 0
                sinpunit:= .t.
             else
                punitAux:= Punitorios(I,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,mae_oper->TasaInt/30))
             endif
          endif
          saldoCuot:= SaldoCuota(I)
          dp:= DiasPunit(I)
          up:= UltPago(I)
       else
          punitAux:= 0
          saldoCuot:= 0
          dp:= 0
          up:= CUltPago(I)
       endif
       if (CERVU .or. CVS .or. tanticipo>0) .and. SaldoCuot>0
          auxsaldo:= SaldoCuot
          subind:= aScan(aCuotas,{|x| x[1]==I})
          SaldoCuot:= round(aCuotas[subind,2],2)
          xpuni:= 0
          xpagos:= 0
          xgastos:= 0
          For subpag:= 1 to len(aCuotas[subind,5])
              p:= aCuotas[subind,5,subpag,1]
              xpuni  += aCuotas[subind,5,subpag,2]
              xpagos += aCuotas[subind,5,subpag,3]
              xgastos+= aCuotas[subind,5,subpag,4]
              up:= aPagos[p,4]
          EndFor
          auxpunit:= xpuni
          dp:= 0
          if !sinpunit
             if VencimCuot(I)<myDate()
                if up>VencimCuot(I)
                   dp:= myDate()-up
                else
		   if mae_oper->diavenc2==0
                      dp:= myDate()-VencimCuot(I)
		   else
                      if fstday(VencimCuot(I))==fstDay(myDate()) .or. mae_oper->diavenc2>=17
                         dp:= myDate()-(fstday(VencimCuot(I))+mae_oper->diavenc2) // el dia 7 del mes en curso
                      else
                         dp:= myDate()-fstday(VencimCuot(I))
                      endif
		   endif
                endif
                xtasa:= mae_oper->TasaInt/30*dp
                xpuni+= max((SaldoCuot-(montocer+montocvs)),0)*xtasa
             endif
          else
             dp:= myDate()-max(VencimCuot(I),up)
          endif
          SaldoCuot-= auxpunit
          aAdd(aDatos,{I,VencimCuot(I),up,dp,Round(xpuni,2),0,0,Round(AuxSaldo*PunitAux,2),0,0})
          aDatos[i,9]:= Round(AuxSaldo+Round(aDatos[i,8],2),2)
          aDatos[i,6]:= Round(SaldoCuot+Round(aDatos[i,5],2),2)
          aDatos[i,7]:= auxpunit
          aAdd(aStr,Str(aDatos[i,1],2)+'³'+DtoC(aDatos[i,2])+'³'+DtoC(aDatos[i,3])+'³'+Str(saldoseguro(i),4,2)+'³'+Str(aDatos[i,5],7,2)+'³'+Str(aDatos[i,6],7,2))
       else
          xvar:= 0
          if xtasavar
             if round(saldocuot,2)==mae_cred->impcuota
                xvar:= xvariacion
             endif
          endif
	  xseg:= 0
	  if mae_cred->seguro>0 .and. i<mae_cred->cuotas .and. !en_AJC(cod,cre) 
             xseg:= saldoseguro(I)
	     if xseg>0
	        aAdd(aSeguro,{i,xseg,0})
		if i<=mae_cred->(cuotas-cuotadeu+1)
		   abonaseg+= xseg //el monto para pagar el seguro de la primer
		endif
  	        saldoseg+= xseg		
	     endif
	  endif
          aAdd(aDatos,{I,VencimCuot(I),up,dp,Round((SaldoCuot+xvar)*PunitAux,2),0,0,0,0,xvar})
          aDatos[i,6]:= Round((SaldoCuot+xvar)+Round(aDatos[i,5],2),2)
          if mae_cred->codop$"PPC*PPR*PP1*PP2*PP3*PP4" .and. myDate()<=aDatos[i,2] .and. round(aDatos[i,6],2)>0 .and. !en_AJC(cod,cre) 
	     auxidescu:= round((mae_cred->impcuota*(mae_oper->descpunt/100)),2)
	     if aDatos[i,6]<auxidescu
	        auxidescu:= aDatos[i,6]
	     endif
             aAdd(aStr,Str(aDatos[i,1],2)+'³'+DtoC(aDatos[i,2])+'³'+DtoC(aDatos[i,3])+'³'+Str(xseg,4,2)+'³'+Str(aDatos[i,5],7,2)+'³'+Str(aDatos[i,6]-auxidescu,7,2))
             tSaldoPPC+= aDatos[i,6]-auxidescu
          else
             aAdd(aStr,Str(aDatos[i,1],2)+'³'+DtoC(aDatos[i,2])+'³'+DtoC(aDatos[i,3])+'³'+Str(xseg,4,2)+'³'+Str(aDatos[i,5],7,2)+'³'+Str(aDatos[i,6],7,2))
             tSaldoPPC+= aDatos[i,6]
          endif
       endif
       if aDatos[i,2]>lstday(myDate())
          //aca control de descuento
          if i==1
             tasadesc:= 6
          endif
          if saldocuot>capcuot
            tcapit+= capcuot
            tinter+= saldocuot-capcuot
          else
            tcapit+= saldocuot
          endif
       endif
       if nIsColor()==1
          do case
          case !empty(aDatos[i,6]) .and. aDatos[i,2]<f
               //cuota vencida
               if i==PrimCuotAdeu()
                  // primer cuota impaga
                  aAdd(aColor,{'R/G+','R/W+'})
               else
                  aAdd(aColor,{'R/G','R/W'})
               endif
          case !empty(aDatos[i,6])
               //cuota impaga no vencida
               if i==PrimCuotAdeu()
                  // primer cuota impaga
                  aAdd(aColor,{'B/G+','B/W+'})
               else
                  aAdd(aColor,{'B/G','B/W'})
               endif
          otherwise
               //cuota paga
               aAdd(aColor,{'W/G+','W/W+'})
          endcase
       else
          do case
          case !empty(aDatos[i,6]) .and. aDatos[i,2]<f
               //cuota vencida
               if i==PrimCuotAdeu()
                  // primer cuota impaga
                  aAdd(aColor,{'B/G+','I'})
               else
                  aAdd(aColor,{'W/G+','I'})
               endif
          case !empty(aDatos[i,6])
               //cuota impaga no vencida
               if i==PrimCuotAdeu()
                  // primer cuota impaga
                  aAdd(aColor,{'B/G','I'})
               else
                  aAdd(aColor,{'W/G','I'})
               endif
          otherwise
               //cuota paga
               aAdd(aColor,{'W/G','I'})
          endcase
       endif
       if abs(round(aDatos[i,6],2))>=0.01
          cuotasAdeuCtrl++
       endif
       tDias += aDatos[i,4]
       tPunit+= aDatos[i,5]
       tSaldo+= aDatos[i,6]
   EndFor
   //calculo de descuento anticipado
   if tcapit>0
      auxiinter:= tcapit*(((tasadesc/30)*(myDate()-mae_cred->fecalta))/100)
      if auxiinter < 25
         auxiinter:= 25
      endif
      if tinter>auxiinter
         descanti:= tinter-auxiinter
      else
         descanti:= 0
      endif
      if en_AJC(cod,cre) .and. !str(caj_cred->abogado,1)$"045"
         descanti:= 0
      endif
      if descanti>0
         //@ 1,35 Say "Pago anticipado: "+AllTrim(Str(tsaldo-descanti,10,2))+" Desc."+AllTrim(Str(descanti,10,2))
      endif
   endif
   //fin calculo
   esunaca:= .f.
   dxca:= 0
   descuxca:= 0
   abonaxca:= 0
   @23,57 Say tDias  Picture "9999"
   @23,62 Say tPunit Picture "9999.99"
   if mae_cred->codop$"PPC^PPR^PP1^PP2^PP3^PP4" .and. !en_AJC(cod,cre)
      auxisaldo:= tSaldoPPC
      @22,70 Say tSaldoPPC Picture "9999.99"
      @23,70 Say tSaldo Picture "9999.99"
      _descuppc:= round(tsaldo-tsaldoPPC,2)
   else
      auxisaldo:= tSaldo
      @23,70 Say tSaldo Picture "9999.99"
      _descuppc:= 0
   endif
   empresas->(cmpreturn(mae_cred->emprecod,,1,.f.))
   if !en_ajc(cod,cre) .and. mae_cred->cuotadeu>2 .and. empresas->rubro<>2
         saldocap:= mae_cred->capital
         saldoint:= mae_cred->((impcuota*cuotas)-capital)
         ImpuPago->(cmpReturn(mae_Cred->codop+str(mae_Cred->nrocred),,1,.t.))
         ImpuPago->(ordSetFocus(1))
         while ImpuPago->(!eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nroCred)
            saldocap-= impupago->capital	 
            saldoint-= impupago->interes
            impupago->(dbskip())
         EndDo
         saldocap:= round(saldocap,2)
         saldoint:= round(saldoint,2)
         dxca:= 0
         //calculo de cancelacion anticipada automatico
         do case
         case mae_cred->cuotadeu==3
            dxca:= round((saldoint-_descuppc)*0.02,2)
         case mae_cred->cuotadeu>=3 .and. mae_cred->cuotadeu<=8
            dxca:= round((saldoint-_descuppc)*0.04,2)
         case mae_cred->cuotadeu>=9 .and. mae_cred->cuotadeu<=12
            dxca:= round((saldoint-_descuppc)*0.05,2)
         case mae_cred->cuotadeu>=13 
            dxca:= round((saldoint-_descuppc)*0.06,2)
         endcase
         if mae_cred->codop$"PPC^PPR^PP1^PP2^PP3^PP4" 
            abonaxca:= round(tSaldoPPC-dxca+mae_cred->gastos,2)
            descuxca:= round(tSaldo-(tSaldoPPC-dxca),2)
         else
            abonaxca:= round(tSaldo-dxca+mae_cred->gastos,2)
            descuxca:= round(dxca,2)
         endif
         auxi:= abonaxca+descuxca
         abonaxca:= round(abonaxca,0)
         descuxca:= round(auxi-abonaxca,2)         
	 if descauto->(dbseek(mae_cred->(codop+str(nrocred)),.f.,.t.))
	    if descauto->importe>0 .and. descauto->fecha>=mydate()
               abonaxca:= descauto->importe
               descuxca:= round(auxi-abonaxca,2)        
	       Error("Descuento autorizado por "+n_whoami(descauto->userid),"Cobrar $"+str(descauto->importe)+" para cancelar","valido hasta el "+dtoc(descauto->fecha))
	    endif
	 endif
         @15,04 Say "C.Ant.:"+str(abonaxca,7,2)+" Desc:"+str(descuxca,7,2)
   endif    
   if cuotasAdeuCtrl!=mae_Cred->CuotAdeu
      Error("ERROR EN CANTIDAD DE CUOTAS ADEUDADAS",;
            "SE RECOMIENDA REORGANIZAR INDICES")
      if Confirm("SELECCIONE: ",{"ARREGLAR","CONTINUAR"})==1
         mae_cred->(nrLock())
         replace mae_cred->cuotAdeu with cuotasAdeuCtrl
         mae_cred->(ndbunlock())
         mae_cred->(dbCommit())
      endif
      Loop
   endif
   //ParaRenov()
   @ 23,02 Say "<Enter> Continuar  <Esc> Cancelar"
   auxr:= {}
   sumar:= 0
   sinseguro:= .f.
   sumarseg:= 0
   aKey:= {{43,{|r| lsumar:= aScan(auxr,r)==0, if(lsumar,aAdd(auxr,r),nil), if(lsumar,sumarseg+= val(substr(aStr[r],22,4)),nil), if(lsumar,sumar+=val(substr(aStr[r],35,7)),nil), if(lsumar,aStr[r]:= stuff(aStr[r],3,1,"*"),nil), auxseg:= if(sumar>=auxisaldo,0,sumarseg), say("Abonar: "+str(sumar+auxseg+mae_cred->gastos,10,2),1,59),1}},;
           {45,{|r| restarpos:= aScan(auxr,r), lrestar:= restarpos>0, if(lrestar,auxr[restarpos]:= 0,nil), if(lrestar,sumarseg-= val(substr(aStr[r],22,4)),nil), if(lrestar,sumar-=val(substr(aStr[r],35,7)),nil),if(lRestar,aStr[r]:= stuff(aStr[r],3,1,"³"),nil), auxseg:= if(sumar>=auxisaldo,0,sumarseg),say("Abonar: "+str(sumar+auxseg+mae_cred->gastos,10,2),1,59),-1}}}
   nChoice(8,36,21,76,aStr,aColor,PrimCuotAdeu(),,,,,,aKey)
   @ 23,02 Clear to 23,49
   if lastkey()==27
      loop
   endif

   if en_AJC(cod,cre)
      @ 6,02 Say "EN LEGALES (F3->MAS DATOS)" color nGetColor(14)
   endif
   if empty(Round(tSaldo,2)) .and. if(en_ajc(cod,cre),!Empty(caj_Cred->cancela),.t.)
      if !en_ajc(cod,cre) .and. str(statusacta(),1)$"12"
         @ 23,02 Say "*** FALTA CANCELAR ACTA ***  <F5> Cta.Cte Crédito.  "
      else
         @ 23,02 Say "*** CREDITO CANCELADO ***    <F5> Cta.Cte Crédito.  "
      endif
      @ 24,02 Say "<F6> Ver Tarjeta Credito            <F8> Cobrador.  "
      SK(@oldkey3,@oldkey5,@oldkey6,@oldkey8,@okaf8,@oldkeyas,cod,cre,cobdni,@oldkey10,.f.,@oldkey2,@oldkey7)
      nInkey(0)
      RSK(oldkey3,oldkey5,oldkey6,oldkey8,okaf8,oldkeyas,oldkey10,oldkey2,oldkey7)
      loop
   endif
   if pcre!=nil .or. mae_cred->Propio$NOPROPIO
      @ 23,02 Say "<F5> Ver Cta.Cte Crédito  <F8> Cobrador"
      @ 24,02 Say "<F6> Ver Tarjeta Crédito  <F9> Morator. <F10> Monto Cancelacion <F2> Pase"
      SK(@oldkey3,@oldkey5,@oldkey6,@oldkey8,@okaf8,@oldkeyas,cod,cre,cobdni,@oldkey10,.t.,@oldkey2,@oldkey7)
      nInkey(0)
      RSK(oldkey3,oldkey5,oldkey6,oldkey8,okaf8,oldkeyas,oldkey10,oldkey2,oldkey7)
      loop
   endif
   while .t.
      xpierdeppc:= .f.
      xtaraldia:= .t.
      xmintardia:= 0
      abona:= round(aDatos[nPrimCuotAdeu(),6],2)
      xSalGast:= 0
      xPSaldoTarj:= 0
      xDSaldoTarj:= 0
      pagoanti:= 0
      if tarjetas->(cmpReturn(Mae_cred->codsolic,,2,.f.)) 
         if en_ajt(tarjetas->titular,,tarjetas->ntarj) 
	    if empty(caj_tarj->cancela)
               xpierdeppc:= .t.      
	    endif   
         endif	    
      endif
      if !en_ajc(cod,cre) .and. tarjetas->(cmpReturn(Mae_cred->codsolic,,2,.f.)) .and. !en_ajt(tarjetas->titular,,tarjetas->ntarj)
         GetCAnt() //cambiado 08/08/06
         dCierreAnt:= cierres->fecCierre
         xdescds3:= 0
         xsdia:= 0
         xdsdia:= 0
	 tienetarjeta:= .t.
         tarje:= saldo_tarj(Mae_cred->codsolic,@xInteres,@xIntCob,@xNroLiq,@wtarje,@xCartas,,,,,@xSalGast,,@xDInteres,@xDIntCob,@DTarje,,,,@xsdia,@xdsdia,@xInteresF,@xIntCobF,@xInteresP,@xIntCobP)
         if xsdia<0
            pagoanti:= -xsdia
         endif
         cta_tarj->(dbSetOrder(1))
         cta_tarj->(dbSeek(str(tarjetas->titular),.f.))
         while cta_tarj->(!Eof() .and. titular==tarjetas->titular)
            if cta_tarj->moneda=="D"
               xDSaldoTarj+= cta_tarj->(debe-haber)
            else
               xPSaldoTarj+= cta_tarj->(debe-haber)
            endif
            if Cta_Tarj->CodInt==12 // descuentos
               if Cta_tarj->fecmov>=dCierreAnt+1 .and. Cta_tarj->fecmov<=myDate()
                  if alltrim(cta_tarj->userid)=="DS3"
                     xdescds3+= Round(Cta_tarj->(Haber-Debe),2)
                  endif
               endif
            endif
            cta_tarj->(dbSkip())
         endDo
         liquida->(ordSetFocus(2))
         liquida->(dbSeek(str(tarjetas->titular+1,8),.t.))
         liquida->(dbSkip(-1))
         liquida->(ordSetFocus(1))
	 //ppcaca1
         if liquida->Titular==tarjetas->titular .and. liquida->feccierre<myDate()
	    //solo comparo saldos positivos.- antes del 18/3/2009 el saldo era el 50% rodrigo
            if max(tarje,0) > round(max(0,liquida->(sald_act)/2),2)  //solo comparo saldos positivos
               xtaraldia:= .f.
            endif
            if max(dtarje,0) > round(max(0,liquida->(dsald_act)/2),2)  //solo comparo saldos positivos
               xtaraldia:= .f.
            endif
            if xtaraldia
               xmintardia:= 0
            else
               xmintardia:= round(max(0,liquida->(sald_act+dsald_act)/2),2) - max(tarje+dtarje,0)
            endif
	    /////////////////////
	    //solo comparo saldos positivos
            if max(tarje,0) > round(max(0,liquida->(sald_act*((pagomin-5)/100))),2)  
               xtaraldia:= .f.
            endif
            if max(dtarje,0) > round(max(0,liquida->(dsald_act*((pagomin-5)/100))),2)  
               xtaraldia:= .f.
            endif
            if xtaraldia
               xmintardia:= 0
            else
               xmintardia:= round(max(0,liquida->((sald_act+dsald_act)*((pagomin-5)/100))),2) - max(tarje+dtarje,0)
            endif
            if liquida->compds3>0 .and. myDate()<=liquida->fecvenc .and. xdescds3==0
               nDS3:= liquida->compds3
               tarje-= nDS3
            endif
         endif
      else
         tarje:= 0
         dtarje:= 0
         wtarje:= .f.
      endif
      auddescu:= .f.
      descu:= 0
      descauto:= 0
      gasto:= Mae_Cred->Gastos-auxigastos
      gastotarj:= xSalGast
      descuTarj:= nDS3
      tarje-= round(gastotarj,2)
      //
      rtamorato:= EnMoratoria(cod,cre,nil)
      if en_AJC(cod,cre)
         if rangos(caj_cred->abogado,20,40) .and. empty(caj_cred->cobrojud)
            rtamorato[1]:= .f.
         endif
      endif
      //
      if !rtamorato[1]
         smora:= .f.
         pagosmor:= 0
         morator->(cmpReturn(cod+Str(cre,10)+dtos(myDate()),,1,.t.))
         if morator->(codop+str(nroCred)==cod+Str(cre,10))
            smora:= .t.
            pagosmor:= 0
            morapag->(cmpReturn(cod+Str(cre,10),,1,.t.))
            while morapag->(!Eof() .and. codop==cod .and. nrocred==cre)
               if Rangos(morapag->FecPago,morator->fecha,morator->fecven)
                  pagosmor+= morapag->monto
               endif
               morapag->(dbSkip())
            enddo
            stmora:= morator->montoCR-pagosmor
            abona:= morator->montoCR-pagosmor
            descu:= tSaldo-abona
            gasto:= 0
            descuTarj:= 0
            tarje:= 0
            dtarje:= 0
            gastotarj:= 0
         endif
      else
         smora:= .t.
         pagosmor:= rtamorato[5]
         abona   := rtamorato[11]
         stmora  := rtamorato[3]
         phono   := rtamorato[17]
         thono   := rtamorato[15]
         descu   := 0
         gasto   := 0
         if abs(abona-stmora)<0.001
            if tSaldo>stmora
               descu:= tSaldo-stmora
            else
               gasto:= stmora-tSaldo
               abona-= gasto
            endif
         else
            if tSaldo<Abona //agregado para que se carguen gastos
               gasto:= Abona-tSaldo
               Abona-= gasto
            endif
         endif
         descuTarj:= 0
         tarje:= 0
         dtarje:= 0
         gastotarj:= 0
      endif
      if smora
         BEEP_ERROR()
         BEEP_ERROR()
         BEEP_ERROR()
         BEEP_ERROR()
         if rtamorato[1]
            if !rangos(caj_cred->abogado,20,40)
               if alltrim(moracred->userid_a)<>"INCOB"
                  if rtamorato[7]=="A"
                     cPlanMora()
                  endif
                  volver:= .f.
                  ok4:= SetKey(K_F4,{|| volver:= .t.,pasePlanMora("C",tsaldo)})
                  Error("CREDITO EN MORATORIA","F4 - Cambio Plan","PLAN ACT.:"+rtamorato[7]+if(rtamorato[7]=="A"," VENC:"+dtoc(rtamorato[9]),""))
                  SetKey(K_F4,ok4)
                  if volver
                     Loop
                  endif
               else
                  Error("CREDITO EN MORATORIA INCOBRABLES","VENC:"+dtoc(rtamorato[9]))
               endif
            endif
            if rtamorato[7]=="C"
               cPlanMora()
            endif
         else
            Error("CREDITO EN MORATORIA")
         endif
      else
         if rtamorato[21]=="A" .and. rangos(rtamorato[9],mydate()-5,mydate()-1)
            error("Tiene moratoria q vencio el: "+dtoc(rtamorato[9]))
	 endif
      endif
      @ 23,02 Say "<F5> Ver Cta.Cte Crédito  <F8> Cobrador"
      @ 24,02 Say "<F6> Ver Tarjeta Crédito  <F9> Morator. <F10> Monto Cancelacion <F2> Pase"
      SK(@oldkey3,@oldkey5,@oldkey6,@oldkey8,@okaf8,@oldkeyas,cod,cre,cobdni,oldkey10,.t.,@oldkey2,@oldkey7)
      oldkey4:= SetKey(K_F4)
      oldkey9:= SetKey(K_F9)
      SetKey(K_F4,{|| xx:= SetKey(K_F4,oldkey4),verCam(),SetKey(K_F4,xx)})
      SetKey(K_CTRL_F4,{|| CartaAboInt(,cod,cre,23,myDate())})
      regmora:= 0
      emiteanti:= .f.
      if rangos(caj_cred->abogado,20,40)
         if caj_cred->Abogado<>30
            if !empty(caj_cred->cobrojud)
               Error("Se le puede cobrar al cliente")
            else
               Error("No Se le puede cobrar al cliente","Atencion")
            endif
            //calcular el monto para cancelar
            nnPagos:= nnGastos:= nnDeudaIni:= 0
  	    xda:= 0
	    xfda:= ctod("")
	    xuda:= ""
            xPuniJ:= JPunitorios(if(caj_cred->fec2>ctod('22/10/2008'),0.01,mae_oper->TasaJInt),@nnPagos,@nnGastos,@nnDeudaIni,,,@xda,@xfda,@xuda)
            aah:= gethono(cod,cre) //caj_cred->hono
            auxihono:= 0
            for ah:= 1 to len(aah)
               if aah[ah,1]<>30
                  auxihono+= aah[ah,5]
               endif
            endfor

            if auxihono<=0
               auxihono:= 0
            endif
            if !Empty(caj_cred->GestJud)
               Error("Credito con Embargo Diligenciado") //,"Monto para cancelar "+AllTrim(Str(nnDeudaIni+nnGastos+xPuniJ-nnPagos,10,2)),"mas "+alltrim(str(auxihono,10,2))+" de honorarios")
            else
               Error("Credito sin Embargo Diligenciado") //,"Monto para cancelar "+AllTrim(Str(nnDeudaIni+nnGastos+xPuniJ-nnPagos,10,2)),"mas "+alltrim(str(auxihono,10,2))+" de honorarios")
            endif
         endif
         if !empty(caj_cred->fec2) .or. caj_cred->abogado==30
            moracred->(cmpReturn(cod+Str(cre,10)+dtos(myDate()),,1,.t.))
            if !(moracred->(codop+str(nrocred)==cod+Str(cre,10)) .and. moracred->fecven>=myDate())
               if caj_cred->abogado<>30
                  if !Empty(caj_cred->cobrojud)
                     MoraAboCr()
                     //ojo si no firmo plan no deberia poder continuar
                     moracred->(cmpReturn(cod+Str(cre,10)+dtos(myDate()),,1,.t.))
                     if !(moracred->(codop+str(nrocred)==cod+Str(cre,10)) .and. moracred->fecven>=myDate())
                        if !Autorizado("SUPER")
                           Error(n_WhoAmi(),"NO ESTA AUTORIZADO A","CONTINUAR SIN UN PLAN CARGADO")
                           loop
                        endif
                     endif
                  else
                     ACPlanMora(.f.)
                  endif
               endif
            endif
         endif
      else
         carmora->(dbSetOrder(1))
         if carmora->(dbSeek(mae_cred->(codop+str(nrocred)),.f.,.t.))
            if carmora->fecven>=myDate()
               SetKey(K_F9,{|| xx:= SetKey(K_F9,oldkey9),PlanMoraCr(carmora->importe),kesc(),SetKey(K_F9,xx)})
               xcarmora:= .t.
            else
               SetKey(K_F9,{|| xx:= SetKey(K_F9,oldkey9),moratoria(),kesc(),SetKey(K_F9,xx)})
            endif
         else
            SetKey(K_F9,{|| xx:= SetKey(K_F9,oldkey9),moratoria(),kesc(),SetKey(K_F9,xx)})
         endif
      endif
      SetKey(K_ALT_S,{|| xx:= SetKey(K_ALT_S,oldkeyAS),Print_Fact(cod,cre,),Print_Sol(cod,cre),AnexoDatosPers(cod,cre,.t.),if(mae_cred->codgara>0,AnexoDatosPers(cod,cre,.f.),nil),SetKey(K_ALT_S,xx)})
      if mae_oper->mutual .and. mae_cred->mutual!="N"
         descu:= mae_cred->(impcuota*(mae_oper->descmut/100))
         abona-= descu
         gasto:= 0
      endif
      benefaux:= 0
      beneficio:= 0
      benppc:= 0
      if mae_cred->codop$"PPC*PPR*PP1*PP2*PP3*PP4"
         if !(en_AJC(cod,cre) .or. xpierdeppc) //ppcaca2 y no esta en extrajudicial de tarjeta (sin cancelar) o si esta en activos
	                     //de tarjeta de credito la tarjeta tiene que tener el ultimo resumen pago 
			     //el 100%
            benppc:= round(mae_cred->impcuota*(mae_oper->descpunt/100),2)
            for i:= 1 to len(aDatos)
               if aDatos[I,6]>0 .and. myDate()>aDatos[I,2] //esta vencida
                  benppc:= 0
                  exit
               endif
            endfor
         endif
      else
         if left(mae_cred->codop,2)=="PP" //.and. xtaraldia
            beneficio:= mae_cred->impcuota //mae_cred->(capital*(mae_cred->porcpunt/100))
            for i:= 1 to len(aDatos)
               vtoaux:= VencimCuot(I)
               if vtocred->(cmpreturn(vtoaux,,1,.f.))
                  vtoaux:= vtocred->nuevto
               endif
               if vtoaux<aDatos[i,3] //esto es para controlar el premio puntualidad
                  beneficio:= 0
                  exit
               else
                  if val(str(aDatos[i,5],10,2)) > val(str(mae_cred->impcuota,10,2)) .or. aDatos[i,4] > 0 //esto es para controlar el premio puntualidad
                     beneficio:= 0
                     exit
                  endif
               endif
            endfor
            if beneficio > 0
               //ver tarjeta
               vtoaux:= VencimCuot(1)
               //busco en la tarjeta de credito si esta al dia
               //en todos los resumenes
               liquida->(dbSetOrder(2))
               liquida->(dbSeek(str(mae_cred->codsolic)+str(year(vtoaux),4)+str(month(vtoaux),2),.t.))
               while liquida->(!Eof() .and. titular==mae_cred->codsolic)
                  if liquida->(sald_act+dsald_act)>0 .and. liquida->FECVENC<myDate()
                     //veo que se haya pagado el 50% del resumen
                     //y antes del dia de vencimiento
                     xpt:= 0
                     cta_tarj->(dbSetOrder(1))
                     cta_tarj->(dbSeek(str(liquida->titular)+dtos(liquida->feccierre),.t.))
                     while cta_tarj->(!Eof() .and. titular==liquida->titular .and. fecmov<=liquida->fecvenc)
                        if cta_tarj->codint==2 .or. cta_tarj->codint==10 .or. cta_tarj->codint==13 .or. cta_tarj->codint==12
                           xpt+= cta_tarj->(haber-debe)
                        endif
                        cta_tarj->(dbSkip())
                     enddo
		     //ojo pagomin pago minimo resumen esto sigue la mitad del resumen
                     if round(liquida->(sald_act+dsald_act)/2,2) > round(xpt,2)
                        beneficio:= 0
                        Error("Pierde el beneficio ver Resumen de Tarjeta","vto:"+dtoc(liquida->fecvenc))
                        exit
                     endif
                  endif
                  liquida->(dbSkip())
               enddo
               liquida->(dbSetOrder(1))

            endif
         endif
      endif
      xPagDol:= 0
      pagodolar:= 0
      descudolar:= 0
      if !emiteanti
         if en_AJC(cod,cre)
            aah:= gethono(cod,cre) //,caj_cred->abogado)
            strha:= {}
            auxha:= {}
            auxihono:= 0
            abohono:= caj_cred->abogado
            if len(aah)>0
               for ah:= 1 to len(aah)
                  auxihono+= aah[ah,5]
                  aAdd(strha,Abogado->(cmpReturn(aah[ah,1],{|| Nombre},1,.f.,.t.))+" Reg."+str(aah[ah,2],8,2)+" Saldo: "+str(aah[ah,5],8,2))
                  aAdd(auxha,ah)
               endfor
               while .t.
                  ah:= confirm("Honorarios de:",strha,3,3,"M")
                  if ah==0
                     auxihono:= 0
                  else
                     auxihono:= aah[auxha[ah],5]
                     abohono:= aah[auxha[ah],1]
                     if auxihono<=0
                        loop
                     endif
                  endif
                  exit
               enddo
            endif
            if rangos(abohono,20,40) .and. auxihono>0 .and. empty(caj_cred->fec3)
               thono:= auxihono
               thono:= round(thono,2)
               phono:= 0 //thono
               deschono:= 0
               if phono>0
                  nRecu(5,5,10,70)
                  @ 6,6 Say "Abogado: "+Abogado->(cmpReturn(abohono,{|| Nombre},1,.f.,.t.))
                  @ 7,6 Say "Saldo Hono: "+str(thono,10,2)
                  @ 8,6 Say "Pago Hono.:" Get phono    Picture "9999999.99" valid phono>=0 .and. phono<=thono
                  @ 9,6 Say "Desc.Hono.:" Get deschono Picture "9999999.99" valid deschono>=0 .and. phono+deschono<=thono
                  read
                  xsale:= .f.
                  if lastkey()<>27
                     if deschono>0
                        if !n_Login()
                           return
                        endif
                        if !Autorizado("EXTRASUP")
                           Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
                           return
                        endif
                     endif
                     if phono>0
                        aFPH:= FormaPago(phono,0,.t.,.f.,.f.,caj_cred->abogado,,0,.f.)
                        if !empty(aFPH)
                           if confirm("Confirma datos",{"Si","No"})==1
                              //grabo el cobro de honorarios
                              //y emito el recibo corresp.
                              rechono:= ActRecurso(54)
                              honocred->(ndbAppend())
                              replace honocred->reciboh with rechono
                              replace honocred->codop   with cod
                              replace honocred->nrocred with cre
                              replace honocred->fecPago with myDate()
                              replace honocred->Monto   with phono
                              replace honocred->Descu   with deschono
                              replace honocred->abogado with abohono
                              replace honocred->pesos   with aFPH[3]
                              replace honocred->dolar   with aFPH[4]
                              replace honocred->bonos   with aFPH[5]
                              replace honocred->lecop   with aFPH[14]
                              replace honocred->numtira with prntira(aFPH,strzero(rechono,8),myDate(),"REC.HONO.")
                              prnHono(rechono,phono,thono,honocred->numtira,deschono,abohono)
                              xsale:= abs(round(thono-(phono+deschono),2))<=0.001
                           endif
                        endif
                     else
                        if deschono>0
                           if confirm("Confirma datos",{"Si","No"})==1
                              //grabo el descuento de honorarios
                              //y emito el recibo corresp.
                              honocred->(ndbAppend())
                              replace honocred->codop   with cod
                              replace honocred->nrocred with cre
                              replace honocred->fecPago with myDate()
                              replace honocred->Descu   with deschono
                              replace honocred->abogado with abohono
                              xsale:= abs(round(thono-(phono+deschono),2))<=0.001
                           endif
                        else
                           xsale:= .t.
                        endif
                     endif
                  endif
                  if !xsale
                     return
                  else
                     thono:= 0
                     phono:= 0
                     deschono:= 0
                  endif
               endif
            endif
            if caj_cred->pagosapr>0
               abona:= caj_cred->pagosapr
            endif
         endif
         auxipago:= 0
         auxabona:= abona
         if mae_cred->codop$"PPC*PPR*PP1*PP2*PP3*PP4"
            if round(abona,2)<round(benppc,2)
               benefaux:= abona
               abona:= 0
            else
               benefaux:= benppc
               abona-= benppc
            endif
         else
            benefaux:= beneficio
         endif
	       if sumar==0
	          //calcular en forma automatica el sumar de las cuotas vencidas
		  sumar:= 0 //mae_cred->gastos
		  for r:= 1 to len(aStr)
		      vto:= ctod(substr(aStr[r],4,8))
                      segcta:= val(substr(aStr[r],22,4))
		      saldocta:=val(substr(aStr[r],35,7))
		      if segcta>0 .and. vto<=lstday(mydate())
		         sumarseg+= segcta
		      endif
		      if saldocta>0 .and. vto<=lstday(mydate())
		         sumar+= saldocta
		      endif			 
		      if vto>lstday(mydate()) .and. vto<=lstday(lstday(mydate())+1)
		         if sumar==0 .and. sumarseg==0
 		            if segcta>0 
		               sumarseg+= segcta
		            endif
		            if saldocta>0 
		               sumar+= saldocta
		            endif			 
			 endif
		      endif
		  endfor
	       endif
               if sumar>=auxisaldo
                  sinseguro:= .t.
                  sumarseg:= 0
               endif	       
            auxabonar:= round(sumar+sumarseg+mae_cred->gastos,2)
	    auxabonartar:= 0
	    if tienetarjeta
  	       auxabonartar:= round(tarje,2)
	    endif
            srauxabonar:= round(auxabonar,2)
	    srauxabonartar:= round(auxabonartar,2)
	    redondeo:= round((auxabonar+auxabonartar)-int(auxabonar+auxabonartar),2)
	    if redondeo>0
	       redondeo:= 1-redondeo
  	       if auxabonartar>0
	          auxabonartar+= redondeo
	       else
	          auxabonar+= redondeo
	          if auxabonar>auxisaldo+mae_cred->gastos
		     if tienetarjeta .and. round(xPSaldoTarj,2)>=0.01
		        auxabonartar+= round(auxabonar-(auxisaldo+mae_cred->gastos),2)
		     endif
	             auxabonar:= auxisaldo+mae_cred->gastos
	          endif
	       endif
	       redondeo:= (auxabonar+auxabonartar)-(srauxabonar+srauxabonartar)
	    endif
	    @ 1,38 Say "|"+space(39)
	    @ 2,38 Say "|"+space(39)
	    @ 3,38 Say "|"+space(39)
            @ 1,40 Say space(12)+str(srauxabonar,8,2)+" Cred:" Get auxabonar Picture "9999999.99" valid {|| say(str(auxabonar+auxabonartar,10,2),3,67),auxabonar>0 .and. round(auxabonar,2)<=round(auxisaldo+mae_cred->gastos,2)}
	    if tienetarjeta 
	       auxpm:= round(liquida->(sald_act*pagomin/100),2)
	       if tarje>0
	          if round(tarje,2) > round(liquida->(sald_act*(100-pagomin)/100),2)
		     auxpm:= round(tarje,2) - round(liquida->(sald_act*(100-pagomin)/100),2)
		  else
		     auxpm:= 0
		  endif
	       else
	          auxpm:= 0
	       endif	       
	       if auxpm>0
	          minredo:= round((auxpm+auxabonar)-int(auxpm+auxabonar),2)
	          if minredo>0
	             minredo:= 1-minredo
		     minredo:= round(auxpm+minredo,2)
	          else
		     minredo:= round(auxpm,2)
  	          endif
	       else
	          minredo:= 0
	       endif
               @ 2,40 Say "SPM"+str(minredo,8,2)+" "+str(srauxabonartar,8,2)+" Tarj:" Get auxabonartar Picture "9999999.99" valid {|| say(str(auxabonar+auxabonartar,10,2),3,67), auxabonartar>=0}
            endif       		  
	    @ 3,40 Say "Redondeo "+str(redondeo*100,2)+" Cent.   Total: "+str(auxabonar+auxabonartar,10,2)
            read
            if lastkey()<>27
	       tarje:= auxabonartar
      	       if round(auxabonar,2)>=round(auxisaldo+mae_cred->gastos,2)
      	          sumarseg:= 0
	          sinseguro:= .t.
                  sumar:= round(round(auxabonar,2)-round(sumarseg+mae_cred->gastos,2),2)
	       else
	          //aca hay que repartir el auxabonar de la siguiente manera
		  //primero a los gastos del credito
		  //luego al monto del credito vencido primero seguro luego cuota
		  //luego a la primer cuota que vence en este mes 
	          sinseguro:= .f.
		  auxabonar-= min(mae_cred->gastos,auxabonar)
		  sumarseg:= 0
		  sumar:= 0
		  for r:= 1 to len(aStr)
                      segcta:= val(substr(aStr[r],22,4))
		      saldocta:=val(substr(aStr[r],35,7))
		      if segcta>0
		         sumarseg+= min(segcta,auxabonar)
			 auxabonar-= min(segcta,auxabonar)
		      endif
		      if saldocta>0
		         sumar+= min(saldocta,auxabonar)
			 auxabonar-= min(saldocta,auxabonar)
		      endif			 
		  endfor
	       endif
	    else
	       sumar:= 0
	       sumarseg:= 0
               sinseguro:= .f.
	    endif
	 if xsegurook
	    abona:= 0
	    abonaseg:= 0
	    descu:= tsaldo+gasto
            @ 16,22 Get abona Picture "9999999.99" when .f.
            @ 17,15 Get gasto Picture "9999.99" when .f.
            @ 18,22 Get descu Picture "9999999.99" when .f.
	 else
	    if sinseguro
               abonaseg:= round(0,2)
	    else
  	       if round(sumarseg,2)>0
	          abonaseg:= round(sumarseg,2)
	       endif
	    endif
	    if round(sumar,2)>0
	       abona:= round(sumar,2)
	    endif
            @ 16,22 Get abona Picture "9999999.99" valid valiAbo(abona,gasto,smora,stmora)
            @ 17,15 Get gasto Picture "9999.99" when {|| gasto:= if(smora,if(abona==auxabona,gasto,0),gasto),.f.}
   	    @ 17,27 Get abonaseg Picture "999.99" when saldoseg>0 valid abonaseg>=0 .and. round(abonaseg,2)<=round(saldoseg,2)
            @ 18,22 Get descu Picture "9999999.99" when {|| beneficio:= benefaux,;
                                                         descu:=if(smora,;
                                                                  if(abona==stmora,descu,0),; //else
                                                                  if(CtrlPuntual(@abona,@descu,tsaldo,@beneficio,aDatos),descu,descu)),;
                                                         !smora};
                                                valid descu==0 .or. rangos(descu,0,round(tsaldo+gasto-abona,2))
         endif						
         if mae_oper->mutual .and. mae_cred->mutual!="N"
            tarje:= 0
            dtarje:= 0
            gastotarj:= 0
            descutarj:= 0
         else
            if dtarje>0
               Error("Hay Saldo en dolares de tarjeta",str(dTarje,10,2))
            endif
            //calcular si hay descuento por plan j

            auxipago:= tarje+gastotarj
            dtarje:= 0
            @ 19,14 Get tarje Picture "9999.99" when !en_ajc(cod,cre) .and. tarjetas->(cmpReturn(Mae_cred->codsolic,,2,.f.)) .and. !en_ajt(tarjetas->titular,,tarjetas->ntarj)  valid rangos(tarje,0)
            @ 20,22 Get gastotarj Picture "9999999.99" when .f.
            @ 21,22 Get descuTarj Picture "9999999.99" when tarje>0 Valid rangos(descuTarj,0,tarje+gastoTarj)
         endif
         Read
         concer:= .t.
         if lastkey()<>27
            //controlar el descuento por puntualidad
	    // desbloqueado el 18/3/2009 aca bloqueado por el mes de diciembre
            if round(tarje+gastotarj+descutarj,2) < round(xmintardia,2) .and. beneficio>0
               Error("El beneficio por puntualidad","Se pierde por falta de pago","en la tarjeta")
               descu:= 0
               beneficio:= 0
            endif
            //fin control
            lsalida:= .f.
            // ver si alcanza para la cuota o si tomo a cuenta
            if !emiteanti
               if (CERVU .or. CVS .or. tanticipo>0)
                  concer:= .t.
                  if xpagocon==1 .or. tanticipo>0
		     /*
                     if round(abona+descu,2) > round(aDatos[nPrimCuotAdeu(),6],2)
                        if !(smora .and. descu<>0)
                           Error("En cuentas en dolares hay que hacer un recibo","por cada cuota","Ingrese un importe menor")
                           Return
                        endif
                     endif
                     if round(abona+descu,2) < round(aDatos[nPrimCuotAdeu(),6],2)
                        if descu>0
                           Error("solo se puede descontar para cancelar cuota")
                           return
                        endif
                        //hacer recibo a cuenta
                        aFP:= FormaPago(0,abona,.f.,.f.,.f.,0,.f.,0,.f.,0.50,.t.)
                        if !empty(aFP) .and. confirm("Confirma Pago a Cuenta",{"Si","No"})==1
                           ReciboACta(cod,cre,0,,mae_cred->codsolic,abona,aFP,!en_AJC(cod,cre),smora)
                        endif
                        Return
                     endif
		     */
                  else
                     MontoCER:= 0
                     xCER:= 0
                     MontoCVS:= 0
                     xCVS:= 0
                     Gasto:= mae_cred->Gastos
                     For i:= 1 to len(aDatos)
                        aDatos[i,7]:= 0
                        aDatos[i,6]:= aDatos[i,9]
                        aDatos[i,5]:= aDatos[i,8]
                     endFor
                  endif
               endif
            endif
            if thono > 0
               if rtamorato[7]=="C"
                  auxihono:= phono
                  hscr:= saveScreen()
                  nrecu(5,5,9,40)
                  @ 6,6 Say "Abogado: "+Abogado->(cmpReturn(caj_cred->abogado,{|| Nombre},1,.f.,.t.))
                  @ 7,6 Say "Saldo de Honorarios: "+str(thono,10,2)
                  @ 8,6 Say " Pago de honorarios:" Get phono Picture "9999999.99" valid phono >= auxihono .and. phono<=thono
                  Read
                  restore Screen From hscr
               else
                  auxihono:= phono
                  hscr:= saveScreen()
                  nrecu(5,5,9,40)
                  @ 6,6 Say "Abogado: "+Abogado->(cmpReturn(caj_cred->abogado,{|| Nombre},1,.f.,.t.))
                  @ 7,6 Say "Saldo de Honorarios: "+str(thono,10,2)
                  @ 8,6 Say " Pago de honorarios:" Get phono Picture "9999999.99" valid phono >= 0 .and. phono<=thono
                  Read
                  restore Screen From hscr
               endif
            endif
         else
            //pulse esc en el read de los datos
            lsalida:= .t.
         endif
      else
         lsalida:= .f.
         smora:= .t.
         moracred->(dbGoto(regmora))
         if moracred->planact=="C"
            phono:= moracred->antihono
            thono:= moracred->hono
            abona:= moracred->anti
         else
            phono:= moracred->hono
            thono:= moracred->hono
            abona:= moracred->plan_a
         endif
         benefaux:= 0
         gasto:= 0
         descu := 0
         tarje:= 0
         dtarje:= 0
         gastotarj:= 0
         descutarj:= 0
         if round(abona,2)>round(tSaldo,2)
            gasto+= Round(abona-tSaldo,2)
            gastosjudi:= Round(abona-tSaldo,2)
            abona-= gastosjudi
         endif
         keyboard chr(13)
         inkey(0)
      endif
      RSK(oldkey3,oldkey5,oldkey6,oldkey8,okaf8,oldkeyas,oldkey10,oldkey2,oldkey7)
      SetKey(K_F4,oldKey4)
      SetKey(K_F9,oldKey9)
      @ 23,02 Clear to 24,49
      if !sMora .and. !(mae_oper->mutual .and. mae_cred->mutual!="N")
         //gasto:= Mae_Cred->Gastos
         if abona<0
            gasto:= gasto+abona
            abona:= 0
         endif
         gastotarj:= xSalGast
      endif
      @ 22,22 Say abona+gasto+tarje+dtarje+gastotarj+phono+abonaseg Picture "9999999.99" color "W+*"
      if LastKey()==27
         exit
      endif
      abog:= 0
      if en_ajc(cod,cre)
         abog:= caj_Cred->abogado
         if abog==0
            abog:= 4
         endif
      endif
      auditar:= .f.
      if !en_ajc(cod,cre)
         if mae_oper->mutual .and. mae_cred->mutual!="N"
            if pvez
               if !n_Login()
                  Return
               endif
               if !Autorizado("SUPER")
                  Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
                  Loop
               endif
            endif
            pvez:= .f.
            xmodo:= 3
         else
            xmodo:= 1
         endif
      else
         xmodo:= 1
      endif
      if en_ajc(cod,cre) .and. !str(caj_cred->abogado,1)$"045" //.and. empty(caj_cred->fec3)
         exit
      else
         if xsegurook
	    exit
	 else
         do case
         case round(abona-descu,2)>round(tSaldo,2)
              Error("ERROR EN CARGA DE DATOS",;
                    "USTED ESTA ABONANDO UN IMPORTE MAYOR QUE EL SALDO",;
                    "VERIFIQUE Y VUELVA A INTENTAR.")
              Loop
         case abs(round(abona+gasto,2))<0.001 //error cambiado el 9/9/03 (-descu)
              Error("ERROR EN CARGA DE DATOS",;
                    "NO SE PUEDE EMITIR RECIBOS CON IMPORTE CERO",;
                    "VERIFIQUE Y VUELVA A INTENTAR.")
              if !n_Login()
                 Loop
              endif
              if !Autorizado("SUPER")
                 Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
                 loop
              endif
              auddescu:= .t.
              exit
         case (round(descu,2)>round(abona+gasto,2) .and. !smora) .and. !(beneficio>0 .and. round(descu,2)<>round(beneficio,2) .and. descu>0)

              Error("ERROR EN CARGA DE DATOS",;
                    "USTED ESTA DESCONTANDO UN IMPORTE MAYOR QUE EL PAGO",;
                    "VERIFIQUE Y VUELVA A INTENTAR.")
              if !n_Login()
                 Loop
              endif
              if !Autorizado("SUPER")
                 Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
                 loop
              endif
              auddescu:= .t.
              exit
         otherwise
              exit
         endCase
	 endif
      endif
   endDo
   descauto:= 0
   if lastkey()!=27 .and. round((descu-descudolar)+descuTarj,2)<>0 .and. !smora
      if xsegurook
         xctrl1:= .f.
	 //si tiene seguro de vida no controlo el descuento
      else
       if descuxca>0 .and. round(descu,2)==round(descuxca,2) .and. abs((abonaxca+descuxca)-(abona+descu))<0.01 
         xctrl1:= .f.
       else
         if beneficio>0
            xctrl1:= round(descu,2)<>round(beneficio,2) .and. descu>0
            //si hay un beneficio y un descuento solo se controla si son distintos
         else
            xctrl1:= round((descu-descudolar),2)>0
            //si no hay un beneficio solo se controla si hay algun descuento
         endif
       endif   
      endif
      if nDS3>0
         xctrl2:= round(descutarj,2)<>round(nDS3,2) .and. descutarj>0
         //si hay un beneficio y un descuento solo se controla si son distintos
      else
         xctrl2:= round(descutarj,2)>0
         //si no hay un beneficio solo se controla si hay algun descuento
      endif
      if xctrl1 .or. xctrl2
         //aca ver lo de la clave
         if !(mae_oper->mutual .and. mae_cred->mutual!="N")
            //control del descuento
            if !n_Login()
               Return
            endif
            if descu>descuxca
               if !Autorizado("EXTRASUP")
                  Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
                  loop
               endif   
            else
               if !Autorizado({"SUPER","SUPLENTE"})
                  Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
                  loop
               endif
            endif
	    autorizaxca:= .f.
            if descu>descuxca .and. abs((abonaxca+descuxca)-(abona+descu))<0.01 
               if Autorizado("EXTRASUP")
	          if confirm("Autoriza Gasto Cancelacion:",{"No","Si"})==2
		     autorizaxca:= .t.
		  endif
	       endif	        
	    endif
            //descuento autorizado por x persona
            descauto:= descu+descutarj
         endif
      endif
   endif
   if lastkey()!=27 .and. en_ajc(cod,cre)
      sssaaa:= .f.
      save Screen to scraux
      _numrec:= 0
      __Recibo:= ""
      impreJu:= "S"
      xMarti:= " "
      if str(caj_cred->abogado,1)$"045"
         if round(abona-descu,2)>=round(tSaldo,2)
            xCancela:= "S"
         else
            xCancela:= "N"
         endif
      else
         xCancela:= " "
      endif
      xPuniJ:= 0
      if !emiteanti
         sssaaa:= .t.
         nRecu(10,10,14,40)
         @ 11,11 Say "Cancela:" Get xCancela Picture "!" valid xCancela$"SN"
         @ 12,11 Say "Imprime:" Get impreJu Picture "!" valid impreJu$"SN" when !(Rangos(caj_cred->abogado,20,40) .or. str(caj_cred->abogado,1)$"0456")
         @ 13,11 Say "Martillero:" Get xMarti Picture "!" valid xMarti$"SN"
         Read
      else
         if moracred->planact=="C"
            xCancela:= "N"
            impreju:= "S"
            xmarti:= "N"
         else
            xCancela:= "S"
            impreju:= "S"
            xmarti:= "N"
         endif
      endif
      Restore Screen From ScrAux
      GSUC:= __LSUC
      xmodo:=1
      if !emiteanti
         if xCancela=="S"
            if thono-phono>=0.01
               Error("No esta cancelado el honorario","No se puede cancelar la cuenta","Saldo de Honorarios: "+Str(thono-phono,10,2))
               Loop
            endif
            //ver si tiene cancelado el acta de dolares
            xcanceacta:= .f.
            if CtrlActaAbo()
               Error("Credito no tiene cancelada el acta de Dolares")
               if !smora
                  Loop
               else
                  if Confirm("Cancela igualmente:",{"Si","No"})==1
                     if !n_Login()
                        Loop
                     endif
                     if !Autorizado("EXTRASUP")
                        Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
                        Loop
                     endif
                     xcanceacta:= .t.
                  else
                     Loop
                  endif
               endif
            endif
            if !Empty(caj_Cred->fec2) .and. caj_cred->fec3<caj_cred->fec2
               //calcular el punitorio judicial
               nnPagos:= nnGastos:= nnDeudaIni:= 0
  	       xda:= 0
	       xfda:= ctod("")
	       xuda:= ""
               xPuniJ:= JPunitorios(if(caj_cred->fec2>ctod('22/10/2008'),0.01,mae_oper->TasaJInt),@nnPagos,@nnGastos,@nnDeudaIni,,,@xda,@xfda,@xuda)
               if !empty(xfda) 
	          if xfda>=mydate()
	             _mc:= xda
	          else
	             if nnDeudaIni+nnGastos+xPuniJ-nnPagos>xda
  	                _mc:= nnDeudaIni+nnGastos+xPuniJ-nnPagos
	             else
	                _mc:= xda
	             endif
	          endif   
	       else
	          _mc:= nnDeudaIni+nnGastos+xPuniJ-nnPagos
	       endif	    	 
               //controlar si el saldo + punitorios de judiciales <= pago
               //if Round(nnDeudaIni+nnGastos+xPuniJ,2)>Round(nnPagos+abona+Mae_cred->Gastos,2)
               if Round(_mc,2)>Round(abona+Mae_cred->Gastos,2)
                  Error("No se puede cancelar","Saldo+Gastos+Punitorios Judiciales-Pagos a Cuenta:"+Str(_mc,10,2),"Pago:"+Str(abona+Mae_cred->Gastos,10,2))
                  if Confirm("Cancela igualmente:",{"Si","No"})==1
                     if !n_Login()
                        Loop
                     endif
                     if !Autorizado("SUPER")
                        Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
                        Loop
                     endif
                  else
                     Loop
                  endif
               endif
               if round(abona,2)>round(tSaldo,2)
                  gasto+= Round(abona-tSaldo,2)
                  gastosjudi:= Round(abona-tSaldo,2)
                  abona-= gastosjudi
               else
                  //poner descuento
                  descu:= tsaldo-abona
                  auddescu:= .t.
		  descauto:= descu
                  nu:= n_UserId()		  
               endif
            else
               if round(abona,2)<round(tSaldo-descu,2)
                  if !n_Login()
                     Loop
                  endif
                  if smora
                     if !Autorizado("EXTRASUP")
                        Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
                        Loop
                     endif
                  else
                     if !Autorizado({"SUPER","SUPLENTE"})
                        Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
                        Loop
                     endif
                  endif
                  //poner descuento
                  descu:= tsaldo-abona
                  auddescu:= .t.
		  descauto:= descu
                  nu:= n_UserId()		  
               else
                  if round(abona,2)>round(tSaldo-descu,2)
                     //poner recargo
                     aDatos[nPrimCuotAdeu(),5]+= Round(abona-tSaldo,2)
                     aDatos[nPrimCuotAdeu(),6]+= Round(abona-tSaldo,2)
                  endif
               endif
            EndIf
         else
            if round(abona,2)>round(tSaldo,2)
               if !Empty(caj_Cred->fec2) .and. caj_cred->fec3<caj_cred->fec2
                  gasto+= Round(abona-tSaldo,2)
                  gastosjudi:= Round(abona-tSaldo,2)
                  abona-= gastosjudi
               else
                  aDatos[nPrimCuotAdeu(),5]+= Round(abona-tSaldo,2)
                  aDatos[nPrimCuotAdeu(),6]+= Round(abona-tSaldo,2)
               endif
            endif
         endif
      else
         if xCancela=="S"
            if round(abona,2)>round(tSaldo,2)
               if !Empty(caj_Cred->fec2) .and. caj_cred->fec3<caj_cred->fec2
                  gasto+= Round(abona-tSaldo,2)
                  gastosjudi:= Round(abona-tSaldo,2)
                  abona-= gastosjudi
               else
                  aDatos[nPrimCuotAdeu(),5]+= Round(abona-tSaldo,2) //aca
                  aDatos[nPrimCuotAdeu(),6]+= Round(abona-tSaldo,2)
               endif
            else
               //poner descuento
               descu:= tsaldo-abona
  	       descauto:= descu
               nu:= n_UserId()		  
            endif
         endif
      endif
      if impreju!='S'
         //controlar la cantidad de creditos o tarjetas que entran en el recibo
         //si es de abogado
         impupago->(dbSetOrder(2))
         aaAux:= {}
         xkey := impupago->(Dtos(myDate())+'B'+__LSUC+'-'+AllTrim(Str(nroRecibo(caj_cred->abogado),10)))
         impupago->(dbSeek(xkey,.f.))
         While impupago->(!Eof() .and. dtos(fecha)+AllTrim(Recibo)==xkey)
            pos:= aScan(aaAux,{|x| x[1]+str(x[2],10) == impupago->(codop+Str(nroCred)) })
            if pos==0
               aAdd(aaAux,{impupago->codop,impupago->nrocred})
            endif
            impupago->(dbSkip())
         endDo
         impupago->(dbSetOrder(1))
         if len(aaAux)>40
            impreju:= 'S'
         endif
      endif
      //y controlar que todos sean creditos y esten el mismo abogado y no sean
      //extrajudi.
   endif
   
   if !lsalida .and. !en_ajc(cod,cre) .and. mae_cred->cuotadeu>2 .and. descu>0
   
      //no estar en legales y deber mas de dos cuotas impagas
      //tiene que haber algun descuento
      //verificar si es una cancelacion
      
      //Error("Abona:"+str(abona,10,2),"Descuento"+str(descu,10,2),"Saldo:"+str(tSaldo,10,2)+" Gasto:"+str(gasto,10,2))
      
      //lo abonado mas el descuento tiene que ser igual al saldo mas el gasto
      if abs(abona+descu-(tsaldo+gasto))<=0.001
      
         if autorizaxca //ojo hasta el 15/01/2007 era descu == descuxca
            //el descuento tiene que ser mayor o igual al descuento maximo autorizado para el operador...
      
            saldocap:= mae_cred->capital
            saldoint:= mae_cred->((impcuota*cuotas)-capital)
            ImpuPago->(cmpReturn(mae_Cred->codop+str(mae_Cred->nrocred),,1,.t.))
            ImpuPago->(ordSetFocus(1))
            while ImpuPago->(!eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nroCred)
               saldocap-= impupago->capital	 
               saldoint-= impupago->interes
               impupago->(dbskip())
            EndDo
            saldocap:= round(saldocap,2)
            saldoint:= round(saldoint,2)
            gascanant:= round(abona-(saldocap+(saldoint*0.30)),2) //se paga por b2 el capital + el 30% del interes
            abona-= gascanant
            descu+= gascanant
            Error("Cancelacion de credito:"+str(abona,10,2),;
                  "Gasto Canc:"+str(gascanant,10,2),;
                  "Abona:"+str(abona+gascanant,10,2))
                  
         endif         
      endif
   endif
   

   if !lsalida
      xrecendolar:= .t.

      if !emiteanti

         mae_oper->(cmpReturn(cod,,1,.f.))
         xdolar:= 0
         xpesos:= 0
         xbonos:= 0
         do case
         case mae_oper->moneda==1
            xpesos:= abona+gasto
         case mae_oper->moneda==2
            xdolar:= abona+gasto
         case mae_oper->moneda==3
            xbonos:= abona+gasto
         otherwise
            xpesos:= abona+gasto
         endcase
         if phono>0.001
            aFPH:= FormaPago(phono,0,.t.,.f.,.f.,caj_cred->abogado,,0,.f.)
            if LastKey()==27 .or. Empty(aFPH)
               loop
            endif
         endif
         if en_ajc(cod,cre)
            xtopebonos:= nil
            if rangos(caj_cred->abogado,20,40)
               if caj_cred->Abogado<>30
                  if empty(caj_cred->cobrojud)
                     xtopebonos:= 1
                  endif
               endif
            endif
            if xtopebonos==nil
               aFP:= FormaPago(xpesos+abonaseg+tarje+gastotarj+dtarje,xdolar,.t.,xCancela=="S",.f.,caj_cred->abogado,,xBonos,smora,if(smora .or. xcarmora .or. !empty(caj_cred->fec3),nil,nil),concer,if(str(statusacta(),1)$"23",0.5,nil),cod$"^HD ^H1 ")
            else
               aFP:= FormaPago(xpesos+abonaseg+tarje+gastotarj+dtarje,xdolar,.t.,xCancela=="S",.f.,caj_cred->abogado,,xBonos,smora,xtopebonos,concer,xtopebonos,cod$"^HD ^H1 ^")
            endif
         else
            //ver si cancela
            xPSaldoTarj+= ((xInteres-xIntCob)+(xInteresF-xIntCobF)+(xInteresP-xIntCobP))-(tarje+gastotarj+descutarj)
            xDSaldoTarj+= (xDInteres-xDIntCob)-(Dtarje)
            if tarje<>0
               //entonces estoy pagando una tarjeta hay que ver el tope
               acf:= {}
               topetarj:= topebonos(mae_cred->codsolic,@acf)
               ////////
               if auxipago<tarje+gastotarj
                  //por el exedente ver la proporcion de bonos en el futuro
                  pbonos:= 0
                  ppesos:= 0
                  if auxipago>0
                     pbonos:= auxipago*topetarj
                     ppesos:= auxipago-pbonos
                  endif
                  auxipago:= tarje+gastotarj-auxipago+pagoanti
                  for xq:= 1 to len(acf)
                     apb:= acf[xq,2]/(acf[xq,2]+acf[xq,3])
                     if auxipago<acf[xq,2]+acf[xq,3]
                        pbonos+= auxipago*(apb)
                        ppesos+= auxipago-(auxipago*(apb))
                        auxipago:= 0
                        exit
                     else
                        pbonos+= acf[xq,2]
                        ppesos+= acf[xq,3]
                        auxipago-= acf[xq,2]+acf[xq,3]
                     endif
                  endfor
                  if auxipago>0
                     pbonos+= auxipago/2
                     ppesos+= auxipago/2
                  endif
                  topetarj:= (pbonos/(ppesos+pbonos))
               endif
               ////////
               //entonces en bonos es
               teb:= (xpesos*topeb)+((tarje+gastotarj)*topetarj)
               /*
               xpesos+tarje+gastotarj==100
               1 == 100 / xpesos+tarje+gastotarj
               teb == 100 * teb / (xpesos+tarje+gastotarj)
               */
               topeb:= (100 * teb / (xpesos+tarje+gastotarj))/100
            endif
            if abs((abona+descu)-(tSaldo+gasto))<=0.01 .and. xPSaldoTarj<=0 .and. xDSaldoTarj<=0
               aFP:= FormaPago(xpesos+tarje+gastotarj+dtarje+abonaseg,xdolar,.f.,.t.,.f.,0,,xbonos,,topeb,concer,if(str(statusacta(),1)$"23",0.5,nil),cod$"^HD ^H1 ^")
            else
               aFP:= FormaPago(xpesos+tarje+gastotarj+dtarje+abonaseg,xdolar,.f.,.f.,.f.,0,,xbonos,,topeb,concer,if(str(statusacta(),1)$"23",0.5,nil),cod$"^HD ^H1 ^")
            endif
         endif
         if LastKey()==27 .or. Empty(aFP)
            loop
         endif
      else
         mae_oper->(cmpReturn(cod,,1,.f.))
         xdolar:= 0
         xpesos:= 0
         xbonos:= 0
         do case
         case mae_oper->moneda==1
            xpesos:= abona+gasto
         case mae_oper->moneda==2
            xdolar:= abona+gasto
         case mae_oper->moneda==3
            xbonos:= abona+gasto
         otherwise
            xpesos:= abona+gasto
         endcase
         //xpesos+= phono
         if phono>0.001
            aFPH:= FormaPago(phono,0,.t.,.f.,.t.,caj_cred->abogado,,0,.f.)
            if LastKey()==27 .or. Empty(aFPH)
               loop
            endif
         endif
         aFP:= FormaPago(xpesos+tarje+gastotarj+dtarje+abonaseg,xdolar,.t.,xcancela=="S",.t.,caj_cred->abogado,,xBonos,,,concer,if(str(statusacta(),1)$"23",0.5,nil),cod$"^HD ^H1 ^")
      endif
      aNaipes:= {}
      aTeams:= {}

      if lastkey()!=27 .and. (emiteanti .or. Confirm("SELECCIONE:",{"GRABAR","CANCELAR"},23)==1)
         if monopat->bolso>0
            xllevaBolso:= .f. //Confirm("Lleva Bolso de $1.50",{"No","Si"})==2
         else
            xllevaBolso:= .f.
         endif
         Start_TTS()
      // grabar e imprimir recibo
         if xCancela == "S"
            if !CtrlActaAbo() .or. xcanceacta //if !str(statusacta(),1)$"12"
               caj_cred->(nrlock())
               replace caj_cred->cancela with myDate()
               caj_Cred->(ndbunlock())
               caj_Cred->(dbCommit())
            endif
         endif
         gastoexjud:= 0
         totalgeneral:= 0
         totaltarj:= 0
         gastoaux:= round(gasto,2)
         if tanticipo<=0
            gastoaux+= auxigastos
         endif
         descuaux:= round(descu,2)
         abonaAux:= round(abona+gasto,2)
         totalAux:= 0
         aAux:= {}
         aReg:= {}
         if !en_ajc(cod,cre)
            GSUC:= __GESUC
            if "/S"$upper(_param1)
               _numrec:= 0
               @ 1,1 Say "Recibo Nº" get _numrec Picture "99999999" valid _numrec>0
               Read
               __Recibo:= xLetra+AllTrim(GSUC)+"-"+AllTrim(Str(_numrec))
            else
               do case
                  case xmodo==1
                     _numrec:= ActRecurso(if(val(__GESUC)==4,6,8)) // tomo numerador de recibos 6-SUC1  8-SUC2
                     __Recibo:= xLetra+AllTrim(GSUC)+"-"+AllTrim(Str(_numrec))
                  case xmodo==2
                     _numrec:= ActRecurso(if(val(__GESUC)==4,29,30)) // tomo numerador de pagos sin recibo
                     __Recibo:= xLetra+AllTrim(GSUC)+"-"+AllTrim(Str(_numrec))
                  case xmodo==3
		     xletra:= "M"
                     _numrec:= 0
                     __Recibo:= xLetra+AllTrim(GSUC)+"-"+AllTrim(Str(_numrec))
               endCase
            endif
            if empty(__Recibo)
               Error("Error en numero de recibo")
               return
            endif
	    //grabar los naipes
	    if !(mae_cred->codop$"^RM ^RP ^")
	       /*
	       if getmora()==0 .and. day(myDate())<=5
	          xnadi:= 2
	       else
	          xnadi:= 0
	       endif
	       */
	       xnadi:= 0
               //aNaipes:= SaveNaipe(mae_cred->codsolic,__recibo,abona+gasto,tarje+dtarje+gastotarj,xnadi)
	       aTeams:= getteams(mae_cred->codsolic,abona+gasto+tarje+dtarje+gastotarj,__recibo,"")
            else
	       /*
	       if round(tarje+gastotarj+dtarje,2) < round(xmintardia,2) .and. day(myDate())<=5
	          xnadi:= 2
	       else
	          xnadi:= 0
	       endif
	       */
	       xnadi:= 0
               //aNaipes:= SaveNaipe(mae_cred->codsolic,__recibo,0,tarje+dtarje+gastotarj,xnadi)
	       aTeams:= getteams(mae_cred->codsolic,tarje+dtarje+gastotarj,__recibo,"")
	    endif
         else
            if ImpreJu=='S'
               if "/S"$upper(_param1)
                  _numrec:= 0
                  @ 1,1 Say "Recibo Nº" get _numrec Picture "99999999" valid _numrec>0
                  Read
               else
                  _numrec:= actRecurso(if(val(__GESUC)==4,65,34)) //
               endif
               __Recibo:= "B"+__LSUC+"-"+AllTrim(Str(_numrec))
               if empty(__Recibo)
                  Error("Error en numero de recibo")
                  return
               endif
               //cambiar
               impupago->(dbSetOrder(2))
               while impupago->(dbSeek(Dtos(myDate())+'B'+__LSUC+'-'+AllTrim(Str(nroRecibo(caj_cred->abogado),10)),.f.))
                  impupago->(nrLock())
                  replace impupago->recibo with __Recibo //'B3-'+AllTrim(Str(_numrec,10))
                  impupago->(ndbunlock())
                  impupago->(dbCommit())
               endDo
               impupago->(dbSetOrder(1))
               cta_Cte->(dbSetOrder(3))
               while cta_Cte->(dbSeek('B'+__LSUC+'-'+AllTrim(Str(nroRecibo(caj_cred->abogado),10)),.f.))
                  cta_Cte->(nrLock())
                  replace cta_Cte->recibo with __Recibo //'B3-'+AllTrim(Str(_numrec,10))
                  cta_Cte->(ndbunlock())
                  cta_Cte->(dbCommit())
               endDo
               cta_Cte->(dbSetOrder(1))
               morapag->(dbSetOrder(3))
               while morapag->(dbSeek(Dtos(myDate())+'B'+__LSUC+'-'+AllTrim(Str(nroRecibo(caj_cred->abogado),10)),.f.))
                  morapag->(nrLock())
                  replace morapag->recibo with __Recibo //'B3-'+AllTrim(Str(_numrec,10))
                  morapag->(ndbunlock())
                  morapag->(dbCommit())
               endDo
               morapag->(dbSetOrder(1))
               moracpag->(dbSetOrder(3))
               while moracpag->(dbSeek(Dtos(myDate())+'B'+__LSUC+'-'+AllTrim(Str(nroRecibo(caj_cred->abogado),10)),.f.))
                  moracpag->(nrLock())
                  replace moracpag->recibo with __Recibo //'B3-'+AllTrim(Str(_numrec,10))
                  moracpag->(ndbunlock())
                  moracpag->(dbCommit())
               endDo
               moracpag->(dbSetOrder(1))
               rec_fac->(dbSetOrder(1))
               while rec_fac->(dbSeek(Dtos(myDate())+'B'+__LSUC+'-'+AllTrim(Str(nroRecibo(caj_cred->abogado),10)),.f.))
                  rec_fac->(nrLock())
                  replace rec_fac->recibo with __Recibo //'B3-'+AllTrim(Str(_numrec,10))
                  rec_fac->(ndbunlock())
                  rec_fac->(dbCommit())
               endDo
               rec_fac->(dbSetOrder(1))
               rec_dol->(dbSetOrder(1))
               while rec_dol->(dbSeek(Dtos(myDate())+'B'+__LSUC+'-'+AllTrim(Str(nroRecibo(caj_cred->abogado),10)),.f.))
                  rec_dol->(nrLock())
                  replace rec_dol->recibo with __Recibo //'B3-'+AllTrim(Str(_numrec,10))
                  rec_dol->(ndbunlock())
                  rec_dol->(dbCommit())
               endDo
               rec_dol->(dbSetOrder(1))
               promesas->(dbSetOrder(2))
               while promesas->(dbSeek(Dtos(myDate())+'B'+__LSUC+'-'+AllTrim(Str(nroRecibo(caj_cred->abogado),10)),.f.))
                  promesas->(nrLock())
                  replace promesas->recibo with __Recibo //'B3-'+AllTrim(Str(_numrec,10))
                  promesas->(ndbunlock())
                  promesas->(dbCommit())
               endDo
               promesas->(dbSetOrder(1))
               ventas->(dbSetOrder(1))
               while ventas->(dbSeek(Dtos(myDate())+'B'+__LSUC+'-'+AllTrim(Str(nroRecibo(caj_cred->abogado),10)),.f.))
                  ventas->(nrLock())
                  replace ventas->factura with __Recibo //'B3-'+AllTrim(Str(_numrec,10))
                  ventas->(ndbunlock())
                  ventas->(dbCommit())
               endDo
               ventas->(dbSetOrder(1))
               //aca falta gastoscr
               gastoscr->(dbSetOrder(1))  //  DTOS(FECHA)+CODOP+STR(NROCRED)
               gastoscr->(dbSeek(dtos(myDate()),.f.))
               while gastoscr->(!Eof() .and. fecha==myDate())
                  if alltrim(gastoscr->recibo)=='B'+__LSUC+'-'+AllTrim(Str(nroRecibo(caj_cred->abogado),10)) .and.  gastoscr->codigo==10
                     gastoscr->(nrlock())
                     gastoscr->recibo:= __Recibo
                     gastoscr->(ndbunlock())
                     gastoscr->(dbCommit())
                  endif
                  gastoscr->(dbSkip())
               enddo
            else
               _numrec:= NroRecibo(caj_cred->abogado)
               __Recibo:= "B"+__LSUC+"-"+AllTrim(Str(_numrec))
               if empty(__Recibo)
                  Error("Error en numero de recibo")
                  return
               endif
            endif
         endif
         if empty(__Recibo)
            Error("Error en numero de recibo")
            return
         endif
         For i:= nPrimCuotAdeu() to len(aDatos)
             aAdd(aAux,{0,0,0})
             totalAux:= Round(aDatos[i,6],2)
             aAux[len(aAux),2]:= Round(gastoAux,2)
             totalAux+=Round(gastoAux,2)
             gastoAux:= 0
             if Round(totalAux,2)>Round(descuAux,2)
                aAux[len(aAux),3]:= Round(descuAux,2)
                totalAux-= Round(descuAux,2)
                descuAux:= 0
                if Round(totalAux,2)>=Round(abonaAux,2)
                   aAux[len(aAux),1]:= Round(abonaAux,2)
                   totalAux-= Round(abonaAux,2)
                   abonaAux:= 0
                   exit
                else
                   aAux[len(aAux),1]:= Round(totalAux,2)
                   abonaAux-= Round(totalAux,2)
                endif
             else
                aAux[len(aAux),3]:= Round(totalAux,2)
                descuAux-= Round(totalAux,2)
             endif
         EndFor
         auxianti:= tanticipo
         For i:= 1 to len(aAux)
             if empty(round(aAux[i,1],2)) .and. empty(round(aAux[i,2],2)) .and. empty(round(aAux[i,3],2))
                exit
             endif
             reg:= 0
             xLetra:= "B"
             do case
                case xmodo==1
                   xletra:= "B"
                case xmodo==2
                   xletra:= "P"
                case xmodo==3
                   xletra:= "M"
             endCase
	     nu:= n_UserId()
             //poner aca en negativo los pagos de anticipos
             if empty(__Recibo)
                Error("Error en numero de recibo")
                return
             endif
             auxipuni:= 0
             if auxianti>0
                auxianti:= 0
                subind:= 1
                ii:= aCuotas[subind,1]
                xuf:= myDate()
                xur:= __recibo //xLetra+AllTrim(GSUC)+"-"+AllTrim(Str(_numrec))
                For subpag:= 1 to len(aCuotas[subind,5])
                    p:= aCuotas[subind,5,subpag,1]
                    rec_dol->(dbGoto(aPagos[p,1]))
                    xFecha := xuf
                    xrecibo:= xur
                    xFecha2:= aPagos[p,4]
                    xrecibo2:= rec_dol->recibo
                    xpuni  := aCuotas[subind,5,subpag,2]
                    xpagos := aCuotas[subind,5,subpag,3]
                    xgastos:= aCuotas[subind,5,subpag,4]
                    //////
                    rec_dol->(nrlock())
                    porc_tomado:= xpagos/rec_dol->total
                    rec_dol->tomado:= rec_dol->tomado+xpagos
                    xp:= rec_dol->pesos*porc_tomado
                    xd:= rec_dol->dolar*porc_tomado
                    xb:= rec_dol->bonos*porc_tomado
                    tp:= rec_dol->totp*porc_tomado
                    td:= rec_dol->totd*porc_tomado
                    tb:= rec_dol->totb*porc_tomado
                    rec_dol->(ndbAppend())
                    replace rec_dol->codop   with mae_cred->codop
                    replace rec_dol->nrocred with mae_cred->nrocred
                    replace rec_dol->recibo  with alltrim(xrecibo)
                    replace rec_dol->fecha   with xfecha
                    replace rec_dol->recibo2  with alltrim(xrecibo2)
                    replace rec_dol->fecha2   with xfecha2
                    replace rec_dol->total   with -xpagos
                    replace rec_dol->tomado  with -xpagos
                    replace rec_dol->totp    with -tp
                    replace rec_dol->totd    with -td
                    replace rec_dol->totb    with -tb
                    replace rec_dol->pesos   with -xp
                    replace rec_dol->dolar   with -xd
                    replace rec_dol->bonos   with -xb
                    rec_fac->(ndbAppend())
                    replace rec_fac->codop   with mae_cred->codop
                    replace rec_fac->nrocred with mae_cred->nrocred
                    replace rec_fac->recibo  with xrecibo
                    replace rec_fac->fecha   with xfecha
                    replace rec_fac->recibo2  with xrecibo2
                    replace rec_fac->fecha2   with xfecha2
                    replace rec_fac->total   with xpagos
                    replace rec_fac->totp    with tp
                    replace rec_fac->totd    with td
                    replace rec_fac->totb    with tb
                    replace rec_fac->pesos   with xp
                    replace rec_fac->dolar   with xd
                    replace rec_fac->bonos   with xb
                    //agregar punitorios
                    if xpuni<>0
                       cta_cte->(ndbAppend())
                       replace cta_cte->CODIGO  with mae_cred->codsolic
                       replace cta_cte->DEBE    with xpuni
                       replace cta_cte->HABER   with 0
                       replace cta_cte->CODOP   with mae_Cred->codop
                       replace cta_cte->NROCRED with mae_cred->nrocred
                       replace cta_cte->CUOTA   with II
                       replace cta_cte->FECALT  with xfecha
                       replace cta_cte->FECMOV  with xfecha
                       replace cta_cte->CODINT  with 3
                       replace cta_cte->RECIBO  with xRecibo
                       replace cta_cte->RECIBO2 with xRecibo2
                       replace cta_cte->FECHA2  with xFecha2
                       cta_cte->(ndbunlock())
                       auxipuni+= xpuni
                    endif
                    if xgastos<>0
                       //gastos cta. devengado
                       cta_cte->(ndbAppend())
                       replace cta_cte->CODIGO  with mae_cred->codsolic
                       replace cta_cte->DEBE    with xgastos
                       replace cta_cte->HABER   with 0
                       replace cta_cte->CODOP   with mae_Cred->codop
                       replace cta_cte->NROCRED with mae_cred->nrocred
                       replace cta_cte->CUOTA   with II
                       replace cta_cte->FECALT  with xfecha
                       replace cta_cte->FECMOV  with xfecha
                       replace cta_cte->CODINT  with 5
                       replace cta_cte->RECIBO  with xRecibo
                       replace cta_cte->RECIBO2 with xRecibo2
                       replace cta_cte->FECHA2  with xFecha2
                       cta_cte->(ndbunlock())
                    endif
                    if xpagos>0
                       //pago de cuota
                       cta_cte->(ndbAppend())
                       replace cta_cte->CODIGO  with mae_cred->codsolic
                       replace cta_cte->DEBE    with 0
                       replace cta_cte->HABER   with xpagos
                       replace cta_cte->CODOP   with mae_Cred->codop
                       replace cta_cte->NROCRED with mae_cred->nrocred
                       replace cta_cte->CUOTA   with II
                       replace cta_cte->FECALT  with xfecha
                       replace cta_cte->FECMOV  with xfecha
                       replace cta_cte->CODINT  with 2
                       replace cta_cte->RECIBO  with xRecibo
                       replace cta_cte->RECIBO2 with xRecibo2
                       replace cta_cte->FECHA2  with xFecha2
                       cta_cte->(ndbunlock())
                    endif
                endFor
             endif
             auxipuni:= 0
             auxigto:= 0
             if xtasavar
                if aDatos[nPrimCuotAdeu()+I-1,10]>0
                   cta_cte->(ndbAppend())
                   reg:= cta_cte->(Recno())
                   replace cta_cte->USERID  with "TAV"
                   replace cta_cte->CODIGO  with mae_cred->codsolic
                   replace cta_cte->DEBE    with aDatos[nPrimCuotAdeu()+I-1,10]
                   replace cta_cte->HABER   with 0
                   replace cta_cte->CODOP   with mae_Cred->codop
                   replace cta_cte->NROCRED with mae_cred->nrocred
                   replace cta_cte->CUOTA   with nPrimCuotAdeu()+I-1
                   replace cta_cte->FECALT  with myDate()
                   replace cta_cte->FECMOV  with myDate()
                   replace cta_cte->CODINT  with 5
                   replace cta_cte->RECIBO  with __Recibo //xLetra+AllTrim(GSUC)+'-'+AllTrim(Str(_numrec))
                   cta_cte->(ndbunlock())
                endif
             endif
             if !empty(round(aDatos[nPrimCuotAdeu()+I-1,5]-aDatos[nPrimCuotAdeu()+I-1,7],2))
                // puni. cuota devengado
                auxipuni:= (aDatos[nPrimCuotAdeu()+I-1,5]-aDatos[nPrimCuotAdeu()+I-1,7])
                cta_cte->(ndbAppend())
                reg:= cta_cte->(Recno())
                replace cta_cte->USERID  with nu
                replace cta_cte->CODIGO  with mae_cred->codsolic
                replace cta_cte->DEBE    with auxipuni
                replace cta_cte->HABER   with 0
                replace cta_cte->CODOP   with mae_Cred->codop
                replace cta_cte->NROCRED with mae_cred->nrocred
                replace cta_cte->CUOTA   with nPrimCuotAdeu()+I-1
                replace cta_cte->FECALT  with myDate()
                replace cta_cte->FECMOV  with myDate()
                replace cta_cte->CODINT  with 3
                replace cta_cte->RECIBO  with __Recibo //xLetra+AllTrim(GSUC)+'-'+AllTrim(Str(_numrec))
                cta_cte->(ndbunlock())
             endif
             if !empty(round(aAux[i,2],2))
                //gastos cta. devengado
                cta_cte->(ndbAppend())
                reg:= cta_cte->(Recno())
                replace cta_cte->USERID  with nu
                replace cta_cte->CODIGO  with mae_cred->codsolic
                replace cta_cte->DEBE    with aAux[i,2]
                replace cta_cte->HABER   with 0
                replace cta_cte->CODOP   with mae_Cred->codop
                replace cta_cte->NROCRED with mae_cred->nrocred
                replace cta_cte->CUOTA   with nPrimCuotAdeu()+I-1
                replace cta_cte->FECALT  with myDate()
                replace cta_cte->FECMOV  with myDate()
                replace cta_cte->CODINT  with 5
                replace cta_cte->RECIBO  with __Recibo //xLetra+AllTrim(GSUC)+'-'+AllTrim(Str(_numrec))
                cta_cte->(ndbunlock())
             endif
             if !empty(round(aAux[i,1],2))
                //pago de cuota
                cta_cte->(ndbAppend())
                reg:= cta_cte->(Recno())
                replace cta_cte->USERID  with nu
                replace cta_cte->CODIGO  with mae_cred->codsolic
                replace cta_cte->DEBE    with 0
                replace cta_cte->HABER   with aAux[i,1]
                replace cta_cte->CODOP   with mae_Cred->codop
                replace cta_cte->NROCRED with mae_cred->nrocred
                replace cta_cte->CUOTA   with nPrimCuotAdeu()+I-1
                replace cta_cte->FECALT  with myDate()
                replace cta_cte->FECMOV  with myDate()
                replace cta_cte->CODINT  with 2
                replace cta_cte->RECIBO  with __Recibo //xLetra+AllTrim(GSUC)+'-'+AllTrim(Str(_numrec))
                totalGeneral+= aAux[i,1]
                cta_cte->(ndbunlock())
             endif
             if !empty(round(aAux[i,3],2))
                //descuento de cuota
                cta_cte->(ndbAppend())
                reg:= cta_cte->(Recno())
                replace cta_cte->USERID  with nu
                replace cta_cte->CODIGO  with mae_cred->codsolic
                replace cta_cte->DEBE    with 0
                replace cta_cte->HABER   with aAux[i,3]
                replace cta_cte->CODOP   with mae_Cred->codop
                replace cta_cte->NROCRED with mae_cred->nrocred
                replace cta_cte->CUOTA   with nPrimCuotAdeu()+I-1
                replace cta_cte->FECALT  with myDate()
                replace cta_cte->FECMOV  with myDate()
                replace cta_cte->CODINT  with 4
                replace cta_cte->RECIBO  with __Recibo //xLetra+AllTrim(GSUC)+'-'+AllTrim(Str(_numrec))
                cta_cte->(ndbunlock())
             endif
             if MontoCER<>0
                cta_cte->(ndbAppend())
                reg:= cta_cte->(Recno())
                replace cta_cte->CODIGO  with mae_cred->codsolic
                replace cta_cte->DEBE    with MontoCER
                replace cta_cte->HABER   with 0
                replace cta_cte->CODOP   with mae_Cred->codop
                replace cta_cte->NROCRED with mae_cred->nrocred
                replace cta_cte->CUOTA   with nPrimCuotAdeu()+I-1
                replace cta_cte->FECALT  with myDate()
                replace cta_cte->FECMOV  with myDate()
                replace cta_cte->CODINT  with 5
                replace cta_cte->RECIBO  with __Recibo //xLetra+AllTrim(GSUC)+'-'+AllTrim(Str(_numrec))
                replace cta_cte->USERID  with "CER" //parche para decir que este monto es el recargo por CER
                cta_cte->(ndbunlock())
                gastoscr->(ndbAppend())
                gastoscr->CODOP   := mae_cred->codop
                gastoscr->NROCRED := mae_cred->nrocred
                gastoscr->MONTO   := montoCER
                gastoscr->FECHA   := myDate()
                gastoscr->CODIGO  := 12
                gastoscr->RECIBO  := __Recibo
                gastoscr->GXIJ    := .f.
                MontoCer:= 0
             endif
             if MontoCVS<>0
                cta_cte->(ndbAppend())
                reg:= cta_cte->(Recno())
                replace cta_cte->CODIGO  with mae_cred->codsolic
                replace cta_cte->DEBE    with MontoCVS
                replace cta_cte->HABER   with 0
                replace cta_cte->CODOP   with mae_Cred->codop
                replace cta_cte->NROCRED with mae_cred->nrocred
                replace cta_cte->CUOTA   with nPrimCuotAdeu()+I-1
                replace cta_cte->FECALT  with myDate()
                replace cta_cte->FECMOV  with myDate()
                replace cta_cte->CODINT  with 5
                replace cta_cte->RECIBO  with __Recibo //xLetra+AllTrim(GSUC)+'-'+AllTrim(Str(_numrec))
                replace cta_cte->USERID  with "CVS"
                cta_cte->(ndbunlock())
                gastoscr->(ndbAppend())
                gastoscr->CODOP   := mae_cred->codop
                gastoscr->NROCRED := mae_cred->nrocred
                gastoscr->MONTO   := montoCVS
                gastoscr->FECHA   := myDate()
                gastoscr->CODIGO  := 21
                gastoscr->RECIBO  := __Recibo
                gastoscr->GXIJ    := .f.
                //MontoCVS:= 0
             endif
             if !en_ajc(cod,cre)
                ImputaPagos(__Recibo,.f.,nPrimCuotAdeu()+I-1)
             EndIf
             cta_cte->(ndbunlock())
         EndFor
         if en_ajc(cod,cre)
            ImputaPagos(__Recibo,.t.,0)
         EndIf
         cuotasAdeuCtrl:= 0
         if en_ajc(cod,cre) .and. !Empty(caj_cred->fec2) .and. caj_cred->fec3<caj_cred->fec2
            For I:= 1 To Mae_Cred->Cuotas
                saldcuot:= Round(SaldoCuota(I),2)
                if abs(saldCuot)>=0.01
                   cuotasAdeuCtrl++
                endif
            EndFor
         else
            //ver aca
            For I:= 1 To Mae_Cred->Cuotas
                saldcuot:= Round(SaldoCuota(I)*(1+Punitorios(I,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,mae_oper->TasaInt/30))),2)
                if abs(saldCuot)>=0.01
                   cuotasAdeuCtrl++
                endif
            EndFor
         endif
         mae_cred->(nRLock())
         Replace mae_cred->cuotAdeu  with cuotasAdeuCtrl
         if mae_oper->mutual .and. mae_cred->mutual!="N"
            Replace mae_cred->Gastos with 0
         else
            if !sMora
               Replace mae_cred->Gastos with max(mae_cred->Gastos-Gasto+Gastosjudi-auxigastos,0)
            else
               if mae_cred->cuotAdeu==0
                  Replace mae_cred->Gastos with 0
               endif
            endif
         endif
         if gastosjudi+gastoexjud>0
            gastoscr->(ndbAppend())
            gastoscr->CODOP   := mae_cred->codop
            gastoscr->NROCRED := mae_cred->nrocred
            gastoscr->MONTO   := gastosjudi+gastoexjud
            gastoscr->FECHA   := myDate()
            gastoscr->CODIGO  := 10
            gastoscr->RECIBO  := __Recibo
            gastoscr->GXIJ    := .f.
         endif
	 seguroaux:= abonaseg
	 if abonaseg>0
   	    for ss:= 1 to len(aSeguro)
	       if seguroaux>0
	          if aSeguro[ss,2]>seguroaux
		     aSeguro[ss,3]:= seguroaux
		     seguroaux:= 0
		  else
		     aSeguro[ss,3]:= aSeguro[ss,2]
		     seguroaux-= aSeguro[ss,2]
		  endif	     
	       endif
	    endfor
	    //grabar en la cuenta corriente y la imputacion de pagos
   	    for ss:= 1 to len(aSeguro)
	        if aSeguro[ss,3]>0
                   cta_cte->(ndbAppend())
                   reg:= cta_cte->(Recno())
                   replace cta_cte->USERID  with "SEG"
                   replace cta_cte->CODIGO  with mae_cred->codsolic
                   replace cta_cte->DEBE    with aSeguro[ss,3]
                   replace cta_cte->HABER   with 0
                   replace cta_cte->CODOP   with mae_Cred->codop
                   replace cta_cte->NROCRED with mae_cred->nrocred
                   replace cta_cte->CUOTA   with aSeguro[ss,1]
                   replace cta_cte->FECALT  with myDate()
                   replace cta_cte->FECMOV  with myDate()
                   replace cta_cte->CODINT  with 5
                   replace cta_cte->RECIBO  with __Recibo 
                   cta_cte->(ndbunlock())
                   cta_cte->(ndbAppend())
                   reg:= cta_cte->(Recno())
                   replace cta_cte->USERID  with "SEG"
                   replace cta_cte->CODIGO  with mae_cred->codsolic
                   replace cta_cte->DEBE    with 0
                   replace cta_cte->HABER   with aSeguro[ss,3]
                   replace cta_cte->CODOP   with mae_Cred->codop
                   replace cta_cte->NROCRED with mae_cred->nrocred
                   replace cta_cte->CUOTA   with aSeguro[ss,1]
                   replace cta_cte->FECALT  with myDate()
                   replace cta_cte->FECMOV  with myDate()
                   replace cta_cte->CODINT  with 2
                   replace cta_cte->RECIBO  with __Recibo 
                   cta_cte->(ndbunlock())
		   impupago->(ndbappend())
		   replace impupago->CODOP with mae_cred->codop
		   replace impupago->NROCRED with mae_cred->nrocred
		   replace impupago->FECHA with myDate()
		   replace impupago->RECIBO with __Recibo
		   replace impupago->CUOTA with aSeguro[ss,1] //aca error
		   replace impupago->GASTOSREC with aSeguro[ss,3]
		   impupago->(ndbunlock())
                   totalGeneral+= aSeguro[ss,3]
               endif	       
            endfor	    
	 endif
         mae_cred->(ndbunlock())
         // grabo tarjeta
         nu:= n_UserId()
         if !empty(Round(tarje+dtarje+gastoTarj,2))
            if tarje<>0
               cta_Tarj->(ndbAppend())
               replace cta_Tarj->USERID  with nu
               replace cta_Tarj->NROREC  with __Recibo
               replace cta_Tarj->TITULAR with tarjetas->titular
               replace cta_Tarj->DNI     with tarjetas->titular
               replace cta_Tarj->NTARJ   with tarjetas->nTarj
               replace cta_Tarj->FECALT  with myDate()
               replace cta_Tarj->FECMOV  with myDate()
               replace cta_Tarj->CODINT  with 2
               replace cta_Tarj->DEBE    with 0
               replace cta_Tarj->HABER   with tarje
               replace cta_Tarj->NROLIQ  with xnroliq
               totalGeneral+= tarje
               totaltarj+= tarje
               cta_Tarj->(ndbunlock())
            endif
            if dtarje<>0
               cta_Tarj->(ndbAppend())
               replace cta_Tarj->USERID  with nu
               replace cta_Tarj->TITULAR with tarjetas->titular
               replace cta_Tarj->DNI     with tarjetas->titular
               replace cta_Tarj->NTARJ   with tarjetas->nTarj
               replace cta_Tarj->FECALT  with myDate()
               replace cta_Tarj->FECMOV  with myDate()
               replace cta_Tarj->CODINT  with 2
               replace cta_Tarj->DEBE    with 0
               replace cta_Tarj->HABER   with dtarje
               replace cta_Tarj->NROLIQ  with xnroliq
               replace cta_Tarj->NROREC  with __Recibo
               replace cta_Tarj->MONEDA  with "D"
               totalGeneral+= dtarje
               totaltarj+= dtarje
               cta_Tarj->(ndbunlock())
            endif
            if Round(gastoTarj,2)<>0
               cta_Tarj->(ndbAppend())
               replace cta_Tarj->USERID  with nu
               replace cta_Tarj->TITULAR with tarjetas->titular
               replace cta_Tarj->DNI     with tarjetas->titular
               replace cta_Tarj->NTARJ   with tarjetas->nTarj
               replace cta_Tarj->FECALT  with myDate()
               replace cta_Tarj->FECMOV  with myDate()
               replace cta_Tarj->CODINT  with 10
               replace cta_Tarj->DEBE    with 0
               replace cta_Tarj->HABER   with gastoTarj
               replace cta_Tarj->NROLIQ  with xnroliq
               replace cta_Tarj->NROREC  with __Recibo
               totalGeneral+=gastoTarj
               totaltarj+= gastoTarj
               cta_Tarj->(ndbunlock())
            endif
            if Round(descuTarj,2)<>0
               cta_Tarj->(ndbAppend())
               if abs(descutarj-nDS3)<=0.001 .and. nds3>0
                  replace cta_Tarj->USERID  with "DS3"
               else
                  replace cta_Tarj->USERID  with nu
               endif
               replace cta_Tarj->TITULAR with tarjetas->titular
               replace cta_Tarj->DNI     with tarjetas->titular
               replace cta_Tarj->NTARJ   with tarjetas->nTarj
               replace cta_Tarj->FECALT  with myDate()
               replace cta_Tarj->FECMOV  with myDate()
               replace cta_Tarj->CODINT  with 12
               replace cta_Tarj->DEBE    with 0
               replace cta_Tarj->HABER   with descuTarj
               replace cta_Tarj->NROLIQ  with xnroliq
               replace cta_Tarj->NROREC  with __Recibo
               cta_Tarj->(ndbunlock())
            endif
            // descargo la carta de tarjetas
            Liquida->(nRLock())
            Replace Liquida->CarCancel with Liquida->Cartas
            Liquida->(ndbunlock())
            // fin
            if Round(gastoTarj+tarje,2)<>0
               if !empty(round(xInteresF-xIntCobF,2))
                  cta_Tarj->(ndbAppend())
                  replace cta_Tarj->TITULAR with tarjetas->titular
                  replace cta_Tarj->DNI     with tarjetas->titular
                  replace cta_Tarj->NTARJ   with tarjetas->nTarj
                  replace cta_Tarj->FECALT  with myDate()
                  replace cta_Tarj->FECMOV  with myDate()
                  replace cta_Tarj->CODINT  with 6
                  replace cta_Tarj->DEBE    with xInteresF-xIntCobF
                  replace cta_Tarj->HABER   with 0
                  replace cta_Tarj->NROLIQ  with xnroliq
                  replace cta_Tarj->NROREC  with __Recibo
                  replace cta_Tarj->USERID  with "FINAN"
                  cta_Tarj->(ndbunlock())
               endif
               if round(xInteresF-xIntCobF,2)<>0
                  imputarj->(ndbappend())
                  imputarj->titular := tarjetas->titular
                  imputarj->ntarj := tarjetas->ntarj
                  imputarj->codint:= 5
                  imputarj->fecha:= myDate()
                  imputarj->recibo:= __Recibo
                  imputarj->venc:= myDate()
                  imputarj->punitorios:= (xInteresF-xIntCobF)
               endif
               if !empty(round(xInteresP-xIntCobP,2))
                  cta_Tarj->(ndbAppend())
                  replace cta_Tarj->TITULAR with tarjetas->titular
                  replace cta_Tarj->DNI     with tarjetas->titular
                  replace cta_Tarj->NTARJ   with tarjetas->nTarj
                  replace cta_Tarj->FECALT  with myDate()
                  replace cta_Tarj->FECMOV  with myDate()
                  replace cta_Tarj->CODINT  with 6
                  replace cta_Tarj->DEBE    with xInteresP-xIntCobP
                  replace cta_Tarj->HABER   with 0
                  replace cta_Tarj->NROLIQ  with xnroliq
                  replace cta_Tarj->NROREC  with __Recibo
                  replace cta_Tarj->USERID  with "PUNI"
                  cta_Tarj->(ndbunlock())
               endif
               if round(xInteresP-xIntCobP,2)<>0
                  imputarj->(ndbappend())
                  imputarj->titular := tarjetas->titular
                  imputarj->ntarj := tarjetas->ntarj
                  imputarj->codint:= 5
                  imputarj->fecha:= myDate()
                  imputarj->recibo:= __Recibo
                  imputarj->venc:= myDate()
                  imputarj->punitorios:= (xInteresP-xIntCobP)
               endif
            endif
            if descutarj<>0
               //imputar descuentos
               ImputaDescu(tarjetas->titular,tarjetas->ntarj,descutarj,__recibo,"",0,," ",,"P")
            endif
            if Round(gastoTarj+tarje,2)<>0
               ImputaMov(tarjetas->titular,tarjetas->ntarj,tarje+gastoTarj,__Recibo,"",0)
            endif
            if dtarje<>0
               if !empty(round(xDInteres-xDIntCob,2))
                  cta_Tarj->(ndbAppend())
                  replace cta_Tarj->USERID  with nu
                  replace cta_Tarj->TITULAR with tarjetas->titular
                  replace cta_Tarj->DNI     with tarjetas->titular
                  replace cta_Tarj->NTARJ   with tarjetas->nTarj
                  replace cta_Tarj->FECALT  with myDate()
                  replace cta_Tarj->FECMOV  with myDate()
                  replace cta_Tarj->CODINT  with 6
                  replace cta_Tarj->DEBE    with xDInteres-xDIntCob
                  replace cta_Tarj->HABER   with 0
                  replace cta_Tarj->NROLIQ  with xnroliq
                  replace cta_Tarj->NROREC  with __Recibo
                  replace cta_Tarj->MONEDA  with "D"
                  cta_Tarj->(ndbunlock())
               endif
               if (xDInteres-xDIntCob)<>0
                  imputarj->(ndbappend())
                  imputarj->titular := tarjetas->titular
                  imputarj->ntarj := ltarjetas->ntarj
                  imputarj->codint:= 5
                  imputarj->fecha:= myDate()
                  imputarj->recibo:= __Recibo
                  imputarj->venc:= myDate()
                  imputarj->punitorios:= (xDInteres-xDIntCob)
                  imputarj->MONEDA:= "D"
               endif
            endif
            if dtarje<>0
               ImputaMov(tarjetas->titular,tarjetas->ntarj,dtarje,__Recibo,"",0,,,,"D")
            endif
         endif
         if emiteanti
            moracpag->(ndbAppend())
            replace moracpag->codop   with cod
            replace moracpag->nrocred with cre
            replace moracpag->fecPago with myDate()
            replace moracpag->Recibo  with __Recibo
            replace moracpag->Monto   with abona
            replace moracpag->Descu   with 0
            replace moracpag->userid  with nu
            moracpag->(ndbunlock())
         else
            if smora
               if rtamorato[1]
                  //actualizar el plan si esta en plan A y a pagado con cecor
                  moracpag->(ndbAppend())
                  replace moracpag->codop   with cod
                  replace moracpag->nrocred with cre
                  replace moracpag->fecPago with myDate()
                  replace moracpag->Recibo  with __Recibo
                  replace moracpag->Monto   with abona+gasto
                  replace moracpag->Descu   with descu-gasto
                  replace moracpag->userid  with nu
                  moracpag->(ndbunlock())
               endif
            endif
         endif
         rec_fac->(ndbAppend())
         replace rec_fac->titular with tarjetas->titular
         replace rec_fac->codop   with mae_cred->codop
         replace rec_fac->nrocred with mae_cred->nrocred
         replace rec_fac->factura with mae_cred->factura
         replace rec_fac->recibo  with __Recibo
         replace rec_fac->fecha   with myDate()
         replace rec_fac->total   with totalgeneral
         replace rec_fac->totp    with aFP[1]
         replace rec_fac->totd    with aFP[2]
         replace rec_fac->totb    with aFP[13]
         replace rec_fac->pesos   with aFP[3]
         replace rec_fac->dolar   with aFP[4]
         replace rec_fac->bonos   with aFP[5]
         replace rec_fac->lecop   with aFP[14]
         replace rec_fac->difdxp  with aFP[10]
         replace rec_fac->difbxp  with aFP[11]
         replace rec_fac->benef with beneficio
         replace rec_fac->ctrldesc with descauto
         replace rec_fac->gca     with gascanant
         replace rec_fac->userid  with nu
         replace rec_fac->numtira with prntira(aFP,rec_fac->recibo,rec_fac->fecha)        
         num_de_tira:= rec_fac->numtira
         if xllevabolso
            replace rec_fac->bolso with 1.5
            monopat->(nrlock())
            monopat->bolso:= monopat->bolso - 1
            monopat->(ndbunlock())
            monopat->(dbcommit())
            ventas->(ndbappend())
            ventas->factura:= rec_fac->recibo
            ventas->fecha:= myDate()
            ventas->neto:= 1.24
            ventas->iva:= .26
            ventas->total:= 1.5
            ventas->bolso:= 1
            ventas->(ndbunlock())
            ventas->(dbcommit())
         endif
         rec_Fac->(ndbunlock())
         rec_Fac->(dbcommit())
         promesas->(dbSetOrder(1))
         promesas->(dbSeek(str(mae_cred->codsolic),.f.))
         while promesas->(!Eof() .and. codigo==mae_cred->codsolic)
            if promesas->fecha <= myDate() .and. empty(promesas->recibo)
               promesas->(nrlock())
               promesas->recibo:= rec_fac->recibo
               promesas->fecrecibo:= myDate()
            endif
            promesas->(dbSkip())
         enddo
         rechono:= 0
         phono:= round(phono,2)
         if phono>0.001
            //grabo el cobro de honorarios
            //y emito el recibo corresp.
            rechono:= ActRecurso(54)
            honocred->(ndbAppend())
            replace honocred->reciboh with rechono
            replace honocred->codop   with cod
            replace honocred->nrocred with cre
            replace honocred->fecPago with myDate()
            replace honocred->Recibo  with __Recibo
            replace honocred->Monto   with phono
            replace honocred->userid  with nu
            replace honocred->abogado with caj_Cred->abogado
            replace honocred->pesos   with aFPH[3]
            replace honocred->dolar   with aFPH[4]
            replace honocred->bonos   with aFPH[5]
            replace honocred->lecop   with aFPH[14]
            replace honocred->numtira with prntira(aFPH,alltrim(str(rechono)),myDate(),"REC.HONO.")
            tirahono:= honocred->numtira
         endif
         puntosacum:= 0
         if alltrim(gsuc)<>"3" .and. myDate()<=FinPuntos
            //grabar puntos
            if !(left(mae_cred->codop,2)=="PP" .or. mae_cred->codop=="RP ")
               puntosacum:= SavePuntos(1,mae_cred->codsolic,totalgeneral-totaltarj,__Recibo)
            endif
            if totaltarj<>0
               puntosacum:= SavePuntos(2,mae_cred->codsolic,totaltarj,__Recibo)
            endif
         endif
         if auddescu .and. descu<>0
            auditor(n_UserID(),"DESC.CRED. "+alltrim(str(descu,10,2)),__Recibo,mae_cred->codop,mae_cred->nrocred,nil)
         endif
         if descutarj<>0
            auditor(n_UserID(),"DESC.TARJ. "+alltrim(str(descutarj,10,2)),__Recibo,mae_cred->codop,mae_cred->nrocred,tarjetas->titular)
         endif
         dbCommitAll()
         End_TTS()
         if phono>0.001
            prnHono(rechono,phono,thono,tirahono,0,caj_cred->abogado)
         endif
         if en_ajc(cod,cre)
            if ImpreJu=="S"
               PrintRecJud(__Recibo,xMarti,rechono)
            else
               Error("Recibo",__Recibo)
            endif
         else
            if xModo==1
               PrintRecibo(__Recibo,puntosacum,concer,cervu .or. cvs,aTeams,gascanant)
               
               if gascanant>0
                  CerCanc(__Recibo,abona,gascanant)
               endif

               if tarjetas->(cmpreturn(mae_cred->codsolic,,1,.f.))

                  xcod:= ""
                  enbole:= .f.
                  xerror:= chkboletin(mae_cred->codsolic,tarjetas->titular,tarjetas->ntarj,@xcod,@enbole)
                  if enbole
                     if xerror==0
                        //dar de baja
                        bajaAutom(mae_cred->codsolic)
                     endif
                  else
                     if xerror<>0
                        //dar de alta
                        /*
                        por ahora no implementado
                        boleAutom(xmotivo,mae_cred->codsolic)
                        */
                     endif
                  endif
               endif
               if mae_cred->codgara>0 .and. tarjetas->(cmpreturn(mae_cred->codgara,,1,.f.))

                  xcod:= ""
                  enbole:= .f.
                  xerror:= chkboletin(mae_cred->codgara,tarjetas->titular,tarjetas->ntarj,@xcod,@enbole)
                  if enbole
                     if xerror==0
                        //dar de baja
                        bajaAutom(mae_cred->codgara)
                     endif
                  else
                     if xerror<>0
                        //dar de alta
                        /*
                        por ahora no implementado
                        boleAutom(xmotivo,mae_cred->codgara)
                        */
                     endif
                  endif
               endif
            endif
         endif
      endif
   endif
EndDo
SetColor(OldColor)
Restore Screen From Scr
Return

calsf(xcapi,xctas,xTasa)

Function calsf(xcapi,xctas,xTasa)
Local xTotint
Local xTMD
xTotInt := TotInter(xCapi,xTasa/100,xCtas)
xTMD    := ((((xTotInt+xCapi) / xCapi) - 1) * 100) / xctas
Return Round((xcapi*(1+(xTMD*xctas/100)))/xctas,2)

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

Procedure SK(oldkey3,oldkey5,oldkey6,oldkey8,okaf8,oldkeyas,cod,cre,cobdni,oldkey10,lk10,oldkey2,oldkey7)
oldkey2:= SetKey(K_F2)
oldkey3:= SetKey(K_F3)
oldkey10:= SetKey(K_F10)
oldkey5:= SetKey(K_F5)
oldkey6:= SetKey(K_F6)
oldkey8:= SetKey(K_F8)
okaf8:= SetKey(K_ALT_F8)
oldkeyas:= SetKey(K_ALT_S)
if lk10
   SetKey(K_F10,{|| xx:= SetKey(K_F10,oldkey10),cancelacon(cod,cre),SetKey(K_F10,xx)})
   SetKey(K_F2,{|| xx:= SetKey(K_F2,oldkey2),CAccion_Jud(cod,cre),SetKey(K_F2,xx)})
endif
SetKey(K_F3,{|| xx:= SetKey(K_F3,oldkey3),infLegales(cod,cre),SetKey(K_F3,xx)})
SetKey(K_F5,{|| xx:= SetKey(K_F5,oldkey5),infcuecor(cod,cre),SetKey(K_F5,xx)})
SetKey(K_F6,{|| xx:= SetKey(K_F6,oldkey6),consu_tarj(tarjetas->(cmpReturn(Mae_cred->codsolic,{|| NTarj },2,.f.))),SetKey(K_F6,xx)})
SetKey(K_F8,{|| xx:= SetKey(K_F8,oldkey8),cobrador(cobdni),SetKey(K_F8,xx)})
SetKey(K_ALT_S,{|| xx:= SetKey(K_ALT_S,oldkeyAS),Print_Fact(cod,cre,),Print_Sol(cod,cre),AnexoDatosPers(cod,cre,.t.),if(mae_cred->codgara>0,AnexoDatosPers(cod,cre,.f.),nil),SetKey(K_ALT_S,xx)})
SetKey(K_ALT_I,{|| ImpuPagoaCta()})
oldkey7:= SetKey(K_F7,{|| mensajescr()})
return

function mostrarant(cod,cre,titu,xr,xc)
local auxd
local aDatos:= {}
local xpos

if titu==nil
   descauto->(dbsetorder(1))    
   if descauto->(dbseek(cod+str(cre,10),.f.))
      while descauto->(!eof() .and. codop==cod .and. nrocred==cre)
         aAdd(aDatos,{descauto->fecalta,descauto->importe,"",descauto->userid,descauto->fecha,0})
	 descauto->(dbskip())
      enddo
   endif
   if mensajes->(dbseek(str(mae_cred->codsolic),.f.))
      while mensajes->(!eof() .and. codigo==mae_cred->codsolic)
         if left(mensajes->mensaje,25)=="MONTO PARA CANCELAR CRED:"
            aAdd(aDatos,{mensajes->fecha,val(substr(mensajes->mensaje,26)),mensajes->mensaje,mensajes->userid,ctod(""),0})
	 endif 
         mensajes->(dbskip())
      enddo
   endif
else
   descauto->(dbsetorder(2))    
   if descauto->(dbseek(titu,.f.,.t.))
      while descauto->(!eof() .and. titular==titu)
         aAdd(aDatos,{descauto->fecalta,descauto->importe,"",descauto->userid,descauto->fecha,0})
	 descauto->(dbskip())
      enddo
   endif
   if mensajes->(dbseek(str(titu,8),.f.))
      while mensajes->(!eof() .and. codigo==titu)
         if left(mensajes->mensaje,25)=="MONTO PARA CANCELAR TARJ:"
            aAdd(aDatos,{mensajes->fecha,val(substr(mensajes->mensaje,26)),mensajes->mensaje,mensajes->userid,ctod(""),0})
	 endif 
         mensajes->(dbskip())
      enddo
   endif
endif
if len(aDatos)>0
aDatos:= aSort(aDatos,,,{|x,y| x[1]<y[1]})
//ver si hay pagos 
if titu==nil
   //del credito
   cta_cte->(dbseek(cod+str(cre,10),.f.)) 
   while cta_cte->(!eof() .and. codop==cod .and. nrocred==cre)
      if cta_cte->codint==2
         xpos:= aScan(aDatos,{|x| x[1] > cta_cte->fecalt})
	 if xpos>1
	    aDatos[xpos-1,6]+= cta_cte->(haber-debe)
	 else
	    if xpos==0
  	       aDatos[len(aDatos),6]+= cta_cte->(haber-debe)
	    endif
	 endif	    
      endif
      cta_cte->(dbskip())
   enddo
else
   //de la tarjeta 
   cta_tarj->(dbseek(str(titu,8),.f.)) 
   while cta_tarj->(!eof() .and. titular==titu)
      if cta_tarj->codint==2
         xpos:= aScan(aDatos,{|x| x[1] > cta_tarj->fecmov})
	 if xpos>1
	    aDatos[xpos-1,6]+= cta_tarj->(haber-debe)
	 else
	    if xpos==0
  	       aDatos[len(aDatos),6]+= cta_tarj->(haber-debe)
	    endif
	 endif	    
      endif
      cta_tarj->(dbskip())
   enddo
   aj_tarj->(dbseek(str(titu,8),.f.)) 
   while aj_tarj->(!eof() .and. titular==titu)
      if aj_tarj->codint==2
         xpos:= aScan(aDatos,{|x| x[1] > aj_tarj->fecmov})
	 if xpos>1
	    aDatos[xpos-1,6]+= aj_tarj->(haber-debe)
	 else
	    if xpos==0
  	       aDatos[len(aDatos),6]+= aj_tarj->(haber-debe)
	    endif
	 endif	    
      endif
      aj_tarj->(dbskip())
   enddo
endif
for xpos:= 1 to len(aDatos)
   @ xr,xc say "|"+dtoc(aDatos[xpos,1])+"|"+str(aDatos[xpos,2],10,2)+"|"+n_whoami(aDatos[xpos,4])
   xr++
   if aDatos[xpos,6]>0
      @ xr,xc say "|  PAGO  |"+str(aDatos[xpos,6],10,2)+"|"
      xr++
   endif
endfor
endif
return

function cancelacon(cod,cre,titu)
local getlist:= {}
local impo:= 0
local fec:= ctod("")
local scr:= savescreen()
local xr
   if !n_Login()
      return
   endif
   if !Autorizado("EXTRASUP")
       //cuando no es matilde o el conta
       //solo ingresar el monto que se le dice a la persona
       //en los mensajes
      nRecu(5,5,20,75) 
      mostrarant(cod,cre,titu,7,6)
      @ 6,6 Say "Importe de Cancelacion:" Get impo Picture "9999999.99" valid impo>0
      read
      if lastkey()==13
          nromen:= actrecurso(61)
          mensajes->(ndbAppend())
          mensajes->id:= nromen
          mensajes->FECHA:= myDate()
	  if titu==nil
             mensajes->CODIGO:= mae_cred->codsolic
             mensajes->MENSAJE:= "MONTO PARA CANCELAR CRED: "+alltrim(STR(impo,10,2))
	  else
             mensajes->CODIGO:= titu
             mensajes->MENSAJE:= "MONTO PARA CANCELAR TARJ: "+alltrim(STR(impo,10,2))
	  endif     
          mensajes->userid:= n_UserId()
          mensajes->(ndbunlock())
          mensajes->(dbCommit())
      endif	  
      return
   endif
if titu==nil
   descauto->(dbsetorder(1))    
   if descauto->(dbseek(cod+str(cre,10),.f.,.t.))
      impo:= descauto->importe
      fec:= descauto->fecha
   endif
else
   descauto->(dbsetorder(2))    
   if descauto->(dbseek(titu,.f.,.t.))
      impo:= descauto->importe
      fec:= descauto->fecha
   endif
endif
nRecu(5,5,20,75)
mostrarant(cod,cre,titu,8,6)
@ 6,6 Say "Importe de Cancelacion:" Get impo Picture "9999999.99" valid impo>=0
@ 7,6 Say "Fecha tope:" Get fec valid fec>=mydate()
read
if lastkey()==13
   descauto->(ndbappend())
   if titu==nil
      descauto->codop:= cod
      descauto->nrocred:= cre
   else
      descauto->titular:= titu
   endif      
   descauto->fecha:= fec
   descauto->importe:= impo
   descauto->userid:= n_userid()
   descauto->fecalta:= mydate()
   descauto->hora:= time()
   descauto->(dbunlock())
   descauto->(dbcommit())
endif
descauto->(dbsetorder(1))    
restore screen from scr
return 

Procedure RSK(oldkey3,oldkey5,oldkey6,oldkey8,okaf8,oldkeyas,oldkey10,oldkey2,oldkey7)
SetKey(K_F2,oldKey2)
SetKey(K_F3,oldKey3)
SetKey(K_F5,oldKey5)
SetKey(K_F6,oldKey6)
SetKey(K_F8,oldKey8)
SetKey(K_F10,oldKey10)
SetKey(K_ALT_S,oldKeyas)
SetKey(K_ALT_F8,okaf8)
SetKey(K_F7,oldkey7)
return

Procedure AddMsg(aMsg,pcre)
   if mae_cred->propio$NOPROPIO
      do case
      case mae_cred->propio=="F"
         aAdd(aMsg,{"ATENCION","CREDITO DE FAMA RESIDUAL"})
      case mae_cred->propio=="N"
         aAdd(aMsg,{"ATENCION","CREDITO DE OTORGADO A "+Competencia})
      otherwise
         aAdd(aMsg,{"ATENCION","CREDITO NO PERTENECE A LA FIRMA"})
      endcase
   endif
   if pcre<>nil
      if infocob->(cmpReturn(_ultdni,,1,.f.))
         pv:= .t.
         While infoCob->(!Eof() .and. titular==_ultdni)
             aAdd(aMsg,{Mae_Cli->(cmpreturn(_ultdni,{|| alltrim(nombre)},1,.f.,.t.))+" esta en cobrador desde "+dtoc(infoCob->FecCob),;
                         Str(infoCob->codcob)+"-"+cobrador->(cmpReturn(infoCob->codcob,{|| nombre},1,.f.))})
             if infocob->dta=="D"
                aAdd(aMsg[len(aMsg)],"Informe solicitado: Domiciliario")
             endif
             if infocob->dta=="T"
                aAdd(aMsg[len(aMsg)],"Informe solicitado: Laboral")
             endif
             if !empty(AllTrim(infoCob->porque))
                aAdd(aMsg[len(aMsg)],"Motivo:"+ AllTrim(infoCob->porque))
             endif
             if !empty(AllTrim(infoCob->(informe1+informe2+informe3)))
                aAdd(aMsg[len(aMsg)],"Fecha del informe: "+dtoc(infoCob->fecinfo))
             endif
             if !empty(AllTrim(infoCob->informe1))
                aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe1))
             endif
             if !empty(AllTrim(infoCob->informe2))
                aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe2))
             endif
             if !empty(AllTrim(infoCob->informe3))
                aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe3))
             endif
             if !empty(AllTrim(infoCob->(informe1T+informe2T+informe3T)))
                aAdd(aMsg[len(aMsg)],"Fecha del informe laboral: "+dtoc(infoCob->fecinfoT))
             endif
             if !empty(AllTrim(infoCob->informe1T))
                aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe1T))
             endif
             if !empty(AllTrim(infoCob->informe2T))
                aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe2T))
             endif
             if !empty(AllTrim(infoCob->informe3T))
                aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe3T))
             endif
             pv:= .f.
             infoCob->(dbSkip())
         EndDo
      endif
   else
      if infocob->(cmpReturn(mae_Cred->codsolic,,1,.f.))
         pv:= .t.
         While infoCob->(!Eof() .and. titular==mae_cred->codsolic)
             aAdd(aMsg,{Mae_Cli->(cmpreturn(mae_cred->codsolic,{|| alltrim(nombre)},1,.f.,.t.))+" esta en cobrador desde "+dtoc(infoCob->FecCob),;
                         Str(infoCob->codcob)+"-"+cobrador->(cmpReturn(infoCob->codcob,{|| nombre},1,.f.))})
             if infocob->dta=="D"
                aAdd(aMsg[len(aMsg)],"Informe solicitado: Domiciliario")
             endif
             if infocob->dta=="T"
                aAdd(aMsg[len(aMsg)],"Informe solicitado: Laboral")
             endif
             if !empty(AllTrim(infoCob->porque))
                aAdd(aMsg[len(aMsg)],"Motivo:"+ AllTrim(infoCob->porque))
             endif
             if !empty(AllTrim(infoCob->informe1))
                aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe1))
             endif
             if !empty(AllTrim(infoCob->informe2))
                aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe2))
             endif
             if !empty(AllTrim(infoCob->informe3))
                aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe3))
             endif
             if !empty(AllTrim(infoCob->(informe1+informe2+informe3)))
                aAdd(aMsg[len(aMsg)],"Fecha del informe: "+dtoc(infoCob->fecinfo))
             endif
             if !empty(AllTrim(infoCob->informe1T))
                aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe1T))
             endif
             if !empty(AllTrim(infoCob->informe2T))
                aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe2T))
             endif
             if !empty(AllTrim(infoCob->informe3T))
                aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe3T))
             endif
             if !empty(AllTrim(infoCob->(informe1T+informe2T+informe3T)))
                aAdd(aMsg[len(aMsg)],"Fecha del informe laboral: "+dtoc(infoCob->fecinfoT))
             endif
             pv:= .f.
             infoCob->(dbSkip())
         EndDo
      endif
      if mae_Cred->codgara<>0 .and. infocob->(cmpReturn(mae_Cred->codgara,,1,.f.))
         pv:= .t.
         While infoCob->(!Eof() .and. titular==mae_cred->codgara)
             aAdd(aMsg,{Mae_Cli->(cmpreturn(mae_cred->codgara,{|| alltrim(nombre)},1,.f.,.t.))+" esta en cobrador desde "+dtoc(infoCob->FecCob),;
                         Str(infoCob->codcob)+"-"+cobrador->(cmpReturn(infoCob->codcob,{|| nombre},1,.f.))})
             if infocob->dta=="D"
                aAdd(aMsg[len(aMsg)],"Informe solicitado: Domiciliario")
             endif
             if infocob->dta=="T"
                aAdd(aMsg[len(aMsg)],"Informe solicitado: Laboral")
             endif
             if !empty(AllTrim(infoCob->porque))
                aAdd(aMsg[len(aMsg)],"Motivo:"+ AllTrim(infoCob->porque))
             endif
             if !empty(AllTrim(infoCob->informe1))
                aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe1))
             endif
             if !empty(AllTrim(infoCob->informe2))
                aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe2))
             endif
             if !empty(AllTrim(infoCob->informe3))
                aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe3))
             endif
             if !empty(AllTrim(infoCob->(informe1+informe2+informe3)))
                aAdd(aMsg[len(aMsg)],"Fecha del informe: "+dtoc(infoCob->fecinfo))
             endif
             if !empty(AllTrim(infoCob->informe1T))
                aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe1T))
             endif
             if !empty(AllTrim(infoCob->informe2T))
                aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe2T))
             endif
             if !empty(AllTrim(infoCob->informe3T))
                aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe3T))
             endif
             if !empty(AllTrim(infoCob->(informe1T+informe2T+informe3T)))
                aAdd(aMsg[len(aMsg)],"Fecha del informe laboral: "+dtoc(infoCob->fecinfoT))
             endif
             pv:= .f.
             infoCob->(dbSkip())
         EndDo
      endif
   endif
return

Function CtrlActaAbo()
local rta:= .f.
if str(statusacta(),1)$"12"
   if (caj_cred->abogado==30 .or. str(caj_cred->abogado,1)$"0456")
      rta:= .t.
   endif
endif
Return rta


***************************************
Procedure Recibo120()
local scr:= saveScreen()
local r1:= r2:= r3:= ""
local cod:= space(3)
local cre:= 0
local xdeuda
local xcuotas
local xvto
local xsaldo
local fup
local xtotpago
local auxpago
local xsupago
local xsalcta
local xrecibo
if !n_Login()
   Return
endif
while .t.
   nRecu(5,5,20,70)
   @ 07,06 Say "Codigo:      Crédito: "
   @ 07,14 Get Cod Picture "@!" Valid ayudaCred(@Cre,@Cod,1)
   @ 07,28 Get Cre Picture "9999999999" Valid ayudaCred(@Cre,@Cod,2)
   Read
   if LastKey()==27
      exit
   endif
   @ 08,06 Say mae_cli->(cmpreturn(mae_cred->codsolic,{|| nombre},1,.f.))
   if mae_cred->propio$NOPROPIO
      Error("Credito no es propio")
      Loop
   endif
   if !cardolar->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
      Error("Carta no enviada")
      Loop
   endif
   if cardolar->deuda==0
      Error("Falta hacer el Acta")
      Loop
   endif
   //controlar saldo de carta en dolar
   xdeuda := cardolar->deuda
   xcuotas:= cardolar->cuotas
   xvto   := cardolar->vto
   xsaldo := cardolar->deuda
   fup:= ctod("")
   xtotpago:= 0
   cobdolar->(dbSetOrder(1))
   cobdolar->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
   while cobdolar->(!eof() .and. codop==mae_cred->codop .and. nrocred==mae_cred->nrocred)
      xsaldo-= cobdolar->total
      xtotpago+= cobdolar->total
      if cobdolar->fecha>=fup
         fup:= cobdolar->fecha
      endif
      cobdolar->(dbSkip())
   enddo
   xsaldo:= round(xsaldo,2)
   @ 09,06 Say "Deuda Inicial: "+str(xdeuda,10,2)
   @ 10,06 Say "       Cuotas: "+str(xcuotas,10,2)
   @ 11,06 Say " Importe Cta.: "+str(xdeuda/xcuotas,10,2)
   @ 12,06 Say " Total Pagado: "+str(xtotpago,10,2)
   @ 13,06 Say "Fecha Ul.Pago: "+dtoc(fup)
   @ 14,06 Say " Saldo al Dia: "+str(xsaldo,10,2)
   if xsaldo<=0
      Error("Acta de Credito ya cancelada")
      Loop
   endif
   auxpago:= xtotpago
   xsupago:= 0
   For i:= 1 to xcuotas
      xsalcta:= round(xdeuda/xcuotas,2)
      if auxpago>xsalcta
         auxpago-=xsalcta
         xsalcta:= 0
      else
         xsalcta-= auxpago
         auxpago:= 0
      endif
      if xsupago==0
         xsupago:= xsalcta
      endif
      @ 14+i,06 Say "Cuota Nº: "+str(i,2)+;
                    " $"+str(xdeuda/xcuotas,10,2)+;
                    " Vto."+dtoc(xvto)+;
                    " Saldo:"+str(xsalcta,10,2)
      xvto:= incmonth(xvto,1)
   EndFor
   xsupago:= round(xsupago,2)
   @ 14+i,6 Say "Su pago:" Get xsupago Picture "9999999.99" valid xsupago>0 .and. xsupago<=xsaldo
   read
   if lastkey()==27
      loop
   endif
   xtopebonos:= 0 //0.50
   //if cardolar->saldo==0 .and. cardolar->cotiza==1.2
   //   xtopebonos:= 1
   //endif
   aFP:= FormaPago(xsupago,0,.f.,.f.,.f.,0,.f.,0,.f.,0)
   if empty(aFP)
      Loop
   endif
   if confirm("confirma pago:",{"Si","No"})==1
      xrecibo:= ActRecurso(60)
      cobdolar->(ndbappend())
      cobdolar->codop  := mae_cred->codop
      cobdolar->nrocred:= mae_cred->nrocred
      cobdolar->fecha  := myDate()
      cobdolar->recibo := xrecibo
      cobdolar->total:= xsupago
      cobdolar->pesos:= aFP[3]
      cobdolar->bonos:= aFP[5]
      cobdolar->lecop:= aFP[14]
      cobdolar->dolar:= aFP[4]
      cobdolar->sucursal:= val(__GESUC)
      cobdolar->numtira:= prntira(aFP,strzero(xrecibo,8),myDate(),"REC.ACTAS.",,.t.)
      if round(xsaldo - xsupago,2) < 0.001
         if en_ajc(mae_cred->codop,mae_cred->nrocred)
            //ver si tiene saldo cero en cta_cte para pasar la cancelacion de extrajud
            auxsaldo:= 0
            cta_cte->(dbSetOrder(1))
            if cta_cte->(dbSeek(mae_cred->codop+str(mae_cred->nrocred,10),.f.))
               while cta_cte->(!Eof() .and. codop==mae_cred->codop .and. nrocred==mae_cred->nrocred)
                  auxsaldo+= cta_cte->(debe-haber)
                  cta_cte->(dbSkip())
               enddo
            endif
            auxsaldo:= round(auxsaldo,2)
            if round(auxsaldo,2)<=0.001
               //credito cancelado
               caj_cred->(nrlock())
               caj_cred->cancela:= myDate()
            endif
         endif
      endif
      GetNumLet(xsupago,2,75,75,75,'*',@r1,@r2,@r3,'La suma de Pesos: ')
      StartPrint(pFacturas,1)
      For copia:= 1 to 2
         ?
         ?
         ? nExpande(empresa)
         ? nNegrita("Préstamos personales")
         ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
         ? nComprime(direcc+" - "+telef)
         ?
         if copia==1
            ? nNegrita("                                              Original")
         else
            ? nNegrita("                                                Copia")
         endif
         ?
         ? "                                             Recibo Nº:",StrZero(xrecibo,8)
         ? "                                                 Fecha:",myDate()
         ?
         ? "Recibi de:",mae_cli->(cmpReturn(mae_cred->codsolic,{|| nombre+' -'+Str(codigo) },1,.f.))
         ? r1
         ? r2
         ? r3
         if round(xsaldo - xsupago,2) >= 0.001
            ? "que ser  aplicado al pago a cuenta en concepto de Actualizaci¢n  por  Dife-"
            ? "rencia de Cambio de acuerdo acta suscripta credito nø:",alltrim(mae_cred->codop)+"/"+alltrim(str(mae_cred->nrocred))+" de fecha"
            ? cardolar->fecacta
         else
            ? "que ser  aplicado al pago total en concepto de Actualizaci¢n por Diferencia"
            ? "de Cambio de acuerdo acta suscripta credito nø:",alltrim(mae_cred->codop)+"/"+alltrim(str(mae_cred->nrocred))+" de fecha",cardolar->fecacta
         endif
         ?
         ? "                         Saldo anterior:",Str(xsaldo,10,2)
         ? "                                   Pago:",Str(xsupago,10,2)
         ? "                           Saldo actual:",Str(xsaldo-xsupago,10,2)
         ?
         ?
         ? "      Tira Nø:",str(cobdolar->numtira)
         ?
         ?
         ? "                                       -----------------"
         ? "                                         Por Facil S.A."
         Eject
      endfor
      EndPrint()

      dbunlockall()
      dbcommitall()

   endif
Enddo
restore Screen From scr
Return

Procedure AnulaHono()
if !n_Login()
   Return
endif
if !Autorizado({"SUPER","SUPLENTE"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   return
endif
while .t.
   xrec:= 0
   nRecu(5,5,20,70)
   @ 07,06 Say "Recibo:" Get xrec Picture "99999999" valid xrec > 0
   Read
   if LastKey()==27
      exit
   endif
   xrow:= 8
   xcol:= 6
   encontrado:= .f.
   honocred->(dbSetOrder(3))
   honocred->(dbSeek(dtos(myDate()),.f.))
   while honocred->(!Eof() .and. fecpago==myDate())
      if honocred->reciboh == xrec
         encontrado:= .t.
         @ xrow,xcol Say "Cred:"+honocred->codop+str(honocred->nrocred)+" $"+str(honocred->monto,10,2)
         xrow++
         if xrow==20
            xrow:= 8
            xcol+= 32
         endif
      endif
      honocred->(dbSkip())
   enddo
   if encontrado
      if confirm("Confirma Anulacion",{"No","Si"})==2
         honocred->(dbSetOrder(3))
         honocred->(dbSeek(dtos(myDate()),.f.))
         while honocred->(!Eof() .and. fecpago==myDate())
            if honocred->reciboh == xrec
               honocred->(nrlock())
               if en_ajc(honocred->codop,honocred->nrocred)
                  caj_cred->(nRLock())
                  replace caj_cred->cancela with ctod('')
               endif
               honocred->(dbDelete())
            endif
            honocred->(dbSkip())
         enddo
         dbunlockall()
         dbCommitall()
         Error("Recibo Anulado")
      endif
   else
      Error("Recibo no es del dia","o recibo no registrado")
   endif
enddo
Return

Procedure CargaHono()
if !n_Login()
   Return
endif
while .t.
   cod:= "   "
   cre:= 0
   nRecu(5,5,20,70)
   @ 07,06 Say "Codigo:      Crédito: "
   @ 07,14 Get Cod Picture "@!" Valid ayudaCred(@Cre,@Cod,1)
   @ 07,28 Get Cre Picture "9999999999" Valid ayudaCred(@Cre,@Cod,2)
   Read
   if LastKey()==27
      exit
   endif
   @ 08,06 Say mae_cli->(cmpreturn(mae_cred->codsolic,{|| nombre},1,.f.))
   if mae_cred->propio$NOPROPIO
      Error("Credito no es propio")
      Loop
   endif
   if !en_ajc(mae_cred->codop,mae_cred->nrocred)
      Error("Credito no esta en accion judicial")
      Loop
   endif
   if caj_cred->abogado<>20
      Error("Credito no esta en abogado interno")
      Loop
   endif
   if !empty(caj_cred->cancela)
      Error("Credito esta cancelado")
      Loop
   endif
   if empty(caj_cred->fec2)
      Error("Credito no esta en juicio")
      Loop
   endif
   xfecpago:= ctod("")
   xobs:= space(40)
   xobs:= "A CUENTA DE CAPITAL      "
   xp:= xb:= xl:= xd:= 0
   @ 10,6 Say "Fecha Pago:" Get xFecPago
   @ 11,6 Say "     Pesos:" Get xP Picture "9999999.99"
   //@ 12,6 Say "     Bonos:" Get xB Picture "9999999.99"
   //@ 13,6 Say "     Lecop:" Get xL Picture "9999999.99"
   @ 13,6 Say "     Dolar:" Get xD Picture "9999999.99"
   @ 14,6 Say "Obs:" Get xobs Picture "@!"
   read
   if lastkey()==27
      loop
   endif

   honocred->(ndbAppend())
   replace honocred->reciboh with -1
   replace honocred->codop   with mae_cred->codop
   replace honocred->nrocred with mae_cred->nrocred
   replace honocred->fecPago with xfecpago
   replace honocred->Monto   with xp+xb+xl+xd
   replace honocred->Descu   with 0
   replace honocred->abogado with caj_Cred->abogado
   replace honocred->pesos   with xp
   replace honocred->dolar   with xd
   replace honocred->bonos   with xb
   replace honocred->lecop   with xl
   replace honocred->obs     with xobs
enddo
Return




Function ValidaBonos(montobono,montoEfect,tipocambio,cambio,redondea,montoBruto)
local rta:= .t.
//montoBono-=if(redondea,montoBono%5,0)
cambio:= round(montobono-(montobono*tipocambio),2)
montoEfect:= round(montoBruto-(montoBono-cambio),2)
rta := montobono>=0
if cambio>0
   //Error("Diferencia por tipo de cambio",Str(cambio,10,2))
endif
Return rta

Function modiCecor()
local Scr:= SaveScreen(),dRec:= Space(14),dFecha:= myDate()
Local aDatos:= {}, aIndices:= {},jcec:=xcec:= 0
local xtotp:= xtotd:= xtotb:= 0
local xabog
local xcanc
local xsald:= 0
local smora:= .f.
local esincob:= .f.
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   return
endif
nolog:= .f.
while .t.
   aDatos:= {}
   aIndices:= {}
   nRecu(5,2,23,77,"MODIFICACION DE FORMAS DE PAGO")
   @ 8,3 Say "Recibo:" Color nGetColor(6) Get dRec   Picture "@!" valid !empty(dRec)
   Read
   if LastKey()==27
      exit
   endif
   if !(rec_Fac->(dbSeek(dtos(dfecha)+drec,.f.)) .or. rec_dol->(cmpreturn(dtos(dfecha)+dRec,,1,.f.)))
      Error("Recibo no es del dia","o no existe")
      Loop
   endif
   xabog:= 0
   //
   if rec_dol->(cmpreturn(dtos(dFecha)+dRec,,1,.f.))
      rrrrrr:= 0
      while rec_dol->(!Eof() .and. fecha==dFecha .and. recibo==dRec)
         if rec_dol->total>0 .and. rec_dol->tomado==0
            rrrrrr:= rec_dol->(recno())
            exit
         endif
         rec_dol->(dbSkip())
      enddo
      if rrrrrr>0
         xtotp:= 0
         xtotd:= 0
         xtotb:= 0
         xtotp+= rec_dol->totp
         xtotd+= rec_dol->totd
         xtotb+= rec_dol->totb
         xtira:= rec_dol->numtira
         rec_dol->(nrlock())
         aFP:= FormaPago(0,xtotd,.f.,.f.,.f.,0,.f.,0,.f.,0.50,.t.)
         if !empty(aFP)
            replace rec_dol->pesos   with aFP[3]
            replace rec_dol->dolar   with aFP[4]
            replace rec_dol->bonos   with aFP[5]
            replace rec_dol->lecop   with aFP[14]
            replace rec_dol->difdxp  with aFP[10]
            replace rec_dol->difbxp  with aFP[11]
            replace rec_dol->userid  with n_UserID()
            replace rec_dol->numtira with prntira(aFP,rec_dol->recibo,rec_dol->fecha)
            auditor(n_UserID(),"CAMBIO TIRA: "+AllTrim(str(xtira,10))+" x "+AllTrim(str(rec_dol->numtira)),rec_dol->recibo,rec_dol->codop,rec_dol->nrocred,0)
            dbUnLockAll()
            dbCommitAll()
            Error("Tira Impresa Nº"+Str(rec_dol->numtira))
         endif
         Loop
      endif
   endif
   //
   if left(drec,2)$"B3B5"
      if !empty(rec_fac->codop)
         en_ajc(rec_fac->codop,rec_fac->nrocred)
         xabog:= caj_Cred->abogado
         xcanc:= !empty(caj_cred->cancela)
         esincob:= !empty(caj_cred->fec3)
      else
         en_ajt(rec_Fac->titular)
         xabog:= caj_tarj->abogado
         xcanc:= !empty(caj_tarj->cancela)
         esincob:= !empty(caj_tarj->fec3)
      endif
   else
      if !empty(rec_fac->codop)
         mae_cred->(cmpreturn(rec_fac->(codop+str(nrocred)),,3,.f.))
         xcanc:= mae_Cred->cuotadeu==0
      else
         cta_tarj->(dbSetOrder(1))
         cta_tarj->(dbSeek(str(rec_Fac->titular),.f.))
         while cta_tarj->(!Eof() .and. titular==rec_Fac->titular)
            xsald+= cta_tarj->(debe-haber)
            cta_tarj->(dbSkip())
         endDo
         xcanc:= round(xsald,2)<=0
      endif
   endif
   pagoanti:= 0
   acf:= {}
   ///////////////////////
   if !empty(rec_Fac->titular)
      tarjetas->(cmpReturn(rec_Fac->titular,,1,.f.))
      if left(drec,2)$"B3B5"
         en_ajt(rec_Fac->titular)
         if Str(caj_tarj->abogado,1)$"045"
            topet:= TopeBonos(rec_Fac->titular,@acf)
            pagoanti:= 0
            xsdia:= 0
            xdsdia:= 0
            tarje:= saldo_tarj(rec_fac->titular,,,,,,,,,,,,,,,,,,@xsdia,@xdsdia)
            xtotcobt:= 0
            cta_tarj->(dbSetOrder(3))
            cta_tarj->(dbSeek(drec,.f.))
            while cta_tarj->(!eof() .and. nrorec==drec)
               if cta_tarj->titular==rec_fac->titular
                  if cta_tarj->codint==2 .or. cta_tarj->codint==8
                     xtotcobt+= cta_tarj->(haber-debe)
                  endif
               endif
               cta_tarj->(dbSkip())
            enddo
            cta_tarj->(dbSetOrder(1))
            xsdia+= xtotcobt
            if xsdia<0
               pagoanti:= -xsdia
            endif
            pagores:= 0
            pagofut:= 0
            if xsdia>0
               //hay saldo de resumen
               if xtotcobt>xsdia
                  pagores:= xsdia
                  pagofut:= xtotcobt-pagores
               else
                  pagores:= xtotcobt
                  pagofut:= 0
               endif
            else
               //no hay saldo de resumen
               pagores:= 0
               pagofut:= xtotcobt
            endif
            //entonces tengo
            //en pagoanti el total pagado sobre compras futuras en pagos anteriores
            //en pagores el total de pago sobre el resumen
            //en pagofut el total de pago sobre compras futuras
            if pagofut>0
               //por el exedente ver la proporcion de bonos en el futuro
               pbonos:= 0
               ppesos:= 0
               if pagores>0
                  pbonos:= pagores*topet
                  ppesos:= pagores-pbonos
               endif
               auxipago:= pagofut+pagoanti
               for xq:= 1 to len(acf)
                  apb:= acf[xq,2]/(acf[xq,2]+acf[xq,3])
                  if auxipago<acf[xq,2]+acf[xq,3]
                     pbonos+= auxipago*(apb)
                     ppesos+= auxipago-(auxipago*(apb))
                     auxipago:= 0
                     exit
                  else
                     pbonos+= acf[xq,2]
                     ppesos+= acf[xq,3]
                     auxipago-= acf[xq,2]+acf[xq,3]
                  endif
               endfor
               if auxipago>0
                  pbonos+= auxipago/2
                  ppesos+= auxipago/2
               endif
               topet:= (pbonos/(ppesos+pbonos))
            endif
         else
            topet:= 1
         endif
      else
         topet:= TopeBonos(rec_Fac->titular,@acf)
         pagoanti:= 0
         xsdia:= 0
         xdsdia:= 0
         tarje:= saldo_tarj(rec_fac->titular,,,,,,,,,,,,,,,,,,@xsdia,@xdsdia)
         xtotcobt:= 0
         cta_tarj->(dbSetOrder(3))
         cta_tarj->(dbSeek(drec,.f.))
         while cta_tarj->(!eof() .and. nrorec==drec)
            if cta_tarj->titular==rec_fac->titular
               if cta_tarj->codint==2 .or. cta_tarj->codint==8
                  xtotcobt+= cta_tarj->(haber-debe)
               endif
            endif
            cta_tarj->(dbSkip())
         enddo
         cta_tarj->(dbSetOrder(1))
         xsdia+= xtotcobt
         if xsdia<0
            pagoanti:= -xsdia
         endif
         pagores:= 0
         pagofut:= 0
         if xsdia>0
            //hay saldo de resumen
            if xtotcobt>xsdia
               pagores:= xsdia
               pagofut:= xtotcobt-pagores
            else
               pagores:= xtotcobt
               pagofut:= 0
            endif
         else
            //no hay saldo de resumen
            pagores:= 0
            pagofut:= xtotcobt
         endif
         //entonces tengo
         //en pagoanti el total pagado sobre compras futuras en pagos anteriores
         //en pagores el total de pago sobre el resumen
         //en pagofut el total de pago sobre compras futuras
         if pagofut>0
            //por el exedente ver la proporcion de bonos en el futuro
            pbonos:= 0
            ppesos:= 0
            if pagores>0
               pbonos:= pagores*topet
               ppesos:= pagores-pbonos
            endif
            auxipago:= pagofut+pagoanti
            for xq:= 1 to len(acf)
               apb:= acf[xq,2]/(acf[xq,2]+acf[xq,3])
               if auxipago<acf[xq,2]+acf[xq,3]
                  pbonos+= auxipago*(apb)
                  ppesos+= auxipago-(auxipago*(apb))
                  auxipago:= 0
                  exit
               else
                  pbonos+= acf[xq,2]
                  ppesos+= acf[xq,3]
                  auxipago-= acf[xq,2]+acf[xq,3]
               endif
            endfor
            if auxipago>0
               pbonos+= auxipago/2
               ppesos+= auxipago/2
            endif
            topet:= (pbonos/(ppesos+pbonos))
         endif
      endif
   else
      topet:= nil
   endif
   if !empty(rec_Fac->codop)
      mae_cred->(cmpreturn(rec_fac->(codop+str(nrocred)),,3,.f.))
      Mae_Oper->(cmpReturn(rec_fac->codop,,1,.f.))
      if left(drec,2)$"B3B5"
         en_ajc(rec_fac->codop,rec_fac->nrocred)
         if !str(caj_cred->abogado,1)$"045"
            topeb:= 1
         else
            topeb:= 0
         endif
      else
         topeb:= 0
      endif
      if topeb==0
         do case
         case mae_oper->moneda==1
            if empty(mae_cred->cheque)
               topeb:= 0.50
            else
               IF AllTrim(mae_cred->cheque)<>"BONOS"
                  topeb:= 0
               else
                  topeb:= 1
               EndIf
            endif
         case mae_oper->moneda==2
            topeb:= 0
         case mae_oper->moneda==3
            topeb:= 1
         endcase
      endif
   else
      topeb:= nil
   endif
   ///////////////////////
   xtotalrec:= 0
   xtotp:= 0
   xtotd:= 0
   xtotb:= 0
   xrRF:= rec_fac->(recno())
   while rec_fac->(!Eof() .and. fecha==dfecha .and. recibo==drec)
      xtotp+= rec_fac->totp
      xtotd+= rec_fac->totd
      xtotb+= rec_fac->totb
      xtotalrec+= rec_fac->total
      rec_fac->(dbSkip())
   EndDo
   rec_Fac->(dbgoto(xrRF))

   do case
   case topet==nil .and. topeb==nil
      porcbonos:= 0
   case topet==nil
      porcbonos:= topeb
   case topeb==nil
      porcbonos:= topet
   case round(topeb,2)==round(topet,2)
      porcbonos:= topeb
   case round(topeb+topet,2) >= 2
      porcbonos:= 1
   case round(topeb+topet,2) <= 0
      porcbonos:= 0
   otherwise
      //busco el total cobrado y obtengo la proporcion
      pagoscred:= 0
      if !empty(rec_Fac->codop)
         cta_cte->(ordSetFocus(3))
         cta_cte->(cmpreturn(dRec,,3,.f.))
         while cta_cte->(!eof() .and. recibo==drec)
            if cta_cte->codint==2
               pagoscred+= cta_cte->(haber-debe)
            endif
            cta_cte->(dbSkip())
         enddo
         cta_cte->(ordSetFocus(1))
         pagostarj:= xtotalrec-pagoscred
         teb:= (pagostarj*topet)+(pagoscred*topeb)
         porcbonos:= (100 * teb / (xtotalrec))/100
      else
         porcbonos:= topet
      endif

   endcase

   if !(Str(xAbog,1)$"0456" .or. rangos(xAbog,20,40))
      xAbog:= 99
   endif
   moracpag->(dbSetOrder(3))
   if moracpag->(dbSeek(dtos(dfecha)+dRec,.f.))
      smora:= .t.
   endif
   moratpag->(dbSetOrder(3))
   if moratpag->(dbSeek(dtos(dfecha)+dRec,.f.))
      smora:= .t.
   endif
   smora:= .f.
   xtira:= rec_fac->numtira
   rec_fac->(nrlock())
   aFP:= FormaPago(xtotp,xtotd,left(drec,2)$"B3B5",xcanc,.f.,xabog,,xtotb,smora,porcbonos) //if(smora .or. esincob,1,porcbonos))
   if !empty(aFP)
      antval:= {rec_fac->pesos,rec_fac->dolar,rec_fac->bonos,rec_fac->lecop}
      replace rec_fac->pesos   with aFP[3]
      replace rec_fac->dolar   with aFP[4]
      replace rec_fac->bonos   with aFP[5]
      replace rec_fac->lecop   with aFP[14]
      replace rec_fac->difdxp  with aFP[10]
      replace rec_fac->difbxp  with aFP[11]
      if !nolog
         replace rec_fac->userid  with n_UserID()
         replace rec_fac->numtira with prntira(aFP,rec_fac->recibo,rec_fac->fecha)
      else
         prntira(aFP,rec_fac->recibo,rec_fac->fecha,"~",rec_fac->numtira)
         prueba->(ndbappend())
         prueba->recibo:= rec_fac->recibo
         prueba->fecha := rec_fac->fecha
         prueba->pesos := antval[1]
         prueba->dolar := antval[2]
         prueba->bonos := antval[3]
         prueba->lecop := antval[4]
         prueba->pesosnue := rec_fac->pesos
         prueba->dolarnue := rec_fac->dolar
         prueba->bonosnue := rec_fac->bonos
         prueba->lecopnue := rec_fac->lecop
      endif
      rec_fac->(dbSkip())
      while rec_fac->(!Eof() .and. fecha==dfecha .and. recibo==drec)
         rec_fac->(nrlock())
         replace rec_fac->pesos   with 0
         replace rec_fac->dolar   with 0
         replace rec_fac->bonos   with 0
         replace rec_fac->lecop   with 0
         replace rec_fac->difdxp  with 0
         replace rec_fac->difbxp  with 0
         replace rec_fac->userid  with n_UserID()
         rec_fac->(dbSkip())
      EndDo
      rec_Fac->(dbgoto(xrRF))
      if !nolog
         auditor(n_UserID(),"CAMBIO TIRA: "+AllTrim(str(xtira,10))+" x "+AllTrim(str(rec_fac->numtira)),rec_fac->recibo,rec_fac->codop,rec_Fac->nrocred,rec_Fac->titular)
      endif
      dbUnLockAll()
      dbCommitAll()
      if !nolog
         Error("Tira Impresa Nº"+Str(rec_fac->numtira))
      endif
   endif

EndDo
restore Screen From Scr
Return nil


Function numAuxi()
local xrec:= 0
while .t.
   @ 1,1 Say "Recibo:" Get xrec Picture "99999999" valid xrec>0
   read
   if lastkey()==27
      loop
   endif
   exit
enddo
return xrec



Function CambiaRecDol()
local srecibo:= Space(14)
local xok
while .t.
   nRecu(5,5,23,70)
   @ 6,6 Say "Recibo Nº" Get srecibo Picture "!9-99999999"
   read
   if lastkey()==27
      exit
   endif
   xok:= .f.
   xfec:= ctod('07/01/2002')
   while xfec<=myDate()
      if rec_fac->(dbSeek(dtos(xfec)+alltrim(srecibo),.f.))
         xok:= .t.
         exit
      endif
      xfec++
   enddo
   if xok
      dRec:= srecibo
      //tengo que anular el recibo y registrar como pago a cuenta
      //solo por el monto del credito
      rtarj:= cta_tarj->(cmpreturn(dRec,,3,.f.))
      rcred:= cta_cte->(cmpreturn(dRec,,3,.f.))
      nnRec:= SubStr(dRec,4)
      if Left(dRec,2)$"B3B5" .and. Val(nnRec)>0
         rjtar:= aj_tarj->(cmpReturn(dtos(xfec)+Str(Val(nnRec),10)+Str(val(substr(dRec,2,1)),2),,3,.f.))
         aj_tarj->(dbSetOrder(3))
      else
         rjtar:= .f.
      endif
      if !(rtarj .or. rcred .or. rjtar)
         Error("Recibo no registrado")
         Loop
      endif
      pagostarj:= gastostarj:= pagoscred:= gastoscred:= descuTarj:= 0
      descucred:= punicred:= 0
      titu:= 0
      xcod:= '   '
      credi:= 0
      fecrec:= xfec
      if rtarj
         //veo datos de tarjeta
         cta_tarj->(ordSetFocus(3))
         titu:= cta_tarj->titular
         while cta_tarj->(!eof() .and. nrorec==drec)
            if cta_Tarj->fecalt==fecrec
               do case
                  case cta_tarj->codint==2
                     pagostarj+= cta_tarj->(haber-debe)
                  case cta_tarj->codint==8
                     pagostarj+= cta_tarj->(haber-debe)
                     gastostarj+= cta_tarj->(haber-debe)
                  case cta_tarj->codint==12
                     descuTarj+= cta_tarj->(haber-debe)
               endcase
            endif
            cta_tarj->(dbSkip())
         enddo
         cta_tarj->(ordSetFocus(1))
      endif
      if rcred
         //veo datos de credito
         cta_cte->(ordSetFocus(3))
         xcod:= cta_cte->codop
         credi:= cta_cte->nrocred
         while cta_cte->(!eof() .and. recibo==drec)
            if cta_cte->fecalt==fecrec
               do case
                  case cta_cte->codint==2
                     pagoscred+= cta_cte->(haber-debe)
                  case cta_cte->codint==3
                     punicred+= cta_cte->(debe-haber)
                  case cta_cte->codint==4
                     descucred+= cta_cte->(haber-debe)
                  case cta_cte->codint==5
                     gastoscred+= cta_cte->(debe-haber)
               endcase
            endif
            cta_cte->(dbSkip())
         enddo
         cta_cte->(ordSetFocus(1))
      endif
      if rjtar
         xpagos:= 0
         xrr:= aj_tarj->(RecNo())
         While aj_tarj->(!Eof() .and. recibo==val(nnRec) .and. sucursal==val(substr(dRec,2,1)))
            if aj_tarj->fecmov==xfec
               xpagos+= aj_tarj->haber
            endif
            aj_tarj->(dbSkip())
         endDo
         aj_tarj->(dbGoto(xrr))
         @ 13,11 Say "PAGO    -> "+Str(xpagos,10,2)
      else
         @ 12,11 Say "CREDITO -> "+xcod+'-'+allTrim(str(credi,10))
         @ 13,11 Say "         PAGO ->"+Str(pagosCred,10,2)
         @ 14,11 Say "   PUNITORIOS ->"+Str(puniCred,10,2)
         @ 15,11 Say "   DESCUENTOS ->"+Str(descuCred,10,2)
         @ 16,11 Say "       GASTOS ->"+Str(gastosCred,10,2)
         @ 17,11 Say "TARJETA -> " +str(titu,8)
         @ 18,11 Say "         PAGO ->"+Str(pagosTarj,10,2)
         @ 19,11 Say "       GASTOS ->"+Str(gastosTarj,10,2)
         @ 20,11 Say "   DESCUENTOS ->"+Str(descuTarj,10,2)
         @ 21,11 Say "TOTAL RECIBIDO ------->"+Str(pagosTarj+pagosCred,10,2)
         @ 22,11 Say "$"+str(rec_fac->pesos,10,2)+" bonos "+str(rec_fac->bonos,10,2)+" u$s"+str(rec_fac->dolar,10,2)
         if pagostarj+gastostarj+descutarj<>0
            Error("recibo con tarjeta")
            loop
         endif
      endif
      if Confirm("CAMBIA?",{"NO","SI"})==2
         Start_TTS()
         cta_cte->(cmpreturn(dRec,,3,.f.))
         impupago->(cmpreturn(dtos(fecrec)+dRec,,2,.f.))
         if rcred
            //borro datos de creditos
            aCredi:={}
            cta_cte->(ordSetFocus(3))
            while cta_cte->(!eof() .and. recibo==drec)
               if cta_Cte->fecalt==fecrec
                  xposi:=aScan(aCredi,{|x| x[1]==cta_cte->codop .and. x[2]==cta_cte->nrocred})
                  if xposi==0
                     aAdd(aCredi,{cta_Cte->codop,cta_cte->nrocred,0})
                     xposi:= len(aCredi)
                  endif
                  if cta_cte->codint==5
                     aCredi[xposi,3]+= cta_cte->(debe-haber)
                  endif
                  cta_cte->(nRLock())
                  aDR:= cta_cte->(getafield2())
                  cta_dol->(putafield2(aDR,1))
                  cta_cte->(dbDelete())
                  cta_cte->(ndbunlock())
                  cta_cte->(dbCommit())
               endif
               cta_cte->(dbSkip())
            enddo
            cta_cte->(ordSetFocus(1))
            impupago->(ordSetFocus(2))
            while impupago->(!eof() .and. recibo==drec .and. fecha==fecrec)
               impupago->(nRLock())
               impupago->(dbDelete())
               impupago->(ndbunlock())
               impupago->(dbCommit())
               impupago->(dbSkip())
            enddo
            impupago->(ordSetFocus(1))
            //reconstruyo cuotas adeudadas y
            //reconstruyo cartas en credito
            for xposi:= 1 to len(aCredi)
               xcodaux:= aCredi[xposi,1]
               crediaux:= aCredi[xposi,2]
               if mae_cred->(cmpReturn(xcodaux+Str(CrediAux,10),,3,.f.))
                  Mae_Oper->(cmpReturn(xcodaux,,1,.f.))
                  mae_cred->(nRLock())
                  Replace mae_cred->Gastos with mae_Cred->Gastos+aCredi[xposi,3]
                  mae_cred->(ndbunlock())
                  mae_Cred->(dbCommit())
                  cuotasAdeuCtrl:= 0
                  For I:= 1 To Mae_Cred->Cuotas
                      saldcuot:= Round(SaldoCuota(I)*(1+Punitorios(I,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,mae_oper->TasaInt/30))),2)
                      if abs(saldCuot)>=0.01
                         cuotasAdeuCtrl++
                      endif
                  EndFor
                  mae_cred->(nRLock())
                  Replace mae_cred->cuotAdeu  with cuotasAdeuCtrl
                  mae_cred->(ndbunlock())
                  mae_cred->(dbCommit())
               endif
               if en_ajc(xcodaux,CrediAux)
                  caj_cred->(nRLock())
                  replace caj_cred->cancela with ctod('')
                  caj_cred->(ndbunlock())
                  caj_cred->(dbCommit())
               endif
            endfor
            morapag->(dbSetOrder(3))
            morapag->(dbSeek(dtos(fecrec)+dRec,.f.))
            while morapag->(!Eof() .and. Recibo==dRec .and. FecPago==fecrec)
               morapag->(nRLock())
               morapag->(dbDelete())
               morapag->(ndbunlock())
               morapag->(dbCommit())
               morapag->(dbSkip())
            enddo
            moracpag->(dbSetOrder(3))
            moracpag->(dbSeek(dtos(fecrec)+dRec,.f.))
            while moracpag->(!Eof() .and. Recibo==dRec .and. FecPago==fecrec)
               moracpag->(nRLock())
               moracpag->(dbDelete())
               moracpag->(ndbunlock())
               moracpag->(dbCommit())
               moracpag->(dbSkip())
            enddo
            moracpag->(dbSetOrder(1))
         endif
         rec_dol->(ndbAppend())
         replace rec_dol->codop   with rec_fac->codop
         replace rec_dol->nrocred with rec_fac->nrocred
         replace rec_dol->recibo  with rec_fac->recibo
         replace rec_dol->fecha   with rec_fac->fecha
         replace rec_dol->total   with rec_fac->totd*1.4
         replace rec_dol->totp    with rec_fac->totp
         replace rec_dol->totd    with rec_fac->totd*1.4
         replace rec_dol->totb    with rec_fac->totb
         replace rec_dol->pesos   with rec_fac->pesos
         replace rec_dol->dolar   with rec_fac->dolar
         replace rec_dol->bonos   with rec_fac->bonos
         replace rec_dol->numtira with rec_fac->numtira
         //
         rec_Fac->(dbSeek(dtos(fecrec)+drec,.f.))
         while rec_fac->(!Eof() .and. fecha==fecrec .and. recibo==drec)
            rec_fac->(nrLock())
            rec_fac->(dbDelete())
            rec_fac->(ndbunlock())
            rec_fac->(dbCommit())
            rec_fac->(dbSkip())
         EndDo
         End_TTS()
      endif

   else
      Error("Recibo no existe")
   endif
enddo

Function VerCam()
Local scr:= saveScreen()
Local getlist:= {}
Local xBonos:= 0
Local xDolar:= 0

cotVDXP:= 0
cotCDXP:= 0
cotVBXP:= 0
cotCBXP:= 0
cotVDXB:= 0
cotCDXB:= 0
while .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "BONOS..:" Get xBonos Picture "9999999.99"
   @ 7,6 Say "DOLARES:" Get xDolar Picture "9999999.99"
   read
   if lastkey()==27
      exit
   endif
   cotVBXP:= cambio->V_BXP50
   cotCBXP:= cambio->C_BXP50
   @ 6,40 Say "B x D: "+str(cambio(xBonos,"DXB","-","V",.f.,0,.t.),10,2)
   @ 7,40 Say "B x P: "+str(cambio(xBonos,"BXP","+","V",.f.,0),10,2)
   @ 8,40 Say "D x P: "+str(cambio(xDolar,"DXP","+","V",.f.,0),10,2)
   @ 9,40 Say "D x B: "+str(cambio(xDolar,"DXB","+","C",.f.,0),10,2)
   cotVBXP:= 0
   cotCBXP:= 0
   nInkey(0)
enddo
Restore Screen From Scr
Return

Procedure DistCapInt()
Local scr:= saveScreen()
Local pos
Local aCapi
Local aInte
Local xctatope
Local xVto
Local cod:= space(3)
Local cre:= 0
While .t.
   nRecu(5,5,10,70)
   @ 6,6 Say " Codigo:" Get Cod Picture "@!" Valid ayudaCred(@Cre,@Cod,1)
   @ 7,6 Say "Credito:" Get Cre Picture "9999999999" Valid ayudaCred(@Cre,@Cod,2)
   Read
   if LastKey()==27
      exit
   endif
   aCapi:= {}
   aInte:= {}
   StartPrn(,1)
   if en_ajc(mae_cred->codop,mae_cred->nrocred)
      ? "Credito en Legales"
   endif
   ? "Cliente:",Mae_Cli->(cmpreturn(Mae_cred->codsolic,{|| str(codigo)+' '+left(nombre,30)},1,.f.))
   ? "Fecha de Otorgamiento:",Mae_Cred->FecAlta
   ? "Importe de Cuota:",Mae_Cred->ImpCuota
   ? "Cantidad de Cuotas:",Mae_Cred->Cuotas
   ? "Fecha Primer Vencimiento:",Mae_Cred->FecVto
   ? "Capital Otorgado:",Mae_Cred->Capital
   ? "Distribucion de Capital e Interes"
   ? "CT   VTO.      CAPITAL    INTERES"
   For pos:= 1 to mae_cred->cuotas
      aAdd(aCapi,0)
      aAdd(aInte,0)
   EndFor
   if mae_cred->coddev>0
      do case
      case mae_cred->coddev==1
         xctatope:= 2
      case mae_cred->coddev==2
         xctatope:= 3
      case mae_cred->coddev==3
         xctatope:= 4
      case mae_cred->coddev==4
         xctatope:= 7
      endcase
      For pos:= 1 to xctatope
          aCapi[pos]:= round(mae_cred->impCuota,2)
          aInte[pos]:= 0
      endFor
      xcapiaux:= mae_cred->((capital-(impcuota*xctatope))/(cuotas-xctatope))
      For pos:= xctatope+1 to mae_cred->cuotas
          aCapi[pos]:= round(xcapiaux,2)
          aInte[pos]:= round(mae_cred->(impCuota-xcapiaux),2)
      endFor
   else
      For pos:= 1 to mae_cred->cuotas
          aCapi[pos]:= round(mae_cred->(capital/cuotas),2)
          aInte[pos]:= round(mae_cred->(impCuota-(capital/cuotas)),2)
      endFor
   endif
   xvto:= Mae_Cred->FecVto
   For pos:= 1 to mae_cred->cuotas
      ? str(pos,2),xvto,Str(aCapi[pos],10,2),Str(aInte[pos],10,2)
      xvto:= incmonth(xvto,1)
   EndFor
   Eject
   EndPrn()
enddo
Restore Screen From Scr
Return

Function statusacta(xsaldoacta,fup)
   local rta:= 0
   local xdeuda
   local xcuotas
   local xvto
   local xsaldo
   local xtotpago
   local auxpago
   local i
   local xsalcta
   fup:= ctod("")
   xsaldoacta:= 0
   if cardolar->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
      if cardolar->deuda>0
         //controlar saldo de carta en dolar
         xsaldoacta := cardolar->deuda
         cobdolar->(dbSetOrder(1))
         cobdolar->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
         while cobdolar->(!eof() .and. codop==mae_cred->codop .and. nrocred==mae_cred->nrocred)
            if cobdolar->fecha>=fup
               fup:= cobdolar->fecha
            endif
            xsaldoacta-= cobdolar->total
            cobdolar->(dbSkip())
         enddo
         xsaldoacta:= round(xsaldoacta,2)
         if xsaldoacta<=0
            rta:= 3 //acta cancelada
         else
            rta:= 2 //acta sin cancelar
         endif
      else
         rta:= 1 //con acta sin firmar
      endif
   else
      rta:= 0 //sin acta
   endif
   return rta

Function verActaCred(lprinter,aMSG)
   local rta:= 0
   local xdeuda
   local xcuotas
   local xvto
   local xsaldo
   local fup
   local xtotpago
   local auxpago
   local i
   local xsalcta
   local scr:= saveScreen()
   ifnil(@lprinter,0)
   if cardolar->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
      if cardolar->deuda>0
         //controlar saldo de carta en dolar
         xdeuda := cardolar->deuda
         xcuotas:= cardolar->cuotas
         xvto   := cardolar->vto
         xsaldo := cardolar->deuda
         fup:= ctod("")
         xtotpago:= 0
         cobdolar->(dbSetOrder(1))
         cobdolar->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
         while cobdolar->(!eof() .and. codop==mae_cred->codop .and. nrocred==mae_cred->nrocred)
            xsaldo-= cobdolar->total
            xtotpago+= cobdolar->total
            if cobdolar->fecha>=fup
               fup:= cobdolar->fecha
            endif
            cobdolar->(dbSkip())
         enddo
         do case
         case lprinter==0
            nRecu(8,5,22,60)
            @ 09,06 Say "Deuda Inicial: "+str(xdeuda,10,2)
            @ 10,06 Say "       Cuotas: "+str(xcuotas,10,2)
            @ 11,06 Say " Importe Cta.: "+str(xdeuda/xcuotas,10,2)
            @ 12,06 Say " Total Pagado: "+str(xtotpago,10,2)
            @ 13,06 Say "Fecha Ul.Pago: "+dtoc(fup)
            @ 14,06 Say " Saldo al Dia: "+str(xsaldo,10,2)
         case lprinter==1
            ? "-------------- Acta de Acuerdo de Dolares --------------"
            ? "    Deuda Inicial: "+str(xdeuda,10,2)
            ? "           Cuotas: "+str(xcuotas,10,2)
            ? "     Importe Cta.: "+str(xdeuda/xcuotas,10,2)
            ? "     Total Pagado: "+str(xtotpago,10,2)
            ? "    Fecha Ul.Pago: "+dtoc(fup)
            ? "     Saldo al Dia: "+str(xsaldo,10,2)
         case lprinter==2
            aAdd(aMsg,{"-------------- Acta de Acuerdo de Dolares --------------",;
                       "    Deuda Inicial: "+str(xdeuda,10,2),;
                       "           Cuotas: "+str(xcuotas,10,2),;
                       "     Importe Cta.: "+str(xdeuda/xcuotas,10,2),;
                       "     Total Pagado: "+str(xtotpago,10,2),;
                       "    Fecha Ul.Pago: "+dtoc(fup),;
                       "     Saldo al Dia: "+str(xsaldo,10,2)})
         endcase
         rta:= xsaldo
         auxpago:= xtotpago
         For i:= 1 to xcuotas
            xsalcta:= round(xdeuda/xcuotas,2)
            if auxpago>xsalcta
               auxpago-=xsalcta
               xsalcta:= 0
            else
               xsalcta-= auxpago
               auxpago:= 0
            endif
            do case
            case lprinter==0
               @ 14+i,06 Say "Cuota Nº: "+str(i,2)+;
                             " $"+str(xdeuda/xcuotas,10,2)+;
                             " Vto."+dtoc(xvto)+;
                             " Saldo:"+str(xsalcta,10,2)
            case lprinter==1
               ? "     Cuota Nº: "+str(i,2)+;
                 " $"+str(xdeuda/xcuotas,10,2)+;
                 " Vto."+dtoc(xvto)+;
                 " Saldo:"+str(xsalcta,10,2)
            case lprinter==2
               aAdd(aMsg[len(aMsg)],"     Cuota Nº: "+str(i,2)+;
                                    " $"+str(xdeuda/xcuotas,10,2)+;
                                    " Vto."+dtoc(xvto)+;
                                    " Saldo:"+str(xsalcta,10,2))
            endcase
            xvto:= incmonth(xvto,1)
         EndFor
         if lprinter==0
            nInkey(0)
         endif
      else
         do case
         case lprinter==0
            Error("Carta de Inivtacion por Creditos en dolar","Enviada el "+dtoc(cardolar->fecha)+" sin acta firmada.")
         case lprinter==1
            ? "Carta de Inivtacion por Creditos en dolar"
            ? "Enviada el "+dtoc(cardolar->fecha)+" sin acta firmada."
         case lprinter==2
            aAdd(aMsg,{"Carta de Inivtacion por Creditos en dolar",;
                       "Enviada el "+dtoc(cardolar->fecha)+" sin acta firmada."})
         endcase
      endif
   endif
   restore Screen From Scr
   return rta


Function ConsRec(cod,cre,xtitular,xprinter)
local xok:= .f.
local xtot:= 0
local xblo
local rta:= 0
if xtitular==nil
   rec_dol->(dbSetOrder(2))
   xok:= rec_dol->(dbSeek(cod+str(cre,10),.f.))
   xblo:= {|| rec_dol->(!Eof() .and. codop==cod .and. nrocred==cre)}
else
   rec_dol->(dbSetOrder(3))
   xok:= rec_dol->(dbSeek(str(xtitular,8),.f.))
   xblo:= {|| rec_dol->(!Eof() .and. titular==xtitular)}
endif

if xok
   if xprinter
      StartPrn(.t.)
   endif
   ? "--------------------------------------------------------"
   ? "  FECHA  RECIBO              TOTAL     TOMADO      SALDO"
   ? "--------------------------------------------------------"
   while eval(xblo)
      if rec_dol->total>0
         ? rec_dol->fecha,rec_dol->recibo,rec_dol->total,rec_dol->tomado,str(rec_dol->(total-tomado),10,2)
         xtot+= rec_dol->(total-tomado)
      endif
      rec_dol->(dbSkip())
   enddo
   ? "--------------------------------------------------------"
   ? "TOTAL:                                      ",str(xtot,10,2)
   ? "--------------------------------------------------------"
   rta:= xtot
   if xprinter
      Eject
      EndPrn()
   endif
endif
rec_dol->(dbSetOrder(1))
Return round(rta,2)

Procedure ReciboACta(cod,cre,xtitular,xtarj,dDni,abona,aFP,activ,smora)
local r1:= r2:= r3:= ''
local _numrec

   ifnil(@smora,.f.)
   if activ
      _numrec:= "B"+__GESUC+"-"+alltrim(str(actRecurso(if(val(__GESUC)==4,6,8))))
   else
      _numrec:= "B"+__LSUC+"-"+alltrim(str(actRecurso(if(val(__GESUC)==4,65,34))))
   endif

   num_de_tira:= prntira(aFP,_numrec,myDate())
   rec_dol->(ndbAppend())
   replace rec_dol->titular with xtitular
   replace rec_dol->codop   with cod
   replace rec_dol->nrocred with cre
   replace rec_dol->recibo  with _numrec
   replace rec_dol->fecha   with myDate()
   replace rec_dol->total   with abona
   replace rec_dol->totp    with aFP[1]
   replace rec_dol->totd    with aFP[2]
   replace rec_dol->totb    with aFP[13]
   replace rec_dol->pesos   with aFP[3]
   replace rec_dol->dolar   with aFP[4]
   replace rec_dol->bonos   with aFP[5]
   replace rec_dol->lecop   with aFP[14]
   replace rec_dol->numtira with num_de_tira
   if smora
      moracpag->(ndbAppend())
      replace moracpag->codop   with cod
      replace moracpag->nrocred with cre
      replace moracpag->fecPago with myDate()
      replace moracpag->Recibo  with _numrec
      replace moracpag->Monto   with abona
      replace moracpag->Descu   with 0
      moracpag->(ndbunlock())
   endif

   GetNumLet(abona,2,65,72,72,'*',@r1,@r2,@r3,'Pesos ')

   if activ
      StartPrint(pRecibos,0)
   else
      StartPrint(pRecLeg,0)
   endif
   SetPageL(51)
   copi:= 1
   For III:= 1 to copi
      ?
      ? Space(50),myDate(),'Nº:'+_numrec
      ?
      ?
      ?
      ? Space(12),mae_cli->(cmpReturn(dDni,{|| nombre+' -'+Str(codigo) },1,.f.))
      ? Space(9),r1
      ? Space(2),r2
      if xtarj==nil
         ?
         ? Space(30)
         ?? " A CUENTA DE",cod,str(cre)
      else
         ? Space(30)
         ?? " A CUENTA DE",xtarj
         ?
      endif
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ? "       ",Str(num_de_tira,10)
      ?
      ?? Space(61-pcol())
      ?? " $ "+Str(abona,10,2)
      ? nComprime("RECIBI PESOS POR DEUDA EN DOLARES DE ACUERDO LO REGLAMENTADO EN DECRETO 214/2002 ART.8.-")
      ? nComprime("SU DEUDA SERA PESIFICADA Y ACTUALIZADA SEGUN COEFICIENTE DE ESTABILIZACION DE REFERENCIA (CER).-")
      ? nComprime("DEJANDO CONSTANCIA QUE EL PRESENTE ES DE CARACTER MERAMENTE FORMAL Y AL SOLO EFECTO  DE  ADECUAR")
      ? nComprime("EL PAGO CON LAS EXIGENCIAS LEGALES VIGENTES; SIN PERJURIO DE LA REPETICION, COMPENSACION O MAYO-")
      ? nComprime("RES COSTOS QUE FACIL S.A. PODRA RECLAMAR AL DEUDOR Y ESTADO NACIONAL, EN RECLAMO DE LOS DAÑOS  Y")
      ? nComprime("PERJUICIOS QUE LA PESIFICACION CAUSA A LA FINANCIERA SIN REPARACION DE NINGUNA NATURALEZA.")
      ? nComprime("DENTRO DEL MARCO DE LA IMPREVISION CONTRACTUAL.-")
      Eject
   endFor
   EndPrint()
Return

Function prntira(aFP,rec,fec,tipoComp,rnum,lforce,quien,copias)
Local num:= 0
local fh
nolog:= .f.
ifnil(@lforce,.f.)
ifnil(@copias,1)
if tipocomp<>nil
   nolog:= left(tipocomp,1)=="~"
   if nolog
      tipoComp:= AllTrim(subStr(tipocomp,2))
   endif
   if empty(tipoComp)
      tipoComp:= "Recibo:"
   endif
endif
ifnil(@tipoComp,"Recibo:")
//if lforce .or. (!(aFP[1]==aFP[3] .and. aFP[2]==aFP[4]) .or. aFP[5]+aFP[14]<>0) cambiado el 27/6/2006
if lforce .or. !((aFP[1]+aFP[13])==aFP[3] .and. aFP[2]==aFP[4])
   dbcommitall()
   while file(__tiraaux)
   enddo
   fh:= fCreate(__tiraaux)
   if rnum==nil
      num:= actRecurso(55)
   else
      num:= rnum
   endif
   for cop:= 1 to copias
      if nolog
         fWrite(fh,"~Tira: "+Str(num,10)+""+chr(13)+chr(10))
      else
         fWrite(fh,"Tira: "+Str(num,10)+""+chr(13)+chr(10))
      endif
      fWrite(fh,"Caja Nro: "+Str(__caja,2)+""+chr(13)+chr(10))
      fWrite(fh,tipoComp+" "+Rec+" Fecha:"+dtoc(fec)+""+chr(13)+chr(10))
      if tipoComp$"^Recibo:^REC.HONO.^"
         fWrite(fh,"Pesos: "+Str(aFP[1],10,2)+""+chr(13)+chr(10))
         fWrite(fh,"Dolar: "+Str(aFP[2],10,2)+""+chr(13)+chr(10))
         //fWrite(fh,"Bonos: "+Str(aFP[13],10,2)+""+chr(13)+chr(10))
      endif
      fWrite(fh,"Pago en Pesos: "+Str(aFP[3],10,2)+""+chr(13)+chr(10))
      fWrite(fh,"Pago en Dolar: "+Str(aFP[4],10,2)+""+chr(13)+chr(10))
      //fWrite(fh,"Pago en Bonos: "+Str(aFP[5],10,2)+""+chr(13)+chr(10))
      //fWrite(fh,"Pago en Lecop: "+Str(aFP[14],10,2)+""+chr(13)+chr(10))
      if quien<>nil
         fWrite(fh,n_whoami(quien)+""+chr(13)+chr(10))
      endif
   endfor
   fClose(fh)
   frename(__tiraaux,__tira)
endif
Return num

Function ParaRenov()
local ca:= select()
local xok
select mae_cred
xok:= .f.
if propio$"S " .and. cuotadeu>0 .and. cuotadeu<=(cuotas/2)
   while .t.
      xdni := codsolic
      rdni := rdni(xdni)
      //xseven := moroso->(cmpreturn(rdni,,1,.f.))
      xsexo:= ""
      sevdni:= val(rdni(xdni,@xsexo))
      cantseven:= iSeven(sevdni,xsexo,,.t.)
      xseven:= cantseven[1]<0 .or. ((cantseven[1]-cantseven[3]) + (cantseven[2]-cantseven[4])>0)
      //no seven
      if xseven
         exit
      endif
      //ver si tiene tarjeta
      xtarjs:= tarjetas->(cmpreturn(xdni,,1,.f.))
      if xtarjs
         exit
      endif
      xej:= caj_cred->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
      if xej
         exit
      endif
      xmora:= GetMora()
      if xmora > 2
         exit
      endif
      xok:= .t.
      exit
   enddo
endif
if xok
   //Error("Credito en condiciones de renovar")
endif
select (ca)
Return

Procedure kesc()
keyboard chr(27)
return

Procedure prnHono(rechono,phono,thono,tirahono,deschono,abohono)
local r1:= r2:= r3:= ""
ifnil(@tirahono,0)
GetNumLet(phono,2,75,75,75,'*',@r1,@r2,@r3,'La suma de Pesos: ')
StartPrint(pLaser,1)
For copia:= 1 to 2
   if abohono==20
      ? nExpande("Dr. Elcar Jesus Godoy")
      ? nNegrita("Abogado - MP 1-31435")
      ? nNegrita("CUIT 20-24188137-8")
   else
      ? nExpande("Dr. Gonzalez Edgardo Alberto")
      ? nNegrita("Abogado - MP 1-31541")
      ? nNegrita("CUIT 20-20080586-1")
   endif
   ? nNegrita("IVA RESPONSABLE NO INSCRIPTO")
   ? nNegrita("Av Olmos 20 SubSuelo - Cba - Te: 4218991")
   ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
   if copia==1
      ? nNegrita("                                              Original")
   else
      ? nNegrita("                                                Copia")
   endif
   ?
   ? "                                             Recibo Nº:",StrZero(rechono,8)
   ? "                                                 Fecha:",myDate()
   ?
   ? "Recibi de:",mae_cli->(cmpReturn(mae_cred->codsolic,{|| nombre+' -'+Str(codigo) },1,.f.))
   ? r1
   ? r2
   ? r3
   if deschono>0
      ? "Descuento de Honorarios:",str(deschono,10,2)
   endif
   if thono - (phono+deschono) >= 0.01
      ? "que será aplicado al pago a cuenta en concepto de honorarios profesionales,"
      ? "por gestiones extrajudiciales del credito nº:",alltrim(mae_cred->codop)+"/"+alltrim(str(mae_cred->nrocred))
   else
      ? "que será aplicado al pago total en concepto de honorarios profesionales,"
      ? "por gestiones extrajudiciales del credito nº:",alltrim(mae_cred->codop)+"/"+alltrim(str(mae_cred->nrocred))
   endif
   ? "cuyo acreedor es FACIL S.A."
   ?
   ? "Saldo anterior de Honorarios:",Str(thono,10,2)
   ? "                        Pago:",Str(phono,10,2)
   if deschono>0
   ? "     Descuento de Honorarios:",str(deschono,10,2)
   endif
   ? "  Saldo actual de Honorarios:",Str(thono-(phono+deschono),10,2)
   ?
   ?
   ?
   if abohono==20
   ? "               ---------------------------------------------"
   ? "               Por Cuenta y Orden de Dr. Elcar Jesus Godoy." //"+Abogado->(cmpReturn(caj_cred->abogado,{|| Nombre},1,.f.))
   ? "                                       (Sello de Caja)"
   else
   ? "               --------------------------------------------------"
   ? "               Por Cuenta y Orden de Dr. Gonzalez Edgardo Alberto"
   ? "                                       (Sello de Caja)"
   endif
   ?
   ? "Abog Nº",abohono
   if tirahono>0
      ? "Tira Nº",alltrim(str(tirahono,10))
   endif
   Eject
endfor
EndPrint()
Return

Function valiAbo(abona,gasto,smora,stmora)
Local rta:= rangos(abona,-gasto,if(smora,stmora,nil))
if !rta
   if smora
      Error("El monto supera al saldo de la moratoria","ingrese clave de supervisor para continuar")
      if n_Login()
         if !Autorizado("EXTRASUP")
            Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
         else
            rta:= .t.
         endif
      endif
   endif
endif
return rta


Function vermsgcred(aMsg)
local i,j
if len(aMsg)>0
   BEEP_ERROR()
   BEEP_ERROR()
   BEEP_ERROR()
   BEEP_ERROR()
   StartPrn(.t.)
   ? rm("^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^",5,1,.t.)
   For i:= 1 to len(amsg)
      For j:= 1 to len(amsg[i])
         ? amsg[i,j]
      endfor
      ? rm("^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^",5,1,.t.)
   endfor
   EndPrn()
endif
Return

Function CtrlPuntual(abona,descu,tsaldo,beneficio,aDatos)
local i:= 0
local auxpago:= abona
local xic:= 0
local ben:= 0
if mae_oper->codop$"PPC*PPR*PP1*PP2*PP3*PP4"
   //veo cuantas cuotas estoy abonando y que descuento corresponde
   beneficio:= 0
   if !en_AJC(mae_cred->codop,mae_cred->nrocred)
     for i:= 1 to len(aDatos)
      if aDatos[I,6]>0 //cuota con saldo
         if auxpago>0.01
            if myDate()<=aDatos[I,2]
               ben:= round(mae_cred->impcuota*(mae_oper->descpunt/100),2)
	       if aDatos[i,6]<ben
	          ben:= aDatos[i,6]
	       endif
               xic:= aDatos[i,6]-ben
            else
               xic:= aDatos[i,6]
               ben:= 0
            endif
            if round(auxpago,2)>=round(xic,2)
               auxpago-= xic
               beneficio+= ben
            else
               exit
            endif
         else
            exit
         endif
      endif
     endfor
   endif
   descu:= beneficio
else
   if beneficio>0
      if abs(abona-(tsaldo-beneficio))<=0.01
         descu:= beneficio
         //abona-=descu
      else
         beneficio:= 0
      endif
   endif
endif
return .t.


Function SalvaReg()
local areg:= "",i
For i:= 1 to 255
    IF !EMPTY(ALIAS(I))
       areg+= left(ALIAS(I)+space(10),10)+Str((I)->(INDEXORD()),2)+Str((I)->(Recno()),8)
    ENDIF
ENDFOR
Return aReg

Function RestoreReg(areg)
local i,t:= len(areg)/20,a,r,o
for i:= 1 to t
   a:= substr(areg,(i*20)-20+ 1,10)
   o:= val(substr(areg,(i*20)-20+11, 2))
   r:= val(substr(areg,(i*20)-20+13, 8))
   &(a)->(dbSetOrder(o))
   &(a)->(dbGoto(r))
endfor
return

Function verCredito(xDni,Cre,Cod)
local lcred,crta,crta1,crta2,aStr:= {},cc:= {},scr:= saveScreen()
if xDni>0
   //ver creditos
   lcred:= ""
   crta:= .f.
   crta1:= mae_Cred->(cmpReturn(xDni,,1,.f.))
   // me fijo por garante
   crta2:= mae_Cred->(cmpReturn(xDni,,2,.f.))
   if crta1 .or. crta2
      //existen credito personales
      aAdd(aStr,PadR(mae_cli->(str(codigo)+'-'+left(nombre,30)+' >> CREDITOS <<'),75))
      if crta1
         mae_Cred->(cmpReturn(xDni,,1,.f.))
         mae_cred->(ordSetFocus(1))
         While mae_cred->(!Eof()) .and. mae_Cred->codSolic==xDni
            if en_ajc(mae_cred->codop,mae_cred->nrocred)
               if empty(caj_cred->cancela)
                  if !caj_cred->propio$nopropio
                     aAdd(aStr,PadR("Leg.S->"+mae_cred->codop+'-'+AllTrim(str(mae_cred->nrocred))+'- Cuotas:'+Str(mae_cred->cuotadeu)+'/'+Str(mae_cred->cuotas)+' $'+Str(mae_cred->impcuota)+' Mora:'+Str(GetMora(),3)+' 1er.Venc:'+dtoc(VencimCuot(PrimCuotAdeu())),75))
                     aAdd(cc,{mae_cred->codop,mae_Cred->nrocred})
                     crta:= .t.
                  endif
               endif
            else
               if mae_cred->cuotAdeu>0 .or. str(statusacta(),1)$"12"
                  if !mae_cred->propio$nopropio
                     aAdd(aStr,PadR("Sol. ->"+mae_cred->codop+'-'+AllTrim(str(mae_cred->nrocred))+'- Cuotas:'+Str(mae_cred->cuotadeu)+'/'+Str(mae_cred->cuotas)+' $'+Str(mae_cred->impcuota)+' Mora:'+Str(GetMora(),3)+' 1er.Venc:'+dtoc(VencimCuot(PrimCuotAdeu())),75))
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
            if en_ajc(mae_cred->codop,mae_cred->nrocred)
               if empty(caj_cred->cancela)
                  if !caj_cred->propio$nopropio
                     aAdd(aStr,PadR("Leg.G->"+mae_cred->codop+'-'+AllTrim(str(mae_cred->nrocred))+'- Cuotas:'+Str(mae_cred->cuotadeu)+'/'+Str(mae_cred->cuotas)+' $'+Str(mae_cred->impcuota)+' Mora:'+Str(GetMora(),3)+' 1er.Venc:'+dtoc(VencimCuot(PrimCuotAdeu())),75))
                     aAdd(cc,{mae_cred->codop,mae_Cred->nrocred})
                     crta:= .t.
                  endif
               endif
            else
               if mae_cred->cuotAdeu>0 .or. str(statusacta(),1)$"12"
                  if !mae_cred->propio$nopropio
                     aAdd(aStr,PadR("Gar. ->"+mae_cred->codop+'-'+AllTrim(str(mae_cred->nrocred))+'- Cuotas:'+Str(mae_cred->cuotadeu)+'/'+Str(mae_cred->cuotas)+' $'+Str(mae_cred->impcuota)+' Mora:'+Str(GetMora(),3)+' 1er.Venc:'+dtoc(VencimCuot(PrimCuotAdeu())),75))
                     aAdd(cc,{mae_cred->codop,mae_Cred->nrocred})
                     crta:= .t.
                  endif
               endif
            endif
            mae_Cred->(dbSkip())
         EndDo
      endif
      if crta
         nRecu(  5,2,min(6+len(aStr),maxrow()-1),3+Len(aStr[1]),aStr)
         Say("CREDITOS .....",5,7)
         if len(aStr)>2
            op:= aChoice(6,3,min(5+len(aStr),maxrow()-2),2+Len(aStr[1]),aStr,,,2)
         else
            op:= 2
         endif
         if op>1
            Cod:= cc[op-1,1]
            Cre:= cc[op-1,2]
         endif
      else
         if tarjetas->(cmpreturn(xdni,,1,.f.))
            Error("Cliente con tarjeta","Ver Tarjetas (F9)")
         else
            Error("Verificar cliente con F2")
         endif
      endif
   else
      if tarjetas->(cmpreturn(xdni,,1,.f.))
         Error("Cliente con tarjeta","Ver Tarjetas (F9)")
      else
         Error("Verificar cliente con F2")
      endif
   endif
endif
restore Screen From Scr
Return


Function cambiobono(maxbono,tope)
local okb:= setKey(K_ALT_B)
if !n_Login()
   setKey(K_ALT_B,okb)
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   setKey(K_ALT_B,okb)
   Return
endif
auditar:= .t.
maxbono:= tope
setKey(K_ALT_B,okb)
Return

Function PrintRecMut()
if !n_Login()
   Return
endif
if !Autorizado("SUPER")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
if Confirm("Confirma recibo de mutuales?",{"Si","No"})==1
   impupago->(dbSetOrder(2))
   if impupago->(dbSeek(Dtos(myDate())+'M'+__GESUC+'-0',.f.))
      _numrec:= ActRecurso(if(val(__GESUC)==1,6,8)) // tomo numerador de recibos 6-SUC1  8-SUC2
      //cambiar
      impupago->(dbSetOrder(2))
      while impupago->(dbSeek(Dtos(myDate())+'M'+__GESUC+'-0',.f.))
         impupago->(nrLock())
         replace impupago->recibo with 'B'+__GESUC+'-'+AllTrim(Str(_numrec,10))
         impupago->(ndbunlock())
         impupago->(dbCommit())
      endDo
      impupago->(dbSetOrder(1))
      cta_Cte->(dbSetOrder(3))
      while cta_Cte->(dbSeek('M'+__GESUC+'-0',.f.))
         cta_Cte->(nrLock())
         replace cta_Cte->recibo with 'B'+__GESUC+'-'+AllTrim(Str(_numrec,10))
         cta_Cte->(ndbunlock())
         cta_Cte->(dbCommit())
      endDo
      cta_Cte->(dbSetOrder(1))
      rec_fac->(dbSetOrder(1))
      while rec_fac->(dbSeek(Dtos(myDate())+'M'+__GESUC+'-0',.f.))
         rec_fac->(nrLock())
         replace rec_fac->recibo with 'B'+__GESUC+'-'+AllTrim(Str(_numrec,10))
         rec_fac->(ndbunlock())
         rec_fac->(dbCommit())
      endDo
      rec_fac->(dbSetOrder(1))
      promesas->(dbSetOrder(2))
      while promesas->(dbSeek(Dtos(myDate())+'M'+__GESUC+'-0',.f.))
         promesas->(nrLock())
         replace promesas->recibo with 'B'+__GESUC+'-'+AllTrim(Str(_numrec,10))
         promesas->(ndbunlock())
         promesas->(dbCommit())
      endDo
      promesas->(dbSetOrder(1))
      gastoscr->(dbSetOrder(1))  //  DTOS(FECHA)+CODOP+STR(NROCRED)
      gastoscr->(dbSeek(dtos(myDate()),.f.))
      while gastoscr->(!Eof() .and. fecha==myDate())
         if alltrim(gastoscr->recibo)=='M'+__LSUC+'-0' .and.  gastoscr->codigo==10
            gastoscr->(nrlock())
            gastoscr->recibo:= 'B'+__GESUC+'-'+AllTrim(Str(_numrec,10))
            gastoscr->(ndbunlock())
            gastoscr->(dbCommit())
         endif
         gastoscr->(dbSkip())
      enddo

      PrintMRecibo("B"+AllTrim(__GESUC)+"-"+AllTrim(Str(_numrec)))
   else
      impupago->(dbSetOrder(1))
      error("no hay nada para imprimir")
   endif
Endif
Return

Function NroRecibo(xabo)
Return Int(Val('9999999'+AllTrim(Str(xAbo,3))))


Function JPunitorios(t,xPagos,pGastos,xDeudaIni,fecupag,daup,xda,xfda,xuda,xfectope)
local rta:= 0,xCuotas:= 0,xSaldo:= 0,xCuotaImp:= 0
local apagos:= {}
local qgasto:= 0
local auxigto:= 0
local xdescauto:= 0
local xdescfecha:= ctod("")
local xdescfa:= ctod("")
ifnil(@xfectope,mydate())
xuda:= ""
if descauto->(dbseek(mae_cred->(codop+str(nrocred)),.f.))
   while descauto->(!eof() .and. codop==mae_cred->codop .and. nrocred==mae_cred->nrocred)    
    if descauto->fecalta<=xfectope
     if descauto->importe>0 .and. descauto->fecalta>=caj_cred->fec2 //despues de pasar a juicio
       xdescfecha:= descauto->fecha+10 //sumar 7 dias
       xdescauto:= descauto->importe
       xdescfa:= descauto->fecalta
       xuda:= descauto->userid
     endif   
    endif
    descauto->(dbskip())
   enddo
endif
daup:= 0
fecupag:= ctod("")
Gastoscr->(dbSetOrder(2))
if Gastoscr->(dbSeek(mae_cred->(codop+str(nroCred)),.f.))
   While Gastoscr->(!Eof() .and. codop==mae_cred->codop .and. nrocred==mae_Cred->nrocred)
     if gastoscr->fecha<=xfectope
      if gastoscr->codigo==10
         qgasto+= gastoscr->monto
      else
         auxigto+= gastoscr->monto
      endif
     endif 
     Gastoscr->(dbSkip())
   EndDo
endif
cta_cte->(dbSetOrder(1))
cta_Cte->(dbSeek(mae_cred->(codop+str(nroCred)),.f.))
while cta_cte->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)) .and. fecAlt<caj_cred->fec2)
  if cta_cte->fecalt<=xfectope
   if cta_Cte->Cuota>xCuotas
      xCuotas:= cta_Cte->Cuota
   endif
  endif 
  cta_cte->(dbSkip())
enddo
aPagos:= {}
xPagos:= 0
pGastos:= auxigto
while cta_cte->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)))
   if cta_cte->codint==2 .and. cta_cte->fecalt<=xfectope
      xPagos+= cta_cte->(haber-debe)
      aAdd(aPagos,{cta_cte->fecalt,cta_cte->(haber-debe)})
      if fecupag<cta_cte->fecalt
         fecupag:= cta_cte->fecalt
      endif
      if !empty(xdescfa)
         if cta_cte->fecalt>=xdescfa
	    xdescauto-= cta_cte->(haber-debe)
	 endif
      endif
   endif
   cta_cte->(dbSkip())
enddo
xdeudaini:= 0
if cardolar->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
   if cardolar->deudajud>0 .and. cardolar->fecha<=xfectope
      xDeudaini:= cardolar->deudajud
      rta:= 0 //por ahora va 0 de punitorios
      pgastos:= 30 //fijo 30 de gastos
   endif
endif
if xdeudaini==0
   if xCuotas>0
      xSaldo:= mae_Cred->ImpCuota
      cta_Cte->(dbSeek(mae_cred->(codop+str(nroCred))+Str(xCuotas,2),.f.))
      while cta_cte->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)) .and. fecAlt<caj_cred->fec2)
         if cta_cte->fecalt<=xfectope
            xSaldo+= cta_cte->(Debe-Haber)
	 endif
         cta_cte->(dbSkip())
      enddo
      if Round(xSaldo,2)<=0
         xCuotas++
      endif
      xCuotaImp:= mae_Cred->Cuotas-xCuotas+1
   else
      xCuotaImp:= mae_Cred->Cuotas
      xCuotas:= 1
   endif
   if xCuotaImp<=0
      xDeudaIni:= 0
      Rta:= 0
   else
      xDeudaIni:= mae_Cred->ImpCuota*xCuotaImp
      xfecini:= VencimCuot(xCuotas)
      sCap:= xDeudaIni
      sGas:= auxigto
      rta:= 0
      sInt:= 0
      xDias:= (caj_cred->fec2+90)-xFecIni
      auxpuni:= (sCap)*(t/30)*xDias
      sInt+= auxpuni
      rta+= auxpuni
      xFecIni:= (caj_cred->fec2+90)
      xdias:= 0
      for p:= 1 to len(aPagos)
	 auxipago:= aPagos[p,2]
	 if auxipago>0 .and. sGas>0
	    if sGas<auxipago
	       auxipago-= sGas
	       sGas:=0
	    else
	       sGas-= auxipago
	       auxipago:= 0
	    endif
	 endif
	
	 auxpuni:= 0
	 if auxipago > 0
            xdias:= aPagos[p,1]-xfecini
	    if xdias>0
               xFecini:= aPagos[p,1]
	    endif
            if sCap>0 .and. xDias>0
	       auxpuni:= (sCap)*(t/30)*xDias
               sInt+= auxpuni
               rta+= auxpuni
            endif
	
      	    if auxipago>0 .and. sInt>0
	       if sInt<auxipago
	          auxipago-= sInt
	          sInt:=0
	       else
	          sInt-= auxipago
	          auxipago:= 0
	       endif
	    endif

	    if auxipago>0 .and. sCap>0
	       if sCap<auxipago
	          auxipago-= sCap
	          sCap:=0
	       else
	          sCap-= auxipago
	          auxipago:= 0
	       endif
	    endif
	 endif
	
      endfor
      //sumar deuda hasta hoy
      if !empty(fecupag)
         daup:= round(rta,2)
      endif	

      xdias:= xfectope-xfecini
      if sCap>0 .and. xDias>0
         auxipuni:= (sCap)*(t/30)*xDias
         sInt+= auxipuni
         rta+= auxipuni
      endif

      rta:= round(rta,2)

   endif
endif
if !empty(xdescfecha)
   xfda:= xdescfecha
   xda:= xdescauto
else
   xfda:= ctod("")
   xda:= 0
endif
Return rta

Function vieJPunitorios(t,xPagos,pGastos,xDeudaIni,fecupag,daup)
local rta:= 0,xCuotas:= 0,xSaldo:= 0,xCuotaImp:= 0
local qgasto:= 0
local auxigto:= 0
daup:= 0
fecupag:= ctod("")
Gastoscr->(dbSetOrder(2))
if Gastoscr->(dbSeek(mae_cred->(codop+str(nroCred)),.f.))
   While Gastoscr->(!Eof() .and. codop==mae_cred->codop .and. nrocred==mae_Cred->nrocred)
      if gastoscr->codigo==10
         qgasto+= gastoscr->monto
      else
         auxigto+= gastoscr->monto
      endif
      Gastoscr->(dbSkip())
   EndDo
endif
cta_cte->(dbSetOrder(1))
cta_Cte->(dbSeek(mae_cred->(codop+str(nroCred)),.f.))
while cta_cte->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)) .and. fecAlt<caj_cred->fec2)
   if cta_Cte->Cuota>xCuotas
      xCuotas:= cta_Cte->Cuota
   endif
   cta_cte->(dbSkip())
enddo
xPagos:= 0
pGastos:= auxigto
while cta_cte->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)))
   if cta_cte->codint==2
      xPagos+= cta_cte->(haber-debe)
      if fecupag<cta_cte->fecalt
         fecupag:= cta_cte->fecalt
      endif
   endif
   cta_cte->(dbSkip())
enddo
xdeudaini:= 0
if cardolar->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
   if cardolar->deudajud>0
      xDeudaini:= cardolar->deudajud
      rta:= 0 //por ahora va 0 de punitorios
      pgastos:= 30 //fijo 30 de gastos
   endif
endif
if xdeudaini==0
   if xCuotas>0
      xSaldo:= mae_Cred->ImpCuota
      cta_Cte->(dbSeek(mae_cred->(codop+str(nroCred))+Str(xCuotas,2),.f.))
      while cta_cte->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)) .and. fecAlt<caj_cred->fec2)
         xSaldo+= cta_cte->(Debe-Haber)
         cta_cte->(dbSkip())
      enddo
      if Round(xSaldo,2)<=0
         xCuotas++
      endif
      xCuotaImp:= mae_Cred->Cuotas-xCuotas+1
   else
      xCuotaImp:= mae_Cred->Cuotas
      xCuotas:= 1
   endif
   if xCuotaImp<=0
      xDeudaIni:= 0
      Rta:= 0
   else
      if !empty(fecupag)
         xMeses:= LMesesPunit(VencimCuot(xCuotas),fecupag)
         daup:= (mae_Cred->ImpCuota*xCuotaImp)*t*xMeses
      endif	
      xMeses:= LMesesPunit(VencimCuot(xCuotas),mydate())
      rta:= (mae_Cred->ImpCuota*xCuotaImp)*t*xMeses
      xDeudaIni:= mae_Cred->ImpCuota*xCuotaImp
   endif
endif
Return rta

Function PrintRecibo(num_rec,pa,concer,cervu,aTeams,gascanant)
local aDatos:= {},x,dpagosTarj:= 0,pagosTarj:= 0,rr,sc
local dDni:= 0,xcred:= 0,xcod:= '   ',fecRec:= ctod('')
local r1:= r2:= r3:= '',xTarj:= '',tAbona,gastosTarj:= 0,xmoneda:= 'Pesos ',xMon:= ' $ '
local d1:= d2:= d3:= ''
local b1:= b2:= b3:= ''
local xp:= .f.
local xb:= .f.
local xd:= .f.
local xtotseg:= 0
local aseguro:= {}
local sseguro:= {}
ifnil(@concer,.t.)
ifnil(@cervu,.f.)
ifnil(@gascanant,0)
if cta_cte->(cmpReturn(Num_Rec,,3,.f.))
   // recibo de credito
   fecRec:= cta_cte->FecMov
   dDni:= cta_Cte->codigo
   xcred:= cta_cte->nrocred
   xcod:= cta_cte->codop
   xMoneda:= mae_oper->(cmpReturn(xcod,{|| if(moneda==2,'Dolares ',if(moneda==3,'Bonos ','Pesos '))},1,.f.))
   xMon   := mae_oper->(cmpReturn(xcod,{|| if(moneda==2,'USD ',if(moneda==3,'BON ',' $  '))},1,.f.))
   if !mae_cred->(cmpReturn(xCod+Str(xCred,10),,3,.f.))
      error("Error en indices (mae_cred)")
      Return nil
   endif
   cta_cte->(ordSetFocus(3))
   While cta_cte->(!Eof() .and. AllTrim(Recibo)==AllTrim(Num_Rec))
      if alltrim(cta_cte->userid)=="SEG"
	 if cta_cte->codint==5
            xtotseg+= cta_cte->debe
	    aAdd(aSeguro,{cta_cte->cuota,cta_cte->debe,0})
	 endif
      else
         x:= aScan(aDatos,{|x| x[1]==cta_cte->cuota})
         if x==0
            aAdd(aDatos,Array(9))
            rr:= cta_cte->(recno())
            sc:= Round(SaldoCuota(cta_cte->cuota,fecrec,Num_Rec),2)
            cta_cte->(ordSetFocus(3))
            cta_Cte->(dbGoto(rr))
            x:= len(aDatos)
            aDatos[x,1]:=cta_cte->cuota
	    if mae_oper->diavenc2==0
               aDatos[x,2]:=VencimCuot(cta_cte->cuota)
	    else
               aDatos[x,2]:=fstday(VencimCuot(cta_cte->cuota))+mae_oper->diavenc2-1 //vencimiento de cuota
            endif	      
            aDatos[x,3]:=mae_cred->impcuota //Importe de cuota
            aDatos[x,4]:=0 //Punitorios
            aDatos[x,5]:=0 //gastos
            aDatos[x,6]:=0 //Descuento
            aDatos[x,7]:=sc //Saldo
            aDatos[x,8]:=0 //Abonado
            aDatos[x,9]:=sc //Saldo Cuota
         endif
         do case
         case cta_cte->codint==2
            aDatos[x,8]+= cta_cte->Haber  //Pagos
            aDatos[x,7]+= cta_cte->Haber  //resto del saldo de cuota
         EndCase
      endif
      cta_cte->(dbSkip())
   EndDo
   cta_cte->(ordSetFocus(1))
   if xtotseg>0
      sseguro:= {"PAGO SEGURO:"}
      ssi:= 1
      for ss:= 1 to len(aSeguro)
          aSeguro[ss,3]:= Saldoseguro(aSeguro[ss,1])
          if aSeguro[ss,3]<=0.001
             sSeguro[ssi]+= " CUOTA "+alltrim(str(aSeguro[ss,1],2))+" $"+alltrim(str(aSeguro[ss,2],10,2))+","
          else
             sSeguro[ssi]+= " A CUENTA CUOTA "+alltrim(str(aSeguro[ss,1],2))+" $"+alltrim(str(aSeguro[ss,2],10,2))+","
          endif
	  if len(sSeguro[ssi])>=90
	     aAdd(sSeguro,"")
	     ssi++
	  endif
      endfor
      sSeguro[ssi]:= left(sSeguro[ssi],len(sSeguro[ssi])-1) //para quitar la ultima coma
      if len(sSeguro[ssi])>=90
         aAdd(sSeguro,"")
         ssi++
      endif
      sSeguro[ssi]+= ". TOTAL: $"+alltrim(str(xtotseg,10,2))+".-" 
   endif
   impuPago->(ordSetFocus(2))
   ImpuPago->(cmpReturn(DtoS(myDate())+AllTrim(Num_Rec),,2,.f.))
   While ImpuPago->(!Eof() .and. AllTrim(Recibo)==AllTrim(Num_Rec).and. Fecha==myDate())
      x:= aScan(aDatos,{|x| x[1]==ImpuPago->cuota})
      if x>0
         aDatos[x,4]+= ImpuPago->Punitorios  //Punitorios
         aDatos[x,6]+= ImpuPago->Descuentos  //Descuentos
         aDatos[x,5]+= ImpuPago->GastosRec   //Gastos
      endif
      ImpuPago->(dbSkip())
   EndDo
   for ss:= 1 to len(aSeguro)
      x:= aScan(aDatos,{|x| x[1]==aSeguro[ss,1]})
      if x>0
         aDatos[x,5]-= aSeguro[ss,2]
      endif
   endfor
   impuPago->(ordSetFocus(1))
   For x:= 9 to len(aDatos)
      aDatos[8,1]:= aDatos[x,1]
      aDatos[8,3]+= aDatos[x,3]
      aDatos[8,4]+= aDatos[x,4]
      aDatos[8,5]+= aDatos[x,5]
      aDatos[8,6]+= aDatos[x,6]
      aDatos[8,7]+= aDatos[x,7]
      aDatos[8,8]+= aDatos[x,8]
      aDatos[8,9]+= aDatos[x,9]

      aDatos[x,1]:=0
      aDatos[x,2]:=ctod('')
      aDatos[x,3]:=0
      aDatos[x,4]:=0
      aDatos[x,5]:=0
      aDatos[x,6]:=0
      aDatos[x,7]:=0
      aDatos[x,8]:=0
      aDatos[x,9]:=0
   EndFor
EndIf

if cta_tarj->(cmpReturn(Num_Rec,,3,.f.))
   dDni:= cta_tarj->titular
   fecRec:= cta_tarj->FecMov
   xTarj:= cta_tarj->ntarj
   //recibo de tarjetas
   cta_tarj->(ordSetFocus(3))
   dpagosTarj:= 0
   pagosTarj:= 0
   descuTarj:= 0
   While cta_tarj->(!Eof() .and. AllTrim(NroRec)==AllTrim(Num_Rec))
      do case
      case cta_tarj->codint==2
         if cta_Tarj->moneda=="D"
            dpagosTarj+= cta_tarj->haber
         else
            pagosTarj+= cta_tarj->haber
         endif
      case cta_tarj->codint==10
         if cta_Tarj->moneda=="D"
            dpagosTarj+= cta_tarj->haber
         else
            pagosTarj+= cta_tarj->haber
         endif
         gastosTarj+= cta_tarj->haber
      case cta_tarj->codint==12
         descuTarj+= cta_tarj->haber
      endcase
      cta_tarj->(dbSkip())
   EndDo
   cta_tarj->(ordSetFocus(1))
endif

if dDni==0
   Error("Error en numero de documento","o recibo no existe!","verifique")
   Return
endif
//calcular pAnti
//sumarlo de rec_dol


// calculo el total abonado
tAbona:= 0
For x:= 1 to len(aDatos)
   tAbona+= aDatos[x,8]
EndFor
tAbona+= PagosTarj+dPagosTarj+xtotseg
tAbona-= tAnticipo
tAbona:= Round(tAbona,2)

if val(subStr(num_rec,2,at('-',num_rec)-2))==4
   xrec:= getRecurso(6)
else
   xrec:= getRecurso(8)
endif

aMon:= GetMoneda(num_rec,fecrec) //{benpun,tp,td,fpp,fpd,fpb,tbolso,tb,fpbn}
         //tp     td      tb       fpd
if abs((aMon[2]+aMon[3]+aMon[8])-aMon[5])<= 0
   //es una cobranza en dolares
   xsinleyenda:= .t.
else
   xsinleyenda:= .f.
endif


if xcod$"^HD ^H1 ^"
   xB:= aMon[6]+aMon[9] <> 0
   xP:= aMon[4] <> 0
   xD:= aMon[5] <> 0
   GetNumLet(aMon[4],2,65,72,72,'*',@r1,@r2,@r3,'Pesos ')
   GetNumLet(aMon[5],2,65,72,72,'*',@d1,@d2,@d3,'Dolares ')
   GetNumLet(aMon[6]+aMon[9],2,65,72,72,'*',@b1,@b2,@b3,'Bonos ')
else
if !xsinleyenda
   if xrecendolar
      do case
      case xmoneda=='Pesos '
         if dPagosTarj<>0 .and. abs(dPagosTarj-aMon[5])<0.01
            xB:= .f.
            xP:= .f.
            xD:= .t.
            GetNumLet(tabona,2,65,72,72,'*',@d1,@d2,@d3,'Dolares ')
         else
            xB:= .f.
            xP:= tabona <> 0
            xD:= .f.
            GetNumLet(tabona,2,65,72,72,'*',@r1,@r2,@r3,'Pesos ')
         endif
      case xmoneda=='Bonos '
         xB:= tabona-(PagosTarj+dPagosTarj) <> 0
         xP:= PagosTarj+dPagosTarj <> 0
         xD:= .f.
         GetNumLet(tabona-(PagosTarj+dPagosTarj),2,65,72,72,'*',@b1,@b2,@b3,'Bonos ')
         GetNumLet(PagosTarj+dPagosTarj,2,65,72,72,'*',@r1,@r2,@r3,'Pesos ')
      otherwise
         /*
         xB:= .f.
         xP:= PagosTarj+dPagosTarj <> 0
         xD:= tabona-(PagosTarj+dPagosTarj) <> 0
         GetNumLet(PagosTarj+dPagosTarj,2,65,72,72,'*',@r1,@r2,@r3,'Pesos ')
         GetNumLet(tabona-(PagosTarj+dPagosTarj),2,65,72,72,'*',@d1,@d2,@d3,'Dolares ')
         */
         if concer
            if aMon[5]>0 .and. abs((aMon[2]+aMon[3]+aMon[8])-aMon[5])<=0.01
               xB:= .f.
               xP:= .f.
               xD:= .t.
               GetNumLet(tabona,2,65,72,72,'*',@d1,@d2,@d3,'Dolares ')
               xMon:= 'USD '
            else
               xB:= .f.
               xP:= tabona <> 0
               xD:= .f.
               GetNumLet(tabona,2,65,72,72,'*',@r1,@r2,@r3,'Pesos ')
               xMon:= ' $  '
            endif
         else
            xB:= .f.
            xP:= .f.
            xD:= .t.
            GetNumLet(tabona,2,65,72,72,'*',@d1,@d2,@d3,'Dolares ')
            xMon:= 'USD '
         endif
      endcase
   else
      //aca cambiar
      xP:= aMon[4] <> 0
      xD:= aMon[5] <> 0
      xB:= aMon[6]+aMon[9] <> 0
      GetNumLet(aMon[4],2,65,72,72,'*',@r1,@r2,@r3,'Pesos ')
      GetNumLet(aMon[5],2,65,72,72,'*',@d1,@d2,@d3,'Dolares ')
      GetNumLet(aMon[6]+aMon[9],2,65,72,72,'*',@b1,@b2,@b3,'Bonos ')
   endif
else
   //aca cambiar
   xP:= aMon[4] <> 0
   xD:= aMon[5] <> 0
   xB:= aMon[6]+aMon[9] <> 0
   GetNumLet(aMon[4],2,65,72,72,'*',@r1,@r2,@r3,'Pesos ')
   GetNumLet(aMon[5],2,65,72,72,'*',@d1,@d2,@d3,'Dolares ')
   GetNumLet(aMon[6]+aMon[9],2,65,72,72,'*',@b1,@b2,@b3,'Bonos ')
   do case
   case xP .and. !xD .and. !xB
      xMon:= " $  "
   case !xP .and. xD .and. !xB
      xMon:= "USD "
   case !xP .and. !xD .and. xB
      xMon:= "BON "
   otherwise
      xMon:= "    "
   endcase
endif
endif

if val(__GESUC)==1
   StartPrint(pRecibos,0)
else
   StartPrint(pRecibos,0)
endif
SetPageL(51)
copi:= 1
For III:= 1 to copi
   ?
   ? Space(50),fecRec,'Nº:'+num_rec
   ?
   ?
   ?
   ? Space(12),mae_cli->(cmpReturn(dDni,{|| nombre+' -'+Str(codigo) },1,.f.))
   do case
   case xP .and. xD .and. xB
      ? Space(9),r1
      ? "     mas",d1
      ? "     mas",b1
   case xP .and. xD
      ? Space(9),r1
      ? "     mas",d1
   case xP .and. xB
      ? Space(9),r1
      ? "     mas",b1
   case xD .and. xB
      ? Space(9),d1
      ? "     mas",b1
   case xP
      ? Space(9),r1
      ? Space(2),r2
   case xD
      ? Space(9),d1
      ? Space(2),d2
   case xB
      ? Space(9),b1
      ? Space(2),b2
   endcase
   if !Empty(pagosTarj) .or. !Empty(dpagosTarj)
      ? Space(30),xtarj
   else
      ?
   EndIf
   if !Empty(aDatos)
      ? Space(21),AllTrim(xCod)+'-'+AllTrim(Str(xCred))
   else
      ?
   endif
   ?
   if xcod$"^HD ^H1 ^"
      ? space(13),"Valores expresados en dolares."
   else
      ?
   endif      
   ?
   if xrecendolar
      if !xcod$"^HD ^H1 ^" .and. (!cervu .and. (!xsinleyenda .and. (dPagosTarj<>0 .or. (xmoneda=='Dolares ' .and. concer .and. !(aMon[5]>0 .and. abs(aMon[3]-aMon[5])<=0.01)))))
         x:= 8
         rec_pen->(ndbappend())
         rec_pen->fecha:= myDate()
         rec_pen->recibo:= num_rec
         rec_pen->(dbunlock())
         setcomp(.t.)
         ? 'RECIBO A CUENTA DEUDA EN DOLARES'
         setcomp(.f.)
      else
         if gascanant>0
           ? nNegrita("*** RECIBO POR CANCELACION DE CREDITO ***")
           ?
           x:= 2
         else
           For x:= 1 to min(len(aDatos),8)
            if Round(aDatos[x,9],2)<=0
               ? Space(1),Str(aDatos[x,1],2)+'/'+str(mae_cred->cuotas,2,0),;
                 aDatos[x,2],;
                 Str(aDatos[x,3], 8,2),;
                 Str(aDatos[x,4], 6,2),;
                 Str(aDatos[x,5], 6,2),;
                 Str(aDatos[x,6], 6,2),;
                 Str(aDatos[x,7], 8,2),;
                 Str(aDatos[x,8], 7,2),;
                 Str(aDatos[x,9],10,2)
            else
               ? Space(1),Str(aDatos[x,1],2)+'/'+str(mae_cred->cuotas,2,0),;
                 aDatos[x,2],;
                 "A CUENTA",;
                 Str(aDatos[x,4], 6,2),;
                 Str(aDatos[x,5], 6,2),;
                 Str(aDatos[x,6], 6,2),;
                 Str(aDatos[x,7], 8,2),;
                 Str(aDatos[x,8], 7,2),;
                 Str(aDatos[x,9],10,2)
            endif
            ?
           EndFor
         endif
      endif
   else
      x:= 1
   endif
   For x:= x to 8 // salto hasta el final de las cuotas
      ?
      ?
   EndFor
   if xrecendolar
      if tAnticipo<>0
         ? "    Imputacion de Anticipo a Cuenta:",str(tAnticipo,10,2)
      else
         ?
      endif
      seguro1:= space(105) //santa rosa 954 1c
      seguro2:= space(105)
      seguro3:= space(105)
      seguro4:= space(105)
      if xtotseg>0
         for ssi:= 1 to len(sSeguro)
            do case
	    case ssi==1
	       seguro1:= padr("    "+sSeguro[ssi],105)
	    case ssi==2
	       seguro2:= padr("    "+sSeguro[ssi],105)
	    case ssi==3
	       seguro3:= padr("    "+sSeguro[ssi],105)
	    case ssi==4
	       seguro4:= padr("    "+sSeguro[ssi],105)
	    endcase	    
         endfor
      endif
      if !Empty(pagosTarj) .or. !Empty(dpagosTarj)
         ?
         ? nComprime(seguro1)," ",Str(pagosTarj+dpagosTarj-gastosTarj,10,2)
         ? nComprime(seguro2)," ",Str(gastosTarj,10,2)
         ? nComprime(seguro3)," ",Str(descuTarj,10,2)
         ? nComprime(seguro4)," ",Str(dpagosTarj+pagosTarj,10,2)
      else
         ?
         ? nComprime(seguro1)
         ? nComprime(seguro2)
         ? nComprime(seguro3)
         ? nComprime(seguro4)
      EndIf
   else
      ?
      ?
      ?
      ?
      ?
      ?
   endif
   ?
   bcecor:= 0
   bdifcambio:= 0
   xdifcambio:= 0
   benpun:=0
   benpun:= aMon[1]
   ? "       ",Str(num_de_tira,10)
   if xrecendolar .and. !xcod$"^HD ^H1 ^"
      ?? Space(61-pcol())
      ?? xmon+Str(tAbona,10,2)
      if !xsinleyenda
         if dPagosTarj<>0
            ? nComprime("RECIBI PESOS POR DEUDA EN DOLARES DE ACUERDO LO REGLAMENTADO EN DECRETO 214/2002 ART.8.-")
            ? nComprime("DEJANDO CONSTANCIA QUE EL PRESENTE ES DE CARACTER MERAMENTE FORMAL Y AL SOLO EFECTO  DE  ADECUAR")
            ? nComprime("EL PAGO CON LAS EXIGENCIAS LEGALES VIGENTES; SIN PERJURIO DE LA REPETICION, COMPENSACION O MAYO-")
            ? nComprime("RES COSTOS QUE FACIL S.A. PODRA RECLAMAR AL DEUDOR Y ESTADO NACIONAL, EN RECLAMO DE LOS DAÑOS  Y")
            ? nComprime("PERJUICIOS QUE LA PESIFICACION CAUSA A LA FINANCIERA SIN REPARACION DE NINGUNA NATURALEZA.")
            ? nComprime("DENTRO DEL MARCO DE LA IMPREVISION CONTRACTUAL.-")
         else
            if xmoneda=='Dolares ' .and. concer .and. !(aMon[5]>0 .and. abs(aMon[3]-aMon[5])<=0.01)
               ? nComprime("RECIBI PESOS POR DEUDA EN DOLARES DE ACUERDO LO REGLAMENTADO EN DECRETO 214/2002 ART.8.-")
               ? nComprime("DEJANDO CONSTANCIA QUE EL PRESENTE ES DE CARACTER MERAMENTE FORMAL Y AL SOLO EFECTO  DE  ADECUAR")
               ? nComprime("EL PAGO CON LAS EXIGENCIAS LEGALES VIGENTES; SIN PERJURIO DE LA REPETICION, COMPENSACION O MAYO-")
               ? nComprime("RES COSTOS QUE FACIL S.A. PODRA RECLAMAR AL DEUDOR Y ESTADO NACIONAL, EN RECLAMO DE LOS DAÑOS  Y")
               ? nComprime("PERJUICIOS QUE LA PESIFICACION CAUSA A LA FINANCIERA SIN REPARACION DE NINGUNA NATURALEZA.")
               ? nComprime("DENTRO DEL MARCO DE LA IMPREVISION CONTRACTUAL.-")
            endif
         endif
      endif
   else
      ?? Space(63-pcol())
      ?? " $ "+Str(aMon[4],10,2)
      if aMon[5]<>0
         ? Space(45),"               U$D",Str(aMon[5],10,2)
      endif
      if aMon[6]+aMon[9]<>0
         ? Space(45),"               BON",Str(aMon[6]+aMon[9],10,2)
      endif
      if xcod$"^HD ^H1 ^"
         xcamdolar:= round(aMon[3]-aMon[5],2)
	 xcotdolar:= coti->cd
         if xcamdolar>0.01
	    ? nNegrita("       COTIZACION:"+alltrim(str(xcotdolar,10,4)))
	    ?? Space(63-pcol()),nNegrita("CREDITO EN DOLARES") 
            ? nNegrita("       CAMBIO: $"+(str(xcamdolar*xcotdolar,10,2))+" x "+(str(xcotdolar,7,4))+" = u$s"+(str(xcamdolar,10,2)))
         endif	    
	 ? nNegrita("       TOTAL DE U$S RECIBIDOS......... u$s"+(str(aMon[5],10,2)))
	 ? nNegrita("       TOTAL DE U$S ACREDITADOS....... u$s"+(str(aMon[3],10,2)))
      endif
   endif
   if mae_cred->PROPIO=='S' .and. !Empty(aDatos)
      setComp(.t.)
      ? '    EL IMPORTE PAGADO EN ESTE RECIBO, CORRESPONDE AL CREDITO DE REFE-'
      ? '    RENCIA, QUE FUERA CEDIDO A FAVOR DE FACIL S.A. POR FAMA S.R.L.'
      setComp(.f.)
   else
      if pa<>0
         setComp(.t.)
         ? '    EL PUNTAJE ACUMULADO PODRA SER CANJEADO POR UNO DE LOS PREMIOS'
         ? '    DETALLADOS EN EL CATALOGO. SU PUNTAJE ACUMULADO ES DE: '+alltrim(str(pa,10))+"."
         setComp(.f.)
      endif
   endif
   if len(aTeams)>0
      SetComp(.t.)
      sx:= ""
      sss:= "Equipos obtenidos: "
      for na:= 1 to len(aTeams)
	 do case 
	 case aTeams[na,2]==1
	    sx:= "1ero "+alltrim(aTeams[na,3])+", "
	 case aTeams[na,2]==2
	    sx:= "2do "+alltrim(aTeams[na,3])+", "
	 case aTeams[na,2]==3
	    sx:= "3ro "+alltrim(aTeams[na,3])+", "
	 case aTeams[na,2]==4
	    sx:= "4to "+alltrim(aTeams[na,3])+", "
	 otherwise
	    sx:= alltrim(str(aTeams[na,2]))+" "+alltrim(aTeams[na,3])
	 endcase
	 if len(sss)+len(sx)<=75
	    sss+= sx
	 else
	    ? sss
	    sss:= sx
	 endif
      endfor
      sss:= left(sss,len(sss)-2)+"."
      ? sss
      SetComp(.f.)
   endif
   if benpun<>0
      ? "    Devolucion por BENEFICIO PUNTUALIDAD  $",alltrim(Str(benpun,10,2))
   endif
   if xtotseg>0
      setcomp(.t.)
      for ssi:= 5 to len(sSeguro)
         ? "   ",sSeguro[ssi]
      endfor
      setcomp(.f.)
   endif
   Eject
endFor
EndPrint(num_rec)
if val(__GESUC)==1
   //PrnSemaforo("RECB1","VERDE")
Else
   //PrnSemaforo("RECB2","VERDE")
endif
Return nil

Function saldoseguro(c)
local rta:= 0
local rn:= cta_cte->(recno())
local or:= cta_cte->(indexord())
if mae_cred->seguro>0 .and. c<mae_cred->cuotas .and. mae_cred->cuotadeu>0
   rta:= mae_cred->seguro
   cta_cte->(dbsetorder(1))
   if cta_cte->(dbseek(mae_cred->(codop+str(nrocred))+str(c,2),.f.))
      while cta_cte->(!eof() .and. codop==mae_cred->codop .and. nrocred==mae_cred->nrocred .and. cuota==c)
         if alltrim(cta_cte->userid)=="SEG" .and. cta_cte->codint==2
            rta-= cta_cte->haber
	 endif
         cta_cte->(dbskip())
      enddo
   endif   
   cta_cte->(dbsetorder(or))
   cta_cte->(dbgoto(rn))
endif
return round(rta,2)

Function PrintRecIMP(num_rec,fecrec,xtarj,dDni,dImpAnt,dNroCup,dPorAnt,xctas,xImpCuota)

local r1:= r2:= r3:= ''
local d1:= d2:= d3:= ''
local b1:= b2:= b3:= ''
local xp:= .f.
local xb:= .f.
local xd:= .f.

   aMon:= GetMoneda(num_rec,fecrec) //{benpun,tp,td,fpp,fpd,fpb}

   xP:= aMon[4] <> 0
   xD:= aMon[5] <> 0
   xB:= aMon[6]+aMon[9] <> 0
   GetNumLet(aMon[4],2,65,72,72,'*',@r1,@r2,@r3,'Pesos ')
   GetNumLet(aMon[5],2,65,72,72,'*',@d1,@d2,@d3,'Dolares ')
   GetNumLet(aMon[6]+aMon[9],2,65,72,72,'*',@b1,@b2,@b3,'Bonos ')

   if val(__GESUC)==1
      //PrnSemaforo("RECB1","ROJO")
      StartPrint(pRecibos,0)
   else
      //PrnSemaforo("RECB2","ROJO")
      StartPrint(pRecibos,0)
   endif
   SetPageL(51)
   copi:= 1
   For III:= 1 to copi
      ?
      ? Space(50),fecRec,'Nº:'+num_rec
      ?
      ?
      ?
      ? Space(12),mae_cli->(cmpReturn(dDni,{|| nombre+' -'+Str(codigo) },1,.f.))
      do case
      case xP .and. xD .and. xB
         ? Space(9),r1
         ? "     mas",d1
         ? "     mas",b1
      case xP .and. xD
         ? Space(9),r1
         ? "     mas",d1
      case xP .and. xB
         ? Space(9),r1
         ? "     mas",b1
      case xD .and. xB
         ? Space(9),d1
         ? "     mas",b1
      case xP
         ? Space(9),r1
         ? Space(2),r2
      case xD
         ? Space(9),d1
         ? Space(2),d2
      case xB
         ? Space(9),b1
         ? Space(2),b2
      endcase
      ? Space(30),xtarj
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      ?
      bcecor:= 0
      bdifcambio:= 0
      xdifcambio:= 0
      benpun:=0
      benpun:= aMon[1]
      ? "       ",Str(num_de_tira,10)
      ?? Space(61-pcol())
      ?? " $ "+Str(aMon[4],10,2)
      if aMon[5]<>0
         ? Space(43),"               U$D",Str(aMon[5],10,2)
      else
         ?
      endif
      if aMon[6]+aMon[9]<>0
         ? Space(43),"               BON",Str(aMon[6]+aMon[9],10,2)
      endif
      if dPorAnt==100
         ? "      PAGO DE IMPUESTOS Y SERVICIOS CUPON Nº:",dNroCup
      else
         ? "      ANTICIPO DE IMPUESTOS Y SERVICIOS CUPON Nº:",dNroCup
         ? "      SALDO EN:",str(xctas,2),"CUOTAS DE $",Str(xImpCuota,10,2),"= $",Str(xImpCuota*xctas,10,2)
      endif
      Eject
   endFor
   EndPrint()
   if val(__GESUC)==1
      //PrnSemaforo("RECB1","VERDE")
   Else
      //PrnSemaforo("RECB2","VERDE")
   endif
Return nil


Function GetMoneda(nr,fr)
local rta:= 0
benpun:= 0
tp:= 0
td:= 0
tb:= 0
fpp:= 0
fpd:= 0
fpb:= 0
fpbn:= 0
tbolso:= 0
rec_Fac->(dbSeek(dtos(fr)+nr))
While rec_fac->(!Eof() .and. fecha==fr .and. alltrim(recibo)==alltrim(nr))
   tp+= rec_fac->totp
   td+= rec_fac->totd
   tb+= rec_fac->totb
   fpp+= rec_fac->pesos
   fpd+= rec_fac->dolar
   fpb+= rec_fac->bonos
   fpbn+= rec_fac->lecop
   tbolso+= rec_fac->bolso
   benpun+= rec_fac->benef
   rec_fac->(dbSkip())
EndDo
rec_dol->(dbSetOrder(1))
rec_dol->(dbSeek(dtos(fr)+nr))
While rec_dol->(!Eof() .and. fecha==fr .and. alltrim(recibo)==alltrim(nr))
   tp+= rec_dol->totp
   td+= rec_dol->totd
   tb+= rec_dol->totb
   fpp+= rec_dol->pesos
   fpd+= rec_dol->dolar
   fpb+= rec_dol->bonos
   fpbn+= rec_dol->lecop
   rec_dol->(dbSkip())
EndDo
Return {benpun,tp,td,fpp,fpd,fpb,tbolso,tb,fpbn}
 //         1   2 3   4    5 6    7      8   9

Function GetCecor(nr,fr,dc,bdc,bce,benpun)
local rta:= 0
benpun:= 0
bdc:= 0
bce:= 0
dc:= 0
rec_Fac->(dbSeek(dtos(fr)+nr))
While rec_fac->(!Eof() .and. fecha==fr .and. alltrim(recibo)==alltrim(nr))
   bce+= rec_fac->cecorb
   rta+= rec_fac->cecor
   dc+= rec_fac->difmoneda
   bdc+= rec_fac->difmonedab
   benpun+= rec_fac->benef
   rec_fac->(dbSkip())
EndDo
Return rta

***********************************
Function PrintMRecibo(num_rec)
local x,rr,sc
local xcred:= 0,xcod:= '   ',fecRec:= ctod('')
local r1:= r2:= r3:= '',tAbona:= 0,xmoneda:= 'Pesos ',tDescu:= 0
local xCredMin:= 0,xvtocta
if cta_cte->(cmpReturn(Num_Rec,,3,.f.))
   // recibo de credito
   xCredMin:= 0
   tAbona:= 0
   tDescu:= 0
   fecRec:= cta_cte->FecMov
   xcred:= cta_cte->nrocred
   xcod:= cta_cte->codop
   xMoneda:= mae_oper->(cmpReturn(xcod,{|| if(moneda!=2,'Pesos ','Dolares ')},1,.f.))
   if !mae_cred->(cmpReturn(xCod+Str(xCred,10),,3,.f.))
      error("Error en indices (mae_cred)")
      Return nil
   endif
   xvtocta:=VencimCuot(cta_cte->cuota) //vencimiento de cuota
   aCrediCob:= {}
   cta_cte->(ordSetFocus(3))
   While cta_cte->(!Eof() .and. AllTrim(Recibo)==AllTrim(Num_Rec))
      xCred:= cta_Cte->nrocred
      aposi:= aScan(aCrediCob,xCred)
      if aposi==0
         aAdd(aCrediCob,xCred)
      endif
      do case
      case cta_cte->codint==2
         tAbona+= cta_cte->haber
      EndCase
      cta_cte->(dbSkip())
   EndDo
   cta_cte->(ordSetFocus(1))
   impuPago->(ordSetFocus(2))
   ImpuPago->(cmpReturn(DtoS(myDate())+AllTrim(Num_Rec),,2,.f.))
   While ImpuPago->(!Eof() .and. AllTrim(Recibo)==AllTrim(Num_Rec).and. Fecha==myDate())
      tDescu+= ImpuPago->Descuentos  //Descuentos
      ImpuPago->(dbSkip())
   EndDo
   impuPago->(ordSetFocus(1))
Else
   Return
EndIf

aCrediCob:= aSort(aCrediCob,{|x,y| x>y})

strcredi1:= ""
strcredi2:= ""
xcredMin:= aCrediCob[1]
for aposi:= 2 to len(aCredicob)
   if aCrediCob[aposi-1]!=aCrediCob[aposi]-1
      if len(strcredi1)<50
         strcredi1+= "("+AllTrim(Str(xCredMin))+'/'+AllTrim(Str(aCrediCob[aposi-1]))+") "
      else
         strcredi2+= "("+AllTrim(Str(xCredMin))+'/'+AllTrim(Str(aCrediCob[aposi-1]))+") "
      endif
      xcredmin:= aCrediCob[aposi]
   endif
endFor
if len(strcredi1)<50
   strcredi1+= "("+AllTrim(Str(xCredMin))+'/'+AllTrim(Str(aCrediCob[len(aCrediCob)]))+") "
else
   strcredi2+= "("+AllTrim(Str(xCredMin))+'/'+AllTrim(Str(aCrediCob[aposi-1]))+") "
endif

tAbona:= Round(tAbona,2)

GetNumLet(tabona,2,65,72,72,'*',@r1,@r2,@r3,xMoneda)

if val(__GESUC)==1
   //Captura("RECB1","2")
   //StartPrint("LPT2",0)
   StartPrint(pRecibos,0)
else
   //Captura("RECB2","2")
   //StartPrint("LPT2",0) //CAMBIADO POR LPT1
   StartPrint(pRecibos,0)
endif
SetPageL(51)
copi:= 1
For III:= 1 to copi
   ?
   ? Space(50),fecRec,'Nº:'+num_rec
   ?
   ?
   ?
   ? Space(12),mae_oper->descrip
   ? Space(9),r1
   ? Space(2),r2
   ?
   ? Space(21),AllTrim(xCod)+'-'+PadR(strCredi1,max(50,len(strCredi1)),"*")
   ? Space(21),Space(len(AllTrim(xCod))+1)+PadR(strCredi2,max(50,len(strCredi2)),"*")
   ? Space(21),"     SEGUN DETALLE ADJUNTO"
   ?
   ? Space(3),'  ',' ',;
     xVtoCta,;
     Str(tAbona-tDescu,8,2),;
     Space(6),;
     Space(6),;
     Str(tDescu,6,2),;
     Space(8),;
     Str(tAbona,7,2),;
     Str(0,10,2)
   ?
   For x:= 2 to 8 // salto hasta el final de las cuotas
      ?
      ?
   EndFor
   ?
   ?
   ?
   ?
   ?
   ?
   ?
   bcecor:= 0
   bdifcambio:= 0
   xdifcambio:= 0
   xcecor:= GetCecor(num_rec,fecrec,@xdifcambio,@bdifcambio,@bcecor)
   if round(xdifcambio+bdifcambio,2)<>0
      ? Space(5),"Dif. por Cotización: "
      if round(xdifcambio,2)<>0
         ?? "(Serie C "+AllTrim(Str(xdifcambio,10,2))+") "
      endif
      if round(bdifcambio,2)<>0
         ?? "(Serie B "+AllTrim(Str(bdifcambio,10,2))+") "
      endif
   else
      ?
   endif
   ?? Space(66-pcol())
   ?? Str(tAbona+xDifCambio+bDifCambio,10,2)
   if round(xdifcambio+bdifcambio,2)<>0
      ? Space(5),"Cotización Cecor: "
      if round(xdifcambio,2)<>0
         ?? "(Serie C "+AllTrim(Str((xcecor - xDifCambio) / xcecor,10,4))+") "
      endif
      if round(bdifcambio,2)<>0
         ?? "(Serie B "+AllTrim(Str((bcecor - bDifCambio) / bcecor,10,4))+") "
      endif
   else
      ?
   endif
   /*
   ? Space(55),"CECOR (C)",Str(xCecor,10,2)
   ? Space(55),"CECOR (B)",Str(bCecor,10,2)
   */
   ?
   ?
   if Round(tAbona+(xDifCambio+bDifCambio)-(xCecor+bCecor),2)<0
      ? Space(59),"VTO $",Str(tAbona+(xDifCambio+bDifCambio)-(xCecor+bCecor),10,2)
   else
      ? Space(59),"    $",Str(tAbona+(xDifCambio+bDifCambio)-(xCecor+bCecor),10,2)
   endif
   Eject
endFor
EndPrint()
//EndCap("2")
Return nil

Function ImpAbog()
   local xAbo:= 0,scr:= saveScreen()
   local _numrec
   if !n_Login()
      Return
   endif
   if !Autorizado("SUPER")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
   tAnticipo:= 0
   nRecu(5,5,10,70,"REIMPRIMIR RECIBO DE ABOGADOS")
   @ 8,6 Say "Abogado:" color ngetcolor(6) Get xAbo  Picture "999" Valid AyuAbogado(@xAbo)
   Read
   if lastkey()!=27
      _numrec:= actRecurso(if(val(__GESUC)==4,65,34))
      //cambiar
      impupago->(dbSetOrder(2))
      while impupago->(dbSeek(Dtos(myDate())+'B'+__LSUC+'-'+AllTrim(Str(nroRecibo(xabo),10)),.f.))
         impupago->(nrLock())
         replace impupago->recibo with 'B'+__LSUC+'-'+AllTrim(Str(_numrec,10))
         impupago->(ndbunlock())
         impupago->(dbCommit())
      endDo
      impupago->(dbSetOrder(1))
      cta_Cte->(dbSetOrder(3))
      while cta_Cte->(dbSeek('B'+__LSUC+'-'+AllTrim(Str(nroRecibo(xabo),10)),.f.))
         cta_Cte->(nrLock())
         replace cta_Cte->recibo with 'B'+__LSUC+'-'+AllTrim(Str(_numrec,10))
         cta_Cte->(ndbunlock())
         cta_Cte->(dbCommit())
      endDo
      cta_Cte->(dbSetOrder(1))
      morapag->(dbSetOrder(3))
      while morapag->(dbSeek(Dtos(myDate())+'B'+__LSUC+'-'+AllTrim(Str(nroRecibo(xabo),10)),.f.))
         morapag->(nrLock())
         replace morapag->recibo with 'B'+__LSUC+'-'+AllTrim(Str(_numrec,10))
         morapag->(ndbunlock())
         morapag->(dbCommit())
      endDo
      morapag->(dbSetOrder(1))
      moracpag->(dbSetOrder(3))
      while moracpag->(dbSeek(Dtos(myDate())+'B'+__LSUC+'-'+AllTrim(Str(nroRecibo(xabo),10)),.f.))
         moracpag->(nrLock())
         replace moracpag->recibo with 'B'+__LSUC+'-'+AllTrim(Str(_numrec,10))
         moracpag->(ndbunlock())
         moracpag->(dbCommit())
      endDo
      moracpag->(dbSetOrder(1))
      rec_fac->(dbSetOrder(1))
      while rec_fac->(dbSeek(Dtos(myDate())+'B'+__LSUC+'-'+AllTrim(Str(nroRecibo(xabo),10)),.f.))
         rec_fac->(nrLock())
         replace rec_fac->recibo with 'B'+__LSUC+'-'+AllTrim(Str(_numrec,10))
         rec_fac->(ndbunlock())
         rec_fac->(dbCommit())
      endDo
      rec_fac->(dbSetOrder(1))
      promesas->(dbSetOrder(2))
      while promesas->(dbSeek(Dtos(myDate())+'B'+__LSUC+'-'+AllTrim(Str(nroRecibo(xabo),10)),.f.))
         promesas->(nrLock())
         replace promesas->recibo with 'B'+__LSUC+'-'+AllTrim(Str(_numrec,10))
         promesas->(ndbunlock())
         promesas->(dbCommit())
      endDo
      promesas->(dbSetOrder(1))
      ventas->(dbSetOrder(1))
      while ventas->(dbSeek(Dtos(myDate())+'B'+__LSUC+'-'+AllTrim(Str(nroRecibo(xabo),10)),.f.))
         ventas->(nrLock())
         replace ventas->factura with 'B'+__LSUC+'-'+AllTrim(Str(_numrec,10))
         ventas->(ndbunlock())
         ventas->(dbCommit())
      endDo

      xrecendolar:= .t.
      num_de_tira:= 0
      PrintRecJud('B'+__LSUC+'-'+AllTrim(Str(_numrec)))

   endif


   Restore Screen From Scr

   Return


********************************************************************

Function PrintRecJud(num_rec,xMarti,rechono,rabo,xcyo)
local x,rr,sc,aDatos:= {},xAbo:= 0,aDatos2:= {}
local dDni:= 0,xcred:= 0,xcod:= '   ',fecRec:= ctod(''),tPunit:= tGastos:= tDescu:= tInteres:= 0
local r1:= r2:= r3:= '',xTarj:= '',tAbona:= 0,gastosTarj:= 0,xmoneda:= 'Pesos ',xmon:= " $ "
local d1:= d2:= d3:= ''
local b1:= b2:= b3:= ''
local bn1:= bn2:= bn3:= ''
xP:= .f.
xB:= .f.
xBN:= .f.
xD:= .f.
ifNil(@xcyo,.f.)
ifNil(@xMarti,"N")
ifNil(@rechono,0)
if ImpuPago->(cmpReturn(DtoS(myDate())+AllTrim(Num_Rec),,2,.f.))
   // recibo de credito
   fecRec:= myDate()
   ImpuPago->(dbSetOrder(2))
   While ImpuPago->(!Eof() .and. Fecha==myDate() .and. AllTrim(Recibo)==AllTrim(num_Rec))
      ImpuPago->(aAdd(aDatos,{CodOp,NroCred,Capital,Interes,Punitorios,GastosRec,Descuentos}))
      pos:= len(aDatos)
      CAJ_Cred->(cmpReturn(aDatos[pos,1]+STR(aDatos[pos,2],10),,1,.f.))
      mae_cred->(cmpReturn(impupago->(codop+str(nrocred)),,3,.f.))
      aFec:= {Caj_Cred->Fecha,Caj_Cred->Fec1,Caj_Cred->Fec2,Caj_Cred->Fec3,Caj_Cred->Fec4,Caj_Cred->Cancela}
      aFec:= aSort(aFec)
      xFec:= ctod('')
      For ii:= 1 to len(aFec)
         xFec:= aFec[ii]
         if !empty(aFec[ii])
            exit
         endif
      endFor
      tAbona+=   ImpuPago->(Capital+Interes+Punitorios+GastosRec-Descuentos)
      tPunit+=   ImpuPago->Punitorios
      tGastos+=  ImpuPago->GastosRec
      tDescu+=   ImpuPago->Descuentos
      // falta ver si no entro en libro iva normal
      if fstDay(VencimCuot(ImpuPago->Cuota))+13 > xFec
         tInteres+= ImpuPago->Interes
      endif
      ImpuPago->(dbSkip())
   EndDo
   ImpuPago->(dbSetOrder(1))
   aDatos:= aSort(aDatos,,,{|x,y| x[1]+str(x[2],10) < y[1]+str(y[2],10)})
   aDatos2:= {}
   For I:= 1 To Len(aDatos)
      pos:= aScan(aDatos2,{|x| x[1]+str(x[2],10) == aDatos[i,1]+Str(aDatos[i,2],10)})
      if pos==0
         aAdd(aDatos2,{aDatos[i,1],aDatos[i,2],aDatos[i,3],aDatos[i,4],aDatos[i,5],aDatos[i,6],aDatos[i,7]})
      else
         aDatos2[Pos,3]+= aDatos[i,3]
         aDatos2[Pos,4]+= aDatos[i,4]
         aDatos2[Pos,5]+= aDatos[i,5]
         aDatos2[Pos,6]+= aDatos[i,6]
         aDatos2[Pos,7]+= aDatos[i,7]
      endif
   EndFor
   CAJ_Cred->(cmpReturn(aDatos2[1,1]+STR(aDatos2[1,2],10),,1,.f.))

   xmorator:= (morapag->(cmpreturn(dtos(fecRec)+num_rec,,3,.f.)) .or. ;
              moracpag->(cmpreturn(dtos(fecRec)+num_rec,,3,.f.)) .or. ;
              moratpag->(cmpreturn(dtos(fecRec)+num_rec,,3,.f.)));
              .and. str(Caj_Cred->Abogado,1)$"045"

   aMon:= GetMoneda(num_rec,fecrec) //{benpun,tp,td,fpp,fpd,fpb}

   if Caj_cred->Abogado>0 .and. !str(Caj_Cred->Abogado,2)$"^ 4^ 5^16^" .and. empty(caj_cred->fec3)
      //recibo de varios creditos
      //abogado validar contra el primer credito
      xAbo:= Caj_Cred->Abogado
      if rAbo<>nil
         xAbo:= rAbo
      endif
      if rangos(xAbo,20,40)
         if !empty(caj_cred->cobrojud)
            xAbo:= 0
            mae_cred->(cmpReturn(caj_cred->(codop+str(nrocred)),,3,.f.))
            dDni:= mae_cred->codsolic
         endif
      endif
   else
      Mae_Cred->(cmpReturn(aDatos2[1,1]+STR(aDatos2[1,2],10),,3,.f.))
      dDni:= Mae_Cred->CodSolic
      xcod:= mae_cred->codop
      if !xmorator
         xMoneda:= mae_oper->(cmpReturn(aDatos2[1,1],{|| if(moneda!=2,'Pesos ','Dolares ')},1,.f.))
         xMon:= mae_oper->(cmpReturn(aDatos2[1,1],{|| if(moneda!=2,' $ ','USD')},1,.f.))
         do case
         case mae_oper->moneda==1
            xP:= .t.
         case mae_oper->moneda==2
            if concer
               xMoneda:= 'Pesos '
               if aMon[5]>0 .and. abs(aMon[3]-aMon[5])<=0.01
                  xB:= .f.
                  xP:= .f.
                  xD:= .t.
                  xMon:= 'USD '
                  xMoneda:= 'Dolares '
               else
                  xB:= .f.
                  xP:= tabona <> 0
                  xD:= .f.
                  xMon:= ' $  '
               endif
            else
               xB:= .f.
               xP:= .f.
               xD:= .t.
               xMon:= 'USD '
               xMoneda:= 'Dolares '
            endif
         case mae_oper->moneda==3
            xB:= .t.
         endcase
      else
         xP:= .t.
         xB:= .f.
         xD:= .f.
      endif
   endif
   //controlar anticipos
   tAnticipo:= 0
   aAnticipo:= {}
   rec_dol->(dbSetOrder(1))
   if rec_dol->(cmpReturn(DtoS(myDate())+AllTrim(Num_Rec),,1,.f.))
      while rec_dol->(!eof() .and. fecha==myDate() .and. alltrim(recibo)==alltrim(num_rec))
         tAnticipo+= -rec_dol->total
         antpos:= aScan(aAnticipo,{|x| x[1]==rec_dol->codop .and. x[2]==rec_dol->nrocred})
         if antpos==0
            aAdd(aAnticipo,{rec_dol->codop,rec_dol->nrocred,-rec_dol->total})
         else
            aAnticipo[antpos,3]+= -rec_dol->total
         endif
         rec_dol->(dbSkip())
      enddo
   endif
   //sumar anticipos

   tAbona-= tAnticipo

   if !xcod$"^HD ^H1 ^"
      if xrecendolar
         GetNumLet(tabona,2,65,72,72,'*',@r1,@r2,@r3,xMoneda)
      else
         //aca cambiar
         xP:= aMon[4] <> 0
         xD:= aMon[5] <> 0
         xB:= aMon[6] <> 0
         xBN:= aMon[9] <> 0
         GetNumLet(aMon[4],2,65,72,72,'*',@r1,@r2,@r3,'Pesos ')
         GetNumLet(aMon[5],2,65,72,72,'*',@d1,@d2,@d3,'Dolares ')
         GetNumLet(aMon[6],2,65,72,72,'*',@b1,@b2,@b3,'Lecop CBA. ')
         GetNumLet(aMon[9],2,65,72,72,'*',@bn1,@bn2,@bn3,'Lecop NAC. ')
      endif
   else
      xMoneda:= "Dolares "
      GetNumLet(tabona,2,65,72,72,'*',@r1,@r2,@r3,xMoneda)
   endif

   //Captura("RECLEG","2")
   //StartPrint("LPT2",0)
   StartPrint(pRecLeg,0)
   SetPageL(51)
   ?
   ?
   ? Space(50),fecRec,'Nº:'+num_rec
   ?
   ?
   ?
   ?
   if xAbo==0
      ? Space(12),mae_cli->(cmpReturn(dDni,{|| nombre+' -'+Str(codigo) },1,.f.)),"  Abog. "+alltrim(str(caj_cred->abogado))
   else
      if xcyo
         ? Space(12),"Dra. ADRIANA BLANCO, por cuenta y orden de Dra. DANIELA KAPLAN."
      else
         ? Space(12),abogado->(cmpReturn(xAbo,{|| Str(codigo)+' - '+nombre },1,.f.))
      endif	 
   endif
   if xmorator
      ?? " *M*"
   endif
   if xcod$"^HD ^H1 ^"
      ? Space(9),r1
      ? Space(2),r2
   else   
      if xrecendolar
         ? Space(9),r1
         ? Space(2),r2
      else
         xmas:= "        "
         if xP
            ? xmas,r1
            if xD .or. xB .or. xBN
               xmas:= "     mas"
            else
               ? xmas,r2
            endif
         endif
         if xD
            ? xmas,d1
            if xB .or. xBN
               xmas:= "     mas"
            else
               if empty(xmas)
                  ? xmas,d2
               endif
            endif
         endif
         if xB
            ? xmas,b1
            if xBN
               xmas:= "     mas"
            else
               if empty(xmas)
                  ? xmas,b2
               endif
            endif
            xmas:= "     mas"
         endif
         if xBN
            ? xmas,bn1
            if empty(xmas)
               ? xmas,bn2
            endif
         endif
      endif
   endif
   ?
   ? space(30),if(!empty(caj_cred->cancela),"³CANCELACION. ","³PAGO A CUENTA. ")
   ?
   ?
   SetComp(.t.)
   ? '    ³'
   //
   For I:= 1 To Len(aDatos2)
      antpos:= aScan(aAnticipo,{|x| x[1]==aDatos2[I,1] .and. x[2]==aDatos2[I,2]})
      tanticipo:= 0
      if antpos>0
         tanticipo:= aAnticipo[antpos,3]
      endif
      ?? aDatos2[I,1],Str(aDatos2[I,2],10),'->',Str(aDatos2[I,3]+aDatos2[I,4]+aDatos2[I,5]+aDatos2[I,6]-aDatos2[I,7]-tAnticipo,10,2)+'³'
      Mae_Cred->(cmpReturn(aDatos2[I,1]+STR(aDatos2[I,2],10),,3,.f.))
      CAJ_Cred->(cmpReturn(aDatos2[I,1]+STR(aDatos2[I,2],10),,1,.f.))
      dDni:= Mae_Cred->CodSolic
      ?? mae_cli->(cmpReturn(dDni,{|| left(nombre,10) },1,.f.)),if(!empty(caj_cred->cancela),"³CANC. ","³A.CTA ")
      if i%2==0
         ? '    ³'
      endif
      tanticipo:= 0
   EndFor
   SetComp(.f.)
   //
   if xMarti=="S"
      ? "ESTE IMPORTE ABONADO NO INCLUYE GASTOS NI HONORARIOS"
      ? "DEL ABOGADO NI DEL MARTILLERO"
   endif
   if xcod$"^HD ^H1 ^"
      ? space(13),"Valores expresados en dolares."
   endif      
   if xrecendolar
      if xAbo==0 .and. mae_oper->moneda==2 .and. concer .and. !(aMon[5]>0 .and. abs(aMon[3]-aMon[5])<=0.01)
         rec_pen->(ndbappend())
         rec_pen->fecha:= myDate()
         rec_pen->recibo:= num_rec
         rec_pen->(dbunlock())
         setcomp(.t.)
         ? 'RECIBO A CUENTA DEUDA EN DOLARES'
         setcomp(.f.)
      endif
   endif
   if xcod$"^HD ^H1 ^"
         xcamdolar:= round(aMon[3]-aMon[5],2)
	 xcotdolar:= coti->cd
         if xcamdolar>0.01
	    ? nNegrita("       COTIZACION:"+alltrim(str(xcotdolar,10,4)))
	    ?? Space(63-pcol()),nNegrita("CREDITO EN DOLARES") 
            ? nNegrita("       CAMBIO: $"+(str(xcamdolar*xcotdolar,10,2))+" x "+(str(xcotdolar,7,4))+" = u$s"+(str(xcamdolar,10,2)))
         endif	    
	 ? nNegrita("       TOTAL DE U$S RECIBIDOS......... u$s"+(str(aMon[5],10,2)))
	 ? nNegrita("       TOTAL DE U$S ACREDITADOS....... u$s"+(str(aMon[3],10,2)))
   endif

   While prow()<36
      ?
   EndDo
   bcecor:= 0
   bdifcambio:= 0
   xdifcambio:= 0
   ?
   if xrecendolar .and. !xcod$"^HD ^H1 ^"
      ? Space(32),space(10),Space(18),Str(tAbona,10,2)
      if xAbo==0 .and. mae_oper->moneda==2 .and. concer .and. !(aMon[5]>0 .and. abs(aMon[3]-aMon[5])<=0.01)
         ? nComprime("RECIBI PESOS POR DEUDA EN DOLARES DE ACUERDO LO REGLAMENTADO EN DECRETO 214/2002 ART.8.-")
         ? nComprime("DEJANDO CONSTANCIA QUE EL PRESENTE ES DE CARACTER MERAMENTE FORMAL Y AL SOLO EFECTO  DE  ADECUAR")
         ? nComprime("EL PAGO CON LAS EXIGENCIAS LEGALES VIGENTES; SIN PERJURIO DE LA REPETICION, COMPENSACION O MAYO-")
         ? nComprime("RES COSTOS QUE FACIL S.A. PODRA RECLAMAR AL DEUDOR Y ESTADO NACIONAL, EN RECLAMO DE LOS DAÑOS  Y")
         ? nComprime("PERJUICIOS QUE LA PESIFICACION CAUSA A LA FINANCIERA SIN REPARACION DE NINGUNA NATURALEZA.")
         ? nComprime("DENTRO DEL MARCO DE LA IMPREVISION CONTRACTUAL.-")
      endif
   else
      ? Space(32),space(10),space(14)," $ "+Str(aMon[4],10,2)
      if aMon[5]<>0
         ? Space(32),space(10),space(14),"U$D"+Str(aMon[5],10,2)
      else
         ?
      endif
      if aMon[6]<>0
         ? Space(32),space(10),space(14),"B.P"+Str(aMon[6],10,2)
      endif
      if aMon[9]<>0
         ? Space(32),space(10),space(14),"B.N"+Str(aMon[9],10,2)
      endif
   endif
   ?
   if rechono>0
      ?
      ? "RECIBO DE HONORARIOS Nº",Str(rechono,10)
   else
      ?
      ?
   endif
   ? "       ",Str(num_de_tira,10)
   if aMon[7]>0
      ? Space(43),"           Bolso $",Str(aMon[7],10,2)
      ? Space(43),"                  ",Str(tAbona+aMon[7],10,2)
   else
      ?
      ?
   endif
   Eject
   EndPrint()
   //EndCap("2")
EndIf
Return nil


Function ImputaPagos(xRecibo,xJud,xCuotaDesde,xFecha,rt)
Local auxtotal:= 0
ifnil(@xfecha,myDate())
rec_fac->(dbsetorder(1))
if xJud
   //Legales
   capiant:= inteant:= puniant:= gastosant:= descuAnt:= 0
   pagosDev:= gastosDev:= punitDev:= descuDev:= 0
   aCapi:= {}
   aInte:= {}
   aPagos:= {}
   aGastos:= {}
   aPunit:= {}
   aDescu:= {}
   For i:= 1 to mae_cred->cuotas
      aAdd(aCapi,{0,0,0})
      aAdd(aInte,{0,0,0})
      aAdd(aPagos,{0,0,0})
      aAdd(aGastos,{0,0,0})
      aAdd(aPunit,{0,0,0})
      aAdd(aDescu,{0,0,0})
   EndFor
   cta_cte->(cmpReturn(mae_Cred->codop+str(mae_Cred->nrocred)+Str(1,2),,1,.t.))
   cta_cte->(ordSetFocus(1))
   While cta_cte->(!eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nroCred)
      xok:= .f.
      do case
      case cta_cte->fecalt<xfecha
         xok:= .t.
      case cta_cte->fecalt>xfecha
         xok:= .f.
      otherwise
         if rt<>nil
            if aScan(rt,cta_cte->(recno()))>0
               xok:= .t.
            endif
         else
            nrec:= val(substr(cta_cte->recibo,4))
            if nrec<=val(substr(xrecibo,4))
               xok:= .t.
            endif
         endif
      endcase
      if xok
         if cta_cte->codint==2
            pagosDev+= cta_cte->(Haber-Debe)
            aPagos[cta_cte->Cuota,1]+= Round(cta_cte->(Haber-Debe),2)
         endif
         if cta_cte->codint==5
            gastosDev+= cta_cte->(Debe-Haber)
            aGastos[cta_cte->Cuota,1]+= Round(cta_cte->(Debe-Haber),2)
         endif
         if cta_cte->codint==3 .or. (cta_cte->codint==6 .and. cta_cte->Debe>0)
            punitDev+= cta_cte->(Debe-Haber)
            aPunit[cta_cte->Cuota,1]+= Round(cta_cte->(Debe-Haber),2)
         endif
         if cta_cte->codint==4 .or. (cta_cte->codint==6 .and. cta_cte->Haber>0)
            DescuDev+= cta_cte->(Haber-Debe)
            aDescu[cta_cte->Cuota,1]+= Round(cta_cte->(Haber-Debe),2)
         endif
      endif
      cta_cte->(dbSkip())
   EndDo
   if mae_cred->coddev>0
      do case
      case mae_cred->coddev==1
         xctatope:= 2
      case mae_cred->coddev==2
         xctatope:= 3
      case mae_cred->coddev==3
         xctatope:= 4
      case mae_cred->coddev==4
         xctatope:= 7
      endcase
      For pos:= 1 to xctatope
          aCapi[pos,1]:= round(mae_cred->impCuota,2)
          aInte[pos,1]:= 0
      endFor
      xcapiaux:= mae_cred->((capital-(impcuota*xctatope))/(cuotas-xctatope))
      For pos:= xctatope+1 to mae_cred->cuotas
          aCapi[pos,1]:= round(xcapiaux,2)
          aInte[pos,1]:= round(mae_cred->(impCuota-xcapiaux),2)
      endFor
   else
      For pos:= 1 to mae_cred->cuotas
          aCapi[pos,1]:= round(mae_cred->(capital/cuotas),2)
          aInte[pos,1]:= round(mae_cred->(impCuota-(capital/cuotas)),2)
      endFor
   endif
   ImpuPago->(cmpReturn(mae_Cred->codop+str(mae_Cred->nrocred)+Str(1,2),,1,.t.))
   ImpuPago->(ordSetFocus(1))
   while ImpuPago->(!eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nroCred)
      xok:= .f.
      do case
      case impupago->fecha<xfecha
         xok:= .t.
      case impupago->fecha>xfecha
         xok:= .f.
      otherwise
         nrec:= val(substr(impupago->recibo,4))
         if nrec<=val(substr(xrecibo,4))
            xok:= .t.
         endif
      endcase
      if xok
         capiant+=   ImpuPago->capital
         inteant+=   ImpuPago->interes
         puniAnt+=   ImpuPago->punitorios
         gastosAnt+= ImpuPago->gastosRec
         descuAnt+=  ImpuPago->descuentos
         aCapi[ImpuPago->Cuota,2]+= Round(ImpuPago->Capital,2)
         aInte[ImpuPago->Cuota,2]+= Round(ImpuPago->Interes,2)
         aGastos[ImpuPago->Cuota,2]+= Round(ImpuPago->GastosRec,2)
         aPunit[ImpuPago->Cuota,2]+= Round(ImpuPago->Punitorios,2)
         aDescu[ImpuPago->Cuota,2]+= Round(ImpuPago->Descuentos,2)
      endif
      ImpuPago->(dbSkip())
   EndDo
   pagoCta:= round(pagosDev-(capiAnt+InteAnt+puniAnt+gastosAnt-descuAnt),2)
   capiCta:= round(mae_cred->capital-CapiAnt,2)
   inteCta:= round(mae_cred->((impCuota*cuotas)-capital)-InteAnt,2)
   GastosCta:= Round(GastosDev-GastosAnt,2)
   DescuCta:= Round(DescuDev-DescuAnt,2)
   PunitCta:= Round(PunitDev-PuniAnt,2)
   xPunit:= 0
   xDescu:= 0
   xGastos:= 0
   xInte:= 0
   xCapi:= 0
   //////////
   if DescuCta>0
      While .t.
         //tengo que imputar los descuentos a ...
         if PunitCta>0
            // ... punitorios
            For I:= 1 to mae_cred->cuotas
               If Abs(Round(aPunit[I,1]-aPunit[I,2],2))>=0.01
                  if DescuCta>Round(aPunit[I,1]-aPunit[I,2],2)
                     aPunit[I,3]+= Round(aPunit[I,1]-aPunit[I,2],2)
                     aDescu[I,3]+= Round(aPunit[I,1]-aPunit[I,2],2)
                     DescuCta-= Round(aPunit[I,1]-aPunit[I,2],2)
                     PunitCta-= Round(aPunit[I,1]-aPunit[I,2],2)
                  else
                     aPunit[I,3]+= DescuCta
                     aDescu[I,3]+= DescuCta
                     PunitCta-= DescuCta
                     DescuCta:= 0
                     exit
                  endif
               EndIf
            EndFor
         endif
         If DescuCta<=0
            Exit
         EndIf
         if GastosCta>0
            // ... gastos
            For I:= 1 to mae_cred->cuotas
               If Abs(Round(aGastos[I,1]-aGastos[I,2],2))>=0.01
                  if DescuCta>Round(aGastos[I,1]-aGastos[I,2],2)
                     aGastos[I,3]+= Round(aGastos[I,1]-aGastos[I,2],2)
                     aDescu[I,3]+= Round(aGastos[I,1]-aGastos[I,2],2)
                     DescuCta-= Round(aGastos[I,1]-aGastos[I,2],2)
                     GastosCta-= Round(aGastos[I,1]-aGastos[I,2],2)
                  else
                     aGastos[I,3]+= DescuCta
                     aDescu[I,3]+= DescuCta
                     GastosCta-= DescuCta
                     DescuCta:= 0
                     exit
                  endif
               EndIf
            EndFor
         endif
         If DescuCta<=0
            Exit
         EndIf
         if InteCta>0
            // ... interes
            For I:= 1 to mae_cred->cuotas
               If Abs(Round(aInte[I,1]-aInte[I,2],2))>=0.01
                  if DescuCta>Round(aInte[I,1]-aInte[I,2],2)
                     aInte[I,3]+= Round(aInte[I,1]-aInte[I,2],2)
                     aDescu[I,3]+= Round(aInte[I,1]-aInte[I,2],2)
                     DescuCta-= Round(aInte[I,1]-aInte[I,2],2)
                     InteCta-= Round(aInte[I,1]-aInte[I,2],2)
                  else
                     aInte[I,3]+= DescuCta
                     aDescu[I,3]+= DescuCta
                     InteCta-= DescuCta
                     DescuCta:= 0
                     exit
                  endif
               EndIf
            EndFor
         endif
         If DescuCta<=0
            Exit
         EndIf
         if CapiCta>0
            // ... capital
            For I:= 1 to mae_cred->cuotas
               If Abs(Round(aCapi[I,1]-aCapi[I,2],2))>=0.01
                  if DescuCta>Round(aCapi[I,1]-aCapi[I,2],2)
                     aCapi[I,3]+= Round(aCapi[I,1]-aCapi[I,2],2)
                     aDescu[I,3]+= Round(aCapi[I,1]-aCapi[I,2],2)
                     DescuCta-= Round(aCapi[I,1]-aCapi[I,2],2)
                     CapiCta-= Round(aCapi[I,1]-aCapi[I,2],2)
                  else
                     aCapi[I,3]+= DescuCta
                     aDescu[I,3]+= DescuCta
                     CapiCta-= DescuCta
                     DescuCta:= 0
                     exit
                  endif
               EndIf
            EndFor
         endif
         exit
      enddo
   endif
   /////////
   if PagoCta>0
      While .t.
         if str(year(xFecha),4)+str(month(xFecha),2)<xPuniMax
            if !Empty(caj_cred->Fec2) .and. caj_cred->Fec2>caj_cred->fec3
               if GastosCta>0
                  // ... gastos
                  For I:= 1 to mae_cred->cuotas
                     If Abs(Round(aGastos[I,1]-aGastos[I,2],2))>=0.01
                        if PagoCta>Round(aGastos[I,1]-aGastos[I,2],2)
                           aGastos[I,3]+= Round(aGastos[I,1]-aGastos[I,2],2)
                           PagoCta-= Round(aGastos[I,1]-aGastos[I,2],2)
                           GastosCta-= Round(aGastos[I,1]-aGastos[I,2],2)
                        else
                           aGastos[I,3]+= PagoCta
                           GastosCta-= PagoCta
                           PagoCta:= 0
                           exit
                        endif
                     EndIf
                  EndFor
               endif
               If PagoCta<=0
                  Exit
               EndIf
            endif
         else
            if GastosCta>0
               // ... gastos
               For I:= 1 to mae_cred->cuotas
                  If Abs(Round(aGastos[I,1]-aGastos[I,2],2))>=0.01
                     if PagoCta>Round(aGastos[I,1]-aGastos[I,2],2)
                        aGastos[I,3]+= Round(aGastos[I,1]-aGastos[I,2],2)
                        PagoCta-= Round(aGastos[I,1]-aGastos[I,2],2)
                        GastosCta-= Round(aGastos[I,1]-aGastos[I,2],2)
                     else
                        aGastos[I,3]+= PagoCta
                        GastosCta-= PagoCta
                        PagoCta:= 0
                        exit
                     endif
                  EndIf
               EndFor
            endif
            If PagoCta<=0
               Exit
            EndIf
         endif
         if CapiCta>0
            // ... capital
            For I:= 1 to mae_cred->cuotas
               If Abs(Round(aCapi[I,1]-aCapi[I,2],2))>=0.01
                  if PagoCta>Round(aCapi[I,1]-aCapi[I,2],2)
                     aCapi[I,3]+= Round(aCapi[I,1]-aCapi[I,2],2)
                     PagoCta-= Round(aCapi[I,1]-aCapi[I,2],2)
                     CapiCta-= Round(aCapi[I,1]-aCapi[I,2],2)
                  else
                     aCapi[I,3]+= PagoCta
                     CapiCta-= PagoCta
                     PagoCta:= 0
                     exit
                  endif
               EndIf
            EndFor
         endif
         If PagoCta<=0
            Exit
         EndIf
         if InteCta>0
            // ... interes
            For I:= 1 to mae_cred->cuotas
               If Abs(Round(aInte[I,1]-aInte[I,2],2))>=0.01
                  if PagoCta>Round(aInte[I,1]-aInte[I,2],2)
                     aInte[I,3]+= Round(aInte[I,1]-aInte[I,2],2)
                     PagoCta-= Round(aInte[I,1]-aInte[I,2],2)
                     InteCta-= Round(aInte[I,1]-aInte[I,2],2)
                  else
                     aInte[I,3]+= PagoCta
                     InteCta-= PagoCta
                     PagoCta:= 0
                     exit
                  endif
               EndIf
            EndFor
         endif
         If PagoCta<=0
            Exit
         EndIf
         if GastosCta>0
            // ... gastos
            For I:= 1 to mae_cred->cuotas
               If Abs(Round(aGastos[I,1]-aGastos[I,2],2))>=0.01
                  if PagoCta>Round(aGastos[I,1]-aGastos[I,2],2)
                     aGastos[I,3]+= Round(aGastos[I,1]-aGastos[I,2],2)
                     PagoCta-= Round(aGastos[I,1]-aGastos[I,2],2)
                     GastosCta-= Round(aGastos[I,1]-aGastos[I,2],2)
                  else
                     aGastos[I,3]+= PagoCta
                     GastosCta-= PagoCta
                     PagoCta:= 0
                     exit
                  endif
               EndIf
            EndFor
         endif
         If PagoCta<=0
            Exit
         EndIf
         if PunitCta>0
            // ... punitorios
            For I:= 1 to mae_cred->cuotas
               If Abs(Round(aPunit[I,1]-aPunit[I,2],2))>=0.01
                  if PagoCta>Round(aPunit[I,1]-aPunit[I,2],2)
                     aPunit[I,3]+= Round(aPunit[I,1]-aPunit[I,2],2)
                     PagoCta-= Round(aPunit[I,1]-aPunit[I,2],2)
                     PunitCta-= Round(aPunit[I,1]-aPunit[I,2],2)
                  else
                     aPunit[I,3]+= PagoCta
                     PunitCta-= PagoCta
                     PagoCta:= 0
                     exit
                  endif
               EndIf
            EndFor
         endif
         exit
      enddo
   endif
   auxtotal:= 0
   For I:= 1 to mae_cred->cuotas
      If Abs(Round(aPunit[I,3],2))>=0.01 .or. Abs(Round(aGastos[I,3],2))>=0.01;
         .or. Abs(Round(aInte[I,3],2))>=0.01 .or. Abs(Round(aCapi[I,3],2))>=0.01;
         .or. Abs(Round(aDescu[I,3],2))>=0.01
         ImpuPago->(ndbAppend())
         Replace ImpuPago->CODOP      with mae_cred->codOp
         Replace ImpuPago->NROCRED    with mae_cred->nroCred
         Replace ImpuPago->FECHA      with xFecha
         Replace ImpuPago->RECIBO     with xRecibo
         Replace ImpuPago->CUOTA      with I
         Replace ImpuPago->CAPITAL    with aCapi[I,3]
         Replace ImpuPago->INTERES    with aInte[I,3]
         Replace ImpuPago->PUNITORIOS with aPunit[I,3]
         Replace ImpuPago->GASTOSREC  with aGastos[I,3]
         Replace ImpuPago->DESCUENTOS with aDescu[I,3]
         auxtotal+= impupago->(capital+interes+gastosrec+punitorios-descuentos)
         ImpuPago->(ndbunlock())
      EndIf
   EndFor
   /////////////////////////
else
   capiant:= inteant:= puniant:= gastosant:= descuAnt:= 0
   pagosDev:= gastosDev:= punitDev:= descuDev:= 0
   cta_cte->(cmpReturn(mae_Cred->codop+str(mae_Cred->nrocred)+Str(xCuotaDesde,2),,1,.f.))
   cta_cte->(ordSetFocus(1))
   While cta_cte->(!eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nroCred .and. Round(cuota,2)==Round(xCuotaDesde,2))
      xok:= .f.
      do case
      case cta_cte->fecalt<xfecha
         xok:= .t.
      case cta_cte->fecalt>xfecha
         xok:= .f.
      otherwise
         if rt<>nil
            if aScan(rt,cta_cte->(recno()))>0
               xok:= .t.
            endif
         else
            nrec:= val(substr(cta_cte->recibo,4))
            if nrec<=val(substr(xrecibo,4))
               xok:= .t.
            endif
         endif
      endcase
      if xok
         if cta_cte->codint==2
            pagosDev+= cta_cte->(Haber-Debe)
         endif
         if cta_cte->codint==5
            gastosDev+= cta_cte->(Debe-Haber)
         endif
         if cta_cte->codint==3
            punitDev+= cta_cte->(Debe-Haber)
         endif
         if cta_cte->codint==4
            DescuDev+= cta_cte->(Haber-Debe)
         endif
      endif
      cta_cte->(dbSkip())
   EndDo
   ImpuPago->(cmpReturn(mae_Cred->codop+str(mae_Cred->nrocred)+Str(xCuotaDesde,2),,1,.f.))
   ImpuPago->(ordSetFocus(1))
   while ImpuPago->(!eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nroCred .and. Round(cuota,2)==Round(xCuotaDesde,2))
      xok:= .f.
      do case
      case impupago->fecha<xfecha
         xok:= .t.
      case impupago->fecha>xfecha
         xok:= .f.
      otherwise
         nrec:= val(substr(impupago->recibo,4))
         if nrec<=val(substr(xrecibo,4))
            xok:= .t.
         endif
      endcase
      if xok
         capiant+=   ImpuPago->capital
         inteant+=   ImpuPago->interes
         puniAnt+=   ImpuPago->punitorios
         gastosAnt+= ImpuPago->gastosRec
         descuAnt+=  ImpuPago->descuentos
      endif
      ImpuPago->(dbSkip())
   EndDo
   if mae_cred->coddev>0
      do case
      case mae_cred->coddev==1
         xctatope:= 2
      case mae_cred->coddev==2
         xctatope:= 3
      case mae_cred->coddev==3
         xctatope:= 4
      case mae_cred->coddev==4
         xctatope:= 7
      endcase
      pagoCta:= round(pagosDev-(capiAnt+InteAnt+puniAnt+gastosAnt-descuAnt),2)
      if xcuotadesde<=xctatope
         capiCta:= round(mae_cred->impCuota-CapiAnt,2)
         inteCta:= round(-InteAnt,2)
      else
         xcapiaux:= mae_cred->((capital-(impcuota*xctatope))/(cuotas-xctatope))
         capiCta:= round(xcapiaux-CapiAnt,2)
         inteCta:= round(mae_cred->(impCuota-xcapiaux)-InteAnt,2)
      endif
   else
      pagoCta:= round(pagosDev-(capiAnt+InteAnt+puniAnt+gastosAnt-descuAnt),2)
      capiCta:= round(mae_cred->(capital/cuotas)-CapiAnt,2)
      inteCta:= round(mae_cred->(impCuota-(capital/cuotas))-InteAnt,2)
   endif
   GastosCta:= Round(GastosDev-GastosAnt,2)
   DescuCta:= Round(DescuDev-DescuAnt,2)
   PunitCta:= Round(PunitDev-PuniAnt,2)
   ImpuPago->(ndbAppend())
   Replace ImpuPago->CODOP   with mae_cred->codOp
   Replace ImpuPago->NROCRED with mae_cred->nroCred
   Replace ImpuPago->FECHA   with xFecha
   Replace ImpuPago->RECIBO  with xRecibo
   Replace ImpuPago->CUOTA   with xCuotaDesde
   While .t.
      if DescuCta>0
         if PunitCta>0
            if DescuCta>PunitCta
               replace ImpuPago->Descuentos with ImpuPago->Descuentos+PunitCta
               replace ImpuPago->Punitorios with ImpuPago->Punitorios+PunitCta
               DescuCta-= PunitCta
               PunitCta:=0
            else
               replace ImpuPago->Descuentos with ImpuPago->Descuentos+DescuCta
               replace ImpuPago->Punitorios with ImpuPago->Punitorios+DescuCta
               PunitCta-= DescuCta
               DescuCta:= 0
               Exit
            endif
         endif
         if GastosCta>0
            if DescuCta>GastosCta
               replace ImpuPago->Descuentos with ImpuPago->Descuentos+GastosCta
               replace ImpuPago->GastosRec  with ImpuPago->GastosRec+GastosCta
               DescuCta-= GastosCta
               GastosCta:=0
            else
               replace ImpuPago->Descuentos with ImpuPago->Descuentos+DescuCta
               replace ImpuPago->GastosRec  with ImpuPago->GastosRec+DescuCta
               GastosCta-= DescuCta
               DescuCta:= 0
               Exit
            endif
         endif
         if InteCta>0
            if DescuCta>InteCta
               replace ImpuPago->Descuentos with ImpuPago->Descuentos+InteCta
               replace ImpuPago->Interes    with ImpuPago->Interes+InteCta
               DescuCta-= InteCta
               InteCta:=0
            else
               replace ImpuPago->Descuentos with ImpuPago->Descuentos+DescuCta
               replace ImpuPago->Interes    with ImpuPago->Interes+DescuCta
               InteCta-= DescuCta
               DescuCta:= 0
               Exit
            endif
         endif
         if CapiCta>0
            if DescuCta>CapiCta
               replace ImpuPago->Descuentos with ImpuPago->Descuentos+CapiCta
               replace ImpuPago->Capital    with ImpuPago->Capital+CapiCta
               DescuCta-= CapiCta
               CapiCta:=0
            else
               replace ImpuPago->Descuentos with ImpuPago->Descuentos+DescuCta
               replace ImpuPago->Capital    with ImpuPago->Capital+DescuCta
               CapiCta-= DescuCta
               DescuCta:= 0
               Exit
            endif
         endif
      EndIf
      Exit
   EndDo
   /////////////////////////
   While .t.
      if PagoCta>0
         if CapiCta>0
            if PagoCta>CapiCta
               replace ImpuPago->Capital    with CapiCta+ImpuPago->Capital
               PagoCta-= CapiCta
               CapiCta:=0
            else
               replace ImpuPago->Capital    with PagoCta+ImpuPago->Capital
               CapiCta-= PagoCta
               PagoCta:= 0
               Exit
            endif
         endif
         if InteCta>0
            if PagoCta>InteCta
               replace ImpuPago->Interes    with InteCta+ImpuPago->Interes
               PagoCta-= InteCta
               InteCta:=0
            else
               replace ImpuPago->Interes    with PagoCta+ImpuPago->Interes
               InteCta-= PagoCta
               PagoCta:= 0
               Exit
            endif
         endif
         if GastosCta>0
            if PagoCta>GastosCta
               replace ImpuPago->GastosRec  with GastosCta+ImpuPago->GastosRec
               PagoCta-= GastosCta
               GastosCta:=0
            else
               replace ImpuPago->GastosRec  with PagoCta+ImpuPago->GastosRec
               GastosCta-= PagoCta
               PagoCta:= 0
               Exit
            endif
         endif
         if PunitCta>0
            if PagoCta>PunitCta
               replace ImpuPago->Punitorios with PunitCta+ImpuPago->Punitorios
               PagoCta-= PunitCta
               PunitCta:=0
            else
               replace ImpuPago->Punitorios with PagoCta+ImpuPago->Punitorios
               PunitCta-= PagoCta
               PagoCta:= 0
               Exit
            endif
         endif
      EndIf
      Exit
   EndDo
   /////////////////////////
   ImpuPago->(ndbunlock())
   auxtotal:= impupago->(capital+interes+gastosrec+punitorios-descuentos)
endif
if mae_cred->codop=="RM "
   mae_cred->(addmoviRM(codop,nrocred,round(auxtotal,2),0,"RE:"+alltrim(xrecibo)+" CR:"+alltrim(codop)+"/"+alltrim(str(nrocred)),xrecibo))
endif
Return

Function AyudaCred(cred,cod,modo)
local rta:= .f.,xdni:=0,li,ntxaux,po
if (empty(cred) .and. modo==2) .or. (empty(cod) .and. modo==1)
   if Ayuda2("DNI    APELIDO Y NOMBRE(S)","STR(CODIGO)+'³'+NOMBRE",,"MAE_CLI",{{"NOMBRE:",2},{"DNI...:",1}})
      xdni:= MAE_CLI->CODIGO
      ca:= select()
      select mae_cred
      po:= indexOrd()
      li:= indexlst()
      ordSetFocus(1)
      cmpReturn(xdni,,1,.f.)
      ntxAux:= left(GetNomDbfAux("tmp",".ntx"),8)
      auxi:= alltrim(str(xdni))
      Index On nroCred To (ntxaux) while codSolic==&auxi.
      close index
      ldbSetIndex(ntxaux)
      ordSetFocus(1)
      if Ayuda2("COD   CREDITO    FECHA   IMP.CUOTA",;
             "CODOP+'³'+STR(NROCRED)+'³'+DTOC(FECALTA)+'³'+STR(IMPCUOTA)",,"MAE_CRED",{{"CREDITO:",1}})
         cred:= NROCRED
         cod:= codOp
      endif
      close index
      fErase(ntxaux+OrdBagExt())
      For n:=1 to len(li)
          ldbSetIndex(li[n])
      endFor
      ordSetFocus(po)
      select (ca)
   endif
else
   if modo==1
      rta:= mae_oper->(cmpreturn(cod,,1,.f.))
   else
      rta:= mae_cred->(cmpreturn(cod+Str(Cred,10),,3,.f.))
   endif
endif
Return rta

Function infLegales(cod,cre)
local scr:= saveScreen(),op,getList:= {},xAbo,xFec,tmonto:= 0,ok:= .t.
local xopc
local xobs
if en_ajc(cod,cre)
   while .t.
      nRecu(10,10,20,70)
      @ 11,11 Say "Proceso     "+dtoc(caj_cred->fecha  ) color nGetColor(6)
      @ 12,11 Say "Ex.Judicial "+dtoc(caj_cred->fec1   ) color nGetColor(6)
      @ 13,11 Say "Judicial    "+dtoc(caj_cred->fec2   ) color nGetColor(6)
      @ 14,11 Say "Incobrable  "+dtoc(caj_cred->fec3   ) color nGetColor(6)
      @ 15,11 Say "Cedido      "+dtoc(caj_cred->fec4   ) color nGetColor(6)
      @ 16,11 Say "Cancelado   "+dtoc(caj_cred->cancela) color nGetColor(6)
      @ 17,11 Say "Abogado     "+abogado->(cmpReturn(caj_Cred->abogado,{|| nombre},1,.f.)) color nGetColor(6)
      op:= Confirm("Selec:",{"Abog","Juicio","Incob","Cedido","Canc","ExtraJ","Cta.Ban."})
      if op==0
         exit
      endif
      if !n_Login()
         exit
      endif
      do case
         case op==1
            if !Autorizado("ACJUD")
               Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
               Return
            endif
            // abogado
            xAbo:= caj_cred->abogado
            @ 18,11 Say "Codigo de Abogado:" color ngetcolor(6) Get xAbo  Picture "999" Valid AyuAbogado(@xAbo)
            Read
            if lastKey()!=27
               if xAbo==2 .and. xAbo!=caj_cred->abogado
                  tmonto:= 3
                  //cambio abogado a nudelman
                  //agregar gasto de 3 $
                  //control
                  ok:= .t.
                  Gastoscr->(dbSetOrder(2))
                  Gastoscr->(dbSeek(cod+Str(Cre,10),.f.))
                  While Gastoscr->(!Eof() .and. codop==cod .and. nrocred==cre)
                     if Gastoscr->codigo==5 //GASTO INFORME NUDELMAN
                        Error("Existen $"+Str(gastoscr->monto),"Cargados el "+dtoc(gastoscr->fecha))
                        if !n_Login()
                           ok:= .f.
                           exit
                        endif
                        if !Autorizado("SUPER")
                           Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
                           ok:= .f.
                           exit
                        endif
                        exit
                     endif
                     Gastoscr->(dbSkip())
                  EndDo
                  if ok
                     Start_TTS()
                     gastoscr->(ndbAppend())
                     Replace gastoscr->userid with n_UserId()
                     Replace gastoscr->codop with cod
                     Replace gastoscr->nrocred with cre
                     Replace gastoscr->monto with tmonto
                     Replace gastoscr->fecha with myDate()
                     Replace gastoscr->codigo with 5
                     gastoscr->(ndbunlock())
                     gastoscr->(dbCommit())
                     mae_cred->(nRLock())
                     Replace mae_cred->Gastos with mae_cred->Gastos+tMonto
                     mae_cred->(ndbunlock())
                     mae_cred->(dbCommit())
                     End_TTS()
                  endif
               endif
               caj_cred->(nrLock())
               if PaseAbog(,caj_cred->codop,caj_Cred->nrocred,Caj_cred->Abogado,xAbo,myDate())
                  replace caj_cred->abogado with xabo
                  if empty(caj_cred->FecAbog)
                     replace caj_cred->fecabog with myDate()
                  endif
               endif
               caj_cred->(ndbunlock())
               caj_cred->(dbCommit())
            EndIf
         case op==2
            if !Autorizado("ACJUD")
               Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
               Return
            endif
            // juicio
            xFec:= caj_cred->fec2
            @ 18,11 Say "Acción Judicial:" color ngetcolor(6) Get xFec
            Read
            if lastKey()!=27
               caj_cred->(nrLock())
               replace caj_cred->fec2 with xFec
               caj_cred->(ndbunlock())
               caj_cred->(dbCommit())
            EndIf
         case op==3
            if !Autorizado("ACJUD")
               Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
               Return
            endif
            // incobrable
            xFec:= caj_cred->fec3
            @ 18,11 Say "Incobrable:" color ngetcolor(6) Get xFec
            Read
            if lastKey()!=27
               caj_cred->(nrLock())
               replace caj_cred->fec3 with xFec
               caj_cred->(ndbunlock())
               caj_cred->(dbCommit())
               //agregar a incob
	       incob->(ndbappend())
               incob->fecha:= mydate()
               incob->hora:= time()
               incob->codop:= caj_cred->codop
               incob->nrocred:= caj_cred->nrocred
               incob->fec3:= xfec
               if empty(xFec)
                  xobs:= space(30)
                  @ 18,11 Say "Sacado de Incobrable por:" color ngetcolor(6) Get xObs Picture "@!"
                  read
                  infabog->(ndbappend())
                  infabog->fecha     := myDate()
                  infabog->dni       := mae_cred->codsolic
                  infabog->codop     := mae_cred->codop
                  infabog->nrocredito:= mae_cred->nroCred
                  infabog->obs1:= "SACADO DE INCOBRABLE POR: "+xobs
                  infabog->(ndbunlock())
                  infabog->(dbCommit())
               else
                  xopc:= confirm("Pase a Incobrable por...",{"Saldo Minimo","Informe"})
                  if xopc<>0
                     infabog->(ndbappend())
                     infabog->fecha     := xFec
                     infabog->dni       := mae_cred->codsolic
                     infabog->codop     := mae_cred->codop
                     infabog->nrocredito:= mae_cred->nroCred
                     if xopc==1
                        infabog->obs1:= "PASE A INCOBRABLE POR SALDO MINIMO"
                        pCartaIncob("C",0)
                     else
                        infabog->obs1:= "PASE A INCOBRABLE POR INFORME"
                     endif
                     infabog->(ndbunlock())
                     infabog->(dbCommit())
                  endif
               endif
            EndIf
         case op==4
            if !Autorizado("SUPER")
               Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
               Return
            endif
            // cedido
            xFec:= caj_cred->fec4
            @ 18,11 Say "Cedido:" color ngetcolor(6) Get xFec
            Read
            if lastKey()!=27
               caj_cred->(nrLock())
               replace caj_cred->fec4 with xFec
               caj_cred->(ndbunlock())
               caj_cred->(dbCommit())
            EndIf
         case op==5
            if !Autorizado("SUPER")
               Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
               Return
            endif
            // cancela
            xFec:= caj_cred->cancela
            @ 18,11 Say "Cancelación:" color ngetcolor(6) Get xFec
            Read
            if lastKey()!=27
               caj_cred->(nrLock())
               replace caj_cred->cancela with xFec
               caj_cred->(ndbunlock())
               caj_cred->(dbCommit())
            EndIf
         case op==6
            if !Autorizado("ACJUD")  //30/12/96
               Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
               Return
            endif
            // extra judicial
            xFec:= caj_cred->fec1
            @ 18,11 Say "Acción Judicial:" color ngetcolor(6) Get xFec
            Read
            if lastKey()!=27
               caj_cred->(nrLock())
               replace caj_cred->fec1 with xFec
               caj_cred->(ndbunlock())
               caj_cred->(dbCommit())
            EndIf
         case op==7
            if !Autorizado("ACJUD")
               Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
               Return
            endif
            xCtaBan:= caj_cred->CtaBan
            @ 18,11 Say "Cta.Banc.:" color ngetcolor(6) Get xCtaBan Picture "@!"
            Read
            if lastKey()!=27 .and. !Empty(xCtaBan)
               caj_cred->(nrLock())
               replace caj_cred->CtaBan with xCtaBan
               if empty(caj_cred->FecBan)
                  replace caj_cred->FecBan with myDate()
               endif
               caj_cred->(ndbunlock())
               caj_cred->(dbCommit())
            EndIf
      endCase
   endDo
endif
Restore Screen From Scr
Return

******************
Function SaldoCuota(x,f,r,inc)
local xdebe:= xhaber:= 0,xsen:= .f.
if !empty(mae_cred->cancelado)
   return 0
endif
if r==nil
   r:= replicate("z",14) // para que tome todos los recibos
   inc:= .t.
endif
if inc==nil
   inc:= .f.
endif
cta_cte->(ordSetFocus(1))
cta_cte->(dbSeek(mae_cred->(codop+str(nrocred))+Str(x,2),.f.))
While cta_cte->(!eof()) .and. cta_cte->(codop+str(nrocred))==mae_cred->(codop+str(nrocred)) .and. cta_cte->cuota==x
   if f==nil .or. cta_cte->fecmov<=f
      if cta_cte->recibo==r
         if !inc
            exit
         endif
         xsen:= .t.
      else
         if xsen
            exit
         endif
      endif
      xdebe+=  cta_cte->debe
      xhaber+= cta_cte->haber
   endif
   cta_cte->(dbSkip())
EndDo
Return Round(Mae_cred->impCuota+(xDebe-xHaber),2)

******************
Function Punitorios(x,t,fj)
if !Empty(mae_Cred->cancelado)
   return 0
endif
Return diasPunit(x)*t

******************
Function DiasPunit(x,_codop)
// nota esta forma de calcular los dias de atrazo es una politica de la empresa
local fecUlt,fecven
local f
if mae_cred->propio$NOPROPIO
   f:= feciniact
else
   f:= myDate()
endif
if _codop==nil
   _codop:= mae_oper->CODOP
endif
if CuotaAdeu(x) .and. VencimCuot(x)<f
   fecult:=UltPago(x)
   fecven:= VencimCuot(x)
   if fecult<fecven
      mae_oper->(cmpreturn(_codop,,1,.f.))
      if mae_oper->diavenc2==0
         fecult:= fecven+1
      else
         fecult:= fstDay(fecven)
         if fecult==fstDay(f) .or. alltrim(_codop)$'^J^K^' .or. mae_oper->diavenc2>=17
            fecult:= fecult+mae_oper->diavenc2 // el dia 7 del mes en curso
         endif
      endif
      Return f-fecult+1
   else
      Return f-fecult
   endif
else
   Return 0
endif

******************
Function LMesesPunit(x,f)
local xMeses:= 0
if f==nil
   f:= myDate()
else
   if empty(f)
      f:= myDate()
   endif
endif
if mae_cred->propio$NOPROPIO
   f:= feciniact
endif
x:= fstDay(x)
While x<fstDay(f)
   xMeses++
   x:= IncMonth(x,1)
endDo
Return xMeses

Function CUltPago(x)
local fecult:=ctod('')
histpago->(ordSetFocus(1))
if histpago->(dbSeek(mae_cred->(codop+str(nrocred))+Str(x,2),.t.))
   While histpago->(!eof()) .and. histpago->(codop+str(nrocred))==mae_cred->(codop+str(nrocred)) .and. histpago->cuota==x
      if fecult<histpago->fecha
         fecult:= histpago->fecha
      endif
      histpago->(dbSkip())
   EndDo
else
   While histpago->(!eof()) .and. histpago->(codop+str(nrocred))==mae_cred->(codop+str(nrocred)) // .and. histpago->cuota==x
      if fecult<histpago->fecha
         fecult:= histpago->fecha
      endif
      histpago->(dbSkip())
   EndDo
endif
Return fecult


******************
Function UltPago(x)
local fecult:=ctod('')
cta_cte->(ordSetFocus(1))
cta_cte->(dbSeek(mae_cred->(codop+str(nrocred))+Str(x,2),.f.))
While cta_cte->(!eof()) .and. cta_cte->(codop+str(nrocred))==mae_cred->(codop+str(nrocred)) .and. cta_cte->cuota==x
   if alltrim(cta_cte->userid)<>"SEG"
      if fecult<cta_cte->fecmov
         fecult:= cta_Cte->fecmov
      endif
   endif
   cta_cte->(dbSkip())
EndDo
Return fecult

******************
Function totPago(x)
local tpago:= 0
cta_cte->(ordSetFocus(1))
cta_cte->(dbSeek(mae_cred->(codop+str(nrocred))+Str(x,2),.f.))
While cta_cte->(!eof()) .and. cta_cte->(codop+str(nrocred))==mae_cred->(codop+str(nrocred)) .and. cta_cte->cuota==x
   if cta_cte->codint==2 .or. cta_cte->codint==4
      tpago+= cta_Cte->(haber-debe)
   endif
   cta_cte->(dbSkip())
EndDo
Return tpago


******************
Function GetMora(f)
local rta:= 0
if mae_cred->propio$NOPROPIO
   ifnil(@f,FecIniAct)
else
   ifnil(@f,myDate())
endif
if CuotaAdeu(mae_Cred->Cuotas) .and. VencimCuot(PrimCuotAdeu())<f
   rta:= (year(f)-year(VencimCuot(PrimCuotAdeu())))*12+(month(f)-month(VencimCuot(PrimCuotAdeu())))
   if day(VencimCuot(1))<day(f)
      rta++
   endif
endif
Return int(rta)

****************
/*Function VencimCuot(x)
Return incmonth(Mae_Cred->fecvto,x-1)*/

****************
Function VencimCuot(x)
//local rta:= incmonth(fstday(Mae_Cred->fecvto)+9,x-1) //siempre se saca sobre el dia 10
local rta:= incmonth(Mae_Cred->fecvto,x-1)
if mae_cred->codop=="PPC" .and. rta==ctod("10/10/2011") .and. (mydate()==ctod("11/10/2011"))
   return ctod("11/10/2011")
endif
if mae_cred->codop=="PP " .or. mae_cred->codop=="PPS" .or. mae_cred->codop$"PPC*PPR*PP1*PP2*PP3*PP4"
   //para que no lo afecten los cambios de vencimientos
   return rta
endif
if vtocred->(cmpreturn(myDate(),,2,.f.))
   if rta==vtocred->vtocred
      rta:= vtocred->nuevto
   endif
endif
Return rta


****************
Function PrimCuotAdeu()
Return int(Mae_Cred->(cuotas-cuotAdeu+1))

****************
Function nPrimCuotAdeu()
Rta:= PrimCuotAdeu()
if Rta>Mae_Cred->Cuotas
   Return Mae_Cred->Cuotas
endif
Return Rta


****************
Function CuotaAdeu(x)
Return PrimCuotAdeu()<=x

****************
Function nCalcCred(x,f)
* calcula el saldo de las cuotas a la fecha del dia
* con recargos a la fecha del dia f, si f es empty calcula saldo total
local rta:= {0,0,0,0}
local btarj:= {|| !PROPIO$NOPROPIO }
if Mae_cred->(cmpReturn(x,,1,.f.,,btarj))
   mae_cred->(ordSetFocus(1))
   while mae_cred->(!eof() .and. codsolic==x)
      if mae_cred->(Eval(btarj))
         mae_oper->(cmpReturn(mae_cred->codop,,1,.f.))
         if Empty(mae_cred->cancelado)
            for i:= 1 to mae_Cred->cuotas
               xvto:= vencimCuot(i)
               if xvto<myDate() .or. fstDay(xvto)==f
                  punitAux:= Punitorios(I,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,mae_oper->TasaInt/30))
                  saldoCuot:= SaldoCuota(I)
                  rta[1]+= Round(SaldoCuot*(1+punitAux),2)
                  rta[3]+= Round(SaldoCuot*(1+punitAux),2)
               else
                  rta[3]+= SaldoCuota(I)
               endif
            endFor
         endif
      endif
      mae_cred->(dbskip())
   enddo
endif
if Mae_cred->(cmpReturn(x,,2,.f.,,btarj))
   mae_cred->(ordSetFocus(2))
   while mae_cred->(!eof() .and. codgara==x)
      if mae_cred->(Eval(btarj))
         if Empty(mae_cred->cancelado)
            if mae_Cred->codsolic!=x //para los casos en que el garante es el solic.
               mae_oper->(cmpReturn(mae_cred->codop,,1,.f.))
               for i:= 1 to mae_Cred->cuotas
                  xvto:= vencimCuot(i)
                  if xvto<myDate() .or. fstDay(xvto)==f
                     punitAux:= Punitorios(I,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,mae_oper->TasaInt/30))
                     saldoCuot:= SaldoCuota(I)
                     rta[2]+= Round(SaldoCuot*(1+punitAux),2)
                     rta[4]+= Round(SaldoCuot*(1+punitAux),2)
                  else
                     rta[4]+= SaldoCuota(I)
                  endif
               endFor
            endif
         endif
      endif
      mae_cred->(dbskip())
   enddo
   mae_cred->(ordSetFocus(1))
endif
return rta

****************
Function CalculosCred(x,f)
* calcula el saldo de las cuotas a la fecha del dia
* con recargos a la fecha del dia f, si f es empty calcula saldo total
local rta:= {0,0,0,0}
local btarj:= {|| !PROPIO$NOPROPIO }
ifnil(@f,myDate())
if Mae_cred->(cmpReturn(x,,1,.f.,,btarj))
   mae_cred->(ordSetFocus(1))
   while mae_cred->(!eof() .and. codsolic==x)
      if mae_cred->(Eval(btarj))
         mae_oper->(cmpReturn(mae_cred->codop,,1,.f.))
         if Empty(mae_cred->cancelado)
            for i:= 1 to mae_Cred->cuotas
               if empty(f) .or. fstDay(vencimCuot(i))<=f
                  punitAux:= Punitorios(I,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,mae_oper->TasaInt/30))
                  saldoCuot:= SaldoCuota(I)
                  rta[1]+= Round(SaldoCuot*(1+punitAux),2)
                  rta[3]+= Round(SaldoCuot*(1+punitAux),2)
               else
                  rta[3]+= SaldoCuota(I)
               endif
            endFor
         endif
      endif
      mae_cred->(dbskip())
   enddo
endif
if Mae_cred->(cmpReturn(x,,2,.f.,,btarj))
   mae_cred->(ordSetFocus(2))
   while mae_cred->(!eof() .and. codgara==x)
      if mae_cred->(Eval(btarj))
         if Empty(mae_cred->cancelado)
            if mae_Cred->codsolic!=x //para los casos en que el garante es el solic.
               mae_oper->(cmpReturn(mae_cred->codop,,1,.f.))
               for i:= 1 to mae_Cred->cuotas
                  if empty(f) .or. fstDay(vencimCuot(i))<=f
                     punitAux:= Punitorios(I,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,mae_oper->TasaInt/30))
                     saldoCuot:= SaldoCuota(I)
                     rta[2]+= Round(SaldoCuot*(1+punitAux),2)
                     rta[4]+= Round(SaldoCuot*(1+punitAux),2)
                  else
                     rta[4]+= SaldoCuota(I)
                  endif
               endFor
            endif
         endif
      endif
      mae_cred->(dbskip())
   enddo
   mae_cred->(ordSetFocus(1))
endif
return rta


****************
Function Cal_Cred(cod,cre)
* calcula el saldo de las cuotas a la fecha del dia
* con recargos a la fecha del dia f, si f es empty calcula saldo total
/*           +-------------------- saldo del credito
             ³ +------------------ punitorios
             ³ ³                                           */
local rta:= {0,0}
local condescu:= .f. //ci_desc->(cmpReturn(cod+str(cre,10),,1,.f.)) 07/04/2004
f:= myDate()
if Mae_cred->(cmpReturn(cod+str(cre,10),,3,.f.))
   if mae_cred->propio$NOPROPIO
      f:= feciniact
   endif
   mae_oper->(cmpReturn(mae_cred->codop,,1,.f.))
   if empty(mae_Cred->cancelado)
      for i:= 1 to mae_Cred->cuotas
          if !condescu
             punitAux:= Punitorios(I,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,mae_oper->TasaInt/30))
             saldoCuot:= SaldoCuota(I)
             rta[1]+= Round(SaldoCuot*(1+punitAux),2)
             rta[2]+= Round(SaldoCuot*(1+punitAux),2)-saldoCuot
          else
             //agregado especial
             punitAux:= Punitorios(I,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,mae_oper->TasaInt/30))
             saldoCuot:= SaldoCuota(I)
             xpuni:= Round(SaldoCuot*(punitAux),2)
             yvto:= year(vencimcuot(i))
             do case
             case yvto<=1999
                xpuni:= xpuni-xpuni*0.75
             case yvto==2000
                xpuni:= xpuni-xpuni*0.55
             case yvto==2001
                xpuni:= xpuni-xpuni*0.30
             endcase
             if xpuni>0 .and. saldocuot>0
                xpuni:= round((mae_cred->impcuota+xpuni)-SaldoCuot,2)
             endif
             rta[1]+= Round(SaldoCuot+xpuni,2)
             rta[2]+= xpuni
          endif
      endFor
   endif
endif
return rta

***************************
Function SaldoCre()
local xdebe:= xhaber:= 0,xsen:= .f.
if !empty(mae_cred->cancelado)
   return 0
endif
cta_cte->(ordSetFocus(1))
cta_cte->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
While cta_cte->(!eof()) .and. cta_cte->(codop+str(nrocred))==mae_cred->(codop+str(nrocred))
   xdebe+=  cta_cte->debe
   xhaber+= cta_cte->haber
   cta_cte->(dbSkip())
EndDo
Return Round(xdebe-xhaber,2)



*************************************
*
* Anulación de comprobantes
*
Function Anula_Rec()
local dRec:= Space(14),scr:= saveScreen(),rtarj,rcred,fecrec
local pagostarj:= gastostarj:= pagoscred:= gastoscred:= 0
local descucred:= punicred:= 0
local _numrec
if !n_Login()
   Return
endif
if !Autorizado({"SUPER","SUPLENTE"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   return
endif
while .t.
   Cre:= 0
   Cod:= Space(3)
   nRecu(10,10,22,70)
   @ 10,11 Say "RECIBO B2 o B3 o B4 o B5 -> PARA SALTEAR NUMERACION"
   @ 11,11 Say "NRO.RECIBO INTERNO:" Color nGetColor(6) Get dRec Picture "@!" valid !empty(dRec)
   @ 12,10 Get Cod Picture "@!" Valid Cod=="   " .or. ayudaCred(@Cre,@Cod,1)  when left(dRec,5)=="B1-999" .or. allTrim(dRec)=="M1-0" .or. left(dRec,3)$"^B3-^B5-^"
   @ 12,22 Get Cre Picture "9999999999" Valid ayudaCred(@Cre,@Cod,2) when cod!="   "
   Read
   if lastkey()==27
      exit
   endif
   auxerror:= .f.
   if ALLTRIM(DREC)=="B2" .or. ALLTRIM(DREC)=="B3" .or. ALLTRIM(DREC)=="B4" .or. ALLTRIM(DREC)=="B5"
      If Confirm("Carga Anulado y saltea numeración?",{"No","Si"})==2
         Start_TTS()
	 do case
	 case ALLTRIM(DREC)=="B2"
            _numrec:= ActRecurso(8) // tomo numerador de recibos 8-SUC2 34->B3
	 case ALLTRIM(DREC)=="B3"
            _numrec:= ActRecurso(34) // tomo numerador de recibos 8-SUC2 34->B3
	 case ALLTRIM(DREC)=="B4"
	    _numrec:= ActRecurso(6) // tomo numerador de recibos 8-SUC2 34->B3
	 case ALLTRIM(DREC)=="B5"
            _numrec:= ActRecurso(65) // tomo numerador de recibos 8-SUC2 34->B3
         endcase
         reci_anu->(ndbAppend())
         replace reci_anu->RECIBO  with ALLTRIM(DREC)+"-"+AllTrim(Str(_numrec))
         replace reci_anu->USERID  with n_UserID()
         replace reci_anu->FECMOV  with myDate()
         replace reci_anu->FECHA   with myDate()
         reci_anu->(ndbunlock())
         reci_anu->(dbCommit())
         End_TTS()
      endif
      loop
   endif
   if empty(cod)
      if reci_anu->(cmpreturn(dRec,,1,.f.)) .and. allTrim(dRec)!="M1-0"
         Error("RECIBO YA ANULADO")
         LOOP
      endif
   endif
   if rec_dol->(cmpreturn(dtos(myDate())+dRec,,1,.f.))
      rrrrrr:= 0
      while rec_dol->(!Eof() .and. fecha==myDate() .and. recibo==dRec)
         if rec_dol->total>0 .and. rec_dol->tomado==0
            rrrrrr:= rec_dol->(recno())
            exit
         endif
         rec_dol->(dbSkip())
      enddo
      if rrrrrr>0
         @ 13,11 Say "PAGO    -> "+Str(rec_dol->total,10,2)
         if Confirm("ANULA?",{"SI","NO"})==1
            Start_TTS()
            reci_anu->(ndbAppend())
            replace reci_anu->RECIBO  with DREC
            replace reci_anu->USERID  with n_UserID()
            replace reci_anu->TPAGOS  with rec_dol->total
            replace reci_anu->FECMOV  with rec_dol->fecha
            replace reci_anu->FECHA   with myDate()
            reci_anu->(ndbunlock())
            reci_anu->(dbCommit())
            moracpag->(dbSetOrder(3))
            moracpag->(dbSeek(dtos(myDate())+dRec,.f.))
            while moracpag->(!Eof() .and. Recibo==dRec .and. FecPago==myDate())
               if cod=="   " .or. (moracpag->codop==cod .and. moracpag->nrocred==cre)
                  moracpag->(nRLock())
                  moracpag->(dbDelete())
                  moracpag->(ndbunlock())
                  moracpag->(dbCommit())
               endif
               moracpag->(dbSkip())
            enddo
            moracpag->(dbSetOrder(1))
            rec_dol->(nRLock())
            rec_dol->(dbDelete())
            rec_dol->(ndbunlock())
            rec_dol->(dbCommit())
            //anular pago de morat
            End_TTS()
         endif
         Loop
      endif
   endif
   rtarj:= cta_tarj->(cmpreturn(dRec,,3,.f.))
   rcred:= cta_cte->(cmpreturn(dRec,,3,.f.))
   nnRec:= SubStr(dRec,4)
   if Left(dRec,2)$"B3B5" .and. Val(nnRec)>0
      rjtar:= aj_tarj->(cmpReturn(dtos(myDate())+Str(Val(nnRec),10)+str(val(substr(dRec,2,1)),2),,3,.f.))
      aj_tarj->(dbSetOrder(3))
   else
      rjtar:= .f.
   endif
   if !(rtarj .or. rcred .or. rjtar)
      if Confirm("Recibo no registrado",{"Cancela","Carga anulado"})==2
         Start_TTS()
         reci_anu->(ndbAppend())
         replace reci_anu->RECIBO  with DREC
         replace reci_anu->USERID  with n_UserID()
         replace reci_anu->FECMOV  with myDate()
         replace reci_anu->FECHA   with myDate()
         reci_anu->(ndbunlock())
         reci_anu->(dbCommit())
         End_TTS()
      endif
      Loop
   endif
   pagostarj:= gastostarj:= pagoscred:= gastoscred:= descuTarj:= 0
   descucred:= punicred:= 0
   titu:= 0
   xcod:= '   '
   credi:= 0
   fecrec:= myDate()
   if rtarj
      //veo datos de tarjeta
      aTarj:= {}
      cta_tarj->(ordSetFocus(3))
      titu:= cta_tarj->titular
      while cta_tarj->(!eof() .and. nrorec==drec)
         if cta_Tarj->fecalt==fecrec
            do case
               case cta_tarj->codint==2
                  pagostarj+= cta_tarj->(haber-debe)
               case cta_tarj->codint==8
                  pagostarj+= cta_tarj->(haber-debe)
                  gastostarj+= cta_tarj->(haber-debe)
               case cta_tarj->codint==12
                  descuTarj+= cta_tarj->(haber-debe)
            endcase
            xpos:= aScan(aTarj,{|x| x[1]==cta_tarj->titular})  //aca seguir
            if xpos==0
               aAdd(aTarj,{cta_tarj->titular,cta_tarj->(recno())})
            else
               if aTarj[xpos,2]<cta_tarj->(recno())
                  aTarj[xpos,2]:= cta_tarj->(recno())
               endif
            endif
         endif
         cta_tarj->(dbSkip())
      enddo
      cta_tarj->(ordSetFocus(1))
      //controlar si hay movimientos posteriores en la cuenta corriente
      for xx:= 1 to len(aTarj)
         cta_tarj->(dbSeek(str(aTarj[xx,1],8),.f.))
         while cta_tarj->(!eof() .and. titular==aTarj[xx,1])
            if cta_tarj->(recno())>aTarj[xx,2]
               Error("Tarjeta: "+str(aTarj[xx,1],8),"con movimientos posteriores","en la cuenta corriente")
               auxerror:= .t.
               exit
            endif
            cta_tarj->(dbSkip())
         enddo
      endfor
      if auxerror
         Loop
      endif
   endif
   if rcred
      //veo datos de credito
      cta_cte->(ordSetFocus(3))
      if cod!="   "
         xcod:= cod
         credi:= cre
      else
         xcod:= cta_cte->codop
         credi:= cta_cte->nrocred
      endif
      //veo si no hay mas recibos sobre el/los creditos
      aCred:= {}
      while cta_cte->(!eof() .and. recibo==drec)
         if cta_cte->fecalt==fecrec .and. (cod=="   " .or. (cta_cte->codop==cod .and. cta_cte->nrocred==cre))
            do case
               case cta_cte->codint==2
                  pagoscred+= cta_cte->(haber-debe)
               case cta_cte->codint==3
                  punicred+= cta_cte->(debe-haber)
               case cta_cte->codint==4
                  descucred+= cta_cte->(haber-debe)
               case cta_cte->codint==5
                  gastoscred+= cta_cte->(debe-haber)
            endcase
            xpos:= aScan(aCred,{|x| x[1]==cta_cte->codop .and. x[2]==cta_cte->nrocred})  //aca seguir
            if xpos==0
               aAdd(aCred,{cta_cte->codop,cta_cte->nrocred,cta_cte->(recno())})
            else
               if aCred[xpos,3]<cta_cte->(recno())
                  aCred[xpos,3]:= cta_cte->(recno())
               endif
            endif
         endif
         cta_cte->(dbSkip())
      enddo
      cta_cte->(ordSetFocus(1))
      //controlar si hay movimientos posteriores en la cuenta corriente
      for xx:= 1 to len(aCred)
         cta_cte->(dbSeek(aCred[xx,1]+str(aCred[xx,2],10),.f.))
         while cta_cte->(!eof() .and. codop==aCred[xx,1] .and. nrocred==aCred[xx,2])
            if cta_cte->(recno())>aCred[xx,3]
               Error("Credito: "+aCred[xx,1]+str(aCred[xx,2],10),"con movimientos posteriores","en la cuenta corriente")
               auxerror:= .t.
               exit
            endif
            cta_cte->(dbSkip())
         enddo
      endfor
      if auxerror
         Loop
      endif
   endif
   if rjtar
      aLTarj:= {}
      xpagos:= 0
      xrr:= aj_tarj->(RecNo())
      While aj_tarj->(!Eof() .and. recibo==val(nnRec) .and. sucursal==val(substr(dRec,2,1)))
         if aj_tarj->fecmov==myDate()
	    if aj_tarj->codint==2
               xpagos+= aj_tarj->haber
	    endif
            xpos:= aScan(aLTarj,{|x| x[1]==aj_tarj->titular})  //aca seguir
            if xpos==0
               aAdd(aLTarj,{aj_tarj->titular,aj_tarj->(recno())})
            else
               if aLTarj[xpos,2]<aj_tarj->(recno())
                  aLTarj[xpos,2]:= aj_tarj->(recno())
               endif
            endif
         endif
         aj_tarj->(dbSkip())
      endDo
      //controlar si hay movimientos posteriores en la cuenta corriente
      for xx:= 1 to len(aLTarj)
         aj_tarj->(dbSetOrder(1))
         aj_tarj->(dbSeek(str(aLTarj[xx,1],8),.f.))
         while aj_tarj->(!eof() .and. titular==aLTarj[xx,1])
            if aj_tarj->(recno())>aLTarj[xx,2]
               Error("Tarjeta: "+str(aLTarj[xx,1],8),"con movimientos posteriores","en la cuenta corriente")
               auxerror:= .t.
               exit
            endif
            aj_tarj->(dbSkip())
         enddo
         aj_tarj->(dbSetOrder(3))
      endfor
      if auxerror
         Loop
      endif
      aj_tarj->(dbGoto(xrr))
      @ 13,11 Say "PAGO    -> "+Str(xpagos,10,2)
   else
      @ 12,11 Say "CREDITO -> "+xcod+'-'+allTrim(str(credi,10))
      @ 13,11 Say "         PAGO ->"+Str(pagosCred,10,2)
      @ 14,11 Say "   PUNITORIOS ->"+Str(puniCred,10,2)
      @ 15,11 Say "   DESCUENTOS ->"+Str(descuCred,10,2)
      @ 16,11 Say "       GASTOS ->"+Str(gastosCred,10,2)
      @ 17,11 Say "TARJETA -> " +str(titu,8)
      @ 18,11 Say "         PAGO ->"+Str(pagosTarj,10,2)
      @ 19,11 Say "       GASTOS ->"+Str(gastosTarj,10,2)
      @ 20,11 Say "   DESCUENTOS ->"+Str(descuTarj,10,2)
      @ 21,11 Say "TOTAL RECIBIDO ------->"+Str(pagosTarj+pagosCred,10,2)
   endif
   if Confirm("ANULA?",{"SI","NO"})==1
      Start_TTS()
      //buscar en archivo de eqxdni
      eqxdni->(dbsetorder(2)) //por recibo
      if eqxdni->(dbseek(drec,.f.))
         while eqxdni->(!eof() .and. recibo==drec)
	    eqxdni->(nrlock())
	    eqxdni->anulado:= .t.
            eqxdni->(ndbunlock())
            eqxdni->(dbCommit())
	    eqxdni->(dbskip())
	 enddo
      endif
      if rjtar
         While aj_tarj->(!Eof() .and. recibo==Val(nnRec))
            if aj_tarj->fecmov==myDate()
               reci_anu->(ndbAppend())
               replace reci_anu->RECIBO  with DREC
               replace reci_anu->USERID  with n_UserID()
               replace reci_anu->TPAGOS  with aj_tarj->haber
               replace reci_anu->FECMOV  with aj_tarj->fecmov
               replace reci_anu->FECHA   with myDate()
               replace reci_anu->titular with aj_tarj->titular
               reci_anu->(ndbunlock())
               reci_anu->(dbCommit())
               caj_tarj->(dbSeek(aj_tarj->titular))
               caj_tarj->(nRLock())
               replace caj_tarj->cancela with ctod('')
               caj_tarj->(ndbunlock())
               caj_tarj->(dbCommit())
               aj_tarj->(nRLock())
               aj_tarj->(dbDelete())
               aj_tarj->(ndbunlock())
               aj_tarj->(dbCommit())
            endif
            aj_tarj->(dbSkip())
         endDo
         morapag->(dbSetOrder(3))
         morapag->(dbSeek(dtos(fecrec)+dRec,.f.))
         while morapag->(!Eof() .and. Recibo==dRec .and. FecPago==fecrec)
            morapag->(nRLock())
            morapag->(dbDelete())
            morapag->(ndbunlock())
            morapag->(dbCommit())
            morapag->(dbSkip())
         enddo
         moratpag->(dbSetOrder(3))
         moratpag->(dbSeek(dtos(fecrec)+dRec,.f.))
         while moratpag->(!Eof() .and. Recibo==dRec .and. FecPago==fecrec)
            moratpag->(nRLock())
            moratpag->(dbDelete())
            moratpag->(ndbunlock())
            moratpag->(dbCommit())
            moratpag->(dbSkip())
         enddo
         moratpag->(dbSetOrder(1))
      else
         reci_anu->(ndbAppend())
         replace reci_anu->RECIBO  with DREC
         replace reci_anu->USERID  with n_UserID()
         replace reci_anu->TPAGOS  with pagostarj
         replace reci_anu->CPAGOS  with pagoscred
         replace reci_anu->TGASTOS with gastosTarj
         replace reci_anu->CGASTOS with gastosCred
         replace reci_anu->CDESCUE with descuCred
         replace reci_anu->CPUNITO with punicred
         replace reci_anu->TDESCUE with descuTarj
         replace reci_anu->FECMOV  with fecrec
         replace reci_anu->FECHA   with myDate()
         replace reci_anu->titular with titu
         replace reci_anu->codop   with xcod
         replace reci_anu->nrocred with credi
         reci_anu->(ndbunlock())
         reci_anu->(dbCommit())
	 ctarm->(dbsetorder(3))
	 ctarm->(dbseek(drec,.f.))
	 while ctarm->(!eof() .and. recibo==drec)
	    ctarm->(nrlock())
	    ctarm->(dbdelete())
	    ctarm->(ndbunlock())
	    ctarm->(dbcommit())
	    ctarm->(dbskip())
	 enddo
	 ctarm->(dbsetorder(1))
         cta_tarj->(cmpreturn(dRec,,3,.f.))
         cta_cte->(cmpreturn(dRec,,3,.f.))
         impupago->(cmpreturn(dtos(fecrec)+dRec,,2,.f.))
         if rtarj
            //borro datos de tarjeta
            if caj_tarj->(dbSeek(titu))
               caj_tarj->(nRLock())
               replace caj_tarj->cancela with ctod('')
               caj_tarj->(ndbunlock())
               caj_tarj->(dbCommit())
	    endif
            cta_tarj->(ordSetFocus(3))
            while cta_tarj->(!eof() .and. nrorec==drec)
               if cta_tarj->fecalt==fecrec
                  cta_tarj->(nRLock())
                  cta_tarj->(dbDelete())
                  cta_tarj->(ndbunlock())
                  cta_tarj->(dbCommit())
               endif
               cta_tarj->(dbSkip())
            enddo
            cta_tarj->(ordSetFocus(1))
            imputarj->(dbSetOrder(1))
            imputarj->(dbSeek(str(titu,8),.f.))
            while imputarj->(!Eof() .and. titular==titu)
               if imputarj->RECIBO==dRec
                  impuTarj->(nRLock())
                  impuTarj->(dbDelete())
                  impuTarj->(ndbunlock())
                  impuTarj->(dbCommit())
               EndIf
               imputarj->(dbSkip())
            EndDo
            moratpag->(dbSetOrder(3))
            moratpag->(dbSeek(dtos(fecrec)+dRec,.f.))
            while moratpag->(!Eof() .and. Recibo==dRec .and. FecPago==fecrec)
               moratpag->(nRLock())
               moratpag->(dbDelete())
               moratpag->(ndbunlock())
               moratpag->(dbCommit())
               moratpag->(dbSkip())
            enddo
            moratpag->(dbSetOrder(1))

            //reconstruyo cartas en liquidacion
            Liquida->(ordSetFocus(2))
            liquida->(cmpReturn(str(titu+1,8),,2,.t.))
            liquida->(dbSkip(-1))
            xCartas:= 0
            if liquida->Titular==titu
               Liquida->(nRLock())
               Replace Liquida->CarCancel with Liquida->CarCancel-Round(gastosTarj/Param->CartaTarj,0)
               Liquida->(ndbunlock())
               Liquida->(dbCommit())
            endif
         endif
         if rcred
            //borro datos de creditos
            aCredi:={}
            aGastosCER:= {}
            cta_cte->(ordSetFocus(3))
            while cta_cte->(!eof() .and. recibo==drec)
               if cta_Cte->fecalt==fecrec .and. (cod=="   " .or. (cta_cte->codop==cod .and. cta_cte->nrocred==cre))
                  xposi:=aScan(aCredi,{|x| x[1]==cta_cte->codop .and. x[2]==cta_cte->nrocred})
                  if xposi==0
                     aAdd(aCredi,{cta_Cte->codop,cta_cte->nrocred,0})
                     xposi:= len(aCredi)
                  endif
                  if cta_cte->codint==5
                     if alltrim(cta_cte->userid)=="CER" .or. alltrim(cta_cte->userid)=="CVS"
                        aAdd(aGastosCER,{cta_cte->fecalt,cta_Cte->codop,cta_cte->nrocred,cta_cte->(debe-haber),if(alltrim(cta_cte->userid)=="CER",12,21)})
                     else
                        if alltrim(cta_cte->userid)<>"QRT" .and. alltrim(cta_cte->userid)<>"TAV" .and. alltrim(cta_cte->userid)<>"SEG"
                           aCredi[xposi,3]+= cta_cte->(debe-haber)
                        endif
                     endif
                  endif
                  cta_cte->(nRLock())
                  cta_cte->(dbDelete())
                  cta_cte->(ndbunlock())
                  cta_cte->(dbCommit())
               endif
               cta_cte->(dbSkip())
            enddo
            cta_cte->(ordSetFocus(1))
            impupago->(ordSetFocus(2))
            while impupago->(!eof() .and. recibo==drec .and. fecha==fecrec)
               if cod=="   " .or. (impupago->codop==cod .and. impupago->nrocred==cre)
                  impupago->(nRLock())
                  impupago->(dbDelete())
                  impupago->(ndbunlock())
                  impupago->(dbCommit())
               endif
               impupago->(dbSkip())
            enddo
            impupago->(ordSetFocus(1))
            arecdol:= {}
            rec_dol->(dbSetOrder(1))
            if rec_dol->(cmpreturn(dtos(myDate())+dRec,,1,.f.))
               while rec_dol->(!Eof() .and. fecha==myDate() .and. recibo==dRec)
                  if rec_dol->total<0
                     rec_dol->(nrlock())
                     rec_dol->(aAdd(arecdol,{fecha2,recibo2,-total}))
                     rec_dol->(dbDelete())
                  endif
                  rec_dol->(dbSkip())
               enddo
            endif
            for rd:= 1 to len(arecdol)
               rec_dol->(cmpreturn(dtos(aRecDol[rd,1])+aRecDol[rd,2],,1,.f.))
               while rec_dol->(!Eof() .and. fecha==aRecDol[rd,1] .and. recibo==aRecDol[rd,2])
                  if rec_dol->total>0
                     rec_dol->(nrlock())
                     rec_dol->tomado:= rec_dol->tomado-aRecDol[rd,3]
                     exit
                  endif
                  rec_dol->(dbSkip())
               enddo
            endfor
            gastoscr->(dbSetOrder(1))  //  DTOS(FECHA)+CODOP+STR(NROCRED)
            for gt:= 1 to len(aGastosCER)
               gastoscr->(dbSeek(dtos(aGastosCER[gt,1])+aGastosCER[gt,2]+str(aGastosCER[gt,3],10),.f.))
               while gastoscr->(!Eof() .and. fecha==aGastosCER[gt,1] .and. codop==aGastosCER[gt,2] .and. nrocred==aGastosCER[gt,3])
                  if gastoscr->codigo==aGastosCER[gt,5]
                     if round(gastoscr->monto,2)==round(aGastosCER[gt,4],2)
                        gastoscr->(nrlock())
                        gastoscr->(dbDelete())
                        exit
                     endif
                  endif
                  gastoscr->(dbSkip())
               enddo
            endfor
            //reconstruyo cuotas adeudadas y
            //reconstruyo cartas en credito
            for xposi:= 1 to len(aCredi)
               xcodaux:= aCredi[xposi,1]
               crediaux:= aCredi[xposi,2]
               if mae_cred->(cmpReturn(xcodaux+Str(CrediAux,10),,3,.f.))
                  gastoscr->(dbSetOrder(1))  //  DTOS(FECHA)+CODOP+STR(NROCRED)
                  gastoscr->(dbSeek(dtos(fecrec)+xcodaux+str(crediaux,10),.f.))
                  auxigtojud:= 0
                  while gastoscr->(!Eof() .and. fecha==fecrec .and. codop==xcodaux .and. nrocred==crediaux)
                     if alltrim(gastoscr->recibo)==alltrim(drec) .and.  gastoscr->codigo==10
                        gastoscr->(nrlock())
                        auxigtojud+= gastoscr->monto
                        gastoscr->(dbDelete())
                     endif
                     gastoscr->(dbSkip())
                  enddo
                  Mae_Oper->(cmpReturn(xcodaux,,1,.f.))
                  mae_cred->(nRLock())
                  Replace mae_cred->Gastos with mae_Cred->Gastos+(aCredi[xposi,3]-auxigtojud)
                  mae_cred->(ndbunlock())
                  mae_Cred->(dbCommit())
                  //ver aca
                  cuotasAdeuCtrl:= 0
                  For I:= 1 To Mae_Cred->Cuotas
                      saldcuot:= Round(SaldoCuota(I)*(1+Punitorios(I,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,mae_oper->TasaInt/30))),2)
                      if abs(saldCuot)>=0.01
                         cuotasAdeuCtrl++
                      endif
                  EndFor
                  mae_cred->(nRLock())
                  Replace mae_cred->cuotAdeu  with cuotasAdeuCtrl
                  mae_cred->(ndbunlock())
                  mae_cred->(dbCommit())
               endif
               if en_ajc(xcodaux,CrediAux)
                  caj_cred->(nRLock())
                  replace caj_cred->cancela with ctod('')
                  caj_cred->(ndbunlock())
                  caj_cred->(dbCommit())
               endif
            endfor
            morapag->(dbSetOrder(3))
            morapag->(dbSeek(dtos(fecrec)+dRec,.f.))
            while morapag->(!Eof() .and. Recibo==dRec .and. FecPago==fecrec)
               if cod=="   " .or. (morapag->codop==cod .and. morapag->nrocred==cre)
                  morapag->(nRLock())
                  morapag->(dbDelete())
                  morapag->(ndbunlock())
                  morapag->(dbCommit())
               endif
               morapag->(dbSkip())
            enddo
            moracpag->(dbSetOrder(3))
            moracpag->(dbSeek(dtos(fecrec)+dRec,.f.))
            while moracpag->(!Eof() .and. Recibo==dRec .and. FecPago==fecrec)
               if cod=="   " .or. (moracpag->codop==cod .and. moracpag->nrocred==cre)
                  moracpag->(nRLock())
                  moracpag->(dbDelete())
                  moracpag->(ndbunlock())
                  moracpag->(dbCommit())
               endif
               moracpag->(dbSkip())
            enddo
            moracpag->(dbSetOrder(1))
         endif
      endif
      puntos->(dbSetOrder(2))
      puntos->(dbSeek(dtos(fecrec)+drec,.f.))
      while puntos->(!Eof() .and. fecha==fecrec .and. recibo==drec)
         puntos->(nrLock())
         puntos->(dbDelete())
         puntos->(ndbunlock())
         puntos->(dbCommit())
         puntos->(dbSkip())
         work()
      enddo
      puntos->(dbSetOrder(1))
      mazocli->(dbSetOrder(4))
      mazocli->(dbSeek(dtos(fecrec)+drec,.f.))
      while mazocli->(!Eof() .and. fecha==fecrec .and. recibo==drec)
         mazocli->(nrLock())
         mazocli->(dbDelete())
         mazocli->(ndbunlock())
         mazocli->(dbCommit())
         mazocli->(dbSkip())
         work()
      enddo
      mazocli->(dbSetOrder(1))
      //
      rec_Fac->(dbSeek(dtos(fecrec)+drec,.f.))
      while rec_fac->(!Eof() .and. fecha==fecrec .and. recibo==drec)
         if cod=="   " .or. (rec_Fac->codop==cod .and. rec_fac->nrocred==cre)
            rec_fac->(nrLock())
            rec_fac->(dbDelete())
            rec_fac->(ndbunlock())
            rec_fac->(dbCommit())
         endif
         rec_fac->(dbSkip())
      EndDo
      //promesas
      promesas->(dbSetOrder(2))
      while promesas->(dbSeek(dtos(fecrec)+drec,.f.))
         promesas->(nrLock())
         replace promesas->recibo with ""
         replace promesas->fecrecibo with ctod("")
         promesas->(ndbunlock())
         promesas->(dbCommit())
      endDo
      promesas->(dbSetOrder(1))
      if ventas->(cmpreturn(dtos(fecrec)+drec,,1,.f.))
         ventas->(nrlock())
         monopat->(nrlock())
         monopat->bolso := monopat->bolso + 1
         ventas->(dbDelete())
         dbunlockall()
         dbCommitall()
      endif
      End_TTS()
   endif
enddo
restore screen from scr
Return nil


Function bTotal(s)
local rn,tcec:= 0
if FIELD->CECOR<=FIELD->TOTAL .or. s
   rn:= recno()
   sum all cecor to tcec
   @ 23,40 Say "TOTAL CECOR:"+str(tcec,10,2)
   goto rn
endif
Return nil

Function nTotal()
local tcec:= 0
sum all cecor to tcec
Return tcec

Function kbdagregar()
Keyboard chr(K_ALT_A)
Return .t.

Function Cambia_Rec()
local dRec:= Space(14),scr:= saveScreen(),rtarj,rcred,fecrec
local pagostarj:= gastostarj:= pagoscred:= gastoscred:= 0
local descucred:= punicred:= 0
local _numrec
if !n_Login()
   Return
endif
if !Autorizado({"SUPER","SUPLENTE"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   return
endif
while .t.
   Cre:= 0
   Cod:= Space(3)
   fecrec:= myDate()
   nRecu(10,10,22,70)
   @ 11,11 Say "NRO.RECIBO INTERNO:" Color nGetColor(6) Get dRec Picture "@!" valid !empty(dRec)
   @ 12,10 Get Cod Picture "@!" Valid ayudaCred(@Cre,@Cod,1)
   @ 12,22 Get Cre Picture "9999999999" Valid ayudaCred(@Cre,@Cod,2) when cod!="   "
   @ 12,50 Say "Fecha:" Get fecRec valid !empty(fecRec)
   Read
   if lastkey()==27
      exit
   endif
   auxerror:= .f.
   if reci_anu->(cmpreturn(dRec,,1,.f.))
      Error("RECIBO YA ANULADO")
      LOOP
   endif
   rcred:= cta_cte->(cmpreturn(dRec,,3,.f.))
   nnRec:= SubStr(dRec,4)
   pagostarj:= gastostarj:= pagoscred:= gastoscred:= descuTarj:= 0
   descucred:= punicred:= 0
   titu:= 0
   xcod:= '   '
   credi:= 0
   if rcred
      //veo datos de credito
      cta_cte->(ordSetFocus(3))
      if cod!="   "
         xcod:= cod
         credi:= cre
      else
         xcod:= cta_cte->codop
         credi:= cta_cte->nrocred
      endif
      //veo si no hay mas recibos sobre el/los creditos
      aCred:= {}
      while cta_cte->(!eof() .and. recibo==drec)
         if cta_cte->fecalt==fecrec .and. cta_cte->codop==cod .and. cta_cte->nrocred==cre
            do case
               case cta_cte->codint==2
                  pagoscred+= cta_cte->(haber-debe)
               case cta_cte->codint==3
                  punicred+= cta_cte->(debe-haber)
               case cta_cte->codint==4
                  descucred+= cta_cte->(haber-debe)
               case cta_cte->codint==5
                  gastoscred+= cta_cte->(debe-haber)
            endcase
            xpos:= aScan(aCred,{|x| x[1]==cta_cte->codop .and. x[2]==cta_cte->nrocred})  //aca seguir
            if xpos==0
               aAdd(aCred,{cta_cte->codop,cta_cte->nrocred,cta_cte->(recno())})
            else
               if aCred[xpos,3]<cta_cte->(recno())
                  aCred[xpos,3]:= cta_cte->(recno())
               endif
            endif
         endif
         cta_cte->(dbSkip())
      enddo
      cta_cte->(ordSetFocus(1))
      //controlar si hay movimientos posteriores en la cuenta corriente
      for xx:= 1 to len(aCred)
         cta_cte->(dbSeek(aCred[xx,1]+str(aCred[xx,2],10),.f.))
         while cta_cte->(!eof() .and. codop==aCred[xx,1] .and. nrocred==aCred[xx,2])
            if cta_cte->(recno())>aCred[xx,3]
               Error("Credito: "+aCred[xx,1]+str(aCred[xx,2],10),"con movimientos posteriores","en la cuenta corriente")
               auxerror:= .t.
               exit
            endif
            cta_cte->(dbSkip())
         enddo
      endfor
      if auxerror
         Loop
      endif
   endif
   @ 12,11 Say "CREDITO -> "+xcod+'-'+allTrim(str(credi,10))
   @ 13,11 Say "         PAGO ->"+Str(pagosCred,10,2)
   @ 14,11 Say "   PUNITORIOS ->"+Str(puniCred,10,2)
   @ 15,11 Say "   DESCUENTOS ->"+Str(descuCred,10,2)
   @ 16,11 Say "       GASTOS ->"+Str(gastosCred,10,2)
   @ 17,11 Say "TOTAL RECIBIDO ------->"+Str(pagosTarj+pagosCred,10,2)
   if Confirm("CAMBIO?",{"SI","NO"})==1
     Start_TTS()
     cta_cte->(cmpreturn(dRec,,3,.f.))
     impupago->(cmpreturn(dtos(fecrec)+dRec,,2,.f.))
     //borro datos de creditos
     aCredi:={}
     aGastosCER:= {}
     cta_cte->(ordSetFocus(3))
     while cta_cte->(!eof() .and. recibo==drec)
        if cta_Cte->fecalt==fecrec .and. cta_cte->codop==cod .and. cta_cte->nrocred==cre
           xposi:=aScan(aCredi,{|x| x[1]==cta_cte->codop .and. x[2]==cta_cte->nrocred})
           if xposi==0
              aAdd(aCredi,{cta_Cte->codop,cta_cte->nrocred,0})
              xposi:= len(aCredi)
           endif
           if cta_cte->codint==5
              if alltrim(cta_cte->userid)=="CER" .or. alltrim(cta_cte->userid)=="CVS"
                 aAdd(aGastosCER,{cta_cte->fecalt,cta_Cte->codop,cta_cte->nrocred,cta_cte->(debe-haber),if(alltrim(cta_cte->userid)=="CER",12,21)})
              else
                 if alltrim(cta_cte->userid)<>"QRT" .and. alltrim(cta_cte->userid)<>"TAV"
                    aCredi[xposi,3]+= cta_cte->(debe-haber)
                 endif
              endif
           endif
           cta_cte->(nRLock())
           cta_cte->(dbDelete())
           cta_cte->(ndbunlock())
           cta_cte->(dbCommit())
        endif
        cta_cte->(dbSkip())
     enddo
     cta_cte->(ordSetFocus(1))
     impupago->(ordSetFocus(2))
     while impupago->(!eof() .and. recibo==drec .and. fecha==fecrec)
        if impupago->codop==cod .and. impupago->nrocred==cre
           impupago->(nRLock())
           impupago->(dbDelete())
           impupago->(ndbunlock())
           impupago->(dbCommit())
        endif
        impupago->(dbSkip())
     enddo
     impupago->(ordSetFocus(1))
     arecdol:= {}
     rec_dol->(dbSetOrder(1))
     if rec_dol->(cmpreturn(dtos(myDate())+dRec,,1,.f.))
        while rec_dol->(!Eof() .and. fecha==myDate() .and. recibo==dRec)
           if rec_dol->total<0
              rec_dol->(nrlock())
              rec_dol->(aAdd(arecdol,{fecha2,recibo2,-total}))
              rec_dol->(dbDelete())
           endif
           rec_dol->(dbSkip())
        enddo
     endif
     for rd:= 1 to len(arecdol)
        rec_dol->(cmpreturn(dtos(aRecDol[rd,1])+aRecDol[rd,2],,1,.f.))
        while rec_dol->(!Eof() .and. fecha==aRecDol[rd,1] .and. recibo==aRecDol[rd,2])
           if rec_dol->total>0
              rec_dol->(nrlock())
              rec_dol->tomado:= rec_dol->tomado-aRecDol[rd,3]
              exit
           endif
           rec_dol->(dbSkip())
        enddo
     endfor
     gastoscr->(dbSetOrder(1))  //  DTOS(FECHA)+CODOP+STR(NROCRED)
     for gt:= 1 to len(aGastosCER)
        gastoscr->(dbSeek(dtos(aGastosCER[gt,1])+aGastosCER[gt,2]+str(aGastosCER[gt,3],10),.f.))
        while gastoscr->(!Eof() .and. fecha==aGastosCER[gt,1] .and. codop==aGastosCER[gt,2] .and. nrocred==aGastosCER[gt,3])
           if gastoscr->codigo==aGastosCER[gt,5]
              if round(gastoscr->monto,2)==round(aGastosCER[gt,4],2)
                 gastoscr->(nrlock())
                 gastoscr->(dbDelete())
                 exit
              endif
           endif
           gastoscr->(dbSkip())
        enddo
     endfor

     //reconstruyo cuotas adeudadas y
     //reconstruyo cartas en credito
     for xposi:= 1 to len(aCredi)
        xcodaux:= aCredi[xposi,1]
        crediaux:= aCredi[xposi,2]
        if mae_cred->(cmpReturn(xcodaux+Str(CrediAux,10),,3,.f.))
           gastoscr->(dbSetOrder(1))  //  DTOS(FECHA)+CODOP+STR(NROCRED)
           gastoscr->(dbSeek(dtos(fecrec)+xcodaux+str(crediaux,10),.f.))
           auxigtojud:= 0
           while gastoscr->(!Eof() .and. fecha==fecrec .and. codop==xcodaux .and. nrocred==crediaux)
              if alltrim(gastoscr->recibo)==alltrim(drec) .and.  gastoscr->codigo==10
                 gastoscr->(nrlock())
                 auxigtojud+= gastoscr->monto
                 gastoscr->(dbDelete())
              endif
              gastoscr->(dbSkip())
           enddo
           Mae_Oper->(cmpReturn(xcodaux,,1,.f.))
           mae_cred->(nRLock())
           Replace mae_cred->Gastos with mae_Cred->Gastos+(aCredi[xposi,3]-auxigtojud)
           mae_cred->(ndbunlock())
           mae_Cred->(dbCommit())
           //ver aca
           cuotasAdeuCtrl:= 0
           For I:= 1 To Mae_Cred->Cuotas
               saldcuot:= Round(SaldoCuota(I)*(1+Punitorios(I,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,mae_oper->TasaInt/30))),2)
               if abs(saldCuot)>=0.01
                  cuotasAdeuCtrl++
               endif
           EndFor
           mae_cred->(nRLock())
           Replace mae_cred->cuotAdeu  with cuotasAdeuCtrl
           mae_cred->(ndbunlock())
           mae_cred->(dbCommit())
        endif
        if en_ajc(xcodaux,CrediAux)
           caj_cred->(nRLock())
           replace caj_cred->cancela with ctod('')
           caj_cred->(ndbunlock())
           caj_cred->(dbCommit())
        endif
     endfor
     morapag->(dbSetOrder(3))
     morapag->(dbSeek(dtos(fecrec)+dRec,.f.))
     while morapag->(!Eof() .and. Recibo==dRec .and. FecPago==fecrec)
        if morapag->codop==cod .and. morapag->nrocred==cre
           morapag->(nRLock())
           morapag->(dbDelete())
           morapag->(ndbunlock())
           morapag->(dbCommit())
        endif
        morapag->(dbSkip())
     enddo
     moracpag->(dbSetOrder(3))
     moracpag->(dbSeek(dtos(fecrec)+dRec,.f.))
     while moracpag->(!Eof() .and. Recibo==dRec .and. FecPago==fecrec)
        if moracpag->codop==cod .and. moracpag->nrocred==cre
           moracpag->(nRLock())
           moracpag->(dbDelete())
           moracpag->(ndbunlock())
           moracpag->(dbCommit())
        endif
        moracpag->(dbSkip())
     enddo
     moracpag->(dbSetOrder(1))
     puntos->(dbSetOrder(2))
     puntos->(dbSeek(dtos(fecrec)+drec,.f.))
     while puntos->(!Eof() .and. fecha==fecrec .and. recibo==drec)
        puntos->(nrLock())
        puntos->(dbDelete())
        puntos->(ndbunlock())
        puntos->(dbCommit())
        puntos->(dbSkip())
        work()
     enddo
     puntos->(dbSetOrder(1))
     //
     rec_Fac->(dbSeek(dtos(fecrec)+drec,.f.))
     while rec_fac->(!Eof() .and. fecha==fecrec .and. recibo==drec)
        if rec_Fac->codop==cod .and. rec_fac->nrocred==cre
           rec_fac->(nrLock())
           rec_fac->(dbDelete())
           rec_fac->(ndbunlock())
           rec_fac->(dbCommit())
        endif
        rec_fac->(dbSkip())
     EndDo
     //promesas
     promesas->(dbSetOrder(2))
     while promesas->(dbSeek(dtos(fecrec)+drec,.f.))
        promesas->(nrLock())
        replace promesas->recibo with ""
        replace promesas->fecrecibo with ctod("")
        promesas->(ndbunlock())
        promesas->(dbCommit())
     endDo
     promesas->(dbSetOrder(1))
     if ventas->(cmpreturn(dtos(fecrec)+drec,,1,.f.))
        ventas->(nrlock())
        monopat->(nrlock())
        monopat->bolso := monopat->bolso + 1
        ventas->(dbDelete())
        dbunlockall()
        dbCommitall()
     endif
     End_TTS()
   endif
enddo
restore screen from scr
Return nil
