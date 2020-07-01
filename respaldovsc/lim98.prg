#INCLUDE "PRINT.CH"
//PROGRAMA UTILIZADO EL 6-12-95 A ULTIMA HORA (20:00) RODRIGO
REQUEST DBFNTXAX
AX_SetRdd("DBFNTXAX")
carred(.f.)
select caj_cred
set order to 1
select mae_Cred
set order to 3
select esttrasp
set order to 1
select histpago
select impupago
set order to 1
select impuhist
go bottom
rih:= recno()
select cta_hist
select cta_cte
set order to 1
go top
while !Eof()
   xcred:= codop+str(nrocred)
   xjudi:= caj_cred->(dbSeek(xcred,.f.))
   if xjudi
      xcanjudi:= !empty(caj_cred->cancela) .and. caj_cred->cancela<ctod('31/08/98')
      xfecjudi:= caj_cred->cancela
   else
      xcanjudi:= .f.
      xfecjudi:= ctod('')
      dbSkip()
      Say(xcred,maxrow(),0)
      Loop
   endif
   rrr:= recno()
   xsaldo:= 0
   fcanc:= ctod('')
   fultmov:= ctod('')
   while !Eof() .and. codop+str(nrocred)==xcred
      xSaldo+= debe-haber
      if codint==2 .and. fcanc<cta_Cte->fecalt
         fcanc:= cta_Cte->fecalt
      endif
      if fultmov<cta_Cte->fecalt
         fultmov:= cta_Cte->fecalt
      endif
      skip
   enddo
   if Abs(xSaldo)<0.02 .and. !Empty(fcanc) .and. fultmov<ctod('31/08/98') .and. if(xjudi,xcanjudi,.t.)
      //saldo cero
      dbgoto(rrr)
      while !Eof() .and. codop+str(nrocred)==xcred
         nRLock()
         if codint==2
            //es un pago
            histpago->(ndbAppend())
            replace histpago->codop   with cta_cte->codop
            replace histpago->nrocred with cta_cte->nrocred
            replace histpago->fecha   with cta_cte->fecalt
            replace histpago->cuota   with cta_cte->cuota
            histpago->(dbUnLock())
         endif
         CopiaReg("cta_cte","cta_hist")
         dbDelete()
         dbUnLock()
         skip
      enddo
      select impupago
      dbSeek(xcred,.f.)
      while !Eof() .and. codop+str(nrocred)==xcred
         nRLock()
         CopiaReg("impupago","impuhist")
         dbDelete()
         dbUnLock()
         skip
      endDo
      if mae_Cred->(dbSeek(xcred,.f.))
         mae_cred->(nrLock())
         replace mae_cred->cuotadeu with 0
         replace mae_cred->cancelado with fcanc
         mae_Cred->(dbUnLock())
      endif
      select cta_cte
   endif
   Say(xcred,maxrow(),0)
EndDo
select impuhist
dbgoto(rih+1)
while !Eof()
   xcred:= codop+str(nrocred)
   if cuota>0 .and. mae_Cred->(dbSeek(xcred,.f.))
      vtocta:= fstday(VencimCuot(cuota))
      if esttrasp->(dbSeek(impuhist->codop+str(year(vtocta),4)+str(month(vtocta),2),.f.))
         esttrasp->(nrLock())
      else
         esttrasp->(ndbAppend())
         replace esttrasp->codop with impuhist->codop
         replace esttrasp->mes   with month(vtocta)
         replace esttrasp->ano   with year(vtocta)
      endif
      replace esttrasp->CAPITAL     with esttrasp->CAPITAL+impuhist->CAPITAL
      replace esttrasp->INTERES     with esttrasp->INTERES+impuhist->INTERES
      replace esttrasp->PUNITORIOS  with esttrasp->PUNITORIOS+impuhist->PUNITORIOS
      replace esttrasp->GASTOSREC   with esttrasp->GASTOSREC+impuhist->GASTOSREC
      replace esttrasp->DESCUENTOS  with esttrasp->DESCUENTOS+impuhist->DESCUENTOS
   endif
   skip
   Say(xcred,maxrow(),0)
endDo
Return

Function VencimCuot(x)
Return incmonth(Mae_Cred->fecvto,x-1)

Function CopiaReg(dbf1,dbf2)
aaa:= &(dbf1)->(GetaField3())
&(dbf2)->(PutaField3(aaa))
Return

*******************************************************************
FUNCTION GETAFIELD3()
LOCAL RTA:= ARRAY(FCOUNT())
FOR I:= 1 TO FCOUNT()
    RTA[I]:= FIELDGET(I)
ENDFOR
RETURN RTA

PROCEDURE PUTAFIELD3(AF)
NDBAPPEND()
FOR I:= 1 TO FCOUNT()
    IF AF[I]<>NIL
       FIELDPUT(I,AF[I])
    ENDIF
ENDFOR
UNLOCK
RETURN
