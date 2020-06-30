#INCLUDE "PRINT.CH"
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
aReci:= {}
while !Eof()
   xcred:= codop+str(nrocred)
   xjudi:= caj_cred->(dbSeek(xcred,.f.))
   if xjudi
      xcanjudi:= !empty(caj_cred->cancela) //.and. caj_cred->cancela<ctod('31/05/98')
      xfecjudi:= caj_cred->cancela
   else
      xcanjudi:= .f.
      xfecjudi:= ctod('')
   endif
   rrr:= recno()
   xsaldo:= 0
   fcanc:= ctod('')
   fultmov:= ctod('')
   aRecib:= {}
   while !Eof() .and. codop+str(nrocred)==xcred
      xSaldo+= debe-haber
      if codint==2 .and. fcanc<cta_Cte->fecalt
         fcanc:= cta_Cte->fecalt
      endif
      if fultmov<cta_Cte->fecalt
         fultmov:= cta_Cte->fecalt
      endif
      if !Empty(cta_cte->recibo) .and. cta_cte->recibo="B3"
         if aScan(aRecib,cta_cte->recibo)==0
            aAdd(aRecib,cta_cte->recibo)
         endif
      endif
      skip
   enddo
   if xjudi
      if !(Abs(xSaldo)<0.02 .and. xcanjudi .and. !Empty(fcanc))
         for iii:= 1 to len(aRecib)
            if aScan(aReci,aRecib[iii])==0
               aAdd(aReci,aRecib[iii])
            endif
         endfor
      endif
   endif
   Say(xcred,maxrow(),0)
EndDo
startprn()
for iii:= 1 to len(aReci)
   ? aReci[iii]
endfor
? len(aReci)
eject
endprn()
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
