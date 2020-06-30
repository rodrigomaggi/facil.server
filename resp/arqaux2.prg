#include "print.ch"
#include "inkey.ch"

Function CajaAcumJuntas(fec1)

conacum:= .t.

__SaldoAcum:= 0
__Saldo:= 0
__Ingr:= 0
__Egre:= 0

__PSaldoAcum:= 0
__PSaldo:= 0
__PIngr:= 0
__PEgre:= 0

__DSaldoAcum:= 0
__DSaldo:= 0
__DIngr:= 0
__DEgre:= 0

__BSaldoAcum:= 0
__BSaldo:= 0
__BIngr:= 0
__BEgre:= 0

__NSaldoAcum:= 0
__NSaldo:= 0
__NIngr:= 0
__NEgre:= 0

__ESaldoAcum:= 0
__ESaldo:= 0
__EIngr:= 0
__EEgre:= 0

startprn(.f.,1)
SetOrientation(1)
? nExpande(empresa)
?
? nNegrita("Planilla de Caja Total,nExpande(dtoc(fec1))
?
setcomp(.t.)
? "컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴"
? "MOVIMIENTOS                                        ACUM.TOTAL ACUM.PESOS ACUM.DOLAR ACUM.EUROS"
? "컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴"
setcomp(.f.)
    //12345678901234567890123456789012345678901234567890 1234567890 1234567890 1234567890
select arqueos
dbsetorder(1)
select salCaj
dbSetOrder(1)
set relation to id into arqueos
dbSeek(dtos(fec1),.t.)
dbSkip(-1)

auxfec:= salcaj->fecha
xsalini:= 0
xpsalini:= 0
xdsalini:= 0
xbsalini:= 0
xbnsalini:= 0
while salCaj->(!bof() .and. fecha==auxfec)
   xsalini+= salCaj->Saldo
   xpsalini+= salCaj->PSaldo
   xdsalini+= salCaj->DSaldo
   xbsalini+= salCaj->BSaldo
   xbnsalini+= salCaj->BNSaldo
   salcaj->(dbskip(-1))
enddo

__SaldoAcum:= 0
__Saldo:= xsalini
__SaldoAnt:= xsalini

__PSaldoAcum:= 0
__PSaldo:= xpsalini
__PSaldoAnt:= xpsalini

__DSaldoAcum:= 0
__DSaldo:= xdsalini
__DSaldoAnt:= xdsalini

__BSaldoAcum:= 0
__BSaldo:= xbsalini
__BSaldoAnt:= xbsalini

__NSaldoAcum:= 0
__NSaldo:= xbnsalini
__NSaldoAnt:= xbnsalini

aCodInt:= {}
mcdeta->(dbSeek(xarq,.f.))
while mcdeta->(!Eof() .and. id==xarq)
   aIng:= {0,0,0,0,0}
   aEgr:= {0,0,0,0,0}
   xsaldo:= getSaldoAnt(mcdeta->codint,xarq,fec1,mcdeta->nota,@aIng,@aEgr)
   xsaldo[1]+= mcdeta->debe-mcdeta->haber
   xsaldo[2]+= (mcdeta->debe-mcdeta->haber)-((mcdeta->ddebe-mcdeta->dhaber)+(mcdeta->bdebe-mcdeta->bhaber)+(mcdeta->bndebe-mcdeta->bnhaber))
   xsaldo[3]+= mcdeta->ddebe-mcdeta->dhaber
   xsaldo[4]+= mcdeta->bdebe-mcdeta->bhaber
   xsaldo[5]+= mcdeta->bndebe-mcdeta->bnhaber
   __SaldoAcum+= xsaldo[1]
   __PSaldoAcum+= xsaldo[2]
   __DSaldoAcum+= xsaldo[3]
   __BSaldoAcum+= xsaldo[4]
   __NSaldoAcum+= xsaldo[5]
   setComp(.t.)
   ? padr(alltrim(mcdeta->Nota),50,"."),sstr(xsaldo[1],10,2),sstr(xsaldo[2],10,2),sstr(xsaldo[3],10,2)
   setComp(.f.)
   aAdd(aCodInt,mcdeta->nota)
   __Ingr+= mcdeta->debe+aIng[1]
   __Egre+= mcdeta->haber+aEgr[1]
   __Saldo+= mcdeta->(debe-haber)

   __PIngr+= mcdeta->(debe-(ddebe+bdebe+bndebe))+aIng[2]
   __PEgre+= mcdeta->(haber-(dhaber+bhaber+bnhaber))+aEgr[2]
   __PSaldo+= mcdeta->((debe-(ddebe+bdebe+bndebe))-(haber-(dhaber+bhaber+bnhaber)))

   __DIngr+= mcdeta->ddebe+aIng[3]
   __DEgre+= mcdeta->dhaber+aEgr[3]
   __DSaldo+= mcdeta->(ddebe-dhaber)

   __BIngr+= mcdeta->bdebe+aIng[4]
   __BEgre+= mcdeta->bhaber+aEgr[4]
   __BSaldo+= mcdeta->(bdebe-bhaber)

   __NIngr+= mcdeta->bNdebe+aIng[5]
   __NEgre+= mcdeta->bNhaber+aEgr[5]
   __NSaldo+= mcdeta->(bNdebe-bNhaber)
   mcdeta->(dbSkip())
   work()
enddo
//mostrar los acumulados de las cuentas que no tuvieron movimientos en el dia
if conacum
   aNotas:= getCodInt(xarq,fec1)
   for i := 1 to len(aNotas)
      if ascan(aCodint,{|x| alltrim(x) == alltrim(aNotas[i])})==0
         aIng:= {0,0,0,0,0}
         aEgr:= {0,0,0,0,0}
         xsaldo:= getSaldoAnt(nil,xarq,fec1,aNotas[i],@aIng,@aEgr)
         __SaldoAcum+= xsaldo[1]
         __PSaldoAcum+= xsaldo[2]
         __DSaldoAcum+= xsaldo[3]
         __BSaldoAcum+= xsaldo[4]
         __NSaldoAcum+= xsaldo[5]

         __Ingr+= aIng[1]
         __Egre+= aEgr[1]

         __PIngr+= aIng[2]
         __PEgre+= aEgr[2]

         __DIngr+= aIng[3]
         __DEgre+= aEgr[3]

         __BIngr+= aIng[4]
         __BEgre+= aEgr[4]

         __NIngr+= aIng[5]
         __NEgre+= aEgr[5]

         if xsaldo[1]<>0 .or. xsaldo[2]<>0 .or. xsaldo[3]<>0 .or. xsaldo[4]<>0 .or. xsaldo[5]<>0
            setcomp(.t.)
            ? padr(alltrim(aNotas[i]),50,'.'),sstr(xsaldo[1],10,2),sstr(xsaldo[2],10,2),sstr(xsaldo[3],10,2)
            setcomp(.f.)
         endif
      endif
   endfor
endif
if conacum
   setComp(.t.)
   ? padr("TOT.GRAL.    " ,50),str(__Ingr,10,2)    ,str(__Egre,10,2)
   ? padr("TOT.GRAL. $  " ,50),str(__PIngr,10,2)    ,str(__PEgre,10,2)
   ? padr("TOT.GRAL U$D " ,50),str(__DIngr,10,2)    ,str(__DEgre,10,2)
   setComp(.f.)
else
   setComp(.t.)
   ? padr("TOT.GRAL.    " ,50),str(__Ingr,10,2)    ,str(__Egre,10,2),str(__PIngr,8,2)    ,str(__PEgre,8,2),str(__DIngr,8,2)    ,str(__DEgre,8,2)
   setComp(.f.)
endif
?
if conacum
   select arqueos
   dbsetorder(1)
   select salCaj
   dbSetOrder(1)
   set relation to id into arqueos
   set filter to arqueos->caja==_caja
   dbSeek(dtos(fstday(fec1)),.t.)
   dbSkip(-1)
   __SaldoAnt:= Saldo
   __PSaldoAnt:= PSaldo
   __DSaldoAnt:= DSaldo
   __BSaldoAnt:= BSaldo
   __NSaldoAnt:= BNSaldo
   ? nExpande("SALDO ANTERIOR: "+str(__SaldoAnt,10,2)+" $"+str(__PSaldoAnt,10,2)+" U$S"+str(__DSaldoAnt,10,2))
else
   ? nExpande("SALDO ANTERIOR: "+str(__SaldoAnt,10,2)+" $"+str(__PSaldoAnt,10,2)+" U$S"+str(__DSaldoAnt,10,2))
endif
?
? nExpande("SALDO ACTUAL..: "+str(__Saldo,10,2)+" $"+str(__PSaldo,10,2)+" U$S"+str(__DSaldo,10,2))
eject
endprn(1,.f.,,,,pLaser)
return

Function getCodInt(xarq,fec1)
local arta:= {}
local ca:= select()
select mcdeta
dbSetOrder(1)
select arqueos
dbSetOrder(2)
dbSeek(dtos(fstday(fec1)),.t.)
While !Eof() .and. fecha<fec1
   if id<>xarq
      select mcdeta
      dbSeek(arqueos->id,.f.)
      while !Eof() .and. id==arqueos->id
         if ascan(aRta,{|x| alltrim(x) == alltrim(mcdeta->nota)})==0
            aAdd(aRta,alltrim(mcdeta->nota))
         endif
         dbSkip()
      enddo
      select arqueos
   endif
   dbSkip()
enddo
dbsetorder(1)
select (ca)
Return aRta

Function sStr(n,l,d)
local rta
if n==0
   rta:= space(l)
else
   rta:= str(n,l,d)
endif
Return rta


FUNCTION movCaja(xcodint,xarq,fechas,de,ha,mNota,xmodo,aCodInt,dde,dha,bde,bha,bnde,bnha,ede,eha,conacum)
if (de+ha<>0) .or. (dde+dha<>0) .or. (bde+bha<>0) .or. (bnde+bnha<>0) .or. (ede+eha<>0)
   __Saldo+= de-ha
   __Ingr+= de
   __Egre+= ha

   __PSaldo+= (de-ha)-((Dde-Dha)+(Bde-Bha)+(BNde-BNha)+(Ede-Eha))
   __PIngr+= de-((Dde)+(Bde)+(BNde)+(Ede))
   __PEgre+= ha-((Dha)+(Bha)+(BNha)+(Eha))

   __DSaldo+= Dde-Dha
   __DIngr+= Dde
   __DEgre+= Dha

   __BSaldo+= Bde-Bha
   __BIngr+= Bde
   __BEgre+= Bha

   __NSaldo+= Bnde-Bnha
   __NIngr+= Bnde
   __NEgre+= Bnha

   __ESaldo+= Ede-Eha
   __EIngr+= Ede
   __EEgre+= Eha

   if conacum
      xsaldo:= getSaldoAnt(xcodint,xarq,fechas,mnota)
      xsaldo[1]+= de-ha
      xsaldo[2]+= (de-ha)-((Dde-Dha)+(Bde-Bha)+(BNde-BNha))
      xsaldo[3]+= Dde-Dha
      xsaldo[4]+= Bde-Bha
      xsaldo[5]+= Bnde-Bnha
      xsaldo[6]+= Ede-Eha
      __SaldoAcum+= xsaldo[1]
      __PSaldoAcum+= xsaldo[2]
      __DSaldoAcum+= xsaldo[3]
      __BSaldoAcum+= xsaldo[4]
      __NSaldoAcum+= xsaldo[5]
      __ESaldoAcum+= xsaldo[6]
      setComp(.t.)
      ? padr(alltrim(mNota),50,"."),sstr(xsaldo[1],10,2),sstr(xsaldo[2],10,2),sstr(xsaldo[3],10,2),sstr(xsaldo[6],10,2)
      setComp(.f.)
   else
      setComp(.t.)
      ? padr(alltrim(mNota),50,"."),sstr(de,10,2),sstr(ha,10,2),sstr(de-(Dde+Bde+BNde+Ede),8,2),sstr(ha-(Dha+Bha+BNha+Eha),8,2),sstr(Dde,8,2),sstr(Dha,8,2),sstr(Ede,8,2),sstr(Eha,8,2)
      setComp(.f.)
   endif
   aAdd(aCodInt,mnota)
   if xmodo
      mcdeta->(ndbAppend())
      mcdeta->id:= xarq
      mcdeta->codint:= xcodint
      mcdeta->nota:= alltrim(mNota)
      mcdeta->debe:= de
      mcdeta->haber:= ha
      mcdeta->Ddebe:= Dde
      mcdeta->Dhaber:= Dha
      mcdeta->Bdebe:= Bde
      mcdeta->Bhaber:= Bha
      mcdeta->BNdebe:= Bnde
      mcdeta->BNhaber:= Bnha
      mcdeta->Edebe:= Ede
      mcdeta->Ehaber:= Eha
   endif
endif
return nil

Function getSaldoAnt(xcodint,xarq,fechas,xnota,aIng,aEgr)
local rta:= {0,0,0,0,0,0}
local ca:= select()
local r1,r2
aIng:= {0,0,0,0,0,0}
aEgr:= {0,0,0,0,0,0}
select mcdeta
r1:= recno()
dbSetOrder(1)
select arqueos
r2:= recno()
dbSetOrder(2)
dbSeek(dtos(fstday(fechas)),.t.)
While !Eof() .and. fecha<fechas
   if id<>xarq .and. caja==_caja
      select mcdeta
      dbSeek(arqueos->id,.f.)
      while !Eof() .and. id==arqueos->id
         if alltrim(nota)==alltrim(xnota)
            rta[1]+= debe-haber
            rta[2]+= (debe-haber)-((bdebe-bhaber)+(ddebe-dhaber)+(bndebe-bnhaber))
            rta[3]+= ddebe-dhaber
            rta[4]+= bdebe-bhaber
            rta[5]+= bndebe-bnhaber
            rta[6]+= edebe-ehaber
            aIng[1]+= debe
            aIng[2]+= (debe)-((bdebe)+(ddebe)+(bndebe)+(edebe))
            aIng[3]+= ddebe
            aIng[4]+= bdebe
            aIng[5]+= bndebe
            aIng[6]+= edebe
            aEgr[1]+= haber
            aEgr[2]+= (haber)-((bhaber)+(dhaber)+(bnhaber)+(ehaber))
            aEgr[3]+= dhaber
            aEgr[4]+= bhaber
            aEgr[5]+= bnhaber
            aEgr[6]+= ehaber
         endif
         dbSkip()
      enddo
      select arqueos
   endif
   dbSkip()
enddo
dbsetorder(1)
dbGoto(r2)
select mcdeta
dbgoto(r1)
select (ca)
Return rta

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
rec_Fac->(dbSeek(dtos(fr)+nr))
While rec_fac->(!Eof() .and. fecha==fr .and. alltrim(recibo)==alltrim(nr))
   tp+= rec_fac->totp
   td+= rec_fac->totd
   tb+= rec_fac->totb
   fpp+= rec_fac->pesos
   fpd+= rec_fac->dolar
   fpb+= rec_fac->bonos
   fpbn+= rec_fac->lecop
   benpun+= rec_fac->benef
   rec_fac->(dbSkip())
EndDo
Return {benpun,tp,td,fpp,fpd,fpb,tb,0,fpbn}

Function enqueAbo(xAbo,xfec,xcodop,xnrocred,xtitu)
local rta:= 0
if xtitu==nil
   //credito
   cam_abo->(dbSetOrder(2))
   if cam_abo->(dbSeek(xcodop+str(xnrocred,10),.f.))
      rta:= cam_abo->abogant
      while cam_abo->(!Eof() .and. codop==xcodop .and. nrocred==xnrocred .and. fecha<=xfec)
         rta:= cam_abo->abognue
         cam_abo->(dbSkip())
      enddo
   endif
else
   //tarjeta
   cam_abo->(dbSetOrder(1))
   if cam_abo->(dbSeek(str(xtitu,8),.f.))
      rta:= cam_abo->abogant
      while cam_abo->(!Eof() .and. titular==xtitu .and. fecha<=xfec)
         rta:= cam_abo->abognue
         cam_abo->(dbSkip())
      enddo
   endif
endif
if rta==0
   rta:= xabo
endif
Return rta
