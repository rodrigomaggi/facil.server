#include "print.ch"

function trcred()

fec1:= date()
nRecu(5,5,7,50)
@ 6,6 Say "Fecha a traspasar" Get fec1 valid !empty(fec1)
read
if lastkey()==27
   return
endif
/*
pru:= "f:\"
nuse(pru+"car_caja",{pru+"CODCAJ",pru+"FECCAJ",pru+"COFECAJ",pru+"CAJA_OP",pru+"CAJA_RC",pru+"CAR_CAJ1"},.t.,.t.)
*/

aTipoGas:= {}

tgast:=  {0,0,0,0,0,0,0,0,0,0,0,0,0}
tRecGas:= 0
tCtaCte:= 0
xtotopa3:= 0
xtotopgv:= 0
xtotopdch:= 0
xtotopccp:= 0
xtotegrcht:= 0

aChTerc:= {}
aChProp:= {}

select opago
dbSetOrder(3)
dbSeek(dtos(fec1),.f.)
while !eof() .and. fecegr<=fec1
   if !anulada
      xInterno:= ActRecurso(47)
      if anticipo>0
         xnota:= "O.P."+alltrim(str(opago->Id))+"/"+alltrim(opago->firma)+"/"+alltrim(opago->detalle)
         if opago->codint==7
            xActuCaja(opago->tipogas,fec1,opago->anticipo,0,xnota,opago->id,0,.F.,,,xInterno)
         else
            xActuCaja(_ap,fec1,opago->anticipo,0,xnota,opago->id,0,.F.,,,xInterno)
         endif
      endif
      if chterc>0
         //agregar el detalle de cheques de terceros.
         aCh:= DetaCh(opago->id,fec1)
         for ggg:= 1 to len(aCh)
            do case
            case aCh[ggg,3]==1
               cheq_ter->(dbGoto(aCh[ggg,1]))
               if cheq_Ter->nrodeop<>1
                  xnota:= "CH:"+cheq_Ter->nrocheque+" O.P."+alltrim(str(opago->Id))+"/"+alltrim(cheq_ter->depos_cta)
                  xActuCaja(_vad,fec1,aCh[ggg,2],0,xnota,opago->id,0,.F.,,cheq_ter->VTOCHEQUE,xInterno)
               endif
            case aCh[ggg,3]==2
               cheq_ter->(dbGoto(aCh[ggg,1]))
               if cheq_Ter->nrodeop<>1
                  xnota:= "REC.CH:"+cheq_Ter->nrocheque+" O.P."+alltrim(str(opago->id))
                  xActuCaja(_vad,fec1,aCh[ggg,2],0,xnota,opago->id,0,.F.,,cheq_ter->VTOCHEQUE,xInterno)
               endif
            case aCh[ggg,3]==3
               chtpac->(dbGoto(aCh[ggg,1]))
               cheq_Ter->(cmpreturn(chtpac->nrocheque,,2,.f.))
               if cheq_Ter->nrodeop<>1
                  xnota:= "A CTA.CH:"+chtpac->nrocheque+" O.P."+alltrim(str(opago->id))
                  xActuCaja(_vad,fec1,aCh[ggg,2],0,xnota,opago->id,0,.F.,,cheq_ter->VTOCHEQUE,xInterno)
               endif
            endcase
         endfor
      endif
      if chprop>0
         //agregar el detalle de cheques propios
         mae_bank->(dbSetOrder("OPFIL")) //STR(NROOP,5)+STR(NROOPER,2)
         mae_bank->(dbSeek(str(opago->id,5),.f.))
         while mae_bank->(!Eof() .and. nroop==opago->id)
            xnota:= "CH:"+mae_bank->nrocheque+" O.P."+alltrim(str(opago->Id))+"/"+alltrim(mae_bank->firma)
            xActuCaja(_chtr,fec1,mae_bank->importeche,0,xnota,opago->id,0,.F.,,mae_bank->vtocheque,xInterno)
            mae_bank->(dbSkip())
            work()
         enddo
      endif
      if tipogas<>0
         do case
         case codint==8
            //facturas en cuenta corriente
            ctaprov->(dbSetOrder(2))
            ctaprov->(dbSeek(str(opago->id,10),.f.))
            while ctaprov->(!Eof() .and. nroop==opago->id)
               if ctaprov->codint<>4 //descuento
                  xnota:= "O.P."+alltrim(str(opago->Id))+"/F."+alltrim(ctaprov->nrocomp)+"/"+alltrim(opago->firma)
                  //_av
                  xActuCaja(opago->ctadev,fec1,0,ctaprov->haber,xnota,opago->id,0,.F.,,,xInterno)
               else
                  xnota:= "O.P."+alltrim(str(opago->Id))+"/"+alltrim(opago->firma)
                  xActuCaja(_DPC,fec1,ctaprov->haber,0,xnota,opago->id,0,.F.,,,xInterno)
               endif
               ctaprov->(dbSkip())
               work()
            enddo
         case codint==7
            //compras con iva pendientes de pago
            xnota:= "O.P."+alltrim(str(opago->Id))+"/F."+alltrim(opago->compr)+"/"+alltrim(opago->firma)+"/"+alltrim(opago->detalle)
            xActuCaja(_cpp,fec1,0,opago->(efectivo+chterc+chprop+recgas+anticipo),xnota,opago->id,0,.F.,,,xInterno)
         otherwise
            xnota:= "O.P."+alltrim(str(opago->Id))+"/"+alltrim(opago->firma)+"/"+alltrim(opago->detalle)+"/"+alltrim(opago->compr)
            xActuCaja(tipogas,fec1,0,opago->(efectivo+chterc+chprop+recgas+anticipo),xnota,opago->id,0,.F.,,,xInterno)
         endcase
      else
         do case
         case codint==1
            //operaciones a3
            cambioch->(cmpreturn(opago->compr,,1,.f.))
            xnota:= "O.P."+alltrim(str(opago->Id))+"/"+alltrim(opago->compr)+"/"+alltrim(opago->firma)
            xActuCaja(_vad,fec1,0,opago->(efectivo+chterc+chprop+recgas+anticipo)+cambioch->(NETO+IVAINS+IVANOINS),xnota,opago->id,0,.F.,,,xInterno)
            xActuCaja(_cgm,fec1,cambioch->neto,0,xnota,opago->id,0,.F.,,,xInterno)
            xActuCaja(_ivadebito,fec1,cambioch->(IVAINS+IVANOINS),0,xnota,opago->id,0,.F.,,,xInterno)
         case codint==3
            //pagos de devoluciones de cheques
            if cheq_Ter->(cmpreturn(padr(alltrim(substr(opago->compr,4)),10),,2,.f.))
               if cheq_Ter->nrodeop<>1
                  xnota:= "O.P."+alltrim(str(opago->Id))+"/"+alltrim(opago->detalle)+"/"+alltrim(opago->firma)
                  xActuCaja(_vad,fec1,0,opago->(efectivo+chterc+chprop+recgas+anticipo),xnota,opago->id,0,.F.,,,xInterno)
               endif
            endif
         case codint==4
            //orden de pago a abogado
            xabog:= ABOGADO->(cmpreturn(opago->abogado,{|| nombre },1,.f.))
            xNota:= "O.P."+alltrim(str(opago->Id))+"/GTO JUD. "+xabog
            xActuCaja(_gasjud[opago->abogado],fec1,0,opago->(efectivo+chterc+chprop+recgas+anticipo),xNota,0,0,.F.,,,xInterno)
         case codint==5
            //egreso de ch.terc.
            if opago->ingotros<>0
               xnota:= "EGR.CH.TER.  /OP."+alltrim(str(opago->id))
               xActuCaja(_VAD,fec1,0,opago->ingotros,xnota,opago->id,0,.F.,,fec1,xInterno)
            endif
            ctaban->(dbSetOrder(1))
            ctaban->(dbSeek(opago->id,.f.))
            while ctaban->(!Eof() .and. nroop==opago->id)
               if alltrim(ctaban->codmov)=="DCT"
                  xnota:= "DEP.CH:"+ctaban->compid+"/OP."+alltrim(str(opago->id))
                  xActuCaja(_movbco,fec1,0,ctaban->debe,xnota,opago->id,0,.F.,,fec1,xInterno)
               endif
               ctaban->(dbSkip())
               work()
            enddo

         case codint==6
            //cambio de cheque propio
            ctaban->(dbSetOrder(1))
            ctaban->(dbSeek(opago->id,.f.))
            while ctaban->(!Eof() .and. nroop==opago->id)
               if alltrim(ctaban->codmov)=="CAM"
                  xnota:= "CAM.CH:"+ctaban->compid+"/OP."+str(opago->id)
                  xActuCaja(_movbco,fec1,0,ctaban->debe,xnota,opago->id,0,.F.,,fec1,xInterno)
               endif
               ctaban->(dbSkip())
               work()
            enddo

         endcase
      endif
      xnota:= "O.P."+alltrim(str(opago->Id))+"/"+alltrim(opago->firma)+"/"+alltrim(opago->detalle)
      xActuCaja(_RecGas,fec1,opago->recgas,0,xnota,opago->id,0,.F.,,,xInterno)
   endif
   dbSkip()
enddo

return

FUNCTION xActuCaja(codi,fechas,de,ha,mNota,mNro_op,mNro_Rec,Modif,Automa,FechaA,xInterno)
local ca:= select()
if !(codi==0 .or. de+ha==0)
   ActuCaja(codi,fechas,de,ha,mNota,mNro_op,mNro_Rec,Modif,Automa,FechaA,xInterno)
   select (ca)
endif
return xInterno

Function DetaCh(xop,fec1)
   local ca:= select()
   local xtot:= 0
   local ximpo:= 0
   local aRec:= {}
   local aCheques:= {}
   chtpac->(dbSetOrder(1))
   select cheq_ter
   dbSetOrder("OPOP")
   if dbSeek(str(xop,5),.f.)
      While !Eof() .and. nro_op==xop
         if cheq_ter->pagoacta<>0
            chtpac->(dbSeek(str(xop,10)+cheq_ter->nrocheque,.f.))
            ximpo:= chtpac->importe
            aAdd(aRec,chtpac->(recno()))
         else
            ximpo:= cheq_Ter->importe_ch
         endif
         cheq_ter->(aAdd(aCheques,{recno(),ximpo,1}))
         dbSkip()
      enddo
   endif
   xtot:= 0
   dbSetOrder("CHEQ_TE3")
   if dbSeek(xop,.f.)
      While !Eof() .and. dev_nroop==xop
         if cheq_ter->pagoacta<>0
            chtpac->(dbSeek(str(xop,10)+cheq_ter->nrocheque,.f.))
            ximpo:= chtpac->importe
            aAdd(aRec,chtpac->(recno()))
         else
            ximpo:= cheq_Ter->importe_ch
         endif
         cheq_ter->(aAdd(aCheques,{recno(),ximpo,2}))
         xtot+= ximpo
         dbSkip()
      enddo
   endif
   if chtpac->(dbSeek(str(xop,10),.f.))
      While chtpac->(!Eof() .and. nroop==xop)
         if aScan(aRec,chtpac->(recno()))==0
            chtpac->(aAdd(aCheques,{recno(),chtpac->importe,3}))
         endif
         chtpac->(dbSkip())
      enddo
   endif
   select (ca)
return aCheques

*********************
Function ActRecurso(x,lpt,tprn)
Local rta
//rta:= val(recursos->(cmpReturn(x,{|| nRLock(),lpt:= ObtPuertoForm(x),tprn:= ObtTparaF(x),Field->NUMERO:= Field->NUMERO+1,ndbunlock(),dbCommit(),Field->NUMERO},1,.f.)))
rta:= val(recursos->(cmpReturn(x,{|| nRLock(),lpt:= pLaser,tprn:= 1,Field->NUMERO:= Field->NUMERO+1,ndbunlock(),dbCommit(),Field->NUMERO},1,.f.)))
Return Rta
