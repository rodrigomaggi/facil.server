#Include 'Inkey.Ch'
#Include 'Print.Ch'
Local Pant:=SaveScreen()
Private Mes:=Month(Date()),Ano:=Year(Date()),Hoja
Carred(.f.)
Private Empresa:='FAMA S.R.L.'
Cls
While .t.
   Cajas(7,10,9,40)
   @8,11 Say 'Ingrese per¡odo:' Get Mes Picture '99' Range 1,12
   @8,31 Say '/' Get Ano Picture '9999' Valid Ano>1990
   Read
   If LastKey()=K_ESC
      DbCloseAll()
      Restore Screen From Pant
      Return
   EndIf
   Select Aj_Cred
   ordSetFocus(1) // Por nro. de cr‚dito
   Select Mae_Cred
   ordSetFocus(3) // Por nro. de cr‚dito
   StartPrn()
   Hoja:=1
   Tit_LibIva()
   DbGoTop()
   TInteres:=TCapCuo:=0
   While !Eof()
      If !En_Acc_Jud(CodOp,NroCred) .or. Aj_Cred->FecMov>LstDay(CtoD('01/'+Str(Mes,2)+'/'+Str(Ano,4)))
         nCuo:=Cuota_Mes(Mes,Ano)
         If nCuo<>0
            If Prow()>60
               Eject
               Tit_LibIva()
            EndIf
            CapCuo:=Capital/Cuotas
            Interes:=ImpCuota-Capital/Cuotas
            IvaInt:=Interes*nII(CtoD('01/'+Str(Mes,2)+'/'+Str(Ano,4)))
            SetComp(.t.)
            ?CodOp,NroCred,GetSolic(CodSolic),Factura,Str(nCuo,2),VencimCuot(nCuo),;
            Transform(CapCuo,'@E 999,999.999'),;
            Transform(Interes,'@E 999,999.999'),;
            Transform(IvaInt,'@E 999,999.999'),;
            Transform(CapCuo+Interes,'@E 999,999.999')
            SetComp(.f.)
            TCapCuo+=CapCuo
            TInteres+=Interes
         EndIf
      EndIf
      DbSkip()
   EndDo
   ?Replicate('-',130)
   ?Space(72)+'Totales ->',Transform(TCapCuo,'@E 999,999.999'),;
   Transform(TInteres,'@E 999,999.999'),;
   Transform(TInteres*nII(CtoD('01/'+Str(Mes,2)+'/'+Str(Ano,4))),'@E 999,999.999'),;
   Transform(TCapCuo+TInteres,'@E 999,999.999')
   ?Replicate('-',130)
   Eject
   Select Cta_Cte
   ordSetFocus(2) // Por fecha de movimiento
   DbSeek(DtoS(CtoD('01/'+Str(Mes,2)+'/'+Str(Ano,4))),.f.)
   Fec_Ini:=CtoD('31/12/99')
   Fec_Fin:=CtoD('')
   Rec_Ini:=Rec_Fin:=Space(14)
   Tot_Puni:=Tot_Gasto:=0
   While !Eof() .and. Month(FecAlt)=Mes
      If FecAlt<Fec_Ini .and. !Empty(Recibo)
         Fec_Ini:=FecAlt
         Rec_Ini:=Recibo
      EndIf
      If FecAlt>=Fec_Fin .and. !Empty(Recibo)
         Fec_Fin:=FecAlt
         Rec_Fin:=Recibo
      EndIf
      If CodInt=3
         Tot_Puni+=Debe-Haber
      EndIf
      If CodInt=5
         Tot_Gasto+=Debe-Haber
      EndIf
      DbSkip()
   EndDo
   ?nExpande('Informe de punitorios y gastos')
   ?nNegrita(Empresa)
   ?'Correspondiente al mes '+Str(Mes,2)+' del a¤o '+Str(ano,4)
   ?Replicate('-',80)
   ?'Primer recibo:'+Rec_Ini
   ?'Ultimo recibo:'+Rec_Fin
   ?'Total punitorios:'+Transform(Tot_Puni,'@E 999,999.999')
   ?'Total gastos....:'+Transform(Tot_Gasto,'@E 999,999.999')
   ?Replicate('-',80)
   Eject
   EndPrn()
EndDo

**********

Procedure Tit_LibIva()
?nExpande('Libro iva ventas')
?nNegrita(Empresa)
?'Correspondiente al mes '+Str(Mes,2)+' del a¤o '+Str(ano,4)+Space(10)+'Hoja:'+Str(Hoja++,2)
?Replicate('-',130)
?'C¢d Cr‚dito    Cliente                                  Factura      Cuota   Vence Monto Cuota     Interes    Iva Int. Total Cuota'
// 999 9999999999 XXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXX XXXXXXXXXXXXXX XX 99/99/99 999,999.999 999,999.999 999,999.999 999,999.999
?Replicate('-',130)
Return

**********

Function En_Acc_Jud(Cod,Cred)
Return Aj_Cred->(CmpReturn(Cod+Str(Cred),,1,.f.))

**********

Function Cuota_Mes(M,A)
Local F1:=CtoD('01/'+Str(M,2)+'/'+Str(A,4))
Local Cuota:=0
If Rangos(F1,VencimCuot(1),VencimCuot(Cuotas))
   For I:=1 To Cuotas
      If Rangos(VencimCuot(I),F1,LstDay(F1))
         Cuota:=I
         Exit
      EndIf
   EndFor
EndIf
Return Cuota

**********

Function GetSolic(Cod)
Return Mae_Cli->(CmpReturn(Cod,{|| Nombre},1,.f.))

**********

Function VencimCuot(x)
Return incmonth(Mae_Cred->fecvto,x-1)

**********

