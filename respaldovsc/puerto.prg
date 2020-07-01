#Include 'Inkey.Ch'

**********

Procedure Seteo_Impresora(nVeloci,cParida,nBDatos,nBStop)
If !Com_Open(nPuertoPrint,256,2048) .or. !Com_Init(nPuertoPrint,nVeloci,cParida,nBDatos,nBStop)
   Error("No puedo Utilizar este Puerto",Str(nPuertoPrint))
Else
   Com_Soft(nPuertoPrint,.T.)
endif
Return

**********

Procedure Seteo_Scanner(nVeloci,cParida,nBDatos,nBStop)
If !Com_Open(nPuertoScan,100,2048) .or. !Com_Init(nPuertoScan,nVeloci,cParida,nBDatos,nBStop)
   Error("No puedo Utilizar este puerto",Str(nPuertoScan))
Else
   Com_Hard(nPuertoScan,.T.)
Endif
Return

**********

Procedure ActivaMen()
If !Empty(_Scanner)
   Set Key 284 To ControlScaner()
   KeySec(284,1,-1)
EndIf
Return

**********

Procedure DesActivaMen()
If !Empty(_Scanner)
   keySec()
EndIf
Return

**********

Function ControlScaner()

Local cBuscar, nPos
Local cCad  :=Com_Read(nPuertoScan)

cCadScan+=cCad

If !Empty(cCadScan)
   DesactivaMen()

   While !Empty(cCadScan)
      cCadScan := StrTran(cCadScan,Chr(10),'')
      nPos   :=At(Chr(K_ENTER),cCadScan)
      If nPos<>0
         cBuscar :=SubStr(cCadScan,1,nPos-2)
         cCadScan:=SubStr(cCadScan,nPos+1)
         If (Left(cBuscar,8)='A0000000'.and.Mae_Pre->(CmpReturn(Val(SubStr(cBuscar,9,4)),,1,.f.))) .or. ;
            (Mae_Pre->(CmpReturn(cBuscar,,8,.f.)).and.ControlRepetido())
            If FijarPosicion()
               Borrar()
               CargaPrecio()
               ReCalculo(.T.)
               nEstado:=1
               Keyboard(Chr(K_DOWN))
            EndIf
         Else
            Beep_End()
            Error('Art¡culo escaneado no encontrado','en archivo de precios','Verifique !!!')
         Endif
      Else
         Exit
*        Beep_End()
*        Error('Art¡culo escaneado no encontrado','en archivo de precios','Verifique !!!')
*        cCadScan := ''
      Endif
   Enddo
   ActivaMen()
EndIf
Return

**********

Function FijarPosicion()
Local Actual:=(TmpFact)->(Recno())
nUltimo:=0
If Empty((TmpFact)->Mf_Codigo)
   nUltimo:=(TmpFact)->(Recno())
Else
   (TmpFact)->(DbGoTop())
   While !(TmpFact)->(Eof())
      If Empty((TmpFact)->Mf_Codigo)
         nUltimo:=(TmpFact)->(Recno())
         Exit
      Endif
      (TmpFact)->(DbSkip())
   Enddo
Endif
If nUltimo=0 .and. cLetra='T'
   (TmpFact)->(nDbAppend())
   nUltimo:=(TmpFact)->(Recno())
EndIf
Return nUltimo<>0

**********

Function CargaPrecio()
(TmpFact)->Mf_Codigo  := Mae_Pre->Mp_Codigo
(TmpFact)->Mf_Descri  := Mae_Pre->Mp_Denom
(TmpFact)->Mf_Marc    := Mae_Pre->Mp_Marca
(TmpFact)->Mf_Linea   := Mae_Pre->Mp_Linea
(TmpFact)->Mf_PreUni  := GetPre(_PVenta3,Mayorista,nIva)
(TmpFact)->Mf_PreNeto := GetPre(_PVenta3,Mayorista,1)
(TmpFact)->Mf_Cantid := 1
Return

**********

Function ControlRepetido()

Local vActual:=Mae_Pre->(Recno())
Local vOrden :=Mae_Pre->(IndexOrd())
Local vDato  :=Mae_Pre->Mp_CodBar
Local Buf
Local Rta:=.f.

Mae_Pre->(DbSetOrder(8))
Mae_Pre->(DbSkip())
If Mae_Pre->Mp_CodBar<>vDato
   Mae_Pre->(DbGoTo(vActual))
   Rta := .T.
Else
   aStru:={}
   Mae_Pre->(DbGoTo(vActual))
   While !Mae_Pre->(Eof()) .And. Mae_Pre->Mp_CodBar==vDato
      AaDd(aStru,Mae_Pre->Mp_Denom)
      Mae_Pre->(DbSkip())
   EndDo
   Buf := SaveScreen(10, 10, 18, 70)
   Cajas(10,10,17,69,"Seleccionar Articulos Repetidos")
   vOp:=Achoice(13,11,16,68,aStru)
   If vOp=0
      vOp=1
   Endif
   Mae_Pre->(DbGoTo(vActual))
   Mae_Pre->(DbSkip(vOp-1))
   RestScreen(10, 10, 18, 70, Buf)
   Rta := .T.
Endif
Mae_Pre->(DbSetOrder(vOrden))
Return Rta

**********

Function ConsultaError()

Bb:=Com_Read(nPuertoPrint)
If !Empty(Bb)
  Errort("Algun error ocurrio")
  While Bb<>""
    Do Case
    Case Bb==""
      ErrorT("Impresora Ocupada","Espere un instante")
    Case Bb==""
      ErrorT("Impresora DesOcupada","Lista para imprimir")
    OtherWise
      Errort("Error Desconocido")
      Exit
    EndCase
    Bb:=Com_Read(nPuertoPrint)
  EndDo
EndIf

**********

Function FinalImpresion()

Local Cont:=0

Var:=Com_sCount(nPuertoPrint)
While Var>0
  Cont++
  Var:=Com_sCount(nPuertoPrint)
  Inkey(.1)
  If Cont>30
    nCom_Send(nPuertoPrint,""+chr(10))
    Cont:=0
  Endif
Enddo

**********

Function nCom_Send(nPuerto,Cad)

Local Aa:='',Cont:=0

If vLpt
  Set Console Off
  Set Print On
  ?? Cad
  Set Console On
  Set Print Off
Else
  Aa:=Com_Send(nPuerto,Cad)
  While Aa>0
    Errort("Impresora muy Ocupada","Espere unos Segundos....!")
    Aa:=Com_Send(nPuerto,Right(Cad,aa))
    ConsultaError()
    Work()
  Enddo
  While Com_Soft_R(nPuerto)
    Inkey(.1)
    Cont++
    If Cont>600
      nCom_Send(nPuerto,""+chr(10))
    Endif
  Enddo
Endif
Return

**********

Function InicialiaImp()

nCom_Send(nPuertoPrint,chr(27)+"@")
nCom_Send(nPuertoPrint,chr(27)+"c5"+chr(0))
nCom_Send(nPuertoPrint,chr(27)+"c6"+chr(0))
nCom_Send(nPuertoPrint,chr(27)+"c0"+chr(2))
Return

**********

