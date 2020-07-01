#Include 'inkey.ch'

**********

Procedure Seteo_Impresora(nVeloci,cParida,nBDatos,nBStop)
If !Com_Open(nPuertoPrint,256,2048) .or. !Com_Init(nPuertoPrint,nVeloci,cParida,nBDatos,nBStop)
   Error("No puedo Utilizar este Puerto",Str(nPuertoPrint))
Else
   Com_Soft(nPuertoPrint,.T.)
endif
Return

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

