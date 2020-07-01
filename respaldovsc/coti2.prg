#include "inkey.ch"
#include "memoedit.ch"
#include "print.ch"

Procedure main()
Local aDatos:= {}, aIndices:= {}
Local campos:={},descris:={},indices:={}
local control:={".T. ",".T. ",".T. ",".T. "}
local aKey:= {}
local tmp,op
_UltDni:= 0
_Descu:= 0
cls
carred()
BorraAux()
Private Gstation:=Right(lnetname(),8)
tirap:= {}
_lstVal:= 0
_strVal:= ""
_curVal:= 0
_lstOper:= " "
_Deci:= 2
Setfec()
Setcal()

nUSE("puertos",{"puertos1"},.T.,.t.)
__laser:= GetPrn("LASER")
pLaser:= __laser //+upper(alltrim(lnetname()))+".PRN"
if upper(alltrim(lnetname()))==":10.0"
   pLaser:= "/datos/sistema/spooler/"
endif

pRecibos    := GetPrn("RECIBOS") //+upper(alltrim(lnetname()))+".PRN"
pRecLeg     := GetPrn("RECLEG") //+upper(alltrim(lnetname()))+".PRN"
pFacturas   := GetPrn("FACTURAS") //+upper(alltrim(lnetname()))+".PRN"
pFacturas   := GetPrn("FACTURAS") //+upper(alltrim(lnetname()))+".PRN"
pChorroTinta:= GetPrn("CHORROT") //+upper(alltrim(lnetname()))+".PRN"
pContinuos:= plaser
prnDef(pLaser)

FACIL:= "/datos/sistema/facil/"
nFecha:= date()
nUSE("ctabca",{"ctabca1"},.T.,.t.)
nUSE(FACIL+"mae_cli",{FACIL+"Mae_Cli1",FACIL+"Mae_Cli2"},.T.,.t.)
nUSE("bancos",{"tocodban","denoban"},.T.,.t.)
nUSE("cheq_ter",{"ctefec","cheq","vencimto","egresoch","fechacar","opop","cheq_te1","cheq_te2"},.T.,.t.)
nUSE("tab_banc",{"tabcod","tabcaja"},.T.,.t.)
nUse("Empresas",{"Empresa1","Empresa2"},.t.,.t.)
/*
nUSE("Barrios",{"Barrios1","Barrios2"},.t.,.t.)
nUse("SitEmpre",{"SitEmpr1","SitEmpr2"},.t.,.t.)
*/
nUse("CambioCh",{"CambioC1","CambioC2"},.t.,.t.)
nUse("Recursos",{"Recurso1"},.t.,.t.)
nUse("numauto",{},.t.,.t.)
nuse("cotiza",{},.t.,.t.)
tmpntx:= ""
tmp:= getnomdbfaux("cot")
copy stru to (tmp)
nuse()
nuse(tmp,{},.f.,.t.,,"COTAUX")
cl1:= "Cliente"
cl2:= "Librador"
aCtrl:= {}


aAdd(campos,'{"CLIENTE"        ,"M"  ,"Wcheq()","AyuCliCarga(Cliente,cl1,24,1)"}')
aAdd(campos,'{"CLI2"           ,"M"  ,"Wcli()" ,"AyuCliCarga(Cli2,cl2,24,1,1)"}')
aAdd(campos,'{"CODBANCO"       ,"M"  ,".T.","ayubco(codbanco)"}')
aAdd(campos,'{"NROCHEQUE"      ,"M"  ,".T.","valicheq(nrocheque,codbanco)"}')
aAdd(campos,'{"IMPORTE"        ,"M"  ,".T.",".T."}')
aAdd(campos,'{"FONDOGAR"       ,"M"  ,".T.",".T."}')
aAdd(campos,'{"FECVENC"        ,"M"  ,".T.","rangos(fecvenc,nfecha-30)"}')
aAdd(campos,'{"FECHA"          ,"M"  ,"wvenc()","rangos(fecha,nfecha-30)"}')
aAdd(campos,'{"TASA"           ,"M"  ,".T.",".T."}')
aAdd(campos,'{"IMPUESTO"       ,"M"  ,".T.",".T."}')
aAdd(campos,'{"GASTOS"         ,"M"  ,".T.",".T."}')
aAdd(campos,'{"xDIAS()"        ,"L"  ,".F.",".F."}')
aAdd(campos,'{"NETO()"         ,"L"  ,".F.",".F."}')
aAdd(campos,'{"DIF()"          ,"L"  ,".F.",".F."}')
aAdd(campos,'{"COND_CHEQ"      ,"M"  ,".T.","valicond(cond_cheq) .and. vali()"}')

aAdd(descris,'{"CLIENTE"        ,""    , "99999999"       }')
aAdd(descris,'{"LIBRADOR"       ,""    , "99999999"       }')
aAdd(descris,'{"BANCO"          ,""    , "@!"             }')
aAdd(descris,'{"CHEQUE"         ,""    , "@!"             }')
aAdd(descris,'{"IMPORTE"        ,""    , "9999999.99"     }')
aAdd(descris,'{"FONDO;GARANTIA" ,""    , "9999999.99"     }')
aAdd(descris,'{"ACREDITA."      ,""    , ""               }')
aAdd(descris,'{"VENCIM."        ,""    , ""               }')
aAdd(descris,'{"TASA"           ,""    , "999.999999"     }')
aAdd(descris,'{"IMPUESTO"       ,""    , "999.999999"     }')
aAdd(descris,'{"GASTOS"         ,""    , "9999999.99"     }')
aAdd(descris,'{"DIAS"           ,""    , "9999999"        }')
aAdd(descris,'{"NETO"           ,""    , "9999999.99"     }')
aAdd(descris,'{"DIFER."         ,""    , "9999999.99"     }')
aAdd(descris,'{"COND;CHEQ"      ,"1"    , "!"              }')

aAdd(aKey,{"F5:","VARIOS:",K_F5,"LIMIT()"})
aAdd(aKey,{"F6:","CTAS:",K_F6,"CTRLCTA(.f.,Confirm('Informe?',{'Total','Discriminado'})==2)"})
aAdd(aKey,{"F7:","IMPRIMIR:",K_F7,"IMPRI()"})
aAdd(aKey,{"F8:","FECHA:",K_F8,"FECHA()"})
aAdd(aKey,{"F9:","DESCUENTO:",K_F9,"DESCUENTO()"})
//aAdd(aKey,{"F10:","DEVUELTOS:",K_F10,"DEVUELTOS()"}) opcion anulada
aAdd(aKey,{"ALT+A:","ANULACION:",K_ALT_A,"ANULAFAC()"})
aAdd(aKey,{"ALT+M:","MUTUOS:",K_ALT_M,"MUTUOS()"})

op:= 1

While .t.
   select cotaux
   if op==4 .or. op==1
      zap
      for i:= 1 to 100
         ndbappend()
      endfor
   endif
   go top

   xbloq:= {|mode,pos| chblo(mode,pos)}

   AbmInSitu(Campos,Descris,Indices,Control,4,1,22,MaxCol()-1,,,,aKey,,"COTIZACION DE CHEQUES",xbloq)

   op:= confirm("Seleccione:",{"Grabar","Salir del Sistema","Contiuar Cargando","Reiniciar"})
   if op==2
      exit
   endif
   if op==1
      if CTRLCTA(.t.,.f.)
         if confirm("Seleccione:",{"Vuelve a Carga","Contiuar con Grabacion"})!=2
            op:= 3
            Loop
         endif
      endif
      select cotaux
      tmpntx:= getnomdbfaux("cot",".ntx")
      index on cliente to (tmpntx) for !Empty(cliente) .and. !empty(nrocheque) .and. !empty(codbanco) .and. !empty(importe)
      go top
      while !Eof()
         xCli:= Cliente
         mae_cli->(cmpreturn(xCli,,1,.f.))
         totventa:= 0
         totfg:= 0
         totcomis:= 0
         totiva:= 0
         totivani:= 0
         tipoiva:= val(mae_cli->CondIva)
         if tipoiva==0
            tipoiva:= 1
         endif
         if tipoiva<=2
            dnroFact:= ActRecurso(33)
            dPrefijo:= "A-1-"
         else
            dnroFact:= ActRecurso(37)
            dPrefijo:= "B-1-"
         endif
         pvfg:= .t.
         aLista:= {}
         While !Eof() .and. Cliente==xCli
            CHEQ_TER->(ndbappend())
            CHEQ_TER->cliente    := cliente
            CHEQ_TER->cli2       := cli2
            CHEQ_TER->nrocheque  := nrocheque
            CHEQ_TER->codbanco   := codbanco
            CHEQ_TER->vtocheque  := fecha
            CHEQ_TER->cond_cheq  := cond_cheq
            CHEQ_TER->importe_ch := importe
            CHEQ_TER->fondogar   := fondogar
            CHEQ_TER->fechacarga := nfecha
            CHEQ_TER->NroFactura := dPrefijo+AllTrim(Str(dNroFact))
            xxneto:= dif()
            if _descu<>0
               xxneto-= xxneto*(_descu/100)
            endif
            if fondogar==0
               if tipoiva<=2
                  aAdd(aLista,"  Ch:"+nrocheque+" Bco:"+bancos->(cmpreturn(cheq_Ter->codbanco,{|| denombanco},1,.f.))+" Vto:"+dtoc(fecha)+"  "+str(importe)+"   "+str(xxneto,10,2))
               else
                  aAdd(aLista,"  Ch:"+nrocheque+" Bco:"+bancos->(cmpreturn(cheq_Ter->codbanco,{|| denombanco},1,.f.))+" Vto:"+dtoc(fecha)+"  "+str(importe))
               endif
            else
               if pvfg
                  pvfg:= .f.
                  aAdd(aLista,"  Cesion de las facturas que se detallan.-")
                  if tipoiva<=2
                     aAdd(aLista,"  Factura     Vto           Importe  F.Garantia")
                  else
                     aAdd(aLista,"  Factura     Vto           Importe  F.Garantia")
                  endif
               endif
               if tipoiva<=2
                  aAdd(aLista,"  "+nrocheque+" "+dtoc(fecha)+"  "+str(importe)+"  "+str(fondogar)+"       "+str(importe-Fondogar,10,2)+" "+str(xxneto,10,2))
               else
                  aAdd(aLista,"  "+nrocheque+" "+dtoc(fecha)+"  "+str(importe)+"  "+str(fondogar)+"       "+str(importe-Fondogar,10,2))
               endif
            endif
            totventa+= (importe-fondogar)
            totfg+= fondogar
            totcomis+= xxneto
            totiva+= xxneto*nII()
            if tipoiva==2
               totivani+= xxneto*nINI()
            endif
            skip
            work()
         enddo
         if totfg>0
            aAdd(aLista,"                         "+str(totventa+totfg,10,2)+"  "+str(totfg,10,2))
            aAdd(aLista,"                                                  ")
            aAdd(aLista,"  El fondo de garantia ser  devuelto una vez hecho")
            aAdd(aLista,"  efectivo el pago deducidos los conceptos de ley.")
            aAdd(aLista,"  tasa de punitorios 13%.-                        ")
         endif
         CambioCh->(ndbAppend())
         CambioCh->Fecha:= nFecha
         CambioCh->Compr:= dPrefijo+AllTrim(Str(dNroFact))
         CambioCh->Cliente:= xCli
         CambioCh->Nombre:= mae_cli->Nombre
         CambioCh->Cuit:= mae_cli->Cuit
         CambioCh->TipoCont:= Val(mae_cli->CondIva)
         CambioCh->Neto := totComis
         CambioCh->IVAINS:= totiva
         CambioCh->IVANOINS:= totivani
         CambioCh->TOTAL:= totComis+totIva+totIvaNI
         CambioCh->Capital:= totVenta
         CambioCh->fondogar:= totfg

         //grabo la factura en la resma de ordenes de pagos a comercio "A1"
         if upper(alltrim(lnetname()))==":10.0"
            Imprime(pLaser,1,dPrefijo,dNroFact,aLista,totventa,totfg,totcomis,totiva,totivani,tipoiva)
         else
            Imprime(pChorroTinta,1,dPrefijo,dNroFact,aLista,totventa,totfg,totcomis,totiva,totivani,tipoiva)
         endif
      enddo
      dbunlockall()
      dbcommitall()
      close index
      ferase(tmpntx)
   endif
EndDo
close data
ferase(tmp)
Return

Procedure MUTUOS()
local getlist:= {}
local scr:= saveScreen()
loca xcli
local xcapi
local xinte
local xdetalle
xcli:= 0
xcapi:= 0
xinte:= 0
xdetalle:= ""
while .t.
   xtipo:= "F"
   xIntCta:= space(10)
   nRecu(4,4,21,70)
   @ 5,5 Say "Cliente:" get xcli  Picture "99999999" valid Ayu2CliCarga(@xcli,"Cliente",5,30)
   @ 6,5 Say "Capital:" get xcapi Picture "9999999.99" valid xcapi>=0
   @ 7,5 Say "Interes:" get xinte Picture "9999999.99" valid xinte>=0
   @ 8,5 Say "[F]actura/Nota [C]red.:" get xtipo Picture "!" valid xtipo$"FC"
   @ 9,5 Say "Interes Cuenta N§:" get xIntCta Picture "@!" valid empty(xIntCta) .or. (cheq_Ter->(cmpreturn(xIntCta,,2,.f.)) .and. empty(cheq_ter->nrofactura) .and. empty(cheq_ter->egreso_che))
   @10,5 Say "Detalle:"
   read
   if lastkey()==27
      exit
   endif
   if !Empty(xIntCta)
      @ 9,30 Say "Importe: "+str(cheq_Ter->importe_ch)+".- Vto:"+dtoc(cheq_Ter->vtocheque)
   endif
   xdetalle:= memoedit(xdetalle,11,5,20,56,.t.,"MUTUOEM",50)
   if confirm("Confirma operacion:",{"Si","No"})==1
      if xtipo=="C"
         xcapi:= -xcapi
         xinte:= -xinte
      endif
      //grabar
      mae_cli->(cmpreturn(xCli,,1,.f.))
      totventa:= 0
      totcomis:= 0
      totiva:= 0
      totivani:= 0
      tipoiva:= val(mae_cli->CondIva)
      if tipoiva==0
         tipoiva:= 1
      endif
      if tipoiva<=2
         dnroFact:= ActRecurso(33)
         dPrefijo:= "A-1-"
      else
         dnroFact:= ActRecurso(37)
         dPrefijo:= "B-1-"
      endif
      aLista:= {}
      xxneto:= xinte
      _descu:= 0
      totventa+= xcapi
      totcomis+= xxneto
      totiva+= xxneto*nII()
      if tipoiva==2
         totivani+= xxneto*nINI()
      endif

      CambioCh->(ndbAppend())
      CambioCh->Fecha:= nFecha
      CambioCh->Compr:= dPrefijo+AllTrim(Str(dNroFact))
      CambioCh->Cliente:= xCli
      CambioCh->Nombre:= mae_cli->Nombre
      CambioCh->Cuit:= mae_cli->Cuit
      CambioCh->TipoCont:= Val(mae_cli->CondIva)
      CambioCh->Capital := xcapi
      CambioCh->Neto := totComis
      CambioCh->IVAINS:= totiva
      CambioCh->IVANOINS:= totivani
      CambioCh->TOTAL:= totComis+totIva+totIvaNI
      CambioCh->Obs:= xdetalle
      CambioCh->mutuo:= .t.
      if !empty(xIntCta)
         cheq_Ter->(nrLock())
         cheq_ter->Egreso_Che:= nFecha
         cheq_Ter->Depos_Cta:= "MUTUO"
         cheq_Ter->nrofactura:= dPrefijo+AllTrim(Str(dNroFact))
      endif
      //grabo la factura en la resma de ordenes de pagos a comercio "A1"
      if upper(alltrim(lnetname()))==":10.0"
         Imprime(pLaser,1,dPrefijo,dNroFact,aLista,totventa,0,totcomis,totiva,totivani,tipoiva,xdetalle,xtipo)
      else
         Imprime(pchorrotinta,1,dPrefijo,dNroFact,aLista,totventa,0,totcomis,totiva,totivani,tipoiva,xdetalle,xtipo)
      endif
      dbCommitAll()
      dbUnLockAll()
      exit
      //fin de grabar
   endif

enddo
restore Screen From scr
Return


Function MutuoEM( nMode )
Do Case
   Case nMode = ME_INIT
        Return( ME_DEFAULT )
   Case nMode = ME_IDLE
        Return( ME_DEFAULT )
   Case nMode = ME_UNKEYX
        Do Case
           Case LastKey()= K_ESC
                Return( K_CTRL_W )
        EndCase
    OtherWise
        Return( ME_DEFAULT )
EndCase


Procedure ANULAFAC()
local getlist:= {}
local scr:= saveScreen()
local nroF:= Space(15)
nRecu(1,1,3,40)
@ 2,1 Say "Factura:" Get nroF Picture "@!"
Read
if lastkey()<>27 .and. confirm("CONFIRMA ANULACION",{"Si","No"})==1
   cambioch->(dbSetOrder(1))
   if cambioch->(dbSeek(nroF,.f.))
      if !cambioch->anulada
         cambioch->(nrlock())
         cambioch->anulada:= .t.
         cambioch->(dbunlock())
         cambioch->(dbCommit())
         cheq_ter->(dbSetOrder(8))
         nrof:= left(nrof,8)
         if cheq_ter->(dbSeek(left(nrof,8),.f.))
            while cheq_Ter->(!Eof() .and. nrofactura==left(nrof,8))
               cheq_ter->(nrlock())
               cheq_ter->(dbDelete())
               cheq_ter->(dbunlock())
               cheq_ter->(dbCommit())
               cheq_Ter->(dbSkip())
               work()
            enddo
         endif
      else
         Error("Comprobante ya anulado")
      endif
   else
      Error("Comprobante no registrado")
   endif
endif
restore screen from scr
return


Procedure Descuento()
local getlist:= {}
local scr:= saveScreen()
nRecu(1,1,3,40)
@ 2,1 Say "Descuento:" Get _Descu Picture "9999.99"
Read
restore screen from scr
return

Function NumFac()
if confirm("Confirma correr el numero de factura",{"No","Si"})==2
   dnroFact:= ActRecurso(33)
   Error("Tomar factura N§ A1-"+Str(dNroFact))
endif
Return

**********

Function Devueltos()

Local vBuf       := SaveScreen()
Local vNumCheque := Space(10)
Local vComentario:= Space(30)

Cajas(10,9,20,70,"Cheques Devueltos")
@ 13,10 Say "Numero de Cheque:" Get vNumCheque Valid BuscarCheq(vNumCheque)
LineaHor(14,9,14,70)
Read
If LastKey() = 27
  Restore Screen From vBuf
  Return
EndIf
@ 15,10 Say "Monto     : "+Str(Cheq_Ter->Importe_Ch,10,2)
@ 16,10 Say "Banco     : "+Cheq_Ter->CodBanco+"-"+Bancos->(CmpReturn(Cheq_Ter->CodBanco,{||DenomBanco},1,.F.))
@ 17,10 Say "Cliente   : "+Str(Cheq_Ter->Cliente,5)+"-"+Mae_Cli->(CmpReturn(Cheq_Ter->Cliente,{||Nombre},1,.F.))
@ 18,10 Say "Librador  : "+Str(Cheq_Ter->Cli2,5)+"-"+Mae_Cli->(CmpReturn(Cheq_Ter->Cli2,{||Nombre},1,.F.))
@ 19,10 Say "Comentario:" Get vComentario Picture "@!"
Read
If LastKey() = 27
  Restore Screen From vBuf
  Return
EndIf
If Confirm("Seguro de Marcar Como Devuelto",{"No","Si"})==2
  Cheq_Ter->(nRLock())
  Replace Cheq_Ter->Dev_Che    With .T.
  Replace Cheq_Ter->Comentario With vComentario
  Cheq_Ter->(nRLock())
  Error("Cheque Marcado como devuelto")
EndIf
Restore Screen From vBuf
Return

**********

Function BuscarCheq(nro)

local rta:= .F.
if !empty(nro)
   cheq_ter->(dbSetOrder(2))
   if cheq_ter->(dbseek(nro,.f.))
      rta:= .T.
   endif
   cheq_Ter->(dbSetOrder(1))
else
   rta:= .F.
endif
If !rta
   Error("Cheque No Encontrado")
EndIf
If cheq_Ter->Dev_Che
   Error("Cheque ya Devuelto")
   rta:= .F.
EndIf
return rta

**********

Function ControlDevuelto(vCliente)

Local vArray := {}

MenDesde()
Cheq_Ter->(DbSetOrder(7))
Cheq_Ter->(DbSeek(Str(vCliente,8),.F.))
While !Cheq_Ter->(Eof()) .And. Cheq_Ter->Cli2 == vCliente
   If Cheq_Ter->Dev_Che
     ErrorN("Cheque Devuelto:"+Cheq_Ter->NroCheque+" Banco:"+CodBanco+"-"+Bancos->(CmpReturn(Cheq_Ter->CodBanco,{||DenomBanco},1,.F.)),"Cliente:"+Str(Cheq_Ter->Cliente,5)+"-"+Mae_Cli->(CmpReturn(Cheq_Ter->Cliente,{||Nombre},1,.F.)),"Motivo:"+Cheq_Ter->Comentario )
   EndIf
   Cheq_Ter->(DbSkip())
EndDo
MenHasta()
Return(.T.)

**********

Function Imprime(lpt,tprn,dPrefijo,xFactura,aListCh,totventa,totfg,totcomis,totiva,totivani,tipoiva,xdetalle,xtipo)
local aComp:= {"ORIGINAL","DUPLICADO","TRIPLICADO","CUADRUPLICADO"}
local xivains:= xivanoins:= xtotal:= 0,copi:= 3,i,iii
Local CondicionIva:={"RESPONSABLE INSCRIPTO   ","RESPONSABLE NO INSCRIPTO","EXENTO                  ","CONSUMIDOR FINAL        ","MONOTRIBUTO             "}
Error("INSERTE FACTURA "+dPrefijo+AllTrim(Str(xfactura,8)),"EN LA HP 640C")
xsigno:= 1
StartPrint(lpt,tprn)
for i:= 1 to copi
   if xtipo<>nil
      if xtipo=="C"
         ? Space(57),nNegrita("NOTA DE CREDITO")
         xsigno:= -1
      else
         ?
      endif
   else
      ?
   endif
   ?
   ? Space(57),nNegrita(dtoc(nFecha))
   ? Space(57),nNegrita(dPrefijo+AllTrim(Str(xfactura,8)))
   ?
   ?
   ?
   ? nNegrita("                   "+Str(mae_cli->Codigo))
   ? nNegrita("                   "+mae_cli->Nombre+"       "+mae_cli->obsche)
   ?
   ? nNegrita("                   "+mae_cli->Domicilio)
   ? nNegrita("                   "+mae_cli->Cuit)
   ? nNegrita("                   "+CondicionIva[TipoIva])
   ?
   ?
   ?
   ?
   ?
   ?
   if xdetalle<>nil
      //imprimo detalle
      lc:= mlcount(xdetalle,50)
      for iii:= 1 to lc
         ? nNegrita("      "+memoline(xdetalle,50,iii))
      endfor
      if tipoiva>2
         ? nNegrita("                                                                 "+Str(totcomis+totiva,11,2))
         For iii:= lc+1 to 33
            ?
         EndFor
         xivains:= totiva*xsigno
         xivanoins:= totivani*xsigno
         xtotal:= (totVenta+totcomis+totiva+totivani)*xsigno
         ?
         ?
         ? nNegrita("      ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ")
         ? nNegrita("      Firma, documento y aclaraci¢n.")
         ?
         ? nNegrita("                                                     "+Str(totventa*xsigno,11,2)+" "+Str((totcomis+totiva)*xsigno,11,2))
         ?
         ? nNegrita("                                                                 "+Str(xtotal*xsigno,11,2))
      Else
         For iii:= lc+1 to 33
            ?
         EndFor
         ?
         ?
         ? nNegrita("      ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ")
         ? nNegrita("      Firma, documento y aclaraci¢n.")
         ?
         ? nNegrita("                                                                 "+Str(totcomis,11,2))
         xivains:= totiva*xsigno
         xivanoins:= totivani*xsigno
         xtotal:= (totVenta+totcomis+totiva+totivani)*xsigno
         ?
         ?
         ?
         ?
         ? nNegrita(" "+Str(totVenta*xsigno,10,2)+" "+Str(TotComis*xsigno,10,2)+" "+Str(xIvaIns,10,2)+" "+Str(xIvaNoIns,10,2)+" "+Str(0,8,2)+" "+Str(0,8,2)+" "+Str(xTotal,13,2))
      endif
   else
      For iii:= 1 to len(aListCh)
         ? nNegrita(aListch[iii])
      EndFor
      if tipoiva>2
         ? nNegrita("                                                                 "+Str(totcomis+totiva,11,2))
         For iii:= len(aListCh)+1 to 24
            ?
         EndFor
         xivains:= totiva
         xivanoins:= totivani
         xtotal:= totVenta-totcomis-totiva-totivani
         ? nNegrita("Presto conformidad a la presente cesi¢n de documentos,")
         ? nNegrita("por valor de $ "+alltrim(str(totVenta,10,2)))
         ? nNegrita("Recibiendo el importe de conformidad.")
         ?
         ?
         ?
         ?
         ?
         ?
         ?
         ?
         ? nNegrita("      ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ")
         ? nNegrita("      Firma, documento y aclaraci¢n.")
         ?
         ? nNegrita("                                                     "+Str(totventa,11,2)+" "+Str(totcomis+totiva,11,2))
         ?
         ? nNegrita("                                                                 "+Str(xtotal,11,2))
      Else
         For iii:= len(aListCh)+1 to 24
            ?
         EndFor
         ? nNegrita("Presto conformidad a la presente cesi¢n de documentos,")
         ? nNegrita("por valor de $ "+alltrim(str(totVenta,10,2)))
         ? nNegrita("Recibiendo el importe de conformidad.")
         ?
         ?
         ?
         ?
         ?
         ?
         ?
         ?
         ? nNegrita("      ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ")
         ? nNegrita("      Firma, documento y aclaraci¢n.")
         ?
         ? nNegrita("                                                                 "+Str(totcomis,11,2))
         xivains:= totiva
         xivanoins:= totivani
         xtotal:= totVenta-totcomis-totiva-totivani
         ?
         ?
         ?
         ?
         ? nNegrita(" "+Str(totVenta,10,2)+" "+Str(TotComis,10,2)+" "+Str(xIvaIns,10,2)+" "+Str(xIvaNoIns,10,2)+" "+Str(0,8,2)+" "+Str(0,8,2)+" "+Str(xTotal,13,2))
      endif
   endif
   Eject
endfor
EndPrint()
Return

function chblo(mode,pos)
if mode==0
   if cliente <> 0 .and. mae_cli->(cmpreturn(cotaux->cliente,,1,.f.))
      @ 1,1 Say AllTrim(mae_cli->nombre)+' / '+AllTrim(mae_cli->obsche)+' / '+mae_cli->cuit
   else
      @ 1,1 Say space(80)
   endif
   if cli2 <> 0 .and. cli2<>cliente .and. mae_cli->(cmpreturn(cotaux->cli2,,1,.f.))
      @ 2,1 Say AllTrim(mae_cli->nombre)+' / '+AllTrim(mae_cli->obsche)+' / '+mae_cli->cuit
   else
      @ 2,1 Say space(80)
   endif
endif
return

Function limit()
local scr:= saveScreen()
local sen:= .f.
local getlist:= {}
CondicionIva:={"1-RESP. INSC.",;
               "2-RESP. NO INSC.",;
               "3-EXENTO",;
               "4-CONS.FINAL",;
               "5-MONOTRIBUTO"}
nRecu(5,5,18,70)
if cliente <> 0 .and. mae_cli->(cmpreturn(cotaux->cliente,,1,.f.))
   xcuit1:= mae_cli->cuit
   xcondiva1:= val(mae_cli->condiva)
   lim1:= mae_cli->limiteche
   obs1:= mae_cli->obsche
   xDomi1:= mae_cli->Domicilio
   xRS1:= mae_cli->nombre
   @ 6,6 Say "Lim. de cheq de "+alltrim(mae_cli->nombre)+":" get lim1 picture "999999.99"
   @ 7,6 Say "Razon Social:" Get xRS1 Picture "@!" valid !empty(xRS1)
   @ 8,6 Say "Domicilio:" Get xDomi1 Picture "@!" valid !empty(xDomi1)
   @ 9,6 Say "Obs:" Get obs1 Picture "@!"
   @10,6 Say "CUIT:" Get xcuit1 Picture "99-99999999-9"
   @11,6 Say "CONTR:" Get xCondIva1 Picture "9" Valid AyuIva(@xCondIva1,CondicionIva)
   sen:= .t.
endif
if cli2 <> 0 .and. cli2<>cliente .and. mae_cli->(cmpreturn(cotaux->cli2,,1,.f.))
   xcuit2:= mae_cli->cuit
   xcondiva2:= val(mae_cli->condiva)
   lim2:= mae_cli->limiteche
   obs2:= mae_cli->obsche
   xDomi2:= mae_cli->Domicilio
   xRS2:= mae_cli->nombre
   @12,6 Say "Lim. de cheq de "+alltrim(mae_cli->nombre)+":" get lim2 picture "999999.99"
   @13,6 Say "Razon Social:" Get xRS2 Picture "@!" valid !empty(xRS2)
   @14,6 Say "Domicilio:" Get xDomi2 Picture "@!" valid !empty(xDomi2)
   @15,6 Say "Obs:" Get obs2 Picture "@!"
   @16,6 Say "CUIT:" Get xcuit2 Picture "99-99999999-9"
   @17,6 Say "CONTR:" Get xCondIva2 Picture "9" Valid AyuIva(@xCondIva2,CondicionIva)
   sen:= .t.
endif
if sen
   read
   if lastkey()<>27
      if cliente <> 0 .and. mae_cli->(cmpreturn(cotaux->cliente,,1,.f.))
         mae_cli->(nrlock())
         mae_cli->limiteche:= lim1
         mae_cli->obsche:= obs1
         mae_cli->cuit:= xcuit1
         mae_cli->domicilio:= xdomi1
         mae_cli->nombre:= xRS1
         mae_cli->condiva:= str(xcondiva1,1)
         mae_cli->(dbunlock())
         mae_cli->(dbcommit())
      endif
      if cli2 <> 0 .and. cli2<>cliente .and. mae_cli->(cmpreturn(cotaux->cli2,,1,.f.))
         mae_cli->(nrlock())
         mae_cli->limiteche:= lim2
         mae_cli->obsche:= obs2
         mae_cli->cuit:= xcuit2
         mae_cli->domicilio:= xdomi2
         mae_cli->nombre:= xRS2
         mae_cli->condiva:= str(xcondiva2,1)
         mae_cli->(dbunlock())
         mae_cli->(dbcommit())
      endif
   endif
endif
restore Screen from scr
Return

Function AyuIva(lCondIva,lCondicionIva)
if lCondIva>=1 .and. lCondIva<=len(lCondicionIva)
   Return .t.
else
   lCondIva:= Confirm("Seleccione",lCondicionIva)
   Return .f.
endif

Function CTRLCTA(modo,Discr)
local rn:= recno()
local acli:= {}
local tot1:= 0
local tot2:= 0
local tot3:= 0
ifnil(@discr,.f.)
h:= 1
if modo .or. confirm("Control Cuenta?",{"Cheque Actual","Total"})==2
   go top
   while !Eof()
      if aScan(aCli,cliente)==0 .and. cliente<>0
         aAdd(aCli,cliente)
      endif
      if aScan(aCli,cli2)==0 .and. cli2<>0
         aAdd(aCli,cli2)
      endif
      dbskip()
   endDo
else
   if aScan(aCli,cliente)==0 .and. cliente<>0
      aAdd(aCli,cliente)
   endif
   if aScan(aCli,cli2)==0 .and. cli2<>0
      aAdd(aCli,cli2)
   endif
endif
if discr
   xingre:= confirm("VER CHEQUES YA EGRESADOS?",{"No","Si"})
else
   xingre:= 1
endif
StartPrn(.f.,1)
dbgoto(rn)
bmarca:= .f.
tot1:= tot2:= tot3:= 0
For j:= 1 to len(aCli)
   xtot:= encartera(aCli[j],Discr)
   if xtot[1]<>0 .or. xtot[2]<>0
      mae_cli->(cmpreturn(acli[j],,1,.f.))
      SetComp(.t.)
      ? aCli[j],mae_cli->nombre,str(xtot[1]+xtot[2],12,2),str(xtot[3]+xtot[4],12,2),str(xtot[1]+xtot[2]+xtot[3]+xtot[4],12,2)
      tot1+= xtot[1]+xtot[2]
      tot2+= xtot[3]+xtot[4]
      tot3+= xtot[1]+xtot[2]+xtot[3]+xtot[4]
      if xtot[1]+xtot[2]+xtot[3]+xtot[4]>mae_cli->limiteche
         ?? "-LIM.EXC. EN:",Str(xtot[1]+xtot[2]+xtot[3]+xtot[4]-mae_cli->limiteche,12,2)
         bmarca:= .t.
      endif
      SetComp(.f.)
   endif
endFor
if tot1<>0 .or. tot2<>0
   SetComp(.t.)
   ? "TOTAL GENERAL                                    ",str(Tot1,12,2),str(Tot2,12,2),str(Tot3,12,2)
   SetComp(.f.)
   eject
endif
if xingre==2
   h:= 1
   SetComp(.f.)
   dbgoto(rn)
   bmarca:= .f.
   tot1:= tot2:= tot3:= 0
   For j:= 1 to len(aCli)
      mae_cli->(cmpreturn(acli[j],,1,.f.))
      xtot:= ingresados(aCli[j],Discr)
      //? aCli[j],mae_cli->nombre,str(xtot[1]+xtot[2],12,2),str(xtot[3]+xtot[4],12,2),str(xtot[1]+xtot[2]+xtot[3]+xtot[4],12,2)
   endFor
   eject
endif
EndPrn(,,,,,,.t.)
if bmarca
   Error("Atenci¢n clientes con cuentas excedidas","Verifique!!!")
endif
Return bmarca

Function titucart(h)
if h==1 .or. prow()>60
   if h>1
      eject
   endif
   ? "Fecha de emision:",date(),"CONTROL DE FECHAS DE CHEQUES     Hoja",str(h++,3)
   SetComp(.t.)
   ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
   ? "                                                   CHEQUES        CHEQUES            "
   ? "N§     CLIENTE                                   SIN ENTRAR    EN ESTA CARGA    TOTAL"
   ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
   SetComp(.f.)
endif
return


Function tituingre(h)
if h==1 .or. prow()>60
   if h>1
      eject
   endif
   ? "Listado de cheques ya egresados:",date(),"              Hoja",str(h++,3)
   ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
   SetComp(.t.)
   ? "CHEQUE N§  BANCO               VENCIM.   IMPORTE   EGRESO  DEPOSITO EN                    OBS."
//    1234567890 123 123456789012345 12345678 56789012 12345678  123 123456789012345
   SetComp(.f.)
   ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
endif
return

function ayubco(codbanco)
if empty(codbanco)
   Ayuda2("CODIGO  NOMBRE             ","CODBANCO+'³'+DENOMBANCO","CODBANCO","BANCOS",{{"Nombre:",2},{"Codigo:",1}})
   return .f.
else
   return bancos->(cmpreturn(codbanco,,1,.f.))
endif

function valicheq(nro,cod)
local rta:= .t.
Local rn:= recno()
if !empty(nro) .and. !empty(cod)
   cheq_ter->(dbSetOrder(2))
   if cheq_ter->(dbseek(nro,.f.))
      while cheq_ter->(!Eof() .and. nrocheque==nro)
         if cheq_ter->codbanco==cod
            Error("Cheque ya registrado")
            rta:= .f.
            exit
         endif
         cheq_ter->(dbSkip())
      enddo
   endif
   cheq_Ter->(dbSetOrder(1))
else
   rta:= .f.
endif
if rta
   //controlar que no este cargado en esta carga.
   Locate For nrocheque==nro .and. recno()<>rn
   if found()
      Error("Cheque ya registrado en esta carga")
      rta:= .f.
   endif
   dbGoto(rn)
endif
return rta

function ingresados(cli,discr)
local po:= cheq_ter->(indexord())
local rn:= cheq_ter->(recno())
local rnc:= cotaux->(recno())
local tot1:= 0
local tot2:= 0
local ctot1:=0
local ctot2:=0
if cli==0
   return {0,0,0,0}
endif
tot1:= 0
tot2:= 0
ctot1:= 0
ctot2:= 0
cheq_ter->(dbSetOrder(1))
if cheq_ter->(dbSeek(str(cli,8),.f.))
   pv1:= .t.
   while cheq_ter->(!Eof() .and. cheq_ter->cliente==cli)
      if !(empty(cheq_ter->egreso_che) .and. empty(cheq_ter->depos_cta)) .and. (cheq_ter->cliente==cheq_ter->cli2 .or. cheq_Ter->cli2==0)
         if cheq_ter->vtocheque <= date()
            tot1+= cheq_Ter->importe_ch
         else
            tot2+= cheq_Ter->importe_ch
         endif
         if discr
            tituingre(@h)
            if pv1
               SetComp(.t.)
               ?
               ? "Cheques Librados por:",Str(cli,8),mae_cli->(cmpreturn(cli,{|| nombre},1,.f.))
               ?
               SetComp(.f.)
               pv1:= .f.
            endif
            SetComp(.t.)
            ? cheq_Ter->nrocheque,cheq_Ter->codbanco,bancos->(cmpreturn(cheq_Ter->codbanco,{|| denombanco},1,.f.)),cheq_Ter->vtocheque,cheq_Ter->importe_ch,cheq_ter->egreso_che,cheq_ter->depos_cta,tab_banc->(cmpreturn(cheq_Ter->depos_cta,{|| tb_denom},1,.f.))
            SetComp(.f.)
         endif
      endif
      cheq_ter->(dbSkip())
      work()
   enddo
endif

cheq_ter->(dbSetOrder(1))
if cheq_ter->(dbSeek(str(cli,8),.f.))
   pv1:= .t.
   while cheq_ter->(!Eof() .and. cheq_ter->cliente==cli)
      if !(empty(cheq_ter->egreso_che) .and. empty(cheq_ter->depos_cta)) .and. !(cheq_ter->cliente==cheq_ter->cli2 .or. cheq_Ter->cli2==0)
         if cheq_ter->vtocheque <= date()
            tot1+= cheq_Ter->importe_ch
         else
            tot2+= cheq_Ter->importe_ch
         endif
         if discr
            tituingre(@h)
            if pv1
               SetComp(.t.)
               ?
               ? "Cheques Recibidos de:",Str(cli,8),mae_cli->(cmpreturn(cli,{|| alltrim(nombre)},1,.f.)),"y librados por terceros."
               ?
               SetComp(.f.)
               pv1:= .f.
            endif
            SetComp(.t.)
            ? cheq_Ter->nrocheque,cheq_Ter->codbanco,bancos->(cmpreturn(cheq_Ter->codbanco,{|| denombanco},1,.f.)),cheq_Ter->vtocheque,cheq_Ter->importe_ch,cheq_ter->egreso_che,cheq_ter->depos_cta,tab_banc->(cmpreturn(cheq_Ter->depos_cta,{|| tb_denom},1,.f.)),Str(cheq_ter->cli2,8),mae_cli->(cmpreturn(cheq_ter->cli2,{|| nombre},1,.f.))
            SetComp(.f.)
         endif
      endif
      cheq_ter->(dbSkip())
      work()
   enddo
endif

cheq_ter->(dbSetOrder(7))
if cheq_ter->(dbSeek(str(cli,8),.f.))
   pv1:= .t.
   while cheq_ter->(!Eof() .and. cheq_ter->cli2==cli)
      if cheq_ter->cli2<>cheq_ter->cliente .and. !(empty(cheq_ter->egreso_che) .and. empty(cheq_ter->depos_cta))
         if cheq_ter->vtocheque <= date()
            tot1+= cheq_Ter->importe_ch
         else
            tot2+= cheq_Ter->importe_ch
         endif
         if discr
            tituingre(@h)
            if pv1
               pv1:= .f.
               SetComp(.t.)
               ?
               ? "Cheques Librados por:",Str(cli,8),mae_cli->(cmpreturn(cli,{|| alltrim(nombre)},1,.f.)),"y recibidos de terceros."
               ?
               SetComp(.f.)
            endif
            SetComp(.t.)
            ? cheq_Ter->nrocheque,cheq_Ter->codbanco,bancos->(cmpreturn(cheq_Ter->codbanco,{|| denombanco},1,.f.)),cheq_Ter->vtocheque,cheq_Ter->importe_ch,cheq_ter->egreso_che,cheq_ter->depos_cta,tab_banc->(cmpreturn(cheq_Ter->depos_cta,{|| tb_denom},1,.f.)),Str(cheq_ter->cliente,8),mae_cli->(cmpreturn(cheq_ter->cliente,{|| nombre},1,.f.))
            SetComp(.f.)
         endif
      endif
      cheq_ter->(dbSkip())
      work()
   enddo
endif
if discr
   if h>1
      SetComp(.t.)
      ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
      SetComp(.f.)
      ?
   endif
endif

cheq_ter->(dbSetOrder(po))
cheq_Ter->(dbGoTop(rn))

return {tot1,tot2,ctot1,ctot2}


function encartera(cli,discr)
local po:= cheq_ter->(indexord())
local rn:= cheq_ter->(recno())
local rnc:= cotaux->(recno())
local tot1:= 0
local tot2:= 0
local ctot1:=0
local ctot2:=0
if cli==0
   return {0,0,0,0}
endif
tot1:= 0
tot2:= 0
ctot1:= 0
ctot2:= 0
cheq_ter->(dbSetOrder(1))
if cheq_ter->(dbSeek(str(cli,8),.f.))
   pv1:= .t.
   while cheq_ter->(!Eof() .and. cheq_ter->cliente==cli)
      if empty(cheq_ter->egreso_che) .and. empty(cheq_ter->depos_cta) .and. (cheq_ter->cliente==cheq_ter->cli2 .or. cheq_ter->cli2==0)
         if cheq_ter->vtocheque <= date()
            tot1+= cheq_Ter->importe_ch
         else
            tot2+= cheq_Ter->importe_ch
         endif
         if discr
            titucart(@h)
            if pv1
               SetComp(.t.)
               ?
               ? "Cheques Librados por:",Str(cli,8),mae_cli->(cmpreturn(cli,{|| nombre},1,.f.))
               ?
               SetComp(.f.)
               pv1:= .f.
            endif
            SetComp(.t.)
            ? cheq_Ter->nrocheque,cheq_Ter->codbanco,bancos->(cmpreturn(cheq_Ter->codbanco,{|| denombanco},1,.f.)),cheq_Ter->vtocheque,cheq_Ter->importe_ch
            SetComp(.f.)
         endif
      endif
      cheq_ter->(dbSkip())
      work()
   enddo
endif

cheq_ter->(dbSetOrder(1))
if cheq_ter->(dbSeek(str(cli,8),.f.))
   pv1:= .t.
   while cheq_ter->(!Eof() .and. cheq_ter->cliente==cli)
      if empty(cheq_ter->egreso_che) .and. empty(cheq_ter->depos_cta) .and. !(cheq_ter->cliente==cheq_ter->cli2 .or. cheq_ter->cli2==0)
         if cheq_ter->vtocheque <= date()
            tot1+= cheq_Ter->importe_ch
         else
            tot2+= cheq_Ter->importe_ch
         endif
         if discr
            titucart(@h)
            if pv1
               SetComp(.t.)
               ?
               ? "Cheques Recibidos de:",Str(cli,8),mae_cli->(cmpreturn(cli,{|| alltrim(nombre)},1,.f.)),"y librados por terceros."
               ?
               SetComp(.f.)
               pv1:= .f.
            endif
            SetComp(.t.)
            ? cheq_Ter->nrocheque,cheq_Ter->codbanco,bancos->(cmpreturn(cheq_Ter->codbanco,{|| denombanco},1,.f.)),cheq_Ter->vtocheque,cheq_Ter->importe_ch,Str(cheq_ter->cli2,8),mae_cli->(cmpreturn(cheq_ter->cli2,{|| nombre},1,.f.))
            SetComp(.f.)
         endif
      endif
      cheq_ter->(dbSkip())
      work()
   enddo
endif

cheq_ter->(dbSetOrder(7))
if cheq_ter->(dbSeek(str(cli,8),.f.))
   pv1:= .t.
   while cheq_ter->(!Eof() .and. cheq_ter->cli2==cli)
      if cheq_ter->cli2<>cheq_ter->cliente .and. empty(cheq_ter->egreso_che) .and. empty(cheq_ter->depos_cta)
         if cheq_ter->vtocheque <= date()
            tot1+= cheq_Ter->importe_ch
         else
            tot2+= cheq_Ter->importe_ch
         endif
         if discr
            titucart(@h)
            if pv1
               pv1:= .f.
               SetComp(.t.)
               ?
               ? "Cheques Librados por:",Str(cli,8),mae_cli->(cmpreturn(cli,{|| alltrim(nombre)},1,.f.)),"y recibidos de terceros."
               ?
               SetComp(.f.)
            endif
            SetComp(.t.)
            ? cheq_Ter->nrocheque,cheq_Ter->codbanco,bancos->(cmpreturn(cheq_Ter->codbanco,{|| denombanco},1,.f.)),cheq_Ter->vtocheque,cheq_Ter->importe_ch,Str(cheq_ter->cliente,8),mae_cli->(cmpreturn(cheq_ter->cliente,{|| nombre},1,.f.))
            SetComp(.f.)
         endif
      endif
      cheq_ter->(dbSkip())
      work()
   enddo
endif
if discr
   if h>1
      SetComp(.t.)
      ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
      SetComp(.f.)
      ?
   endif
endif

cheq_ter->(dbSetOrder(po))
cheq_Ter->(dbGoTop(rn))

CotAux->(dbGoTop())
While CotAux->(!Eof())
   if cotaux->(cliente==cli .or. cli2==cli)
      if cheq_ter->vtocheque <= date()
         ctot1+= cotaux->importe
      else
         ctot2+= cotaux->importe
      endif
   endif
   CotAux->(dbSkip())
   work()
EndDo
cotaux->(dbgoto(rnc))

return {tot1,tot2,ctot1,ctot2}

function valicond(con)
local xop
if empty(val(con))
   xop:= Confirm("Seleccione:",;
   {"END.-PORTADOR   ",;
    "END.-A LA ORDEN ",;
    "PROP.-PORTADOR  ",;
    "PROP.-A LA ORDEN",;
    "DOCUTOS A COBRAR"},2,50,"M")
   field->cond_cheq := str(xop,1)
   if xop>0
      return .t.
   else
      return .f.
   endif
else
   return rangos(val(con),1,5)
endif

Function Fecha()
local scr:= savescreen()
local getlist:= {}
nRecu(5,5,7,40)
@ 6,6 Say "Fecha:" get nfecha
read
restore screen from scr
Return

Function WVenc()
if empty(fecha)
   field->fecha:= fecvenc
endif
return .t.

Function WCli()
if empty(cli2)
   field->cli2:= field->cliente
endif
return .t.

Function WCheq()
local xaux
if recno()>1
   if empty(cliente)
      dbSkip(-1)
      xaux:= cliente
      dbSkip()
      field->cliente:= xaux
   endif
   if empty(cli2)
      dbSkip(-1)
      xaux:= cli2
      dbSkip()
      field->cli2:= xaux
   endif
   if empty(codbanco)
      dbSkip(-1)
      xaux:= codbanco
      dbSkip()
      field->codbanco:= xaux
   endif
   if empty(tasa)
      dbSkip(-1)
      xaux:= tasa
      dbSkip()
      field->tasa:= xaux
   endif
   if empty(impuesto)
      dbSkip(-1)
      xaux:= impuesto
      dbSkip()
      field->impuesto:= xaux
   endif
endif
Return .t.

Function Vali()
//keyboard (chr(K_HOME)+chr(K_DOWN))
//keyboard (chr(K_HOME))
Return .t.

Function xDias()
if empty(fecvenc)
   return 0
else
   return fecvenc-nfecha
endif

Function Neto()
local rta
local ximp:= importe-fondogar
rta:= ((xImp-(xImp*(((tasa/100/30) * xDias()))))-gastos)-(ximp*(impuesto/1000))
return rta

Function Dif()
return (Importe-FondoGar)-Neto()

Function Impri()
local rr:= recno()
local tot1:= 0
local tot2:= 0
local tot3:= 0
local tot4:= 0
StartPrn(.f.,1)
? "Fecha de operaci¢n:",nFecha
? "     IMPORTE  VENCIM. TASA MENSUAL     GASTOS    DIAS       NETO DIFERENCIA"
// 123456789012 12345678 123456789012 1234567890 1234567 1234567890 1234567890

dbgotop()
While !Eof()
   if !empty(importe) .and. !empty(fecvenc)
      ? importe,fecvenc,tasa,Str(gastos,10,2),Str(xdias(),7),Str(neto(),10,2),str(dif(),10,2)
      tot1+= importe
      tot2+= gastos
      tot3+= neto()
      tot4+= dif()
   endif
   skip
enddo
? str(tot1,12,2),space(8),space(12),str(tot2,10,2),space(7),str(tot3,10,2),str(tot4,10,2)
Eject
EndPrn(,,,,,,.t.)
dbgoto(rr)
Return
///////////

Function AyuCliCarga(x,TITU,Fila,Columna,Modo)
local rta:= AyuCli(@x)
IfNil(@Modo,0)
if titu=="Cliente"
   field->cliente:= x
else
   field->cli2:= x
endif
if !rta
   rta:= Carga_cli(@X,TITU)
   if titu=="Cliente"
      field->cliente:= x
   else
      field->cli2:= x
   endif
endif
if rta
   if !empty(mae_cli->obsche)
      Clear TypeAhead
      Error("Atencion:",alltrim(mae_cli->obsche))
   endif
   if buscaemp(mae_cli->nombre,mae_cli->codigo)
      Error("Atencion cliente con problemas",alltrim(empresas->nombre),alltrim(empresas->obs))
   endif
endif
If Modo=1
  Keyboard(Chr(0))
  Clear TypeAhead
  ControlDevuelto(x)
EndIf
Return rta

Function Ayu2CliCarga(x,TITU,Fila,Columna,Modo)
local rta:= AyuCli(@x)
IfNil(@Modo,0)
if !rta
   rta:= Carga_cli(@X,TITU)
endif
if rta
   if !empty(mae_cli->obsche)
      Clear TypeAhead
      Error("Atencion:",alltrim(mae_cli->obsche))
   endif
endif
@ Fila,Columna Say mae_cli->nombre
Return rta

Function AyuCli(x)
local rta
if Empty(x)
   if Ayuda2("DNI    APELIDO Y NOMBRE(S)","STR(CODIGO)+'³'+NOMBRE",,"MAE_CLI",{{"NOMBRE:",2},{"DNI...:",1}})
      x:= MAE_CLI->CODIGO
      _UltDni:= x
      return .t.
   else
      return .f.
   endif
endif
rta:= mae_cli->(cmpReturn(x,,1,.f.))
_ultdni:= x
return rta


************************
Function Modi_Cli(x,TITU)
Local Scr:= SaveScreen(),GetList:= {},rta:= .f.
Local dNombre:= SPACE(30)
Local dBarrio:= 0
Local dDomicilio:= SPACE(20)
Local dCodPost:= 0
Local dTelefono:= Space(15)
Local dLocalidad:= Space(20)
Local dTipoDoc:= 0
Local dSexo:= " "
if empty(x)
   Return .f.
endif
if !mae_cli->(cmpReturn(X,,1,.f.))
   Return .f.
endif
dNombre:= mae_cli->nombre
dBarrio:= mae_cli->barrio
dDomicilio:= mae_cli->domicilio
dCodPost:= mae_cli->codpost
dTelefono:= mae_cli->Telefono
dLocalidad:= mae_cli->Localidad
dEmpleo:= mae_cli->EmpreCod
dSexo:= mae_cli->SEXO
dTipoDoc:= mae_cli->TIPODOC
nRecu(10,10,20,70)
@ 10,12 Say Titu color nGetColor(6)
@ 11,11 Say "DNI.................:" Color nGetColor(6) Get X          Picture "99999999"   When .f.
@ 12,11 Say "APELLIDO Y NOMBRE(S):" Color nGetColor(6) Get dnombre    Picture "@!"         Valid !Empty(dNombre)
Read
if LastKey()!=27 .and. Confirm("CONFIRMA DATOS?",{"SI","NO"})==1
   mae_cli->(nRlock())
   replace mae_cli->codigo     with X
   replace mae_cli->nombre     with dNombre
   /*
   replace mae_cli->barrio     with dBarrio
   replace mae_cli->domicilio  with dDomicilio
   replace mae_cli->codpost    with dCodPost
   replace mae_cli->telefono   with dTelefono
   replace mae_cli->localidad  with dLocalidad
   replace mae_cli->EmpreCod   with dEmpleo
   replace mae_cli->TRAB with empresas->nombre
   replace mae_cli->DIRT with alltrim(empresas->domicilio)+" "+BARRIOS(Empresas->Barrio)
   replace mae_cli->CODT with empresas->CodPost
   replace mae_cli->TELT with empresas->telefono
   replace mae_cli->SEXO with dSexo
   replace mae_cli->TIPODOC with dTipoDoc
   */
   mae_Cli->(ndbunlock())
   mae_cli->(dBCommit())
   rta:= .t.
Endif
Restore Screen From Scr
Return rta

************************
Function Carga_Empre(x)
Local Scr:= SaveScreen(),GetList:= {},rta:= .f.
Local dNombre:= SPACE(30)
Local dBarrio:= 0
Local dDomicilio:= SPACE(20)
Local dLocalidad:= Space(20)
Local dCodPost:= 0
Local dTelefono:= Space(15)
empresas->(ordSetFocus(1))
empresas->(dbGoBottom())
X:= empresas->codigo+1
nRecu(10,10,18,70)
@ 10,12 Say "EMPRESA" Color nGetColor(6)
@ 11,11 Say "CODIGO..............:" Color nGetColor(6) Get X          Picture "99999"      When .f.
@ 12,11 Say "RAZON SOCIAL........:" Color nGetColor(6) Get dnombre    Picture "@!"         Valid !Empty(dNombre)
@ 13,11 Say "BARRIO..............:" Color nGetColor(6) Get dBarrio    Picture "999"        Valid {|| xx:= ayuBarrio2(@dBarrio),xx:= if(!xx,xx:=Carga_Barrios(@dBarrio),xx), if(xx,Say(BARRIOS->DESCRIP,13,36),Say(Space(25),13,36)), xx}
@ 14,11 Say "DOMICILIO...........:" Color nGetColor(6) Get dDomicilio Picture "@!"         Valid !Empty(dDomicilio)
@ 15,11 Say "C.POSTAL............:" Color nGetColor(6) Get dCodPost   Picture "9999999999" Valid !Empty(dCodPost)
@ 16,11 Say "TELEFONO............:" Color nGetColor(6) Get dTelefono  Picture "@!"
@ 17,11 Say "LOCALIDAD...........:" Color nGetColor(6) Get dLocalidad Picture "@!"         Valid !Empty(dLocalidad)
Read
if LastKey()!=27 .and. Confirm("CONFIRMA ALTA?",{"SI","NO"})==1
   empresas->(ordSetFocus(1))
   empresas->(dbGoBottom())
   X:= empresas->codigo+1
   empresas->(ndbAppend())
   replace empresas->codigo     with X
   replace empresas->nombre     with dNombre
   replace empresas->barrio     with dBarrio
   replace empresas->domicilio  with dDomicilio
   replace empresas->codpost    with dCodPost
   replace empresas->telefono   with dTelefono
   replace empresas->localidad  with dLocalidad
   replace empresas->userid     with n_UserId()
   empresas->(ndbunlock())
   empresas->(dBCommit())
   rta:= .t.
Endif
Restore Screen From Scr
Return rta

************************
Function Carga_Cli(x,titu)
Local Scr:= SaveScreen(),GetList:= {},rta:= .f.
Local dNombre:= SPACE(30)
Local dBarrio:= 0
Local dDomicilio:= SPACE(20)
Local dCodPost:= 0
Local dTelefono:= Space(15)
Local dLocalidad:= Space(20)
Local dEmpleo:= 0
Local dTipoDoc:= 3
Local dSexo:= " "
if !empty(x)
   if mae_cli->(cmpReturn(X,,1,.f.)) .and. x<>999
      Return Modi_cli(@x,TITU)
   endif
else
   Return .f.
endif
nRecu(10,10,20,70)
@ 10,12 Say Titu color nGetColor(6)
@ 11,11 Say "DNI.................:" Color nGetColor(6) Get X          Picture "99999999"   When .f.
@ 12,11 Say "APELLIDO Y NOMBRE(S):" Color nGetColor(6) Get dnombre    Picture "@!"         Valid !Empty(dNombre)
Read
if (LastKey()!=27 .and. Confirm("CONFIRMA ALTA?",{"SI","NO"})==1)
   if x==999
      numauto->(nrlock())
      x:= numauto->numero+1
      numauto->numero++
      numauto->(ndbunlock())
   endif
   mae_cli->(ndbAppend())
   replace mae_cli->codigo     with X
   replace mae_cli->nombre     with dNombre
   mae_Cli->(ndbunlock())
   mae_cli->(dBCommit())
   rta:= .t.
Endif
Restore Screen From Scr
Return rta

Function ayutipdoc(xtipodoc)
local aTipos:= {;
"1 - Libreta de Enrolamiento ",;
"2 - Libreta Civica          ",;
"3 - DNI                     ",;
"4 - Cedula de Identidad     ",;
"5 - Pasaporte               ",;
"6 - Certificado de Migraci¢n";
}
xtipodoc:= Confirm("Tipos de Doc.",aTipos,3,42,"M",,xtipodoc)
return rangos(xtipodoc,1,6)

Function ayuBarrio2(X)

if empty(x)
   if ayuda2("CODIGO BARRIO","Str(CODIGO)+'³'+DESCRIP",,"BARRIOS",{{"Nombre:",2},{"C¢digo:",1}})
      X:= Barrios->Codigo
      return .t.
   else
      return .f.
   endif
else
   return barrios->(cmpReturn(x,,1,.f.))
endif

************************
Function Carga_Barrios(x)
Local Scr:= SaveScreen(),GetList:= {},rta:= .f.
Local dNombre:= SPACE(25),i
barrios->(ordSetFocus(1))
barrios->(dbGoTop())
for i:= 1 to 999
   if !barrios->(dbSeek(i,.f.))
      x:= i
      exit
   endif
endfor
nRecu(10,10,13,70)
@ 10,12 Say "BARRIO" Color nGetColor(6)
@ 11,11 Say "CODIGO......:" Color nGetColor(6) Get X          Picture "999" when .f.
@ 12,11 Say "BARRIO......:" Color nGetColor(6) Get dnombre    Picture "@!" Valid !Empty(dNombre)
Read
if LastKey()!=27 .and. Confirm("CONFIRMA ALTA?",{"SI","NO"})==1
   barrios->(ordSetFocus(1))
   for i:= 1 to 999
      if !barrios->(dbSeek(i,.f.))
         x:= i
         exit
      endif
   endfor
   barrios->(ndbAppend())
   replace barrios->codigo     with X
   replace barrios->descrip    with dNombre
   replace barrios->userid     with n_UserId()
   barrios->(ndbunlock())
   barrios->(dBCommit())
   rta:= .t.
Endif
Restore Screen From Scr
Return rta

Function AyuEmpre(x)
nEmp:= Space(20)
if Empty(x)
   ok7:= SetKey(K_F7,{|| buscaempresa()})
   if Ayuda2("CODIGO    RAZON SOCIAL       OBS.","STR(CODIGO)+'³'+NOMBRE+'³'+DescSit(SITUACION)+'³'+DTOC(FECHA)+'³'+OBS",,"EMPRESAS",{{"NOMBRE:",2},{"CODIGO:",1}})
      x:= EMPRESAS->CODIGO
      if Empresas->Situacion>0
         Error("Atencion:"+Empresas->Nombre,"Sit.:"+AllTrim(DescSit(Empresas->Situacion))+" - "+Dtoc(Empresas->Fecha),"Observ.:"+Empresas->Obs)
      elseif !Empty(Empresas->Obs)
         Error("Atencion:"+Empresas->Nombre,"Observ.:"+Empresas->Obs)
      endif
      empresas->(dbClearFil())
      setkey(K_F7,ok7)
      return .t.
   else
      empresas->(dbClearFil())
      setkey(K_F7,ok7)
      return .f.
   endif
else
   Rta:= empresas->(cmpReturn(x,,1,.f.))
   if Rta
      if Empresas->Situacion>0
         Error("Atencion:"+Empresas->Nombre,"Situaci¢n:"+DescSit(Empresas->Situacion),"Fecha:"+Dtoc(Empresas->Fecha))
      endif
   endif
   Return Rta
endif

Function BuscaEmpresa()
local scr:= saveScreen(),ok,getlist:= {}
ok:= setkey(K_F7,nil)
While .t.
   nRecu(10,10,12,75)
   @ 11,11 Say "EMPRESA:" get nEmp Picture "@!" valid !Empty(nEmp)
   Read
   if lastkey()==27
      empresas->(dbClearFil())
      exit
   endif
   empresas->(dbSetFilter({|| AllTrim(nEmp)$Nombre}))
   empresas->(dbGoTop())
   exit
enddo
setkey(K_F7,ok)
Restore Screen From scr
keyboard(chr(K_CTRL_PGUP))
Return

**********

Function Barrios(x)

return barrios->(cmpReturn(x,{|| DESCRIP},1,.f.))

**********

Function DescSit(x)

return SitEmpre->(cmpReturn(x,{|| DESCRIP},1,.f.))

**********

PROCEDURE ERRORN
PARAMETERS TEXT1,TEXT2,TEXT3,X,Y
LOCAL ERROR:=SaveScreen(),F:=Row(),C:=Col(),SC:=SetCursor(0)
IF X==NIL
   X:= 8
ENDIF
IF Y==NIL
   Y:= 10
ENDIF
nrecu(X,Y,X+5,Y+61)
xSay(TEXT1,x+1,y+1,15,1)
xSay(TEXT2,x+2,y+1,15,1)
xSay(TEXT3,x+3,y+1,15,1)
xSay("*****************     PRESIONE <ENTER>     *****************",x+4,y+1,15,1)
nInkey(0)
RESTORE SCREEN FROM ERROR
SetCursor(SC)
SetPos(F,C)
RETURN

**********

Function buscaemp(e,x)
//retorna si una empresa esta con problemas o no
local xpos
local rta
if !empty(e)
   xpos:= aScan(aCtrl,{|z| z[1]==x })
   if xpos==0
      if empresas->(cmpreturn(e,,2,.f.))
         rta:= !Empty(empresas->obs)
      else
         //empresa no encontrada
         //filtar mostrar similares
         rta:= filtroemp(e)
      endif
      aAdd(aCtrl,{x,empresas->(recno()),rta})
      return rta
   else
      empresas->(dbGoto(aCtrl[xpos,2]))
      return aCtrl[xpos,3]
   endif
endif
return .f.

Function filtroemp(e)
local aW:= {}
local xe:= alltrim(e)
local xx:= ""
local xp
local xcount
local ca:= select()
local rta

mendesde("controlando empresas con problemas")

while !empty(xe)
   xp:= at(" ",xe)
   if xp==0
      xx:= xe
      xe:= ""
   else
      xx:= left(xe,xp-1)
      xe:= alltrim(substr(xe,xp+1))
   endif
   aAdd(aw,xx)
enddo

Select empresas

Set Filter To  !empty(obs) .and. matchemp(aw)>70

count to xcount

go top

if xcount == 0
   rta:= .f.
else
   if xcount == 1
      rta:= .t.
   else
      if ayuda2("EMPRESA OBS","NOMBRE+'³'+OBS",,"EMPRESAS",{{"Nombre:",2},{"C¢digo:",1}})
         rta:= .t.
      else
         rta:= .f.
      endif
   endif
endif

set filter to
menhasta()
select (ca)
return rta

Function matchemp(aw)
local rta:= 0
For i:= 1 to len(aw)
   if aw[i]$nombre
      rta++
   endif
EndFor
Return 100/len(aw)*rta

Procedure ctrldni()
return
Procedure swpruncmd()
return
Procedure swperrlev()
return
Procedure vencimcuot()
return
Procedure ayucomercios()
return
Procedure ayuopercomercio()
return
Procedure whenopercomercio()
return
Procedure valicapi()
return
Procedure valicuot()
return
Procedure getcuota()
return
Procedure prntira()
return
Procedure rdni()
return
Procedure ayudacred()
return
