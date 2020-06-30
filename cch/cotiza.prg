#include "inkey.ch"
#include "memoedit.ch"
#include "print.ch"
#include "getmemo.ch"

Procedure main()
Local aDatos:= {}, aIndices:= {}
Local campos:={},descris:={},indices:={}
local control:={".T. ",".T. ",".T. ",".T. "}
local aKey:= {}
local tmp,op

aStatus:= {"CART","TRAN","EGRE","DEV.","REC.","ABO.","RE.A"}

_sourcedbf:= '..'
if !empty(getenv('SDBF'))
    _sourcedbf:= alltrim(getenv('SDBF'))
endif

essupervisor:= .f.

essupervisor()	       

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
pLaser:= __laser
if upper(alltrim(lnetname()))$"^:10.0^:13.0^:14.0^"
   pLaser:= "lexmark" 
endif
if upper(alltrim(lnetname()))$"^:11.0^:15.0^"
   pLaser:= "xerox3125"
endif

prnDef(pLaser)
empresa:= "ADRO S.A."
direccion:= "Av.Olmos 20 2 SS."

dirc:= ""
FACIL:= ""
nFecha:= mydate()
nUSE("ctabca",{"ctabca1"},.T.,.t.)
nUSE(FACIL+"mae_cli",{FACIL+"Mae_Cli1",FACIL+"Mae_Cli2"},.T.,.t.)
nUSE("bancos",{"tocodban","denoban"},.T.,.t.)
nUSE(dirc+"cheq_ter",{"ctefec","cheq","vencimto","egresoch","fechacar","opop","cheq_te1","cheq_te2","cheq_te3"},.T.,.t.)
nUSE("tab_banc",{"tabcod","tabcaja"},.T.,.t.)
nUse("quiebras",{"quiebra1","quiebra2"},.t.,.t.)
nUse("Empresas",{"Empresa1","Empresa2"},.t.,.t.)
nUse("sitempre",{"sitempr1","sitempr2"},.t.,.t.)
nUse("ctagjch",{"ctagjch1","ctagjch2","ctagjch3"},.t.,.t.)
nUse("opago",{"opago1","opago2","opago3"},.t.,.t.)
nUse("entgj",{"entgj1","entgj2","entgj3","entgj4","entgj5"},.t.,.t.)
nUse("abogado",{"abogado1","abogado2"},.t.,.t.)

nUse("infofin",{"infofin1"},.t.,.t.)
nUse("obsif",{"obsif1"},.t.,.t.)
nUse(dirc+"CambioCh",{"CambioC1","CambioC2"},.t.,.t.)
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
aInfo:= {}

aCtrlCtas:= {}

aLim:= {}


aAdd(campos,'{"CLIENTE"        ,"M"  ,"Wcheq()","AyuCliCarga(Cliente,cl1,24,1)"}')
aAdd(campos,'{"CLI2"           ,"M"  ,"Wcli()" ,"AyuCliCarga(Cli2,cl2,24,1,1)"}')
aAdd(campos,'{"CODBANCO"       ,"M"  ,".T.","ayubco(codbanco)"}')
aAdd(campos,'{"NROCHEQUE"      ,"M"  ,".T.","valicheq(nrocheque,codbanco)"}')
aAdd(campos,'{"IMPORTE"        ,"M"  ,".T.","valimporte(field->importe)"}')
aAdd(campos,'{"FONDOGAR"       ,"M"  ,".T.",".T."}')
aAdd(campos,'{"FECVENC"        ,"M"  ,".T.","rangos(fecvenc,nfecha-30)"}')
aAdd(campos,'{"FECHA"          ,"M"  ,"wvenc()","rangos(fecha,nfecha-30)"}')
aAdd(campos,'{"TASA"           ,"M"  ,".T.",".T."}')
aAdd(campos,'{"IMPUESTO"       ,"M"  ,".T.",".T."}')
aAdd(campos,'{"GASTOS"         ,"M"  ,".T.",".T."}')
aAdd(campos,'{"xDIAS()"        ,"L"  ,".F.",".F."}')
aAdd(campos,'{"NETO()"         ,"L"  ,".F.",".F."}')
aAdd(campos,'{"DIF()"          ,"L"  ,".F.",".F."}')
aAdd(campos,'{"SINCESION"      ,"M"  ,"wsc()","SINCESION$__SN"}')
aAdd(campos,'{"COND_CHEQ"      ,"M"  ,".T.","valicond(cond_cheq) .and. vali()"}')

__SN:= "SN"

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
aAdd(descris,'{"SIN;CESION"     ,"N"   , "!"              }')
aAdd(descris,'{"COND;CHEQ"      ,"1"   , "!"              }')

if essupervisor
   aAdd(aKey,{"ALT_K:","ABM LIM:",K_ALT_K,"ABMLIMIT()"})
   aAdd(aKey,{"ALT_L:","LIMITES:",K_ALT_L,"LIMIT(.F.)"})
   aAdd(aKey,{"ALT_P:","OP:",K_ALT_P,"OPA3()"})
endif
aAdd(aKey,{"F5:","VARIOS:",K_F5,"LIMIT(.T.)"})
aAdd(aKey,{"F6:","CTAS:",K_F6,"CTRLCTA(.f.,Confirm('Informe?',{'Total','Discriminado'})==2)"})
aAdd(aKey,{"F10:","CTAS:",K_F10,"totcheqcart()"})
aAdd(aKey,{"F7:","IMPR.:",K_F7,"IMPRI()"})
aAdd(aKey,{"F8:","FEC:",K_F8,"FECHA()"})
aAdd(aKey,{"F9:","DESC.:",K_F9,"DESCUENTO()"})
aAdd(aKey,{"ALT+A:","ANUL:",K_ALT_A,"ANULAFAC()"})
aAdd(aKey,{"ALT+M:","MUT:",K_ALT_M,"MUTUOS()"})
aAdd(aKey,{"ALT+N:","CORRE FAC:",K_ALT_N,"NUMFAC()"})
aAdd(aKey,{"ALT+I:","INF.FIN.:",K_ALT_I,"INFOFINANC(field->cli2)"})
aAdd(aKey,{"ALT+E:","EMPRESAS:",K_ALT_E," BuscaEmpresa()"})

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
      chefac:= {}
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
	 xxxooo:= confirm("Facturar a cliente: "+alltrim(mae_cli->nombre)+" "+if(tipoiva<=2,"FAC A","FAC B"),{"Correcto","Corregir"})
	 if xxxooo==1
            if tipoiva<=2
               dnroFact:= ActRecurso(1)
               dPrefijo:= "A-1-"
            else
               dnroFact:= ActRecurso(2)
               dPrefijo:= "B-1-"
            endif
            pvfg:= .t.
            aLista:= {}
            While !Eof() .and. Cliente==xCli
	       aAdd(chefac,recno())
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
	       CHEQ_TER->filacheq   := if(sincesion=="S",1,0)
               xxneto:= dif()
               if _descu<>0
                  xxneto-= xxneto*(_descu/100)
               endif
               if fondogar==0
                  aAdd(aLista,"  Ch:"+nrocheque+" Bco:"+bancos->(cmpreturn(cheq_Ter->codbanco,{|| denombanco},1,.f.))+" Vto:"+dtoc(fecha)+"  "+str(importe)+" "+sincesion)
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
                  aAdd(aLista,"  "+nrocheque+" "+dtoc(fecha)+"  "+str(importe)+"  "+str(fondogar)+"   "+sincesion+"   "+str(importe-Fondogar,10,2))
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
	    totrete:= 0
	    if totComis>1200 .and. left(dPrefijo,1)=="A"
	       totrete:= round((totComis-1200)*0.06,2)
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
            CambioCh->RETE:= totrete
            CambioCh->TOTAL:= totComis+totIva+totIvaNI+totrete
            CambioCh->Capital:= totVenta
            CambioCh->fondogar:= totfg

            //grabo la factura en la resma de ordenes de pagos a comercio "A1"
            Imprime(pLaser,1,dPrefijo,dNroFact,aLista,totventa,totfg,totcomis,totiva,totivani,tipoiva,,,totrete)
	 else
	    for jj:= 1 to len(chefac)
	       dbgoto(chefac[jj])
	       dbdelete()
	    endfor	       
	    dbgotop()
	    op:= 3
            exit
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

Function valimporte(x)
local rta:= .f.
local rta1 := .f.
local rta2 := .f.
if x>0
   if field->cliente>0
      rta1:= valimpo(x,field->cliente)
   else
      rta1:= .f.
   endif
   if field->cli2>0 .and. field->cliente<>field->cli2
      rta2:= valimpo(x,field->cli2)
   else
      rta2:= .t.
   endif
   if essupervisor
      rta1:= .t.
      rta2:= .t.
   endif
endif
rta:= !(!rta1 .or. !rta2)
return rta


Function valimpo(x,cli)
//controlar el cheque q me traen cliente y cli2
local rn:= cheq_ter->(recno())
local or:= cheq_ter->(indexord())
local xpos
local lim
local xtot
local rnc
local xotros
local rta:= .t.
   lim:= val(mae_cli->(cmpReturn(cli,{|| limiteche},1,.f.)))
   if lim>0
      xpos := aScan(aCtrlCtas,{|r| r[1]==cli})
      if xpos==0
         xtot:= encartera(cli,.f.)
         aAdd(aCtrlCtas,{cli,xtot[1]+xtot[2]})
	 xpos:= len(aCtrlCtas)
      endif
      xotros:= 0
      rnc:= cotaux->(recno())
      CotAux->(dbGoTop())
      While CotAux->(!Eof())
         if cotaux->(cliente==cli .or. cli2==cli) .and. cotaux->(recno())<>rnc
            xotros+= cotaux->importe
         endif
         CotAux->(dbSkip())
         work()
      EndDo
      cotaux->(dbgoto(rnc))
      if aCtrlCtas[xpos,2]+x+xotros>lim
         Error("Cuenta "+left(mae_cli->nombre,10)+" Excedida en: "+alltrim(str(aCtrlCtas[xpos,2]+x+xotros-lim,12,2)),"Limite: "+alltrim(str(lim,12,2)),"En Cartera: "+alltrim(str(aCtrlCtas[xpos,2],12,2))+" Recibidos ahora: "+alltrim(str(xotros+x,12,2)))
	 rta:= .f.
      endif      
   else
      xpos := aScan(aLim,cli)
      if xpos==0
         aAdd(aLim,cli)
	 Error("Cuenta "+alltrim(mae_cli->nombre),"Cuenta sin limites de credito") 
      endif
   endif
return rta

Function wsc()
if empty(field->sincesion)
   field->sincesion:= "N"
endif
return .t.

Procedure chkboletin()
return

Procedure bajaautom()
return

Procedure MUTUOS()
local getlist:= {}
local scr:= saveScreen()
loca xcli
local xcapi
local xinte
local xrete
local xdetalle
xcli:= 0
xcapi:= 0
xinte:= 0
xrete:= 0
xdetalle:= ""
while .t.
   xtipo:= "F"
   xIntCta:= space(10)
   nRecu(4,4,21,70)
   @ 5,5 Say "Cliente:" get xcli  Picture "99999999" valid Ayu2CliCarga(@xcli,"Cliente",5,30)
   @ 6,5 Say "Capital:" get xcapi Picture "9999999.99" valid xcapi>=0
   @ 7,5 Say "Interes:" get xinte Picture "9999999.99" valid xinte>=0
   @ 8,5 Say "Retenciones:" get xrete Picture "9999999.99" valid xrete>=0
   @ 9,5 Say "[F]actura/Nota [C]red.:" get xtipo Picture "!" valid xtipo$"FC"
   @10,5 Say "Interes Cuenta N§:" get xIntCta Picture "@!" valid empty(xIntCta) .or. (cheq_Ter->(cmpreturn(xIntCta,,2,.f.)) .and. empty(cheq_ter->nrofactura) .and. empty(cheq_ter->egreso_che))
   @11,5 Say "Detalle:"
   read
   if lastkey()==27
      exit
   endif
   if !Empty(xIntCta)
      @10,30 Say "Importe: "+str(cheq_Ter->importe_ch)+".- Vto:"+dtoc(cheq_Ter->vtocheque)
   endif
   xdetalle:= memoedit(xdetalle,12,5,20,56,.t.,"MUTUOEM",50)
   if confirm("Confirma operacion:",{"Si","No"})==1
      if xtipo=="C"
         xcapi:= -xcapi
         xinte:= -xinte
	 xrete:= -xrete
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
         dnroFact:= ActRecurso(1)
         dPrefijo:= "A-1-"
      else
         dnroFact:= ActRecurso(2)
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
      totrete:= xrete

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
      CambioCh->RETE:= xrete
      CambioCh->TOTAL:= totComis+totIva+totIvaNI+xrete
      //CambioCh->Obs:= xdetalle //no lo guardo mas
      CambioCh->mutuo:= .t.
      if !empty(xIntCta)
         cheq_Ter->(nrLock())
         cheq_ter->Egreso_Che:= nFecha
         cheq_Ter->Depos_Cta:= "MUTUO"
         cheq_Ter->nrofactura:= dPrefijo+AllTrim(Str(dNroFact))
      endif
      //grabo la factura en la resma de ordenes de pagos a comercio "A1"
      Imprime(pLaser,1,dPrefijo,dNroFact,aLista,totventa,0,totcomis,totiva,totivani,tipoiva,xdetalle,xtipo,xrete)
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
         nrof:= left(nrof,12)
         if cheq_ter->(dbSeek(nrof,.f.))
            while cheq_Ter->(!Eof() .and. nrofactura==nrof)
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
local xop
xop:= confirm("Confirma correr el numero de factura",{"No","A","B"})
if xop==2
   dnroFact:= ActRecurso(1)
   Error("Tomar factura N§ A1-"+Str(dNroFact))
endif
if xop==3
   dnroFact:= ActRecurso(1)
   Error("Tomar factura N§ B1-"+Str(dNroFact))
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

Function vControlDevuelto(vCliente)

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

Function ControlDevuelto(vCliente,vdni)
local xpv
local avenc:= {}
local xxpos
local totch:= 0
local xxxok:= .f.
local cdni:= vCliente
if vdni>0
   cdni:= vdni
endif
xpv:= .t.
xxpos:= aScan(aInfo,{|x| x[1]==vCliente})
if xxpos==0
   //buscar cartera de cheques
   aAdd(aInfo,{vCliente,0})
   xxpos:= len(aInfo)
else
   aInfo[xxpos,2]:= 0
endif
Cheq_Ter->(DbSetOrder(7))
Cheq_Ter->(DbSeek(Str(vCliente,8),.F.))
While !Cheq_Ter->(Eof()) .And. Cheq_Ter->Cli2 == vCliente
   If Cheq_Ter->Dev_Che
     if xpv
        startprn(.t.,1)
        xpv:= .f.
        ? "Cheques Devueltos"
     endif
     ? "Ch:"+Cheq_Ter->NroCheque+" $"+str(cheq_ter->importe_ch,10,2)+" Banco:"+CodBanco+"-"+Bancos->(CmpReturn(Cheq_Ter->CodBanco,{||DenomBanco},1,.F.)),"Cliente:"+Str(Cheq_Ter->Cliente,5)+"-"+Mae_Cli->(CmpReturn(Cheq_Ter->Cliente,{||Nombre},1,.F.)),"Motivo:"+Cheq_Ter->Comentario
   EndIf
   if cheq_ter->vtocheque>=mydate()
      aAdd(aVenc,cheq_ter->(recno()))
      totch+= cheq_ter->importe_ch
   endif
   Cheq_Ter->(DbSkip())
EndDo
aInfo[xxpos,2]:= totch
if !xpv
   if !empty(aVenc)
      ? "Cheques a Vencer"
      for i:= 1 to len(aVenc)
         cheq_ter->(dbgoto(aVenc[i]))
         ? "Ch:"+Cheq_Ter->NroCheque+" $"+str(cheq_ter->importe_ch,10,2)+" Banco:"+CodBanco+"-"+Bancos->(CmpReturn(Cheq_Ter->CodBanco,{||DenomBanco},1,.F.)),"Cliente:"+Str(Cheq_Ter->Cliente,5)+"-"+Mae_Cli->(CmpReturn(Cheq_Ter->Cliente,{||Nombre},1,.F.)),"Vto:",cheq_Ter->vtocheque
      endfor
   endif
endif
if !xpv
   endprn()
endif
Return .t.


Procedure Reimprime()
//opcion para reimprimir
local xcli:= 0
local totventa:= 0
local totfg:= 0
local totcomis:= 0
local totiva:= 0
local totivani:= 0
local tipoiva:= 0

xfactura:= space(15)
nRecu(5,5,10,70)
@ 6,6 Say "Factura:" Get xFactura 
read
if lastkey()==27
   return
endif

cambioch->(dbsetorder(1))
if !cambioch->(dbseek(xFactura,.f.))
   Error("Factura no existe")
   Return
endif

xCli:= CambioCh->Cliente

xFactura:= left(xFactura,12)

cheq_ter->(dbsetorder(8)) //nrofactura
if !cheq_ter->(dbseek(xfactura,.f.))
   Error("Factura no existe")
   Return
endif

xcli:= cheq_ter->cliente

mae_cli->(cmpreturn(xCli,,1,.f.))
tipoiva:= val(mae_cli->CondIva)
if tipoiva==0
   tipoiva:= 1
endif
dnroFact:= val(substr(xfactura,5))
dPrefijo:= left(xFactura,4)
if left(xfactura,1)=="A"
   //dnroFact:= ActRecurso(1)
else
   //dnroFact:= ActRecurso(2)
endif
pvfg:= .t.
////////////////
         nFecha:= CambioCh->Fecha
         totcomis:= CambioCh->Neto
         totiva:= CambioCh->IVAINS
         totivani:= CambioCh->IVANOINS
         totVenta:= CambioCh->Capital
         totfg:= CambioCh->fondogar
	 totrete:= Cambioch->rete
///////////////

aLista:= {}
select cheq_ter
While !Eof() .and. nrofactura==xFactura
            /*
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
	    */
	    importe:= cheq_ter->importe_ch
            if fondogar==0
               aAdd(aLista,"  Ch:"+cheq_ter->nrocheque+" Bco:"+bancos->(cmpreturn(cheq_Ter->codbanco,{|| denombanco},1,.f.))+" Vto:"+dtoc(cheq_ter->vtocheque)+"  "+str(cheq_ter->importe_ch)+" "+if(cheq_ter->filacheq==1,"S","N"))
            else
               if pvfg
                  pvfg:= .f.
                  aAdd(aLista,"  Cesion de las facturas que se detallan.-")
                  aAdd(aLista,"  Factura     Vto           Importe  F.Garantia")
               endif
               aAdd(aLista,"  "+cheq_ter->nrocheque+" "+dtoc(cheq_ter->vtocheque)+"  "+str(cheq_ter->importe_ch)+"  "+str(cheq_ter->fondogar)+"   "+if(cheq_ter->filacheq==1,"S","N")+"    "+str(cheq_ter->(importe_ch-Fondogar),10,2))
            endif
            cheq_ter->(dbskip())
            work()
         enddo
         if totfg>0
            aAdd(aLista,"                         "+str(totventa+totfg,10,2)+"  "+str(totfg,10,2))
            aAdd(aLista,"                                                  ")
            aAdd(aLista,"  El fondo de garantia ser  devuelto una vez hecho")
            aAdd(aLista,"  efectivo el pago deducidos los conceptos de ley.")
            aAdd(aLista,"  tasa de punitorios 13%.-                        ")
         endif

         //grabo la factura en la resma de ordenes de pagos a comercio "A1"
         Imprime(pLaser,1,dPrefijo,dNroFact,aLista,totventa,totfg,totcomis,totiva,totivani,tipoiva,,,totrete)



Return

**********

Function Imprime(lpt,tprn,dPrefijo,xFactura,aListCh,totventa,totfg,totcomis,totiva,totivani,tipoiva,xdetalle,xtipo,trete)
local aComp:= {"ORIGINAL","DUPLICADO","TRIPLICADO","CUADRUPLICADO"}
local xivains:= xivanoins:= xtotal:= 0,copi:= 3,i,iii
Local CondicionIva:={"RESPONSABLE INSCRIPTO   ","RESPONSABLE NO INSCRIPTO","EXENTO                  ","CONSUMIDOR FINAL        ","MONOTRIBUTO             "}
Error("INSERTE FACTURA "+dPrefijo+AllTrim(Str(xfactura,8)),"EN LA HP 640C")
xsigno:= 1
ifnil(@trete,0)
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
         xtotal:= (totVenta+totcomis+totiva+totivani+trete)*xsigno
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
         xtotal:= (totVenta+totcomis+totiva+totivani+trete)*xsigno
         ?
         ?
         ?
         ?
         ? nNegrita(" "+Str(totVenta*xsigno,10,2)+" "+Str(TotComis*xsigno,10,2)+" "+Str(xIvaIns,10,2)+" "+Str(xIvaNoIns,10,2)+" "+Str(0,8,2)+" "+Str(tRete*xsigno,8,2)+" "+Str(xTotal,13,2))
      endif
   else
      For iii:= 1 to len(aListCh)
         ? nNegrita(aListch[iii])
      EndFor
      if tipoiva>2
         ? nNegrita("                                                                 "+Str(totcomis+totiva,11,2))
         For iii:= len(aListCh)+1 to 23
            ?
         EndFor
         xivains:= totiva
         xivanoins:= totivani
         xtotal:= round(totVenta,2)-round(totcomis+totiva+totivani+trete,2)
         ? nNegrita("Presto conformidad a la presente cesi¢n de documentos,")
         ? nNegrita("por valor de $ "+padr(alltrim(str(totVenta,10,2)),10,"-")+". Obligandome  a  abonar los")
         ? nNegrita("mismos mas intereses y recargos en caso que alguno  de")
         ? nNegrita("los valores cesionados sean devueltos o rechazados por")
         ? nNegrita("cualquier motivo, me hago responsable solidariamente. ")
         ? nNegrita("A tal fin fijo domicilio en lo indicado utsupra  y  me")
         ? nNegrita("y me somento a los tribunales ordinarios de la  ciudad")
         ? nNegrita("de Cordoba, Argentina.                                ")
         ? nNegrita("Recibiendo el importe de conformidad.")
         ? nNegrita("Tasa de Interes por Mora 5% mensual.")
         ? nNegrita("Gastos por cheque devuelto $40 mas impuestos.")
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
         ? nNegrita("                                                                 "+Str(totcomis+totiva,11,2))
         For iii:= len(aListCh)+1 to 20
            ?
         EndFor
         ? nNegrita("Presto conformidad a la presente cesi¢n de documentos,")
         ? nNegrita("por valor de $ "+padr(alltrim(str(totVenta,10,2)),10,"-")+". Obligandome  a  abonar los")
         ? nNegrita("mismos mas intereses y recargos en caso que alguno  de")
         ? nNegrita("los valores cesionados sean devueltos o rechazados por")
         ? nNegrita("cualquier motivo, me hago responsable solidariamente. ")
         ? nNegrita("A tal fin fijo domicilio en lo indicado utsupra  y  me")
         ? nNegrita("y me somento a los tribunales ordinarios de la  ciudad")
         ? nNegrita("de Cordoba, Argentina.                                ")
         ? nNegrita("Recibiendo el importe de conformidad.")
         ? nNegrita("Tasa de Interes por Mora 5% mensual.")
         ? nNegrita("Gastos por cheque devuelto $40 mas impuestos.")
         ?
         ?
         ?
         ? nNegrita("      ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ")
         ? nNegrita("      Firma, documento y aclaraci¢n.")
         ?
         ? nNegrita("                                                                 "+Str(totcomis,11,2))
         xivains:= totiva
         xivanoins:= totivani
         xtotal:= round(totVenta,2)-round(totcomis+totiva+totivani+trete,2)
         ?
         ?
         ?
         ?
         ? nNegrita(" "+Str(totVenta,10,2)+" "+Str(TotComis,10,2)+" "+Str(xIvaIns,10,2)+" "+Str(xIvaNoIns,10,2)+" "+Str(0,8,2)+" "+Str(tRete,8,2)+" "+Str(xTotal,13,2))
      endif
   endif
   Eject
endfor
EndPrint()
Return

function chblo(mode,pos)
if mode==0
   @ 0,1 Say space(maxcol())
   @ 1,1 Say space(maxcol())
   @ 2,1 Say space(maxcol())
   @ 3,1 Say space(maxcol())
   if cliente <> 0 .and. mae_cli->(cmpreturn(cotaux->cliente,,1,.f.))
      @ 1,1 Say AllTrim(mae_cli->nombre)+' / '+AllTrim(mae_cli->obsche)+' / '+mae_cli->cuit+' /Lim:'+alltrim(str(mae_cli->limiteche,10,0))
   endif
   if cli2 <> 0 .and. cli2<>cliente .and. mae_cli->(cmpreturn(cotaux->cli2,,1,.f.))
      @ 2,1 Say AllTrim(mae_cli->nombre)+' / '+AllTrim(mae_cli->obsche)+' / '+mae_cli->cuit+' /Lim:'+alltrim(str(mae_cli->limiteche,10,0))
   endif
   if cli2<>0
      xxpos:= aScan(aInfo,{|x| x[1]==cli2})
      if xxpos>0
         @ 0,50 Say "MONTO DE CHEQUES: "+str(aInfo[xxpos,2],12,2)
      else
         @ 0,50 Say "                              "
      endif
      infofin->(dbsetorder(1))
      if infofin->(dbseek(str(cotaux->cli2,8),.f.,.t.))
         if empty(infofin->feccar)
            @ 3,44 Say "ULT.INFO: "+dtoc(infofin->fecha)+" SIN CARGAR "+str(infofin->id,5)+"  "
	 else
            @ 3,44 Say "ULT.INFO: "+dtoc(infofin->feccar)+" CARGADO   "+str(infofin->id,5)+"  "
	 endif
      else
         @ 3,44 Say "                                    "
      endif
   else
      @ 0,50 Say "                              "
      @ 3,44 Say "                                    "
   endif
endif
return

function abmlimit()
Local aDatos:= {}, aIndices:= {}
local ca:= select()
local rn:= mae_cli->(recno())

aAdd(aDatos,{"CODIGO"              ,"V","CODIGO"         ,"99999999"      ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"APELLIDO Y NOMBRE(S)","M","NOMBRE"         ,"@!"            ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"LIMITE"              ,"M","LIMITECHE"      ,"99999999999.99",".T.",".T."               ,Nil   })

aAdd(aIndices,{"NOMBRE:",2,'',.f.,.f.})
aAdd(aIndices,{"DNI:"   ,1,'',.f.,.f.})

select mae_cli

mae_cli->(abmTabla(,,,,aDatos,2,{|| .f.},aIndices,{|| .f.}))

dbgoto(rn)
select (ca)

return


Function limit(xmodo)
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
   xdni1:= mae_cli->dni
   xcuit1:= mae_cli->cuit
   xcondiva1:= val(mae_cli->condiva)
   lim1:= mae_cli->limiteche
   obs1:= mae_cli->obsche
   xDomi1:= mae_cli->Domicilio
   xRS1:= mae_cli->nombre
   esvip1:= mae_cli->vip
   xpass1:= mae_cli->password
   if xmodo
      @ 6,6 Say "Lim. de cheq de "+alltrim(mae_cli->nombre)+":" get lim1 picture "99999999999.99" when essupervisor
      @ 7,6 Say "Razon Social:" Get xRS1 Picture "@!" valid !empty(xRS1)
      @ 8,6 Say "Domicilio:" Get xDomi1 Picture "@!" valid !empty(xDomi1)
      @ 9,6 Say "Obs:" Get obs1 Picture "@!"
      @10,6 Say "DNI:" Get xdni1 Picture "99999999" valid xdni1 >= 0
      @10,30 Say "CUIT:" Get xcuit1 Picture "99-99999999-9" 
      @11,6 Say "CONTR:" Get xCondIva1 Picture "9" Valid AyuIva(@xCondIva1,CondicionIva)
      @11,40 Say "Es VIP:" Get esvip1 Picture "!" valid esvip1$"SN"
      @11,50 Say "Password" Get xpass1 Picture "@!" 
   else
      @ 6,6 Say "Lim. de cheq de "+alltrim(mae_cli->nombre)+":" get lim1 picture "99999999999.99" when essupervisor
   endif
   sen:= .t.
endif
if cli2 <> 0 .and. cli2<>cliente .and. mae_cli->(cmpreturn(cotaux->cli2,,1,.f.))
   xdni2:= mae_cli->dni
   xcuit2:= mae_cli->cuit
   xcondiva2:= val(mae_cli->condiva)
   lim2:= mae_cli->limiteche
   obs2:= mae_cli->obsche
   xDomi2:= mae_cli->Domicilio
   xRS2:= mae_cli->nombre
   esvip2:= mae_cli->vip
   xpass2:= mae_cli->password
   if xmodo
      @12,6 Say "Lim. de cheq de "+alltrim(mae_cli->nombre)+":" get lim2 picture "99999999999.99" when essupervisor
      @13,6 Say "Razon Social:" Get xRS2 Picture "@!" valid !empty(xRS2)
      @14,6 Say "Domicilio:" Get xDomi2 Picture "@!" valid !empty(xDomi2)
      @15,6 Say "Obs:" Get obs2 Picture "@!"
      @16,6 Say "DNI:" Get xdni2 Picture "99999999" valid xdni2 >= 0
      @16,30 Say "CUIT:" Get xcuit2 Picture "99-99999999-9"
      @17,6 Say "CONTR:" Get xCondIva2 Picture "9" Valid AyuIva(@xCondIva2,CondicionIva)
      @17,40 Say "Es VIP:" Get esvip2 Picture "!" valid esvip2$"SN"
      @17,50 Say "Password" Get xpass1 Picture "@!" 
   else
      @7,6 Say "Lim. de cheq de "+alltrim(mae_cli->nombre)+":" get lim2 picture "99999999999.99" when essupervisor
   endif
   sen:= .t.
endif
if sen
   read
   if lastkey()<>27
      if cliente <> 0 .and. mae_cli->(cmpreturn(cotaux->cliente,,1,.f.))
         mae_cli->(nrlock())
         mae_cli->limiteche:= lim1
         if xmodo
            mae_cli->obsche:= obs1
            mae_cli->cuit:= xcuit1
	    mae_cli->dni:= xdni1
            mae_cli->domicilio:= xdomi1
            mae_cli->nombre:= xRS1
            mae_cli->condiva:= str(xcondiva1,1)
	    mae_cli->vip:= esvip1
	    mae_cli->password:= xpass1
	 endif
         mae_cli->(dbunlock())
         mae_cli->(dbcommit())
      endif
      if cli2 <> 0 .and. cli2<>cliente .and. mae_cli->(cmpreturn(cotaux->cli2,,1,.f.))
         mae_cli->(nrlock())
         mae_cli->limiteche:= lim2
         if xmodo
            mae_cli->obsche:= obs2
            mae_cli->cuit:= xcuit2
	    mae_cli->dni:= xdni2
            mae_cli->domicilio:= xdomi2
            mae_cli->nombre:= xRS2
            mae_cli->condiva:= str(xcondiva2,1)
	    mae_cli->vip:= esvip2
	 endif
	 mae_cli->password:= xpass2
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
   ? "Fecha de emision:",mydate(),"CONTROL DE FECHAS DE CHEQUES     Hoja",str(h++,3)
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
if !empty(nro) //.and. !empty(cod)
   cheq_ter->(dbSetOrder(2))
   if cheq_ter->(dbseek(nro,.f.))
      //while cheq_ter->(!Eof() .and. nrocheque==nro)
         //if cheq_ter->codbanco==cod
            Error("Cheque ya registrado")
            rta:= .f.
        //    exit
         //endif
         //cheq_ter->(dbSkip())
      //enddo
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
         if cheq_ter->vtocheque < mydate()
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
            chts:= chtstatus()
            ?? "",aStatus[chts]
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
         if cheq_ter->vtocheque < mydate()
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
            chts:= chtstatus()
            ?? "",aStatus[chts]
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
         if cheq_ter->vtocheque < mydate()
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
            chts:= chtstatus()
            ?? "",aStatus[chts]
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

Function tituctrlcart(h)
if h==1 .or. prow()>60
   if h>1
      eject
   endif
   ? "Fecha de emision:",mydate(),"CONTROL DE FECHAS DE CHEQUES     Hoja",str(h++,3)
   SetComp(.t.)
   ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
   ? "                                                   CHEQUES        CHEQUES "
   ? "N§     CLIENTE                                     VENCIDOS       A VENCER"
   ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
   SetComp(.f.)
endif
return


function TotCheqCart()
local tot1:= 0
local tot2:= 0
local ctot1:=0
local ctot2:=0
local totgen:= 0
local vtotgen:= 0
local cli:= 0
tot1:= 0
tot2:= 0
vtot1:= 0
vtot2:= 0
ctot1:= 0
ctot2:= 0
xxop:= confirm("Detallado?",{"Si","No","Resumen"})
if xxop==1
   xdetalle:= "S"
else
   if xxop==3
      xdetalle:= "R"
   else
      xdetalle:= "N"
   endif
endif
startprn(,1)
h:= 1
mae_cli->(dbgotop())
While mae_cli->(!eof())
   rncl:= mae_cli->(recno())
   if mae_cli->vip=="S"
      tvip:= {}
      tot1:= 0
      tot2:= 0
      vtot1:= 0
      vtot2:= 0
      ctot1:= 0
      ctot2:= 0
      cli:= mae_cli->codigo
      tituctrlcart(@h)
      xpv:= .t.
      cheq_ter->(dbSetOrder(1))
      if cheq_ter->(dbSeek(str(cli,8),.f.))
         pv1:= .t.
         while cheq_ter->(!Eof() .and. cheq_ter->cliente==cli)
            if empty(cheq_ter->egreso_che) .and. empty(cheq_ter->depos_cta) .and. (cheq_ter->cliente==cheq_ter->cli2 .or. cheq_ter->cli2==0)
               if cheq_ter->vtocheque < mydate()
                  tot1+= cheq_Ter->importe_ch
                  vtotgen+= cheq_Ter->importe_ch
               else
                  tot2+= cheq_Ter->importe_ch
                  totgen+= cheq_Ter->importe_ch
               endif
               tituctrlcart(@h)
               if xpv
                  xpv:= .f.
                  ? "**************************************************************"
                  ? "CONTROL DE:",mae_cli->codigo,mae_cli->nombre
                  ? "**************************************************************"
               endif
               if xdetalle=="S"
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
                  chts:= chtstatus()
                  ?? "",aStatus[chts]
                  SetComp(.f.)
               endif
            endif
            cheq_ter->(dbSkip())
            work()
         enddo
      endif
      if tot1<>0 .or. tot2<>0
         SetComp(.t.)
         ? "Cheques Propios:                                 ",str(Tot1,12,2),str(Tot2,12,2)
         SetComp(.f.)
      endif
      aresumen:= {}
      stot1:= tot1
      stot2:= tot2
      cheq_ter->(dbSetOrder(1))
      if cheq_ter->(dbSeek(str(cli,8),.f.))
         pv1:= .t.
         while cheq_ter->(!Eof() .and. cheq_ter->cliente==cli)
            if empty(cheq_ter->egreso_che) .and. empty(cheq_ter->depos_cta) .and. !(cheq_ter->cliente==cheq_ter->cli2 .or. cheq_ter->cli2==0)
               esvip:= .f.
               if mae_cli->(cmpreturn(cheq_ter->cli2,,1,.f.))
                  if mae_cli->vip=="S"
                     esvip:= .t.
                  endif
               endif
               mae_cli->(cmpreturn(cli,,1,.f.))
               if esvip
                  if cheq_ter->vtocheque < mydate()
                     vtot1+= cheq_Ter->importe_ch
                  else
                     vtot2+= cheq_Ter->importe_ch
                  endif
  	          xpos:= aScan(tvip,{|x| x[1]==cheq_ter->cli2})
		  if xpos==0
		     aAdd(tvip,{cheq_ter->cli2,0,0})
		     xpos:= len(tvip)
		  endif
  		  tvip[xpos,if(cheq_ter->vtocheque < mydate(),2,3)]+= cheq_ter->importe_ch
               else
                  if cheq_ter->vtocheque < mydate()
                     tot1+= cheq_Ter->importe_ch
                     vtotgen+= cheq_Ter->importe_ch
                  else
                     tot2+= cheq_Ter->importe_ch
                     totgen+= cheq_Ter->importe_ch
                  endif
               endif
               tituctrlcart(@h)
               if xpv
                  xpv:= .f.
                  ? "**************************************************************"
                  ? "CONTROL DE:",mae_cli->codigo,mae_cli->nombre
                  ? "**************************************************************"
               endif
               if xdetalle=="S"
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
                  chts:= chtstatus()
                  ?? "",aStatus[chts]
                  if esvip
                     ?? " *** VIP *** "
                  endif
                  SetComp(.f.)
	       else
	          if xdetalle=="R"
                     if !esvip
		        xpos:= aScan(aResumen,{|x| x[1]==cheq_ter->cli2})
                        if cheq_ter->vtocheque < mydate()
			   xindi:= 2
			else
			   xindi:= 3
			endif  
			if xpos==0
			   aAdd(aResumen,{cheq_ter->cli2,0,0})
			   xpos:= len(aResumen)
			endif
  		        aResumen[xpos,xindi]+= cheq_ter->importe_ch
                     endif
		
		  endif
               endif
            endif
            cheq_ter->(dbSkip())
            work()
         enddo
      endif
      if tot1-stot1<>0 .or. tot2-stot2<>0
         if xdetalle=="R"
	    For r:= 1 to len(aResumen)
	       ? Str(aResumen[r,1],8),mae_cli->(cmpreturn(aResumen[r,1],{|| nombre},1,.f.)),Str(aResumen[r,2],10,2),Str(aResumen[r,3],10,2)
	    endfor
	 endif
         SetComp(.t.)
         ? "Cheques de Terceros: (no vip)                    ",str(Tot1-stot1,12,2),str(Tot2-stot2,12,2)
         SetComp(.f.)
      endif
      mae_cli->(cmpreturn(cli,,1,.f.))
      ovip:= {}
      stot1:= tot1
      stot2:= tot2
      cheq_ter->(dbSetOrder(7))
      if cheq_ter->(dbSeek(str(cli,8),.f.))
         pv1:= .t.
         while cheq_ter->(!Eof() .and. cheq_ter->cli2==cli)
            if cheq_ter->cli2<>cheq_ter->cliente .and. empty(cheq_ter->egreso_che) .and. empty(cheq_ter->depos_cta)
               if cheq_ter->vtocheque < mydate()
                  tot1+= cheq_Ter->importe_ch
                  vtotgen+= cheq_Ter->importe_ch
               else
                  tot2+= cheq_Ter->importe_ch
                  totgen+= cheq_Ter->importe_ch
               endif
               xpos:= aScan(ovip,{|x| x[1]==cheq_ter->cliente})
  	       if xpos==0
	          aAdd(ovip,{cheq_ter->cliente,0,0})
	          xpos:= len(ovip)
	       endif
  	       ovip[xpos,if(cheq_ter->vtocheque < mydate(),2,3)]+= cheq_ter->importe_ch

               tituctrlcart(@h)
               if xpv
                  xpv:= .f.
                  ? "**************************************************************"
                  ? "CONTROL DE:",mae_cli->codigo,mae_cli->nombre
                  ? "**************************************************************"
               endif
               if xdetalle=="S"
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
                  chts:= chtstatus()
                  ?? "",aStatus[chts]
                  SetComp(.f.)
               endif
            endif
            cheq_ter->(dbSkip())
            work()
         enddo
      endif
      if tot1-stot1<>0 .or. tot2-stot2<>0
         SetComp(.t.)
         //? "Subtotal Propios traidos por terceros            ",str(Tot1-stot1,12,2),str(Tot2-stot2,12,2)
         for v:= 1 to len(ovip)
            ? padr("Cheques traidos por: ("+alltrim(Str(ovip[v,1],8))+") "+alltrim(mae_cli->(cmpreturn(ovip[v,1],{|| nombre},1,.f.))),51),Str(ovip[v,2],10,2),Str(ovip[v,3],12,2)
         endfor
         SetComp(.f.)
      endif
      stot1:= tot1
      stot2:= tot2
      if tot1<>0 .or. tot2<>0
         SetComp(.t.)
         ? "Total de cheques                                 ",str(Tot1,12,2),str(Tot2,12,2)
         SetComp(.f.)
      endif
      if len(tvip)>0
         SetComp(.t.)
         for v:= 1 to len(tvip)
            ? padr("Cheques de ("+alltrim(Str(tvip[v,1],8))+") "+alltrim(mae_cli->(cmpreturn(tvip[v,1],{|| nombre},1,.f.))),49),Str(tvip[v,2],10,2),Str(tvip[v,3],12,2)
         endfor
         SetComp(.f.)
      endif	      
   endif
   mae_cli->(dbgoto(rncl))
   mae_cli->(dbskip())
EndDo
SetComp(.t.)
?
? "Total de cheques                                 ",str(vTotgen,12,2),str(Totgen,12,2)
SetComp(.f.)
eject
endprn()

Return


function encartera(cli,discr,show)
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
ifnil(@show,.t.)
if !show
   discr:= .f.
endif
tot1:= 0
tot2:= 0
ctot1:= 0
ctot2:= 0
auxstot1:= 0
auxstot2:= 0
cheq_ter->(dbSetOrder(1))
if cheq_ter->(dbSeek(str(cli,8),.f.))
   pv1:= .t.
   while cheq_ter->(!Eof() .and. cheq_ter->cliente==cli)
      if empty(cheq_ter->egreso_che) .and. empty(cheq_ter->depos_cta) .and. (cheq_ter->cliente==cheq_ter->cli2 .or. cheq_ter->cli2==0)
         if cheq_ter->vtocheque < mydate()
            tot1+= cheq_Ter->importe_ch
         else
            tot2+= cheq_Ter->importe_ch
         endif
         if discr
            tituctrlcart(@h)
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
            chts:= chtstatus()
            ?? "",aStatus[chts]
            SetComp(.f.)
         endif
      endif
      cheq_ter->(dbSkip())
      work()
   enddo
   if show
      ? "SubTotal: Vencido",str(tot1,10,2),"a Vencer",str(tot2,10,2)
   endif
   auxstot1:= tot1
   auxstot2:= tot2
endif

cheq_ter->(dbSetOrder(1))
if cheq_ter->(dbSeek(str(cli,8),.f.))
   pv1:= .t.
   while cheq_ter->(!Eof() .and. cheq_ter->cliente==cli)
      if empty(cheq_ter->egreso_che) .and. empty(cheq_ter->depos_cta) .and. !(cheq_ter->cliente==cheq_ter->cli2 .or. cheq_ter->cli2==0)
         if cheq_ter->vtocheque < mydate()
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
            chts:= chtstatus()
            ?? "",aStatus[chts]
            SetComp(.f.)
         endif
      endif
      cheq_ter->(dbSkip())
      work()
   enddo
   if show
      ? "SubTotal: Vencido",str(tot1,10,2),"a Vencer",str(tot2,10,2)
   endif
   auxstot1:= tot1
   auxstot2:= tot2
endif

cheq_ter->(dbSetOrder(7))
if cheq_ter->(dbSeek(str(cli,8),.f.))
   pv1:= .t.
   while cheq_ter->(!Eof() .and. cheq_ter->cli2==cli)
      if cheq_ter->cli2<>cheq_ter->cliente .and. empty(cheq_ter->egreso_che) .and. empty(cheq_ter->depos_cta)
         if cheq_ter->vtocheque < mydate()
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
            chts:= chtstatus()
            ?? "",aStatus[chts]
            SetComp(.f.)
         endif
      endif
      cheq_ter->(dbSkip())
      work()
   enddo
   if show
      ? "SubTotal: Vencido",str(tot1,10,2),"a Vencer",str(tot2,10,2)
   endif
   auxstot1:= tot1
   auxstot2:= tot2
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
      if cheq_ter->vtocheque < mydate()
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
field->importe:= 0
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
field->importe:= 0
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
rta:= ((xImp-(xImp*(((tasa/100/30) * xDias()))))-gastos)-(importe*(impuesto/1000))
return rta

Function Dif()
return (Importe-FondoGar)-Neto()

Function Impri()
local rr:= recno()
local tot1:= 0
local tot2:= 0
local tot3:= 0
local tot4:= 0
xmail:= confirm("Informe",{"por pantalla","por mail"})==2
if xmail
   vBody:= ""
   vBody+= "Fecha de operacion: "+dtoc(nFecha)+"<br>"
   vBody+= '<TABLE BORDER="1"><TR>'   
   vBody+= '<TH>IMPORTE</TH><TH>VENCIM.</TH><TH>TASA MENSUAL</TH><TH>GASTOS</TH><TH>DIAS</TH><TH>NETO</TH><TH>DIFERENCIA</TH></TR>'
else
   StartPrn(.f.,1)
   ? "Fecha de operaci¢n:",nFecha
   ? "     IMPORTE  VENCIM. TASA MENSUAL     GASTOS    DIAS       NETO DIFERENCIA"
   // 123456789012 12345678 123456789012 1234567890 1234567 1234567890 1234567890
endif
dbgotop()
While !Eof()
   if !empty(importe) .and. !empty(fecvenc)
      if xmail
         vBody+= "<TR>"
         vBody+= "<TD>"+str(importe)+"</TD>"
         vBody+= "<TD>"+dtoc(fecvenc)+"</TD>"
         vBody+= "<TD>"+str(tasa)+"</TD>"
         vBody+= "<TD>"+str(gastos,10,2)+"</TD>"
         vBody+= "<TD>"+str(xdias(),7)+"</TD>"
         vBody+= "<TD>"+str(neto(),10,2)+"</TD>"
         vBody+= "<TD>"+str(dif(),10,2)+"</TD>"
         vBody+= "</TR>"
      else
         ? importe,fecvenc,tasa,Str(gastos,10,2),Str(xdias(),7),Str(neto(),10,2),str(dif(),10,2)
      endif	 
      tot1+= importe
      tot2+= gastos
      tot3+= neto()
      tot4+= dif()
   endif
   skip
enddo
if xmail
   vBody+= "<TR>"
   vBody+= "<TD>"+str(tot1,12,2)+"</TD>"
   vBody+= "<TD></TD>"
   vBody+= "<TD></TD>"
   vBody+= "<TD>"+str(tot2,10,2)+"</TD>"
   vBody+= "<TD></TD>"
   vBody+= "<TD>"+str(tot3,10,2)+"</TD>"
   vBody+= "<TD>"+str(tot4,10,2)+"</TD>"
   vBody+= "</TR>"
   xmail:= ''
   _mail	:= '/usr/bin/thunderbird '
   memowrit(alltrim(getenv('HOME'))+'/tmp/cotiza.html',vBody)
   __run(_mail+' -compose to='+alltrim(xMail)+',subject=Cotizacion,body=ver Archivo cotizacion,attachment=file:///'+alltrim(getenv('HOME'))+'/tmp/cotiza.html')
else
   ? str(tot1,12,2),space(8),space(12),str(tot2,10,2),space(7),str(tot3,10,2),str(tot4,10,2)
   Eject
   EndPrn(,,,,,,.t.)
endif   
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
      Error("Atencion cliente con problemas",alltrim(quiebras->rs),dtoc(quiebras->fecha))
   endif
endif
If Modo=1
  Keyboard(Chr(0))
  Clear TypeAhead
  ControlDevuelto(x,mae_cli->dni)
  //buscar que cantidad de cheques en cartera tenemos de este cliente y
  //mas los que llevo cargados en este cotiza
  //
  xcantch:= 0
  cheq_ter->(dbsetorder(1)) //str(cliente,8)
  cheq_ter->(dbseek(str(x,8),.f.))
  while cheq_ter->(!eof() .and. cliente==x)
     if (cheq_ter->cli2==0 .or. cheq_ter->cli2==cheq_ter->cliente) .and. empty(cheq_ter->egreso_che)
        xcantch++
     endif
     cheq_ter->(dbskip())
  enddo
  cheq_ter->(dbsetorder(7)) //str(cli2)
  cheq_ter->(dbseek(str(x,8),.f.))
  while cheq_ter->(!eof() .and. cli2==x)
     if cheq_ter->cli2<>cheq_ter->cliente .and. empty(cheq_ter->egreso_che)
        xcantch++
     endif
     cheq_ter->(dbskip())
  enddo
  xcant2:= 0
  auxrn:= cotaux->(recno())
  cotaux->(dbgotop())
  while cotaux->(!eof())
     if (cotaux->cliente==x .and. (cotaux->cli2==0 .or. cotaux->cli2==x)) .or. (cotaux->cliente<>cotaux->cli2 .and. cotaux->cli2==x)
        xcant2++     
     endif
     cotaux->(dbskip())
  enddo
  cotaux->(dbgoto(auxrn))
  if xcantch+xcant2>=8
     infofin->(dbsetorder(1))
     infofin->(dbseek(str(x,8),.f.,.t.))
     Error("El librador tiene "+alltrim(str(xcantch,10))+" cheques en cartera",alltrim(str(xcant2,10))+" en esta carga","El ultimo informe se solicito el "+dtoc(infofin->fecha))
     //InfoFinanc(x)  
  endif     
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
   mae_Cli->(ndbunlock())
   mae_cli->(dBCommit())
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


Function BuscaEmpresa()
local scr:= saveScreen(),ok,getlist:= {}
ok:= setkey(K_F7,nil)
nEmp:= Space(20)
While .t.
   nRecu(10,10,12,75)
   @ 11,11 Say "EMPRESA:" get nEmp Picture "@!" valid !Empty(nEmp)
   Read
   if lastkey()==27
      quiebras->(dbClearFil())
      exit
   endif
   filtroemp2(nEmp)
enddo
setkey(K_F7,ok)
Restore Screen From scr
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
      if quiebras->(cmpreturn(e,,1,.f.))
         rta:= .t.
      else
         //empresa no encontrada
         //filtar mostrar similares
         rta:= filtroemp(e)
      endif
      aAdd(aCtrl,{x,quiebras->(recno()),rta})
      return rta
   else
      quiebras->(dbGoto(aCtrl[xpos,2]))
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

mendesde("controlando empresas con problemas",e)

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

Select quiebras
dbgotop()
Set Filter To  matchemp2(aw)>70
dbgotop()

count to xcount

go top

if xcount == 0
   rta:= .f.
else
   if xcount == 1
      rta:= .t.
   else
      if ayuda2("RAZON SOCIAL","RS+'³'+DTOC(FECHA)",,"QUIEBRAS",{{"Nombre:",1},{"Carga.:",1}})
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

Function filtroemp2(e)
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

Select quiebras
dbgotop()
Set Filter To  matchemp2(aw)>70
dbgotop()

count to xcount

go top

if xcount == 0
   rta:= .f.
else
   if ayuda2("RAZON SOCIAL","RS+'³'+DTOC(FECHA)",,"QUIEBRAS",{{"Nombre:",1},{"Carga.:",1}})
      rta:= .t.
   else
      rta:= .f.
   endif
endif

set filter to
menhasta()
select (ca)
return rta

Function matchemp2(aw)
local rta:= 0
For i:= 1 to len(aw)
   if aw[i]$rs
      rta++
   endif
EndFor
Return 100/len(aw)*rta


Function matchemp(aw)
local rta:= 0
For i:= 1 to len(aw)
   if aw[i]$nombre
      rta++
   endif
EndFor
Return 100/len(aw)*rta

Procedure InfoFinanc(x)
if x==0
   return
endif
if !mae_cli->(cmpreturn(x,,1,.f.))
   return
endif
infofin->(dbsetorder(1))
if !infofin->(dbseek(str(x,8),.f.,.t.))
   //si nunca se cargo la unica opcion es imprimir
   xop:= confirm("Seleccione:",{"Nuevo Formulario","Llenar Formulario"})
   do case
   case xop==1
      ImpriForm(x)
   case xop==2
      CargaForm(.t.)
   endcase
else
   //si ya se imprimio antes las opciones son
   //mostrar los datos si es que hay
   //llenar los datos del formulario
   //generar uno nuevo formulario
   if empty(infofin->feccar)
      xop:= confirm("Seleccione:",{"Llenar Formulario","Nuevo Formulario"})
      do case
      case xop==1
         CargaForm(.f.)
      case xop==2
         ImpriForm(x)
      endcase
   else
      xop:= confirm("Seleccione:",{"Ver Informe","Modificar Formulario","Nuevo Formulario"})
      do case
      case xop==1
         VerForm()
      case xop==2
         CargaForm(.f.)
      case xop==3
         ImpriForm(x)
      endcase
   endif
endif
Return

Procedure verForm()
startprn(,1)
xdireccion:= mae_cli->domicilio
xcuit:= mae_cli->cuit
xiniact:= infofin->iniact
xproductos1:= infofin->productos1
xproductos2:= infofin->productos2
xproductos3:= infofin->productos3
xreplegal:= infofin->replegal
xreplegaldni:= infofin->replegdni
xmontofact:= infofin->montofact
xcantemp:= infofin->cantemp
xbienes1:= infofin->bienes1
xbienes2:= infofin->bienes2
xbienes3:= infofin->bienes3
xbancos1:= infofin->bancos1
xbancos2:= infofin->bancos2
xbancos3:= infofin->bancos3
xrefcom1:= infofin->refcom1
xrefcom2:= infofin->refcom2
xrefcom3:= infofin->refcom3
xtelefono1:= infofin->telefono1
xtelefono2:= infofin->telefono2
xtelefono3:= infofin->telefono3
xpropinq:= infofin->propinq
xalquiler := infofin->alquiler

? "CLIENTE: "+str(infofin->cliente)+" "+infofin->nombre
? "FECHA: "+dtoc(infofin->fecha)+" "+infofin->hora
? "DOMICILIO: "+xdireccion
? "CUIT/CUIL: "+xcuit
? "INICIO ACTIVIDAD: "+dtoc(xiniact)
? "PRODUCTOS: "+xproductos1
? "           "+xproductos2 
? "           "+xproductos3
if !empty(xreplegal)
   ? "REP.LEG.: "+xreplegal
   ?? " DNI: "+str(xreplegaldni,8)
endif
? "MONTO FACT.: "+str(xmontofact,12)
?? " EMPLEADOS: "+str(xcantemp,10)
? "BIENES: "+xbienes1
? "        "+xbienes2
? "        "+xbienes3
? "BANCOS: "+xbancos1
? "        "+xbancos2
? "        "+xbancos3
? "REFER.: "+xrefcom1
? "        "+xrefcom2 
? "        "+xrefcom3
? "TELEF.: "+xtelefono1
? "        "+xtelefono2
? "        "+xtelefono3
if xpropinq=="P"
   ? "PROPIETARIO"
endif
if xpropinq=="I"
   ? "INQUILINIO  MONTO DE ALQUILER: "+str(xalquiler,12)
endif
obsif->(dbseek(str(infofin->id),.f.))
while obsif->(!eof() .and. idinfofin==infofin->id)
   if obsif->renglon==1
      ? "OBSER.:",ncomprime(obsif->obs)
   else
      ? "       ",ncomprime(obsif->obs)
   endif
   obsif->(dbskip())
enddo
eject
endprn()
Return


Procedure CargaForm(nuevo)
local scr:= savescreen()
local gl:= getlist
getlist:= {}
pf:= .t.
if nuevo
   infofin->(dbgoto(lastrec()+1))
endif
if right(strtran(alltrim(mae_cli->nombre),".",""),3)==" SA"
   pf:= .f. 
endif
if right(strtran(alltrim(mae_cli->nombre),".",""),4)==" SRL"
   pf:= .f. 
endif
xdireccion:= mae_cli->domicilio
xcuit:= mae_cli->cuit
xiniact:= infofin->iniact
xproductos1:= infofin->productos1
xproductos2:= infofin->productos2
xproductos3:= infofin->productos3
xreplegal:= infofin->replegal
xreplegaldni:= infofin->replegdni
xmontofact:= infofin->montofact
xcantemp:= infofin->cantemp
xbienes1:= infofin->bienes1
xbienes2:= infofin->bienes2
xbienes3:= infofin->bienes3
xbancos1:= infofin->bancos1
xbancos2:= infofin->bancos2
xbancos3:= infofin->bancos3
xrefcom1:= infofin->refcom1
xrefcom2:= infofin->refcom2
xrefcom3:= infofin->refcom3
xtelefono1:= infofin->telefono1
xtelefono2:= infofin->telefono2
xtelefono3:= infofin->telefono3
xpropinq:= infofin->propinq
xalquiler := infofin->alquiler
xErrorInfo:= " "
xCheqDev:= " "

nRecu(1,1,23,118)
if nuevo
   @ 2,2 Say "CLIENTE: "+str(mae_cli->codigo)+" "+mae_cli->nombre 
   @ 3,2 Say "FECHA: "+dtoc(mydate())+" "+time()
else
   @ 2,2 Say "CLIENTE: "+str(infofin->cliente)+" "+infofin->nombre
   @ 3,2 Say "FECHA: "+dtoc(infofin->fecha)+" "+infofin->hora
endif
@ 2,60 Say "ERROR EN INFO:" Get xErrorInfo Picture "!" valid xErrorInfo$"SN"
@ 3,60 Say "CHEQUES DEV..:" Get xCheqDev Picture "!" valid xCheqDev$"SN"
@ 4,2 Say "DOMICILIO:" get xdireccion Picture "@!" valid !empty(xdireccion)
@ 5,2 Say "CUIT/CUIL:" get xcuit Picture "99-99999999-9" valid !empty(xcuit)
@ 5,30 Say "INICIO ACTIVIDAD:" get xiniact
@ 6,2 Say "PRODUCTOS:" get xproductos1 Picture "@!"
@ 7,2 Say "          " get xproductos2 Picture "@!"
@ 8,2 Say "          " get xproductos3 Picture "@!"
if !pf
   @9,2 Say "REP.LEG.:" get xreplegal Picture "@!"
   @9,63 Say "DNI:" get xreplegaldni Picture "99999999"
endif
@10,2 Say "MONTO FACT.:" get xmontofact Picture "999999999999"
@10,30 Say "EMPLEADOS:" get xcantemp Picture "99999999"
@11,2 Say "BIENES:" get xbienes1 Picture "@!"
@12,2 Say "       " get xbienes2 Picture "@!"
@13,2 Say "       " get xbienes3 Picture "@!"
@11,60 Say "BANCOS:" get xbancos1 Picture "@!"
@12,60 Say "       " get xbancos2 Picture "@!"
@13,60 Say "       " get xbancos3 Picture "@!"
@14,2 Say "REFER.:" get xrefcom1 Picture "@!"
@15,2 Say "       " get xrefcom2 Picture "@!"
@16,2 Say "       " get xrefcom3 Picture "@!"
@14,60 Say "TELEF.:" get xtelefono1 Picture "@!"
@15,60 Say "       " get xtelefono2 Picture "@!"
@16,60 Say "       " get xtelefono3 Picture "@!"
@17,2 Say "PROP./INQUILINO" get xpropinq Picture "!" valid xpropinq$"PI "
@17,30 Say "ALQUILER:" get xalquiler Picture "999999999999" when xpropinq=="I"
xdetalle:= ""
if !nuevo
   //armar xdetalle
   xdetalle:= ""
   obsif->(dbseek(str(infofin->id),.f.))
   while obsif->(!eof() .and. idinfofin==infofin->id)
      xdetalle+= rtrim(obsif->obs)+chr(10)
      obsif->(dbskip())
   enddo
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
else
   xdetalle:= ""
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
   xdetalle += chr(10)
endif
   @ 18,2 Say "OBSER.:" Memo xdetalle TOP 18 LEFT 10 BOTTOM 24 RIGHT 117 LONG 100 
   read
   if confirm("Confirma Datos",{"Si","No"})==1
      if nuevo
         ninfo:= ActRecurso(3)
	 infofin->(ndbappend())
	 infofin->id:= ninfo
	 infofin->cli1:= cotaux->cliente
	 infofin->cliente:= mae_cli->codigo
	 infofin->nombre:= mae_cli->nombre
	 infofin->fecha:= mydate()
	 infofin->hora:= time()
      else
         infofin->(nrlock())
      endif
      infofin->feccar:= mydate()
      infofin->direccion:= xdireccion
      infofin->cuit:= xcuit
      infofin->iniact:= xiniact
      infofin->productos1:= xproductos1
      infofin->productos2:= xproductos2
      infofin->productos3:= xproductos3
      infofin->replegal:= xreplegal
      infofin->replegdni:= xreplegaldni
      infofin->montofact:= xmontofact
      infofin->cantemp:= xcantemp
      infofin->bienes1:= xbienes1
      infofin->bienes2:= xbienes2
      infofin->bienes3:= xbienes3
      infofin->bancos1:= xbancos1
      infofin->bancos2:= xbancos2
      infofin->bancos3:= xbancos3
      infofin->refcom1:= xrefcom1
      infofin->refcom2:= xrefcom2
      infofin->refcom3:= xrefcom3
      infofin->telefono1:= xtelefono1
      infofin->telefono2:= xtelefono2
      infofin->telefono3:= xtelefono3
      infofin->propinq:= xpropinq
      infofin->alquiler := xalquiler
      infofin->errorinfo := xErrorInfo
      infofin->cheqdev:= xCheqDev
      infofin->(dbunlock())
      infofin->(dbcommit())
      lc:= mlcount(xdetalle,100)
      rrr:= 0
      for iii:= 1 to lc
         if !empty(memoline(xdetalle,100,iii))
	    rrr++
            if obsif->(dbseek(str(infofin->id)+str(rrr,5),.f.))
               obsif->(nrlock())
   	       obsif->obs:= memoline(xdetalle,100,iii)
	    else
               obsif->(ndbappend())
	       obsif->idinfofin:= infofin->id
	       obsif->renglon:= rrr
	       obsif->obs:= memoline(xdetalle,100,iii)
	    endif
	 endif
      endfor
      obsif->(dbskip())
      while obsif->(!eof() .and. idinfofin==infofin->id)
         obsif->(nrlock())
	 obsif->(dbdelete())
         obsif->(dbskip())
      enddo
      dbunlockall()
      dbcommitall()
      mae_cli->(nrlock())
      mae_cli->domicilio:= xdireccion
      mae_cli->cuit:= xcuit
      xobsss:= ""
      if xCheqDev=="S"
         xobsss:= "CHEQ DEV NOSIS-"
      endif
      if xErrorInfo=="S"
         xobsss+= "ERROR INFORME"
      endif
      mae_cli->obsche:= alltrim(alltrim(mae_cli->obsche)+" "+xobsss)
      mae_cli->(dbunlock())
      mae_cli->(dbcommit())
   endif
getlist:= gl
restore screen from scr
Return

Procedure ImpriForm(x)
local scr:= savescreen()
local gl:= getlist
xdireccion:= mae_cli->domicilio
xcuit:= mae_cli->cuit
nRecu(1,1,5,77)
@ 2,2 Say "CLIENTE: "+str(mae_cli->codigo)+" "+mae_cli->nombre 
@ 3,2 Say "DOMICILIO:" get xdireccion Picture "@!" valid !empty(xdireccion)
@ 4,2 Say "CUIT/CUIL:" get xcuit Picture "99-99999999-9" valid !empty(xcuit)
read
restore screen from scr
if lastkey()==27
   return
endif
mae_cli->(nrlock())
mae_cli->domicilio:= xdireccion
mae_cli->cuit:= xcuit
mae_cli->(dbunlock())
mae_cli->(dbcommit())
ninfo:= ActRecurso(3)
startprint(,1)
pf:= .t.
if right(strtran(alltrim(mae_cli->nombre),".",""),3)==" SA"
   pf:= .f. 
endif
if right(strtran(alltrim(mae_cli->nombre),".",""),4)==" SRL"
   pf:= .f. 
endif
?
?
? nExpande(empresa)
? nNegrita("Prestamos personales")
? "---------------------------------------------------------------------------"
? nComprime(direccion),"              ",nNegrita(dtoc(mydate())+"   N:"+strzero(nInfo,8))
?
?
?
if pf
   ? "      ",nExpande("INFORMACION FINANCIERA DE PERSONA FISICA")
   ?
   ? "       Nombre:",nNegrita(PadR(alltrim(mae_cli->nombre),50,"_")+" ("+alltrim(str(mae_cli->codigo,10))+")")
   ?
else
   ? "      ",nExpande("INFORMACION FINANCIERA DE PERSONA JURIDICA")
   ?
   ? "       Empresa:",nNegrita(PadR(alltrim(mae_cli->nombre),50,"_")+" ("+alltrim(str(mae_cli->codigo,10))+")")
   ?
endif
if cotaux->cliente<>0 .and. cotaux->cliente<>cotaux->cli2
   rrr:= mae_cli->(recno())
   mae_cli->(cmpreturn(cotaux->cliente,,1,.f.))
   ? "       Relacionado con:",mae_cli->nombre,mae_cli->codigo
   ? 
   mae_cli->(dbgoto(rrr))
endif
? "       Direccion:",nNegrita(PadR(alltrim(mae_cli->domicilio),59,"_"))
?
? "       CUIT/CUIL:",nNegrita(PadR(alltrim(mae_cli->cuit),30,"_"))
?
? "       Inicio de Actividad ______/______/_________"
?
? "       Producto/Mercaderia/Producto comercializa o fabrica: _________________"
?
? "       ______________________________________________________________________"
?
? "       ______________________________________________________________________"
?
if !pf
   ? "       Representante legal: ________________________________ DNI ____________"
   ?
endif
? "       Facturacion mensual aproximada: $_____________   Empleados: __________"
?
? "       Detalle de bienes afectados a la comercializacion y/o produccion:_____"
?
? "       ______________________________________________________________________"
?
? "       ______________________________________________________________________"
?
? "       Bancos con los que opera:_____________________________________________"
?
? "       Referencias comerciales:______________________________________________"
?
? "       Propietario [  ]  Inquilino [  ]   Monto del Alquiler: $______________"
?
? "       Telefono(s):__________________________________________________________"
?
? "       Observaciones:________________________________________________________"
?
? "       ______________________________________________________________________"
?
? "       ______________________________________________________________________"
?
? "       ______________________________________________________________________"
?
? "       ______________________________________________________________________"
eject
endprint()
infofin->(ndbappend())
infofin->id:= ninfo
infofin->cliente:= mae_cli->codigo
infofin->cli1:= cotaux->cliente
infofin->nombre:= mae_cli->nombre
infofin->fecha:= mydate()
infofin->hora:= time()
infofin->(dbunlock())
infofin->(dbcommit())
Return 

Function chtStatus(fegr,sAbog,fingabo)
Local rta:= 0
local aEGJ:= {}
local io:= ctagjch->(indexord())
local rn:= ctagjch->(recno())
local i
local sAbo
/*  1 -> en cartera
    2 -> en transito
    3 -> egresado
    4 -> devuelto
    5 -> recuperado
    6 -> en abogado
    7 -> recuperado en abogado
*/
fingabo:= ctod("")
   if empty(cheq_ter->egreso_che)
      /* solo puede estar en cartera */
      if cheq_Ter->dev_che
         rta:= 4
      else
         rta:= 1
      endif
      fegr:= ctod('')
   else
      if !cheq_Ter->dev_che
         //opciones validas 2 o 3
         //busco la orden de pago y me fijo si esta confirmada
         if opago->(dbSeek(cheq_Ter->nro_op,.f.))
            if empty(opago->fecegr)
               rta:= 2
            else
               rta:= 3
   	       fegr:= opago->fecegr
            endif
         else
            rta:= 3
      	    fegr:= cheq_ter->egreso_che
         endif
      else
         if cheq_ter->nrodeop==1
            rta:= 5
   	    if empty(cheq_ter->dev_fecout)
  	       fegr:= cheq_ter->egreso_che
	    else
  	       fegr:= cheq_ter->dev_fecout
	    endif
         else
            //opciones validas 4 o 5
            if empty(cheq_ter->dev_nroop)
               rta:= 4
            else
               rta:= 5
     	       if empty(cheq_ter->dev_fecout)
  	          fegr:= cheq_ter->egreso_che
	       else
  	          fegr:= cheq_ter->dev_fecout
	       endif
            endif
         endif
      endif
   endif
   sAbog:= ""
   ctagjch->(dbsetorder(2))
   ctagjch->(dbseek("CHD"+cheq_ter->nrocheque+"     ",.f.))
   fingabo:= ctagjch->fecha
   while ctagjch->(!eof() .and. comprob==cheq_ter->nrocheque+"     ")
      if ascan(aEGJ,ctagjch->entgj_id)==0
         aAdd(aEGJ,ctagjch->entgj_id)
      endif
      ctagjch->(dbskip())
   enddo
   ctagjch->(dbsetorder(io))
   ctagjch->(dbgoto(rn))
   if len(aEGJ)>0
      //cheque en abogado
      if rta==5
         rta:= 7 //lo paso de recuperado a recuperado en abogado
      else
         fegr:= ctod("")
         rta:= 6
      endif
      for i:= 1 to len(aEGJ)
          entgj->(dbsetorder(1))
          entgj->(dbseek(aEGJ[i],.f.))
          sabo:= left(alltrim(abogado->(cmpreturn(entgj->abogado,{|| nombre},1,.f.))),4)
          if !sAbo$sAbog
             sAbog+= "-"+sabo
          endif
      endfor
      sAbog:= substr(sAbog,2)
   endif
Return RTA

Function essupervisor()
if !essupervisor
   if getclave("FSA2006")
      essupervisor:= .t.
   endif
endif
return essupervisor

Procedure OPA3()
//emision de ordenes de pago de operaciones A3
local scr:= saveScreen()
local cFact:= space(15)
local nEfec:= 0
local nChProp:= 0
local nChTerc:= 0
local opTotal:= 0
local aChProp:= {}
local aChTerc:= {}
local i
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
cCH:= space(10)
nGasto:= 0
while .t.
   cFact:= space(15)
   nEfec:= 0
   nChProp:= 0
   nChTerc:= 0
   opTotal:= 0
   aChProp:= {}
   aChTerc:= {}
   cCH:= space(10)
   nGasto:= 0
   nRecu(5,5,20,70)
   @ 6,6 Say "Nº Interno de Factura:" get cFact Picture "@!" valid {|| xx:= (!Empty(cFact) .and. cambioch->(cmpreturn(cFact,,1,.f.))) .and. empty(cambioch->nroop) .and. !cambioch->anulada, opTotal:= if(cambioch->mutuo,-cambioch->(capital+total),cambioch->(capital-total)),xx}
   @ 7,6 Say "Chq.Prop:" get nCHProp Picture "9999999.99"  when {|| nChProp:= opTotal-(nEfec+nChTerc),.t.} valid nChProp>=0  
   @ 7,30 Say "Nº Ch:" get cCh Picture "@!" when nchprop>0 valid chProp(nCHProp,@aChProp,@cCh)
   @ 8,6 Say "Chq.Ter.:" get nCHTerc Picture "9999999.99" valid lastkey()==K_UP .or. chTerc(@nCHTerc,opTotal-(nEfec+nChProp),@aChTerc) when {|| nChTerc:= opTotal-(nEfec+nChProp),.t.}
   @ 9,6 Say "Gas.Varios:" get nGasto Picture "9999999.99" valid nGasto>=0
   @10,6 Say "Efectivo:" get nEfec   Picture "9999999.99" when {|| nEfec:= opTotal-(nChTerc+nChProp+nGasto),.t.}
   read
   if lastkey()==27
      exit
   endif
   if abs((nchprop+nEfec+nchTerc+nGasto)-optotal)>0.001
      Error("En montos","verifique")
      Loop
   endif
   if nEfec<>0
      aFP:= FormaPago(abs(nEfec),0,.t.,.t.,.f.,0,.t.)
      if empty(aFP)
         Loop
      endif
      if nEfec<0
         aFP[1] := -aFP[1]
         aFP[1] := -aFP[2]
         aFP[1] := -aFP[3]
         aFP[1] := -aFP[4]
         aFP[1] := -aFP[5]
         aFP[1] := -aFP[6]
         aFP[1] := -aFP[8]
         aFP[1] := -aFP[13]
         aFP[1] := -aFP[14]
         aFP[1] := -aFP[15]
      endif
   else
      aFP:= {}
   endif
   if confirm("Confirma operacion:",{"Si","No"})==1
      //grabo e imprimo la op de una operacion a3
      cambioch->(nrlock())
      xid:= ActRecurso(4)
      cambioch->nroop:= xid
      cambioch->fechaop:= myDate()
      opago->(ndbAppend())
      opago->supervisor:= n_userid()
      opago->codint:= 1 //orden de pago por operaciones a3
      opago->id:= xid
      opago->compr:= cFact
      opago->firma:= cambioch->nombre
      opago->fecha:= myDate()
      if nEfec<>0
         opago->efectivo:= nEfec
         opago->pesos := aFP[3]
         opago->dolar := aFP[4]
         opago->bonos := aFP[5]
         opago->lecop := aFP[14]
         //opago->numtira:= prntira(aFP,AllTrim(str(opago->id)),opago->fecha,"OP:")
      endif
      opago->recgas:= nGasto
      opago->chprop:= nchprop
      opago->chterc:= nChTerc
      if nchprop>0
         if !empty(cCh)
            aChProp:= {}
            aAdd(aChProp,{cCh,"810       ",nchprop,myDate()})
         endif
         //grabo cheques propios
         for i:= 1 to len(aChProp)
            mae_bank->(ndbAppend())
            mae_bank->NROCTABAN       := aChProp[i,2]
            mae_bank->NROCHEQUE       := aChProp[i,1]
            mae_bank->VTOCHEQUE       := aChProp[i,4]
            mae_bank->FECEMISION      := myDate()
            mae_bank->IMPORTECHE      := aChProp[i,3]
            mae_bank->NROOP           := xid
            mae_bank->FIRMA           := cambioch->nombre
            ctaban->(ndbAppend())
            ctaban->nroop   := xid
            ctaban->detalle := cambioch->nombre
            ctaban->ctabanc := aChProp[i,2]
            ctaban->fecemis := myDate()
            ctaban->fecacre := aChProp[i,4]
            ctaban->codmov  := "CHQ"
            ctaban->compid  := aChProp[i,1]
            ctaban->haber   := aChProp[i,3]
            xnota:= "CH:"+mae_bank->nrocheque+" O.P."+alltrim(str(xid))+"/"+alltrim(mae_bank->firma)
            nInterno:= asiBco(xnota,mae_bank->NROCTABAN,mae_bank->FECEMISION,mae_bank->IMPORTECHE,xid,mae_bank->VTOCHEQUE)
            CtaBan->NroInt := nInterno
         endFor
      endif
      if nchterc>0
         //grabo salida cheques terc
         for i:= 1 to len(aChTerc)
            cheq_Ter->(dbGoto(aChTerc[i,3]))
            xpagoacta:= .f.
            xPAC:= 0
            if aChTerc[i,8]<>0
               ximpo:= aChTerc[i,8]
               xpagoacta:= Round(aChTerc[i,8],2)<Round(aChTerc[i,2],2)
               xPAC:= aChTerc[i,8]
            else
               xImpo:= aChTerc[i,2]
               if cheq_Ter->pagoacta<>0
                  xpac:= xImpo
               endif
            endif
            cheq_ter->(nrlock())
            if xPAC <> 0
               //registrar el pago a cuenta
               chtpac->(ndbAppend())
               chtpac->nrocheque := cheq_ter->nrocheque
               chtpac->nroop     := xid
               chtpac->fecha     := myDate()
               chtpac->importe   := xPAC
               chtpac->pagosant  := cheq_ter->pagoacta
               cheq_ter->pagoacta:= cheq_ter->pagoacta + xPAC
            endif
            cheq_Ter->(dbGoto(aChTerc[i,3]))
            cheq_ter->(nrlock())
            if cheq_ter->dev_che
               if !xpagoacta
                  cheq_ter->dev_fecout:= myDate()
                  cheq_Ter->dev_nroop:= xid
               endif
            else
               if !xpagoacta
                  cheq_ter->depos_cta:= "400"
                  cheq_Ter->egreso_che:= myDate()
                  cheq_ter->nro_op:= xid
               endif
            endif
         endfor
      endif
      dbunlockall()
      dbcommitall()
      StartPrn(.f.,1)
      ? nExpande(empresa)
      ? nNegrita("                                  O.Pago Nº "+alltrim(str(xid,10)))
      ? nNegrita("                                      Fecha "+dtoc(myDate()))
      ?
      ? "Paguese a:",cambioch->nombre
      ?
      ? "En concepto de pago de Factura:",cFact
      ?
      ? "Forma de Pago:   Efectivo:",str(nEfec,12,2)
      if !empty(opago->pesos)
         ? "                         -> En Pesos:",str(opago->pesos,10,2)
      endif
      if !empty(opago->dolar)
         ? "                         -> En Dolar:",str(opago->dolar,10,2)
      endif
      if !empty(opago->bonos)
         ? "                         -> En LECOR:",str(opago->bonos,10,2)
      endif
      if !empty(opago->lecop)
         ? "                         -> En LECOP:",str(opago->lecop,10,2)
      endif
      ? "                   Gastos:",Str(nGasto,12,2)
      ? "          Cheques Propios:",str(nchprop,12,2)
      ? "      Cheques de Terceros:",str(nchterc,12,2)
      ? "                    Total:",str(nEfec+nchprop+nchterc+nGasto,12,2)
      ?
      if nchterc<>0
         ? "Detalle de Cheques de Terceros:"
         for i:= 1 to len(aChTerc)
            cheq_Ter->(dbGoto(aChTerc[i,3]))
            xPagoaCta:= .f.
            if aChTerc[i,8]<>0
               ximpo:= aChTerc[i,8]
            else
               xImpo:= aChTerc[i,2]
            endif
            xpac:= 0
            if cheq_Ter->pagoacta<>0
               xpac:= xImpo
            endif
            ? "Ch:",cheq_ter->nrocheque,cheq_Ter->codbanco,cheq_Ter->vtocheque,str(cheq_Ter->importe_ch,10,2),cheq_ter->depos_cta,ncomprime(getbanco(cheq_ter->codbanco)),ncomprime(cheq_ter->nrofactura)
            if cheq_ter->dev_che
               ?? " (Cheque Devuelto)"
            endif
            if xPAC<>0
               ? "                     Pago a cuenta"
               ? "    Importe Cheque:",Str(cheq_Ter->importe_ch,10,2)
               ? "  Pagos anteriores:",Str(cheq_Ter->PagoACta-xPAC,10,2)
               ? "     Pago a Cuenta:",Str(xPAC,10,2)
               ? "             Saldo:",Str(cheq_Ter->(importe_ch-PagoACta),10,2)
            endif
         endfor
      endif
      if nchprop<>0
         ? "Detalle de Cheques Propios:"
         for i:= 1 to len(aChProp)
            ? "Ch:",aCHProp[i,1],aChProp[i,2],aChProp[i,4],aChProp[i,3]
         endfor
      endif
      ?
      ? "     Tira Nº",Str(opago->numtira,10)
      ?
      ?
      ?
      ? "      ---------------------        ------------------------------"
      ? "         Autorizado Por                   Recibi Conforme"
      ? "       ",n_whoami()
      ?
      ?
      ? "      ---------------------        ------------------------------"
      ? "           Rendido Por                 Firma y Sello del Cajero"
      eject
      EndPrn(1,.f.)
   endif
enddo
restore Screen From Scr
Return

Function cambiofg()
local scr := saveScreen()
local rta:= .f.
local xdif:= 0
if chqtmp->registro<>0
   cheq_ter->(dbgoto(chqtmp->registro))
   if cheq_ter->fondogar <> chqtmp->fondogar 
      if cheq_ter->(importe_ch-fondogar)+chqtmp->fondogar>0 .and. chqtmp->fondogar>0
         if confirm("Cambiar el fondo de garantia y el Valor del Documento?",{"No","Si"})==2
            xdif:= cheq_Ter->fondogar - chqtmp->fondogar
	    ximpoant:= cheq_ter->importe_ch
	    xfgant:= cheq_ter->fondogar
            cheq_ter->(nrlock())
            cheq_ter->importe_ch := cheq_ter->(importe_ch-fondogar)+chqtmp->fondogar
            cheq_ter->fondogar:= chqtmp->fondogar
            chqtmp->importe:= cheq_ter->importe_ch
            cheq_ter->(dbunlock())
            cheq_ter->(dbcommit())
            //ajustar asiento
            xInterno:= ActRecurso(5)
            xnota:= "CAMBIO FONDO GARANTIA. CH:"+nrocheque
            if xdif>0
               xActuCaja(29 ,mydate(),xdif,0,xnota,0,0,.F.,,,xInterno)
               xActuCaja(70 ,mydate(),0,xdif ,xnota,0,0,.F.,,,xInterno)
            else
               xActuCaja(70 ,mydate(),abs(xdif),0,xnota,0,0,.F.,,,xInterno)
               xActuCaja(29 ,mydate(),0,abs(xdif),xnota,0,0,.F.,,,xInterno)
            endif
	    //auditoria
            cambios := "IMPORTE Y FG. (FG ANT:"+alltrim(str(xfgant,10,2))+")"
            audich->(ndbappend())
            audich->estacion:= lnetname()
            audich->usuario:= n_userid()
            audich->fecha:= date()
            audich->hora:= time()
            audich->nrocheque:= cheq_ter->nrocheque
            audich->importe:= ximpoant
            audich->cambios:= cambios
            audich->(dbunlock())
            audich->(dbcommit())
            rta:= .t.
         else
            rta:= .f.
         endif
      else
         rta:= .f.
      endif
   else
      rta:= .t.
   endif
endif
restore Screen From scr
Return rta

Function chTerc(nCHTerc,st,aChTerc,xmodo)
Local rta:= .t.
Local GetList:= {}
Local scr:= SaveScreen()
Local aStru:= {}
Local auxdbf
Local aDatos:= {}
local cerrarfcli:= .f.
local chrn:= cheq_ter->(recno())
local chor:= cheq_ter->(indexord())

ifnil(@xmodo,0)

if xmodo==0
   if st<=0 .or. nChTerc==0
      aChTerc:= {}
      nChTerc:= 0
      return .t.
   endif
endif

if select("FCLI")==0
   FACIL:= "/datos/sistema/facil/"
   nUSE(FACIL+"mae_cli",{FACIL+"Mae_Cli1",FACIL+"Mae_Cli2"},.T.,.T.,,"FCLI")
   cerrarfcli:= .t.
endif

if xmodo==2
   aAdd(aStru, {"anula","L",1,0})
endif
aAdd(aStru, {"nrocheque","C",10,0})
aAdd(aStru, {"registro" ,"N", 7,0})
aAdd(aStru, {"importe"  ,"N",10,2})
aAdd(aStru, {"pagoacta" ,"N",10,2})
aAdd(aStru, {"cuenta"   ,"C",10,0})
aAdd(aStru, {"obs1"     ,"C",50,0})
aAdd(aStru, {"obs2"     ,"C",50,0})
aAdd(aStru, {"fondogar" ,"N",10,2})

auxdbf:= getnomdbfaux("chq",".dbf")
dbCreate(auxdbf,aStru)
nuse(auxdbf,,.f.,.t.,,"CHQTMP")
For i:= 1 to len(aChTerc)
   chqtmp->(ndbappend())
   chqtmp->nrocheque:= aChTerc[i,1]
   chqtmp->importe:= aChTerc[i,2]
   chqtmp->pagoacta:= aChTerc[i,8]
   chqtmp->registro:= aChTerc[i,3]
   chqtmp->obs1    := aChTerc[i,4]
   chqtmp->obs2    := aChTerc[i,5]
   if xmodo==1 .or. xmodo==2
      chqtmp->cuenta    := aChTerc[i,6]
   endif
   if xmodo==2
      chqtmp->anula    := aChTerc[i,7]
   endif
   if xmodo==3
      chqtmp->fondogar := aChTerc[i,9]
   endif
EndFor
if xmodo<>2
   For i:= 1 to 35
      chqtmp->(ndbappend())
   endfor
endif
chqtmp->(dbGoTop())

//            titulo                      campo

if xmodo==2
   aAdd(aDatos,{"ANULA"               ,"M","ANULA"            ,"!"         ,".T.","SN"            ,Nil   })
   aAdd(aDatos,{"NROCHEQUE"           ,"V","NROCHEQUE"        ,"@!"        ,".T.",".T."           ,Nil   })
else
   if xmodo==3
      aAdd(aDatos,{"NROCHEQUE"           ,"M","NROCHEQUE"        ,"@!"        ,".T.","valifgchter()"           ,Nil   })
   else
      aAdd(aDatos,{"NROCHEQUE"           ,"M","NROCHEQUE"        ,"@!"        ,".T.","valichter()"           ,Nil   })
   endif
endif
if xmodo==1
   aAdd(aDatos,{"CUENTA"              ,"M","CUENTA"           ,"@!"        ,".T.","ayuBancos2(CUENTA)"                   ,Nil   })
endif
if xmodo==2
   aAdd(aDatos,{"CUENTA"              ,"V","CUENTA"           ,"@!"        ,".T.",".T."                   ,Nil   })
endif
aAdd(aDatos,{"IMPORTE"             ,"V","IMPORTE"          ,"9999999.99",".T.",".T."                   ,Nil   })
if xmodo==3
   aAdd(aDatos,{"PAGO CTA."           ,"V","PAGOACTA"         ,"9999999.99",".T.",".T.",Nil   })
   aAdd(aDatos,{"FONDO GAR"           ,"V","FONDOGAR"         ,"9999999.99",".T.",".T.",Nil   })
else
   aAdd(aDatos,{"PAGO CTA."           ,"M","PAGOACTA"         ,"9999999.99",".T.","valipac()",Nil   }) //aca modifica
   aAdd(aDatos,{"FONDO GAR"           ,"M","FONDOGAR"         ,"9999999.99",".T.","cambiofg()",Nil   })
endif
aAdd(aDatos,{"OBS."                ,"V","PadR(Alltrim(OBS1)+'/'+AllTrim(OBS2),50)"             ,"@!"        ,".T.",".T."                   ,Nil   })

chqtmp->(abmTabla(5,,,,aDatos,0,{|| .f.}, ,{|| .f.} , , {|| verobs()}))
nCHTerc:= 0
aChTerc:= {}
chqtmp->(dbGoTop())
while chqtmp->(!Eof())
   if chqtmp->registro<>0
      if chqtmp->pagoacta<>0
         if abs(chqtmp->importe-chqtmp->pagoacta)<= 0.01
	    chqtmp->pagoacta:= 0
	 endif
      endif
      do case
      case xmodo==3
         aAdd(aChTerc,{chqtmp->nrocheque,chqtmp->importe,chqtmp->registro,chqtmp->obs1,chqtmp->obs2,,,chqtmp->pagoacta,chqtmp->fondogar})
         nCHTerc+= chqtmp->fondogar
      case xmodo==2
            aAdd(aChTerc,{chqtmp->nrocheque,chqtmp->importe,chqtmp->registro,chqtmp->obs1,chqtmp->obs2,chqtmp->cuenta,chqtmp->anula,chqtmp->pagoacta})
            if !chqtmp->anula
               if chqtmp->pagoacta<>0
                  nCHTerc+= chqtmp->pagoacta
               else
                  nCHTerc+= chqtmp->importe
               endif
            endif
      case xmodo==1
            if !empty(chqtmp->cuenta)
               aAdd(aChTerc,{chqtmp->nrocheque,chqtmp->importe,chqtmp->registro,chqtmp->obs1,chqtmp->obs2,chqtmp->cuenta,,chqtmp->pagoacta})
               if chqtmp->pagoacta<>0
                  nCHTerc+= chqtmp->pagoacta
               else
                  nCHTerc+= chqtmp->importe
               endif
            endif
      case xmodo==0
         aAdd(aChTerc,{chqtmp->nrocheque,chqtmp->importe,chqtmp->registro,chqtmp->obs1,chqtmp->obs2,,,chqtmp->pagoacta})
         if chqtmp->pagoacta<>0
            nCHTerc+= chqtmp->pagoacta
         else
            nCHTerc+= chqtmp->importe
         endif
      endcase
   endif
   chqtmp->(DbSkip())
enddo
CHQTMP->(Nuse())
ferase(auxdbf)
if cerrarfcli
   fcli->(nuse())
endif
cheq_ter->(dbgoto(chrn))
cheq_ter->(dbsetorder(chor))
restore Screen From Scr
Return .t. //nChTerc<=st

Function valipac()
local rta
if chtStatus()==6 //en abogado
   rta:= PAGOACTA>=0
else
   rta:= PAGOACTA<=IMPORTE
endif
return rta

Procedure verobs()
local r:= row()
local c:= col()
@ 1,1 Say obs1
@ 2,1 Say obs2
setpos(r,c)
return

Procedure ModiVto()
Local scr:= saveScreen()
Local nCH:= Space(10)
Local dVto:= ctod('')
Local nImpo:= 0
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
While .t.
   nRecu(5,5,11,70,"CAMBIO DE VENCIMIENTO DE CH.TERC.")
   xCI:= "N"
   xCV:= "N"
   @ 8,6 Say "Nº de Cheque:" Get nCh Picture "@!" valid {|| rta:= cheq_ter->(cmpreturn(nCh,,2,.f.)), nImpo:= cheq_ter->importe_ch, say(str(nImpo,10,2),9,20), dVto := cheq_ter->vtocheque, say(dtoc(dvto),10,20),rta}
   @ 9,31 Get xCI Picture "!" valid xCI$"SN"
   @ 9,6 Say "     Importe:" Get nImpo When {|| nImpo:= cheq_ter->importe_ch,xCI=="S"} Picture "9999999.99"
   @10,29 Get xCV Picture "!" valid xCV$"SN"
   @10,6 Say " Vencimiento:" Get dVto  When {|| dVto := cheq_ter->vtocheque,xCV=="S"} Valid !Empty(dVto)
   Read
   if lastkey()==27
      exit
   endif
   if (dVto<>cheq_ter->vtocheque .or. nImpo<>cheq_ter->importe_ch) .and. confirm("Confirma cambios:",{"Si","No"})==1
      xvto:= ctod("")
      xvtonue:= ctod("")
      cheq_ter->(nrlock())
      fcambios:= ""
      if (dVto<>cheq_ter->vtocheque)
         fcambios += "VTO "+dtoc(cheq_ter->vtocheque)+" x "+dtoc(dvto)
	 xvto:= cheq_ter->vtocheque
	 xvtonue:= dvto
      endif
      if (nImpo<>cheq_ter->importe_ch) 
         fcambios += " IMPORTE "+str(cheq_ter->importe_ch,10,2)+" x "+str(nImpo,10,2)
      endif
      fcambios:= alltrim(fcambios)
      audich->(ndbappend())
      audich->estacion:= lnetname()
      audich->usuario:= n_userid()
      audich->fecha:= myDate()
      audich->hora:= time()
      audich->nrocheque:= cheq_ter->nrocheque
      audich->importe:= cheq_ter->importe_ch
      audich->cambios:= fcambios
      audich->vto:= xvto
      audich->vtonue:= xvtonue
      audich->(dbunlock())
      audich->(dbcommit())
      cheq_Ter->importe_ch:= nImpo
      cheq_Ter->vtocheque:= dVto
      cheq_Ter->(dbunlock())
      cheq_Ter->(dbcommit())
      Error("Cambio Realizado")
   endif
Enddo
restore Screen From Scr
Return

Function chProp(nCHProp,aChProp,cCh,cCta)
Local rta:= .t.
Local GetList:= {}
Local scr:= SaveScreen()
Local aStru:= {}
Local auxdbf
Local aDatos:= {}
Local nTotal:= 0

if nChProp<=0
   aChProp:= {}
   nChProp:= 0
   return .t.
endif

if cCH<>nil
  if !empty(cch)
   if mae_bank->(cmpreturn(cch,,2,.f.))
      Error("Cheque ya registrado")
      aChProp:= {}
      nChProp:= 0
      return .f.
   else
      xop:= confirm("Cuenta Bancaria",{"Elija una","810-Bisel","840-Roela"})
      if xop<2
         aChProp:= {}
         nChProp:= 0
         return .f.
      endif
      if cCta==nil
         aChProp:= {}
         aAdd(aChProp,{cch,if(xop==2,"810       ","840       "),nChProp,mydate()})
         cch:= space(10)
         return .t.
      else
         aChProp:= {}
         if xop==2
	    cCta:= "810       "
	 else
	    cCta:= "840       "
	 endif
	 return .t.
      endif
   endif
  endif
endif

aAdd(aStru, {"ctabanc"  ,"C",10,0})
aAdd(aStru, {"nrocheque","C",10,0})
aAdd(aStru, {"importe"  ,"N",10,2})
aAdd(aStru, {"vencim"   ,"D", 8,0})

auxdbf:= getnomdbfaux("chq",".dbf")
dbCreate(auxdbf,aStru)
nuse(auxdbf,,.f.,.t.,,"CHQTMP")
For i:= 1 to len(aChProp)
   chqtmp->(ndbappend())
   chqtmp->nrocheque:= aChProp[i,1]
   chqtmp->ctabanc  := aChProp[i,2]
   chqtmp->importe  := aChProp[i,3]
   chqtmp->vencim   := aChProp[i,4]
EndFor
For i:= 1 to 20
   chqtmp->(ndbappend())
endfor
chqtmp->(dbGoTop())

//            titulo                      campo
aAdd(aDatos,{"CTA.BANC."           ,"M","CTABANC"        ,"@!"        ,".T.","ayuBancos2(CTABANC)",Nil   })
aAdd(aDatos,{"NROCHEQUE"           ,"M","NROCHEQUE"      ,"@!"        ,".T.","valichProp()"       ,Nil   })
aAdd(aDatos,{"IMPORTE"             ,"M","IMPORTE"        ,"9999999.99",".T.",".T."                ,Nil   })
aAdd(aDatos,{"VENCIMIENTO"         ,"M","VENCIM"         ,""          ,".T.",".T."                ,Nil   })

chqtmp->(abmTabla(,,,,aDatos,0,,))
nTotal:= 0
aChProp:= {}
chqtmp->(dbGoTop())
while chqtmp->(!Eof())
   if !empty(chqtmp->ctabanc) .and. !Empty(chqtmp->nrocheque) .and. !Empty(chqtmp->importe) .and. !Empty(chqtmp->vencim)
      aAdd(aChProp,{chqtmp->nrocheque,chqtmp->ctabanc,chqtmp->importe,chqtmp->vencim})
      nTotal+= chqtmp->importe
   endif
   chqtmp->(DbSkip())
enddo
CHQTMP->(Nuse())
ferase(auxdbf)
restore Screen From Scr
Return Round(nChProp,2)==Round(nTotal,2)

Function valichProp()
local rta
//se valida que no exista en el maestro de cheques
mae_bank->(dbSetOrder(2))
if mae_bank->(dbSeek(chqtmp->nrocheque,.f.))
   rta:= .f.
else
   rta:= .t.
endif
return rta

Function FormaPago(tPesos,tDolar,exj,cancela,noabort,xabog,espago,tBonos,smora,porctope,lCER,porcdolar,eshipo)
Local aRta:= {},scr:= saveScreen()
Local getlist:= {}
Local mDolar:= tDolar
Local mBonos:= 0
Local mLecop:= 0
Local mPesos:= 0
Local dDolar:= tDolar
Local dPesos:= tPesos
Local iBonos:= 0
Local iLecop:= 0
Local iDolar:= 0
Local iPesos:= 0
Local vDxP:= 0
Local vBxP:= 0
Local vLxP:= 0
Local dxp:= 0
local bxp:= 0
local lxp:= 0
local DXB:= 0
local DXL:= 0
local auxi:= 0
local xop:= 0
local ok7
ifnil(@lcer,.f.)
ifnil(@porctope,0.50)
ifnil(@porcdolar,1)
ifnil(@smora,.f.)
ifnil(@espago,.f.)
ifnil(@tBonos,0)
ifnil(@eshipo,.f.)
smora:= .f.
if !(Str(xAbog,1)$"0456" .or. rangos(xAbog,20,40) .or. xabog==99)
    //           1              2         3            4 5 6 7 8 9 0 1 2 3 4 5
   aRta:= {tPesos+tDolar+tBonos,0,tPesos+tDolar+tBonos,0,0,0,0,0,0,0,0,0,0,0,0}
   Return aRta
endif
While .t.
   auxi:= 0
   dxp:= 0
   mDolar:= tDolar
   mBonos:= 0
   mLecop:= 0
   mPesos:= 0
   dBonos:= tBonos
   dDolar:= tDolar
   dPesos:= tPesos
   iBonos:= 0
   iLecop:= 0
   iDolar:= 0
   iPesos:= 0
   mPesos:= 0
   vDxP:= 0
   vBxP:= 0
   vLxP:= 0
   cdxp:= 0
   xxdxp:= 0
   xxbxp:= 0
   xxlxp:= 0
   dxp:= 0
   bxp:= 0
   lxp:= 0
   DXB:= 0
   DXL:= 0
   cotVDXP:= 0
   cotCDXP:= 0
   cotVBXP:= 0
   cotCBXP:= 0
   cotVLXP:= 0
   cotCLXP:= 0
   cotVDXB:= 0
   cotCDXB:= 0
   cotVDXL:= 0
   cotCDXL:= 0
   if xabog==99 .or. smora
      cotVDXP:= 1
      cotCDXP:= 1
      cotVBXP:= 1
      cotCBXP:= 1
      cotVLXP:= 1
      cotCLXP:= 1
      cotVDXB:= 1
      cotCDXB:= 1
      cotVDXL:= 1
      cotCDXL:= 1
   endif
   if espago
      cotCDXP:= 1
      cotCBXP:= 1
      cotCLXP:= 1
      cotVDXP:= 1
      cotCDXP:= 1
      cotVBXP:= 1
      cotCBXP:= 1
      cotVLXP:= 1
      cotCLXP:= 1
      cotVDXB:= 1
      cotCDXB:= 1
      cotVDXL:= 1
      cotCDXL:= 1
   endif
   if !smora
      if lCER
         cotVDXP:= cambio->AV_DXP_CER
         cotVDXB:= cambio->AV_DXB_CER
         cotVDXL:= cambio->AV_DXL_CER
      endif
   endif
   if espago
      lCer:= .f.
      cotVDXP:= 1
      cotVDXB:= 1
      cotVDXL:= 1
      porctope:= 1
   endif
   if porctope==1
      cotCDXP:= 1
      cotCBXP:= 1
      cotCLXP:= 1
      cotCDXP:= 1
      cotVBXP:= 1
      cotCBXP:= 1
      cotVLXP:= 1
      cotCLXP:= 1
      //cotVDXB:= 1
      cotCDXB:= 1
      //cotVDXL:= 1
      cotCDXL:= 1
      //cotVDXP:= 1
   endif
   if eshipo
      cotvdxp:= coti->vd //antes cd 2/6/9
   endif
   nRecu(5,5,18,60)
   topeLecop:= 0
   topeBono:= 0
   topeBono:= tBonos+tPesos+cambio(tDolar,"DXP","+","V",exj,0)
   @ 6,30 Say "Total en Pesos: "+Str(topeBono,10,2)
   @ 8,30 Say "Total en Dolar: "+Str(tDolar+cambio(tPesos,"DXP","-","C",exj,0)+cambio(tBonos,"DXB","-","C",exj,0),10,2)
   //@ 9,30 Say "Total en Bonos: "+Str(tBonos+cambio(tDolar,"DXB","+","V",exj,0,.t.)+cambio(tPesos,"BXP","-","C",exj,0),10,2) //x
   //@10,30 Say "Total en Lecop: "+Str(tBonos+cambio(tDolar,"DXL","+","V",exj,0,.t.)+cambio(tPesos,"LXP","-","C",exj,0),10,2) //x
   if porctope<>1
      if !espago
         if !smora
            if (!exj .or. Str(xAbog,1)$"0456")
               cotVBXP:= cambio->V_BXP50
               cotCBXP:= cambio->C_BXP50
               cotVLXP:= cambio->V_LXP50
               cotCLXP:= cambio->C_LXP50
            else
               cotVBXP:= 0
               cotCBXP:= 0
               cotVLXP:= 0
               cotCLXP:= 0
            endif
         endif
      endif
   endif
   //@ 9,30 Say "Total en Bonos: "+Str(tBonos+cambio(tDolar,"DXB","+","V",exj,0,.t.)+cambio(tPesos,"BXP","-","C",exj,0),10,2) //x
   //@10,30 Say "Total en Lecop: "+Str(tBonos+cambio(tDolar,"DXL","+","V",exj,0,.t.)+cambio(tPesos,"LXP","-","C",exj,0),10,2) //x
   if !espago
      cotVBXP:= 0
      cotCBXP:= 0
      cotVLXP:= 0
      cotCLXP:= 0
   endif
   if !exj .or. Str(xAbog,1)$"0456"
      //LOS BONOS EL TOPE ES 100% PARA BONOS 100% PARA DOLARES 50% PARA PESOS
      if porcdolar==0.5
         cotVDXB:= 1
         cotVDXL:= 1
      endif
      topeBono:= tBonos+cambio(tDolar*porcdolar,"DXB","-","V",exj,0)+cambio(tPesos*porctope,"BXP","-","V",exj,0) //x
      xterm:= val(right(str(topebono,10,2),4))
      do case
      case xterm<1
         topebono:= val(left(str(topebono,10,2),6)+"0.00")
      case xterm<2
         topebono:= val(left(str(topebono,10,2),6)+"0.00")+1
      case xterm<3
         topebono:= val(left(str(topebono,10,2),6)+"0.00")+2
      case xterm<4
         topebono:= val(left(str(topebono,10,2),6)+"0.00")+3
      case xterm<5
         topebono:= val(left(str(topebono,10,2),6)+"0.00")+4
      case xterm<6
         topebono:= val(left(str(topebono,10,2),6)+"0.00")+5
      case xterm<7
         topebono:= val(left(str(topebono,10,2),6)+"0.00")+6
      case xterm<8
         topebono:= val(left(str(topebono,10,2),6)+"0.00")+7
      case xterm<9
         topebono:= val(left(str(topebono,10,2),6)+"0.00")+8
      otherwise
         topebono:= val(left(str(topebono,10,2),6)+"0.00")+9
      endcase
   else
      topeBono:= tBonos+cambio(tDolar,"DXB","-","V",exj,0,.t.)+cambio(tPesos,"BXP","-","V",exj,0) //x
   endif
   if tpesos>0
      //@ 9,30 Say "Total en Bonos: "+Str(tBonos+cambio(tDolar,"DXB","+","V",exj,0,.t.)+cambio(tPesos-topeBono,"BXP","-","C",exj,0)+topeBono,10,2) //x
      //@10,30 Say "Total en Lecop: "+Str(tBonos+cambio(tDolar,"DXL","+","V",exj,0,.t.)+cambio(tPesos-topeBono,"LXP","-","C",exj,0)+topeBono,10,2) //x
   endif
   //@ 7,30 Say " Tope en Bonos: "+Str(topeBono,10,2)
   if !lCER
      @ 6,6 Say "U$S"+Str(tDolar,8,2) Get mDolar Picture "9999999.99" Valid mDolar>=0
   else
      mDolar:= 0
      @ 6,6 Say "U$S"+Str(tDolar,8,2) Get mDolar Picture "9999999.99"
   endif
   @ 7,6 Say " $ "+Str(tPesos,8,2)
   //@ 8,6 Say "BON"+Str(tBonos,8,2) Get mBonos Picture "9999999.99" Valid mBonos==0 When .f.
   //@ 8,6 Say "NAC"+Str(tBonos,8,2) Get mLecop Picture "9999999.99" Valid mLecop>=0
   ok7:= SetKey(K_F7,{|| cambiocot(tPesos,tDolar,tBonos,exj,porctope,lcer,xabog,porcdolar)})
   Read
   SetKey(K_F7,ok7)
   if lastkey()==27
      if noabort
         Loop
      endif
      aRta:= {}
      restore Screen From Scr
      Return
   else
      if !espago .and. tDolar>0 .and. mDolar<tDolar //.and. mBonos==0
         xrecendolar:= .t.  //confirm("Recibo en",{"DOLAR","PESOS"})==1
      else
         xrecendolar:= .t.
      endif
      topelecop:= topebono
      iLecop:= max(min(mLecop,topebono),0)
      topelecop:= ilecop
      topebono:= topebono-topelecop
      iBonos:= max(min(mBonos,topebono),0)
      iDolar:= mDolar
      if dBonos>0
         if dBonos>=iLecop
            dBonos-=iLecop
            iLecop:=0
         else
            iLecop-= dBonos
            dBonos:= 0
         endif
      endif
      if dBonos>0
         if dBonos>=iBonos
            dBonos-=iBonos
            iBonos:=0
         else
            iBonos-= dBonos
            dBonos:= 0
         endif
      endif
      if dDolar>0
         if iLecop>0
            auxi:= cambio(iLecop,"DXL","-","V",exj,@dxl,.t.)
            if dDolar>=auxi
               dDolar-= auxi
               auxi:= 0
            else
               auxi-= dDolar
               dDolar:= 0
            endif
            iLecop:= cambio(auxi,"DXL","+","V",exj,@dxl,.t.)
            dxl:= -dxl
         endif
         if iBonos>0
            auxi:= cambio(iBonos,"DXB","-","V",exj,@dxb,.t.)
            if dDolar>=auxi
               dDolar-= auxi
               auxi:= 0
            else
               auxi-= dDolar
               dDolar:= 0
            endif
            iBonos:= cambio(auxi,"DXB","+","V",exj,@dxb,.t.)
            dxb:= -dxb
         endif
      endif
      if iDolar>0
         if dDolar>=iDolar
            dDolar-=iDolar
            iDolar:=0
         else
            iDolar-= dDolar
            dDolar:= 0
         endif
      endif
      if iDolar>0
         auxi:= cambio(iDolar,"DXB","+","C",exj,@dxb)
         if dBonos>=auxi
            dBonos-= auxi
            auxi:= 0
         else
            auxi-= dBonos
            dBonos:= 0
         endif
         iDolar:= cambio(auxi,"DXB","-","C",exj,@dxb)
         dxb:= -dxb
      endif
      if dDolar>0
         dPesos+= cambio(dDolar,"DXP","+","V",exj,@dxp)
         dDolar:= 0
      endif
      if dBonos>0
         dPesos+= dBonos
         dBonos:= 0
      endif
      if iLecop>0
         auxi:= cambio(iLecop,"LXP","+","V",exj,@lxp) //x
         if dPesos>=auxi
            dPesos-= auxi
            auxi:= 0
         else
            auxi-= dPesos
            dPesos:= 0
         endif
         iLecop:= cambio(auxi,"LXP","-","V",exj,@lxp) //x
      endif
      if iBonos>0
         auxi:= cambio(iBonos,"BXP","+","V",exj,@bxp) //x
         if dPesos>=auxi
            dPesos-= auxi
            auxi:= 0
         else
            auxi-= dPesos
            dPesos:= 0
         endif
         iBonos:= cambio(auxi,"BXP","-","V",exj,@bxp) //x
      endif
      if iDolar>0
         auxi:= cambio(iDolar,"DXP","+","C",exj,@xxdxp) //esto es 1 a 1
         if dPesos>=auxi
            dPesos-= auxi
            auxi:= 0
         else
            auxi-= dPesos
            dPesos:= 0
         endif
         iDolar:= cambio(auxi,"DXP","-","C",exj,@xxdxp) //esto es 1 a 1
      endif
      mPesos:= dPesos
      dPesos:= 0
      if iDolar>0
         vDxP:= cambio(iDolar,"DXP","+","C",exj,@xxdxp) //esto es 1 a 1
         @10,6 Say "Vuelto en Dolares: "+Str(iDolar,10,2)+" en Pesos "+Str(vDxP,10,2)
         mPesos-= vDxP
      endif
      if mLecop>topeLecop
         iLecop+= (mLecop-topelecop)
      endif
      if mBonos>topebono
         iBonos+= (mBonos-topebono)
      endif
      if iLecop>0
         xxlxp:= 0
         vLxP:= cambio(ilecop,"LXP","+","C",exj,@xxlxp) //esto es 1 a 1.10
         if espago
            cotCLXP:= 0
         endif
         //@11,6 Say "Vuelto en Lecop: "+Str(ilecop,10,2)+" en Pesos: "+Str(vLxP,10,2)
         mPesos-= vLxP
      endif
      if iBonos>0
         xxbxp:= 0
         vBxP:= cambio(ibonos,"BXP","+","C",exj,@xxbxp) //esto es 1 a 1.10
         if espago
            cotCBXP:= 0
         endif
         //@12,6 Say "Vuelto en Bonos: "+Str(iBonos,10,2)+" en Pesos: "+Str(vBxP,10,2)
         mPesos-= vBxP
      endif
      dxp-= xxdxp
      bxp-= xxbxp
      lxp-= xxlxp
      @ 7,6 Say " $ "+Str(tPesos,8,2)+" "+Str(mPesos,10,2)
      //@ 8,6 Say "BON"+Str(tBonos,8,2)+" "+Str(mBonos,10,2)
      //@ 9,6 Say "     LECOP: "+Str(mLecop,10,2)
      @13,6 Say "Cambios de Cotizacion: D x P:"+Str(dxp,10,2)
      //@14,6 Say "                       B x P:"+Str(bxp,10,2)
      //@15,6 Say "                       L x P:"+Str(lxp,10,2)
      //@16,6 Say "                       D x B:"+Str(dxb,10,2)
      //@17,6 Say "                       D x L:"+Str(dxl,10,2)
      /*
      if !cancela .and. (round(vLxP,2)>0 .or. round(vBxP,2)>0 .or. round(vDxP,2)>0)
         @18,6 Say "Error!!! no se da vuelto en BONOS ni U$S"
         @19,6 Say "cuando no es cancelacion"
         if !Autorizado("EXTRASUP")
            nInkey(0)
            Loop
         endif
      endif
      */
      if !espago
         if round(vBXP,2)>0 .and. round(mPesos,2)<-0.5
            @18,6 Say "Error!!! no se da vuelto en Pesos de los BONOS"
            //if !Autorizado("EXTRASUP")
               nInkey(0)
               Loop
            //endif
         endif
         if round(vLXP,2)>0 .and. round(mPesos,2)<-0.5
            @18,6 Say "Error!!! no se da vuelto en Pesos de los LECOP"
            //if !Autorizado("EXTRASUP")
               nInkey(0)
               Loop
            //endif
         endif
      endif
      /*
      if round(vDXP,2)>0 .and. round(mPesos,2)<-0.5
         @18,6 Say "Error!!! no se da vuelto en Pesos de los DOLARES"
         //if !Autorizado("EXTRASUP")
            nInkey(0)
            Loop
         //endif
      endif
      */
   endif
   if confirm("Confirma Datos",{"Si","No"})==1
      exit
   endif
enddo  //  1     2       3     4       5     6     7     8      9   10  11  12   13     14     15
aRta:= {tPesos,TDolar,mPesos,mDolar,mBonos,iDolar,vDxP,iBonos,vBxP,dxp,bxp,dxb,tBonos,mLecop,iLecop}
restore Screen From Scr
Return aRta

Procedure cambiocot(tPesos,tDolar,tBonos,exj,porctope,lcer,xabog,porcdolar)
local scr:= SaveScreen()
local getlist:= {}
if !n_Login()
   return
endif
if !Autorizado({"SUPER","SUPLENTE"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   return
endif
if lcer
   cotVDXP:= cambio->AV_DXP_CER
   cotVDXB:= cambio->AV_DXB_CER
   cotVDXL:= cambio->AV_DXL_CER
endif
if porcdolar==0.5
   cotVDXB:= 1
   cotVDXL:= 1
endif
xtopeBono:= tBonos+cambio(tDolar*porcdolar,"DXB","-","V",exj,0)+cambio(tPesos*porctope,"BXP","-","C",exj,0) //x
if (!exj .or. Str(xAbog,1)$"0456")
   cotVBXP:= cambio->V_BXP50
   cotCBXP:= cambio->C_BXP50
   cotVLXP:= cambio->V_LXP50
   cotCLXP:= cambio->C_LXP50
else
   cotVBXP:= 0
   cotCBXP:= 0
   cotVLXP:= 0
   cotCLXP:= 0
endif
if porcdolar==0.5
   cotVDXB:= 1
   cotVDXL:= 1
endif
topeBono:= tBonos+cambio(tDolar,"DXB","-","V",exj,0)+cambio(tPesos,"BXP","-","C",exj,0) //x
cotVBXP:= 0
cotCBXP:= 0
cotVLXP:= 0
cotCLXP:= 0
cotVDXP:= cambio->AV_DXP
cotCDXP:= cambio->AC_DXP
cotVBXP:= cambio->AV_BXP
cotCBXP:= cambio->AC_BXP
cotVLXP:= cambio->AV_LXP
cotCLXP:= cambio->AC_LXP
cotVDXB:= cambio->AV_DXB
cotCDXB:= cambio->AC_DXB
cotVDXL:= cambio->AV_DXL
cotCDXL:= cambio->AC_DXL
if lcer
   cotVDXP:= cambio->AV_DXP_CER
   cotVDXB:= cambio->AV_DXB_CER
   cotVDXL:= cambio->AV_DXL_CER
endif
if porcdolar==0.5
   cotVDXB:= 1
   cotVDXL:= 1
endif
nRecu(5,5,17,40)
@ 6,6 Say "Tope Bonos:" Get topeBono Picture "9999999.99"
if Autorizado("EXTRASUP")
   @ 7,6 Say "Dolar x Pesos Vend:" Get cotVDXP  Picture "9.9999"
   @ 8,6 Say "Dolar x Pesos Comp:" Get cotCDXP  Picture "9.9999"
endif
Read
if Autorizado("EXTRASUP")
   if topebono>xtopeBono .and. (!exj .or. Str(xAbog,1)$"0456")
      cotVBXP:= cambio->V_BXP50
      cotCBXP:= cambio->C_BXP50
      cotVLXP:= cambio->V_LXP50
      cotCLXP:= cambio->C_LXP50
   else
      cotVBXP:= 0
      cotCBXP:= 0
      cotVLXP:= 0
      cotCLXP:= 0
   endif
   //@ 9,6 Say "Dolar x Bonos Vend:" Get cotVDXB  Picture "9.9999"
   //@10,6 Say "Dolar x Bonos Comp:" Get cotCDXB  Picture "9.9999"
   //@11,6 Say "Bonos x Pesos Vend:" Get cotVBXP  Picture "9.9999"
   //@12,6 Say "Bonos x Pesos Comp:" Get cotCBXP  Picture "9.9999"
   //@13,6 Say "Dolar x Lecop Vend:" Get cotVDXL  Picture "9.9999"
   //@14,6 Say "Dolar x Lecop Comp:" Get cotCDXL  Picture "9.9999"
   //@15,6 Say "Lecop x Pesos Vend:" Get cotVLXP  Picture "9.9999"
   //@16,6 Say "Lecop x Pesos Comp:" Get cotCLXP  Picture "9.9999"
   read
else
   if topebono>xtopeBono .and. (!exj .or. Str(xAbog,1)$"0456")
      cotVBXP:= cambio->V_BXP50
      cotCBXP:= cambio->C_BXP50
      cotVLXP:= cambio->V_LXP50
      cotCLXP:= cambio->C_LXP50
      cotVDXB:= 0
   else
      cotVBXP:= 0
      cotCBXP:= 0
      cotVLXP:= 0
      cotCLXP:= 0
   endif
endif
restore Screen From Scr
//@ 7,30 Say " Tope en Bonos: "+Str(topeBono,10,2)
@ 6,30 Say "Total en Pesos: "+Str(tBonos+tPesos+cambio(tDolar,"DXP","+","V",exj,0),10,2)
@ 8,30 Say "Total en Dolar: "+Str(tDolar+cambio(tPesos,"DXP","-","C",exj,0)+cambio(tBonos,"DXB","-","C",exj,0),10,2)
//@ 9,30 Say "Total en Bonos: "+Str(tBonos+cambio(tDolar,"DXB","+","V",exj,0,.t.)+cambio(tPesos,"BXP","-","C",exj,0),10,2) //x
//@10,30 Say "Total en Lecop: "+Str(tBonos+cambio(tDolar,"DXL","+","V",exj,0,.t.)+cambio(tPesos,"LXP","-","C",exj,0),10,2) //x
return

Function cambio(x,m,t,cv,exj,difmon,divi)
local valini:= x
ifnil(@divi,.f.)
if exj
   if cv=="V"
      do case
      case m=="DXP"
         if cotVDXP<>0
            if t=="+"
               x:= x*cotVDXP
            else
               x:= x/cotVDXP
            endif
         else
            if t=="+"
               x:= x*cambio->EV_DXP
            else
               x:= x/cambio->EV_DXP
            endif
         endif
      case m=="DXB"
         if divi
            if cotVDXB<>0
               if t=="+"
                  x:= x*(2-cotVDXB)
               else
                  x:= x/(2-cotVDXB)
               endif
            else
               if t=="+"
                  x:= x*(2-cambio->EV_DXB)
               else
                  x:= x/(2-cambio->EV_DXB)
               endif
            endif
         else
            if cotVDXB<>0
               if t=="+"
                  x:= x*cotVDXB
               else
                  x:= x/cotVDXB
               endif
            else
               if t=="+"
                  x:= x*cambio->EV_DXB
               else
                  x:= x/cambio->EV_DXB
               endif
            endif
         endif
      case m=="DXL"
         if divi
            if cotVDXL<>0
               if t=="+"
                  x:= x*(2-cotVDXL)
               else
                  x:= x/(2-cotVDXL)
               endif
            else
               if t=="+"
                  x:= x*(2-cambio->EV_DXL)
               else
                  x:= x/(2-cambio->EV_DXL)
               endif
            endif
         else
            if cotVDXL<>0
               if t=="+"
                  x:= x*cotVDXL
               else
                  x:= x/cotVDXL
               endif
            else
               if t=="+"
                  x:= x*cambio->EV_DXL
               else
                  x:= x/cambio->EV_DXL
               endif
            endif
         endif
      case m=="BXP"
         if cotVBXP <> 0
            if t=="+"
               x:= x*cotVBXP
            else
               x:= x/cotVBXP
            endif
         else
            if t=="+"
               x:= x*cambio->EV_BXP
            else
               x:= x/cambio->EV_BXP
            endif
         endif
      case m=="LXP"
         if cotVLXP <> 0
            if t=="+"
               x:= x*cotVLXP
            else
               x:= x/cotVLXP
            endif
         else
            if t=="+"
               x:= x*cambio->EV_LXP
            else
               x:= x/cambio->EV_LXP
            endif
         endif
      endcase
   else
      do case
      case m=="DXP"
         if cotCDXP <> 0
            if t=="+"
               x:= x*cotCDXP
            else
               x:= x/cotCDXP
            endif
         else
            if t=="+"
               x:= x*cambio->EC_DXP
            else
               x:= x/cambio->EC_DXP
            endif
         endif
      case m=="DXB"
         if cotCDXB<>0
            if t=="+"
               x:= x*cotCDXB
            else
               x:= x/cotCDXB
            endif
         else
            if t=="+"
               x:= x*cambio->EC_DXB
            else
               x:= x/cambio->EC_DXB
            endif
         endif
      case m=="DXL"
         if cotCDXL<>0
            if t=="+"
               x:= x*cotCDXL
            else
               x:= x/cotCDXL
            endif
         else
            if t=="+"
               x:= x*cambio->EC_DXL
            else
               x:= x/cambio->EC_DXL
            endif
         endif
      case m=="BXP"
         if cotCBXP <> 0
            if t=="+"
               x:= x*cotCBXP
            else
               x:= x/cotCBXP
            endif
         else
            if t=="+"
               x:= x*cambio->EC_BXP
            else
               x:= x/cambio->EC_BXP
            endif
         endif
      case m=="LXP"
         if cotCLXP <> 0
            if t=="+"
               x:= x*cotCLXP
            else
               x:= x/cotCLXP
            endif
         else
            if t=="+"
               x:= x*cambio->EC_LXP
            else
               x:= x/cambio->EC_LXP
            endif
         endif
      endcase
   endif
else
   if cv=="V"
      do case
      case m=="DXP"
         if cotVDXP <> 0
            if t=="+"
               x:= x*cotVDXP
            else
               x:= x/cotVDXP
            endif
         else
            if t=="+"
               x:= x*cambio->AV_DXP
            else
               x:= x/cambio->AV_DXP
            endif
         endif
      case m=="DXB"
         if divi
            if cotVDXB<>0
               if t=="+"
                  x:= x*(2-cotVDXB)
               else
                  x:= x/(2-cotVDXB)
               endif
            else
               if t=="+"
                  x:= x*(2-cambio->AV_DXB)
               else
                  x:= x/(2-cambio->AV_DXB)
               endif
            endif
         else
            if cotVDXB<>0
               if t=="+"
                  x:= x*cotVDXB
               else
                  x:= x/cotVDXB
               endif
            else
               if t=="+"
                  x:= x*cambio->AV_DXB
               else
                  x:= x/cambio->AV_DXB
               endif
            endif
         endif
      case m=="DXL"
         if divi
            if cotVDXL<>0
               if t=="+"
                  x:= x*(2-cotVDXL)
               else
                  x:= x/(2-cotVDXL)
               endif
            else
               if t=="+"
                  x:= x*(2-cambio->AV_DXL)
               else
                  x:= x/(2-cambio->AV_DXL)
               endif
            endif
         else
            if cotVDXL<>0
               if t=="+"
                  x:= x*cotVDXL
               else
                  x:= x/cotVDXL
               endif
            else
               if t=="+"
                  x:= x*cambio->AV_DXL
               else
                  x:= x/cambio->AV_DXL
               endif
            endif
         endif
      case m=="BXP"
         if cotVBXP <> 0
            if t=="+"
               x:= x*cotVBXP
            else
               x:= x/cotVBXP
            endif
         else
            if t=="+"
               x:= x*cambio->AV_BXP
            else
               x:= x/cambio->AV_BXP
            endif
         endif
      case m=="LXP"
         if cotVLXP <> 0
            if t=="+"
               x:= x*cotVLXP
            else
               x:= x/cotVLXP
            endif
         else
            if t=="+"
               x:= x*cambio->AV_LXP
            else
               x:= x/cambio->AV_LXP
            endif
         endif
      endcase
   else
      do case
      case m=="DXP"
         if cotCDXP <> 0
            if t=="+"
               x:= x*cotCDXP
            else
               x:= x/cotCDXP
            endif
         else
            if t=="+"
               x:= x*cambio->AC_DXP
            else
               x:= x/cambio->AC_DXP
            endif
         endif
      case m=="DXB"
         if cotCDXB<>0
            if t=="+"
               x:= x*cotCDXB
            else
               x:= x/cotCDXB
            endif
         else
            if t=="+"
               x:= x*cambio->AC_DXB
            else
               x:= x/cambio->AC_DXB
            endif
         endif
      case m=="DXL"
         if cotCDXL<>0
            if t=="+"
               x:= x*cotCDXL
            else
               x:= x/cotCDXL
            endif
         else
            if t=="+"
               x:= x*cambio->AC_DXL
            else
               x:= x/cambio->AC_DXL
            endif
         endif
      case m=="BXP"
         if cotCBXP <> 0
            if t=="+"
               x:= x*cotCBXP
            else
               x:= x/cotCBXP
            endif
         else
            if t=="+"
               x:= x*cambio->AC_BXP
            else
               x:= x/cambio->AC_BXP
            endif
         endif
      case m=="LXP"
         if cotCLXP <> 0
            if t=="+"
               x:= x*cotCLXP
            else
               x:= x/cotCLXP
            endif
         else
            if t=="+"
               x:= x*cambio->AC_LXP
            else
               x:= x/cambio->AC_LXP
            endif
         endif
      endcase
   endif
endif
if t=="+"
   difmon+= x-valini
else
   difmon-= valini-x
endif
Return x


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
Procedure prntiraAbo()
return
Procedure GetCAnt()
return
Procedure En_ajc()
return
Procedure En_ajt()
return
Procedure boleautom()
return
Procedure imputamov()
return
Procedure sellafut()
return
Procedure impcuota()
return
Procedure saldo_ajt()
return