#include "inkey.ch"
#include "print.ch"
#include "getmemo.ch"
#include "memoedit.ch"

function iibbexento(_alic)
local _cuit:= val(strtran(mae_cli->cuit,"-",""))
_alic:= 0
if alic->(dbseek(str(_cuit,11)+"R"+dtos(fstday(nFecha)),.f.))
	_alic:= alic->alicuota/100
else
	__afec:= fstday(nFecha)
	while .t.
		__afec:= fstday(__afec-1)
		if __afec<fstday(date())
			exit
		endif
		if alic->(dbseek(str(_cuit,11)+"R"+dtos(__afec),.f.))
			_alic:= alic->alicuota/100
			exit
		endif
	enddo
endif
return _alic==0


Procedure main(param1)
Local aDatos:= {}, aIndices:= {}
Local campos:={},descris:={},indices:={}
local control:={".T. ",".T. ",".T. ",".T. "}
local aKey:= {}
local tmp,op

if param1==nil
	param1:= ""
endif


aStatus:= {"CART","TRAN","EGRE","DEV.","REC.","ABO.","RE.A"}

_sourcedbf:= '/datos'
if !empty(getenv('SDBF'))
    _sourcedbf:= alltrim(getenv('SDBF'))
endif

sinfiscal:= "/datos/sistema/sinfiscal.txt"
factelect:= "/datos/sistema/factelect.txt"
sininternet:= "/datos/sistema/sininternet.txt"

essupervisor:= .f.

if !("/C"$param1)
	essupervisor()
endif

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
if upper(alltrim(lnetname()))$"^:1.0^"
   pLaser:= GetPrn("SUBDIAR")
endif
if upper(alltrim(lnetname()))$"^:10.0^"
   pLaser:= GetPrn("CONTADOR")
endif

if "/C"$param1
   pLaser:= GetPrn("SUBDIAR")
endif

prnDef(pLaser)

dirc:= "/mnt/pd/sistema/"
FACIL:= "/datos/sistema/facil/"
nFecha:= mydate()
nUSE("ctabca",{"ctabca1"},.T.,.t.)
nUSE(FACIL+"mae_cli",{FACIL+"Mae_Cli1",FACIL+"Mae_Cli2"},.T.,.t.)
nUSE("bancos",{"tocodban","denoban"},.T.,.t.)
nUSE("cheq_ter",{"ctefec","cheq","vencimto","egresoch","fechacar","opop","cheq_te1","cheq_te2","cheq_te3"},.T.,.t.)
nUSE("tab_banc",{"tabcod","tabcaja"},.T.,.t.)
nUse("quiebras",{"quiebra1","quiebra2"},.t.,.t.)
nUse("uif",{"uif1","uif2","uif3"},.t.,.t.)
nUse("Empresas",{"Empresa1","Empresa2"},.t.,.t.)
nUse("sitempre",{"sitempr1","sitempr2"},.t.,.t.)
nUse("mae_cred",{"mae_cre1","mae_cre2","mae_cre3","mae_cre4"},.t.,.t.)
nUse("ctagjch",{"ctagjch1","ctagjch2","ctagjch3"},.t.,.t.)
nUse("opago",{"opago1","opago2","opago3"},.t.,.t.)
nUse("entgj",{"entgj1","entgj2","entgj3","entgj4","entgj5"},.t.,.t.)
nUse("abogado",{"abogado1","abogado2"},.t.,.t.)

nUse("librovta",{"librovt1","librovt2"},.t.,.t.)
nUse("infofin",{"infofin1"},.t.,.t.)
nUse("obsif",{"obsif1"},.t.,.t.)
nUse("CambioCh",{"CambioC1","CambioC2"},.t.,.t.)
nUse("Recursos",{"Recurso1"},.t.,.t.)
nUse("anurecu",{"anurecu1"},.t.,.t.)
nUse("paramret",{},.t.,.t.)
nUse("numauto",{},.t.,.t.)
nuse("alic.dbf",{"alic1"},.t.,.t.)
nuse("cotiza",{},.t.,.t.)

if "/C"$param1 //no esta en el crontab --- no se usa mas
	cron_fe() //agregado 24 de marzo 2020 para que no se sigan facturando las posdatadas...//quitado el 6 de abril... abarca desde 20 de marzo a 6 de abril
	return
endif



tmpntx:= ""
tmp:= getnomdbfaux("cot")
copy stru to (tmp)
nuse()
nuse(tmp,{},.f.,.t.,,"COTAUX")
cl1:= "Cliente"
cl2:= "Librador"
aCtrl:= {}
aUIF:= {}
aInfo:= {}
aAlertados:= {} //personas ya alertadas en la carga actual
aAviso8:= {}    //personas ya avisadas por cantidad de cheques

aCtrlCtas:= {}

aLim:= {}

cargacli:= .t.

aAdd(campos,'{"CLIENTE"        ,"M"  ,"Wcheq()","AyuCliCarga(Cliente,cl1,24,1) .and. CambiaCli()"}')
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
aAdd(descris,'{"CHEQUE"         ,""    , "99999999"     }') //@
aAdd(descris,'{"IMPORTE"        ,""    , "999999999.99"     }')
aAdd(descris,'{"FONDO;GARANTIA" ,""    , "999999999.99"     }')
aAdd(descris,'{"ACREDITA."      ,""    , ""               }')
aAdd(descris,'{"VENCIM."        ,""    , ""               }')
aAdd(descris,'{"TASA"           ,""    , "999.999999"     }')
aAdd(descris,'{"IMPUESTO"       ,""    , "999.999999"     }')
aAdd(descris,'{"GASTOS"         ,""    , "999999999.99"     }')
aAdd(descris,'{"DIAS"           ,""    , "9999999"        }')
aAdd(descris,'{"NETO"           ,""    , "999999999.99"     }')
aAdd(descris,'{"DIFER."         ,""    , "999999999.99"     }')
aAdd(descris,'{"SIN;CESION"     ,"N"   , "!"              }')
aAdd(descris,'{"COND;CHEQ"      ,"1"   , "!"              }')

if essupervisor
   aAdd(aKey,{"ALT_K:","ABM LIM:",K_ALT_K,"ABMLIMIT()"})
   aAdd(aKey,{"ALT_L:","LIMITES:",K_ALT_L,"LIMIT(.F.)"})
endif
aAdd(aKey,{"F4:","FISCAL:",K_F4,"PF()"})
aAdd(aKey,{"F5:","VARIOS:",K_F5,"LIMIT(.T.)"})
aAdd(aKey,{"F6:","CTAS:",K_F6,"CTRLCTA(.f.,Confirm('Informe?',{'Total','Discriminado'})==2)"})
aAdd(aKey,{"F10:","CTAS:",K_F10,"totcheqcart()"})
aAdd(aKey,{"F7:","IMPR.:",K_F7,"IMPRI()"})
aAdd(aKey,{"F8:","FEC:",K_F8,"FECHA()"})
aAdd(aKey,{"F9:","DESC.:",K_F9,"DESCUENTO()"})
//aAdd(aKey,{"F10:","DEVUELTOS:",K_F10,"DEVUELTOS()"}) opcion anulada
aAdd(aKey,{"ALT+A:","ANUL:",K_ALT_A,"ANULAFAC()"})
aAdd(aKey,{"ALT+M:","MUT:",K_ALT_M,"MUTUOS()"})
aAdd(aKey,{"ALT+N:","CORRE FAC:",K_ALT_N,"NUMFAC()"})
aAdd(aKey,{"ALT+I:","INF.FIN.:",K_ALT_I,"INFOFINANC(field->cli2)"})
aAdd(aKey,{"ALT+E:","EMPRESAS:",K_ALT_E," BuscaEmpresa()"})
aAdd(aKey,{"ALT+P:","REIMPRIME:",K_ALT_P,"REIMPRIME()"})

op:= 1

While .t.
	select cotaux
	if op==4 .or. op==1
		zap
		aAlertados:= {}
		aAviso8:= {}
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
		index on cliente to (tmpntx) for !Empty(cliente) .and. !empty(left(nrocheque,8)) .and. !empty(codbanco) .and. !empty(importe)
		go top
		while !Eof()
			xCli:= Cliente
			mae_cli->(cmpreturn(xCli,,1,.f.))
			xletra:= _ctrlcuit()
			totventa:= 0
			totfg:= 0
			totcomis:= 0
			totiva:= 0
			totivani:= 0
			tipoiva:= val(mae_cli->CondIva)
			if tipoiva==0
				tipoiva:= 1
			endif
			xxxooo:= confirm("Facturar a cliente: "+alltrim(mae_cli->nombre)+" "+if(tipoiva<=2 .or. tipoiva==5,"FAC A","FAC B"),{"Correcto","Corregir"})
			if xxxooo==1
				if tipoiva<=2 .or. tipoiva==5
					dnroFact:= ActRecurso(33)
					dPrefijo:= "A-1-"
				else
					dnroFact:= ActRecurso(37)
					dPrefijo:= "B-1-"
				endif
				pvfg:= .t.
				aLista:= {}
				While !Eof() .and. Cliente==xCli
					aAdd(chefac,recno())
					CHEQ_TER->(ndbappend())
					CHEQ_TER->cliente    := cliente
					CHEQ_TER->cli2       := cli2
					CHEQ_TER->nrocheque  := left(nrocheque,8)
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
						aAdd(aLista,"  Ch:"+left(nrocheque,8)+"   Bco:"+bancos->(cmpreturn(cheq_Ter->codbanco,{|| denombanco},1,.f.))+" Vto:"+dtoc(fecha)+"  "+str(importe)+" "+sincesion)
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
						aAdd(aLista,"  "+left(nrocheque,8)+"   "+dtoc(fecha)+"  "+str(importe)+"  "+str(fondogar)+"   "+sincesion+"   "+str(importe-Fondogar,10,2))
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
					aAdd(aLista,"  El fondo de garantia sera devuelto una vez hecho")
					aAdd(aLista,"  efectivo el pago deducidos los conceptos de ley.")
					aAdd(aLista,"  tasa de punitorios 13%.-                        ")
				endif
				totingbru:= 0
				_alic:= 0
				totcomis:= round(totcomis,2) //2/7/2019 agregado
				totiva:= round(totcomis*nII(),2)
            if internet_conectado()
               if totComis>3000 .and. !iibbexento(@_alic) //antes 1000 5/6/2019
                  totingbru:= round((totComis-3000)*_alic,2) //antes 0.035 ahora se saca de alic.dbf
               endif
            endif
				totrete:= 0
				/* 22/09/2021 pedido por contador
				if totComis>paramret->basrg_coti .and. left(dPrefijo,1)=="A" //1200
					totrete:= round((totComis-paramret->basrg_coti)*paramret->porrg_coti,2) //0.06
					if totrete<paramret->minrg_coti
						totrete:= 0
					endif
				endif
				*/
            //vuelvo a activar por pedido del contador 18 sep 2026
            if internet_conectado()
               if totComis>paramret->basrg_coti .and. left(dPrefijo,1)=="A" //1200
                  if tipoiva<=2
                     //totrete:= round((totComis-paramret->basrg_coti)*paramret->porrg_coti,2) //0.06
                     totrete:= round(totComis*paramret->porrg_coti,2) //0.06
                  else
                     //if tipoiva==5 //monotrib                     
                     //   totrete:= round((totComis-paramret->basrg_coti)*paramret->porrg_comt,2) //0.28
                     //else
                        totrete:= 0
                     //endif
                  endif
                  if totrete<paramret->minrg_coti
                     totrete:= 0
                  endif
               endif
            endif

				CambioCh->(ndbAppend())
				CambioCh->Date:= date()
				CambioCh->Fecha:= nFecha
				CambioCh->Compr:= dPrefijo+AllTrim(Str(dNroFact))
				CambioCh->Cliente:= xCli
				CambioCh->Nombre:= mae_cli->Nombre
				CambioCh->Cuit:= mae_cli->Cuit
				CambioCH->IngBru:= mae_cli->ingbru
				CambioCh->TipoCont:= Val(mae_cli->CondIva)
				CambioCh->Neto := totComis
				CambioCh->IVAINS:= totiva
				CambioCh->IVANOINS:= totivani
				CambioCh->RETE:= totrete
				CambioCh->RetIB:= totingbru
				CambioCh->TOTAL:= round(totComis+totIva+totIvaNI+totrete+totingbru,2) //agregado 2/7/2019
				CambioCh->Capital:= totVenta
				CambioCh->fondogar:= totfg
				dbunlockall() //agregado el 19/01/21
				dbcommitall()

				if nFecha==date()
					//grabo la factura en la resma de ordenes de pagos a comercio "A1"
					if !(if_conectada() .or. fe_conectada()) 
                  //ya no puede entrar por aqui por que fe siempre esta conectada 23/11/21
						dbunlockall()
						dbcommitall()
						Imprime(pLaser,1,dPrefijo,dNroFact,aLista,totventa,totfg,totcomis,totiva,totivani,tipoiva,,,totrete,totingbru)
						xfactura:= ""
						printmutuo(dNroFact,dprefijo)
					else
						if fe_conectada() //siempre ingresa por aqui 23/11/21
							xfactura:= ""
							rta:= printfe(@xfactura)
							if empty(xfactura)
								error("Error en factura fiscal","Anular o Reimprimir",dPrefijo+AllTrim(Str(dNroFact)))
							else
								printmutuo(dNroFact,dprefijo)
								error("Factura "+xfactura,"Emitida")
                        enviarpormail(xfactura)
							endif
						else
                     //esto ya no funciona mas 23/11/21
							if cambioch->total<0
								xtipo:= "C"
							else
								xtipo:= "F"
							endif
							xfactura:= ""
							rta:= printfiscal(@xfactura)
							if empty(xfactura)
								cambioch->(nrlock())  //agregado el 19/01/21
								cambioch->fiscal:= "ERROR"
								dbunlockall()
								dbcommitall()
								error("Error en factura fiscal","Anular o Reimprimir",dPrefijo+AllTrim(Str(dNroFact)))
							else
								cambioch->(nrlock())  //agregado el 19/01/21
								cambioch->fiscal:= xfactura
								dbunlockall()
								dbcommitall()
								printmutuo(dNroFact,dprefijo)
								error("Factura "+xfactura,"Emitida por controlador fiscal")
							endif
						endif
					endif
				else
					//nfecha <> date()
					xfactura:= ""
					printmutuo(dNroFact,dprefijo)					
				endif
			else
				for jj:= 1 to len(chefac)
					dbgoto(chefac[jj])
					dbdelete()
				end for	       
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

function enviarpormail(xFactura)
   local scr:= saveScreen()
   if !empty(xfactura) .and. left(xFactura,1)=="A" .and. file('/srv/sistema/fe/'+alltrim(xfactura)+'.pdf')
      mae_cli->(cmpreturn(cambioch->cliente,,1,.f.))
      _email:= alltrim(mae_cli->mail)
      _nombre:= alltrim(mae_cli->nombre)
      if validmail(_email) .and. !empty(_email)
         errorz("Enviando factura por mail",_email,xFactura)
         __run("php -f /var/www/phpmailer/mailfe.php '"+_email+"' '"+_nombre+"' '/srv/sistema/fe/"+alltrim(xfactura)+".pdf'")
         respuesta := '/srv/sistema/mailfe.rta'
         while !file(respuesta)
         enddo
         buff:= memoread(respuesta)
         _mailok:= "mail enviado ok"$buff
         if !_mailok
            Error("El mail no se envio",buff)
         endif
         restore Screen from scr
      endif
   endif
return .t.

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
	@10,5 Say "Interes Cuenta Nø:" get xIntCta Picture "@!" valid empty(xIntCta) .or. (cheq_Ter->(cmpreturn(xIntCta,,2,.f.)) .and. empty(cheq_ter->nrofactura) .and. empty(cheq_ter->egreso_che))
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
		esnc:= .f.
		if xtipo=="C"
			xcapi:= -xcapi
			xinte:= -xinte
			xrete:= -xrete
			esnc:= .t.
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
		xxneto:= xinte
		_descu:= 0
		totventa+= xcapi
		totcomis+= xxneto
		totiva+= round(xxneto*nII(),2)
		if tipoiva==2
			totivani+= xxneto*nINI()
		endif
		totrete:= xrete

      /*
		if xtipo=="C"
			if round(-xcapi,2)<round(-(totComis+totIva+totIvaNI+xrete),2)
				Error("el capital no puede ser inferior","a al total de comisiones")
				Loop
			endif
		else
			if round(xcapi,2)<round(totComis+totIva+totIvaNI+xrete,2)
				Error("el capital no puede ser inferior","a al total de comisiones")
				Loop
			endif
		endif
      */

		if tipoiva<=2
			dnroFact:= ActRecurso(33)
			dPrefijo:= "A-1-"
		else
			dnroFact:= ActRecurso(37)
			dPrefijo:= "B-1-"
		endif
		aLista:= {}

		CambioCh->(ndbAppend())
		CambioCh->Date:= Date()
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
		CambioCh->TOTAL:= round(totComis+totIva+totIvaNI+xrete,2)
		//CambioCh->Obs:= xdetalle //no lo guardo mas
		CambioCh->mutuo:= .t.
		if !empty(xIntCta)
			cheq_Ter->(nrLock())
			cheq_ter->Egreso_Che:= nFecha
			cheq_Ter->Depos_Cta:= "MUTUO"
			cheq_Ter->nrofactura:= dPrefijo+AllTrim(Str(dNroFact))
		endif
		//grabo la factura en la resma de ordenes de pagos a comercio "A1"
		if nfecha==date()
			if !(if_conectada() .or. fe_conectada())
				dbunlockall()
				dbcommitall()
	    	    Imprime(pLaser,1,dPrefijo,dNroFact,aLista,totventa,0,totcomis,totiva,totivani,tipoiva,xdetalle,xtipo,xrete)
				xfactura:= ""
				printmutuo(dNroFact,dprefijo)
			else
				xfactura:= ""
				if fe_conectada()
					rta:= printfe(@xfactura,xdetalle)
				else
					rta:= printfiscal(@xfactura,xdetalle)
				endif
				if empty(xfactura)
					cambioch->(nrlock())
					cambioch->fiscal:= "ERROR"
					dbunlockall()
					dbcommitall()
					error("Error en factura fiscal","Anular o Reimprimir",dPrefijo+AllTrim(Str(dNroFact)))
				else
					cambioch->(nrlock())
					cambioch->fiscal:= xfactura
					dbunlockall()
					dbcommitall()
					printmutuo(dNroFact,dprefijo)
					error("Factura "+xfactura,"Emitida")
				endif
			endif
		else
			xfactura:= ""
			printmutuo(dNroFact,dprefijo)
		endif
/////
		exit
		//fin de grabar
	endif

enddo
restore Screen From scr
Return


Procedure cron_fe()
xfactura:= ""
if fe_conectada()
	cambioch->(dbsetorder(2))
	cambioch->(dbseek(dtos(date()),.f.))
	while cambioch->(!eof() .and. fecha==date())
		if cambioch->fecha<>cambioch->date .and. !cambioch->anulada .and. (empty(cambioch->fiscal) .or. alltrim(cambioch->fiscal)=="ERROR")
			mae_cli->(cmpreturn(cambioch->cliente,,1,.f.))
			xfactura:= ""
			cambioch->(nrlock())
			rta:= printfe(@xfactura,,.t.)
			cambioch->(nrlock())
			if empty(xfactura)
				cambioch->fiscal:= "ERROR"
			else
				cambioch->fiscal:= xfactura
			endif
			cambioch->(dbunlockall())
			cambioch->(dbcommitall())
/*
			if !empty(xfactura) .and. file('/srv/sistema/fe/'+alltrim(xfactura)+'.pdf')
				mae_cli->(cmpreturn(cambioch->cliente,,1,.f.))
				_email:= alltrim(mae_cli->email)
				if _email=="SIN MAIL"
					_email:= "ISAMAWAS@GMAIL.COM"
				endif
				_nombre:= alltrim(mae_cli->nombre)
				__run("php -f /var/www/phpmailer/mailfe.php '"+_email+"' '"+_nombre+"' '/srv/sistema/fe/"+alltrim(xfactura)+".pdf'")
			endif
*/
		endif

		cambioch->(dbskip())
	enddo
endif
return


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
   dnroFact:= ActRecurso(33)
   Error("Tomar factura Nø A1-"+Str(dNroFact))
endif
if xop==3
   dnroFact:= ActRecurso(37)
   Error("Tomar factura Nø B1-"+Str(dNroFact))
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
   If Cheq_Ter->Dev_Che .and. !DevRecuperado()
     ErrorN("Cheque Devuelto:"+Cheq_Ter->NroCheque+" Banco:"+Cheq_Ter->CodBanco+"-"+Bancos->(CmpReturn(Cheq_Ter->CodBanco,{||DenomBanco},1,.F.)),"Cliente:"+Str(Cheq_Ter->Cliente,5)+"-"+Mae_Cli->(CmpReturn(Cheq_Ter->Cliente,{||Nombre},1,.F.)),"Motivo:"+Cheq_Ter->Comentario )
   EndIf
   Cheq_Ter->(DbSkip())
EndDo
MenHasta()
Return(.T.)

//cartel rojo de alerta de cheques: .t. = ver cheques, .f. = continuar (o Esc)
Function AlertaDevueltos(nDev,nOtros,nImpOtros,cNombre)
local scr, oc, rta:= 1
local aLin:= {}, i, r1, r2
local c1:= int((maxcol()-50)/2)
local c2:= c1+50
if nDev>0
   aAdd(aLin,"TIENE "+alltrim(str(nDev))+" CHEQUE"+if(nDev==1," DEVUELTO","S DEVUELTOS"))
endif
if nOtros>0
   aAdd(aLin,alltrim(str(nOtros))+" CHEQUE"+if(nOtros==1,"","S")+" DE OTROS (DEVUELTOS) TRAIDOS")
endif
cNombre:= left(alltrim(if(cNombre==nil,"",cNombre)),46)
r1:= int(maxrow()/2)-4
r2:= r1+len(aLin)+6
Save Screen To scr
oc:= SetColor("W+/R,N/W")
Clear TypeAhead
DispBox(r1,c1,r2,c2,space(9),"W+/R")
DispBox(r1,c1,r2,c2,2,"GR+/R")
@ r1+1,c1+1 Say padc("!!! ATENCION !!!",49) color "GR+/R"
@ r1+2,c1+1 Say padc(cNombre,49) color "W+/R"
for i:= 1 to len(aLin)
   @ r1+3+i,c1+1 Say padc(aLin[i],49) color "W+/R"
next
@ r2-1,c1+11 Prompt " Ver cheques "
@ r2-1,c1+28 Prompt " Continuar "
Menu To rta
SetColor(oc)
Restore Screen From scr
Return (rta==1)

//cheque devuelto ya recuperado (5) o recuperado en abogado (7): no se alerta
Function DevRecuperado()
local xst:= chtStatus()
Return (xst==5 .or. xst==7)

Function ControlDevuelto(vCliente,vdni)
local xpv
local avenc:= {}
local aDev:= {}
local xxpos
local totch:= 0
local xxxok:= .f.
local cdni:= vCliente
local io:= cheq_ter->(indexord())
local rn:= cheq_ter->(recno())
local i
local xchts
local aOtros:= {}
local xsub, xsubc, xoc, xot
local mrn:= mae_cli->(recno())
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
//devueltos y a vencer como librador
Cheq_Ter->(DbSetOrder(7))
Cheq_Ter->(DbSeek(Str(vCliente,8),.F.))
While !Cheq_Ter->(Eof()) .And. Cheq_Ter->Cli2 == vCliente
   If Cheq_Ter->Dev_Che .and. !DevRecuperado()
      aAdd(aDev,{Cheq_Ter->(recno()),"LIBR"})
   EndIf
   if cheq_ter->vtocheque>=mydate()
      aAdd(aVenc,cheq_ter->(recno()))
      totch+= cheq_ter->importe_ch
   endif
   Cheq_Ter->(DbSkip())
EndDo
//devueltos como cliente (presentante)
Cheq_Ter->(DbSetOrder(1))
Cheq_Ter->(DbSeek(Str(vCliente,8),.F.))
While !Cheq_Ter->(Eof()) .And. Cheq_Ter->Cliente == vCliente
   If Cheq_Ter->Dev_Che .and. aScan(aDev,{|r| r[1]==Cheq_Ter->(recno())})==0 .and. !DevRecuperado()
      aAdd(aDev,{Cheq_Ter->(recno()),"CLIE"})
   EndIf
   Cheq_Ter->(DbSkip())
EndDo
aInfo[xxpos,2]:= totch
//cheques de otros libradores traidos por esta persona, agrupados por librador
//(mismo criterio que egj: solo vivos = cartera, transito, devuelto, abogado)
Cheq_Ter->(DbSetOrder(1))
Cheq_Ter->(DbSeek(Str(vCliente,8),.F.))
While !Cheq_Ter->(Eof()) .And. Cheq_Ter->Cliente == vCliente
   if Cheq_Ter->Cli2<>0 .and. Cheq_Ter->Cli2<>vCliente
      xchts:= chtStatus()
      if str(xchts,1)$"1246"
         aAdd(aOtros,{Cheq_Ter->(recno()),Cheq_Ter->Cli2,;
              upper(Mae_Cli->(CmpReturn(Cheq_Ter->Cli2,{||Nombre},1,.F.))),Cheq_Ter->VtoCheque,xchts,Cheq_Ter->Importe_Ch})
      endif
   endif
   Cheq_Ter->(DbSkip())
EndDo
//cartel de alerta unico: devueltos + cheques de otros traidos
//ver cheques (por defecto) o continuar (Esc tambien continua)
if !empty(aDev) .or. !empty(aOtros)
   xot:= 0
   aEval(aOtros,{|r| xot+= r[6]})
   if !AlertaDevueltos(len(aDev),len(aOtros),xot,Mae_Cli->(CmpReturn(vCliente,{||Nombre},1,.F.)))
      aDev:= {}
      aOtros:= {}
   endif
endif
if !empty(aDev)
   startprn(.t.,1)
   xpv:= .f.
   ? "Cheques Devueltos (LIBR: como librador / CLIE: como cliente)"
   for i:= 1 to len(aDev)
      cheq_ter->(dbgoto(aDev[i,1]))
      xchts:= chtStatus()
      ? aDev[i,2]+" "+if(xchts>=1 .and. xchts<=len(aStatus),aStatus[xchts],"DEV.")+" Ch."+Cheq_Ter->NroCheque+" $"+str(cheq_ter->importe_ch,10,2)+" Banco:"+Cheq_Ter->CodBanco+"-"+Bancos->(CmpReturn(Cheq_Ter->CodBanco,{||DenomBanco},1,.F.)),"Cliente:"+Str(Cheq_Ter->Cliente,5)+"-"+Mae_Cli->(CmpReturn(Cheq_Ter->Cliente,{||Nombre},1,.F.))
      if !empty(cheq_ter->(comentario+observ))
         ? "   ^- Motivo:"+alltrim(Cheq_Ter->Comentario)+" "+alltrim(cheq_ter->observ)
      endif
   endfor
endif
if !xpv
   if !empty(aVenc)
      ? "Cheques a Vencer"
      for i:= 1 to len(aVenc)
         cheq_ter->(dbgoto(aVenc[i]))
         ? "Ch:"+Cheq_Ter->NroCheque+" $"+str(cheq_ter->importe_ch,10,2)+" Banco:"+Cheq_Ter->CodBanco+"-"+Bancos->(CmpReturn(Cheq_Ter->CodBanco,{||DenomBanco},1,.F.)),"Cliente:"+Str(Cheq_Ter->Cliente,5)+"-"+Mae_Cli->(CmpReturn(Cheq_Ter->Cliente,{||Nombre},1,.F.)),"Vto:",cheq_Ter->vtocheque
         if !empty(cheq_ter->(comentario+observ))
            ? "   ^- Motivo:"+alltrim(Cheq_Ter->Comentario)+" "+alltrim(cheq_ter->observ)
         endif
      endfor
   endif
endif
if !empty(aOtros)
   aOtros:= aSort(aOtros,,,{|a,b| a[3]+dtos(a[4])<=b[3]+dtos(b[4])})
   if xpv
      startprn(.t.,1)
      xpv:= .f.
   endif
   ? "Cheques de otros traidos por "+alltrim(Mae_Cli->(CmpReturn(vCliente,{||Nombre},1,.F.)))+" agrupado por librador"
   xsub:= 0
   xsubc:= 0
   for i:= 1 to len(aOtros)
      cheq_ter->(dbgoto(aOtros[i,1]))
      ? "  "+aStatus[aOtros[i,5]]+" Ch."+Cheq_Ter->NroCheque+" $"+str(cheq_ter->importe_ch,10,2)+" Vto:"+dtoc(cheq_ter->vtocheque)+" Banco:"+Cheq_Ter->CodBanco
      if !empty(cheq_ter->observ) .and. !cheq_ter->visto .and. str(aOtros[i,5],1)$"124"
         ?? " OBS:"+alltrim(cheq_ter->observ)
      endif
      xsub+= cheq_ter->importe_ch
      xsubc++
      if i==len(aOtros) .or. aOtros[i,2]<>aOtros[i+1,2]
         //otros cheques vivos del librador (propios o traidos por terceros, sin esta persona)
         xoc:= 0
         xot:= 0
         cheq_ter->(dbsetorder(1))
         cheq_ter->(dbseek(str(aOtros[i,2],8),.f.))
         while cheq_ter->(!eof() .and. cliente==aOtros[i,2])
            if str(chtStatus(),1)$"1246"
               xoc++
               xot+= cheq_ter->importe_ch
            endif
            cheq_ter->(dbskip())
         enddo
         cheq_ter->(dbsetorder(7))
         cheq_ter->(dbseek(str(aOtros[i,2],8),.f.))
         while cheq_ter->(!eof() .and. cli2==aOtros[i,2])
            if cheq_ter->cliente<>aOtros[i,2] .and. cheq_ter->cliente<>vCliente .and. str(chtStatus(),1)$"1246"
               xoc++
               xot+= cheq_ter->importe_ch
            endif
            cheq_ter->(dbskip())
         enddo
         Mae_Cli->(CmpReturn(aOtros[i,2],,1,.F.))
         ? " = "+str(aOtros[i,2],8)+" "+alltrim(aOtros[i,3])+" Lim:"+alltrim(str(mae_cli->limiteche,10,0))+;
           " Cant:"+alltrim(str(xsubc,10))+" $"+alltrim(str(xsub,15,2))+;
           " O.Ch:"+alltrim(str(xoc,10))+" $"+alltrim(str(xot,15,2))
         if !empty(mae_cli->obsche)
            ? "   ^- Obs.librador: "+alltrim(mae_cli->obsche)
         endif
         xsub:= 0
         xsubc:= 0
      endif
   endfor
endif
if !xpv
   verCreditos(vdni)
   endprn()
else
   if vdni>0
   mae_cred->(dbsetorder(1))
   if mae_cred->(dbseek(vdni,.f.))
      xxxok:= .t.
   endif
   mae_cred->(dbsetorder(2))
   if mae_cred->(dbseek(vdni,.f.))
      xxxok:= .t.
   endif
   mae_cred->(dbsetorder(1))
   endif
   if xxxok   
      startprn(.t.,1)
      verCreditos(vdni)
      endprn()
   endif       
endif
cheq_ter->(dbsetorder(io))
cheq_ter->(dbgoto(rn))
mae_cli->(dbgoto(mrn))
Return .t.

Function verCreditos(xdni)
if xdni>0
mae_cred->(dbsetorder(1))
if mae_cred->(dbseek(xdni,.f.))
   ? "CLIENTE CON CREDITOS - CONSULTAR SISTEMA DE PRESTAMOS"
   while mae_cred->(!eof() .and. codsolic==xdni)
      ? mae_cred->codop,mae_cred->nrocred
      mae_cred->(dbskip())
   enddo  
endif
mae_cred->(dbsetorder(2))
if mae_cred->(dbseek(xdni,.f.))
   ? "GARANTE DE CREDITOS- CONSULTAR SISTEMA DE PRESTAMOS"
   while mae_cred->(!eof() .and. codgara==xdni)
      ? mae_cred->codop,mae_cred->nrocred
      mae_cred->(dbskip())
   enddo  
endif
mae_cred->(dbsetorder(1))
endif
Return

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
@ 6,6 Say "Factura:" Get xFactura valid cambioch->(cmpreturn(xFactura,,1,.f.)) .and. !empty(xFactura)
read
if lastkey()==27
   return
endif
if !file('/datos/pdfs/cotiza/'+alltrim(xfactura)+'.ps')
   Error("Factura no se puede reimprimir")
else
   __run("lp -d "+pLaser+" -t "+alltrim(xFactura)+" /datos/pdfs/cotiza/"+alltrim(xfactura)+".ps")
endif
if val(substr(cambioch->fiscal,2,4))==11
   __run("lp -d "+pLaser+" -t "+alltrim(cambioch->fiscal)+" /datos/sistema/fe/"+alltrim(cambioch->fiscal)+".pdf")
endif
Return


**********

Function Imprime(lpt,tprn,dPrefijo,xFactura,aListCh,totventa,totfg,totcomis,totiva,totivani,tipoiva,xdetalle,xtipo,trete,tretib)
local aComp:= {"ORIGINAL","DUPLICADO","TRIPLICADO","CUADRUPLICADO"}
local xivains:= xivanoins:= xtotal:= 0,copi:= 3,i,iii
Local CondicionIva:={"RESPONSABLE INSCRIPTO   ","RESPONSABLE NO INSCRIPTO","EXENTO                  ","CONSUMIDOR FINAL        ","MONOTRIBUTO             "}
Error("INSERTE FACTURA "+dPrefijo+AllTrim(Str(xfactura,8)),"EN LA HP 640C")
xsigno:= 1
ifnil(@trete,0)
ifnil(@tretib,0)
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
         ? nNegrita("                                            II.BB.: "+str(tRetIB*xsigno,10,2)+"   "+Str(totcomis+totiva,11,2))
         For iii:= lc+1 to 33
            ?
         EndFor
         xivains:= totiva*xsigno
         xivanoins:= totivani*xsigno
         xtotal:= (totVenta+totcomis+totiva+totivani+trete+tretib)*xsigno
         ?
         ?
         ? nNegrita("      ..............................")
         ? nNegrita("      Firma, documento y aclaracion.")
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
         ? nNegrita("      ------------------------------")
         ? nNegrita("      Firma, documento y aclaracion.")
         ?
         ? nNegrita("                                                                 "+Str(totcomis,11,2))
         xivains:= totiva*xsigno
         xivanoins:= totivani*xsigno
         xtotal:= (totVenta+totcomis+totiva+totivani+trete+tretib)*xsigno
         ?
         ?
         ?
         ? nNegrita("                                             Ret II.BB.")
         ? nNegrita(" "+Str(totVenta*xsigno,10,2)+" "+Str(TotComis*xsigno,10,2)+" "+Str(xIvaIns,10,2)+" "+Str(xIvaNoIns,10,2)+" "+Str(tRetIB*xsigno,8,2)+" "+Str(tRete*xsigno,8,2)+" "+Str(xTotal,13,2))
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
         xtotal:= round(totVenta,2)-round(totcomis+totiva+totivani+trete+tretib,2)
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
         ? nNegrita("Gastos por cheque devuelto $100 mas impuestos.")
         ? nNegrita("Autorizo a incluir mis datos las empresas de  morosida")
         ? nNegrita("en caso de constituirme en mora o cheques devueltos.")
         ?
         ? nNegrita("      ------------------------------")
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
         ? nNegrita("Gastos por cheque devuelto $100 mas impuestos.")
         ? nNegrita("Autorizo a incluir mis datos las empresas de  morosida")
         ? nNegrita("en caso de constituirme en mora o cheques devueltos.")
         ?
         ? nNegrita("      ------------------------------")
         ? nNegrita("      Firma, documento y aclaraci¢n.")
         ?
         ? nNegrita("                                                                 "+Str(totcomis,11,2))
         xivains:= totiva
         xivanoins:= totivani
         xtotal:= round(totVenta,2)-round(totcomis+totiva+totivani+trete+tretib,2)
         ?
         ?
         ?
         ? nNegrita("                                             Ret II.BB.")
         ? nNegrita(" "+Str(totVenta,10,2)+" "+Str(TotComis,10,2)+" "+Str(xIvaIns,10,2)+" "+Str(xIvaNoIns,10,2)+" "+Str(tRetIB,8,2)+" "+Str(tRete,8,2)+" "+Str(xTotal,13,2))
      endif
   endif
   Eject
endfor
EndPrint(dPrefijo+alltrim(str(xfactura,8)))

__run("pcl2ps "+getlstarch()+" /datos/pdfs/cotiza/"+dPrefijo+alltrim(str(xfactura,8))+".ps")
__run("pcl2pdf "+getlstarch()+" /datos/pdfs/cotiza/"+dPrefijo+alltrim(Str(xfactura,8))+".pdf")
ferase(getlstarch())

Return

Function pf()
local getlist:= {}
local scr:= savescreen()
local xcomp:= space(15)
local xfactura:= ""
local rta
nRecu(5,5,10,70)
@ 6,6 Say "Comp:" Get xcomp Picture "@!" valid !empty(xcomp) .and. cambioch->(cmpreturn(xcomp,,1,.f.))
read
if lastkey()==13
    mae_cli->(cmpreturn(cambioch->cliente,,1,.f.))
    if cambioch->total<0
		xtipo:= "C"
    else
		xtipo:= "F"
    endif

	if cambioch->fecha==date()
	    if empty(cambioch->fiscal) .or. alltrim(cambioch->fiscal)=="ERROR"
			if fe_conectada()
				rta:= printfe(@xfactura)
			else
				rta:= printfiscal(@xfactura)
			endif
			if empty(xfactura)
		    	error("Error en factura fiscal")
				if !internet_conectado()
					printmutuo(val(substr(xcomp,5)),left(xcomp,4))
				endif
			else
			    cambioch->(nrlock())
		    	cambioch->fiscal:= xfactura
			    cambioch->(dbunlock())
			    cambioch->(dbcommit())
			    printmutuo(val(substr(xcomp,5)),left(xcomp,4))
			    error("Factura "+xfactura,"Emitida")
			endif
	    else
			printfe(cambioch->fiscal)
			error("Factura Fiscal ya impresa",cambioch->fiscal)
			printmutuo(val(substr(xcomp,5)),left(xcomp,4))
	    endif
	else
		printmutuo(val(substr(xcomp,5)),left(xcomp,4))
	endif
endif
restore screen from scr
return

function printmutuo(xfactura,dprefijo)
Local atc:= {"RESP.INSCR.","RESP.NO INSC.","EXENTO","CONS.FINAL","MONOTRIBUTO"}
local _fac:= cambioch->fiscal
if alltrim(_fac)=="ERROR" .or. empty(_fac)
	_fac:= "INT:"+alltrim(cambioch->compr)
endif
StrFec :=Str(Day(cambioch->fecha),2)+' de '+AllTrim(tMes(Month(cambioch->fecha)))+' de '+Str(year(cambioch->fecha),4)+'.'
StartPrint(plaser,1,,"S") //duplex
? nExpande('FACIL S.A.'),nNegrita("CUIT: 30-69429167-4  C¢rdoba, "+strfec)
? nNegrita('Av. Olmos 20 Subsuelo Local "A y B"')
? nNegrita('DESCUENTOS DE DOCUMENTOS, PAGARES, CHEQUES Y/O OTROS VALORES. INT:'+alltrim(cambioch->compr))
? nNegrita("Comision y retenciones en Factura-mutuo nro: ________________") //+alltrim(_fac))
?                                                                               
? padr('Por la presente (el deudor) '+alltrim(cambioch->nombre)+', '+atc[cambioch->tipocont],80,'-')
? padr('CUIT '+cambioch->cuit+', domicilio en '+alltrim(mae_cli->domicilio)+', ',80,'-')
? 'solicita a Facil S.A. (la Empresa), el descuento de los pagares, cheques u otros'
? 'documentos que se detallan a continuaci¢n:'

pvfg:= .t.
mcrn:= mae_cli->(recno())
cheq_ter->(dbsetorder(8)) //ordenado por nrofact
cheq_ter->(dbseek(left(cambioch->compr,12),.f.))
while cheq_ter->(!eof() .and. nrofactura==left(cambioch->compr,12))
    if cheq_ter->fondogar==0
	? "Ch:"+left(cheq_ter->nrocheque,8)+" "+bancos->(cmpreturn(cheq_Ter->codbanco,{|| denombanco},1,.f.))+" Vto:"+dtoc(cheq_ter->vtocheque)+" $"+str(cheq_ter->importe_ch)+" "+if(CHEQ_TER->filacheq==1,"S"," ")+" Firm.: "+Mae_Cli->(CmpReturn(Cheq_Ter->Cli2,{||Nombre},1,.F.))
    else
	if pvfg
    	    pvfg:= .f.
            ? "  Cesion de las facturas que se detallan.-"
            ? "  Factura     Vto           Importe  F.Garantia"
        endif
        ? "  "+left(cheq_ter->nrocheque,8)+"   "+dtoc(cheq_ter->vtocheque)+"  "+str(cheq_ter->importe_ch)+"  "+str(cheq_ter->fondogar)+"   "+if(CHEQ_TER->filacheq==1,"S"," ")+"   "+str(cheq_ter->(importe_ch-Fondogar),10,2)
    endif
    cheq_ter->(dbskip())
enddo
mae_cli->(dbgoto(mcrn))
? 'cuyo importe total asciende a $'+alltrim(str(cambioch->capital,12,2))+' descontados, en los t‚rminos y'
? 'condiciones que se establecen a continuaci¢n:'
setcomp(.t.)
? 
? '1) El deudor garantiza la existencia y legitimidad de los cr‚ditos a cobrar que dieron origen a libramiento y endoso de los'
? '   Documentos Descontados. En particular, el deudor declara que las firmas de los libradores, endosantes y avalistas   (los'
? '   Firmantes) de los documentos descontados son autenticas y que corresponden a quienes estaban facultados para  ello,  as¡'
? '   como que su emisi¢n, endoso y aval, si fuera el caso, responde a una causa legitima y onerosa.'
?
? '2) El deudor garantiza la legitimidad de los Documentos Descontados, declarando juradamente que los mismos, son propios y/o'
? '   productos de operaciones comerciales, garantizando adem s la legitimidad de su tenencia y autenticidad, como as¡ tambi‚n'
? '   que ellos han sido recibidos en pago de las obligaciones vencidas, en todos los casos. El deudor, como sus endosantes se'
? '   constituyen en codeudores de liso, llano y principal pagador de los Documentos Descontados y por lo tanto  solo  quedar '
? '   liberado una vez que Facil S.A. haya efectivamente percibido el importe de los mismos. Conforme a lo expresado,  si  los'
? '   firmantes no cancelaren a su vencimiento cualquiera de los Documentos Descontados, el deudor deber  pagar a Facil  S.A.,'
? '   en el domicilio de este y en horario comercial, el importe de los mismos, o su saldo insoluto, con  mas  sus  intereses,'
? '   dentro de los cinco d¡as corridos de operado su vencimiento, renunciando expresamente  el  Deudor  a  exigir  la  previa'
? '   interpelaci¢n con cualquiera de los firmantes y la previa excusi¢n de sus bienes. Todos los  pagos  deber n  hacerse  en'
? '   efectivo. Los pagos en cheques u otros valores solo se imputaran una vez acreditados. Los pagos ser n  imputados  en  el'
? '   siguiente orden: primero a gastos (si los hubiere), segundo a intereses  y  tercero  a  capital.  Lo  acordado  en  esta'
? '   cl usula en nada obsta el derecho de ejercer, en cualquier momento, las acciones que le asistan  contra  los  firmantes,'
? '   pero en ning£n caso Facil S.A. ser  responsable del resultado de estas acciones. Las  esperas  que  la  empresa  pudiera'
? '   conceder a los firmantes no perjudican el derecho de la empresa contra el avalista de los Documentos  Descontados  (art.'
? '   32/34 del Decreto Ley 5965/63 y art. 55 del Decreto 4776/63). El interes punitorio se establece en el  5%  mensusal  mas'
? '   impuestos cobrados desde la fecha de vencimiento a la de efectivo pago.'
if prow()>55
    eject
endif
?
? '3) FACIL S.A. podr  examinar la documentaci¢n contable y/o pedir documentacion o facturas respaldatorias del Deudor  a  los'
? '   fines de comprobar el cumplimiento de la obligaci¢n que asume en la presente cl usula.'
if prow()>53
    eject
endif
?
? '4) En caso de ejecuci¢n el Deudor renuncia a recusar sin causa y a poner toda excepci¢n que no sea la de pago total  de  la'
? '   obligaci¢n, fundada en documentos suscriptos por un funcionario autorizado de Facil S.A. que as¡ lo acredite. La  demora'
? '   u omisi¢n de la empresa en el ejercicio de cualquiera de sus derechos no ser  interpretada como renuncia a los mismos ni'
? '   como concesi¢n de espera. Cualquier renuncia a los derechos de la empresa o su consentimiento con los actos u  omisiones'
? '   del Deudor y, en general, toda modificaci¢n a los t‚rminos y condiciones de la presente, solo podr n  invocarse  por  el'
? '   deudor cuando hayan sido convenidas por la Empresa en forma expresa y por escrito.'
if prow()>51
    eject
endif
? //51  
? '5) Correr n a cargo del Deudor los impuestos y tasas que graven el descuento. Ser n tambi‚n a cargo del  Deudor  todos  los'
? '   gastos que se originen en la eventual cobranza judicial o extrajudicial de los Documentos  Descontados,  sea  contra  el'
? '   Deudor o los Firmantes, incluy‚ndose en tal concepto los honorarios de los letrados u otros profesionales de la empresa,'
? '   los cables y llamadas telef¢nicas, fotocopias, franqueo, vi ticos de personal y en general todos aquellos que la empresa'
? '   realice con tal motivo.'
? '   En tal motivo, se conviene expresamente que el monto a rembolsar por el Deudor en concepto de gastos y honorarios por la'
? '   tramitaci¢n de exhortos u otras diligencias procesales en extra¤a jurisdicci¢n, ser n efectivamente  incurridos  por  la'
? '   empresa con independencia de la regulaci¢n inferior o superior que practique el tribunal exhortante o exhortado.'
if prow()>56
    eject
endif
? 
? '6) El Deudor declara bajo juramento que las personas que puedan firmar el presente formulario est n debidamente autorizadas'
? '   y su firma compromete a la razon social o persona, al cual se emite la factura de locaci¢n y/o prestaci¢n de  servicios,'
? '   ratificando con su firma por cuenta y orden.'
if prow()>56
    eject
endif
? 
? '7) EL DEUDOR recibe en este acto el importe en efectivo o valores propios de FACIL  SA,  netos  de  comision,  impuestos  y'
? '   retenciones por la suma de $'+str(cambioch->(capital-total),12,2)+' con la comision, impuestos y retenciones,siendo la presente el mas eficaz recibo'
? '   de pago.'
if prow()>56
    eject
endif
?
? '8) El deudor presta conformidad a la cesion de la totalidad de documentos, cheques o  pagares  detallados  al  principio  a'
? '   favor de Facil S.A. o ante persona o ente juridico a quien este endose. Autorizo al acreedor Facil S.A.  a  incluir  mis'
? '   datos personales en caso de incumplimiento ante los organismos de informacion de morosos.'
if prow()>56
    eject
endif
?
? '9) A todos los efectos derivados de la presente, el Deudor constituye domicilio especial en ...............................'
? '   y se somete a la jurisdicci¢n de los Tribunales Ordinarios de la ciudad de C¢rdoba, con exclusi¢n de todo otro  fuero  o'
? '   jurisdicci¢n.'
setcomp(.f.)
if prow()>50
    eject
endif
?
?
? '     FIRMA DEUDOR                         FIRMA CODEUDOR'
?
? '     ACLARACION                           ACLARACION'
?
? '     DNI                                  DNI'
?
? nExpande("POR FACIL S.A.")
eject
EndPrint(dPrefijo+alltrim(str(xfactura,8)),2)

__run("pcl2ps "+getlstarch()+" /datos/pdfs/cotiza/"+dPrefijo+alltrim(str(xfactura,8))+".ps")
__run("pcl2pdf "+getlstarch()+" /datos/pdfs/cotiza/"+dPrefijo+alltrim(Str(xfactura,8))+".pdf")
ferase(getlstarch())

return

function _ctrlcuit()
local scr:= saveScreen()
_cuitcli:= mae_cli->cuit
_condiva:= val(mae_cli->condiva)
xletra:= "A"
_tc:= "I"
do case
case _condiva==1
	_tc:= "I"
	xletra:= "A"
case _condiva==2
	_tc:= "I"
	xletra:= "A"
case _condiva==3
	_tc:= "E"
	xletra:= "B"
case _condiva==4
	_tc:= "C"
	xletra:= "B"
case _condiva==5
	_tc:= "M"
	xletra:= "A" //antes era B monotributo cambiado en 6 de julio de 2021
end case

while .t.
    nrecu(4,5,10,70)
	@ 5,6 Say "Cliente: "+str(mae_cli->codigo)+" "+mae_cli->nombre
    @ 6,6 Say "CUIT:" get _cuitcli Picture "99-99999999-9" valid !empty(_cuitcli)
    @ 7,6 Say "Letra:" Get xletra Picture "!" valid xletra$"AB"
    @ 8,6 Say "Tipo Contribuyente: [I/E/M/C]" get _tc picture "!" valid if(xletra=="A",_tc$"IM",_tc$"EC") 
    Read
    if lastkey()==27
		loop
    endif
	if lastkey()==13
		do case
		case _tc=="I"
			_condiva:= 1
		case _tc=="E"
			_condiva:= 3
		case _tc=="M"
			_condiva:= 5
		case _tc=="C"
			_condiva:= 4
		end case
		//actualizo mae_cli
		mae_cli->(nrlock())
		mae_cli->cuit:= _cuitcli
		mae_cli->condiva:= str(_condiva,1)
		mae_cli->(dbunlock())
		mae_cli->(dbcommit())
	endif
    exit
enddo
restore screen from scr
return xletra

Function PrintFE(xFactura,xDetalle,xcron)
local xivains:= xivanoins:= xtotal:= 0
local cmd:= ""
local xsigno:= 1
Local atc:= {"I","N","E","C","M"}
local xletra:= left(cambioch->compr,1)
local xtc:= 0
local xneto:= 0
local rc:= chr(10)
local buff:= "<?php"+rc
local dbuff := "$deta = array ("+rc
local datc:= {"RESP.INSCR.","RESP.NO INSC.","EXENTO","CONS.FINAL","MONOTRIBUTO"}

trete:= cambioch->rete
tretib:= cambioch->retib

esnc:= cambioch->total<0

//comando para los datos del cliente
xdoc:= alltrim(strtran(strtran(cambioch->cuit,"-","")," ",""))
_cuitcli:= cambioch->cuit

xtd:= "C"
xtc:= cambioch->tipocont
if empty(xtc)
    if xletra=="A"
		xtc:= 1
    else
		xtc:= 5
    endif
endif
do case
case xtc==1
    _tc:= "I"
case xtc==3
    _tc:= "E"
case xtc==5
    _tc:= "M"
otherwise
    _tc:= "C"
endcase

mae_cli->(cmpreturn(cambioch->cliente,,1,.f.))

buff += "$dni = '"+xdoc+"';"+rc
_nomb:= alltrim(str(cambioch->cliente))+"-"+alltrim(cambioch->nombre)
buff += "$nombre = '"+_nomb+"';"+rc

buff += "$tipocont = '"+datc[xtc]+"';"+rc

xdomicilio:= alltrim(mae_cli->domicilio)
buff += "$domicilio = '"+xdomicilio+"';"+rc

buff += "$fecha = '"+dtoc(nFecha)+"';"+rc

if esnc
    buff += "$tipo = 'NOTA CREDITO';"+rc
    signo:= -1
else
    buff += "$tipo = 'FACTURA';"+rc
    signo:= 1
endif

_comp_int:= comp_int(cambioch->compr,.f.)

buff += "$ret_iibb = "+alltrim(str(tretib))+";"
buff += "$ret_gan = "+alltrim(str(trete))+";"

buff += "$escotiza = 'S';"
buff += "$enconcepto = 'CESION DE VALORES';"
buff += "$recibo2 = '"+_comp_int+" - "+alltrim(mae_cli->obsche)+"';"+rc

buff += "$descontar = '"+alltrim(str(cambioch->capital*xsigno,15,2))+"';"+rc
buff += "$pagar = '"+alltrim(str(cambioch->(capital-total)*xsigno,15,2))+"';"+rc

xneto:= cambioch->neto*xsigno
_as:= "COMISION COBRADA"
dbuff += '"'+_as+'" => "'+alltrim(str(xneto,14,2))+'",'+rc

if trete<>0
    _as:= "RETENCION SICORE GANANCIA"
    dbuff += '"'+_as+'" => "'+alltrim(str(trete*xsigno,14,2))+'",'+rc
endif
if tretib<>0
    _as:= "RET. II.BB. AG.RET. 40000379"
    dbuff += '"'+_as+'" => "'+alltrim(str(tretib*xsigno,14,2))+'",'+rc
endif

xtotal:= cambioch->capital*xsigno

if xdetalle<>nil
    //imprimo detalle
    lc:= mlcount(xdetalle,50)
    for iii:= 1 to lc
		xlin:= memoline(xdetalle,50,iii)
		if empty(xlin)
			xlin:= "."
		endif
		_as:= xlin
		dbuff += '"'+_as+'" => "",'+rc
    endfor
endif

if xtotal==0
    _as:= "AJUSTE 1 CENTAVO"
    dbuff += '"'+_as+'" => "0.01",'+rc
    xtotal:= 0.01
endif

dbuff += ");"+rc

buff += dbuff

buff += "$total = '$"+alltrim(str(xtotal))+"';"+rc

r1:= r2:= r3:= ""
GetNumLet(xtotal,2,75,75,75,'*',@r1,@r2,@r3,'')
buff += "$pesos1 = '$"+alltrim(r1)+"';"+rc
buff += "$pesos2 = '$"+alltrim(r2)+"';"+rc
buff += "$pesos3 = '$"+alltrim(r3)+"';"+rc

_tneto:= round(xneto,2)

_tiva:= round(_tneto*.21,2)

_texento:= cambioch->capital-(_tiva+_tneto) //10/12/2019 ahora facturo el total.. antes 0 solo facturo las comisiones

buff += "$neto = '"+str(_tneto,15,2)+"';"+rc
buff += "$iva = '"+str(_tiva,15,2)+"';"+rc
buff += "$exento = '"+str(_texento,15,2)+"';"+rc
buff += "$totalcotiza = '"+str(_tneto+_tiva+_texento,15,2)+"';"+rc

_letra:= xletra
_cuit:= '30694291674'
_pvta:= '0011' //cotiza
_provrec:= 86
if !esnc
    if xletra=="A"
		_tipocomp:= '01'
    else
		_tipocomp:= '06'
    endif 
else
    if xletra=="A"
		_tipocomp:= '03'
    else
		_tipocomp:= '08'
    endif
endif

_dni:= xdoc
_tipodoc:= '80' //cuit
_interno:= alltrim(cambioch->compr)

do case
   case xtc==1
      _condIvaRecep:= '1'
   case xtc==5
      _condIvaRecep:= '6'
   case xtc==3
      _condIvaRecep:= '4'
   case xtc==4
      _condIvaRecep:= '5'      
   otherwise
      _condIvaRecep:= '1'
endcase

if xfactura==nil .or. empty(xfactura) .or. alltrim(xfactura)=="ERROR"
	if internet_conectado()
	   bloqueafe()
    	__run('php -f /srv/sistema/fe/fe.php '+_pvta+' '+_tipocomp+' '+_tipodoc+' '+_dni+' '+alltrim(str(_tneto,13,2))+' '+alltrim(str(_tiva,13,2))+' '+alltrim(str(_texento,13,2))+' '+_interno+' 0 0 0 '+_condIvaRecep)
	   desbloqueafe()
    	reimpre:= .f.
	else
		reimpre:= .t.
	endif
else
    reimpre:= .t.
endif

xfactura:= ""

if internet_conectado()
	//esperar respuesta
	_arch:= "/srv/sistema/fe/"+_interno+".fe"
	while !file(_arch)
	enddo
	inkey(1)
	//leer respuesta

	_ferta:= memoread(_arch)
	_resultado:= leerfe(_ferta,"Resultado")
	_code:= leerfe(_ferta,"Code")
	_msg:= leerfe(_ferta,"Msg")
else
	_resultado:= nil
endif
rta:= .f.

if _resultado<>nil
   if _resultado=="A"
		_Cuit:= leerfe(_ferta,"Cuit")
		_CAE:= leerfe(_ferta,"CAE")
		_CAEFchVto:= leerfe(_ferta,"CAEFchVto")
		_FchProceso:= leerfe(_ferta,"FchProceso")
		_Fch:= substr(_FchProceso,1,4)+"-"+substr(_FchProceso,5,2)+"-"+substr(_FchProceso,7,2)
		_FchProceso:= substr(_FchProceso,7,2)+"/"+substr(_FchProceso,5,2)+"/"+substr(_FchProceso,1,4)+" "+substr(_FchProceso,9,2)+":"+substr(_FchProceso,11,2)+":"+substr(_FchProceso,13,2)

		_CbteDesde:= leerfe(_ferta,"CbteDesde")
		_codbar:= codbar(_cuit,_tipocomp,_pvta,_cae,_caefchvto)
		_rec:= _letra+_pvta+"-"+strzero(val(_CbteDesde),8)

		buff += "$qfecha = '"+_Fch+"';"+rc //aaaa-mm-dd
		buff += "$qpv = "+alltrim(str(val(_pvta)))+";"+rc  //numero
		buff += "$qtc = "+alltrim(str(val(_tipocomp)))+";"+rc //numero
		buff += "$qnro = "+alltrim(str(val(_cbtedesde)))+";"+rc //numero
		buff += "$qtotal = "+alltrim(str(_tneto+_tiva+_texento,15,2))+";"+rc
		buff += "$qcont = "+_tipodoc+";"+rc

		buff += "$recibo = '"+_rec+"';"+rc
		buff += "$codbar = '"+_codbar+"';"+rc
		buff += "$cae = '"+_cae+"';"+rc
		buff += "$vtocae = '"+_caefchvto+"';"+rc

        if !reimpre
		    librovta->(ndbappend())
		    librovta->REF:= "COT"
		    librovta->COMPROB:= cambioch->compr
		    librovta->id:= 0
		    librovta->fecha:= ctod(left(_FchProceso,10))
		    librovta->hora:= substr(_FchPRoceso,12)
		    if esnc
				librovta->tipo:= "C"
				librovta->factura:= lower(_rec)
				librovta->imputadoa:= "" //??
				__signo:= -1
		    else
				librovta->tipo:= "F"
				librovta->factura:= _rec
				__signo:= 1
		    endif
		    librovta->letra:= _letra
		    librovta->nombre:= _nomb
		    librovta->cuit:= _dni
		    librovta->tc:= _tc //I insc M monto C cf E exento
		    librovta->td:= xtd //C cuit 2 dni
		    librovta->domicilio:= xDomicilio
		    librovta->neto0:= _texento*__signo
		    librovta->neto21:= _tneto*__signo
		    librovta->iva21:= _tiva*__signo
		    librovta->cae:= _cae
		    librovta->caevto:= _caefchvto
		    librovta->fechaproc:= _FchProceso
		    librovta->codbar:= _codbar
		    librovta->(dbunlock())
		    librovta->(dbcommit())

		    cambioch->(nrlock())
		    if esnc
				cambioch->NC:= lower(_rec)
				cambioch->NCCAE:= _cae
				cambioch->NCFECHAPRO:= _FchProceso
				cambioch->NCCAEVTO:= _CAEFchVto
				cambioch->NCCODBAR:= _codbar
		    else
				cambioch->FISCAL:= _rec
				cambioch->CAE:= _cae
				cambioch->FECHAPROC:= _FchProceso
				cambioch->CAEVTO:= _CAEFchVto
				cambioch->CODBAR:= _codbar
				cambioch->FENETO:= _tneto
				cambioch->FEIVA:= _tiva
				cambioch->FEEXENTO:= _texento
		    endif
		    cambioch->(dbunlock())
		    cambioch->(dbcommit())
        endif
		rta:= .t.
   else
		rta:= .t.
		_rec:= "P"+_pvta+"-"+strzero(actrecurso(_provrec),8) //24/06/2020
		buff += "$recibo = '"+_rec+"';"+rc
	    cambioch->(nrlock())
	    if esnc
			cambioch->NC:= lower(_rec)
	    else
			cambioch->FISCAL:= _rec
	    endif
	    cambioch->(dbunlock())
	    cambioch->(dbcommit())
		if xcron==nil .or. !xcron
			Error(_resultado,_code,_msg)
		endif
   endif
else
	rta:= .t.
	_rec:= "P"+_pvta+"-"+strzero(actrecurso(_provrec),8) //24/06/2020
	buff += "$recibo = '"+_rec+"';"+rc
   cambioch->(nrlock())
   if esnc
	   cambioch->NC:= lower(_rec)
   else
		cambioch->FISCAL:= _rec
   endif
   cambioch->(dbunlock())
   cambioch->(dbcommit())

	if xcron==nil .or. !xcron
	   Error("No se pudo facturar")
	endif
endif

if !rta
    //_rec:= "" //16/06/2020
	if empty(cambioch->fiscal)
	   cambioch->(nrlock())
    	cambioch->fiscal:= "ERROR"
	   cambioch->(dbunlock())
    	cambioch->(dbcommit())
	endif
endif

buff += "?>"

if empty(_rec)
    fh:= fcreate('/srv/sistema/fe/'+dtos(date())+strtran(time(),":","")+'.php')
else
    ferase('/srv/sistema/fe/'+alltrim(_rec)+'.php')
    fh:= fcreate('/srv/sistema/fe/'+alltrim(_rec)+'.php')
endif
fwrite(fh,buff)
fclose(fh)

if rta

	xfactura:= _rec

   __run('php -f /srv/sistema/fe/recibolargo.php '+alltrim(_rec)+'.php')
	hb_idlesleep(3)
   __run('lp -d '+pLaser+' -n 3 -t '+alltrim(_rec)+' /srv/sistema/fe/'+alltrim(_rec)+'.pdf')
	if xcron==nil .or. !xcron
	   Error("Buscar la factura en la impresora",pLaser)
		__run('evince'+' /srv/sistema/fe/'+alltrim(_rec)+'.pdf')
	endif

endif

return rta

Function printFiscal(xFactura,xdetalle)
local xivains:= xivanoins:= xtotal:= 0
local cmd:= ""
local xsigno:= 1
Local atc:= {"I","N","E","C","M"}
local xletra:= left(cambioch->compr,1)
local xtc:= 0
local xneto:= 0

trete:= cambioch->rete
tretib:= cambioch->retib

//comando para los datos del cliente
xdoc:= alltrim(strtran(strtran(cambioch->cuit,"-","")," ",""))
xtd:= "C"
xtc:= cambioch->tipocont
if empty(xtc)
    if xletra=="A"
		xtc:= 1
    else
		xtc:= 4
    endif
endif
mae_cli->(cmpreturn(cambioch->cliente,,1,.f.))

cmd+= ifcmd({"b",alltrim(str(cambioch->cliente))+"-"+alltrim(cambioch->nombre),xdoc,aTC[xtc],xtd,alltrim(mae_cli->Domicilio)})

//es factura
if xtipo<>nil
    if xtipo=="C"
		//es nota de credito
        xsigno:= -1
		cmd+= ifcmd({"?",if(xletra=="A","R","S"),"S",""})
    else
		cmd+= ifcmd({"@",xletra,"S"})
    endif
else
    cmd+= ifcmd({"@",xletra,"S"})
endif

cmd+= ifcmd({"A",cambioch->compr+" - "+alltrim(mae_cli->obsche),"0"})
doble:= chr(244)
cmd+= ifcmd({"A",doble+"DESC.:"+alltrim(str(cambioch->capital)),"0"})
cmd+= ifcmd({"A",doble+"PAG.:"+alltrim(str(cambioch->(capital-total),14,2)),"0"})
cmd+= ifcmd({"A",".","0"})

if trete<>0
    cmd+= ifcmd({"B","RETENCION SICORE GANANCIA","1.000",alltrim(str(trete,12,2)),"0.00","M","0.00","0","B"})
endif
if tretib<>0
    cmd+= ifcmd({"B","RET. II.BB AG.RET. 40000379","1.000",alltrim(str(tretib,12,2)),"0.00","M","0.00","0","B"})
endif
//if xletra=="A"
    xneto:= cambioch->neto
//else
//    xneto:= cambioch->(neto+ivains)
//endif

xtotal:= cambioch->capital

//cambioch->total //cambioch->(neto+ivains+rete+retib)

cmd+= ifcmd({"B","COMISION LIQUIDACION DE MUTUO: "+cambioch->compr,"1.000",alltrim(str(xneto,12,2)),"21.00","M","0.00","0","B"})
cmd+= ifcmd({"B","CAPITAL","1.000",alltrim(str(cambioch->(capital-total),14,2)),"0.00","M","0.00","0","B"})

if xdetalle<>nil
    //imprimo detalle
    lc:= mlcount(xdetalle,50)
    for iii:= 1 to lc
	xlin:= memoline(xdetalle,50,iii)
	if empty(xlin)
	    xlin:= "."
	endif
	if str(iii,2)$"^ 4^ 8^12^16^" .or. iii==lc
	    cmd+= ifcmd({"B",xlin,"1.000","0.00","00.00","M","0.00","0","B"})
	else
  	    cmd+= ifcmd({"A",xlin,"0"})
	endif
    endfor
endif

if xtotal==0
    cmd+= ifcmd({"B","AJUSTE 1 CENTAVO","1.000","0.01","00.00","M","0.00","0","B"})
    xtotal:= 0.01
endif
cmd+= ifcmd({"D","Su Pago",alltrim(str(xtotal,12,2)),"T","0"})
cmd+= ifcmd({"E","3"})

xfactura:= ""
rta:= sndcmd(cmd,"COT",cambioch->compr,@xfactura)

Return rta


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

function validmail(x)
   if empty(x)
      return .t.
   else
      x:= alltrim(x)
      if " "$x
         return .f.
      else
         xposarroba:= at("@",x)
         if xposarroba<=1 //si no tengo arroba o comieza con arroba error
            return .f.
         endif         
         xpospunto:= at(".",substr(x,xposarroba+1))
         if xpospunto<=1 //si no tengo un punto despues del arroba o si el punto esta justo despues del arroba error
            return .f.
         endif         
         if Right(x,1)=="." //no puede terminar con un .
            return.f.
         endif
         if at("@",substr(x,xposarroba+1))>0 //no puedo tener 2 arrobas
            return .f.
         endif
      endif
   endif
return .t.

Function limit(xmodo)
local scr:= saveScreen()
local sen:= .f.
local getlist:= {}
CondicionIva:={"1-RESP. INSC.",;
               "2-RESP. NO INSC.",;
               "3-EXENTO",;
               "4-CONS.FINAL",;
               "5-MONOTRIBUTO"}
nRecu(5,5,18,120)
if cliente <> 0 .and. mae_cli->(cmpreturn(cotaux->cliente,,1,.f.))
   xdni1:= mae_cli->dni
   xcuit1:= mae_cli->cuit
   xingbru1:= mae_cli->ingbru
   xcondiva1:= val(mae_cli->condiva)
   lim1:= mae_cli->limiteche
   obs1:= mae_cli->obsche
   xDomi1:= mae_cli->Domicilio
   xMail:= mae_cli->mail
   xRS1:= mae_cli->nombre
   esvip1:= mae_cli->vip
   xpass1:= mae_cli->password
   if xmodo
      @ 6,6 Say "Lim. de cheq de "+alltrim(mae_cli->nombre)+":" get lim1 picture "99999999999.99" when essupervisor
      @ 7,6 Say "Razon Social:" Get xRS1 Picture "@!" valid !empty(xRS1)
      @ 8,6 Say "Domicilio:" Get xDomi1 Picture "@!" valid !empty(xDomi1)
      @ 8,60 Say "Mail:" Get xMail valid empty(xMail) .or. validMail(xMail)
      @ 9,6 Say "Obs:" Get obs1 Picture "@!"
      @10,6 Say "DNI:" Get xdni1 Picture "99999999" valid xdni1 >= 0
      @10,30 Say "CUIT:" Get xcuit1 Picture "99-99999999-9" 
      @10,52 Say "II.BB.:" Get xingbru1 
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
   xingbru2:= mae_cli->ingbru
   lim2:= mae_cli->limiteche
   obs2:= mae_cli->obsche
   xDomi2:= mae_cli->Domicilio
   xMail2:= mae_cli->mail
   xRS2:= mae_cli->nombre
   esvip2:= mae_cli->vip
   xpass2:= mae_cli->password
   if xmodo
      @12,6 Say "Lim. de cheq de "+alltrim(mae_cli->nombre)+":" get lim2 picture "99999999999.99" when essupervisor
      @13,6 Say "Razon Social:" Get xRS2 Picture "@!" valid !empty(xRS2)
      @14,6 Say "Domicilio:" Get xDomi2 Picture "@!" valid !empty(xDomi2)
      @14,60 Say "Mail:" Get xMail2 valid empty(xMail2) .or. validMail(xMail2)
      @15,6 Say "Obs:" Get obs2 Picture "@!"
      @16,6 Say "DNI:" Get xdni2 Picture "99999999" valid xdni2 >= 0
      @16,30 Say "CUIT:" Get xcuit2 Picture "99-99999999-9"
      @16,52 Say "II.BB.:" Get xingbru2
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
            mae_cli->ingbru:= xingbru1
	         mae_cli->dni:= xdni1
            mae_cli->domicilio:= xdomi1
            mae_cli->mail:= xMail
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
            mae_cli->ingbru:= xingbru2
	         mae_cli->dni:= xdni2
            mae_cli->domicilio:= xdomi2
            mae_cli->mail:= xMail2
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
   ? "-------------------------------------------------------------------------------------"
   ? "                                                   CHEQUES        CHEQUES            "
   ? "N|     CLIENTE                                   SIN ENTRAR    EN ESTA CARGA    TOTAL"
   ? "-------------------------------------------------------------------------------------"
   SetComp(.f.)
endif
return



Function tituingre(h)
if h==1 .or. prow()>60
   if h>1
      eject
   endif
   ? "Listado de cheques ya egresados:",date(),"              Hoja",str(h++,3)
   ? "-------------------------------------------------------------------------------------"
   SetComp(.t.)
   ? "CHEQUE N|  BANCO               VENCIM.   IMPORTE   EGRESO  DEPOSITO EN                    OBS."
//    1234567890 123 123456789012345 12345678 56789012 12345678  123 123456789012345
   SetComp(.f.)
   ? "-------------------------------------------------------------------------------------"
endif
return

function ayubco(codbanco)
if empty(codbanco)
   Ayuda2("CODIGO  NOMBRE             ","CODBANCO+'|'+DENOMBANCO","CODBANCO","BANCOS",{{"Nombre:",2},{"Codigo:",1}})
   return .f.
else
   return bancos->(cmpreturn(codbanco,,1,.f.))
endif

Function validv(x)
local rta:= .t.
local aux:= strzero(val(strtran(x,"-","")),12,0)
local i
local pond:= {7,1,3,9,7,1,3,9,7,1,3}
local xsuma:= 0
//controlar si todos los digitos estan completos.
if strtran(x," ","")<>x
    Error("numero incompleto")
    rta:= .f.
else
    for i:= 1 to 11
	xsuma+= val(substr(aux,i,1))*pond[i]
    endfor
    xsuma:= val(right(str(xsuma,5),1))
    xsuma:= right(str(10-xsuma,5),1)
    if xsuma<>right(aux,1)
	Error("Error en digito verificador")
        rta:= .f.
    endif
endif
return rta


function valicheq(nro,cod)
local rta:= .t.
Local rn:= recno()
if !empty(nro) //.and. !empty(cod)
   cheq_ter->(dbSetOrder(2))
   if cheq_ter->(dbseek(nro,.f.))
      Error("Cheque ya registrado")
      rta:= .f.
   endif
   cheq_Ter->(dbSetOrder(1))
else
   rta:= .f.
endif
if rta
    /*
    //controlar digito verificador
    rta:= validv(nro)
    */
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
      ? "-------------------------------------------------------------------------------------"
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
   ? "--------------------------------------------------------------------------"
   ? "                                                   CHEQUES        CHEQUES "
   ? "N|     CLIENTE                                     VENCIDOS       A VENCER"
   ? "--------------------------------------------------------------------------"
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
      ? "-------------------------------------------------------------------------------------"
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
@ 6,6 Say "Fecha:" get nfecha valid nfecha>=date()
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

Function CambiaCli()
local rn:= recno()
local xcli
dbgotop()
xcli:= cliente
dbskip()
while !eof()
    if !empty(cliente) .and. cliente<>xcli
	field->cliente:= xcli
    endif
    dbskip()
enddo
dbgoto(rn)
Return .t.

Function WCheq()
local xaux
local rta:= .t.
if recno()>1
   rta:= .f.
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
Return rta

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
local xcli:= 0
xmail:= confirm("Informe",{"por pantalla","por mail"})==2
if xmail
   vBody:= ""
   vBody+= "Fecha de operacion: "+dtoc(nFecha)+"<br>"
   vBody+= '<TABLE BORDER="1"><TR>'   
   vBody+= '<TH>IMPORTE</TH><TH>VENCIM.</TH><TH>TASA MENSUAL</TH><TH>GASTOS</TH><TH>DIAS</TH><TH>NETO</TH><TH>DIFERENCIA</TH></TR>'
else
   StartPrn(.f.,1)
   ? "Fecha de operacion:",nFecha
   ? "     IMPORTE  VENCIM. TASA MENSUAL       GASTOS    DIAS         NETO   DIFERENCIA"
   // 123456789012 12345678 123456789012 123456789012 1234567 123456789012 123456789012
endif
dbgotop()
While !Eof()
   if !empty(importe) .and. !empty(fecvenc)
		if xcli==0
			xCli:= Cliente
			mae_cli->(cmpreturn(xCli,,1,.f.))
		endif

      if xmail
         vBody+= "<TR>"
         vBody+= "<TD>"+str(importe)+"</TD>"
         vBody+= "<TD>"+dtoc(fecvenc)+"</TD>"
         vBody+= "<TD>"+str(tasa)+"</TD>"
         vBody+= "<TD>"+str(gastos,12,2)+"</TD>"
         vBody+= "<TD>"+str(xdias(),7)+"</TD>"
         vBody+= "<TD>"+str(neto(),12,2)+"</TD>"
         vBody+= "<TD>"+str(dif(),12,2)+"</TD>"
         vBody+= "</TR>"
      else
         ? importe,fecvenc,tasa,Str(gastos,12,2),Str(xdias(),7),Str(neto(),12,2),str(dif(),12,2)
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
   vBody+= "<TD>"+str(tot2,12,2)+"</TD>"
   vBody+= "<TD></TD>"
   vBody+= "<TD>"+str(tot3,12,2)+"</TD>"
   vBody+= "<TD>"+str(tot4,12,2)+"</TD>"
   vBody+= "</TR>"
   xmail:= ''
   _mail	:= '/usr/bin/thunderbird '
   memowrit(alltrim(getenv('HOME'))+'/tmp/cotiza.html',vBody)
   __run(_mail+' -compose to='+alltrim(xMail)+',subject=Cotizacion,body=ver Archivo cotizacion,attachment=file:///'+alltrim(getenv('HOME'))+'/tmp/cotiza.html')
else
   ? str(tot1,12,2),space(8),space(12),str(tot2,12,2),space(7),str(tot3,12,2),str(tot4,12,2)

	tipoiva:= val(mae_cli->CondIva)
	if tipoiva==0
		tipoiva:= 1
	endif
	if tipoiva<=2
		dPrefijo:= "A-1-"
	else
		dPrefijo:= "B-1-"
	endif

   
	totingbru:= 0
	_alic:= 0
	totcomis:= round(tot4,2) //2/7/2019 agregado
	totiva:= round(totcomis*nII(),2)
   if internet_conectado()
      if totComis>3000 .and. !iibbexento(@_alic) //antes 1000 5/6/2019
         totingbru:= round((totComis-3000)*_alic,2) //antes 0.035 ahora se saca de alic.dbf
      endif
   endif
	totrete:= 0
	/* 22/09/2021 pedido por contador
	if totComis>paramret->basrg_coti .and. left(dPrefijo,1)=="A" //1200
		totrete:= round((totComis-paramret->basrg_coti)*paramret->porrg_coti,2) //0.06
		if totrete<paramret->minrg_coti
			totrete:= 0
		endif
	endif     
	*/
   if internet_conectado()
      if totComis>paramret->basrg_coti .and. left(dPrefijo,1)=="A" //1200
         if tipoiva<=2
            //totrete:= round((totComis-paramret->basrg_coti)*paramret->porrg_coti,2) //0.06
            totrete:= round(totComis*paramret->porrg_coti,2) //0.06
         else
            //if tipoiva==5 //monotrib                     
            //   totrete:= round((totComis-paramret->basrg_coti)*paramret->porrg_comt,2) //0.28
            //else
               totrete:= 0
            //endif
         endif
         if totrete<paramret->minrg_coti
            totrete:= 0
         endif
      endif
   endif

  
	? " IVA: ",str(totiva,14,2)
	? "IIBB: ",str(totingbru,14,2)
	? "RET.: ",str(totrete,14,2)
	? "Total:",str(totcomis+totiva+totingbru+totrete,14,2)
   
   Eject
   EndPrn(,,,,,,.t.)
endif   
dbgoto(rr)
Return
///////////

Function AyuCliCarga(x,TITU,Fila,Columna,Modo)
local rta:= AyuCli(@x)
local aRegObs:= {}
local cLin
local xcantch
local xcant2
local auxrn
local i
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
//las alertas se muestran una sola vez por persona en cada carga (cliente o librador)
if rta .and. aScan(aAlertados,x)==0
   aAdd(aAlertados,x)
   if !empty(mae_cli->obsche)
      Clear TypeAhead
      Error("Atencion:",alltrim(mae_cli->obsche))
   endif
   if buscaemp(mae_cli->nombre,mae_cli->codigo)
      Error("Atencion cliente con problemas",alltrim(quiebras->rs),dtoc(quiebras->fecha))
   endif
   if buscauif(mae_cli->nombre,mae_cli->codigo)
      Error("Atencion cliente con problemas UIF",alltrim(uif->nombre),uif->(str(dni)+' '+str(cuit)))
   endif
   Keyboard(Chr(0))
   Clear TypeAhead
   ControlDevuelto(x,mae_cli->dni)
   //cheques observados no vistos (como cliente y como librador)
   chobs:= {}
   chreg:= {}
   cheq_ter->(dbsetorder(1)) //str(cliente,8)
   cheq_ter->(dbseek(str(x,8),.f.))
   while cheq_ter->(!eof() .and. cliente==x)
      aAdd(aRegObs,cheq_ter->(recno()))
      cheq_ter->(dbskip())
   enddo
   cheq_ter->(dbsetorder(7)) //str(cli2)
   cheq_ter->(dbseek(str(x,8),.f.))
   while cheq_ter->(!eof() .and. cli2==x)
      if aScan(aRegObs,cheq_ter->(recno()))==0
         aAdd(aRegObs,cheq_ter->(recno()))
      endif
      cheq_ter->(dbskip())
   enddo
   for i:= 1 to len(aRegObs)
      cheq_ter->(dbgoto(aRegObs[i]))
      If !empty(cheq_ter->observ) .and. !cheq_ter->visto
         _chts:= chtstatus()
         if str(_chts,1)$"124"
            //solo cartera, transito y devueltos sin recuperar (igual que egj)
            cLin:= cheq_ter->("Ch."+NroCheque+" $"+str(importe_ch,10,2)+" "+dtoc(vtocheque)+" "+observ)
            aAdd(chobs,cLin)
            aAdd(chreg,cheq_ter->(recno()))
         endif
      endif
   endfor
   if len(chobs)>0
      Keyboard(Chr(0))
      Clear TypeAhead
      aSel:= nPickLst(chobs,5,5)
      if len(aSel)>0
         for i:= 1 to len(aSel)
            cheq_ter->(dbGoto(chReg[aSel[i]]))
            cheq_ter->(nrlock())
            cheq_ter->visto:= .t.
         endfor
         cheq_ter->(dbunlockall())
         cheq_ter->(dbcommitall())
      endif
   endif
endif
//aviso de cantidad de cheques del librador: se evalua en cada fila hasta que
//se alcanza el limite y a partir de ahi no se repite para esa persona
If Modo=1 .and. rta .and. aScan(aAviso8,x)==0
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
      aAdd(aAviso8,x)
      Keyboard(Chr(0))
      Clear TypeAhead
      infofin->(dbsetorder(1))
      infofin->(dbseek(str(x,8),.f.,.t.))
      Error("El librador tiene "+alltrim(str(xcantch,10))+" cheques en cartera",alltrim(str(xcant2,10))+" en esta carga","El ultimo informe se solicito el "+dtoc(infofin->fecha))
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
   if Ayuda2("DNI    APELIDO Y NOMBRE(S)","STR(CODIGO)+'|'+NOMBRE",,"MAE_CLI",{{"NOMBRE:",2},{"DNI...:",1}})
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
"6 - Certificado de Migracion";
}
xtipodoc:= Confirm("Tipos de Doc.",aTipos,3,42,"M",,xtipodoc)
return rangos(xtipodoc,1,6)

Function ayuBarrio2(X)

if empty(x)
   if ayuda2("CODIGO BARRIO","Str(CODIGO)+'|'+DESCRIP",,"BARRIOS",{{"Nombre:",2},{"Codigo:",1}})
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

Function buscauif(e,x)
//retorna si una empresa esta con problemas o no en uif
local xpos
local rta
if !empty(e)
   xpos:= aScan(aUIF,{|z| z[1]==x })
   if xpos==0
      if uif->(cmpreturn(e,,3,.f.))
         rta:= .t.
      else
         //empresa no encontrada
         //filtar mostrar similares
         rta:= filtrouif(e) //filtroemp
      endif
      aAdd(aUIF,{x,uif->(recno()),rta})
      return rta
   else
      uif->(dbGoto(aUIF[xpos,2]))
      return aUIF[xpos,3]
   endif
endif
return .f.

Function filtrouif(e)
local aW:= {}
local xe:= alltrim(e)
local xx:= ""
local xp
local xcount
local ca:= select()
local rta

mendesde("controlando empresas en UIF",e)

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

Select uif
dbgotop()
Set Filter To  matchemp3(aw)>70
dbgotop()

count to xcount

go top

if xcount == 0
   rta:= .f.
else
   if xcount == 1
      rta:= .t.
   else
      if ayuda2("NOMBRE                       CUIT     DNI","NOMBRE+'|'+STR(CUIT)+'|'+STR(DNI)",,"UIF",{{"Nombre:",3},{"DNI...:",1},{"CUIT..:",2}})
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
      if ayuda2("RAZON SOCIAL","RS+'|'+DTOC(FECHA)",,"QUIEBRAS",{{"Nombre:",1},{"Carga.:",1}})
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
   if ayuda2("RAZON SOCIAL","RS+'|'+DTOC(FECHA)",,"QUIEBRAS",{{"Nombre:",1},{"Carga.:",1}})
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

Function matchemp3(aw)
local rta:= 0
For i:= 1 to len(aw)
   if aw[i]$nombre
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
xingbru:= mae_cli->ingbru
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
@ 2,60 Say "ERROR EN INFO: (SNX)" Get xErrorInfo Picture "!" valid xErrorInfo$"SNX"
@ 3,60 Say "CHEQUES DEV..:" Get xCheqDev Picture "!" valid xCheqDev$"SN"
@ 4,2 Say "DOMICILIO:" get xdireccion Picture "@!" valid !empty(xdireccion)
@ 5,2 Say "CUIT/CUIL:" get xcuit Picture "99-99999999-9" valid !empty(xcuit)
@ 5,30 Say "INICIO ACTIVIDAD:" get xiniact
@ 5,60 Say "II.BB:" get xingbru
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
         ninfo:= ActRecurso(75)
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
      infofin->ingbru:= xingbru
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
      mae_cli->ingbru:= xingbru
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
ninfo:= ActRecurso(75)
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
? nExpande("Facil S.A.")
? nNegrita("Prestamos personales")
? "---------------------------------------------------------------------------"
? nComprime("Av. Olmos 20 S.S. - Cordoba - 351-5551330"),"              ",nNegrita(dtoc(mydate())+"   N:"+strzero(nInfo,8))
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
	  if !empty(entgj->cancelado)
	     rta:= 7	     
	     if empty(fegr)
	        fegr:= entgj->cancelado
	     endif
	     //recuperado por cancelacion de la cuenta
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
