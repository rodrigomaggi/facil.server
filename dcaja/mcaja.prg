#include "error.ch"
#INCLUDE "inkey.ch"
#INCLUDE "print.ch"
#include "button.ch"   // Menu definitions
//#include "ord.ch"
//#include "set.ch"
//#include "ads.ch"


Procedure main(param1)
Local Op:=0
Local oInfo

////////////
Local __scr:= savescreen()
Local xxx:= '                           '
Local aResult:= {}
Local oResult:= {}
Local t
Local oM
Local ltc
Local m
Local oSM
Local lmc
Local sm
Local mmm
Local aR:= {}
Local oR:= {}
Local smmm

cls

tirap:= {}
_lstVal:= 0
_strVal:= ""
_curVal:= 0
_lstOper:= " "
_Deci:= 2

Carred(.f.)
// Allow mouse actions to take place
SET( _SET_EVENTMASK, INKEY_ALL )
// Make the mouse cursor visible
msetcursor(.T.)

StrFec :=Str(Day(Date()),2)+' de '+AllTrim(tMes(Month(Date())))+' de '+Str(year(Date()),4)+'.'
Colores()
BorraAux()
Setfec()
Setcal()
Set Confirm ON
_scrap:= ""
oInfo=MENU_Create()


WHILE .t.
   nSele:= MenuModal(oInfo,1,maxrow(),1,79,"r/w")
   if nSele == 999
      exit
   endif
ENDDO

MenDesde()
Close Data
MenHasta()
Cls
Return

function MENU_Create()
local oTopBar, oPopUp, oPopUp1, oItem

oTopBar := TopBar( 0, 0, 78)
oTopBar:ColorSpec :="b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"

// Create a new popup menu
oPopUp := PopUp()
oPopUp :ColorSpec:= "b/w,gr+/rb,r/w,g/rb,n+/w,w+/b"
oTopBar:AddItem( MenuItem ( "&Archivos",oPopUp) )

oItem :=MenuItem( "&Cuentas",{|| iniap(),abm_plan(),finap()},,"ABM Cuentas.")
oPopUp:AddItem( oItem)

oItem :=MenuItem( "&Ingresos/Egresos",{|| iniap(),ingegr(),finap() },,"Carga de Ingresos y Egresos.")
oPopUp:AddItem( oItem)

oItem :=MenuItem( "&Carga de Arqueo",{|| iniap(),arqueo(),finap() },,"Carga de Arqueos.")
oPopUp:AddItem( oItem)

oItem :=MenuItem( "&Reimprime Arqueo",{|| iniap(),reimprime(),finap() },,"Reimprime Arqueo.")
oPopUp:AddItem( oItem)

oItem :=MenuItem( "&Planilla por Dia",{|| iniap(),PlaniFec(),finap() },,"Planilla por dia.")
oPopUp:AddItem( oItem)

oItem :=MenuItem( "&Libro Mayor",{|| iniap(),LibroMayor(),finap() },,"Libro Mayor.")
oPopUp:AddItem( oItem)

oItem :=MenuItem( "&Salida    (F10)   ",{|| .t. },K_F10,"Fin del trabajo.",999)
oPopUp:AddItem( oItem)

return ( oTopBar)

Function iniap()
close data
_scrap:= savescreen()
return

Function finap()
dbunlockall()
dbcommitall()
close data
restore screen from _scrap
return

Function DispKey()
Local aKey:= {{'F2' ,'DNI'     },;
              {'F3' ,'Autoriz.'},;
              {'F4' ,'Presup.' },;
              {'F5' ,'Mensaj.' },;
              {'F6' ,'Cred.'   },;
              {'F7' ,'Cupones' },;
              {'F8' ,'Cobros'  },;
              {'F9' ,'Cob.Tar.'},;
              {'F10' ,'Salir'  }}
Local I

SetPos(maxRow()-1,0)
For I:= 1 to Len(aKey)
   @ row(),col() Say aKey[i,1]     Color nGetColor(5)
   @ row(),col() Say '-'+aKey[i,2]+' ' Color nGetColor(6)
EndFor
Return

Procedure ingegr()
local xcuenta:= space(10)
local IP:= ID:= IE:= EP:= ED:= EE:= 0
local xObs:= space(40)
local xDetalle:= space(40)
while .t.
   xcuenta:= space(10)
   IP:= ID:= IE:= EP:= ED:= EE:= 0
   xObs:= space(40)
   xDetalle:= space(40)
   @ 6,6 Say "ÚÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ¿"
   @ 7,6 Say "³  Codigo³                                        ³"
   @ 8,6 Say "ÃÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ´"
   @ 9,6 Say "³  Cuenta³                                        ³"
   @10,6 Say "ÃÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ´"
   @11,6 Say "³Moneda  ³            Ingresos³            Egresos³"
   @12,6 Say "ÃÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ´"
   @13,6 Say "³   Pesos³                    ³                   ³"
   @14,6 Say "³ Dolares³                    ³                   ³"
   @15,6 Say "³   Euros³                    ³                   ³"
   @16,6 Say "ÃÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ´"
   @17,6 Say "³Detalles³                                        ³"
   @18,6 Say "ÀÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÙ"
   @ 7,16 Get xCuenta Picture "@!" valid ayucuenta(xcuenta)
   @ 9,16 Get xDetalle when {|| xDetalle:= plan->detalle,.f.}
   @13,22 Get IP Picture "99999999999.99" valid IP>=0
   @14,22 Get ID Picture "99999999999.99" valid ID>=0
   @15,22 Get IE Picture "99999999999.99" valid IE>=0
   @13,42 Get EP Picture "99999999999.99" valid EP>=0
   @14,42 Get ED Picture "99999999999.99" valid ED>=0
   @15,42 Get EE Picture "99999999999.99" valid EE>=0
   @17,16 Get xObs Picture "@!"
   Read
   if lastkey()==27
      exit
   endif
   if confirm("Confirma Datos",{"Si","No"})==1
      xasi:= actrecurso(2)
      caja->(ndbappend())
      caja->asiento:= xasi
      caja->fecha:= date()
      caja->hora:= time()
      caja->cuenta:= xcuenta
      caja->detalle:= xObs
      caja->IPESOS:= IP
      caja->IDOLAR:= ID
      caja->IEUROS:= IE
      caja->EPESOS:= EP
      caja->EDOLAR:= ED
      caja->EEUROS:= EE
      dbunlockall()
      dbcommitall()
      @ 20,20 Say "Movimiento N¦:"+str(xasi,10)+" Registrado"
   endif
enddo
Return

Function ayucuenta(x)
local rta:= .f.
if empty(x)
   ayuda2("CUENTA DETALLE","CUENTA+'³'+DETALLE","CUENTA","PLAN",{{"Cuenta:",1}})
   rta:= .f.
else
   rta:= plan->(cmpReturn(x,,1,.f.))
endif
Return rta


Procedure Arqueo()
Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"MONEDA","V","MONEDA" ,"@!",".T.",".T.",Nil   })
aAdd(aDatos,{"UNIDAD","V","UNIDAD" ,"9999999.99",".T.",".T.",Nil   })
aAdd(aDatos,{"CANTIDAD","M","CANTIDAD" ,"9999999999",".T.",".T.",Nil   })
billetes->(dbgotop())
while billetes->(!eof())
   billetes->(nrlock())
   billetes->cantidad:= 0
   billetes->(dbskip())
enddo
billetes->(dbunlock())
billetes->(dbcommit())
billetes->(dbgotop())

billetes->(abmTabla(,,,,aDatos,,,))

if confirm("Confirma Arqueo",{"Si","No"})==1
   xarq:= actrecurso(1)
   arqueos->(dbgobottom())
   xasiant:= arqueos->asiento+1
   sap:= arqueos->PESOS
   sad:= arqueos->DOLAR
   sae:= arqueos->EUROS


   xasi:= getrecurso(2)


   arqueos->(ndbappend())
   arqueos->id:= xarq
   arqueos->fecha:= date()
   arqueos->hora:= time()
   sp:= sd:= se:= 0
   billetes->(dbgotop())
   while billetes->(!eof())
      if billetes->cantidad>0
         abillete->(ndbappend())
         abillete->id:= xarq
         abillete->moneda:= billetes->moneda
         abillete->unidad:= billetes->unidad
         abillete->cant:= billetes->cantidad
         do case
         case billetes->moneda=="P"
            sp+= billetes->(unidad*cantidad)
         case billetes->moneda=="D"
            sd+= billetes->(unidad*cantidad)
         case billetes->moneda=="E"
            se+= billetes->(unidad*cantidad)
         endcase
      endif
      billetes->(dbskip())
   enddo

   sp:= round(sp,2)
   sd:= round(sd,2)
   se:= round(se,2)

   arqueos->PESOS:= sp
   arqueos->DOLAR:= sd
   arqueos->EUROS:= se

   aSaldos:= getsaldos(xasiant,xasi,sap,sad,sae)

   if aSaldos[1]<>sp .or. aSaldos[2]<>sd .or. aSaldos[3]<>se
      xasi:= actrecurso(2)
   endif

   mp:= md:= me:= ""

   if aSaldos[1]<>sp
      //sobrante o faltante de pesos
      if aSaldos[1]>sp
         //faltante
         caja->(ndbappend())
         caja->asiento:= xasi
         caja->fecha:= date()
         caja->hora:= time()
         caja->cuenta:= "FALTANTE"
         caja->detalle:= "FALTANTE DE CAJA"
         caja->EPESOS:= aSaldos[1]-sp
         arqueos->FPESOS:= aSaldos[1]-sp
         mp:= "FALTANTE DE PESOS:"+alltrim(str(arqueos->FPESOS))
      else
         //sobrante
         caja->(ndbappend())
         caja->asiento:= xasi
         caja->fecha:= date()
         caja->hora:= time()
         caja->cuenta:= "SOBRANTE"
         caja->detalle:= "SOBRANTE DE CAJA"
         caja->IPESOS:= sp-aSaldos[1]
         arqueos->SPESOS:= sp-aSaldos[1]
         mp:= "SOBRANTE DE PESOS:"+alltrim(str(arqueos->SPESOS))
      endif
   endif
   if aSaldos[2]<>sd
      //sobrante o faltante de dolares
      if aSaldos[2]>sd
         //faltante
         caja->(ndbappend())
         caja->asiento:= xasi
         caja->fecha:= date()
         caja->hora:= time()
         caja->cuenta:= "FALTANTE"
         caja->detalle:= "FALTANTE DE CAJA"
         caja->EDOLAR:= aSaldos[2]-sd
         arqueos->FDOLAR:= aSaldos[2]-sd
         md:= "FALTANTE DE DOLARES:"+alltrim(str(arqueos->FDOLAR))
      else
         //sobrante
         caja->(ndbappend())
         caja->asiento:= xasi
         caja->fecha:= date()
         caja->hora:= time()
         caja->cuenta:= "SOBRANTE"
         caja->detalle:= "SOBRANTE DE CAJA"
         caja->IDOLAR:= sd-aSaldos[2]
         arqueos->SDOLAR:= sd-aSaldos[2]
         md:= "SOBRANTE DE DOLARES:"+alltrim(str(arqueos->SDOLAR))
      endif
   endif
   if aSaldos[3]<>se
      //sobrante o faltante de euros
      if aSaldos[3]>se
         //faltante
         caja->(ndbappend())
         caja->asiento:= xasi
         caja->fecha:= date()
         caja->hora:= time()
         caja->cuenta:= "FALTANTE"
         caja->detalle:= "FALTANTE DE CAJA"
         caja->EEUROS:= aSaldos[3]-se
         arqueos->FEUROS:= aSaldos[3]-se
         md:= "FALTANTE DE EUROS:"+alltrim(str(arqueos->FEUROS))
      else
         //sobrante
         caja->(ndbappend())
         caja->asiento:= xasi
         caja->fecha:= date()
         caja->hora:= time()
         caja->cuenta:= "SOBRANTE"
         caja->detalle:= "SOBRANTE DE CAJA"
         caja->IEUROS:= se-aSaldos[3]
         arqueos->SEUROS:= se-aSaldos[3]
         md:= "SOBRANTE DE EUROS:"+alltrim(str(arqueos->SEUROS))
      endif
   endif

   arqueos->asiento:= xasi
   dbunlockall()
   dbcommitall()

   if aSaldos[1]<>sp .or. aSaldos[2]<>sd .or. aSaldos[3]<>se
      Error(mp,md,me)
   endif

   PrintCaja(xarq,nil)

endif
return

Function Reimprime()
xarq:= 0
arqueos->(dbgobottom())
xarq:= arqueos->id
while .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "Arqueo:" Get xArq Picture "9999999999" valid xarq>0
   Read
   if lastkey()==27
      exit
   endif
   PrintCaja(xarq)
enddo
return

Function PlaniFec()
xfec:= date()
while .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "Fecha:" Get xFec valid !empty(xFec)
   Read
   if lastkey()==27
      exit
   endif
   PrintCaja(nil,xfec)
enddo
return

Function PrintCaja(xarq,xfec)
local xok:= .f.
if xfec==nil
   if arqueos->(dbseek(xarq,.f.))
      xok:= .t.
      arqueos->(dbskip(-1))
      if arqueos->(bof())
         xasiant:= 1
         sap:= 0
         sad:= 0
         sae:= 0
         xarqant:= nil
      else
         xasiant:= arqueos->asiento+1
         sap:= arqueos->pesos
         sad:= arqueos->dolar
         sae:= arqueos->euros
         xarqant:= "ARQ.ANT.NUM..: "+strzero(arqueos->id,10)+" "+dtoc(arqueos->fecha)+" "+arqueos->hora
         arqueos->(dbskip())
      endif
   endif
else
   xok:= .t.
   sap:= 0
   sad:= 0
   sae:= 0
   _sp:= _sd:= _se:= _fp:= _fd:= _fe:= 0
   caja->(dbsetorder(2))
   caja->(dbgotop())
   while caja->(!eof() .and. fecha<xfec)
      sap+= caja->(ipesos-epesos)
      sad+= caja->(idolar-edolar)
      sae+= caja->(ieuros-eeuros)
      caja->(dbskip())
   enddo
endif
if xok
   _ip:= _id:= _ie:= _ep:= _ed:= _ee:= 0
   Startprn(,1)
   if xfec==nil
      ? "ARQUEO NUMERO:",strzero(arqueos->id,10),arqueos->fecha,arqueos->hora
      if xarqant<>nil
         ?  xarqant
      endif
      ? "MOVIMIENTOS DESDE:",alltrim(str(xasiant,10)),"HASTA:",alltrim(str(arqueos->asiento))
      ?
   else
      ? "PLANILLA DE CAJA DEL DIA:",xfec,"    IMPRESA EL:",date(),time()
   endif
   setcomp(.t.)
   ? "ÚÄÄÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ¿"
   ? "³          ³          ³                  INGRESOS                  ³                  EGRESOS                   ³"
   ? "³MOVIMIENTO³    CUENTA³         PESOS³       DOLARES³         EUROS³         PESOS³       DOLARES³         EUROS³"
   if xfec==nil
      caja->(dbSetorder(1))
      caja->(dbseek(xasiant,.t.))
      bblock:= {|| !eof() .and. asiento<=arqueos->asiento}
   else
      caja->(dbSetorder(2))
      //caja->(dbseek(dtos(xfec),.t.))
      bblock:= {|| !eof() .and. fecha<=xfec}
   endif
   while caja->(eval(bblock))
      ? "ÃÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÄÄÄÄ´"
      plan->(dbseek(caja->cuenta,.f.))
      ? "³"+str(caja->asiento)+;
        "³"+caja->cuenta+;
        "³"+plan->detalle +"    ³"+caja->detalle+"    ³"

      ? "³ "+dtoc(caja->fecha)+" ³ "+caja->hora+" "+;
        "³"+str(caja->ipesos)+;
        "³"+str(caja->idolar)+;
        "³"+str(caja->ieuros)+;
        "³"+str(caja->epesos)+;
        "³"+str(caja->edolar)+;
        "³"+str(caja->eeuros)+"³"
        _ip+= caja->ipesos
        _id+= caja->idolar
        _ie+= caja->ieuros
        _ep+= caja->epesos
        _ed+= caja->edolar
        _ee+= caja->eeuros
        if xfec<>nil
        if caja->cuenta=="SOBRANTE  "
           _sp+= caja->(ipesos-epesos)
           _sd+= caja->(idolar-edolar)
           _se+= caja->(ieuros-eeuros)
        endif
        if caja->cuenta=="FALTANTE  "
           _fp+= caja->(epesos-ipesos)
           _fd+= caja->(edolar-idolar)
           _fe+= caja->(eeuros-ieuros)
        endif
        endif
      caja->(dbskip())
   enddo
   ? "ÃÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÄÄÄÄ´"
   ? "³"+space(10)+;
     "³"+"    TOTAL:"+;
     "³"+str(_ip,14,2)+;
     "³"+str(_id,14,2)+;
     "³"+str(_ie,14,2)+;
     "³"+str(_ep,14,2)+;
     "³"+str(_ed,14,2)+;
     "³"+str(_ee,14,2) +"³"
   ? "ÀÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÄÄÄÄÙ"
   setcomp(.f.)
   ?
   ? "ÚÄÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÄÄÄÄÄÄ¿"
   ? "³         ³         PESOS³       DOLARES³         EUROS³"
   ? "ÃÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÄÄÄÄ´"
   ? "³SAL.ANT.:"+;
     "³"+str(sap,14,2)+;
     "³"+str(sad,14,2)+;
     "³"+str(sae,14,2) +"³"
   if xfec==nil
      ? "³INGRESOS:"+;
        "³"+str(_ip-arqueos->SPESOS,14,2)+;
        "³"+str(_id-arqueos->SDOLAR,14,2)+;
        "³"+str(_ie-arqueos->SEUROS,14,2) +"³"
      ? "³SOBRANTE:"+;
        "³"+str(arqueos->SPESOS,14,2)+;
        "³"+str(arqueos->SDOLAR,14,2)+;
        "³"+str(arqueos->SEUROS,14,2) +"³"
      ? "³ EGRESOS:"+;
        "³"+str(-(_ep-arqueos->FPESOS),14,2)+;
        "³"+str(-(_ed-arqueos->FDOLAR),14,2)+;
        "³"+str(-(_ee-arqueos->FEUROS),14,2) +"³"
      ? "³FALTANTE:"+;
        "³"+str(-arqueos->FPESOS,14,2)+;
        "³"+str(-arqueos->FDOLAR,14,2)+;
        "³"+str(-arqueos->FEUROS,14,2) +"³"
      ? "³SAL.ACT.:"+;
        "³"+str(arqueos->PESOS,14,2)+;
        "³"+str(arqueos->DOLAR,14,2)+;
        "³"+str(arqueos->EUROS,14,2) +"³"
   else
      ? "³INGRESOS:"+;
        "³"+str(_ip-_sp,14,2)+;
        "³"+str(_id-_sd,14,2)+;
        "³"+str(_ie-_se,14,2) +"³"
      ? "³SOBRANTE:"+;
        "³"+str(_sp,14,2)+;
        "³"+str(_sd,14,2)+;
        "³"+str(_se,14,2) +"³"
      ? "³ EGRESOS:"+;
        "³"+str(-(_ep-_fp),14,2)+;
        "³"+str(-(_ed-_fd),14,2)+;
        "³"+str(-(_ee-_fe),14,2) +"³"
      ? "³FALTANTE:"+;
        "³"+str(-_fp,14,2)+;
        "³"+str(-_fd,14,2)+;
        "³"+str(-_fe,14,2) +"³"
      ? "³SAL.ACT.:"+;
        "³"+str(sap+_ip-_ep,14,2)+;
        "³"+str(sad+_id-_ed,14,2)+;
        "³"+str(sae+_ie-_ee,14,2) +"³"
   endif
   ? "ÀÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÄÄÄÄÙ"
   if xfec==nil
      ?
      select abillete
      for m:= 1 to 3
         do case
         case m==1
            set filter to moneda=="P"
            xmoneda:= "PESOS"
         case m==2
            set filter to moneda=="D"
            xmoneda:= "DOLAR"
         case m==3
            set filter to moneda=="E"
            xmoneda:= "EUROS"
         endcase
         abillete->(dbsetorder(1))
         if abillete->(dbseek(xarq,.f.))
            xtot:= 0
            ? "ÚÄÄÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÄÄÄÄÄÄ¿"
            ? "³   BILLETE³  CANTIDAD³       IMPORTE³"
            ? "ÃÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÄÄÄÄ´"
            while abillete->(!eof() .and. id==xarq)
               ? "³"+str(abillete->UNIDAD)+;
                 "³"+str(abillete->CANT)+;
                 "³"+str(abillete->(CANT*UNIDAD),14,2)+"³"
                 xtot+= abillete->(CANT*UNIDAD)
               abillete->(dbskip())
            enddo
            ? "ÃÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÄÄÄÄ´"
            ? "³          TOTAL "+xmoneda+"³"+str(xtot,14,2)+"³"
            ? "ÀÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÄÄÄÄÙ"
         endif
      endfor
      set filter to
   endif
   eject
   endprn()
endif
Return

Function LibroMayor()
xfec:= date()
xfec2:= date()
xcuenta:= space(10)
xdetalle:= space(40)
while .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "Cuenta:" Get xCuenta Picture "@!" valid ayucuenta(xcuenta)
   @ 7,6 Say "Detalle:" Get xDetalle when {|| xDetalle:= plan->detalle,.f.}
   @ 8,6 Say " Desde:" Get xFec valid !empty(xFec)
   @ 9,6 Say " Hasta:" Get xFec2 valid !empty(xFec2) .and. xFec2>=xFec
   Read
   if lastkey()==27
      exit
   endif
   h:= 1
   caja->(dbsetorder(3))
   if caja->(dbseek(xcuenta,.f.))
      _iap:= 0
      _iad:= 0
      _iae:= 0
      _eap:= 0
      _ead:= 0
      _eae:= 0
      StartPrn(,1)
      while caja->(!eof() .and. cuenta==xcuenta .and. fecha<xfec)
         _iap+= caja->(ipesos)
         _iad+= caja->(idolar)
         _iae+= caja->(ieuros)
         _eap+= caja->(epesos)
         _ead+= caja->(edolar)
         _eae+= caja->(eeuros)
         caja->(dbskip())
      enddo
      rn:= caja->(recno())
      for m:= 1 to 3
         select caja
         dbgoto(rn)
         xok:= .f.
         do case
         case m==1
            if _iap<>0 .or. _eap<>0
               xok:= .t.
            endif
            xmoneda:= "PESOS"
         case m==2
            if _iad<>0 .or. _ead<>0
               xok:= .t.
            endif
            xmoneda:= "DOLAR"
         case m==3
            if _iae<>0 .or. _eae<>0
               xok:= .t.
            endif
            xmoneda:= "EUROS"
         endcase
         xponerpie:= .f.
         xpv:= .t.
         if xok
            xponerpie:= .t.
            xpv:= .f.
            ? "ÚÄÄÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÄÄÄÄÄÄ¿"
            ? "³  FECHA   ³MOVIMIENTO³DETALLE                            "+xmoneda+"³          DEBE³         HABER³         SALDO³"
            ? "ÃÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÄÄÄÄ´"
            do case
            case m==1
               ? "³ "+dtoc(xfec-1)+" ³SALDO ANT.³                                        ³"+;
                  str(_iap,14,2)+"³"+str(_eap,14,2)+"³"+str(_iap-_eap,14,2)+"³"
            case m==2
               ? "³ "+dtoc(xfec-1)+" ³SALDO ANT.³                                        ³"+;
                  str(_iad,14,2)+"³"+str(_ead,14,2)+"³"+str(_iad-_ead,14,2)+"³"
            case m==3
               ? "³ "+dtoc(xfec-1)+" ³SALDO ANT.³                                        ³"+;
                  str(_iae,14,2)+"³"+str(_eae,14,2)+"³"+str(_iae-_eae,14,2)+"³"
            endcase
         endif
         _sp:= _iap-_eap
         _sd:= _iad-_ead
         _se:= _iae-_eae
         _ip:= _id:= _ie:= 0
         _ep:= _ed:= _ee:= 0
         while caja->(!eof() .and. cuenta==xcuenta .and. fecha<=xfec2)
            xok:= .f.
            do case
            case m==1
               xok := caja->ipesos<>0 .or. caja->epesos<>0
            case m==2
               xok := caja->idolar<>0 .or. caja->edolar<>0
            case m==3
               xok := caja->ieuros<>0 .or. caja->eeuros<>0
            endcase
            _sp+= caja->(ipesos-epesos)
            _sd+= caja->(idolar-edolar)
            _se+= caja->(ieuros-eeuros)
            _ip+= caja->(ipesos)
            _id+= caja->(idolar)
            _ie+= caja->(ieuros)
            _ep+= caja->(epesos)
            _ed+= caja->(edolar)
            _ee+= caja->(eeuros)

            if xok
               xponerpie:= .t.
               if xpv .or. prow()>60
                  if prow()>60
                     ? "ÀÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÄÄÄÄÙ"
                     eject
                  endif
                  ? "ÚÄÄÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÄÄÄÄÄÄ¿"
                  ? "³  FECHA   ³MOVIMIENTO³DETALLE                            "+xmoneda+"³          DEBE³         HABER³         SALDO³"
                  ? "ÃÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÄÄÄÄ´"
                  xpv:= .f.
               endif
               do case
               case m==1
                   ? "³ "+dtoc(caja->fecha)+" ³"+str(caja->asiento)+"³"+caja->detalle+"³"+;
                     str(caja->ipesos,14,2)+"³"+str(caja->epesos,14,2)+"³"+str(_sp,14,2)+"³"
               case m==2
                   ? "³ "+dtoc(caja->fecha)+" ³"+str(caja->asiento)+"³"+caja->detalle+"³"+;
                     str(caja->idolar,14,2)+"³"+str(caja->edolar,14,2)+"³"+str(_sd,14,2)+"³"
               case m==3
                   ? "³ "+dtoc(caja->fecha)+" ³"+str(caja->asiento)+"³"+caja->detalle+"³"+;
                     str(caja->ieuros,14,2)+"³"+str(caja->euros,14,2)+"³"+str(_se,14,2)+"³"
               endcase
            endif
            caja->(dbskip())
         enddo
         if xponerpie
            ? "ÚÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÄÄÄÄ´"
            ? "³                           TOTAL DEL PERIODO "+dtoc(xfec)+" "+dtoc(xfec2)+"³"
            do case
            case m==1
                ?? str(_ip,14,2)+"³"+str(_ep,14,2)+"³"+str(_ip-_ep,14,2)+"³"
            case m==2
                ?? str(_id,14,2)+"³"+str(_ed,14,2)+"³"+str(_id-_ed,14,2)+"³"
            case m==3
                ?? str(_ie,14,2)+"³"+str(_ee,14,2)+"³"+str(_ie-_ee,14,2)+"³"
            endcase
            ? "ÀÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÄÄÄÄÄÄÄÙ"
         endif
      endfor
      Eject
      EndPrn()
   endif
   caja->(dbsetorder(1))
enddo
Return

Function getsaldos(xasiini,xasifin,sap,sad,sae)
local arta:= {sap,sad,sae}
caja->(dbsetorder(1))
caja->(dbseek(xasiini,.t.))
while caja->(!eof() .and. asiento<=xasifin)
   arta[1]+= caja->(IPESOS-EPESOS)
   arta[2]+= caja->(IDOLAR-EDOLAR)
   arta[3]+= caja->(IEUROS-EEUROS)
   caja->(dbskip())
enddo
arta[1]:= round(aRta[1],2)
arta[2]:= round(aRta[2],2)
arta[3]:= round(aRta[3],2)
Return arta



Procedure ABM_plan()
Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"CUENTA","M","CUENTA" ,"@!",".T.",".T.",Nil   })
aAdd(aDatos,{"DETALLE","M","DETALLE","@!" ,".T.",".T.",Nil   })

aAdd(aIndices,{"CUENTA:",1,'',.t.,.t.})

plan->(abmTabla(,,,,aDatos,,,aIndices))

Return


Function ActRecurso(x)
Local rta
rta:= val(recursos->(cmpReturn(x,{|| nRLock(),Field->NUMERO:= Field->NUMERO+1,dbunlock(),dbCommit(),Field->NUMERO},1,.f.)))
Return Rta

Function GetRecurso(x)
Local rta
rta:= val(recursos->(cmpReturn(x,{|| Field->NUMERO},1,.f.)))
Return Rta
