#include "print.ch"
#include "inkey.ch"

function ctrl_fondos_en_tesoreria()
    // controlar que todos los fondos tengan la cuenta creada en tesoreria
    fondos->(dbgotop())
    while fondos->(!eof())
        if empty(fondos->cuenta)
            fondos->(nrlock())
            aRta:= CrearCtaFI(fondos->id,"CUENTA")
            _cta:= val(respuesta(aRta,"CUENTA")[2])
            fondos->cuenta:= _cta
            fondos->(dbUnlock())
            fondos->(dbcommit())
        endif
        if empty(fondos->cuenta_ren)
            fondos->(nrlock())
            aRta:= CrearCtaFI(fondos->id,"CUENTA_REND")
            _cta_rend:= val(respuesta(aRta,"CUENTA_REND")[2])
            fondos->cuenta_ren:= _cta_rend
            fondos->(dbUnlock())
            fondos->(dbcommit())
        endif
        fondos->(dbskip())
    enddo
    //
    return
    

function abm_fondos()
    local scr:= saveScreen()
    local xfondo:= 0
    if !n_Login()
       Return
    endif
    if !Autorizado({"SUPER","SUPLENTE"})
       Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
       Return
    endif
    ctrl_fondos_en_tesoreria()
    while .t.
        nrecu(5,5,12,70)
        @ 8,6 Say "FONDO:" get xfondo Picture "9999999999" valid ayufondos(@xfondo)
        read
        if lastkey()==27
            //alta fondo de inversion
            _fi:= space(20)
            _abrev:= space(10)
            _banco:= 0
            _cta:= 0
            _cta_rend:= 0
            @ 9,6 Say "Nuevo Fondo de Inversion:" Get _fi Picture "@!" valid !empty(_fi)
            @10,6 Say "Abreviatura:" Get _abrev Picture "@!" valid !empty(_fi)
            @11,6 Say "Cuenta Banco: (310-Dolar)" get _banco Picture "999" valid !empty(_banco)
            read
            if lastkey()==27
                exit
            endif
            fondos->(dbGoBottom())
            _id:= fondos->id+1
            fondos->(ndbappend())
            fondos->id:= _id
            fondos->fondoinv:= alltrim(_fi)
            aRta:= CrearCtaFI(_id)
            _cta:= val(respuesta(aRta,"CUENTA")[2])
            _cta_rend:= val(respuesta(aRta,"CUENTA_REND")[2])
            fondos->cuenta:= _cta
            fondos->cuenta_ren:= _cta_rend
            fondos->abrev:= alltrim(_abrev)
            fondos->bco:= str(_banco)
            fondos->(dbUnlock())
            fondos->(dbcommit())
        else
            //edicion de fondo de inversion
            _fi:= fondos->fondoinv
            _abrev:= fondos->abrev
            _banco:= val(fondos->bco)
            @ 9,6 Say "Fondo de Inversion:" Get _fi Picture "@!" valid !empty(_fi)
            @10,6 Say "Abreviatura:" Get _abrev Picture "@!" valid !empty(_fi)
            @11,6 Say "Cuenta Banco:" get _banco Picture "999" valid !empty(_banco)
            read
            if lastkey()==27
                exit
            endif
            fondos->(nrlock())
            fondos->fondoinv:= alltrim(_fi)
            fondos->abrev:= alltrim(_abrev)
            fondos->bco:= str(_banco)
            EditaCtaFI(xfondo)
            fondos->(dbUnlock())
            fondos->(dbcommit())
        endif
    enddo
return

function CrearCtaFI(xfondo,buscar)
    local aRta:= {}
    local aParam:= {}
    fondos->(cmpreturn(xfondo,,1,.f.))
    aAdd(aParam,{"FONDO",xfondo})
    aAdd(aParam,{"DETALLE",fondos->fondoinv})
    aAdd(aParam,{"BCO",fondos->bco})
    if buscar<>nil
        aAdd(aParam,{"BUSCAR",buscar})
    else
        aAdd(aParam,{"BUSCAR","ALTA"})
    endif
    xid:= qpr("CREAFONDOINV",aParam)
    mendesde("aguarde hasta recibir respuesta del servidor",time(),str(xid))
    while !file("rta/"+strzero(xid,8)+".txt.rta")
       hb_idlestate()
    enddo
    menhasta()
    return leerrta("rta/"+strzero(xid,8)+".txt.rta")

function EditaCtaFI(xfondo)
    local aRta:= {}
    local aParam:= {}
    fondos->(cmpreturn(xfondo,,1,.f.))
    aAdd(aParam,{"FONDO",xfondo})
    aAdd(aParam,{"DETALLE",fondos->fondoinv})
    aAdd(aParam,{"CUENTA",fondos->cuenta})
    aAdd(aParam,{"CUENTA_REND",fondos->cuenta_ren})
    aAdd(aParam,{"BCO",fondos->bco})
    xid:= qpr("EDITAFONDOINV",aParam)
return
    
function fondoinv()
//para cargar movimientos de fondos de inversion
local scr:= saveScreen()
if !n_Login()
   Return
endif
if !Autorizado({"SUPER","SUPLENTE"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
ctrl_fondos_en_tesoreria()
While .t.
    xfondo:= 0
    xtipo:= " "
    xmonto:= 0
    xsaldo:= 0
    nRecu(5,5,20,80,"FONDOS DE INVERSION")
    say()
    @ 8,6 Say "FONDO:" get xfondo Picture "9999999999" valid {|| rta:= ayufondos(@xfondo), verfondo(xfondo,8,25) , rta}
    @ 9,6 Say "Tipo Movimiento: [Depo/Extr/Rend]" get xtipo Picture "!" valid xtipo$"DER" .or. lastkey()==K_UP
    read
    if lastkey()==27
        exit
    endif
    xvto:= ctod("")
    fondomov->(dbsetorder(2))
    auxsaldo:= 0
    volver:= .f.
    while .t.
        xvto:= ctod("")
        xnewsaldo:= 0
        xsaldo:= getsaldo(xfondo)
        auxsaldo:= xsaldo
        if xtipo=="R"
            xsaldoant:= xsaldo
            xmonto:= 0
            @11,6 Say "Saldo Actual:" get xsaldo Picture "999999999999.99" valid xsaldo>=0
            @12,6 Say "Rendimiento:"  get xmonto Picture "999999999999.99" when {|| xmonto:= xsaldo-xsaldoant, .f.}
        else
            @11,6 Say "Saldo Actual:" get xsaldo Picture "999999999999.99" when .f.
            if xtipo=="D"
                @12,6 Say "Deposito:" get xmonto        Picture "999999999999.99" valid xmonto>0
                @12,32 Say "Vto:" get xvto valid empty(xvto) .or. xvto>=date()
            else
                @12,6 Say "Extraccion:" get xmonto        Picture "999999999999.99" valid xmonto>0
            endif
            @13,6 Say "Nuevo Saldo:" get xnewsaldo Picture "999999999999.99" when {|| xnewsaldo:= xsaldo+if(xtipo=="D",xmonto,-xmonto),.f.}
        endif
        read
        if lastkey()==27
            volver:= .t.
            exit
        endif
        xop:= confirm("Confirma movimiento:",{"Si","No"})
        if xop==0 .or. xop==2
            loop
        endif
        volver:= .f.
        exit
    enddo
    if volver
        loop
    endif
    xsaldo:= getsaldo(xfondo)
    if abs(xsaldo-auxsaldo)>=0.01
        Error("El saldo del fondo ha cambiado en otra sesion", "Vuelva a registrar esta operacion", str(xsaldo,15,2)+" "+str(auxsaldo,15,2))
        loop
    endif
    xid:= ActRecurso(87)
    fondomov->(ndbappend())
    fondomov->id:= xid
    fondomov->fondo_id:= xfondo
    fondomov->fecha:= mydate()
    fondomov->hora:= time()
    fondomov->bco:= fondos->bco //"810"
    fondomov->vto:= xvto
    xnota:= ""
    do case
    case xtipo=="D"
        fondomov->tipo:= "DEPOSITO"
        fondomov->ingreso:= xmonto
        fondomov->saldo:= xsaldo+xmonto
        xnota:= "DEP.F.I. "+fondos->fondoinv
    case xtipo=="E"
        fondomov->tipo:= "EXTRACCION"
        fondomov->egreso:= xmonto
        fondomov->saldo:= xsaldo-xmonto
        xnota:= "EXT.F.I. "+fondos->fondoinv
    case xtipo=="R"
        fondomov->tipo:= "RENDIMIENTO"
        fondomov->rendi:= xmonto
        fondomov->saldo:= xsaldo+xmonto
        xnota:= "REN.F.I. "+fondos->fondoinv
    end case         
    //registrar los movimientos del fono de inversion
    //deposito / extraccion
    ninterno:= asiFondoInv(xfondo, xnota, xtipo, xmonto, mydate(),xid,xvto)
    fondomov->asiento:= nInterno
    dbunlockall()
    dbcommitall()
    Error("MOVIMIENTO REGISTRADO N§ "+Str(xid,7))
enddo
restore Screen From Scr
return

function bcomoneda(x)
    if x=="310"
        return "Dolar"
    else
        return "Pesos"
    endif

function verfondo(x,r,c)
    local xx,xxx
    say(space(20),r,c)        
    for xxx:= 1 to 12
        @ r+xxx-1,c+22 Say space(27)
    end for
    if fondos->(cmpReturn(x,,1,.f.))
        lm:= ctod("")
        aMov5dias:= {}
        xsaldo:= getsaldo(x,@lm,@amov5dias)
        @ r,c say fondos->fondoinv+' '+fondos->bco+' '+bcomoneda(fondos->bco)
        if !empty(lm)
            r++
            @ r,c+22 Say dtoc(lm)+"   "+str(xsaldo,15,2)
            for xx:= 1 to len(aMov5dias)
                fondomov->(dbgoto(aMov5dias[xx]))
                xmov:= fondomov->(ingreso-egreso+rendi)
                xtip:= left(fondomov->tipo,1)
                @ r+xx,c+22 Say dtoc(fondomov->fecha)+" "+xtip+" "+str(xmov,15,2)+" "+if(!empty(fondomov->vto),dtoc(fondomov->vto),"")
                xsaldo-= xmov
            end for
            if len(aMov5dias)>0
                @ r+xx,c+22 Say space(8)+"   "+str(xsaldo,15,2)
            endif
        endif
    endif
    return

function ayufondos(x)
    if empty(x)
        if ayuda2("ID       FONDO INV   BANCO","STR(ID)+'³'+FONDOINV+'³'+BCO",,"FONDOS",{{"Fondo:",2},{"Id:",1}})
            x:= fondos->id
            return .t.
        else
            return .f.
        endif
    else
        return fondos->(cmpReturn(x,,1,.f.))
    endif

function getsaldo(xfondo,lastmov,aMov5dias)
    local rta:= 0
    local rn:= fondomov->(recno())
    local or:= fondomov->(indexord())
    aMov5dias:= {}
    lastmov:= ctod("")
    fondomov->(dbsetorder(2))
    fondomov->(dbseek(str(xfondo,10),.f.))
    while fondomov->(!eof() .and. fondo_id==xfondo)
        rta+= fondomov->(ingreso-egreso+rendi)
        if fondomov->fecha>=date()-10 //4
            aAdd(aMov5dias,fondomov->(recno()))
        endif
        lastmov:= fondomov->fecha
        fondomov->(dbskip())
    enddo
    aMov5dias:= asort(aMov5dias,,,{|x,y| x>y})
    fondomov->(dbsetorder(or))
    fondomov->(dbgoto(rn))
return round(rta,2)

Function asiFondoInv(xfondo, xnota, xtipo, xmonto, xfecha,xid,xvto)
    local aParam:= {}
    Local nInterno:= 0
    fondos->(cmpreturn(xfondo,,1,.f.))
    nInterno:= ActRecurso(46)
    xInterno:= ActRecurso(47)
    aAdd(aParam,{"NINTERNO",nInterno})
    aAdd(aParam,{"XINTERNO",xInterno})                                                    // "810"
    aAdd(aParam,{"PARAMETROS",xnota,xtipo,xfecha,xmonto,fondos->cuenta,fondos->cuenta_ren,fondos->bco,xid,xvto})
    qpr("ASIFONDOINV",aParam)
    Return nInterno
    