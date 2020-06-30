***************************************************
****              FUNCIONES DE RED             ****
***************************************************

*******************************
* Hacen uso de las bases mantenidas por el programa SEGURO
* requiere del FUERA, .fe.1/95
*******************************
STATIC SegDir:="F:\LOGIN\SEG\"

****************
Function Autorizado(Grupo,lRegistra)
* retorna .T. o .F. segun el usuario pertenezca al Grupo o no
* Si lRegistra=.t., registra la pila de llamada en la base n_AutReg
* Grupo es un string
local glista,i,g,hallado,s,grp
hallado=.f.
sl=select()
l_user=n_UserID()
grp:=n_GetGCod(Grupo)
nuse(SegDir+"N_perten",{segdir+"n_Perte1"},.t.,.t.,,"N_Perten")
hallado:=N_Perten->(CmpReturn(str(grp,4)+l_user,,1))
nuse()
if hallado
 if !(lregistra==nil) .and. if(valtype(lregistra)="L",lregistra!=.f.,.t.)
   i:=2
   s:=procname(1)
   do while !(procname(i)=="")
     s+="®"+procname(i)
     i++
   enddo
   if Valtype(lregistra)#"L"
        s:=xtos(lregistra)+":"+s
   endif
   s:=left(s,64)
   nuse(segdir+"n_AutReg",{segdir+"n_AutRe1"},.t.,.t.,,"n_AutReg")
   ndbappend()
   replace n_AutReg->numero with n_GetSession(),;
           n_AutReg->pila with s
   dbunlock()
   nuse()
 endif
endif
select (sl)
return hallado

Function n_UserID()
* devuelve el UserID del usuario actual
local sl,p_stat
sl=select()
p_stat:=lnetname() // suponiendo que machine=P_Station...
nuse(Segdir+"N_Estacn",{SEGDIR+"n_estac1"},.t.,.t.,,"N_Estacn")
l_user:=N_Estacn->(CmpReturn(p_stat,{||usuario},1))
if len(alltrim(l_user))<8
        error("Problema de seguridad 1 (n_UserId)")
        l_user:=""
endif
nuse()
select (sl)
Return l_user

Function n_WhoAmI()
* devuelve el Login Name del usuario actual
local nus,nom
nus=n_UserId()
sl=select()
nuse(Segdir+"N_User",{SEGDIR+"n_user1"},.t.,.t.,,"N_User")
nom:=alltrim(N_User->(CmpReturn(nus,{||login},1)))
nuse()
select (sl)
Return nom

Function n_GetGCod(grupo)
* devuelve el codigo (numerico) del grupo a partir del nombre
local g,grp,sl,hallado:=.f.
g=alltrim(Upper(Grupo))
sl=select()
nuse(SegDir+"N_Grupos",{segdir+"n_grupo2"},.t.,.t.,,"N_Grupos")
grp:=val(N_Grupos->(CmpReturn(g,{||codigo},2)))
nuse()
select (sl)
return grp

Function n_GetGNom(cod)
* devuelve el nombre del grupo a partir del codigo
sl=select()
nuse(SegDir+"N_Grupos",{segdir+"n_grupo1"},.t.,.t.,,"N_Grupos")
nom:=N_Grupos->(CmpReturn(cod,{||nombre},1))
nuse()
select (sl)
return nom

Function n_GetPsswd()
* devuelve el password del usuario actual
sl=select()
nuse(SegDir+"N_User",{SegDir+"n_user1"},.t.,.t.,,"N_User")
psswd:=alltrim(N_User->(CmpReturn(n_UserID(),{||password},1)))
nuse()
select (sl)
if psswd==""
   error("Problema de seguridad 2 (n_GetPsswd)")
   return "zzzz"
endif
if right(psswd,2)=chr(133)+chr(134)
         psswd=""
       else
         psswd=crip(psswd)
endif
return psswd

Function n_Pass2ID(pss)
* devuelve el User ID de una password
local encontro:=.f.,rta
sl=select()
nuse(SegDir+"N_User",{SegDir+"n_user1"},.t.,.t.,,"N_User")
rta:=""
do while !eof()
   psswd:=alltrim(N_User->password)
   if psswd==""
      error("Problema de seguridad 2 (n_Pass2ID)")
      return ""
   endif
   if right(psswd,2)=chr(133)+chr(134)
         psswd=""
       else
         psswd=crip(psswd)
   endif
   if psswd=pss
      rta:=n_User->Usuario
      exit
   endif
   skip
enddo
nuse()
select (sl)
return rta


Function n_VeriPsswd(pass)
* Verifica si el usuario actual posee el password pass
return pass==n_GetPsswd()

Function n_GetSession()
* Devuelve el n£mero de la sesi¢n actual
sl=select()
p_stat:=lnetname() // suponiendo que machine=P_Station...
nuse(Segdir+"N_Estacn",{SEGDIR+"n_estac1"},.t.,.t.,,"N_Estacn")
num:=val(N_Estacn->(CmpReturn(p_stat,{||numero},1)))
if num<=0
        error("Problema de seguridad 3 (n_GetSession)")
        num:=0
endif
nuse()
select (sl)
return num

Function n_ReLogin(usID)
* efectua un falso logout/login del usuario usID
* devuelve .t. o .f. segun tenga exito o no
local rta,sl:=select()
if usID==""
   return .f.
endif
nuse(Segdir+"N_User",{SEGDIR+"n_user1"},.t.,.t.,,"N_User")
if !N_User->(CmpReturn(usID,,1))
   n_User->(nuse())
   select (sl)
   return .f.
endif
n_User->(nuse())
rta:=reA_Station("O",n_WhoAmI())
if rta
   rta:=reA_Station("I",usID)
endif
return rta

static Procedure ReA_Station(log,usID)
* reactualiza la estacion actual registrando el logout/login de un usuario
* log: "I" (login) , "O" (logout)
* usID: un UserId valido (registrado por SEGURO)
local sl:=select()
p_stat:=lnetname() // suponiendo que machine=P_Station...
nuse(Segdir+"N_Estacn",{SEGDIR+"n_estac1"},.t.,.t.,,"N_Estacn")
 if !n_Estacn->(Cmpreturn(p_stat,,1))
    n_Estacn->(nuse())
    select (sl)
    return .f.
 endif
 if log="O"
    if !rereglog("O",usID)
      n_Estacn->(nuse())
      select (sl)
      return .f.
    endif
 endif
 n_Estacn->(nrlock())
 replace n_Estacn->usuario with usID
 replace n_Estacn->modfecha with date(),n_Estacn->modtime with time()
 n_Estacn->(dbunlock())
 if log="I"
    if !rereglog("I",usID)
       n_Estacn->(nUse())
       select (sl)
       return .f.
    endif
 endif
n_Estacn->(nUse())
select (sl)
return .t.

static Procedure reRegLog(tipo,usID)
* registra un Logout o Login en las bases de datos de SEGURO
local nr,ifecha,ihora,ofecha,ohora,sl:=select()
  p_stat:=lnetname() // suponiendo que machine=P_Station...
  nuse(Segdir+"N_Estacn",{SEGDIR+"n_estac1"},.t.,.t.,,"N_Estacn")
  nuse(Segdir+"N_Param",,.t.,.t.,,"N_Param")
  nr:=n_Param->ultlog
  ifecha:=date()
  ihora:=time()
  ofecha:=date()
  ohora:=time()
 if !n_Estacn->(Cmpreturn(p_stat,,1))
   error("Problema de seguridad 3 (reRegLog)")
   n_Param->(nuse())
   n_Estacn->(nuse())
   select (sl)
   return .f.
 endif
 if tipo="I"
    n_Param->(nrlock())
    nr++
    replace N_Param->ultlog with nr
    n_Param->(dbunlock())
    n_Estacn->(nrlock())
    ofecha:=ctod("  /  /  ")
    ohora:="     "
    replace n_Estacn->hora with ihora,n_Estacn->fecha with ifecha,;
            n_Estacn->outfec with ofecha,n_Estacn->outhora with ohora,n_Estacn->numero with nr
    n_Estacn->(dbunlock())
    n_LogReg->(dbappend())
 elseif tipo="O"
         n_Estacn->(nrlock())
         replace n_Estacn->outfec with ofecha,n_Estacn->outhora with ohora
         ihora:=n_Estacn->hora
         ifecha:=n_Estacn->Fecha
         nr:=n_Estacn->numero
         if !n_LogReg->(Cmpreturn(nr,,3))
              tipo="U"
              n_LogReg->(dbappend())
         endif
         n_Estacn->(dbunlock())
 endif
 n_LogReg->(nrlock())
 replace n_LogReg->Numero with nr, n_LogReg->Usuario with usID,;
          n_LogReg->p_station with p_stat, n_LogReg->hora with ihora,;
          n_LogReg->fecha with ifecha,n_LogReg->outfec with ofecha,;
          n_LogReg->outhora with ohora,n_LogReg->Log with tipo
 n_LogReg->(dbunlock())
 select n_Estacn
 nuse()
 select n_Param
 nuse()
 select (sl)
return .t.


