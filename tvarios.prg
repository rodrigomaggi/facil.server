#include "print.ch"
#include "inkey.ch"

******************************
Function ayuPlanTarj(x)

local rta:=  P_TARJ->(cmpReturn(x,,1,.f.)) .and. p_tarj->habilitado<>"N"
local ca:= select()
if !rta
   select p_tarj
   set filter to habilitado<>"N"
   dbgotop()
   ayuda2("PLAN DESCRIPCION","PLAN+'¦'+DESCRIP","PLAN","P_TARJ",{{"Código:",1}})
   set filter to
   select (ca)
endif
return rta

**********

Function ayuBarrios(X)

if empty(x)
   ayuda2("CODIGO BARRIO","Str(CODIGO)+'¦'+DESCRIP","Str(CODIGO)","BARRIOS",{{"Nombre:",2},{"Código:",1}})
   return .f.
else
   return barrios->(cmpReturn(x,,1,.f.))
endif

Function ayuRubro(X)

if empty(x)
   ayuda2("CODIGO RUBRO","Str(CODIGO)+'¦'+DESCRIP","Str(CODIGO)","RUBROS",{{"Nombre:",2},{"Código:",1}})
   return .f.
else
   return RUBROS->(cmpReturn(x,,1,.f.))
endif

Function rubros(X)
RUBROS->(cmpReturn(x,,1,.f.))
return rubros->descrip

**********

Function ayuBarrio2(X,auxbarrio)

if empty(x)
   if auxbarrio<>nil
      Barrios->(dbsetorder(2))
      Barrios->(dbseek(left(auxBarrio,25),.t.))
   endif
   if ayuda2("CODIGO BARRIO","Str(CODIGO)+'¦'+DESCRIP",,"BARRIOS",{{"Nombre:",2},{"Código:",1}},,,,,,.t.)
      X:= Barrios->Codigo
      return .t.
   else
      return .f.
   endif
else
   return barrios->(cmpReturn(x,,1,.f.))
endif

**********

Function Barrios(x)

return barrios->(cmpReturn(x,{|| DESCRIP+" Z:"+str(zona) },1,.f.))

***********

Function AyuIva(lCondIva,lCondicionIva)
if Val(lCondIva)>=1 .and. Val(lCondIva)<=len(lCondicionIva)
   Return .t.
else
   lCondIva:= Confirm("Seleccione",lCondicionIva)
   Field->CondIva:= Str(lCondIva,1)
   Return .f.
endif

***********

Function DescSit(x)

return SitEmpre->(cmpReturn(x,{|| DESCRIP},1,.f.))

Function ayuSitu(X)
Af:= {{"CODIGO:"     ,"CODIGO" ,"999","Ctrl_Empty(CODIGO) .and. Ctrl_Rep('Codigo' ,Codigo,1)",".T.",NIL},;
      {"DESCRIPCION:","DESCRIP","@!" ,"Ctrl_Empty(DESCRIP).and. Ctrl_Rep('Descrip',Descrip,2)",".T.",NIL}}
if empty(x)
   ayuda2("CODIGO DESCRIPCION","Str(CODIGO)+'¦'+DESCRIP","Str(CODIGO)","SITEMPRE",{{"Nombre:",2},{"Código:",1}},,,,,aF)
   return .f.
else
   return SitEmpre->(cmpReturn(x,,1,.f.))
endif

*****************
Function ayuCodOper(x,opc)
if opc==nil
   opc:= "T"
endif
if empty(x)
   if opc=="A"
      mae_oper->(dbSetFilter({|| activo}))
   endif
   ayuda2("CODIGO DESCRIPCION","CODOP+'¦'+DESCRIP","CODOP","MAE_OPER",{{"Nombre:",2},{"Código:",1}})
   if opc=="A"
      mae_oper->(dbClearFil())
   endif
   return .f.
else
   return mae_oper->(cmpReturn(x,,1,.f.))
endif

Function CodOper(x)
return mae_oper->(cmpReturn(x,{|| DESCRIP},1,.f.))

*************
Function ayumotivos(x)
if empty(x)
   ayuda2("CODIGO DESCRIPCION","STR(MOTIVO)+'¦'+DESCRIP","STR(MOTIVO)","MOTIVOS",{{"Nombre:",2},{"Código:",1}})
   return .f.
else
   return motivos->(cmpReturn(x,,1,.f.))
endif

***************
Function ayumotgast(x)
if empty(x)
   ayuda2("CODIGO DESCRIPCION","STR(CODIGO)+'¦'+DESCRIP","STR(CODIGO)","MOT_GAST",{{"Nombre:",2},{"Código:",1}})
   return .f.
else
   return mot_gast->(cmpReturn(x,,1,.f.))
endif

**************
Function nomcli(x)
return mae_cli->(cmpReturn(x,{|| NOMBRE},1,.f.))

**************
Function ayudamot(x)
if empty(x)
   ayuda2("CODIGO DESCRIPCION","STR(CODIGO)+'¦'+DESCRIP","STR(CODIGO)","MOT_BOLE",{{"Nombre:",2},{"Código:",1}})
   return .f.
else
   return mot_BOLE->(cmpReturn(x,,1,.f.))
endif

