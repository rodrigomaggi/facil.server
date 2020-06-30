
Function abm_entidad()

Local aDatos:= {}, aIndices:= {}

if !n_Login()
   Return
endif

aAdd(aDatos,{"ID"                  ,"V","ID"             ,"9999999999"    ,".T.",".T."               ,"NuevoId()" })
aAdd(aDatos,{"ENTIDAD"             ,"M","NOMBRE"         ,"@!"            ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"TIPO;CONTR"          ,"M","TIPORESP"       ,"9"             ,".T.","pAyuIva(TipoResp,CondicionIva)"   ,"1"   })
aAdd(aDatos,{"TIPO;CONTR"          ,"V","VERTR(TIPORESP)","@!"            ,".T.",".T."               ,NIL   })
aAdd(aDatos,{"CUIT"                ,"M","CUIT"           ,"99-99999999-9" ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"ING.BRUTOS"          ,"M","INGBRU"         ,"9999999999999" ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"DOMICILIO"           ,"M","DOMICILIO"      ,"@!"            ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"LOCALIDAD"           ,"M","LOCALIDAD"      ,"@!"            ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"PROVINCIA"           ,"M","PROVINCIA"      ,"@!"            ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"TELEFONO"            ,"M","TELEFONO"       ,"@!"            ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"SUBCUENTAS"          ,"F","'ENTER'"        ,"@!"            ,"SubCuentas(id)",".T."        ,Nil   })


aAdd(aIndices,{"NOMBRE:",2,'',.f.,.f.})
aAdd(aIndices,{"CUIT:"  ,3,'',.f.,.t.})
aAdd(aIndices,{"ID:"    ,1,'',.t.,.t.})

proveed->(abmTabla(,,,,aDatos,2,,aIndices))
return

Function subcuentas(x)

Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"PROVEEDOR"           ,"V","PROV_ID"             ,"9999999999"         ,".T.",".T."  ,"PROVEED->ID"    })
aAdd(aDatos,{"ID"                  ,"M","ID"                  ,"@!"                 ,".T.",".T."  ,Nil   })
aAdd(aDatos,{"PERSONA"             ,"M","PERSONA"             ,"@!"                 ,".T.",".T."  ,Nil   })
aAdd(aDatos,{"FEC.ALTA"            ,"M","FECHA"               ,""                   ,".T.",".T."  ,"myDate()"   })

aAdd(aIndices,{"ID:",servpers->(indexcount())+1,'',.t.,.t.})

servpers->(abmTabla(,,,,aDatos,0,,aIndices,nil,{2,Str(x,10),"prov_id=="+AllTrim(Str(x,10)),".t.","ID"}))

Return nil

Function AyuSubCuentas(x,nProv_Id,t)
local rta:= .f.
if empty(x)
   xxProv_id:= nProv_id
   servpers->(dbSetFilter({|| prov_id==xxProv_id}))
   ayuda2("CODIGO DESCRIPCION","ID+'¦'+PERSONA","ID+chr(13)","SERVPERS",{{"Código:",1}})
   servpers->(dbclearfil())
   rta:= .f.
else
   rta:= servpers->(cmpReturn(str(nProv_id,10)+x,,4,.f.))
   if rta
      @ row(),col()+2 Say servpers->persona
      t:= fstday(fstday(eservper->fecha)-1)
   endif      
endif

Return rta


Function VerTr(x)
local rta:= "    "
if x>0 .and. x<=len(aCIva)
   rta:= aCIVA[x]
endif
Return rta

Function NuevoId()
local rta
local rn:= recno()
local or:= indexord()
dbsetorder(1)
dbgobottom()
rta:= id+1
dbSetOrder(or)
dbGoto(rn)
return rta

Function pAyuIva(lCondIva,lCondicionIva)
if lCondIva>=1 .and. lCondIva<=len(lCondicionIva)
   Return .t.
else
   lCondIva:= Confirm("Seleccione",lCondicionIva,5,50,"M")
   Field->TipoResp:= lCondIva
   Return .f.
endif
