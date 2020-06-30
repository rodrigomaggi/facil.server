#INCLUDE "print.ch"

Procedure ABM_Listas()

Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"LISTA"               ,"V","LISTA"          ,"99999"     ,".T.",".T."               ,"xlista" })
aAdd(aDatos,{"DNI"                 ,"M","DNI"            ,"99999999"  ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"TIPO"                ,"M","TIPODOC"        ,"9"         ,".T.",".T."               ,"3"   })
aAdd(aDatos,{"APELLIDO Y NOMBRE(S)","M","NOMBRE"         ,"@!"        ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"SEXO"                ,"M","SEXO"           ,"!"         ,".T.","Sexo$mf"           ,Nil   })
aAdd(aDatos,{"FECHA;NACIM."        ,"M","FECNAC"         ,""          ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"DOMICILIO"           ,"M","DOMICILIO"      ,"@!"        ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"BARRIO"              ,"M","BARRIO"         ,"9999"      ,".T.","AyuBarrios(BARRIO)",Nil   })
aAdd(aDatos,{"NOMBRE"              ,"V","BARRIOS(BARRIO)","@!"        ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"CODIGO;POSTAL"       ,"M","CPOSTAL"        ,"9999999999",".T.",".T."               ,"5000"})
aAdd(aDatos,{"TELEFONO"            ,"M","TELEFONO"       ,"@!"        ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"LOCALIDAD"           ,"M","LOCALIDAD"      ,"@!"        ,".T.",".T."               ,"CBA" })

aAdd(aIndices,{"NOMBRE:",2,'',.f.,.f.})
aAdd(aIndices,{"DNI:"   ,1,'',.f.,.f.})

mf:= "MF"

if !n_Login()
   Return
endif
if !Autorizado("SUPER")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
/*
           ORDSETFOCUS(ffiltro[1])
           DbSeek(ffiltro[2],.T.)
           wcondi:=ffiltro[3]
           fcondi:=ffiltro[4]
           icondi:=ffiltro[5]
xfiltro:= {orden,seek,while,for,icondi}
*/
xlista:= 1
xfiltro:= {2,xlista,"lista=="+str(xlista),".t.","dni"}
liscli->(abmTabla(,,,,aDatos,2,,aIndices,,xfiltro))
Return

