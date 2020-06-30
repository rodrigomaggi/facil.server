Parameters NameDoc, NameDbf, NameSdbf, NameSfie,NameSind
Local dir, I, J
if NameSdbf==nil
   NameSdbf:="DbfStru.dbf"
endif
if at('.',NameSdbf)=0
    NameSdbf=NameSdbf+".DBF"
endif
if NameSfie==nil
   NameSfie:="Dbfield.dbf"
endif
if at('.',NameSfie)=0
    NameSfie=NameSfie+".DBF"
endif
if NameSind==nil
   NameSind:="DbIndice.dbf"
endif
if at('.',NameSind)=0
    NameSind=NameSind+".DBF"
endif
If NameDoc==Nil
   NameDoc:= "DbfStru.Doc"
Else
   If NameDoc == "?"
      ? "Usage: docdbf [ PRINTER | Name Document], [Name Dbfs], [Name SuperDBF]"
      ? "              [Name SuperFie], [name SuperInd]"
      Return
   EndIf
EndIf
If NameDbf==Nil
   NameDbf:= "*"
EndIf
Dir:= Directory(NameDbf+".dbf")
Set Console Off
Set Printer On
If Upper(NameDoc)!="PRINTER"
   Set Printer To (NameDoc)
EndIf
For I:= 1 To Len(Dir)
    Use (Dir[I,1]) Shared
    if Dir[i,1]#left(NameSdbf,8) .or. Dir[i,1]#"DBFSTRU"
        ? "********************************************************************"
        ? "Estructura de la base de datos:",Dir[I,1]
        ?
        Stru:= dBStruct()
        For J:= 1 To Len(Stru)
            ? PadR(Stru[J,1],15),Stru[J,2],Stru[J,3],Stru[J,4]
        EndFor
        ? "********************************************************************"
        ?
        ?
    endif
EndFor
Close Data
/*
set printer off
set printer to
set console on
if file(NameSdbf) then
 ?"El archivo de registro de bases, "+NameSdbf+" ya existe, actualizando..."
else
 dbcreate(Namesdbf,{ {"NUMERO","N",4,0},{"NOMARCH","C",12,0},{"DESCRIP","C",32,0},;
                     {"ABREV","C",16,0}}
endif
 dbcreate(Namesfie,{ {"BASE","N",4,0},{"NUMCAMP","N",3,0},{"NOMBRE","C",10,0},;
                      {"TIPO","C",1,0}, {"LONGITUD","N",3,0}, {"DECIMALES","N",3,0}}
 dbcreate(Namesind,{ {"BASE","N",4,0},{"NUMIND","N",3,0},{"NOMARCH","C",12,0},{"DESCRIP","C",24,0},;
                      {"EXPRESION","C",64,0}}
nUse(namesdbf,,.f.,.t.)
nUse(namesfie,,.f.,.t.)
nUse(namesind,,.f.,.t.)
*/
return