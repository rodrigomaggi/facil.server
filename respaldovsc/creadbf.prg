#include "box.ch"
Parameters NameDoc
Cls
Struc:= " "
A:= .F.
aStru:= {}
L:= " "
If NameDoc==Nil
   NameDoc:= "DbfStru.Doc"
Else
   Do Case
   Case NameDoc == "?"
      ? "Usage: creardbf [All | file input]"
      Return
   Case Upper(NameDoc) == "ALL"
      A:= .T.
      NameDoc:= "DbfStru.Doc"
   EndCase
EndIf
Struc:= MemoRead(NameDoc)
While Len(Struc)>0
      L:= Left(Struc,At(Chr(13),Struc)-1)
      Struc:= SubStr(Struc,At(Chr(13),Struc)+2)
      If Left(L,1)=="*"
         && Comienza una dbf
         aStru:= {}
         L:= Left(Struc,At(Chr(13),Struc)-1)
         Struc:= SubStr(Struc,At(Chr(13),Struc)+2)
         Struc:= SubStr(Struc,At(Chr(13),Struc)+2)
         dbfName:= SubStr(L,At(":",L)+2)
         L:= Left(Struc,At(Chr(13),Struc)-1)
         Struc:= SubStr(Struc,At(Chr(13),Struc)+2)
         While Left(L,1)!="*"
               FN:= SubStr(L,01,16)
               FT:= SubStr(L,17,01)
               FL:= Val(SubStr(L,24,05))
               FD:= Val(SubStr(L,35,05))
               aAdd(aStru,{ FN, FT, FL, FD })
               L:= Left(Struc,At(Chr(13),Struc)-1)
               Struc:= SubStr(Struc,At(Chr(13),Struc)+2)
         EndDo
         If A .Or. Confirm("Crear "+dbfName+":",{"Si","No"})==1
            @ 10,0 Say PadC(dbfName,80) Color "W+"
            If File(dbfName)
               FErase("auxdbf.old")
               Use (dbfName)
               Copy To auxdbf.old
               Use
               DBCreate(dbfName, aStru)
               Use (dbfName)
               Append From auxdbf.old
               Use
               FErase("auxdbf.old")
            Else
               DBCreate(dbfName, aStru)
            EndIf
         EndIf
      EndIf
EndDo
Return

