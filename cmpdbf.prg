#include "box.ch"
Parameters NameDoc, InfoDbf
Cls
Struc:= " "
aStru:= {}
L:= " "
If NameDoc==Nil
   NameDoc:= "DbfStru.Doc"
Else
   Do Case
   Case NameDoc == "?"
      ? "Usage: creardbf [Name of Document], [Info]"
      Return
   EndCase
EndIf
If InfoDbf==Nil
   InfoDbf:= 'Informe.Doc'
EndIf
Set Console Off
Set Printer On
Set Printer To (InfoDbf)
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
         If File(dbfName)
            nUse(dbfName,{},.T.)
            dif:= .F.
            Stru2:= DBStruct()
            For J:= 1 To Len(aStru)
                k:= aScan(Stru2,{|x| AllTrim(x[1])==AllTrim(aStru[J,1]) })
                If k==0
                   dif:= .T.
                else
                   if Stru2[K,2]!=aStru[J,2] .or. Stru2[K,3]!=aStru[J,3] .or. Stru2[K,4]!=aStru[J,4]
                      dif:= .T.
                   endif
                   Stru2[K,1]:= ""
                endif
            EndFor
            For J:= 1 To Len(Stru2)
                if !Empty(Stru2[J,1])
                   dif:= .T.
                endif
            EndFor
            Stru2:= DBStruct()
            if dif
               ? "*************************************************"
               ? "Base de datos:",dbfName
               ? "Diferencias      Actual         Anterior"
               For J:= 1 To Len(aStru)
                   k:= aScan(Stru2,{|x| AllTrim(x[1])==AllTrim(aStru[J,1]) })
                   If k==0
                      ? aStru[J,1],aStru[J,2],Str(aStru[J,3],3),Str(aStru[J,4],1)
                      ?? "     /    No existe "
                   else
                      if Stru2[K,2]!=aStru[J,2] .or. Stru2[K,3]!=aStru[J,3] .or. Stru2[K,4]!=aStru[J,4]
                         ? aStru[J,1],aStru[J,2],Str(aStru[J,3],3),Str(aStru[J,4],1)
                         ?? "     /   ",Stru2[K,2],Str(Stru2[K,3],3),Str(Stru2[K,4],1)
                         ?? " (*)"
                      endif
                      Stru2[K,1]:= ""
                   endif
               EndFor
               For J:= 1 To Len(Stru2)
                   if !Empty(Stru2[J,1])
                      ? PadR(Stru2[J,1],16),"No existe   /    "
                      ?? Stru2[J,2],Str(Stru2[J,3],3),Str(Stru2[J,4],1)
                   endif
               EndFor
               ? "*************************************************"
            EndIf
         Else
            ?
            ? DBFNAME
            ? "Esta Base de Datos no existe en el directorio actual!!!"
            ? "Estructura de la misma es:"
            For J:= 1 To Len(aStru)
                ? PadR(aStru[J,1],15),aStru[J,2],aStru[J,3],aStru[J,4]
            EndFor
            ? "*************************************************"
         EndIf
      EndIf
EndDo
Return

