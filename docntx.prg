Set Console Off
Set Printer On
Set Printer To "NTXSTRU.DOC"
sele 1
use bases index bases1
While !Eof()
   ? '**************************************************'
   ? Alias,'  ----> ',Camino
   For I:= 1 To 9
      if Empty(FieldGet(FieldPos("Indice"+AllTrim(Str(I)))))
         exit
      endif
      ? FieldGet(FieldPos("Indice"+AllTrim(Str(I)))),' >>>> ',FieldGet(FieldPos("Clave"+AllTrim(Str(I))))
   EndFor
   ?
   Skip
EndDo
Set Printer To
Set Printer Off
Set Console On
Close Data
Return
