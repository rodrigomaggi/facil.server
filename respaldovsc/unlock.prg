Local aDir:= Directory("*.dbf"), f, i, h, q:= ' '
For I:= 1 To Len(aDir)
    f:= aDir[I,1]
    h:= fOpen(f,2)
    If h!=-1
       fSeek(h,0)
       fRead(h,@q,1)
       if asc(q)<127
          q:= Chr(3)
       else
          q:= chr(131)
       endif
       fSeek(h,0)
       fWrite(h,q,1)
       fClose(h)
    EndIf
EndFor
Return
