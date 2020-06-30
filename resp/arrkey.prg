use n_user
go top
while !Eof()
   if right(password,2)=chr(133)+chr(134)
   else
      field->password:= crip(alltrim(password))
   endif
   dbSkip()
enddo


Function Crip(x)
*** Esta funcion encripta strings y se utiliza actualmente en key.prg
Local I, Rta:= ''
For I:= 1 To Len(x)
    If Asc(SubStr(x,I,1))>127
       Rta+= Chr(Asc(SubStr(x,I,1))-127)
    Else
       Rta+= Chr(Asc(SubStr(x,I,1))+127)
    EndIf
EndFor
Return Rta
