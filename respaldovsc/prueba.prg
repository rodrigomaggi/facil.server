
REQUEST DBFNTXAX
AX_SetRdd("DBFNTXAX")
carred(.f.)

xdni:= 0
codop:= space(3)
nrocred:= 0
while .t.
   @ 5,5 say "dni:" get xdni picture "99999999"
   @ 6,5 say "codigo:" get codop
   @ 7,5 say "numero:" get nrocred
   read
   if lastkey()==27
      exit
   endif
   if estaEnSeven(xdni,(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)))
      error("esta en seven")
   endif
enddo
return

Function estaenseven(xDni,credi)
local mDni:= StrTran(Str(xDni,8),' ','0'),rta:= .f.
if moroso->(cmpReturn(mDni))
   while moroso->(!eof() .and. doc==mdni)
      if moroso->adh=="1349" .and. (credi==nil .or. transfoCred(alltrim(moroso->cred))==transfoCred(alltrim(credi)))
         rta:= .t.
         exit
      endif
      moroso->(dbSkip())
   enddo
endif
Return rta

Function TransfoCred(x)
local rta:= ''
rta:= SacaBarra(x)
rta:= SacaGuion(rta)
rta:= SacaCeros(rta)
Return rta

Function SacaBarra(x)
local p:= at('/',x)
if p>0
   Return Left(x,p-1)
endif
Return x

Function SacaGuion(x)
local p:= at('-',x)
if p>0
   Return Left(x,p-1)
endif
Return x

Function SacaLetras(x)
local buff:=allTrim(x),i,rta:= ''
for i:= 1 to len(buff)
   if isDigit(subStr(buff,i,1))
      rta+= subStr(buff,i,1)
   endif
endFor
Return rta

Function SacaCeros(x)
local buff:=allTrim(x),i,rta:= ''
if left(buff,1)=='0'
   for i:= 1 to len(buff)
      if subStr(buff,i,1)!='0'
         exit
      endif
   endFor
   if i>len(buff)
      rta:= ""
   else
      rta:= subStr(buff,i)
   endif
else
   rta:= buff
endif
Return rta
