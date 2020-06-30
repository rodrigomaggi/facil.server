#include "print.ch"

Procedure plan()
Local aDatos:= {}, aIndices:= {}

select mae_cuen
set order to 1
Set filter to mc_empre=cod_empre
dbgotop()

aAdd(aDatos,{"CUENTA","M","MC_CODIGO" ,"99.99.99.99.99.99",".F.",".T.",Nil   })
aAdd(aDatos,{"DENOMINACION","F","SDENOM()","@!" ,"modicuenta()",".T.",Nil   })
aAdd(aDatos,{"IMPU","V","MC_IMPU","!" ,".T.",".T.",Nil   })
aAdd(aDatos,{">>>>","F","'>>>>'","@!" ,"altacuenta(1)",".T.",Nil   })
aAdd(aDatos,{"VVVV","F","'VVVV'","@!" ,"altacuenta(2)",".T.",Nil   })

aAdd(aIndices,{"CODIGO:",1,'',.f.,.t.})
aAdd(aIndices,{"DENOM.:",2,'',.f.,.t.})

mae_cuen->(abmTabla(,,,,aDatos,2,,aIndices,{|| .f.}))
//arreglar las cuentas imputables
mae_cuen->(dbgotop())
while mae_cuen->(!eof())
   mae_cuen->(nrlock())
   if tienesubcuenta(mae_cuen->mc_codigo)
      mae_cuen->mc_impu:= "N"
   else
      mae_cuen->mc_impu:= "S"
   endif
   mae_cuen->(dbskip())
enddo
dbunlockall()
dbcommitall()

return

function modicuenta()
local scr:= savescreen()
local getlist:= {}
local xr:= row()
local xc:= col()
xcuenta:= mae_cuen->mc_denom
@ xr,xc say space(len(xcuenta)+10)
@ xr,xc get xcuenta Picture "@!" valid !empty(xcuenta)
read
if lastkey()==13
   mae_cuen->(nrlock())
   mae_cuen->mc_denom:= xcuenta
   mae_cuen->(dbunlock())
   mae_cuen->(dbcommit())
endif
restore screen from scr
return .f.

function tienesubcuenta(x)
local rta:= .f.
local rn:= mae_cuen->(recno())
local i
local pp:= 0
local lauxcod
local xauxcod
  for i:= 16 to 1 step -3
     IF SUBSTR(x,i,2)<>"00"
        pp++
     endif
  endfor
  //del primer 00 buscar el numero q esta libre
  //01.01.00 .00.00.00
  rta:= .f.
  lauxcod:= left(x,pp*3)
  for i:= 1 to 99
     xauxcod:= lauxcod+strzero(i,2)+replicate(".00",5-pp)
     if mae_cuen->(dbseek(cod_empre+xauxcod,.f.))
        rta:= .t.
        exit
     endif
  endfor

  mae_cuen->(dbgoto(rn))
return rta

function altacuenta(xop)
local auxcod:= mae_cuen->mc_codigo
local auxdenom:= mae_cuen->mc_denom
local pp:= 0
local i
local rn:= mae_cuen->(recno())
local rta
local xauxcod
local getlist:= {}
local scr:= saveScreen()
local antimpu:= mae_cuen->mc_impu

  for i:= 16 to 1 step -3
    IF SUBSTR(mae_cuen->mc_codigo,i,2)<>"00"
      pp++
    endif
  endfor

if xop==1
   //del primer 00 buscar el numero q esta libre
   //01.01.00 .00.00.00
   rta:= .f.
   lauxcod:= left(auxcod,pp*3)
   for i:= 1 to 99
      xauxcod:= lauxcod+strzero(i,2)+replicate(".00",5-pp)
      if !mae_cuen->(dbseek(cod_empre+xauxcod,.f.))
         rta:= .t.
         exit
      endif
   endfor
   if rta
      xdenom:= space(30)
      nRecu(5,5,8,70)
      @ 6,6 Say auxcod+" "+auxdenom
      @ 7,6 Say xauxcod Get xdenom Picture "@!" valid !empty(xdenom)
      read
      restore screen from scr
      if lastkey()==13
         mae_cuen->(ndbappend())
	 mae_cuen->mc_empre:= cod_empre
	 mae_cuen->mc_codigo:= xauxcod
	 mae_cuen->mc_denom:= xdenom
	 mae_cuen->mc_impu:= "N"
	 mae_cuen->(dbunlock())
	 mae_cuen->(dbcommit())	 
      else
         mae_cuen->(dbgoto(rn))
      endif
   else
      mae_cuen->(dbgoto(rn))
   endif
else
   //del primer 00 buscar el numero q esta libre
   //01.01.00 .00.00.00
   rta:= .f.
   lauxcod:= left(auxcod,(pp-1)*3)
   for i:= 1 to 99
      xauxcod:= lauxcod+strzero(i,2)+replicate(".00",6-pp)
      if !mae_cuen->(dbseek(cod_empre+xauxcod,.f.))
         rta:= .t.
         exit
      endif
   endfor
   if rta
      xxauxcod:= left(auxcod,((pp-1)*3)-1)+replicate(".00",7-pp)
      mae_cuen->(dbseek(cod_empre+xxauxcod,.f.))      
      xdenom:= space(30)
      nRecu(5,5,8,70)
      @ 6,6 Say xxauxcod+" "+mae_cuen->mc_denom
      @ 7,6 Say xauxcod Get xdenom Picture "@!" valid !empty(xdenom)
      read
      restore screen from scr
      if lastkey()==13
         mae_cuen->(ndbappend())
	 mae_cuen->mc_empre:= cod_empre
	 mae_cuen->mc_codigo:= xauxcod
	 mae_cuen->mc_denom:= xdenom
	 mae_cuen->mc_impu:= "N"
	 mae_cuen->(dbunlock())
	 mae_cuen->(dbcommit())	 
      else
         mae_cuen->(dbgoto(rn))
      endif
   else
      mae_cuen->(dbgoto(rn))
   endif
endif
return .f.


Function sdenom()
local pp:= 0
local i
local rta:= ""
local xxx
local auxcod:= mae_cuen->mc_codigo
local nivel:= 0
//01.01.01.01.01.01
//12345678901234567
for i:= 1 to 6 //el seis si o si es ultimo nivel
  xxx:= substr(auxcod,(i*3)-2,2)
  if xxx<>"00"
     nivel++
  endif
endfor
subcod:= ""
for i:= 1 to nivel-1 //el seis si o si es ultimo nivel
  xxx:= substr(auxcod,(i*3)-2,2)
  subcod+= xxx+"."
  if tienehermanos(subcod,i)
     rta+= "³  "
  else
    rta+= "   "
  endif
endfor
subcod:= left(auxcod,nivel*3)
if tienehermanos(subcod,nivel)
   rta+= "ÃÄ>"
else
   rta+= "ÀÄ>"
endif
return padr(rta+mae_cuen->mc_denom,40)

function tienehermanos(subcod,i)
local rn:= mae_cuen->(recno())
local rta:= .f.
local j
local lcod:= left(subcod,(i*3)-3) //01.01.
local lini:= val(substr(subcod,(i*3)-2,2))+1
for j:= lini to 99
   auxcod:= lcod+strzero(j,2)
   if mae_cuen->(dbseek(cod_empre+auxcod,.f.))
      rta:= .t.
      exit
   endif
endfor
mae_cuen->(dbgoto(rn))
return rta

Procedure planvie()
nombre:={}
linea:={}
codigo:={}
imput:={}
caja:={}
modif:={}
a=1
t=0
fin=0
pp=1
j=0
fu=""
fu2=""
store 0 to global,global1
save screen to pant1
@ 6,00 clear to 21,79
@ 6,40 to 21,40
@ 6,00 TO 21,79 DOUBLE
save screen to pant2
do while .t.
  op = CONFIRM("SELECCIONE:",{' ALTAS ',' BAJAS ',' MODIFICACION ','CONSULTA'})
  if lastkey()=27
    rest screen from pant1
    return
  endif
  modif:={}
  nombre:={}
  linea:={}
  codigo:={}
  imput:={}
  caja:={}
  fin=0
  @ 8,50 to 10,68
  @ 13,42 SAY "CUENTA : "
  @ 15,42 SAY "IMPUTABLE ? : "
  if codigos="S"
    @ 17,42 SAY "CODIGO DE CAJA :"
  endif
  ARBOL()
  do case
     case op=1
       DO WHILE LASTKEY()<>27
         agrega_cuenta()
         REFRESCO()
         pp=pepes(codigo[a])
       ENDDO
       IF FIN<>0
         op2 = CONFIRM("CONFIRMA LOS MOVIMIENTOS :",{' SI ',' NO '})
         if op2=1
           select 2
           set order to 1
           for i=1 to fin
             ndbappend()
             l=ascan(codigo,modif[i])
             replace mc_empre with cod_empre,;
                     mc_codigo with substr(codigo[l],1,17),;
                     mc_denom with nombre[l],;
                     mc_impu with substr(imput[l],1,1),;
                     mc_caja with caja[l]
           next
         else
           Refresco()
         endif
        endif
     case op=2
       do while lastkey()<>27
         baja_cuenta()
         refresco()
         pp=pepes(codigo[a])
       enddo
       IF FIN<>0
         op2 = CONFIRM("CONFIRMA LOS MOVIMIENTOS :",{' SI ',' NO '})
         if op2=1
           select 2
           set order to 1
           for i=1 to fin
             dbseek(cod_empre+modif[i],.F.)
             if found()
               nrlock()
               delete
             endif
           next
           Refresco()
         endif
       endif
     case op=3
       do while lastkey()<>27
         que_cuenta()
         refresco()
         pp=pepes(codigo[a])
       enddo
       IF FIN<>0
         op2 = CONFIRM("CONFIRMA LOS MOVIMIENTOS :",{' SI ',' NO '})
         if op2=1
           select 2
           set order to 1
           for i=1 to fin
             l=ascan(codigo,modif[i])
             dbseek(cod_empre+codigo[l],.F.)
             if found()
               nrlock()
               replace mc_empre with cod_empre,;
                       mc_codigo with substr(codigo[l],1,17),;
                       mc_denom with nombre[l],;
                       mc_impu with substr(imput[l],1,1),;
                       mc_caja with caja[l]
              endif
           next
         endif
        endif
     case op=4
       do while lastkey()<>27
         muestra_cuenta()
         refresco()
         pp=pepes(codigo[a])
       enddo
  endcase
  rest screen from pant2
enddo
RETURN

***************************************
PROCEDURE ARBOL
t=1
aadd(nombre,space(30))
aadd(imput,'  ')
aadd(caja,'   ')
aadd(codigo,'00.00.00.00.00.00')
aadd(linea,' \ PLAN')
select 2
set order to 1
Set filter to mc_empre=cod_empre
go top
do while !eof()
  pp=1
  for i=16 to 1 step -3
    IF SUBSTR(mae_cuen->mc_codigo,i,2)<>"00"
      pp=pp+2
    endif
  next i
  t=t+1
  aadd(nombre,mae_cuen->mc_denom)
  aadd(linea,funan(t,pp)+mae_cuen->mc_denom+replicate(' ',pp*2))
  aadd(codigo,mae_cuen->mc_codigo)
 if mae_cuen->mc_impu="S"
   aadd(imput,"SI")
 else
   aadd(imput,"NO")
 endif
 aadd(caja,mae_cuen->mc_caja)
 skip
enddo
linea_fin()
@ 9,51 say codigo[1]
@ 13,51 SAY substr(nombre[1],1,28)
@ 15,57 SAY imput[1]
if codigos="S"
  @ 17,61 SAY caja[1]
endif
a=achoice(7,1,20,39,linea,'','funcach')
set filter to
RETURN

************************************
FUNCTION FUNAN(valor,otro)
dibu=''
for i=4 to otro step 2
  dibu=dibu+'³ '
next
do case
   case valor=1
     dibu=dibu+'ÚÄ'
   otherwise
     dibu=dibu+'ÃÄ'
endcase
return dibu

*****************************
function funcach
parameters mode,pos,otro
global=pos-otro
global1=otro
do case
   case mode=1
      return 2
   case mode=2
      return 2
   case lastkey()=27
      return 1
   case lastkey()=13
      return 1
   otherwise
      @ 9,51 say codigo[pos]
      @ 13,51 SAY substr(nombre[pos],1,27)
      @ 15,57 SAY imput[pos]
      if codigos="S"
        @ 17,61 SAY caja[pos]
      endif
      return 2
endcase
return

**********************************
PROCEDURE AGREGA_CUENTA
if imput[a]='SI'
  error2('NO SE PUEDEN AGREGAR CUENTAS','A QUIENES SON IMPUTABLES','VERIFIQUE')
else
  if j=6
    error2('NO SE PUEDEN AGREGAR MAS CUENTA','VERIFIQUE')
  else
    op1 = CONFIRM("CONFIRMA:",{' SI ',' NO '})
    if op1=1
      z=funcod()
      cajita=caja[a]
      @ 9,51 say codigo[a]
      @ 13,51 GET nombre[a] PICT "@!S25"
      @ 15,57 GET imput[a] PICT '@!' VALID imput[a]='SI' .or. imput[a]='NO'
      if codigos="S"
        @ 17,61 GET cajita PICT "999" VALID funcaja()
      endif
      read
      if codigos="S"
        caja[a]=cajita
      endif
      if !empty(nombre[a]) .and. !empty(imput[a])
        if ascan(modif,codigo[a])=0
          aadd(modif,codigo[a])
          fin=fin+1
        endif
        pp=pepes(codigo[a])
        linea[a]=funan(a,pp)+nombre[a]
      else
        linea[a]=""
        z=funbor()
      endif
    endif
  endif
endif
return

**********************************
PROCEDURE BAJA_CUENTA
if !hijos()
  select 1
  set order to 3
  dbseek(cod_empre+codigo[a],.F.)
  if found()
    error2('NO SE PUEDE DE DAR DE BAJA','CUENTAS CON MOVIMIENTO','VERIFIQUE')
  else
    op1 = CONFIRM("CONFIRMA:",{' SI ',' NO '})
    if op1=1
      @ 9,51 say codigo[a]
      muestra_cuenta()
      if ascan(modif,codigo[a])=0
        aadd(modif,codigo[a])
        fin=fin+1
      endif
      z=funbor()
    endif
  endif
endif
return

**********************************
function hijos
pp=pepes(codigo[a])
f=substr(codigo[a],1,j*3)
if a+1<=t
  if f=substr(codigo[a+1],1,j*3)
    error2('NO SE PUEDEN DAR DE BAJA ','CUENTAS CON HIJOS','VERIFIQUE')
    return .t.
  endif
endif
return .f.

**********************************
function funcod()
pp=pepes(codigo[a])
st=funval()
t=t+1
asize(nombre,t)
asize(codigo,t)
asize(linea,t)
asize(imput,t)
asize(caja,t)
ains(nombre,a)
nombre[a]=space(30)
ains(imput,a)
imput[a]="SI"
ains(caja,a)
caja[a]='   '
ains(codigo,a)
codigo[a]=fu+st+fu2
ains(linea,a)
linea[a]=""
agrega_arbol()
return

**********************************
function funbor()
if len(codigo)>1
   t=t-1
   adel(nombre,a)
   adel(imput,a)
   adel(caja,a)
   adel(codigo,a)
   adel(linea,a)
   asize(nombre,t)
   asize(codigo,t)
   asize(linea,t)
   asize(imput,t)
   asize(caja,t)
endif
refres_sin()
return

*********************************
function funval
fu=substr(codigo[a],1,j*3)
fu1:=fu2:=substr(codigo[a],j*3+3)
po=int(val(substr(codigo[a],j*3+2,j*3+4)))
po1=if(po<10,'0'+str(po,1),str(po,2))
a=ascan(codigo,fu+po1+fu1)
do while a<>0
    ant=ascan(codigo,fu+po1+fu1)
    poant=po1
    fu=substr(codigo[a],1,j*3)
    fu1=substr(codigo[a],j*3+3)
    po=int(val(substr(codigo[a],j*3+1,j*3+3))+1)
    po1=if(po<10,'0'+str(po,1),str(po,2))
    a=ascan(codigo,fu+po1+fu1)
enddo
a=ant+1
if ant<>1 .and. a<=t
  do while fu=substr(codigo[a],1,j*3)
    a=a+1
    if a>t
      exit
    endif
  enddo
endif
return (if(po<10,'0'+str(po,1),str(po,2)))

*********************************
function funv
fu=substr(codigo[a],1,j*3)
fu1=substr(codigo[a],j*3+3)
po=int(val(substr(codigo[a],j*3+2,j*3+4)))
do while ascan(codigo,substr(codigo[a],1,j*3)+if(po<10,'0'+str(po,1),str(po,2))+substr(codigo[a],j*3+3))<>0
  do while .t.
    if fu=substr(codigo[a],1,j*3)
      a=a+1
    else
      exit
    endif
  enddo
po=int(val(substr(codigo[a],j*3+2,j*3+4))+1)
a=a+1
enddo
a=a-1
return (if(po<10,'0'+str(po,1),str(po,2)))

*********************************
function pepes
param valor
pp=1
j=0
for i=16 to 1 step -3
 IF SUBSTR(valor,i,2)<>"00"
   pp=pp+2
   j=j+1
endif
next i
return pp

*********************************
PROCEDURE QUE_CUENTA
if a<>1
  pp=pepes(codigo[a])
  nomant=nombre[a]
  imant=imput[a]
  cajant=caja[a]
  cajita=caja[a]
  @ 13,51 GET nombre[a] PICT "@!S25"
  @ 15,57 GET imput[a] PICT "@!" VALID FUNIMPUT()
  if codigos="S"
    @ 17,61 GET cajita PICT "999" VALID funcaja()
  endif
  read
  if lastkey()<>27
    if codigos="S"
       caja[a]=cajita
    endif
    if nomant<>nombre[a] .or. imant<>imput[a] .or. cajant<>caja[a]
      if ascan(modif,codigo[a])=0
        aadd(modif,codigo[a])
        fin=fin+1
      endif
      pp=pepes(codigo[a])
      linea[a]=funan(a,pp)+nombre[a]
    endif
  endif
endif
return

**********************************
procedure funimput
if imput[a]='SI'
  pp=pepes(codigo[a])
  f=substr(codigo[a],1,j*3)
  if a+1<=t
    if f=substr(codigo[a+1],1,j*3)
      error2('NO SE PUEDE MODIFICAR','POR TENER HIJOS','VERIFIQUE')
      return .f.
    endif
  endif
  return .t.
elseif imput[a]='NO'
  return .t.
endif
return .f.

**********************************
procedure agrega_arbol
linea[a]=funan(a,pp)+nombre[a]
refres_sin()
return

**********************************
procedure muestra_cuenta
@ 13,51 SAY substr(nombre[a],1,27)
@ 15,57 SAY imput[a]
if codigos="S"
  @ 17,61 SAY caja[a]
endif
return

**********************************
PROCEDURE REFRESCO
linea_fin()
a=achoice(7,1,20,39,linea,'','funcach',global)
RETURN

**********************************
PROCEDURE REFRES_SIN
linea_fin()
keyboard(chr(13))
achoice(7,1,20,39,linea,'','funcach1',global)
RETURN

*********************************
function funcach1
param modo,pos,otro
return 1

***********************************
PROCEDURE LINEA_FIN
if t<>1
  pp=pepes(codigo[t])
  dibu='ÀÄ'
  for i=4 to pp step 2
    dibu=dibu+'ÁÄ'
  next
  linea[t]=dibu+nombre[t]
  if t>2 .and. op=1
    dibu=''
    pp=pepes(codigo[t-1])
    for i=4 to pp step 2
    dibu=dibu+'³ '
    next
    dibu=dibu+'ÃÄ'
    linea[t-1]=dibu+nombre[t-1]
  endif
endif
return

******************************
FUNCTION FUNCAJA

IF ASCAN(CAJA,CAJITA)<>0 .AND. ASCAN(CAJA,CAJITA)<>A .AND. !EMPTY(CAJITA)
  ERROR('CODIGO DE CAJA EXISTENTE','VERIFIQUE !')
  RETURN .F.
ENDIF
RETURN .T.


