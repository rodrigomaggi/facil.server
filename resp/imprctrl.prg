**************************************************************
*  Rutinas para control de impresoras / formularios
*  O&S 1995 .fe.
**************************************************************

*** status de impresora ***
Static _papelact:=0  //papel actual
Static _ultlin :=66 //ultima linea (depende de la anterior)
Static _formact:=0 // codigo de formulario actual

******************************

Function PonImpForm(pstat,nform,nimpre,npapel)
// Setea el numero de impresora para un formulario 'form',
// en la comput. 'pstat'(sinil,=left(NetName(),12)) ,
// lo pasa a la impresora numero 'nimpre'
// con el 'npapel' dado, (sinil, lo toma del papel activo en impresor)
// si no existe, lo agrega , equivale a altas/modif. de FORMAPA.DBF
// devuelve: 0 no error
//           1 impresora no activa o no se encontro
local sl:=select()
if npapel==nil
     nuse("impresor",{"impreso1"},.t.,.t.)
     dbseek(nimpre,.f.)
     if found()
         if impresor->activa
              npapel:=impresor->papel
           else
               nuse()
               select (sl)
               return 1
         endif
      else
         nuse()
         select (sl)
         return 1
     endif
     nuse()
endif
if pstat==nil
   pstat:=left(NetName(),12)
endif
nuse("formapa",{"formapa1"},.t.,.t.)
dbseek(pstat+str(nform,4),.f.)
if !found()
   ndbappend()
 else
   nrlock()
endif
replace p_station with pstat,formulario with nform,impresora with nimpre,;
        papel with npapel
dbunlock()
dbcommit()
nuse()
select (sl)
return 0

Function ObtNimpre(form,pstat)
// retorna el numero de recurso de impresora para un formulario dado
// y computadora (opcional, la actual por defecto)
// form: campo clave en recurso
// retorna 0 si no encuentra ninguna
local sl:=select(),rta:=0
if pstat==nil
   pstat:=left(NetName(),12)
endif
nuse("formapa",{"formapa1"},.t.,.t.)
dbseek(pstat+str(form,4),.f.)
if found()
   rta:=formapa->impresora
 else
   rta:=0
endif
nuse()
SELECT (SL)
return rta

Function ObtTimpre(nimpre)
// retorna el numero de tipo de impresora
// a partir de su numero de recurso
// 0 si no encuentra ninguna o no esta activa
local sl:=select(),rta:=0
nuse("impresor",{"impreso1"},.t.,.t.)
dbseek(nimpre,.f.)
if found() .and. impresor->activa
   rta=impresor->tipo
 else
   rta=0
endif
nuse()
select (sl)
return rta

Function ObtNomimpre(nimpre)
// retorna el nombre de impresora
// a partir de su numero de recurso
// 0 si no encuentra ninguna o no esta activa
local sl:=select(),rta:=0
nuse("impresor",{"impreso1"},.t.,.t.)
dbseek(nimpre,.f.)
if found() .and. impresor->activa
   rta=impresor->descrip
 else
   rta=""
endif
nuse()
select (sl)
return rta

Function ObtPimpre(nimpre)
// retorna el numero de tipo de papel
// a partir del numero de recurso de la impresora
// 0 si no encuentra ninguno / impresora no activa
local sl:=select(),rta:=0
nuse("impresor",{"impreso1"},.t.,.t.)
dbseek(nimpre,.f.)
if found() .and. impresor->activa
   rta=impresor->papel
 else
   rta=0
endif
nuse()
select (sl)
return rta

Function GetUltLPap(npapel)
// retorna el numero de lineas (imprimibles) del papel numero npapel
// 60 si no lo encuentra
local sl:=select(),rta:=60
nuse("papel",{"papel1"},.t.,.t.)
dbseek(npapel,.f.)
if found()
   rta=alto_Filas-Jumpifless
 else
   rta=0
endif
nuse()
select (sl)
return rta

Function ObtTparaF(nform,pstat)
// devuelve el numero de tipo de impresora para un formulario dado
// y para una computadora (opcional) dada
return ObtTImpre(ObtNimpre(nform,pstat))

Function ObtPuerImpre(nimpre,pstat)
// devuelve el puerto de salida para el form. nimpre en la maq. psal (opc.)
local sl:=select(),rta
if pstat==nil
   pstat:=left(NetName(),12)
endif
nuse("impmapa",{"impmap1"},.t.,.t.)
dbseek(pstat+str(nimpre,2),.f.)
if found()
   rta=puerto
 else
   rta="LPT1"
endif
nuse()
select (sl)
return rta


Function ObtPuertoForm(nform,pstat)
// devuelve el puerto de salida para un formulario dado
// en la maq. dada (opcional)
return ObtPuerImpre(ObtNimpre(nform,pstat),pstat)

Function ObtUltLin()
// rutina que devuelve la ultima linea disponible en la hoja
return _UltLin

Function ObtPForm(form,pstat)
// devuelve el papel para un formulario
local sl:=select(),rta:=0
if pstat==nil
   pstat:=left(NetName(),12)
endif
nuse("formapa",{"formapa1"},.t.,.t.)
dbseek(pstat+str(form,4),.f.)
if found()
   rta:=formapa->papel
 else
   rta:=0
endif
nuse()
SELECT (SL)
return rta

Function ObtNomPapel(npapel)
local sl:=select(),rta:=0
nuse("papel",{"papel1"},.t.,.t.)
dbseek(npapel,.f.)
if found()
   rta:=papel->descrip
 else
   rta:=0
endif
nuse()
select (sl)
return rta

Function ObtNomPForm(form,pstat)
// devuelve nombre del papel para un formulario
local np:=ObtPForm(form,pstat)
return ObtNomPapel(np)

Function SetFormPap(form,pstat)
// setea las estaticas sobre tipo y ultima linea del papel
// de un formulario y computadora determinada (opcional)
// devuelve el tipo de papel
_papelact=ObtPForm(form,pstat)
_ultlin:=GetUltLPap(_papelact)
_formact:=form
return _papelact

Function ResetFormPap()
_papelact:=0  //papel actual
_ultlin :=66 //ultima linea
_formact:=0
return

Function ObtNomFormu(nform)
local sl:=select(),rta
nuse("recursos",{"recurso1"},.t.,.t.)
dbseek(nform,.f.)
if found()
   rta=recursos->descrip
 else
   rta=""
endif
nuse()
select (sl)
return rta

Function ObtnomPimpre(n)
// retorna el nombre del papel en impresora n
// '' si no lo encuentra
local sl:=select(),rta:='',p
p:=ObtPimpre(n)
nuse("papel",{"papel1"},.t.,.t.)
dbseek(p,.f.)
if found()
   rta=descrip
 else
   rta=''
endif
nuse()
select (sl)
return rta

Function SeleFormu()
// cuadro de dialogo que
// permite elegir la impresora y tipo de papel para
// el formulario nform en la maquina actual
local scr:=savescreen(),sl:=select(),getlist:={}
   y:=12
   x:=10
nform:=_formact
if nform=0
   return
endif
cajas(y-1,x-1,y+3,x+60)
@y,x     say "зд Formulario: "+padr(ObtNomFormu(nform),44)
@y+1,x   say "Ё  Impresora                            Papel              "
@y+2,x   say "ю>                                                         "
save scre to tscre1
set cursor on
clear typeahead
// viejos ....
set cursor on
clear typeahead
im:=ObtNImpre(nform)
imt:=ObtNomImpre(im)
np1:=ObtNomPForm(nform)
nup:=ObtPForm(nform)
@y+2,x+3 get im picture "99" valid {||xx:=.t.,say(left(ObtNomImpre(im),24),y+2,x+6),xx}
@y+2,x+6 say left(imt,24)
@y+2,x+34 get nup picture "999" valid {||xx:=.t.,say(left(ObtNomPapel(nup),24),y+2,x+38),xx}
@y+2,x+38 say left(np1,20)
read
PonImpForm(,nform,im,nup)
select (sl)
rest scre from scr
return
