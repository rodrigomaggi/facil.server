/*
Sistema de Comisiones
1) Armar:
* Grupo de Vendedores
* Grupo de Autorizantes
* Grupo de Confirmadores

2) Llevar un control de que personas estaban en un grupo x en un momento x

(Ver Archivo WorkGrp.dbf)

3) Los premios para el vendedor:
* Creditos Otorgados: 3 pesos para el que pidio el informe (segun el codigo
es el importe y tambien por rango de capital otorgado)
* Por adelanto va por rango de capital otorgado y para determinado plan
* Por tarjeta entregada y se paga a quien cargo la solicitud

4) Los premios para el que Autoriza:
* Se paga a quien autorizo el credito y el valor tambien depende de la linea
de creditos.
* Si ellos mismos confeccionan el credito o el adelanto tienen comision por
vendedor a parte de la comision por verificador pero con otro valor.

5) Los premios para Confirmaciones: se reparte un 15% del total que se paga
a los vendedores. y se reparte en forma proporcional para todos los que hayan
trabajado en el periodo solicitado. y eso tiene que ver con el Reloj de Marca-
cion y Si la persona pertenecia al grupo de Confirmadores en ese periodo.
para que sea un sistema en forma proporcionada hay que considerar que:
a) no es igual el trabajo un dia que se pidieron 5 verificaciones que un dia
que se pidieron 15 entonces hay que sumar el total de verificaciones que se
hacen en un periodo de tiempo y eso es el 100% de la produccion
luego dia por dia se calcula cuanto es la produccion de ese dia, la sumatoria
de producciones es igual al 100%
b) Se calcula en base al punto anterior el monto que se reparte por dia, y
luego se ve quien trabajo ese dia en los turnos mañana y tarde y se saca la
proporcion.
c) los sabados se considera media jornada, tanto para el punto a como para el
punto b.
d) Los premios se pagan en base a creditos otorgados y no sobre los informes
y se basan en la fecha en que se dio el credito.

6)Si el credito va a legales hay que definir todavia como se lo va a trabajar...

Programas

* LstComi
  //va sumando todos los creditos que encajan con el archivo de comisiones
  //de una fecha determinada y se verifica si esa persona pertenece al grupo
  //de vendedores y/o al de autorizadores el dia que se cargo el credito
  //a su vez se van contando los creditos que se otorgan dia por dia y
  //quienes estan en el grupo de confirmadores ese dia con esos datos se arma
  //la liquidacion a los confirmadores


Funciones

* userwork(user_id,group_id,day) ---> N no M mañana T Tarde D dia
* whowork(group_id,day) ----> Array de Quienes Trabajaron ese dia y en que turnos
* getComis(tipo,codop,cuotas,capital) -----> un array con las comisiones vendedor,
                                             autorizante y autorizante como vendedor
* getVendedor()
* getAutoriz()

Definicion de Archivos
WorkGrp.dbf
ID      C 8    (corresponde al usuario)
FECHA   D 8    (Fecha que ingreso o finalizo en el grupo)
DIA     D 8    (Dia en que se cargo el dato)
HORA    C 8    (Hora en que se cargo el dato)
TURNO   C 1    (M Mañana. T Tarde)
GRUPO   C 1    (V Vendedores. A Autorizantes. C Confirmaciones)
ESTADO  C 1    (I Inicio, F Fin)
USER_ID C 8    (Usuario que cargo este dato)

Comision.dbf
Tipo      C 8    (C por Credito, A por Adelanto, T por tarjeta)
CodOp     C 3    (Linea de Credito. Solo para tipo C)
CuotIni   N 2    (Ambos campos es para determinar el rango de
CuotFin   N 2     plan que abarcan sea para Creditos o Adelantos)
CapIni    N 10,2 (Ambos campos es para determinar el rango de capital
CapFin    N 10,2 que abarcan sea para Creditos o Adelantos)
ComiVend  N 10,2 (Importe fijo que se paga por esta operacion a los vendedores)
ComiAuto  N 10,2 (Importe fijo que se paga por esta operacion a los Autorizantes)
ComiAutV  N 10,2 (Adicional al Autorizante que tambien vendio la operacin)

*/

#include "print.ch"
#include "inkey.ch"

Procedure LstComiPT()
//listar las tarjetas entregadas por roman
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
xFec1:= myDate()-(dow(myDate()))
xFec2:= myDate()
nRecu(5,5,10,70)
@ 6,6 Say "Fecha Desde:" Get xFec1
@ 7,6 Say "Fecha Hasta:" Get xFec2 valid xFec2>=xFec1
Read
if lastkey()==27
   return
endif
cant:= 0
startprn(,1)
? "Fecha:",myDate(),time()
? "Tarjetas entregadas por promociones:",xfec1,xfec2
select enviost
dbsetorder(3)
dbseek(dtos(xFec1),.t.)
while !eof() .and. fecdev<=xFec2
   if entsal=="E" .and. solic==-1
      ? fecdev,recibo_id,ntarj
      cant++
   endif
   dbskip()
enddo
? "Total tarjetas entregadas:",str(cant,10)
dbsetorder(1)
eject
endprn()
Return

Procedure LstComi()
Local aReng:= {}
Local i
Local xpos
Local txv
Local aConfirm
if !n_Login()
   Return
endif
lCierre:= .f.
if Autorizado("EXTRASUP")
   ltotal:= .t.
   minf:= fstDay(fstDay(myDate())-1)
   xFec1:= fstDay(fstDay(myDate())-1)
   xFec2:= fstDay(myDate())-1
   if confirm("Cierra el mes?",{"No","Si"})==2
      lCierre:= .t.
   endif
else
   ltotal:= .f.
   //minf:= ctod("01/09/2006")
   minf:=  fstDay(myDate())
   xFec1:= fstDay(myDate())
   xFec2:= myDate()
endif

xDeta:= "N"

xoper:= n_userid()

if lCierre
   //ver si el periodo no esta cerrado ya
   comiliq->(dbsetorder(1))
   comiliq->(dbseek(dtos(xFec2+1),.t.))
   if fstday(comiliq->fecha)==xFec2+1
      Error("Periodo ya liquidado")
      return
   endif
   if Confirm("Confirma cierre de mes de "+cmonth(xFec1)+"?",{"Si","No"})<>1
      return
   endif
else
   nRecu(5,5,10,70)
   @ 6,6 Say "Fecha Desde:" Get xFec1 valid xFec1>=minf
   @ 7,6 Say "Fecha Hasta:" Get xFec2 Valid xFec2>=xFec1
   @ 8,6 Say "Detallado?" Get xDeta Picture "!" valid xDeta$"SN"
   Read
   if lastkey()==27
      return
   endif
endif
aReng:= {}
aComisConf:= {}
aComis:= {}
tCreditos:= 0
tComiVend:= 0
tComiAuto:= 0
aConfirm:= {}
if ltotal
   if lcierre
      StartPrn(.f.,1)
      ? "Periodo Cerrado",xFec1,xFec2
   else
      StartPrn(,1)
   endif
else
   StartPrn(.t.,1)
endif
h:= 1

/// creditos

Select Mae_cred
dbSetOrder(4)
dbSeek(dtos(xFec1),.t.)
while !eof() .and. fecalta<=xFec2
   auxDia:= fecalta
   dCreditos:= 0
   //dComiVend:= 0
   dComiAuto:= 0
   say(dtoc(auxdia),1,1)
   While !eof() .and. fecalta==auxdia
      xComiVend:= 0
      xComiAuto:= 0
      xComiVend1:= 0
      xComiAuto1:= 0
      xComiVend2:= 0
      xComiAuto2:= 0
      xAuto:= GetAutoriz()
      if !empty(xAuto)
         if userwork(xAuto,"A",fecalta)!="N"
            xVend:= _GetVendedor()
            if !empty(xVend[1])
               /////
               vdivi:= 2
               if auxdia>=ctod("11/01/2007")
                  xVend2:= mae_cred->userid
                  xVend1:= xVend[1]
                  if xVend[6]
                     //es por telefono
                     if auxdia>xVend[2]+10
                        //no le pago al que tomo los datos si pasaron
                        //mas de 10 dias
                        xVend1:= ""
                        vdivi:= 1
                     endif
                  endif
               else
                  xVend1:= xVend[1]
                  xVend2:= ""
                  vdivi:= 1
               endif
               /////
               aComi:= GetComis("C",codop,cuotas,capital)
               if xVend1==xVend2
                  xVend2:= ""
                  vdivi:= 1
               endif
               //ver si el que vendio pertenecia al grupo de autorizadores
               if !empty(xVend1)
                  esAuto:= userwork(xVend1,"A",fecalta)<>"N"
                  if esAuto
                     xComiVend+= aComi[3]/vdivi
                     xComiVend1+= aComi[3]/vdivi
                  else
                     xComiVend+= aComi[1]/vdivi
                     xComiVend1+= aComi[1]/vdivi
                  endif
                  xComiAuto+= aComi[2]/vdivi
                  xComiAuto1+= aComi[2]/vdivi
               endif
               if !empty(xVend2)
                  esAuto:= userwork(xVend2,"A",fecalta)<>"N"
                  if esAuto
                     xComiVend+= aComi[3]/vdivi
                     xComiVend2+= aComi[3]/vdivi
                  else
                     xComiVend+= aComi[1]/vdivi
                     xComiVend2+= aComi[1]/vdivi
                  endif
                  xComiAuto+= aComi[2]/vdivi
                  xComiAuto2+= aComi[2]/vdivi
               endif
            endif
         endif
      endif
      if xComiVend+xComiAuto>0
         tCreditos++
         dCreditos++
         //dComiVend+= xComiVend
         dComiAuto+= xComiAuto
         mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
         sbarrio:=  mae_cli->barrio
         empresas->(cmpreturn(mae_cli->emprecod,,1,.f.))
         ebarrio:= empresas->barrio
         xdivi:= 1
         if !empty(xVend[4]) .and. !empty(xVend[5])
            xdivi:= 2
         endif
         if empty(xVend[4]) .and. empty(xVend[5])
            //error(mae_cred->(codop+str(nrocred)))
         endif
         if !empty(xVend[4])
            escentro:= sbarrio==1
            apos:= aScan(aConfirm,{|x| x[1]==xVend[4] .and. x[6]==escentro})
            if apos==0
               ww:= whowork("C",xVend[4],escentro)
               aAdd(aConfirm,{xVend[4],ww,0,0,0,.f.})
               apos:= len(aConfirm)
            endif
            aConfirm[apos,3]++
            aConfirm[apos,4]+= xComiVend/xdivi
            aConfirm[apos,5]+= xComiAuto/xdivi
            aConfirm[apos,6]:= escentro
         endif

         if !empty(xVend[5])
            escentro:= ebarrio==1
            apos:= aScan(aConfirm,{|x| x[1]==xVend[5] .and. x[6]==escentro})
            if apos==0
               ww:= whowork("C",xVend[5],escentro)
               aAdd(aConfirm,{xVend[5],ww,0,0,0,.f.})
               apos:= len(aConfirm)
            endif
            aConfirm[apos,3]++
            aConfirm[apos,4]+= xComiVend/xdivi
            aConfirm[apos,5]+= xComiAuto/xdivi
            aConfirm[apos,6]:= escentro
         endif
         if ltotal
            av:= xvend1
            xxxca:= 0
            if !empty(xVend1)
               if xauto==av
                  aAdd(aReng,{av,"C",codop,nrocred,xcomivend1,xcomiauto1,n_whoami(av)})
               else
                  aAdd(aReng,{av,"C",codop,nrocred,xcomivend1,0,n_whoami(av)})
                  xxxca+= xcomiauto1
               endif
            endif
            av:= xvend2
            if !empty(xVend2)
               if xauto==av
                  aAdd(aReng,{av,"C",codop,nrocred,xcomivend2,xcomiauto2,n_whoami(av)})
               else
                  aAdd(aReng,{av,"C",codop,nrocred,xcomivend2,0,n_whoami(av)})
                  xxxca+= xcomiauto2
               endif
            endif
            if xxxca<>0
               aAdd(aReng,{xauto,"C",codop,nrocred,0,xxxca,n_whoami(xauto)})
            endif
            if lcierre
               //ojo falta ver como funciona
               comiliq->(ndbappend())
               comiliq->fecha:= mydate()
               comiliq->userid:= n_userid()
               comiliq->codop:= mae_cred->codop
               comiliq->nrocred:= mae_cred->nrocred
               comiliq->vend1:= xvend1
               comiliq->comiv1:= xcomivend1
               comiliq->vend2:= xvend2
               comiliq->comiv2:= xcomivend2
               comiliq->auto:= xauto
               comiliq->comia:= xcomiauto
            endif
         else
            if (xauto==xoper .or. xvend1==xoper .or. xvend2==xoper) .and. xDeta=="S"
               titParcial(@h,xfec1,xfec2,xoper)
               ? codop,nrocred
               if xvend1==xoper .or. xvend2==xoper
                  if xvend1==xoper
                     ?? "",str(xComiVend1,10,2)
                  else
                     ?? "",str(xComiVend2,10,2)
                  endif
               else
                  ?? "           "
               endif
               if xauto==xoper
                  ?? "",str(xComiAuto,10,2)
               endif
            endif
         endif
         if !empty(xVend1)
            auxivend:= xVend1

            xpos:= aScan(aComis,{|x| x[1]==auxivend})
            if xpos==0
               aAdd(aComis,{auxivend,xComiVend1,0})
            else
               aComis[xpos,2]+= xComiVend1
            endif
         endif
         if !empty(xVend2)
            auxivend:= xVend2

            xpos:= aScan(aComis,{|x| x[1]==auxivend})
            if xpos==0
               aAdd(aComis,{auxivend,xComiVend2,0})
            else
               aComis[xpos,2]+= xComiVend2
            endif
         endif
         xpos:= aScan(aComis,{|x| x[1]==xAuto})
         if xpos==0
            aAdd(aComis,{xAuto,0,xComiAuto})
         else
            aComis[xpos,3]+= xComiAuto
         endif
         tComiVend+= xComiVend
         tComiAuto+= xComiauto
      endif
      dbskip()
   enddo
   /*
   if dCreditos>0
      ww:= whowork("C",auxdia)
      aAdd(aConfirm,{auxdia,ww,dCreditos,dComiVend,dComiAuto})
   endif
   */
enddo

//adelantos

cupones->(ordSetFocus(4))
if cupones->(cmpReturn(dtos(xFec1),,4,.t.))
   while cupones->(!eof() .and. fecpres<=xFec2)
      xtipo:= ""
      if Cupones->Comercio==3000 .and. !Empty(Cupones->plan) .and. cupones->plan<>"MAR" .and. cupones->plan<>"PRO"
         xtipo:= "A"
      else	
         if Cupones->Comercio==100
	    xtipo:= "D"
	 endif
      endif
      if !empty(xTipo)
         xComiVend:= 0
         xVend:= cupones->userid
	 //buscar autorizacion
	 if auto_cup->(cmpreturn(cupones->nautor,,1,.f.))
	    xVend:= auto_cup->userid
	 endif	
         if !empty(xVend)
            aComi:= GetComis(xTipo,,cupones->cuotas,cupones->total)
            xComiVend+= aComi[1]
         endif
	 if xComiVend>0
            if ltotal
               //titTotal(@h,xfec1,xfec2)
               //? "Cup:",Cupones->nrocupon,;
               //     Cupones->ntarj ,;
               //     padr(n_whoami(xvend),15),str(xComiVend,10,2)
   	       aAdd(aReng,{xVend,xTipo,cupones->ntarj,cupones->nrocupon,xcomivend,0,n_whoami(xVend)})	
    	       if lcierre
	          comiliq->(ndbappend())
	          comiliq->fecha:= mydate()
	          comiliq->userid:= n_userid()
	          comiliq->nrocupon:= cupones->nrocupon
	          comiliq->vend:= xVend
	          comiliq->comiv:= xcomivend
	       endif	
            else
               if xvend==xoper .and. xDeta=="S"
                  titParcial(@h,xfec1,xfec2,xoper)
                  ? "Cup:",Cupones->nrocupon,;
                    Cupones->ntarj ,;
                    str(xComiVend,10,2)
               endif
            endif	
	 endif
         if xComiVend>0
            //tCreditos++
            //dCreditos++
            //dComiVend+= xComiVend
            xpos:= aScan(aComis,{|x| x[1]==xvend})
            if xpos==0
               aAdd(aComis,{xvend,xComiVend,0})
            else
               aComis[xpos,2]+= xComiVend
            endif
            tComiVend+= xComiVend
         endif
      endif
      cupones->(dbskip())
   enddo
endif	
cupones->(ordSetFocus(1))

//por tarjeta entregada
//
txv:= {}
sol_tarj->(dbsetorder(6))
sol_tarj->(dbseek(dtos(xfec1),.t.))
while sol_tarj->(!eof() .and. fecha<=xFec2)
   if sol_tarj->codint==7 .and. (empty(sol_tarj->adicional) .or. sol_tarj->adicional==sol_tarj->titular)
      //ver si este registro es el primero de esta solicitud....
      xvend:= ""
      auxrn1:= 0
      auxrn:= sol_tarj->(recno())
      xtitular:= sol_tarj->titular
      sol_tarj->(dbsetorder(3))
      sol_tarj->(dbseek(xtitular,.f.))
      while sol_tarj->(!eof() .and. titular==xtitular)
         if sol_tarj->codint==1 .and. (empty(sol_tarj->adicional) .or. sol_tarj->adicional==sol_tarj->titular)
            if auxrn1==0 .or. auxrn1>sol_tarj->(recno())	
	       auxrn1:= sol_tarj->(recno())	
               xVend:= sol_tarj->userid
	    endif
	 endif
         if sol_tarj->codint==7 .and. (empty(sol_tarj->adicional) .or. sol_tarj->adicional==sol_tarj->titular)
	    exit	
	 endif
         sol_tarj->(dbskip())
      enddo
      sol_tarj->(dbsetorder(6))
      xok:= sol_tarj->(recno())==auxrn
      sol_tarj->(dbgoto(auxrn))
      if xok .and. (tarjetas->(cmpreturn(sol_tarj->ntarj,,3,.f.)) .and. lstday(sol_tarj->venc) == lstday(tarjetas->venc))
         xComiVend:= 0
         if !empty(xVend)
            if ltotal
               //titTotal(@h,xfec1,xfec2)
               //? "Sol:",str(Sol_tarj->nsolic,8),;
                // Sol_tarj->ntarj ,;
                // padr(n_whoami(xvend),15),str(xComiVend,10,2)
   	       aAdd(aReng,{xVend,"S",sol_tarj->ntarj,sol_tarj->nsolic,0,0,n_whoami(xVend)})	       		
               xpos:= ascan(txv,{|x| x[1]==xVend})
	       if xpos==0
	          aAdd(txv,{xvend,1})
	       else
	          txv[xpos,2]:= txv[xpos,2]+1
	       endif
            else
               if xvend==xoper
	          if xDeta=="S"
                     titParcial(@h,xfec1,xfec2,xoper)
                     ? "Sol:",str(Sol_tarj->nsolic,8),;
                       Sol_tarj->ntarj ,;
                       str(0,10,2)
		  endif
                  xpos:= ascan(txv,{|x| x[1]==xVend})
    	          if xpos==0
	             aAdd(txv,{xvend,1})
	          else
  	             txv[xpos,2]:= txv[xpos,2]+1
	          endif		
               endif
            endif	
	 endif
      endif
   endif
   sol_tarj->(dbskip())
enddo
say("parte 1      ",1,1)
for i:= 1 to len(txv)
    
   xvend:= txv[i,1]
   xcant:= txv[i,2]
   aComi:= GetComis("T",,0,xcant)
   xComiVend:= aComi[1]*xcant
   if ltotal
      if lcierre
         for xt:= 1 to len(aReng)
	    if aReng[xt,1]==xvend .and. aReng[xt,2]=="S"
               comiliq->(ndbappend())
               comiliq->fecha:= mydate()
               comiliq->userid:= n_userid()
               comiliq->nsolic:= aReng[xt,4]
               comiliq->vend:= xvend
               comiliq->comiv:= aComi[1]
	    endif
	 endfor
      endif	
      aAdd(aReng,{xVend,"S.","TOTAL TARJ.",xcant,xComiVend,0,n_whoami(xVend)})	       		
   else
      ? "Total de Tarjetas Activadas:",str(xcant,8),str(xComiVend,10,2)
   endif
   //dComiVend+= xComiVend
   xpos:= aScan(aComis,{|x| x[1]==xvend})
   if xpos==0
      aAdd(aComis,{xvend,xComiVend,0})
   else
      aComis[xpos,2]+= xComiVend
   endif
   tComiVend+= xComiVend
endfor
//descuentos por pases a legales
aPases:= {}
cam_Abo->(dbsetorder(3))
cam_Abo->(dbseek(dtos(xFec1),.t.))
while cam_Abo->(!eof() .and. fecha<=xFec2)
   if cam_abo->titular<>0
      xpos:= aScan(aPases,{|x| x[1]==cam_abo->titular})
      if xpos==0
         aAdd(aPases,{cam_abo->titular,"",0,cam_abo->abognue})
      else
         aPases[xpos,4]:= cam_abo->abognue
      endif
   else
      xpos:= aScan(aPases,{|x| x[2]==cam_abo->codop .and. x[3]==cam_abo->nrocred})
      if xpos==0
         aAdd(aPases,{0,cam_abo->codop,cam_abo->nrocred,cam_abo->abognue})
      else
         aPases[xpos,4]:= cam_abo->abognue
      endif
   endif
   cam_Abo->(dbskip())
enddo
caj_cred->(dbgotop())
while caj_cred->(!eof())
   if caj_cred->fec3>=xFec1 .and. caj_cred->fec3<=xFec2
      xpos:= aScan(aPases,{|x| x[2]==caj_cred->codop .and. x[3]==caj_cred->nrocred})
      if xpos==0
         aAdd(aPases,{0,caj_cred->codop,caj_cred->nrocred,6})
      else
         aPases[xpos,4]:= 6
      endif
   endif
   caj_cred->(dbskip())
enddo
caj_tarj->(dbgotop())
while caj_tarj->(!eof())
   if caj_tarj->fec3>=xFec1 .and. caj_tarj->fec3<=xFec2
      xpos:= aScan(aPases,{|x| x[1]==caj_tarj->titular})
      if xpos==0
         aAdd(aPases,{caj_tarj->titular,"",0,6})
      else
         aPases[xpos,4]:= 6
      endif
   endif
   caj_tarj->(dbskip())
   work()
enddo
say("parte 2      ",1,1)

for __i:= 1 to len(aPases)

   if !str(aPases[__i,4],2)$"^ 0^ 4^ 5^"
      //buscar si ya recibio comision por ese credito
      //para descontar
      if !empty(aPases[__i,2])
	 say(apases[__i,2]+str(apases[__i,3],10),15,40)
         comiliq->(dbsetorder(2))
         if comiliq->(dbseek(aPases[__i,2]+str(aPases[__i,3],10),.f.)) .and. (empty(comiliq->legales) .or. comiliq->legales>xfec2)
	    if comiliq->fecha>=ctod("01/10/2007")
	       av1:=  comiliq->vend1
	       xcomivend1:= comiliq->comiv1
	       av2:=  comiliq->vend2
	       xcomivend2:= comiliq->comiv2
	       aVend:= {}
	       if empty(av1+av2)
   	          av:=  comiliq->vend
	          xcomivend:= comiliq->comiv
	          if !empty(av)
	             aAdd(aVend,{av,xcomivend})
	          endif
	       endif 
	       if !empty(av1)
	          xpos:= aScan(aVend,{|x| x[1]==av1})
	          if xpos==0
  	             aAdd(aVend,{av1,xcomivend1})
	          else
	             aVend[xpos,2]+= xcomivend1
	          endif    	  	  
	       endif 
	       if !empty(av2)
	          xpos:= aScan(aVend,{|x| x[1]==av2})
	          if xpos==0
  	             aAdd(aVend,{av2,xcomivend2})
	          else
	             aVend[xpos,2]+= xcomivend2
	          endif    	  	  
	       endif 	    
	       xauto:= comiliq->auto
	       xcomiauto:= comiliq->comia
               if ltotal
	          xsa:= .f.
	          for xpos:= 1 to len(aVend)
	             av:= aVend[xpos,1]
	   	     xcomivend:= aVend[xpos,2]
      	             if xauto==av
   	                aAdd(aReng,{av,"CL",comiliq->codop,comiliq->nrocred,-xcomivend,-xcomiauto,n_whoami(av)})
		        xsa:= .t.
 	             else
   	                aAdd(aReng,{av,"CL",comiliq->codop,comiliq->nrocred,-xcomivend,0,n_whoami(av)})
	             endif
	          endfor	  
	          if !xsa
  	             aAdd(aReng,{xauto,"CL",comiliq->codop,comiliq->nrocred,0,-xcomiauto,n_whoami(xauto)})
	          endif    	  
	          if lcierre
	             comiliq->(nrlock())
		     comiliq->legales:= mydate()
	          endif
               else
                  if (xauto==xoper .or. aScan(aVend,{|x| x[1]==xoper})>0) .and. xDeta=="S"
                     titParcial(@h,xfec1,xfec2,xoper)
                     ? "Leg.",comiliq->codop,comiliq->nrocred
		     xpos:= aScan(aVend,{|x| x[1]==xoper})
		     if xpos>0
		        xcomivend:= aVend[xpos,2]
                        ?? "",str(-xComiVend,10,2)
                     else
                        ?? "           "
		     endif
                     if xauto==xoper 
                        ?? "",str(-xComiAuto,10,2)
                     endif
                  endif
               endif
	       for v:= 1 to len(aVend)
	          av:= aVend[v,1]
	          xComiVend:= aVend[v,2]
                  xpos:= aScan(aComis,{|x| x[1]==av})
                  if xpos==0
                     aAdd(aComis,{av,-xComiVend,0})
                  else
                     aComis[xpos,2]+= -xComiVend
                  endif
                  tComiVend+= -xComiVend
   	       endfor   
               xpos:= aScan(aComis,{|x| x[1]==xAuto})
               if xpos==0
                  aAdd(aComis,{xAuto,0,-xComiAuto})
               else
                  aComis[xpos,3]+= -xComiAuto
               endif
               tComiAuto+= -xComiauto	
               mae_cred->(cmpreturn(aPases[__i,2]+str(aPases[__i,3],10),,3,.f.))	
	       xVend:= _getvendedor()
	       comiliq->(dbsetorder(3))
		//aca correccion para los que no tienen confirmacion
		if empty(xvend[4])
		    //? "Error ",aPases[__i,2]+str(aPases[__i,3],10)
		endif
	       if !empty(xvend[4]) .and. comiliq->(dbseek(dtos(xvend[4]),.f.))
	          while comiliq->(!eof() .and. diaconf==xvend[4])
	  	     xpos:= aScan(aComisConf,{|x| x[1]==comiliq->conf})
                     if xpos==0
                        aAdd(aComisConf,{comiliq->conf,0})
                        xpos:= len(aComisConf)
                     endif
		     aComisConf[xpos,2]-= comiliq->(comic/cancred)
   		     if ltotal
  	                aAdd(aReng,{av,"VL",comiliq->codop,comiliq->nrocred,-comiliq->(comic/cancred),0,n_whoami(av)})
		     else	
      	                if comiliq->conf==xoper .and. xDeta=="S"
                          titParcial(@h,xfec1,xfec2,xoper)
                          ? "Ver.a Leg.",comiliq->codop,comiliq->nrocred
                          ?? "",str(-comiliq->(comic/cancred),10,2)
		        endif
                     endif
		     comiliq->(dbskip())
	          enddo
	       endif	
	    endif   
	 endif
      endif	
   endif
endfor
say("parte 3      ",1,1)
/*
for xxx:= 1 to len(aReng)
   if empty(aReng[xxx,7])
      error(aReng[xxx,1],n_whoami(aReng[xxx,7]),aReng[xxx,2]+aReng[xxx,3]+str(aReng[xxx,4],10))
   endif      
endfor
*/

if ltotal
   //ordenar el array de datos por vendedor y por tipo de operacion

   aReng:= aSort(aReng,,,{|x,y| padr(x[7],15)+x[2]+x[3]+str(x[4],10)<padr(y[7],15)+y[2]+y[3]+str(y[4],10)})

   ultvend:= "qwe"
   xtot1:= xtot2:= 0
   for i:= 1 to len(aReng)
      titTotal(@h,xfec1,xfec2)
      if ultvend<>aReng[i,1]
         if xdeta=="S"
            if !empty(ultvend)
              ? "Total de operador:                      ",str(xtot1,10,2),str(xtot2,10,2)
	      ?
	    endif
            ? "Operador:",n_whoami(aReng[i,1])
         endif	
	 ultvend:= aReng[i,1]
	 xtot1:= xtot2:= 0
      endif	
      if xDeta=="S" .and. (aReng[i,5]<>0 .or. aReng[i,6]<>0)
         do case
         case aReng[i,2]=="C"
            ? PadR("Credito.: "+padr(aReng[i,3],3)+" "+alltrim(str(aReng[i,4],10)),40)
         case aReng[i,2]=="VL"
            ? PadR("Cred.Leg: "+padr(aReng[i,3],3)+" "+alltrim(str(aReng[i,4],10)),40)
         case aReng[i,2]=="CL"
            ? PadR("Cred.Leg: "+padr(aReng[i,3],3)+" "+alltrim(str(aReng[i,4],10)),40)
         case aReng[i,2]=="A"
            ? PadR("Adelanto: "+aReng[i,3]+" Cup:."+alltrim(str(aReng[i,4],10)),40)
         case aReng[i,2]=="D"
            ? PadR("Debitos.: "+aReng[i,3]+" Cup:."+alltrim(str(aReng[i,4],10)),40)
         case aReng[i,2]=="S"
            ? PadR("Tarjeta.: "+aReng[i,3]+" Sol.:"+alltrim(str(aReng[i,4],10)),40)
         case aReng[i,2]=="S."
            ? PadR("Total de Tarjetas Entregadas:"+alltrim(str(aReng[i,4],10)),40)
         endcase	
         ?? "",str(aReng[i,5],10,2),str(aReng[i,6],10,2)
      endif	
      xtot1+= aReng[i,5]
      xtot2+= aReng[i,6]
   endfor
   if xDeta=="S"
      ? "Total de operador:                      ",str(xtot1,10,2),str(xtot2,10,2)
      ? "                                  Total:",str(tComiVend,10,2),str(tComiAuto,10,2)
   endif
   ?
   ? "Resumen"
   ? "Operador        Comi.Venta Comi.Auto."
   ? "-------------------------------------"
endif
For i:= 1 to len(aComis)
   if ltotal
      ? padr(n_whoami(aComis[i,1]),15),str(aComis[i,2],10,2),str(aComis[i,3],10,2)
   else
      if aComis[i,1]==xoper
         ? "        Total:",str(aComis[i,2],10,2),str(aComis[i,3],10,2)
      endif
   endif
endfor
? "        Total:",str(tComiVend,10,2),str(tComiAuto,10,2)
if xDeta=="S"
   ?
   ? "Detalle Comision a Verificadores"
   ? " Fecha   Oper. Comis.Vta. Com.Verif."
   if ltotal
      ? "VERIFICADOR   TURNO COMISION"
   else
      ?? " T.  COMISION"
   endif
endif
aConfirm:= aSort(aconfirm,,,{|x,y| x[1]<y[1]})
For i:= 1 to len(aConfirm)
   diaComi:= aConfirm[i,4]*(15/100)
   ww:= aConfirm[i,2]
   totm:= 0
   tott:= 0
   xdiaok:= .f.
   for j:= 1 to len(ww)
      auxiuser:= ww[j,1]
      if ltotal .or. auxiuser==xoper
         xdiaok:= .t.
      endif
      do case
      case ww[j,2]=="D"
         totm++
         tott++
      case ww[j,2]=="M"
         totm++
      case ww[j,2]=="T"
         tott++
      endcase
   endfor
   if xdiaok .and. xDeta=="S"
      ? aConfirm[i,1],str(aConfirm[i,3],5),str(aConfirm[i,4],10,2),str(diacomi,10,2)
   endif
   for j:= 1 to len(ww)
      auxiuser:= ww[j,1]
      if xDeta=="S"
         if ltotal
            ? padr(n_whoami(auxiuser),15),ww[j,2]
         else
            if auxiuser==xoper
               ?? " ",ww[j,2],""
            endif
         endif
      endif	
      xpos:= aScan(aComisConf,{|x| x[1]==auxiuser})
      if xpos==0
         aAdd(aComisConf,{auxiuser,0})
         xpos:= len(aComisConf)
      endif
      do case
      case ww[j,2]=="D"
         auxicomi:= ((diaComi/2)/totm)+((diaComi/2)/tott)
      case ww[j,2]=="M"
         auxicomi:= (diaComi/2)/totm
      case ww[j,2]=="T"
         auxicomi:= (diaComi/2)/tott
      endcase
      if ltotal .or. auxiuser==xoper
         if xDeta=="S"
            ?? "",str(auxicomi,10,2)
         endif	
      endif
      aComisConf[xpos,2]+= auxicomi
      if lcierre
         comiliq->(ndbappend())
         comiliq->fecha:= mydate()
         comiliq->userid:= n_userid()
         comiliq->conf:= auxiuser
         comiliq->diaconf:= aConfirm[i,1]
	 comiliq->comic:= auxicomi
	 comiliq->cancred:= aConfirm[i,3]
      endif
   endfor
EndFor
if ltotal
   ?
   ? "Total Comision a Verificadores"
endif
For j:= 1 to len(acomisConf)
   auxiuser:= aComisConf[j,1]
   if ltotal
      ? padr(n_whoami(auxiuser),15),aComisConf[j,2]
   else
      if auxiuser==xoper
         ? "Total",aComisConf[j,2]
      endif
   endif
endfor
dbunlockall()
dbcommitall()
eject()
Endprn()
Return

Procedure titTotal(h,xfec1,xfec2)
if h==1 .or. prow()>60
   if h>1
      eject()
   endif
   ? "Listado de Comisiones Periodo",xfec1,xfec2,"  Hoja:",str(h++,5)
   ? "--------------------------------------------------------------------"
   ? "OPERACION      VENDEDOR          COMISION AUTORIZADOR       COMISION"
   ? "--------------------------------------------------------------------"
endif
return

Procedure titParcial(h,xfec1,xfec2,nU)
if h==1 .or. prow()>60
   if h>1
      eject()
   endif
   ? "Listado de Comisiones Periodo",xfec1,xfec2,"  Hoja:",str(h++,5)
   ? n_whoami(nU)
   ? "--------------------------------------------------------------------"
   ? "OPERACION       COM.VENTA COM.AUTOR."
   ? "--------------------------------------------------------------------"
endif



Function _GetVendedor()
local rta:= GetVendedor()
if rta[1] == "NN"
   rta[1] := ""
endif
Return rta
*********************
**Funciones

Function GetVendedor()
//buscar en el archivo de confirmaciones
Local Rta:= "NN"
Local xTime:= dtos(ctod(""))+space(8)
Local rFecha:= ctod("")
Local rTime:= ""
Local fecConfE:= ctod("")
Local fecConfD:= ctod("")
Local xTel:= .f.
Confdat->(dbSetOrder(1))
if confdat->(dbSeek(mae_cred->codsolic,.f.))
   while confdat->(!Eof() .and. dni==mae_cred->codsolic)
      if confdat->codop==mae_cred->codop .and. confdat->nrocred==mae_cred->nrocred
         if confdat->fecha >= mae_cred->fecalta-30
            if empty(xTime) .or. xTime>confdat->(dtos(fecha)+hora)
               xTime:= confdat->(dtos(fecha)+hora)
               rFecha:= confdat->fecha
               rTime:= confdat->hora
               xTel:= confdat->portel=="S"
               Rta:= confdat->peduserid
            endif
            if empty(fecConfD) .or. fecConfD>confdat->fecconf
               fecConfD:= confdat->fecconf
            endif
            if empty(fecConfE) .or. fecConfE>confdat->fecconfemp
               fecConfE:= confdat->fecconfemp
            endif
	 endif
      endif
      confdat->(dbSkip())
   enddo
endif
if mae_cred->codgara>0 .and. confdat->(dbSeek(mae_cred->codgara,.f.))
   while confdat->(!Eof() .and. dni==mae_cred->codgara)
      if confdat->codop==mae_cred->codop .and. confdat->nrocred==mae_cred->nrocred
         if confdat->fecha >= mae_cred->fecalta-30
            if empty(xTime) .or. xTime>confdat->(dtos(fecha)+hora)
               xTime:= confdat->(dtos(fecha)+hora)
               rFecha:= confdat->fecha
               rTime:= confdat->hora
               xTel:= confdat->portel=="S"
               Rta:= confdat->peduserid
            endif
            if empty(fecConfD) .or. fecConfD>confdat->fecconf
               fecConfD:= confdat->fecconf
            endif
            if empty(fecConfE) .or. fecConfE>confdat->fecconfemp
               fecConfE:= confdat->fecconfemp
            endif
         endif
      endif
      confdat->(dbSkip())
   enddo
endif
Return {rta,rFecha,rTime,fecconfd,fecconfe,xTel}

Function GetAutoriz()
return if(!empty(mae_cred->autoriza),mae_cred->autoriza,"19000001") //mae_cred->autoriza


Function userwork(cUser,cGroup,dFecha)
//---> N no trabajo - M mañana - T Tarde - D Dia
Local rta:= "N"
do case
case cGroup="V"
   //todos son vendedores
   rta:= "D"
case cGroup$"AC"
   //ver si son autorizadores. normalmente Mariana, Cesar, Roman, Matilde y Conta
   WorkGrp->(dbSetOrder(1)) //grupo + ordenado por id + fecha + turno
   if WorkGrp->(dbSeek(cGroup+cUser,.f.,.t.)) //busco el ultimo
      While workGrp->(!Bof() .and. grupo==cGroup .and. ID == cUser)
         if WorkGrp->Estado == "I"
            //quiere decir que esta operando desde esa fecha en ese grupo
            do case
            case WorkGrp->Fecha < dFecha
               rta:= "D"
               exit
            case WorkGrp->Fecha == dFecha
               if WorkGrp->Turno=="M"
                  //si empezo a la mañana trabajo todo el dia
                  rta:= "D"
               else
                  //si empezo a la tarde trabajo solo la tarde
                  rta:= "T"
               endif
               exit
            case WorkGrp->Fecha > dFecha
               //lo que quiero saber se encuentra mas atras
            endcase
         else
            //quiere decir que dejo de operar en esta fecha
            do case
            case WorkGrp->Fecha < dFecha
               rta:= "N"
               exit
               //no esta trabajando
            case WorkGrp->Fecha == dFecha
               if WorkGrp->Turno=="M"
                  //si termino a la mañana
                  //solo trabajo a la mañana
                  rta:= "M"
               else
                  //si termino a la tarde
                  //hay que ver si empezo tambien hoy a la tarde, ver registro anterior
                  WorkGrp->(dbSkip(-1))
                  if workGrp->(!Bof() .and. grupo==cGroup .and. ID == cUser)
                     if workGrp->fecha==dFecha .and. workGrp->Turno=="T"
                        rta:= "T"
                     else
                        rta:= "D"
                     endif
                  else
                     rta:= "D"
                  endif
                  WorkGrp->(dbSkip(1))
               endif
               exit
            case WorkGrp->Fecha > dFecha
               //lo que quiero saber se encuentra mas atras
            endcase
         endif
         WorkGrp->(dbSkip(-1))
      enddo
   else
      rta:= "N"
   endif
endcase
if rta<>"N"
   //no controlar reloj de rodrigo roman matilde isaac
   if !(cUser$"^1D000001^15000001^19000001^2F000001^")
      //ver si en esa fecha tiene una marcacion de reloj
      if !reloj->(cmpreturn(cUser+dtos(dFecha),,1,.f.))
         rta:= "N" //si no marco directamente no trabajo
      endif
   endif
endif
return rta

Function whowork(cGroup,dFecha,escentro)
//----> Array de Quienes Trabajaron ese dia y en que turnos
Local rta:= {}
Local aUser:= {}
Local cUser
WorkGrp->(dbSetOrder(1)) //grupo + ordenado por id + fecha + turno
if WorkGrp->(dbSeek(cGroup,.f.))
   While WorkGrp->(!eof() .and. grupo==cGroup)
        cUser:= workgrp->Id
        aAdd(aUser,cUser)
        WorkGrp->(dbSeek(cGroup+cUser,.f.,.t.))
        WorkGrp->(dbskip(1))
   Enddo
endif
/*
1300000H german
1E000002 luis
*/
if cGroup=="C"
   if escentro
      uw:= userwork("1E000002","C",dFecha)
      if uw<>"N"
         aAdd(rta,{"1E000002",uw})
      else	
         uw:= userwork("1300000H","C",dFecha)
         if uw<>"N"
            aAdd(rta,{"1300000H",uw})
	 endif
      endif
   else
      uw:= userwork("1300000H","C",dFecha)
      if uw<>"N"
         aAdd(rta,{"1300000H",uw})
      else
         uw:= userwork("1E000002","C",dFecha)
         if uw<>"N"
            aAdd(rta,{"1E000002",uw})
         endif
      endif
   endif
else
   For i:= 1 to len(aUser)
      uw:= userwork(aUser[i],cGroup,dFecha)
      if uw<>"N"
         aAdd(rta,{aUser[i],uw})
      endif
   endfor
endif
Return rta

Function getComis(cTipo,cCod,nCuot,nCap)
//-----> un array con las comisiones vendedor,autorizante y autorizante
//como vendedor
Local rta:= {0,0,0}
comision->(dbgotop())
While comision->(!eof())
   if comision->tipo==cTipo
      do case
      case cTipo=="C"
         if comision->codop==cCod
            if Rangos(nCuot,comision->CuotIni,comision->CuotFin)
               if Rangos(nCap,comision->CapIni,comision->CapFin)
                  rta:= {comision->ComiVend,comision->ComiAuto,comision->ComiAutV}
                  exit
               endif
            endif
         endif
      case cTipo=="A"
         if Rangos(nCuot,comision->CuotIni,comision->CuotFin)
            if Rangos(nCap,comision->CapIni,comision->CapFin)
               rta:= {comision->ComiVend,comision->ComiAuto,comision->ComiAutV}
               exit
            endif
         endif

      case cTipo=="D"
         if Rangos(nCuot,comision->CuotIni,comision->CuotFin)
            if Rangos(nCap,comision->CapIni,comision->CapFin)
               rta:= {comision->ComiVend,comision->ComiAuto,comision->ComiAutV}
               exit
            endif
         endif

      case cTipo=="T"
         if Rangos(nCuot,comision->CuotIni,comision->CuotFin)
            if Rangos(nCap,comision->CapIni,comision->CapFin)
               rta:= {comision->ComiVend,comision->ComiAuto,comision->ComiAutV}
               exit
            endif
         endif

      endcase
   endif
   comision->(dbskip())
enddo
Return rta

Procedure CRAutoriza()
Local cod:= space(3)
Local cre:= 0
local nUserID:= space(8)
local nUsuario:= ""
if !n_Login()
   Return
endif
//if !n_userid()=="58000007"
   if !Autorizado("AUDITOR")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
//endif

while .t.
   nRecu(4,4,10,70)
   @ 5,5 Say "Codigo:" get cod Picture "@!"
   @ 6,5 Say "Credito:" get cre Picture "9999999999" valid mae_cred->(cmpreturn(cod+str(cre,10),,3,.f.))
   @ 7,6 Say "Usuario:" Get nUserId Picture "@!" valid ayuuser(@nUserId,@nUsuario) when {|| nUserID:= mae_cred->autoriza,.t.}
   read
   if lastkey()==27
      exit
   endif
   @ 8,6 Say "Nombre: "+nUsuario
   if userwork(nUserId,"A",mae_cred->fecalta)=="N"
      //el usuario no trabajo ese dia o no pertenece a ese grupo
      Error("No trabajo ese dia","o no es un autorizador")
      Loop
   endif
   if confirm("Confirma:",{"Si","No"})==1
      if mae_cred->(cmpreturn(cod+str(cre,10),,3,.f.))
         mae_cred->(nrlock())
         mae_cred->autoriza:= nUserID
         mae_cred->(dbunlock())
         mae_cred->(dbcommit())
      endif
   endif
enddo
Return

Procedure ABM_Comis()

Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"TIPO"               ,"M","TIPO"           ,"!"         ,".T.","TIPO$'CADT'"        ,Nil   })
aAdd(aDatos,{"CODOP"              ,"M","CODOP"          ,"@!"        ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"CUOTINI"            ,"M","CUOTINI"        ,"9999999.99",".T.",".T."               ,Nil   })
aAdd(aDatos,{"CUOTFIN"            ,"M","CUOTFIN"        ,"9999999.99",".T.",".T."               ,Nil   })
aAdd(aDatos,{"CAPINI"             ,"M","CAPINI"         ,"9999999.99",".T.",".T."               ,Nil   })
aAdd(aDatos,{"CAPFIN"             ,"M","CAPFIN"         ,"9999999.99",".T.",".T."               ,Nil   })
aAdd(aDatos,{"COMIVEND"           ,"M","COMIVEND"       ,"9999999.99",".T.",".T."               ,Nil   })
aAdd(aDatos,{"COMIAUTO"           ,"M","COMIAUTO"       ,"9999999.99",".T.",".T."               ,Nil   })
aAdd(aDatos,{"COMIAUTV"           ,"M","COMIAUTV"       ,"9999999.99",".T.",".T."               ,Nil   })

//aAdd(aIndices,{"NRO:"   ,1,'',.t.,.t.})

if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
comision->(abmTabla(,,,,aDatos,2,,))
Return


