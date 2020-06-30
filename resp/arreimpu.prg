
carred(.f.)

select cierres
set order to 2
select imputarj
select cupones
set order to 2
select cup_item
set order to 2

xvenc:= ctod('01/06/99')
xtope:= ctod('21/05/99')
select cta_tarj
set order to 1
go top
xrecibo:= nil
xliq:= nil
While !Eof()
   xtitu:= titular
   xrecibo:= nil
   xliq:= nil
   While !Eof() .and. titular==xtitu
      if codint==2 .or. codint==10 .or. codint==12 .or. codint==6
         //es de un recibo
         if xrecibo==nil
            //empieza un recibo
            xrecibo:= nrorec
            xfecrec:= cta_tarj->fecmov
            xtiture:= cta_tarj->titular
            xtarjre:= cta_tarj->ntarj
            t_pago:= 0
            t_gastorec:= 0
            t_punit:= 0
            t_desc:= 0
            d_pago:= 0
            d_gastorec:= 0
            d_punit:= 0
            d_desc:= 0
         else
            if xrecibo<>nrorec
               //termino el recibo xrecibo y empieza otro
               imputaPago(xfecrec,xtiture,xtarjre,xrecibo,t_pago,t_gastorec,t_punit,t_desc,d_pago,d_gastorec,d_punit,d_desc)
               //empieza un recibo
               xrecibo:= nrorec
               xfecrec:= cta_tarj->fecmov
               xtiture:= cta_tarj->titular
               xtarjre:= cta_tarj->ntarj
               t_pago:= 0
               t_gastorec:= 0
               t_punit:= 0
               t_desc:= 0
               d_pago:= 0
               d_gastorec:= 0
               d_punit:= 0
               d_desc:= 0
            else
               //el recibo continua
            endif
         endif
      else
         if xrecibo<>nil
            imputaPago(xfecrec,xtiture,xtarjre,xrecibo,t_pago,t_gastorec,t_punit,t_desc,d_pago,d_gastorec,d_punit,d_desc)
            xrecibo:= nil
            t_pago:= 0
            t_gastorec:= 0
            t_punit:= 0
            t_desc:= 0
            d_pago:= 0
            d_gastorec:= 0
            d_punit:= 0
            d_desc:= 0
         endif
         //no es un recibo
         xrecibo:= nil
      endif
      if codint==3 .or. codint==4 .or. codint==5 .or. codint==7
         //es una liquidacion
         if xliq==nil
            //empieza una liq
            xliq:= nroliq
            xfecliq:= cta_tarj->fecmov
            xtituli:= cta_tarj->titular
            xtarjli:= cta_tarj->ntarj
            t_sellados:= 0
            t_excesos:= 0
            t_puniliq:= 0
            t_debautom:= 0
            d_sellados:= 0
            d_excesos:= 0
            d_puniliq:= 0
            d_debautom:= 0
         else
            if xliq<>nroliq
               //termino la liquidacion y empieza otra
               CargaLiq(xfecliq,xtituli,xtarjli,xliq,t_sellados,t_excesos,t_puniliq,t_debautom,d_sellados,d_excesos,d_puniliq,d_debautom)
               //empieza una liq
               xliq:= nroliq
               xfecliq:= cta_tarj->fecmov
               xtituli:= cta_tarj->titular
               xtarjli:= cta_tarj->ntarj
               t_sellados:= 0
               t_excesos:= 0
               t_puniliq:= 0
               t_debautom:= 0
               d_sellados:= 0
               d_excesos:= 0
               d_puniliq:= 0
               d_debautom:= 0
            else
               //la liquidacion continua
            endif
         endif
      else
         if xliq<>nil
            //termino la liquidacion
            CargaLiq(xfecliq,xtituli,xtarjli,xliq,t_sellados,t_excesos,t_puniliq,t_debautom,d_sellados,d_excesos,d_puniliq,d_debautom)
            xliq:= nil
            xfecliq:= cta_tarj->fecmov
            xtituli:= cta_tarj->titular
            xtarjli:= cta_tarj->ntarj
            t_sellados:= 0
            t_excesos:= 0
            t_puniliq:= 0
            t_debautom:= 0
            d_sellados:= 0
            d_excesos:= 0
            d_puniliq:= 0
            d_debautom:= 0
         endif
         //no es una liquidacion
         xliq:= nil
      endif
      do case
      case codint==1
        //cupon
        GeneraCupon()
      case codint==2
         If moneda=="D"
            d_pago+= cta_tarj->(haber-debe)
         else
            t_pago+= cta_tarj->(haber-debe)
         endif
      case codint==3
         //sellado
         If moneda=="D"
            d_sellados+= cta_tarj->(debe-haber)
         else
            t_sellados+= cta_tarj->(debe-haber)
         endif
      case codint==4
         //excesos
         If moneda=="D"
            d_excesos+= cta_tarj->(debe-haber)
         else
            t_excesos+= cta_tarj->(debe-haber)
         endif
      case codint==5
         //liquidacion punitorios
         If moneda=="D"
            d_puniliq+= cta_tarj->(debe-haber)
         else
            t_puniliq+= cta_tarj->(debe-haber)
         endif
      case codint==6
         //int.punitorios cobrados
         If moneda=="D"
            d_punit+= cta_tarj->(debe-haber)
         else
            t_punit+= cta_tarj->(debe-haber)
         endif
      case codint==7
         //debito autom
         If moneda=="D"
            d_debautom+= cta_tarj->(debe-haber)
         else
            t_debautom+= cta_tarj->(debe-haber)
         endif
      case codint==8
         //gastos generados
         imputarj->(ndbappend())
         imputarj->titular := cta_tarj->titular
         imputarj->ntarj := cta_tarj->ntarj
         imputarj->codint:= 8
         imputarj->fecha:= cta_tarj->fecmov
         imputarj->Liq:= cta_tarj->nroliq
         imputarj->venc:= cta_tarj->fecmov
         imputarj->gastos:= cta_tarj->debe
      case codint==10
         //gastos cobrados
         If moneda=="D"
            d_gastorec+= cta_tarj->(haber-debe)
         else
            t_gastorec+= cta_tarj->(haber-debe)
         endif
      case codint==12
         //descuentos
         If moneda=="D"
            d_desc+= cta_tarj->(haber-debe)
         else
            t_desc+= cta_tarj->(haber-debe)
         endif
      case codint==13
         //ajustes
         imputarj->(ndbappend())
         imputarj->titular := cta_tarj->titular
         imputarj->ntarj := cta_tarj->ntarj
         imputarj->codint:= 7
         imputarj->fecha:= cta_tarj->fecmov
         imputarj->venc:= cta_tarj->fecmov
         imputarj->ajustes:= cta_tarj->(haber-debe)
         imputarj->moneda:= "P"
      endcase
      dbSkip()
   enddo
   if xliq<>nil
      //termino la liquidacion
      CargaLiq(xfecliq,xtituli,xtarjli,xliq,t_sellados,t_excesos,t_puniliq,t_debautom,d_sellados,d_excesos,d_puniliq,d_debautom)
   endif
   if xrecibo<>nil
      //termino el recibo xrecibo y empieza otro
      imputaPago(xfecrec,xtiture,xtarjre,xrecibo,t_pago,t_gastorec,t_punit,t_desc,d_pago,d_gastorec,d_punit,d_desc)
   endif
enddo
Return

Procedure imputaPago(xfecrec,xtitu,xtarj,xrecibo,t_pago,t_gastorec,t_punit,t_desc,d_pago,d_gastorec,d_punit,d_desc)
local t_capital:= 0
local t_interes:= 0
local t_gastos:= 0
local t_punitorios:= 0
local t_sellados:= 0
local t_excesos:= 0
local t_acuenta:= 0
local t_ajustes:= 0
local d_capital:= 0
local d_interes:= 0
local d_gastos:= 0
local d_punitorios:= 0
local d_sellados:= 0
local d_excesos:= 0
local d_acuenta:= 0
if t_punit<>0
   imputarj->(ndbappend())
   imputarj->titular := xtitu
   imputarj->ntarj := xtarj
   imputarj->codint:= 5
   imputarj->fecha:= xFecRec
   imputarj->recibo:= xRecibo
   imputarj->venc:= xFecRec
   imputarj->punitorios:= t_punit
   imputarj->moneda  := "P"
endif
if d_punit<>0
   imputarj->(ndbappend())
   imputarj->titular := xtitu
   imputarj->ntarj := xtarj
   imputarj->codint:= 5
   imputarj->fecha:= xFecRec
   imputarj->recibo:= xRecibo
   imputarj->venc:= xFecRec
   imputarj->punitorios:= d_punit
   imputarj->moneda  := "D"
endif
cierres->(dbSeek(xFecRec,.t.))
xvenc:= fstday(cierres->feccierre)

//controlar total a cuenta
t_capital:= 0
t_interes:= 0
t_gastos:= 0
t_punitorios:= 0
t_sellados:= 0
t_excesos:= 0
t_acuenta:= 0
t_ajustes:= 0
d_capital:= 0
d_interes:= 0
d_gastos:= 0
d_punitorios:= 0
d_sellados:= 0
d_excesos:= 0
d_acuenta:= 0
imputarj->(dbSeek(str(xtitu,8),.f.))
while imputarj->(!Eof() .and. titular==xtitu)
   ok:= .t.
   if imputarj->codint==1 .and. imputarj->venc>xvenc
      ok:= .f.
   endif
   if ok
      if imputarj->moneda=="D"
         d_capital+= imputarj->capital
         d_interes+= imputarj->interes
         d_gastos+= imputarj->gastos
         d_punitorios+= imputarj->punitorios
         d_sellados+= imputarj->sellados
         d_excesos+= imputarj->excesos
         d_acuenta+= imputarj->acuenta
      else
         t_capital+= imputarj->capital
         t_interes+= imputarj->interes
         t_gastos+= imputarj->gastos
         t_punitorios+= imputarj->punitorios
         t_sellados+= imputarj->sellados
         t_excesos+= imputarj->excesos
         t_acuenta+= imputarj->acuenta
         t_ajustes+= imputarj->ajustes
      endif
   endif
   imputarj->(dbSkip())
enddo

totacuenta:= 0
ia_capital:= 0
ia_interes:= 0
ia_gastos:= 0
ia_punitorios:= 0
ia_sellados:= 0
ia_excesos:= 0
ia_acuenta:= 0

if t_acuenta>0

   totacuenta:= t_acuenta

   //primero imputo el monto acuenta
   While .t.
      if t_capital > 0
         if t_capital > t_acuenta
            ia_capital += t_acuenta
            t_capital -= t_acuenta
            t_acuenta:= 0
            exit
         else
            ia_capital += t_capital
            t_acuenta-= t_capital
            t_capital:= 0
            if t_acuenta <= 0
               exit
            endif
         endif
      endif

      if t_sellados > 0
         if t_sellados > t_acuenta
            ia_sellados += t_acuenta
            t_sellados -= t_acuenta
            t_acuenta:= 0
            exit
         else
            ia_sellados += t_sellados
            t_acuenta-= t_sellados
            t_sellados:= 0
            if t_acuenta <= 0
               exit
            endif
         endif
      endif

      if t_excesos > 0
         if t_excesos > t_acuenta
            ia_excesos += t_acuenta
            t_excesos -= t_acuenta
            t_acuenta:= 0
            exit
         else
            ia_excesos += t_excesos
            t_acuenta-= t_excesos
            t_excesos:= 0
            if t_acuenta <= 0
               exit
            endif
         endif
      endif

      if t_gastos > 0
         if t_gastos > t_acuenta
            ia_gastos += t_acuenta
            t_gastos -= t_acuenta
            t_acuenta:= 0
            exit
         else
            ia_gastos += t_gastos
            t_acuenta-= t_gastos
            t_gastos:= 0
            if t_acuenta <= 0
               exit
            endif
         endif
      endif

      if t_interes > 0
         if t_interes > t_acuenta
            ia_interes += t_acuenta
            t_interes -= t_acuenta
            t_acuenta:= 0
            exit
         else
            ia_interes += t_interes
            t_acuenta-= t_interes
            t_interes:= 0
            if t_acuenta <= 0
               exit
            endif
         endif
      endif

      if t_punitorios > 0
         if t_punitorios > t_acuenta
            ia_punitorios += t_acuenta
            t_punitorios -= t_acuenta
            t_acuenta:= 0
            exit
         else
            ia_punitorios += t_punitorios
            t_acuenta-= t_punitorios
            t_punitorios:= 0
            if t_acuenta <= 0
               exit
            endif
         endif
      endif
      exit
   enddo
endif

totajustes:= t_ajustes

if t_ajustes<>0

   //imputo los ajustes
   While .t.
      if t_capital > 0
         if t_capital > t_ajustes
            ia_capital += t_ajustes
            t_capital -= t_ajustes
            t_ajustes:= 0
            exit
         else
            ia_capital += t_capital
            t_ajustes-= t_capital
            t_capital:= 0
            if t_ajustes <= 0
               exit
            endif
         endif
      endif

      if t_sellados > 0
         if t_sellados > t_ajustes
            ia_sellados += t_ajustes
            t_sellados -= t_ajustes
            t_ajustes:= 0
            exit
         else
            ia_sellados += t_sellados
            t_ajustes-= t_sellados
            t_sellados:= 0
            if t_ajustes <= 0
               exit
            endif
         endif
      endif

      if t_excesos > 0
         if t_excesos > t_ajustes
            ia_excesos += t_ajustes
            t_excesos -= t_ajustes
            t_ajustes:= 0
            exit
         else
            ia_esxcesos += t_excesos
            t_ajustes-= t_excesos
            t_excesos:= 0
            if t_ajustes <= 0
               exit
            endif
         endif
      endif

      if t_gastos > 0
         if t_gastos > t_ajustes
            ia_gastos += t_ajustes
            t_gastos -= t_ajustes
            t_ajustes:= 0
            exit
         else
            ia_gastos += t_gastos
            t_ajustes-= t_gastos
            t_gastos:= 0
            if t_ajustes <= 0
               exit
            endif
         endif
      endif

      if t_interes > 0
         if t_interes > t_ajustes
            ia_interes += t_ajustes
            t_interes -= t_ajustes
            t_ajustes:= 0
            exit
         else
            ia_interes += t_interes
            t_ajustes-= t_interes
            t_interes:= 0
            if t_ajustes <= 0
               exit
            endif
         endif
      endif

      if t_punitorios > 0
         if t_punitorios > t_ajustes
            ia_punitorios += t_ajustes
            t_punitorios -= t_ajustes
            t_ajustes:= 0
            exit
         else
            ia_punitorios += t_punitorios
            t_ajustes-= t_punitorios
            t_punitorios:= 0
            if t_ajustes <= 0
               exit
            endif
         endif
      endif
      exit
   enddo
endif

if t_desc>0

   //segundo el descuento
   While .t.
      if t_punitorios > 0
         if t_punitorios > t_desc
            ia_punitorios += t_desc
            t_punitorios -= t_desc
            t_desc:= 0
            exit
         else
            ia_punitorios += t_punitorios
            t_desc-= t_punitorios
            t_punitorios:= 0
            if t_desc <= 0
               exit
            endif
         endif
      endif
      if t_gastos > 0
         if t_gastos > t_desc
            ia_gastos += t_desc
            t_gastos -= t_desc
            t_desc:= 0
            exit
         else
            ia_gastos += t_gastos
            t_desc-= t_gastos
            t_gastos:= 0
            if t_desc <= 0
               exit
            endif
         endif
      endif
      if t_interes > 0
         if t_interes > t_desc
            ia_interes += t_desc
            t_interes -= t_desc
            t_desc:= 0
            exit
         else
            ia_interes += t_interes
            t_desc-= t_interes
            t_interes:= 0
            if t_desc <= 0
               exit
            endif
         endif
      endif
      if t_sellados > 0
         if t_sellados > t_desc
            ia_sellados += t_desc
            t_sellados -= t_desc
            t_desc:= 0
            exit
         else
            ia_sellados += t_sellados
            t_desc-= t_sellados
            t_sellados:= 0
            if t_desc <= 0
               exit
            endif
         endif
      endif
      if t_excesos > 0
         if t_excesos > t_desc
            ia_excesos += t_desc
            t_excesos -= t_desc
            t_desc:= 0
            exit
         else
            ia_excesos += t_excesos
            t_desc-= t_excesos
            t_excesos:= 0
            if t_desc <= 0
               exit
            endif
         endif
      endif
      if t_capital > 0
         if t_capital > t_desc
            ia_capital += t_desc
            t_capital -= t_desc
            t_desc:= 0
            exit
         else
            ia_capital += t_capital
            t_desc-= t_capital
            t_capital:= 0
            if t_desc <= 0
               exit
            endif
         endif
      endif
      exit
   enddo

endif

if t_pago+t_gastorec>0
   //ahora imputo el monto de pago
   t_pago+= t_gastorec
   While .t.
      if t_capital > 0
         if t_capital > t_pago
            ia_capital += t_pago
            t_capital -= t_pago
            t_pago:= 0
            exit
         else
            ia_capital += t_capital
            t_pago-= t_capital
            t_capital:= 0
            if t_pago <= 0
               exit
            endif
         endif
      endif

      if t_sellados > 0
         if t_sellados > t_pago
            ia_sellados += t_pago
            t_sellados -= t_pago
            t_pago:= 0
            exit
         else
            ia_sellados += t_sellados
            t_pago-= t_sellados
            t_sellados:= 0
            if t_pago <= 0
               exit
            endif
         endif
      endif
      if t_excesos > 0
         if t_excesos > t_pago
            ia_excesos += t_pago
            t_excesos -= t_pago
            t_pago:= 0
            exit
         else
            ia_excesos += t_excesos
            t_pago-= t_excesos
            t_excesos:= 0
            if t_pago <= 0
               exit
            endif
         endif
      endif

      if t_gastos > 0
         if t_gastos > t_pago
            ia_gastos += t_pago
            t_gastos -= t_pago
            t_pago:= 0
            exit
         else
            ia_gastos += t_gastos
            t_pago-= t_gastos
            t_gastos:= 0
            if t_pago <= 0
               exit
            endif
         endif
      endif

      if t_interes > 0
         if t_interes > t_pago
            ia_interes += t_pago
            t_interes -= t_pago
            t_pago:= 0
            exit
         else
            ia_interes += t_interes
            t_pago-= t_interes
            t_interes:= 0
            if t_pago <= 0
               exit
            endif
         endif
      endif

      if t_punitorios > 0
         if t_punitorios > t_pago
            ia_punitorios += t_pago
            t_punitorios -= t_pago
            t_pago:= 0
            exit
         else
            ia_punitorios += t_punitorios
            t_pago-= t_punitorios
            t_punitorios:= 0
            if t_pago <= 0
               exit
            endif
         endif
      endif
      exit
   enddo
endif
//agrego la imputacion
if !(ia_capital==0 .and. ia_interes==0 .and. ia_gastos==0 .and. ia_punitorios==0 .and. ia_sellados==0 .and. ia_excesos==0 .and. (-totacuenta + (t_pago+t_acuenta+t_desc))==0 .and. (-totajustes + (t_ajustes))==0)
   imputarj->(ndbappend())
   imputarj->titular := xtitu
   imputarj->ntarj := xtarj
   imputarj->codint:= 2
   imputarj->fecha:= xfecrec
   imputarj->recibo:= xrecibo
   imputarj->venc:= xfecrec
   imputarj->capital:= -ia_capital
   imputarj->interes:= -ia_interes
   imputarj->gastos:= -ia_gastos
   imputarj->punitorios:= -ia_punitorios
   imputarj->sellados:= -ia_sellados
   imputarj->excesos:= -ia_excesos
   imputarj->acuenta:= -totacuenta + (t_pago+t_acuenta+t_desc)
   imputarj->ajustes:= -totajustes + (t_ajustes)
   imputarj->moneda:= "P"
endif

//ahora los dolares
totacuenta:= 0
ia_capital:= 0
ia_interes:= 0
ia_gastos:= 0
ia_punitorios:= 0
ia_sellados:= 0
ia_excesos:= 0
ia_acuenta:= 0

if d_acuenta>0

   totacuenta:= d_acuenta

   //primero imputo el monto acuenta
   While .t.
      if d_capital > 0
         if d_capital > d_acuenta
            ia_capital += d_acuenta
            d_capital -= d_acuenta
            d_acuenta:= 0
            exit
         else
            ia_capital += d_capital
            d_acuenta-= d_capital
            d_capital:= 0
            if d_acuenta <= 0
               exit
            endif
         endif
      endif

      if d_sellados > 0
         if d_sellados > d_acuenta
            ia_sellados += d_acuenta
            d_sellados -= d_acuenta
            d_acuenta:= 0
            exit
         else
            ia_sellados += d_sellados
            d_acuenta-= d_sellados
            d_sellados:= 0
            if d_acuenta <= 0
               exit
            endif
         endif
      endif

      if d_excesos > 0
         if d_excesos > d_acuenta
            ia_excesos += d_acuenta
            d_excesos -= d_acuenta
            d_acuenta:= 0
            exit
         else
            ia_excesos += d_excesos
            d_acuenta-= d_excesos
            d_excesos:= 0
            if d_acuenta <= 0
               exit
            endif
         endif
      endif

      if d_gastos > 0
         if d_gastos > d_acuenta
            ia_gastos += d_acuenta
            d_gastos -= d_acuenta
            d_acuenta:= 0
            exit
         else
            ia_gastos += d_gastos
            d_acuenta-= d_gastos
            d_gastos:= 0
            if d_acuenta <= 0
               exit
            endif
         endif
      endif

      if d_interes > 0
         if d_interes > d_acuenta
            ia_interes += d_acuenta
            d_interes -= d_acuenta
            d_acuenta:= 0
            exit
         else
            ia_interes += d_interes
            d_acuenta-= d_interes
            d_interes:= 0
            if d_acuenta <= 0
               exit
            endif
         endif
      endif

      if d_punitorios > 0
         if d_punitorios > d_acuenta
            ia_punitorios += d_acuenta
            d_punitorios -= d_acuenta
            d_acuenta:= 0
            exit
         else
            ia_punitorios += d_punitorios
            d_acuenta-= d_punitorios
            d_punitorios:= 0
            if d_acuenta <= 0
               exit
            endif
         endif
      endif
      exit
   enddo
endif

if d_desc>0

   //segundo el descuento
   While .t.
      if d_punitorios > 0
         if d_punitorios > d_desc
            ia_punitorios += d_desc
            d_punitorios -= d_desc
            d_desc:= 0
            exit
         else
            ia_punitorios += d_punitorios
            d_desc-= d_punitorios
            d_punitorios:= 0
            if d_desc <= 0
               exit
            endif
         endif
      endif
      if d_gastos > 0
         if d_gastos > d_desc
            ia_gastos += d_desc
            d_gastos -= d_desc
            d_desc:= 0
            exit
         else
            ia_gastos += d_gastos
            d_desc-= d_gastos
            d_gastos:= 0
            if d_desc <= 0
               exit
            endif
         endif
      endif
      if d_interes > 0
         if d_interes > d_desc
            ia_interes += d_desc
            d_interes -= d_desc
            d_desc:= 0
            exit
         else
            ia_interes += d_interes
            d_desc-= d_interes
            d_interes:= 0
            if d_desc <= 0
               exit
            endif
         endif
      endif
      if d_sellados > 0
         if d_sellados > d_desc
            ia_sellados += d_desc
            d_sellados -= d_desc
            d_desc:= 0
            exit
         else
            ia_sellados += d_sellados
            d_desc-= d_sellados
            d_sellados:= 0
            if d_desc <= 0
               exit
            endif
         endif
      endif
      if d_excesos > 0
         if d_excesos > d_desc
            ia_excesos += d_desc
            d_excesos -= d_desc
            d_desc:= 0
            exit
         else
            ia_excesos += d_excesos
            d_desc-= d_excesos
            d_excesos:= 0
            if d_desc <= 0
               exit
            endif
         endif
      endif
      if d_capital > 0
         if d_capital > d_desc
            ia_capital += d_desc
            d_capital -= d_desc
            d_desc:= 0
            exit
         else
            ia_capital += d_capital
            d_desc-= d_capital
            d_capital:= 0
            if d_desc <= 0
               exit
            endif
         endif
      endif
      exit
   enddo

endif

if d_pago+d_gastorec>0
   //ahora imputo el monto de pago
   d_pago+= d_gastorec
   While .t.
      if d_capital > 0
         if d_capital > d_pago
            ia_capital += d_pago
            d_capital -= d_pago
            d_pago:= 0
            exit
         else
            ia_capital += d_capital
            d_pago-= d_capital
            d_capital:= 0
            if d_pago <= 0
               exit
            endif
         endif
      endif

      if d_sellados > 0
         if d_sellados > d_pago
            ia_sellados += d_pago
            d_sellados -= d_pago
            d_pago:= 0
            exit
         else
            ia_sellados += d_sellados
            d_pago-= d_sellados
            d_sellados:= 0
            if d_pago <= 0
               exit
            endif
         endif
      endif
      if d_excesos > 0
         if d_excesos > d_pago
            ia_excesos += d_pago
            d_excesos -= d_pago
            d_pago:= 0
            exit
         else
            ia_excesos += d_excesos
            d_pago-= d_excesos
            d_excesos:= 0
            if d_pago <= 0
               exit
            endif
         endif
      endif

      if d_gastos > 0
         if d_gastos > d_pago
            ia_gastos += d_pago
            d_gastos -= d_pago
            d_pago:= 0
            exit
         else
            ia_gastos += d_gastos
            d_pago-= d_gastos
            d_gastos:= 0
            if d_pago <= 0
               exit
            endif
         endif
      endif

      if d_interes > 0
         if d_interes > d_pago
            ia_interes += d_pago
            d_interes -= d_pago
            d_pago:= 0
            exit
         else
            ia_interes += d_interes
            d_pago-= d_interes
            d_interes:= 0
            if d_pago <= 0
               exit
            endif
         endif
      endif

      if d_punitorios > 0
         if d_punitorios > d_pago
            ia_punitorios += d_pago
            d_punitorios -= d_pago
            d_pago:= 0
            exit
         else
            ia_punitorios += d_punitorios
            d_pago-= d_punitorios
            d_punitorios:= 0
            if d_pago <= 0
               exit
            endif
         endif
      endif
      exit
   enddo
endif
//agrego la imputacion
if !(ia_capital==0 .and. ia_interes==0 .and. ia_gastos==0 .and. ia_punitorios==0 .and. ia_sellados==0 .and. ia_excesos==0 .and. (-totacuenta + (d_pago+d_acuenta+d_desc))==0)
   imputarj->(ndbappend())
   imputarj->titular := xtitu
   imputarj->ntarj := xtarj
   imputarj->codint:= 2
   imputarj->fecha:= xfecrec
   imputarj->recibo:= xrecibo
   imputarj->venc:= xfecrec
   imputarj->capital:= -ia_capital
   imputarj->interes:= -ia_interes
   imputarj->gastos:= -ia_gastos
   imputarj->punitorios:= -ia_punitorios
   imputarj->sellados:= -ia_sellados
   imputarj->excesos:= -ia_excesos
   imputarj->acuenta:= -totacuenta + (d_pago+d_acuenta+d_desc)
   imputarj->moneda:= "D"
endif

Return


Procedure imputaPAC(xliq,xFecLiq,xtitu,xtarj)
local t_capital:= 0
local t_interes:= 0
local t_gastos:= 0
local t_punitorios:= 0
local t_sellados:= 0
local t_excesos:= 0
local t_acuenta:= 0
local t_ajustes:= 0
local d_capital:= 0
local d_interes:= 0
local d_gastos:= 0
local d_punitorios:= 0
local d_sellados:= 0
local d_excesos:= 0
local d_acuenta:= 0

cierres->(dbSeek(xFecLiq+1,.t.))
xvenc:= fstday(cierres->feccierre)

//controlar total a cuenta
t_capital:= 0
t_interes:= 0
t_gastos:= 0
t_punitorios:= 0
t_sellados:= 0
t_excesos:= 0
t_acuenta:= 0
t_ajustes:= 0
d_capital:= 0
d_interes:= 0
d_gastos:= 0
d_punitorios:= 0
d_sellados:= 0
d_excesos:= 0
d_acuenta:= 0
imputarj->(dbSeek(str(xtitu,8),.f.))
while imputarj->(!Eof() .and. titular==xtitu)
   ok:= .t.
   if imputarj->codint==1 .and. imputarj->venc>xvenc
      ok:= .f.
   endif
   if ok
      if imputarj->moneda=="D"
         d_capital+= imputarj->capital
         d_interes+= imputarj->interes
         d_gastos+= imputarj->gastos
         d_punitorios+= imputarj->punitorios
         d_sellados+= imputarj->sellados
         d_excesos+= imputarj->excesos
         d_acuenta+= imputarj->acuenta
      else
         t_capital+= imputarj->capital
         t_interes+= imputarj->interes
         t_gastos+= imputarj->gastos
         t_punitorios+= imputarj->punitorios
         t_sellados+= imputarj->sellados
         t_excesos+= imputarj->excesos
         t_acuenta+= imputarj->acuenta
         t_ajustes+= imputarj->ajustes
      endif
   endif
   imputarj->(dbSkip())
enddo

totacuenta:= 0
ia_capital:= 0
ia_interes:= 0
ia_gastos:= 0
ia_punitorios:= 0
ia_sellados:= 0
ia_excesos:= 0
ia_acuenta:= 0

if t_acuenta>0

   totacuenta:= t_acuenta

   //primero imputo el monto acuenta
   While .t.
      if t_capital > 0
         if t_capital > t_acuenta
            ia_capital += t_acuenta
            t_capital -= t_acuenta
            t_acuenta:= 0
            exit
         else
            ia_capital += t_capital
            t_acuenta-= t_capital
            t_capital:= 0
            if t_acuenta <= 0
               exit
            endif
         endif
      endif

      if t_sellados > 0
         if t_sellados > t_acuenta
            ia_sellados += t_acuenta
            t_sellados -= t_acuenta
            t_acuenta:= 0
            exit
         else
            ia_sellados += t_sellados
            t_acuenta-= t_sellados
            t_sellados:= 0
            if t_acuenta <= 0
               exit
            endif
         endif
      endif

      if t_excesos > 0
         if t_excesos > t_acuenta
            ia_excesos += t_acuenta
            t_excesos -= t_acuenta
            t_acuenta:= 0
            exit
         else
            ia_excesos += t_excesos
            t_acuenta-= t_excesos
            t_excesos:= 0
            if t_acuenta <= 0
               exit
            endif
         endif
      endif

      if t_gastos > 0
         if t_gastos > t_acuenta
            ia_gastos += t_acuenta
            t_gastos -= t_acuenta
            t_acuenta:= 0
            exit
         else
            ia_gastos += t_gastos
            t_acuenta-= t_gastos
            t_gastos:= 0
            if t_acuenta <= 0
               exit
            endif
         endif
      endif

      if t_interes > 0
         if t_interes > t_acuenta
            ia_interes += t_acuenta
            t_interes -= t_acuenta
            t_acuenta:= 0
            exit
         else
            ia_interes += t_interes
            t_acuenta-= t_interes
            t_interes:= 0
            if t_acuenta <= 0
               exit
            endif
         endif
      endif

      if t_punitorios > 0
         if t_punitorios > t_acuenta
            ia_punitorios += t_acuenta
            t_punitorios -= t_acuenta
            t_acuenta:= 0
            exit
         else
            ia_punitorios += t_punitorios
            t_acuenta-= t_punitorios
            t_punitorios:= 0
            if t_acuenta <= 0
               exit
            endif
         endif
      endif
      exit
   enddo
endif

totajustes:= t_ajustes

if t_ajustes<>0

   //imputo los ajustes
   While .t.
      if t_capital > 0
         if t_capital > t_ajustes
            ia_capital += t_ajustes
            t_capital -= t_ajustes
            t_ajustes:= 0
            exit
         else
            ia_capital += t_capital
            t_ajustes-= t_capital
            t_capital:= 0
            if t_ajustes <= 0
               exit
            endif
         endif
      endif

      if t_sellados > 0
         if t_sellados > t_ajustes
            ia_sellados += t_ajustes
            t_sellados -= t_ajustes
            t_ajustes:= 0
            exit
         else
            ia_sellados += t_sellados
            t_ajustes-= t_sellados
            t_sellados:= 0
            if t_ajustes <= 0
               exit
            endif
         endif
      endif

      if t_excesos > 0
         if t_excesos > t_ajustes
            ia_excesos += t_ajustes
            t_excesos -= t_ajustes
            t_ajustes:= 0
            exit
         else
            ia_esxcesos += t_excesos
            t_ajustes-= t_excesos
            t_excesos:= 0
            if t_ajustes <= 0
               exit
            endif
         endif
      endif

      if t_gastos > 0
         if t_gastos > t_ajustes
            ia_gastos += t_ajustes
            t_gastos -= t_ajustes
            t_ajustes:= 0
            exit
         else
            ia_gastos += t_gastos
            t_ajustes-= t_gastos
            t_gastos:= 0
            if t_ajustes <= 0
               exit
            endif
         endif
      endif

      if t_interes > 0
         if t_interes > t_ajustes
            ia_interes += t_ajustes
            t_interes -= t_ajustes
            t_ajustes:= 0
            exit
         else
            ia_interes += t_interes
            t_ajustes-= t_interes
            t_interes:= 0
            if t_ajustes <= 0
               exit
            endif
         endif
      endif

      if t_punitorios > 0
         if t_punitorios > t_ajustes
            ia_punitorios += t_ajustes
            t_punitorios -= t_ajustes
            t_ajustes:= 0
            exit
         else
            ia_punitorios += t_punitorios
            t_ajustes-= t_punitorios
            t_punitorios:= 0
            if t_ajustes <= 0
               exit
            endif
         endif
      endif
      exit
   enddo
endif


//agrego la imputacion
if !(ia_capital==0 .and. ia_interes==0 .and. ia_gastos==0 .and. ia_punitorios==0 .and. ia_sellados==0 .and. ia_excesos==0 .and. (-totacuenta + (t_acuenta))==0 .and. (-totajustes + (t_ajustes))==0)
   imputarj->(ndbappend())
   imputarj->titular := xtitu
   imputarj->ntarj := xtarj
   imputarj->codint:= 2
   imputarj->fecha:= xfecliq
   imputarj->liq:= xliq
   imputarj->venc:= xfecliq
   imputarj->capital:= -ia_capital
   imputarj->interes:= -ia_interes
   imputarj->gastos:= -ia_gastos
   imputarj->punitorios:= -ia_punitorios
   imputarj->sellados:= -ia_sellados
   imputarj->excesos:= -ia_excesos
   imputarj->acuenta:= -totacuenta + (t_acuenta)
   imputarj->ajustes:= -totajustes + (t_ajustes)
   imputarj->moneda:= "P"
endif

//ahora los dolares
totacuenta:= 0
ia_capital:= 0
ia_interes:= 0
ia_gastos:= 0
ia_punitorios:= 0
ia_sellados:= 0
ia_excesos:= 0
ia_acuenta:= 0

if d_acuenta>0

   totacuenta:= d_acuenta

   //primero imputo el monto acuenta
   While .t.
      if d_capital > 0
         if d_capital > d_acuenta
            ia_capital += d_acuenta
            d_capital -= d_acuenta
            d_acuenta:= 0
            exit
         else
            ia_capital += d_capital
            d_acuenta-= d_capital
            d_capital:= 0
            if d_acuenta <= 0
               exit
            endif
         endif
      endif

      if d_sellados > 0
         if d_sellados > d_acuenta
            ia_sellados += d_acuenta
            d_sellados -= d_acuenta
            d_acuenta:= 0
            exit
         else
            ia_sellados += d_sellados
            d_acuenta-= d_sellados
            d_sellados:= 0
            if d_acuenta <= 0
               exit
            endif
         endif
      endif

      if d_excesos > 0
         if d_excesos > d_acuenta
            ia_excesos += d_acuenta
            d_excesos -= d_acuenta
            d_acuenta:= 0
            exit
         else
            ia_excesos += d_excesos
            d_acuenta-= d_excesos
            d_excesos:= 0
            if d_acuenta <= 0
               exit
            endif
         endif
      endif

      if d_gastos > 0
         if d_gastos > d_acuenta
            ia_gastos += d_acuenta
            d_gastos -= d_acuenta
            d_acuenta:= 0
            exit
         else
            ia_gastos += d_gastos
            d_acuenta-= d_gastos
            d_gastos:= 0
            if d_acuenta <= 0
               exit
            endif
         endif
      endif

      if d_interes > 0
         if d_interes > d_acuenta
            ia_interes += d_acuenta
            d_interes -= d_acuenta
            d_acuenta:= 0
            exit
         else
            ia_interes += d_interes
            d_acuenta-= d_interes
            d_interes:= 0
            if d_acuenta <= 0
               exit
            endif
         endif
      endif

      if d_punitorios > 0
         if d_punitorios > d_acuenta
            ia_punitorios += d_acuenta
            d_punitorios -= d_acuenta
            d_acuenta:= 0
            exit
         else
            ia_punitorios += d_punitorios
            d_acuenta-= d_punitorios
            d_punitorios:= 0
            if d_acuenta <= 0
               exit
            endif
         endif
      endif
      exit
   enddo
endif


//agrego la imputacion
if !(ia_capital==0 .and. ia_interes==0 .and. ia_gastos==0 .and. ia_punitorios==0 .and. ia_sellados==0 .and. ia_excesos==0 .and. (-totacuenta + (d_acuenta))==0)
   imputarj->(ndbappend())
   imputarj->titular := xtitu
   imputarj->ntarj := xtarj
   imputarj->codint:= 2
   imputarj->fecha:= xfecliq
   imputarj->liq:= xliq
   imputarj->venc:= xfecliq
   imputarj->capital:= -ia_capital
   imputarj->interes:= -ia_interes
   imputarj->gastos:= -ia_gastos
   imputarj->punitorios:= -ia_punitorios
   imputarj->sellados:= -ia_sellados
   imputarj->excesos:= -ia_excesos
   imputarj->acuenta:= -totacuenta + (d_acuenta)
   imputarj->moneda:= "D"
endif

Return


Procedure CargaLiq(xfecliq,xtitu,xtarj,xliq,t_sellados,t_excesos,t_puniliq,t_debautom,d_sellados,d_excesos,d_puniliq,d_debautom)

if t_sellados<>0 .or. t_excesos<>0 .or. t_puniliq<>0 .or. t_debautom<>0
   imputarj->(ndbappend())
   imputarj->titular := xtitu
   imputarj->ntarj := xtarj
   imputarj->codint:= 3
   imputarj->fecha:= xFecLiq
   imputarj->liq:= xliq
   imputarj->venc:= xFecliq
   imputarj->sellados:= t_sellados
   imputarj->excesos := t_excesos
   imputarj->punitorios:= t_puniliq
   imputarj->capital:= t_debautom
   imputarj->moneda  := "P"
endif
if d_sellados<>0 .or. d_excesos<>0 .or. d_puniliq<>0 .or. d_debautom<>0
   imputarj->(ndbappend())
   imputarj->titular := xtitu
   imputarj->ntarj := xtarj
   imputarj->codint:= 3
   imputarj->fecha:= xFecLiq
   imputarj->liq:= xliq
   imputarj->venc:= xFecliq
   imputarj->sellados:= d_sellados
   imputarj->excesos := d_excesos
   imputarj->punitorios:= d_puniliq
   imputarj->capital:= d_debautom
   imputarj->moneda  := "D"
endif
imputaPAC(xliq,xFecLiq,xtitu,xtarj)
Return

Procedure GeneraCupon()
cupones->(dbSeek(cta_tarj->cupon,.f.))
if !empty(cupones->plan)
   xCapital:= cupones->(total/(1+comision))
   xInteres:= cupones->total-xCapital
else
   if "^"+alltrim(str(cupones->comercio))+"^"$"^99^100^106^"
      xCapital:= cupones->(total/(1+(comision/100)))
      xInteres:= cupones->total-xCapital
   else
      xCapital:= cupones->montobase
      xInteres:= cupones->total-xCapital
   endif
endif
xaux:= xCapital
cup_item->(dbSeek(str(cta_tarj->cupon),.f.))
while cup_item->(!Eof() .and. nrocupon==cta_tarj->cupon)
   imputarj->(ndbappend())
   imputarj->titular := cup_item->titular
   imputarj->ntarj := cupones->ntarj
   imputarj->codint:= 1
   imputarj->fecha:= cupones->fecpres
   imputarj->cupon:= cup_item->nrocupon
   imputarj->venc:= cup_item->(atod({01,mes,ano}))
   imputarj->moneda:= if(cupones->moneda=="D","D","P")
   //ver el devengamiento
   if cupones->coddev==1
      //ver aca
      if xaux>=cupones->impcuota
         CapCuo:= cupones->impcuota
      else
         CapCuo:= xAux
      endif
      Int:= cupones->impcuota-CapCuo
      xAux-= CapCuo
   else
      CapCuo:=Round(xCapital/cupones->cuotas,2)
      Int:=(cupones->ImpCuota-CapCuo)
   endif
   imputarj->capital:= Capcuo
   imputarj->interes:= Int
   cup_item->(dbSkip())
EndDo
Return
