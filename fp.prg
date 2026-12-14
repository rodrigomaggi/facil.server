#include "print.ch"
#include "inkey.ch"

Function FormaPago(tPesos,tDolar,exj,cancela,noabort,xabog,espago,tBonos,smora,porctope,lCER,porcdolar,eshipo)
Local aRta:= {},scr:= saveScreen()
Local getlist:= {}
Local mDolar:= tDolar
Local mBonos:= 0
Local mLecop:= 0
Local mPesos:= 0
Local dDolar:= tDolar
Local dPesos:= tPesos
Local iBonos:= 0
Local iLecop:= 0
Local iDolar:= 0
Local iPesos:= 0
Local vDxP:= 0
Local vBxP:= 0
Local vLxP:= 0
Local dxp:= 0
local bxp:= 0
local lxp:= 0
local DXB:= 0
local DXL:= 0
local auxi:= 0
local xop:= 0
local ok7
local xpesdep:= 0 //14/12/2026
local xtoldep:= 0
ifnil(@lcer,.f.)
ifnil(@porctope,0.50)
ifnil(@porcdolar,1)
ifnil(@smora,.f.)
ifnil(@espago,.f.)
ifnil(@tBonos,0)
ifnil(@eshipo,.f.)
smora:= .f.
if !(Str(xAbog,1)$"0456" .or. rangos(xAbog,20,40) .or. xabog==99)
    //           1              2         3            4 5 6 7 8 9 0 1 2 3 4 5
   aRta:= {tPesos+tDolar+tBonos,0,tPesos+tDolar+tBonos,0,0,0,0,0,0,0,0,0,0,0,0}
   Return aRta
endif
While .t.
   auxi:= 0
   dxp:= 0
   mDolar:= tDolar
   mBonos:= 0
   mLecop:= 0
   mPesos:= 0
   dBonos:= tBonos
   dDolar:= tDolar
   dPesos:= tPesos
   iBonos:= 0
   iLecop:= 0
   iDolar:= 0
   iPesos:= 0
   mPesos:= 0
   vDxP:= 0
   vBxP:= 0
   vLxP:= 0
   cdxp:= 0
   xxdxp:= 0
   xxbxp:= 0
   xxlxp:= 0
   dxp:= 0
   bxp:= 0
   lxp:= 0
   DXB:= 0
   DXL:= 0
   cotVDXP:= 0
   cotCDXP:= 0
   cotVBXP:= 0
   cotCBXP:= 0
   cotVLXP:= 0
   cotCLXP:= 0
   cotVDXB:= 0
   cotCDXB:= 0
   cotVDXL:= 0
   cotCDXL:= 0
   if xabog==99 .or. smora
      cotVDXP:= 1
      cotCDXP:= 1
      cotVBXP:= 1
      cotCBXP:= 1
      cotVLXP:= 1
      cotCLXP:= 1
      cotVDXB:= 1
      cotCDXB:= 1
      cotVDXL:= 1
      cotCDXL:= 1
   endif
   if espago
      cotCDXP:= 1
      cotCBXP:= 1
      cotCLXP:= 1
      cotVDXP:= 1
      cotCDXP:= 1
      cotVBXP:= 1
      cotCBXP:= 1
      cotVLXP:= 1
      cotCLXP:= 1
      cotVDXB:= 1
      cotCDXB:= 1
      cotVDXL:= 1
      cotCDXL:= 1
   endif
   if !smora
      if lCER
         cotVDXP:= cambio->AV_DXP_CER
         cotVDXB:= cambio->AV_DXB_CER
         cotVDXL:= cambio->AV_DXL_CER
      endif
   endif
   if espago
      lCer:= .f.
      cotVDXP:= 1
      cotVDXB:= 1
      cotVDXL:= 1
      porctope:= 1
   endif
   if porctope==1
      cotCDXP:= 1
      cotCBXP:= 1
      cotCLXP:= 1
      cotCDXP:= 1
      cotVBXP:= 1
      cotCBXP:= 1
      cotVLXP:= 1
      cotCLXP:= 1
      //cotVDXB:= 1
      cotCDXB:= 1
      //cotVDXL:= 1
      cotCDXL:= 1
      //cotVDXP:= 1
   endif
   if eshipo
      cotvdxp:= coti->vd //antes cd 2/6/9
   endif
   nRecu(5,5,18,70)
   topeLecop:= 0
   topeBono:= 0
   topeBono:= tBonos+tPesos+cambio(tDolar,"DXP","+","V",exj,0)
   @ 6,40 Say "Total en Pesos: "+Str(topeBono,12,2)
   @ 8,40 Say "Total en Dolar: "+Str(tDolar+cambio(tPesos,"DXP","-","C",exj,0)+cambio(tBonos,"DXB","-","C",exj,0),12,2)
   //@ 9,30 Say "Total en Bonos: "+Str(tBonos+cambio(tDolar,"DXB","+","V",exj,0,.t.)+cambio(tPesos,"BXP","-","C",exj,0),10,2) //x
   //@10,30 Say "Total en Lecop: "+Str(tBonos+cambio(tDolar,"DXL","+","V",exj,0,.t.)+cambio(tPesos,"LXP","-","C",exj,0),10,2) //x
   if porctope<>1
      if !espago
         if !smora
            if (!exj .or. Str(xAbog,1)$"0456")
               cotVBXP:= cambio->V_BXP50
               cotCBXP:= cambio->C_BXP50
               cotVLXP:= cambio->V_LXP50
               cotCLXP:= cambio->C_LXP50
            else
               cotVBXP:= 0
               cotCBXP:= 0
               cotVLXP:= 0
               cotCLXP:= 0
            endif
         endif
      endif
   endif
   //@ 9,30 Say "Total en Bonos: "+Str(tBonos+cambio(tDolar,"DXB","+","V",exj,0,.t.)+cambio(tPesos,"BXP","-","C",exj,0),10,2) //x
   //@10,30 Say "Total en Lecop: "+Str(tBonos+cambio(tDolar,"DXL","+","V",exj,0,.t.)+cambio(tPesos,"LXP","-","C",exj,0),10,2) //x
   if !espago
      cotVBXP:= 0
      cotCBXP:= 0
      cotVLXP:= 0
      cotCLXP:= 0
   endif
   if !exj .or. Str(xAbog,1)$"0456"
      //LOS BONOS EL TOPE ES 100% PARA BONOS 100% PARA DOLARES 50% PARA PESOS
      if porcdolar==0.5
         cotVDXB:= 1
         cotVDXL:= 1
      endif
      topeBono:= tBonos+cambio(tDolar*porcdolar,"DXB","-","V",exj,0)+cambio(tPesos*porctope,"BXP","-","V",exj,0) //x
      xterm:= val(right(str(topebono,10,2),4))
      do case
      case xterm<1
         topebono:= val(left(str(topebono,10,2),6)+"0.00")
      case xterm<2
         topebono:= val(left(str(topebono,10,2),6)+"0.00")+1
      case xterm<3
         topebono:= val(left(str(topebono,10,2),6)+"0.00")+2
      case xterm<4
         topebono:= val(left(str(topebono,10,2),6)+"0.00")+3
      case xterm<5
         topebono:= val(left(str(topebono,10,2),6)+"0.00")+4
      case xterm<6
         topebono:= val(left(str(topebono,10,2),6)+"0.00")+5
      case xterm<7
         topebono:= val(left(str(topebono,10,2),6)+"0.00")+6
      case xterm<8
         topebono:= val(left(str(topebono,10,2),6)+"0.00")+7
      case xterm<9
         topebono:= val(left(str(topebono,10,2),6)+"0.00")+8
      otherwise
         topebono:= val(left(str(topebono,10,2),6)+"0.00")+9
      endcase
   else
      topeBono:= tBonos+cambio(tDolar,"DXB","-","V",exj,0,.t.)+cambio(tPesos,"BXP","-","V",exj,0) //x
   endif
   if tpesos>0
      //@ 9,30 Say "Total en Bonos: "+Str(tBonos+cambio(tDolar,"DXB","+","V",exj,0,.t.)+cambio(tPesos-topeBono,"BXP","-","C",exj,0)+topeBono,10,2) //x
      //@10,30 Say "Total en Lecop: "+Str(tBonos+cambio(tDolar,"DXL","+","V",exj,0,.t.)+cambio(tPesos-topeBono,"LXP","-","C",exj,0)+topeBono,10,2) //x
   endif
   //@ 7,30 Say " Tope en Bonos: "+Str(topeBono,10,2)
   if !lCER                                                
      @ 6,6 Say "U$S"+Str(tDolar,12,2) Get mDolar Picture "999999999.99" Valid mDolar>=0
   else
      mDolar:= 0
      @ 6,6 Say "U$S"+Str(tDolar,12,2) Get mDolar Picture "999999999.99"
   endif
   @ 7,6 Say " $ "+Str(tPesos,12,2)
   //@ 8,6 Say "BON"+Str(tBonos,8,2) Get mBonos Picture "9999999.99" Valid mBonos==0 When .f.
   //@ 8,6 Say "NAC"+Str(tBonos,8,2) Get mLecop Picture "9999999.99" Valid mLecop>=0
   ok7:= SetKey(K_F7,{|| cambiocot(tPesos,tDolar,tBonos,exj,porctope,lcer,xabog,porcdolar)})
   Read
   SetKey(K_F7,ok7)
   if lastkey()==27
      if noabort
         Loop
      endif
      aRta:= {}
      restore Screen From Scr
      Return
   else
      if !espago .and. tDolar>0 .and. mDolar<tDolar //.and. mBonos==0
         xrecendolar:= .t.  //confirm("Recibo en",{"DOLAR","PESOS"})==1
      else
         xrecendolar:= .t.
      endif
      topelecop:= topebono
      iLecop:= max(min(mLecop,topebono),0)
      topelecop:= ilecop
      topebono:= topebono-topelecop
      iBonos:= max(min(mBonos,topebono),0)
      iDolar:= mDolar
      if dBonos>0
         if dBonos>=iLecop
            dBonos-=iLecop
            iLecop:=0
         else
            iLecop-= dBonos
            dBonos:= 0
         endif
      endif
      if dBonos>0
         if dBonos>=iBonos
            dBonos-=iBonos
            iBonos:=0
         else
            iBonos-= dBonos
            dBonos:= 0
         endif
      endif
      if dDolar>0
         if iLecop>0
            auxi:= cambio(iLecop,"DXL","-","V",exj,@dxl,.t.)
            if dDolar>=auxi
               dDolar-= auxi
               auxi:= 0
            else
               auxi-= dDolar
               dDolar:= 0
            endif
            iLecop:= cambio(auxi,"DXL","+","V",exj,@dxl,.t.)
            dxl:= -dxl
         endif
         if iBonos>0
            auxi:= cambio(iBonos,"DXB","-","V",exj,@dxb,.t.)
            if dDolar>=auxi
               dDolar-= auxi
               auxi:= 0
            else
               auxi-= dDolar
               dDolar:= 0
            endif
            iBonos:= cambio(auxi,"DXB","+","V",exj,@dxb,.t.)
            dxb:= -dxb
         endif
      endif
      if iDolar>0
         if dDolar>=iDolar
            dDolar-=iDolar
            iDolar:=0
         else
            iDolar-= dDolar
            dDolar:= 0
         endif
      endif
      if iDolar>0
         auxi:= cambio(iDolar,"DXB","+","C",exj,@dxb)
         if dBonos>=auxi
            dBonos-= auxi
            auxi:= 0
         else
            auxi-= dBonos
            dBonos:= 0
         endif
         iDolar:= cambio(auxi,"DXB","-","C",exj,@dxb)
         dxb:= -dxb
      endif
      if dDolar>0
         dPesos+= cambio(dDolar,"DXP","+","V",exj,@dxp)
         dDolar:= 0
      endif
      if dBonos>0
         dPesos+= dBonos
         dBonos:= 0
      endif
      if iLecop>0
         auxi:= cambio(iLecop,"LXP","+","V",exj,@lxp) //x
         if dPesos>=auxi
            dPesos-= auxi
            auxi:= 0
         else
            auxi-= dPesos
            dPesos:= 0
         endif
         iLecop:= cambio(auxi,"LXP","-","V",exj,@lxp) //x
      endif
      if iBonos>0
         auxi:= cambio(iBonos,"BXP","+","V",exj,@bxp) //x
         if dPesos>=auxi
            dPesos-= auxi
            auxi:= 0
         else
            auxi-= dPesos
            dPesos:= 0
         endif
         iBonos:= cambio(auxi,"BXP","-","V",exj,@bxp) //x
      endif
      if iDolar>0
         auxi:= cambio(iDolar,"DXP","+","C",exj,@xxdxp) //esto es 1 a 1
         if dPesos>=auxi
            dPesos-= auxi
            auxi:= 0
         else
            auxi-= dPesos
            dPesos:= 0
         endif
         iDolar:= cambio(auxi,"DXP","-","C",exj,@xxdxp) //esto es 1 a 1
      endif
      mPesos:= dPesos
      dPesos:= 0
      if iDolar>0
         vDxP:= cambio(iDolar,"DXP","+","C",exj,@xxdxp) //esto es 1 a 1
         @10,6 Say "Vuelto en Dolares: "+Str(iDolar,12,2)+" en Pesos "+Str(vDxP,12,2)
         mPesos-= vDxP
      endif
      if mLecop>topeLecop
         iLecop+= (mLecop-topelecop)
      endif
      if mBonos>topebono
         iBonos+= (mBonos-topebono)
      endif
      if iLecop>0
         xxlxp:= 0
         vLxP:= cambio(ilecop,"LXP","+","C",exj,@xxlxp) //esto es 1 a 1.10
         if espago
            cotCLXP:= 0
         endif
         //@11,6 Say "Vuelto en Lecop: "+Str(ilecop,10,2)+" en Pesos: "+Str(vLxP,10,2)
         mPesos-= vLxP
      endif
      if iBonos>0
         xxbxp:= 0
         vBxP:= cambio(ibonos,"BXP","+","C",exj,@xxbxp) //esto es 1 a 1.10
         if espago
            cotCBXP:= 0
         endif
         //@12,6 Say "Vuelto en Bonos: "+Str(iBonos,10,2)+" en Pesos: "+Str(vBxP,10,2)
         mPesos-= vBxP
      endif
      dxp-= xxdxp
      bxp-= xxbxp
      lxp-= xxlxp
      @ 7,6 Say " $ "+Str(tPesos,8,2)+" "+Str(mPesos,12,2)
      //@ 8,6 Say "BON"+Str(tBonos,8,2)+" "+Str(mBonos,10,2)
      //@ 9,6 Say "     LECOP: "+Str(mLecop,10,2)
      @13,6 Say "Cambios de Cotizacion: D x P:"+Str(dxp,12,2)
      //14/12/2026 credito en dolares pagado en pesos (por ej. una transferencia):
      //se puede cargar el importe exacto en pesos que entro. los dolares no cambian,
      //solo se acepta una diferencia de hasta medio centavo de dolar por redondeo
      if eshipo .and. round(mPesos,2)>0 .and. cotVDXP>0
         xpesdep:= round(mPesos,2)
         xtoldep:= round(cotVDXP*0.005,2)+0.01
         @14,6 Say "Pesos recibidos:" Get xpesdep Picture "999999999.99" Valid abs(xpesdep-mPesos)<=xtoldep
         Read
         if lastkey()<>27
            mPesos:= xpesdep
            @ 7,6 Say " $ "+Str(tPesos,8,2)+" "+Str(mPesos,12,2)
         endif
      endif
      //@14,6 Say "                       B x P:"+Str(bxp,10,2)
      //@15,6 Say "                       L x P:"+Str(lxp,10,2)
      //@16,6 Say "                       D x B:"+Str(dxb,10,2)
      //@17,6 Say "                       D x L:"+Str(dxl,10,2)
      /*
      if !cancela .and. (round(vLxP,2)>0 .or. round(vBxP,2)>0 .or. round(vDxP,2)>0)
         @18,6 Say "Error!!! no se da vuelto en BONOS ni U$S"
         @19,6 Say "cuando no es cancelacion"
         if !Autorizado("EXTRASUP")
            nInkey(0)
            Loop
         endif
      endif
      */
      if !espago
         if round(vBXP,2)>0 .and. round(mPesos,2)<-0.5
            @18,6 Say "Error!!! no se da vuelto en Pesos de los BONOS"
            //if !Autorizado("EXTRASUP")
               nInkey(0)
               Loop
            //endif
         endif
         if round(vLXP,2)>0 .and. round(mPesos,2)<-0.5
            @18,6 Say "Error!!! no se da vuelto en Pesos de los LECOP"
            //if !Autorizado("EXTRASUP")
               nInkey(0)
               Loop
            //endif
         endif
      endif
      /*
      if round(vDXP,2)>0 .and. round(mPesos,2)<-0.5
         @18,6 Say "Error!!! no se da vuelto en Pesos de los DOLARES"
         //if !Autorizado("EXTRASUP")
            nInkey(0)
            Loop
         //endif
      endif
      */
   endif
   if confirm("Confirma Datos",{"Si","No"})==1
      exit
   endif
enddo  //  1     2       3     4       5     6     7     8      9   10  11  12   13     14     15
aRta:= {tPesos,TDolar,mPesos,mDolar,mBonos,iDolar,vDxP,iBonos,vBxP,dxp,bxp,dxb,tBonos,mLecop,iLecop}
restore Screen From Scr
Return aRta

Procedure cambiocot(tPesos,tDolar,tBonos,exj,porctope,lcer,xabog,porcdolar)
local scr:= SaveScreen()
local getlist:= {}
if !n_Login()
   return
endif
if !Autorizado({"SUPER","SUPLENTE"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   return
endif
if lcer
   cotVDXP:= cambio->AV_DXP_CER
   cotVDXB:= cambio->AV_DXB_CER
   cotVDXL:= cambio->AV_DXL_CER
endif
if porcdolar==0.5
   cotVDXB:= 1
   cotVDXL:= 1
endif
xtopeBono:= tBonos+cambio(tDolar*porcdolar,"DXB","-","V",exj,0)+cambio(tPesos*porctope,"BXP","-","C",exj,0) //x
if (!exj .or. Str(xAbog,1)$"0456")
   cotVBXP:= cambio->V_BXP50
   cotCBXP:= cambio->C_BXP50
   cotVLXP:= cambio->V_LXP50
   cotCLXP:= cambio->C_LXP50
else
   cotVBXP:= 0
   cotCBXP:= 0
   cotVLXP:= 0
   cotCLXP:= 0
endif
if porcdolar==0.5
   cotVDXB:= 1
   cotVDXL:= 1
endif
topeBono:= tBonos+cambio(tDolar,"DXB","-","V",exj,0)+cambio(tPesos,"BXP","-","C",exj,0) //x
cotVBXP:= 0
cotCBXP:= 0
cotVLXP:= 0
cotCLXP:= 0
cotVDXP:= cambio->AV_DXP
cotCDXP:= cambio->AC_DXP
cotVBXP:= cambio->AV_BXP
cotCBXP:= cambio->AC_BXP
cotVLXP:= cambio->AV_LXP
cotCLXP:= cambio->AC_LXP
cotVDXB:= cambio->AV_DXB
cotCDXB:= cambio->AC_DXB
cotVDXL:= cambio->AV_DXL
cotCDXL:= cambio->AC_DXL
if lcer
   cotVDXP:= cambio->AV_DXP_CER
   cotVDXB:= cambio->AV_DXB_CER
   cotVDXL:= cambio->AV_DXL_CER
endif
if porcdolar==0.5
   cotVDXB:= 1
   cotVDXL:= 1
endif
nRecu(5,5,17,40)
@ 6,6 Say "Tope Bonos:" Get topeBono Picture "9999999.99"
if Autorizado("EXTRASUP")
   @ 7,6 Say "Dolar x Pesos Vend:" Get cotVDXP  Picture "9.9999"
   @ 8,6 Say "Dolar x Pesos Comp:" Get cotCDXP  Picture "9.9999"
endif
Read
if Autorizado("EXTRASUP")
   if topebono>xtopeBono .and. (!exj .or. Str(xAbog,1)$"0456")
      cotVBXP:= cambio->V_BXP50
      cotCBXP:= cambio->C_BXP50
      cotVLXP:= cambio->V_LXP50
      cotCLXP:= cambio->C_LXP50
   else
      cotVBXP:= 0
      cotCBXP:= 0
      cotVLXP:= 0
      cotCLXP:= 0
   endif
   //@ 9,6 Say "Dolar x Bonos Vend:" Get cotVDXB  Picture "9.9999"
   //@10,6 Say "Dolar x Bonos Comp:" Get cotCDXB  Picture "9.9999"
   //@11,6 Say "Bonos x Pesos Vend:" Get cotVBXP  Picture "9.9999"
   //@12,6 Say "Bonos x Pesos Comp:" Get cotCBXP  Picture "9.9999"
   //@13,6 Say "Dolar x Lecop Vend:" Get cotVDXL  Picture "9.9999"
   //@14,6 Say "Dolar x Lecop Comp:" Get cotCDXL  Picture "9.9999"
   //@15,6 Say "Lecop x Pesos Vend:" Get cotVLXP  Picture "9.9999"
   //@16,6 Say "Lecop x Pesos Comp:" Get cotCLXP  Picture "9.9999"
   read
else
   if topebono>xtopeBono .and. (!exj .or. Str(xAbog,1)$"0456")
      cotVBXP:= cambio->V_BXP50
      cotCBXP:= cambio->C_BXP50
      cotVLXP:= cambio->V_LXP50
      cotCLXP:= cambio->C_LXP50
      cotVDXB:= 0
   else
      cotVBXP:= 0
      cotCBXP:= 0
      cotVLXP:= 0
      cotCLXP:= 0
   endif
endif
restore Screen From Scr
//@ 7,30 Say " Tope en Bonos: "+Str(topeBono,10,2)
@ 6,30 Say "Total en Pesos: "+Str(tBonos+tPesos+cambio(tDolar,"DXP","+","V",exj,0),10,2)
@ 8,30 Say "Total en Dolar: "+Str(tDolar+cambio(tPesos,"DXP","-","C",exj,0)+cambio(tBonos,"DXB","-","C",exj,0),10,2)
//@ 9,30 Say "Total en Bonos: "+Str(tBonos+cambio(tDolar,"DXB","+","V",exj,0,.t.)+cambio(tPesos,"BXP","-","C",exj,0),10,2) //x
//@10,30 Say "Total en Lecop: "+Str(tBonos+cambio(tDolar,"DXL","+","V",exj,0,.t.)+cambio(tPesos,"LXP","-","C",exj,0),10,2) //x
return

Function cambio(x,m,t,cv,exj,difmon,divi)
local valini:= x
ifnil(@divi,.f.)
if exj
   if cv=="V"
      do case
      case m=="DXP"
         if cotVDXP<>0
            if t=="+"
               x:= x*cotVDXP
            else
               x:= x/cotVDXP
            endif
         else
            if t=="+"
               x:= x*cambio->EV_DXP
            else
               x:= x/cambio->EV_DXP
            endif
         endif
      case m=="DXB"
         if divi
            if cotVDXB<>0
               if t=="+"
                  x:= x*(2-cotVDXB)
               else
                  x:= x/(2-cotVDXB)
               endif
            else
               if t=="+"
                  x:= x*(2-cambio->EV_DXB)
               else
                  x:= x/(2-cambio->EV_DXB)
               endif
            endif
         else
            if cotVDXB<>0
               if t=="+"
                  x:= x*cotVDXB
               else
                  x:= x/cotVDXB
               endif
            else
               if t=="+"
                  x:= x*cambio->EV_DXB
               else
                  x:= x/cambio->EV_DXB
               endif
            endif
         endif
      case m=="DXL"
         if divi
            if cotVDXL<>0
               if t=="+"
                  x:= x*(2-cotVDXL)
               else
                  x:= x/(2-cotVDXL)
               endif
            else
               if t=="+"
                  x:= x*(2-cambio->EV_DXL)
               else
                  x:= x/(2-cambio->EV_DXL)
               endif
            endif
         else
            if cotVDXL<>0
               if t=="+"
                  x:= x*cotVDXL
               else
                  x:= x/cotVDXL
               endif
            else
               if t=="+"
                  x:= x*cambio->EV_DXL
               else
                  x:= x/cambio->EV_DXL
               endif
            endif
         endif
      case m=="BXP"
         if cotVBXP <> 0
            if t=="+"
               x:= x*cotVBXP
            else
               x:= x/cotVBXP
            endif
         else
            if t=="+"
               x:= x*cambio->EV_BXP
            else
               x:= x/cambio->EV_BXP
            endif
         endif
      case m=="LXP"
         if cotVLXP <> 0
            if t=="+"
               x:= x*cotVLXP
            else
               x:= x/cotVLXP
            endif
         else
            if t=="+"
               x:= x*cambio->EV_LXP
            else
               x:= x/cambio->EV_LXP
            endif
         endif
      endcase
   else
      do case
      case m=="DXP"
         if cotCDXP <> 0
            if t=="+"
               x:= x*cotCDXP
            else
               x:= x/cotCDXP
            endif
         else
            if t=="+"
               x:= x*cambio->EC_DXP
            else
               x:= x/cambio->EC_DXP
            endif
         endif
      case m=="DXB"
         if cotCDXB<>0
            if t=="+"
               x:= x*cotCDXB
            else
               x:= x/cotCDXB
            endif
         else
            if t=="+"
               x:= x*cambio->EC_DXB
            else
               x:= x/cambio->EC_DXB
            endif
         endif
      case m=="DXL"
         if cotCDXL<>0
            if t=="+"
               x:= x*cotCDXL
            else
               x:= x/cotCDXL
            endif
         else
            if t=="+"
               x:= x*cambio->EC_DXL
            else
               x:= x/cambio->EC_DXL
            endif
         endif
      case m=="BXP"
         if cotCBXP <> 0
            if t=="+"
               x:= x*cotCBXP
            else
               x:= x/cotCBXP
            endif
         else
            if t=="+"
               x:= x*cambio->EC_BXP
            else
               x:= x/cambio->EC_BXP
            endif
         endif
      case m=="LXP"
         if cotCLXP <> 0
            if t=="+"
               x:= x*cotCLXP
            else
               x:= x/cotCLXP
            endif
         else
            if t=="+"
               x:= x*cambio->EC_LXP
            else
               x:= x/cambio->EC_LXP
            endif
         endif
      endcase
   endif
else
   //cambio(dDolar,"DXP","+","V",exj,@dxp)
   if cv=="V"
      do case
      case m=="DXP"
         if cotVDXP <> 0
            if t=="+"
               x:= x*cotVDXP
            else
               x:= x/cotVDXP
            endif
         else
            if t=="+"
               x:= x*cambio->AV_DXP
            else
               x:= x/cambio->AV_DXP
            endif
         endif
      case m=="DXB"
         if divi
            if cotVDXB<>0
               if t=="+"
                  x:= x*(2-cotVDXB)
               else
                  x:= x/(2-cotVDXB)
               endif
            else
               if t=="+"
                  x:= x*(2-cambio->AV_DXB)
               else
                  x:= x/(2-cambio->AV_DXB)
               endif
            endif
         else
            if cotVDXB<>0
               if t=="+"
                  x:= x*cotVDXB
               else
                  x:= x/cotVDXB
               endif
            else
               if t=="+"
                  x:= x*cambio->AV_DXB
               else
                  x:= x/cambio->AV_DXB
               endif
            endif
         endif
      case m=="DXL"
         if divi
            if cotVDXL<>0
               if t=="+"
                  x:= x*(2-cotVDXL)
               else
                  x:= x/(2-cotVDXL)
               endif
            else
               if t=="+"
                  x:= x*(2-cambio->AV_DXL)
               else
                  x:= x/(2-cambio->AV_DXL)
               endif
            endif
         else
            if cotVDXL<>0
               if t=="+"
                  x:= x*cotVDXL
               else
                  x:= x/cotVDXL
               endif
            else
               if t=="+"
                  x:= x*cambio->AV_DXL
               else
                  x:= x/cambio->AV_DXL
               endif
            endif
         endif
      case m=="BXP"
         if cotVBXP <> 0
            if t=="+"
               x:= x*cotVBXP
            else
               x:= x/cotVBXP
            endif
         else
            if t=="+"
               x:= x*cambio->AV_BXP
            else
               x:= x/cambio->AV_BXP
            endif
         endif
      case m=="LXP"
         if cotVLXP <> 0
            if t=="+"
               x:= x*cotVLXP
            else
               x:= x/cotVLXP
            endif
         else
            if t=="+"
               x:= x*cambio->AV_LXP
            else
               x:= x/cambio->AV_LXP
            endif
         endif
      endcase
   else
      do case
      case m=="DXP"
         if cotCDXP <> 0
            if t=="+"
               x:= x*cotCDXP
            else
               x:= x/cotCDXP
            endif
         else
            if t=="+"
               x:= x*cambio->AC_DXP
            else
               x:= x/cambio->AC_DXP
            endif
         endif
      case m=="DXB"
         if cotCDXB<>0
            if t=="+"
               x:= x*cotCDXB
            else
               x:= x/cotCDXB
            endif
         else
            if t=="+"
               x:= x*cambio->AC_DXB
            else
               x:= x/cambio->AC_DXB
            endif
         endif
      case m=="DXL"
         if cotCDXL<>0
            if t=="+"
               x:= x*cotCDXL
            else
               x:= x/cotCDXL
            endif
         else
            if t=="+"
               x:= x*cambio->AC_DXL
            else
               x:= x/cambio->AC_DXL
            endif
         endif
      case m=="BXP"
         if cotCBXP <> 0
            if t=="+"
               x:= x*cotCBXP
            else
               x:= x/cotCBXP
            endif
         else
            if t=="+"
               x:= x*cambio->AC_BXP
            else
               x:= x/cambio->AC_BXP
            endif
         endif
      case m=="LXP"
         if cotCLXP <> 0
            if t=="+"
               x:= x*cotCLXP
            else
               x:= x/cotCLXP
            endif
         else
            if t=="+"
               x:= x*cambio->AC_LXP
            else
               x:= x/cambio->AC_LXP
            endif
         endif
      endcase
   endif
endif
if t=="+"
   difmon+= x-valini
else
   difmon-= valini-x
endif
Return x
