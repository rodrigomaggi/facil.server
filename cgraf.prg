#include "print.ch"
#include "inkey.ch"

Procedure main()
NOPROPIO  := "NF"
_sourcedbf:= '/datos'
if !empty(getenv('SDBF'))
    _sourcedbf:= alltrim(getenv('SDBF'))
endif

carred(.f.)

CLS
@ 5,5 prompt "1-CANTIDAD DE CREDITOS"
@ 6,5 prompt "2-COBRANZA TOTAL"
@ 7,5 prompt "3-COBRANZA DETALLADA"
@ 8,5 prompt "4-CAPITAL OTORGADO"
@ 9,5 prompt "5-CUPONES"
@10,5 prompt "6-TOTAL PRESTADO + CUPONES"
@11,5 prompt "7-CANTIDAD DE CUPONES"
@12,5 prompt "8-CREDITOS EN MORA"
@13,5 prompt "9-ROTACION DE CREDITOS"
@14,5 prompt "10-RENOVACIONES"
@15,5 prompt "11-COMO NOS CONOCIO"
@16,5 prompt "12-LEGALES"
@17,5 prompt "13-SALDOS DE ABOGADO"
@18,5 prompt "14-ESTADISTICAS VARIAS DE ABOGADO"
@19,5 prompt "15-CANT. DE CREDITOS EN LEGALES"
@20,5 prompt "16-ABOGADO HISTORIAL"
menu to xop
do case
case xop==1
   grCantCred()
case xop==2
   grCobTot()
case xop==3
   grCobTotDeta()
case xop==4
   grCapOtor()
case xop==5
   grCupones()
case xop==6
   grCupCred()
case xop==7
   grCantCup()
case xop==8
   grCanMoraCred()
   //cuadro_anual()
case xop==9
   grRotCred()
case xop==10
   grRenov()
case xop==11
   grComo()
case xop==12
   gr2Abogados()
case xop==13
   grSaldAbog()
case xop==14
   grAbogEV()
case xop==15
   grOpLeg()
case xop==16
   gr3Abogados()
endcase
return

Procedure gr2Abogados()
cls
xFec2:= date()
xFec1:= date()
xCancela:= "T"
xIncob:= "T"
While .t.
   @ 5,5 Say "Fecha Pase Desde:" Get xFec1
   @ 6,5 Say "           Hasta:" Get xFec2
   @ 7,5 Say "Incluye Cancelados:" Get xCancela Picture "!" valid xCancela$"SNT"
   @ 8,5 Say "Incluye Incobrables:" Get xIncob Picture "!" valid xIncob$"SNT"
   Read
   if lastkey()==27
      exit
   endif    // 1 2 3 4 5 6 7 8 9 0 1 2 3 4 5 6 7 8 9 0 1 2 3 4 5 6 7 8 9 0 1
   c_deudas:= {0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0}
   c_pagos := {0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0}
   c_gastos:= {0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0}
   s_deudas:= {0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0}
   s_pagos := {0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0}
   s_gastos:= {0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0}
   t_deudas:= aFill(Array(200),0)
   t_pagos := aFill(Array(200),0)
   t_gastos:= aFill(Array(200),0)
   t_cred:= aFill(Array(200),0)
   t_canc:= aFill(Array(200),0)
   t_inco:= aFill(Array(200),0)
   t_sinp:= aFill(Array(200),0)
   t_conp:= aFill(Array(200),0)
   cam_abo->(dbsetorder(2)) //CODOP+STR(NROCRED)+DTOS(FECHA)
   select caj_cred
   dbGoTop()
   While !Eof()
      if Propio$"S " .and. !empty(Fec2) .and. Fec2<=xFec2

         amov:= {}   //donde 1) es el abogado
                     //      2) es el origen
                     //      3) es el destino
                     //      4) es la fecha de movimiento
                     //      5) es el pase a incob
                     //      6) es la cancelacion
                     //      7) es la deuda inicial
                     //      8) pagos
                     //      9) gastos
         xini:= 0
         if cam_abo->(dbSeek(caj_cred->(codop+str(nrocred)),.f.))
            while cam_abo->(!eof() .and. codop+str(nrocred)==caj_cred->(codop+str(nrocred)))
               if empty(caj_cred->cancela) .or. cam_abo->fecha <= caj_cred->cancela
                  xabogant:= cam_abo->abogant
                  xabognue:= cam_abo->abognue
                  if "^"+str(xabogant,2)+"^"$"^ 0^ 4^ 5^ 6^30^"
                     xabogant:= 4
                  endif
                  if "^"+str(xabognue,2)+"^"$"^ 0^ 4^ 5^ 6^30^"
                     xabognue:= 4
                  endif
                  if xabogant<>xabognue
                     //hubo un movimiento en el periodo solicitado
                     if len(aMov)>0
                  	   if aMov[len(aMov),1]==xabogant
                    		   //marco el destino
                  		   aMov[len(aMov),3]:= xabognue
                  		endif
                  	endif
                     if xabognue<>4
               	        //es un credito que le doy a un abogado
              		aAdd(aMov,{xabognue,xabogant,0,cam_abo->fecha,ctod(''),ctod(''),0,0,0})
                     endif
                  endif
               endif
               cam_abo->(dbskip())
            enddo
            xpv:= .t.
            xini:= 0
            for i:= 1 to len(aMov)
               if xpv
              	   if aMov[i,4]+60>=caj_cred->fec2
               	      aMov[i,4]:= caj_cred->fec2
            	      xpv:= .f.
            	      xini:= i
                   endif
              else
                   if aMov[i,4]<=caj_cred->fec2+60
            	      aMov[i,4]:= caj_cred->fec2
            	      xini:= i
            	   endif
             endif
           endfor
           if !empty(caj_cred->fec3)
               for i:= len(aMov) to 1 step -1
            	   if aMov[i,4]<=caj_cred->fec3
                      aMov[i,5]:= caj_cred->fec3
            	      exit
                   endif
               endfor
           endif
           if !empty(caj_cred->cancela)
               for i:= len(aMov) to 1 step -1
            	   if aMov[i,4]<=caj_cred->cancela
          	      aMov[i,6]:= caj_cred->cancela
            	      exit
                   endif
               endfor
           endif
         endif
         xsubind:= 0
         xok:= .f.
         if xini>0
            for i:= xini to len(aMov)
         	   if aMov[i,4]>=xFec1 .and. aMov[i,4]<=xFec2
         	      xok:= .t.
            	      xsubind:= i
         	   endif
            endfor
         endif
         if xok
            //
            i:= xsubind
            xabog:= aMov[i,1]
            xorig:= aMov[i,2]
         endif
         if xok
            do case
            case xCancela=="S"
               xok:= !empty(caj_cred->cancela)
            case xCancela=="N"
               xok:= empty(caj_cred->cancela)
            endcase
         endif
         if xok
            do case
            case xIncob=="S"
               xok:= !empty(caj_cred->fec3)
            case xIncob=="N"
               xok:= empty(caj_cred->fec3)
            endcase
         endif
         if xok
            if !empty(caj_cred->cancela)
               xcancelado:= .t.
            else
               xcancelado:= .f.
            endif
         endif

         if xok
            //tomar deuda inicial
            mae_oper->(cmpReturn(Caj_cred->Codop,,1,.f.))
            mae_cred->(cmpReturn(Caj_cred->(Codop+Str(nrocred)),,3,.f.))
            xPrimCuota:= 0
            mDeuda:= 0
            xDeuda:= DeudaIni(@xPrimCuota)
            //ver total cobrado desde xFecAbog hasta xFec2
            mPagos:= 0
            xPagos:= 0
            cta_cte->(dbSetOrder(1))
            cta_Cte->(dbSeek(mae_cred->(codop+str(nroCred)),.f.))
            while cta_cte->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)))
               if cta_cte->codint==2 .and. cta_cte->fecAlt >= aMov[xini,4]
                  //if xcambio .and. cta_cte->fecAlt < xfeccam
                    // xdeuda-= cta_cte->(haber-debe)
                  //else
                     xPagos+= cta_cte->(haber-debe)
                  //endif
               endif
               cta_cte->(dbSkip())
            enddo
            //y ver total de gastos
            mGastos:= 0
            xGastos:= 0
            Gastoscr->(dbSetOrder(2))
            Gastoscr->(dbSeek(mae_cred->(codop+str(nroCred)),.f.))
            While Gastoscr->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)))
               if Gastoscr->fecha >= aMov[xini,4]
                  //if xcambio .and. Gastoscr->fecha < xfeccam
                    // xdeuda+= gastoscr->monto
                  //else
                     xGastos+= gastoscr->monto
                  //endif
               endif
               Gastoscr->(dbSkip())
            EndDo
            t_cred[xabog]++
            t_deudas[xabog]+= xDeuda
            t_pagos[xabog] += xPagos
            t_gastos[xabog]+= xGastos
            if xcancelado
	       t_canc[xabog]++
               c_deudas[xabog]+= xDeuda
               c_pagos[xabog] += xPagos
               c_gastos[xabog]+= xGastos
            else
               if !empty(caj_cred->fec3)
	          t_inco[xabog]++
	       else
	          if xpagos<0
		     t_sinp[xabog]++
		  else
		     t_conp[xabog]++
		  endif
	       endif	    
               s_deudas[xabog]+= xDeuda
               s_pagos[xabog] += xPagos
               s_gastos[xabog]+= xGastos
            endif
         endif
      endif
      dbSkip()
      work()
   endDo
   
   //filtrar abogados.
   aAbo:= {}
   aRec:= {}
   For i:= 1 to 100
      if abogado->(cmpReturn(i,,1,.f.))
         if abogado->grafica .and. (t_deudas[i]<>0 .or. t_pagos[i]<>0 .or. t_gastos[i]<>0)
            aAdd(aAbo,abogado->nombre)
            aAdd(aRec,i)
	 endif
      endif
   endfor
   For i:= 101 to 200
      if abogado->(cmpReturn(i-100,,1,.f.))
         if abogado->grafica .and. (t_deudas[i]<>0 .or. t_pagos[i]<>0 .or. t_gastos[i]<>0)
            aAdd(aAbo,"TR-"+abogado->nombre)
            aAdd(aRec,i)
         endif
      endif
   endfor
   
   aSel:= {}
   fin:= .f.
   while !fin
      if len(aAbo)==0
         fin:= .t.
      endif
      aSel:= nPickLst(aAbo,9,6)
      if len(aSel)>0
         fin:= .t.
      endif
   enddo
   
   aStru:= {}
   aAdd(aStru,{"ABOGADO"  ,"C",10,0})
   aAdd(aStru,{"DEUDA"    ,"N",12,2})
   aAdd(aStru,{"GASTOS"   ,"N",12,2})
   aAdd(aStru,{"PAGOS"    ,"N",12,2})
   aAdd(aStru,{"C_CRED"    ,"N",12,0})
   aAdd(aStru,{"C_CANC"    ,"N",12,0})
   aAdd(aStru,{"C_INCO"    ,"N",12,0})
   aAdd(aStru,{"C_SINP"    ,"N",12,0})
   aAdd(aStru,{"C_CONP"    ,"N",12,0})
   aAdd(aStru,{"FECHA1"   ,"C",10,0})
   aAdd(aStru,{"FECHA2"   ,"C",10,0})
   aAdd(aStru,{"FECDIA"   ,"C",10,0})

   ferase("grdata.dbf")
   dbCreate("grdata.dbf",aStru)
   nuse("grdata",,.f.,.t.)
   
   
   for j:= 1 to len(aSel)
      i:= aRec[aSel[j]]
      if i>100
         ii:= i-100
	 xnom:= "TR-"+abogado->nombre
      else
         ii:= i
	 xnom:= abogado->nombre
      endif
      if abogado->(cmpReturn(ii,,1,.f.))
         if i>100
   	    xnom:= "TR-"+abogado->nombre
         else
    	    xnom:= abogado->nombre
         endif
         if abogado->grafica .and. (t_deudas[i]<>0 .or. t_pagos[i]<>0 .or. t_gastos[i]<>0)
            grdata->(ndbappend())
            grdata->abogado:= xnom
            grdata->deuda  := t_deudas[i]
            grdata->gastos := t_gastos[i]
            grdata->pagos  := t_pagos[i]
            grdata->C_CRED := t_cred[i]
            grdata->C_CANC := t_canc[i]
            grdata->C_INCO := t_inco[i]
            grdata->C_SINP := t_sinp[i]
            grdata->C_CONP := t_conp[i]
         endif
      endif
   endfor
   grdata->(dbgoto(1))
   grdata->Fecha1:= dtoc(xfec1)
   grdata->Fecha2:= dtoc(xfec2)
   grdata->FecDia:= dtoc(date())
   Error("Traspaso realizado","ir al archivo grdata.xls","en el excel")
enddo
close data
return

Procedure gr3Abogados()
cls
xFec2:= date()
xFec1:= date()
xCancela:= "T"
xIncob:= "T"
_Abo:= 0
xModo:= "S"
xDT:= "D"
While .t.
   @ 5,5 Say "Fecha Pase Desde:" Get xFec1
   @ 6,5 Say "           Hasta:" Get xFec2
   @ 7,5 Say "Incluye Cancelados:" Get xCancela Picture "!" valid xCancela$"SNT"
   @ 8,5 Say "Incluye Incobrables:" Get xIncob Picture "!" valid xIncob$"SNT"
   @ 9,5 Say "Abogado:" Get _Abo Picture "99"
   @10,5 Say "Periodo: (A/S/C/T/B/M)" Get xModo Picture "!" valid xmodo$"ASCTBM"
   @11,5 Say "Directos/Traspasados" Get xDT Picture "!" valid xDT$"DT"
   Read
   if lastkey()==27
      exit
   endif    // 1 2 3 4 5 6 7 8 9 0 1 2 3 4 5 6 7 8 9 0 1 2 3 4 5 6 7 8 9 0 1
   aCred:= {}
   cam_abo->(dbsetorder(2)) //CODOP+STR(NROCRED)+DTOS(FECHA)
   select caj_cred
   dbGoTop()
   While !Eof()
      if Propio$"S " .and. !empty(Fec2) .and. Fec2<=xFec2

         amov:= {}   //donde 1) es el abogado
                     //      2) es el origen
                     //      3) es el destino
                     //      4) es la fecha de movimiento
                     //      5) es el pase a incob
                     //      6) es la cancelacion
                     //      7) es la deuda inicial
                     //      8) pagos
                     //      9) gastos
         xini:= 0
         if cam_abo->(dbSeek(caj_cred->(codop+str(nrocred)),.f.))
            while cam_abo->(!eof() .and. codop+str(nrocred)==caj_cred->(codop+str(nrocred)))
               if empty(caj_cred->cancela) .or. cam_abo->fecha <= caj_cred->cancela
                  xabogant:= cam_abo->abogant
                  xabognue:= cam_abo->abognue
                  if "^"+str(xabogant,2)+"^"$"^ 0^ 4^ 5^ 6^30^"
                     xabogant:= 4
                  endif
                  if "^"+str(xabognue,2)+"^"$"^ 0^ 4^ 5^ 6^30^"
                     xabognue:= 4
                  endif
                  if xabogant<>xabognue
                     //hubo un movimiento en el periodo solicitado
                     if len(aMov)>0
                  	   if aMov[len(aMov),1]==xabogant
                    		   //marco el destino
                  		   aMov[len(aMov),3]:= xabognue
                  		endif
                  	endif
                     if xabognue<>4
               	        //es un credito que le doy a un abogado
              		aAdd(aMov,{xabognue,xabogant,0,cam_abo->fecha,ctod(''),ctod(''),0,0,0})
                     endif
                  endif
               endif
               cam_abo->(dbskip())
            enddo
            xpv:= .t.
            xini:= 0
            for i:= 1 to len(aMov)
               if xpv
              	   if aMov[i,4]+60>=caj_cred->fec2
               	      aMov[i,4]:= caj_cred->fec2
            	      xpv:= .f.
            	      xini:= i
                   endif
              else
                   if aMov[i,4]<=caj_cred->fec2+60
            	      aMov[i,4]:= caj_cred->fec2
            	      xini:= i
            	   endif
             endif
           endfor
           if !empty(caj_cred->fec3)
               for i:= len(aMov) to 1 step -1
            	   if aMov[i,4]<=caj_cred->fec3
                      aMov[i,5]:= caj_cred->fec3
            	      exit
                   endif
               endfor
           endif
           if !empty(caj_cred->cancela)
               for i:= len(aMov) to 1 step -1
            	   if aMov[i,4]<=caj_cred->cancela
          	      aMov[i,6]:= caj_cred->cancela
            	      exit
                   endif
               endfor
           endif
         endif
         xsubind:= 0
         xok:= .f.
         if xini>0
            for i:= xini to len(aMov)
         	   if aMov[i,4]>=xFec1 .and. aMov[i,4]<=xFec2
         	      xok:= .t.
            	      xsubind:= i
         	   endif
            endfor
         endif
         if xok
            //
            i:= xsubind
            xabog:= aMov[i,1]
            xorig:= aMov[i,2]
	    if xdt=="D"
	       xok:= xabog==_abo .and. xorig==4
	    else
   	       xok:= xabog==_abo .and. xorig<>4
	    endif
         endif
         if xok
            do case
            case xCancela=="S"
               xok:= !empty(caj_cred->cancela)
            case xCancela=="N"
               xok:= empty(caj_cred->cancela)
            endcase
         endif
         if xok
            do case
            case xIncob=="S"
               xok:= !empty(caj_cred->fec3)
            case xIncob=="N"
               xok:= empty(caj_cred->fec3)
            endcase
         endif
         if xok
            if !empty(caj_cred->cancela)
               xcancelado:= .t.
            else
               xcancelado:= .f.
            endif
         endif

         if xok
            //tomar deuda inicial
            mae_oper->(cmpReturn(Caj_cred->Codop,,1,.f.))
            mae_cred->(cmpReturn(Caj_cred->(Codop+Str(nrocred)),,3,.f.))
            xPrimCuota:= 0
            mDeuda:= 0
            xDeuda:= DeudaIni(@xPrimCuota)
            //ver total cobrado desde xFecAbog hasta xFec2
            mPagos:= 0
            xPagos:= 0
            cta_cte->(dbSetOrder(1))
            cta_Cte->(dbSeek(mae_cred->(codop+str(nroCred)),.f.))
            while cta_cte->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)))
               if cta_cte->codint==2 .and. cta_cte->fecAlt >= aMov[xini,4]
                  //if xcambio .and. cta_cte->fecAlt < xfeccam
                    // xdeuda-= cta_cte->(haber-debe)
                  //else
                     xPagos+= cta_cte->(haber-debe)
                  //endif
               endif
               cta_cte->(dbSkip())
            enddo
            //y ver total de gastos
            mGastos:= 0
            xGastos:= 0
            Gastoscr->(dbSetOrder(2))
            Gastoscr->(dbSeek(mae_cred->(codop+str(nroCred)),.f.))
            While Gastoscr->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)))
               if Gastoscr->fecha >= aMov[xini,4] .and. gastoscr->codigo<>10
                  //if xcambio .and. Gastoscr->fecha < xfeccam
                    // xdeuda+= gastoscr->monto
                  //else
                     xGastos+= gastoscr->monto
                  //endif
               endif
               Gastoscr->(dbSkip())
            EndDo
	    do case
	    case xmodo=="A"
   	       _per:= str(year(fstday(aMov[xini,4])),4)
	    case xmodo=="S"
	       if month(aMov[xini,4])<=6
      	          _per:= str(year(fstday(aMov[xini,4])),4)+" S1"
	       else
      	          _per:= str(year(fstday(aMov[xini,4])),4)+" S2"
	       endif	  
	    case xmodo=="C"
	       do case
	       case month(aMov[xini,4])<=4
      	          _per:= str(year(fstday(aMov[xini,4])),4)+" C1"
	       case month(aMov[xini,4])>4 .and. month(aMov[xini,4])<=8
      	          _per:= str(year(fstday(aMov[xini,4])),4)+" C2"
	       case month(aMov[xini,4])>8 .and. month(aMov[xini,4])<=12
      	          _per:= str(year(fstday(aMov[xini,4])),4)+" C3"
	       endcase
	    case xmodo=="T"
	       do case
	       case month(aMov[xini,4])<=3
      	          _per:= str(year(fstday(aMov[xini,4])),4)+" T1"
	       case month(aMov[xini,4])>3 .and. month(aMov[xini,4])<=6
      	          _per:= str(year(fstday(aMov[xini,4])),4)+" T2"
	       case month(aMov[xini,4])>6 .and. month(aMov[xini,4])<=9
      	          _per:= str(year(fstday(aMov[xini,4])),4)+" T3"
	       case month(aMov[xini,4])>9 .and. month(aMov[xini,4])<=12
      	          _per:= str(year(fstday(aMov[xini,4])),4)+" T4"
	       endcase
	    case xmodo=="B"
	       do case
	       case month(aMov[xini,4])<=2
      	          _per:= str(year(fstday(aMov[xini,4])),4)+" B1"
	       case month(aMov[xini,4])>2 .and. month(aMov[xini,4])<=4
      	          _per:= str(year(fstday(aMov[xini,4])),4)+" B2"
	       case month(aMov[xini,4])>4 .and. month(aMov[xini,4])<=6
      	          _per:= str(year(fstday(aMov[xini,4])),4)+" B3"
	       case month(aMov[xini,4])>6 .and. month(aMov[xini,4])<=8
      	          _per:= str(year(fstday(aMov[xini,4])),4)+" B4"
	       case month(aMov[xini,4])>8 .and. month(aMov[xini,4])<=10
      	          _per:= str(year(fstday(aMov[xini,4])),4)+" B5"
	       case month(aMov[xini,4])>10 .and. month(aMov[xini,4])<=12
      	          _per:= str(year(fstday(aMov[xini,4])),4)+" B6"
	       endcase
	    case xmodo=="M"
   	       _per:= str(year(fstday(aMov[xini,4])),4)+"/"+str(month(fstday(aMov[xini,4])),2)
	    endcase   
	    _pos:= aScan(aCred,{|x| x[1]==_per})
	    if _pos==0
	       aAdd(aCred,{_per,0,0,0,0,0,0,0,0,0,0,0,0,0,0})
	       _pos:= len(aCred)
	    endif
            aCred[_pos,2]++
            aCred[_pos,3]+= xDeuda
            aCred[_pos,4]+= xPagos
            aCred[_pos,5]+= xGastos
            if xcancelado
	       aCred[_pos,6]++
               aCred[_pos,7]+= xDeuda
               aCred[_pos,8]+= xPagos
               aCred[_pos,9]+= xGastos
            else
               if !empty(caj_cred->fec3)
	          aCred[_pos,10]++
	       else
	          if xpagos<0
		     aCred[_pos,11]++
		  else
		     aCred[_pos,12]++
		  endif
	       endif	    
               aCred[_pos,13]+= xDeuda
               aCred[_pos,14]+= xPagos
               aCred[_pos,15]+= xGastos
            endif
         endif
      endif
      dbSkip()
      work()
   endDo
   
   aCred:= aSort(aCred,,,{|x,y| x[1]<y[1]})
   
   aStru:= {}
   aAdd(aStru,{"PERIODO"  ,"C",10,0})
   aAdd(aStru,{"DEUDA"    ,"N",12,2})
   aAdd(aStru,{"GASTOS"   ,"N",12,2})
   aAdd(aStru,{"PAGOS"    ,"N",12,2})
   aAdd(aStru,{"CRED"    ,"N",12,0})
   aAdd(aStru,{"CANC"    ,"N",12,0})
   aAdd(aStru,{"INCO"    ,"N",12,0})
   aAdd(aStru,{"SIN_PAG"    ,"N",12,0})
   aAdd(aStru,{"CON_PAG"    ,"N",12,0})
   aAdd(aStru,{"ABOGADO"  ,"C",10,0})
   aAdd(aStru,{"FECHA1"   ,"C",10,0})
   aAdd(aStru,{"FECHA2"   ,"C",10,0})
   aAdd(aStru,{"FECDIA"   ,"C",10,0})

   ferase("grdata.dbf")
   dbCreate("grdata.dbf",aStru)
   nuse("grdata",,.f.,.t.)

   abogado->(cmpReturn(_abo,,1,.f.))
   
   for j:= 1 to len(aCred)
       grdata->(ndbappend())
       grdata->periodo:= aCred[j,1]
       grdata->deuda  := aCred[j,3]
       grdata->gastos := aCred[j,5]
       grdata->pagos  := aCred[j,4]
       grdata->CRED   := aCred[j,2]
       grdata->CANC   := aCred[j,6]
       grdata->INCO   := aCred[j,10]
       grdata->SIN_PAG:= aCred[j,11]
       grdata->CON_PAG:= aCred[j,12]
   endfor
   grdata->(dbgoto(1))
   grdata->abogado:= abogado->nombre
   grdata->Fecha1:= dtoc(xfec1)
   grdata->Fecha2:= dtoc(xfec2)
   grdata->FecDia:= dtoc(date())
   Error("Traspaso realizado","ir al archivo grdata.xls","en el excel")
enddo
close data
return




Procedure grOpLeg()
Local aDni:= {}
Local xpos
local xrec
local aCanti:= {}
local aStru

aStru:= {}
aAdd(aStru,{"DNI"     ,"N",8,0})
aAdd(aStru,{"CANT"    ,"N",3,0})
aAdd(aStru,{"CANT_ACT","N",3,0})
aAdd(aStru,{"CANT_EXJ","N",3,0})
aAdd(aStru,{"CANT_LEG","N",3,0})

ferase("est2.dbf")
dbCreate("est2.dbf",aStru)
nuse("est2",,.f.,.t.)
index on dni to est2
mae_cred->(dbSetOrder(4))
mae_cred->(dbSeek("20010101",.t.))
While !mae_cred->(Eof() .and. fecalta<=ctod("31/07/2001"))
   if mae_cred->propio$" "
      xrec:= mae_cred->(recno())
      xsoli:= mae_cred->codsolic
      xgara:= mae_cred->codgara
      if !est2->(dbSeek(xsoli,.f.))
         est2->(ndbappend())
         est2->dni:= xsoli
         mae_cred->(dbSetOrder(1))
         mae_Cred->(dbSeek(est2->dni,.f.))
         while mae_cred->(!eof() .and. codsolic==est2->dni)
            if caj_cred->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
               if str(caj_cred->abogado,1)$"0456"
                  est2->cant_exj ++
               else
                  est2->cant_leg++
               endif
            else
               est2->cant_act++
            endif
            est2->cant++
            mae_cred->(dbSkip())
         enddo
         mae_cred->(dbSetOrder(2))
         mae_Cred->(dbSeek(est2->dni,.f.))
         while mae_cred->(!eof() .and. codgara==est2->dni)
            if caj_cred->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
               if str(caj_cred->abogado,1)$"0456"
                  est2->cant_exj ++
               else
                  est2->cant_leg++
               endif
            else
               est2->cant_act++
            endif
            est2->cant++
            mae_cred->(dbSkip())
         enddo
      endif
      if xgara>0 .and. xgara<>xsoli
         if !est2->(dbSeek(xgara,.f.))
            est2->(ndbappend())
            est2->dni:= xgara
            mae_cred->(dbSetOrder(1))
            mae_Cred->(dbSeek(est2->dni,.f.))
            while mae_cred->(!eof() .and. codsolic==est2->dni)
               if caj_cred->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
                  if str(caj_cred->abogado,1)$"0456"
                     est2->cant_exj ++
                  else
                     est2->cant_leg++
                  endif
               else
                  est2->cant_act++
               endif
               est2->cant++
               mae_cred->(dbSkip())
            enddo
            mae_cred->(dbSetOrder(2))
            mae_Cred->(dbSeek(est2->dni,.f.))
            while mae_cred->(!eof() .and. codgara==est2->dni)
               if caj_cred->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
                  if str(caj_cred->abogado,1)$"0456"
                     est2->cant_exj ++
                  else
                     est2->cant_leg++
                  endif
               else
                  est2->cant_act++
               endif
               est2->cant++
               mae_cred->(dbSkip())
            enddo
         endif
      endif
      mae_cred->(dbSetOrder(4))
      mae_cred->(dbgoto(xrec))
   endif
   mae_cred->(dbSkip())
Enddo
/*
aCanti:= {}
auxi->(dbGoTop())
While auxi->(!Eof())
    xpos:= aScan(aCanti,{|x| x[1]==auxi->cant})
    if xpos==0
      aAdd(aCanti,{auxi->cant,0,0,0,0})
      xpos:= len(aCanti)
   endif
   aCanti[xpos,2]++
   if auxi->cant_leg>0
      aCanti[xpos,3]++
   else
      aCanti[xpos,4]++
   endif
   auxi->(dbSkip())
enddo

startprn(,1)
for i:= 1 to len(aCanti)
   ? aCanti[i,1],aCanti[i,2],aCanti[i,3],aCanti[i,4]
endfor
eject
endprn()
*/
Return

Procedure grAbogEV()
xFec2:= date()
xFec1:= date()
While .t.
   @ 5,5 Say "Fecha Pase Desde:" Get xFec1
   @ 6,5 Say "           Hasta:" Get xFec2
   Read
   if lastkey()==27
      exit
   endif
   aDatos:= {}
   select caj_cred
   dbGoTop()
   While !Eof()
      if Propio$"S " .and. !str(abogado,1)$"045"
         //ver cuando paso a abogado
         if !empty(Fec2)
            xFecAbog:= Fec2
         else
            xFecAbog:= FecAbog
         endif
         if xFecAbog >= xFec1 .and. xFecAbog <= xFec2
            xpos:= aScan(aDatos,{|x| x[1]==abogado})
            if xpos==0
               aAdd(aDatos,{abogado,0,0,0,0,0,0,0,0})
                //                  2 3 4 5 6 7 8 9
                //         dias pp  < | | | | | | |
                //         dias canc  < | | | | | |
                //         cant. cred   < | | | | |
                //         cant. canc.    < | | | |
                //         cant. sin pagos  < | | |
                //         dias pedido gastos < | |
                //         cant. sin gastos     < |
		//         cantidad en incobrable <
                //
               xpos:= len(aDatos)
            endif
            aDatos[xpos,4]++
            if !empty(caj_cred->cancela)
               xcancelado:= .t.
               aDatos[xpos,5]++
               aDatos[xpos,3]+= (caj_cred->cancela-xFecAbog)
            else
               xcancelado:= .f.
	       if !empty(caj_cred->fec3) .and. caj_cred->fec3>=caj_cred->fec2
                  aDatos[xpos,9]++	       
	       endif
            endif

            //tomar deuda inicial
            mae_oper->(cmpReturn(Caj_cred->Codop,,1,.f.))
            mae_cred->(cmpReturn(Caj_cred->(Codop+Str(nrocred)),,3,.f.))
            xPrimCuota:= 0
            mDeuda:= 0
            xDeuda:= DeudaIni(@xPrimCuota,xFecAbog)
            //ver total cobrado desde xFecAbog hasta xFec2
            xdpp:= 0
            xPagos:= 0
            cta_cte->(dbSetOrder(1))
            cta_Cte->(dbSeek(mae_cred->(codop+str(nroCred)),.f.))
            while cta_cte->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)))
               if cta_cte->codint==2 .and. cta_cte->fecAlt >= xFecAbog
                  if xdpp==0
                     xdpp:= cta_cte->fecAlt - xFecAbog
                  endif
                  xPagos+= cta_cte->(haber-debe)
               endif
               cta_cte->(dbSkip())
            enddo
            if xpagos <= 0
               aDatos[xpos,6]++
            else
               aDatos[xpos,2]+= xdpp
            endif
            //y ver total de gastos
            xdpg:= 0
            xGastos:= 0
            Gastoscr->(dbSetOrder(2))
            Gastoscr->(dbSeek(mae_cred->(codop+str(nroCred)),.f.))
            While Gastoscr->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)))
               if Gastoscr->fecha>=xFecAbog
                  if xdpg==0
                     xdpg:= Gastoscr->fecha - xFecAbog
                  endif
                  xGastos+= gastoscr->monto
               endif
               Gastoscr->(dbSkip())
            EndDo
            if xGastos <= 0
               aDatos[xpos,8]++
            else
               aDatos[xpos,7]+= xdpg
            endif
         endif
      endif
      dbSkip()
      work()
   endDo

   aStru:= {}
   aAdd(aStru,{"ABOGADO"  ,"C",10,0})
   aAdd(aStru,{"CANT_CRED","N",10,0})
   aAdd(aStru,{"CANT_SPAG","N",10,0})
   aAdd(aStru,{"CANT_CPAG","N",10,0})
   aAdd(aStru,{"CANT_INCO","N",10,0})
   aAdd(aStru,{"DIAS_PPAG","N",10,0})
   aAdd(aStru,{"CANT_SCAN","N",10,0})
   aAdd(aStru,{"CANT_CCAN","N",10,0})
   aAdd(aStru,{"DIAS_CAN" ,"N",10,0})
   aAdd(aStru,{"CANT_SGAS","N",10,0})
   aAdd(aStru,{"CANT_CGAS","N",10,0})
   aAdd(aStru,{"DIAS_PGAS","N",10,0})

   ferase("grdata.dbf")
   dbCreate("grdata.dbf",aStru)
   nuse("grdata",,.f.,.t.)
   For i:= 1 to len(aDatos)
       abogado->(cmpReturn(aDatos[i,1],,1,.f.))
       grdata->(ndbappend())
       grdata->abogado:= abogado->nombre
       grdata->CANT_CRED:= aDatos[i,4]
       grdata->CANT_SPAG:= aDatos[i,6]
       grdata->CANT_CPAG:= aDatos[i,4] - aDatos[i,6]
       grdata->CANT_INCO:= aDatos[i,9]
       grdata->DIAS_PPAG:= aDatos[i,2] / (aDatos[i,4] - aDatos[i,6])
       grdata->CANT_SCAN:= aDatos[i,4] - aDatos[i,5]
       grdata->CANT_CCAN:= aDatos[i,5]
       grdata->DIAS_CAN := aDatos[i,3] / aDatos[i,5]
       grdata->CANT_SGAS:= aDatos[i,8]
       grdata->CANT_CGAS:= aDatos[i,4] - aDatos[i,8]
       grdata->DIAS_PGAS:= aDatos[i,7] / (aDatos[i,4] - aDatos[i,8])
   endfor
enddo
Return

Procedure grAbogados()
cls
xFec2:= date()
xFec1:= date()
While .t.
   @ 5,5 Say "Fecha Pase Desde:" Get xFec1
   @ 6,5 Say "           Hasta:" Get xFec2
   Read
   if lastkey()==27
      exit
   endif    // 1 2 3 4 5 6 7 8 9 0 1 2 3 4 5 6 7 8 9 0 1 2 3 4 5 6 7 8 9 0 1
   c_deudas:= {0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0}
   c_pagos := {0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0}
   c_gastos:= {0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0}
   s_deudas:= {0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0}
   s_pagos := {0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0}
   s_gastos:= {0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0}
   t_deudas:= {0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0}
   t_pagos := {0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0}
   t_gastos:= {0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0}
   select caj_cred
   dbGoTop()
   While !Eof()
      if Propio$"S " .and. !str(abogado,1)$"045"
         //ver cuando paso a abogado
         if !empty(Fec2)
            xFecAbog:= Fec2
         else
            xFecAbog:= FecAbog
         endif
         if xFecAbog >= xFec1 .and. xFecAbog <= xFec2
            if !empty(caj_cred->cancela)
               xcancelado:= .t.
            else
               xcancelado:= .f.
            endif

            //tomar deuda inicial
            mae_oper->(cmpReturn(Caj_cred->Codop,,1,.f.))
            mae_cred->(cmpReturn(Caj_cred->(Codop+Str(nrocred)),,3,.f.))
            xPrimCuota:= 0
            mDeuda:= 0
            xDeuda:= DeudaIni(@xPrimCuota,xFecAbog)
            //ver total cobrado desde xFecAbog hasta xFec2
            mPagos:= 0
            xPagos:= 0
            cta_cte->(dbSetOrder(1))
            cta_Cte->(dbSeek(mae_cred->(codop+str(nroCred)),.f.))
            while cta_cte->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)))
               if cta_cte->codint==2 .and. cta_cte->fecAlt >= xFecAbog
                  xPagos+= cta_cte->(haber-debe)
               endif
               cta_cte->(dbSkip())
            enddo
            //y ver total de gastos
            mGastos:= 0
            xGastos:= 0
            Gastoscr->(dbSetOrder(2))
            Gastoscr->(dbSeek(mae_cred->(codop+str(nroCred)),.f.))
            While Gastoscr->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)))
               if Gastoscr->fecha>=xFecAbog
                  xGastos+= gastoscr->monto
               endif
               Gastoscr->(dbSkip())
            EndDo
            t_deudas[abogado]+= xDeuda
            t_pagos[abogado] += xPagos
            t_gastos[abogado]+= xGastos
            if xcancelado
               c_deudas[abogado]+= xDeuda
               c_pagos[abogado] += xPagos
               c_gastos[abogado]+= xGastos
            else
               s_deudas[abogado]+= xDeuda
               s_pagos[abogado] += xPagos
               s_gastos[abogado]+= xGastos
            endif
         endif
      endif
      dbSkip()
      work()
   endDo
   aStru:= {}
   aAdd(aStru,{"ABOGADO"  ,"C",10,0})
   aAdd(aStru,{"DEUDA"    ,"N",12,2})
   aAdd(aStru,{"GASTOS"   ,"N",12,2})
   aAdd(aStru,{"PAGOS"    ,"N",12,2})

   ferase("grdata.dbf")
   dbCreate("grdata.dbf",aStru)
   nuse("grdata",,.f.,.t.)
   For i:= 1 to 31
      abogado->(cmpReturn(i,,1,.f.))
      if abogado->grafica .and. (t_deudas[i]<>0 .or. t_pagos[i]<>0 .or. t_gastos[i]<>0)
         grdata->(ndbappend())
         grdata->abogado:= abogado->nombre
         grdata->deuda  := t_deudas[i]
         grdata->gastos := t_gastos[i]
         grdata->pagos  := t_pagos[i]
      endif
   endfor
   grdata->(ndbappend())
   while grdata->(lastrec())<9
      grdata->(ndbappend())
   enddo
   grdata->Abogado:= dtoc(xfec1)
   grdata->(ndbappend())
   grdata->Abogado:= dtoc(xfec2)
   grdata->(ndbappend())
   grdata->Abogado:= dtoc(date())
enddo
close data
return



Procedure grSaldAbog()
xFec2:= date()
xFec1:= date()
While .t.
   aDatos:= {}
   select caj_cred
   dbGoTop()
   While !Eof()
      if Propio$"S " .and. !str(abogado,1)$"045"
         //ver cuando paso a abogado
         if !empty(Fec2)
            xFecAbog:= Fec2
         else
            xFecAbog:= FecAbog
         endif


         xpos:= aScan(aDatos,{|x| x[1]==abogado .and. x[2]==fstday(xFecAbog)})
         if xpos==0
                                       //         -------> saldos
                                       //         | -----> montos de pagos
                                       //         | | ---> montos de gastos
                                       //         | | | -> montos traspasados
                                       //         3 4 5 6
            aAdd(aDatos,{abogado,fstday(xFecAbog),0,0,0,0})
            xpos:= len(aDatos)

         endif

         //tomar deuda inicial
         mae_oper->(cmpReturn(Caj_cred->Codop,,1,.f.))
         mae_cred->(cmpReturn(Caj_cred->(Codop+Str(nrocred)),,3,.f.))
         xPrimCuota:= 0
         mDeuda:= 0
         xDeuda:= DeudaIni(@xPrimCuota,xFecAbog)
         aDatos[xpos,6] += xDeuda
         //ver total cobrado desde xFecAbog hasta xFec2
         xPagos:= 0
         cta_cte->(dbSetOrder(1))
         cta_Cte->(dbSeek(mae_cred->(codop+str(nroCred)),.f.))
         while cta_cte->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)))
            if cta_cte->codint==2 .and. cta_cte->fecAlt >= xFecAbog
               xPagos+= cta_cte->(haber-debe)

               xpos:= aScan(aDatos,{|x| x[1]==abogado .and. x[2]==fstday(cta_cte->fecAlt)})
               if xpos==0
                  aAdd(aDatos,{abogado,fstday(cta_cte->fecAlt),0,0,0,0})
                  xpos:= len(aDatos)
               endif

               aDatos[xpos,4] += cta_cte->(haber-debe)
            endif
            cta_cte->(dbSkip())
         enddo
         //y ver total de gastos
         mGastos:= 0
         xGastos:= 0
         Gastoscr->(dbSetOrder(2))
         Gastoscr->(dbSeek(mae_cred->(codop+str(nroCred)),.f.))
         While Gastoscr->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)))
            if Gastoscr->fecha>=xFecAbog
               xGastos+= gastoscr->monto
               xpos:= aScan(aDatos,{|x| x[1]==abogado .and. x[2]==fstday(Gastoscr->fecha)})
               if xpos==0
                  aAdd(aDatos,{abogado,fstday(Gastoscr->fecha),0,0,0,0})
                  xpos:= len(aDatos)
               endif

               aDatos[xpos,5] += gastoscr->monto
            endif
            Gastoscr->(dbSkip())
         EndDo
      endif
      dbSkip()
      work()
   endDo


   aDatos:= aSort(aDatos,,,{|x,y| str(x[1],5)+dtos(x[2]) < str(y[1],5)+dtos(y[2]) })
   xabo:= -1
   xsaldo:= 0
   For xpos:= 1 to len(aDatos)
      if xabo <> aDatos[xpos,1]
         xabo := aDatos[xpos,1]
         xsaldo:= 0
      endif
      xsaldo+= aDatos[xpos,6]+aDatos[xpos,5]-aDatos[xpos,4]
      aDatos[xpos,3]:= xsaldo
   EndFor

   aStru:= {}
   aAdd(aStru,{"ABOGADO"  ,"C",15,0})
   aAdd(aStru,{"PERIODO"  ,"C", 7,0})
   aAdd(aStru,{"DEUDA"    ,"N",12,2})
   aAdd(aStru,{"GASTOS"   ,"N",12,2})
   aAdd(aStru,{"PAGOS"    ,"N",12,2})
   aAdd(aStru,{"SALDO"    ,"N",12,2})

   ferase("grdata.dbf")
   dbCreate("grdata.dbf",aStru)
   nuse("grdata",,.f.,.t.)

   For xpos:= 1 to len(aDatos)
      xabo := aDatos[xpos,1]
      abogado->(cmpReturn(xabo,,1,.f.))
      grdata->(ndbappend())
      grdata->abogado:= abogado->nombre
      grdata->periodo:= substr(dtoc(adatos[xpos,2]),4)
      grdata->deuda  := adatos[xpos,6]
      grdata->gastos := adatos[xpos,5]
      grdata->pagos  := adatos[xpos,4]
      grdata->saldo  := adatos[xpos,3]
   endfor
   exit
enddo
Return

Function DeudaIni(xCuotas,auxFecha)
local xCuotaImp:= 0,xSaldo:= 0
xCuotas:= 0
cta_cte->(dbSetOrder(1))
cta_Cte->(dbSeek(mae_cred->(codop+str(nroCred)),.f.))
while cta_cte->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)) .and. fecAlt<=if(auxfecha==nil,if(empty(caj_cred->fec2),myDate(),caj_cred->fec2),auxFecha))
   if cta_Cte->Cuota>xCuotas
      xCuotas:= cta_Cte->Cuota
   endif
   cta_cte->(dbSkip())
enddo
if xCuotas>0
   cta_Cte->(dbSeek(mae_cred->(codop+str(nroCred))+Str(xCuotas,2),.f.))
   xSaldo:= mae_cred->impcuota
   while cta_cte->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)) .and. fecAlt<=if(empty(caj_cred->fec2),myDate(),caj_cred->fec2))
      xSaldo+= cta_cte->(Debe-Haber)
      cta_cte->(dbSkip())
   enddo
   if Round(xSaldo,2)<=0
      xCuotas++
   endif
else
   xCuotas:= 1
endif
xCuotaImp:= mae_Cred->Cuotas-xCuotas+1
xdeudaini:= 0
if cardolar->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
   if cardolar->deudajud>0
      xDeudaini:= cardolar->deudajud
   endif
endif
if xDeudaini==0
   if xCuotaImp<=0
      xDeudaIni:= 0
      xCuotas:= 0
   else
      xDeudaIni:= (mae_Cred->ImpCuota*xCuotaImp)
   endif
endif
Return Round(xDeudaIni,2)


/*
Function DeudaIni(xCuotas,xfec)
local xCuotaImp:= 0,xSaldo:= 0
xCuotas:= 0
cta_cte->(dbSetOrder(1))
cta_Cte->(dbSeek(mae_cred->(codop+str(nroCred)),.f.))
while cta_cte->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)) .and. fecAlt<=xfec)
   if cta_Cte->Cuota>xCuotas
      xCuotas:= cta_Cte->Cuota
   endif
   cta_cte->(dbSkip())
enddo
if xCuotas>0
   cta_Cte->(dbSeek(mae_cred->(codop+str(nroCred))+Str(xCuotas,2),.f.))
   xSaldo:= mae_cred->impcuota
   while cta_cte->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)) .and. fecAlt<=xfec)
      xSaldo+= cta_cte->(Debe-Haber)
      cta_cte->(dbSkip())
   enddo
   if Round(xSaldo,2)<=0
      xCuotas++
   endif
else
   xCuotas:= 1
endif
xCuotaImp:= mae_Cred->Cuotas-xCuotas+1
if xCuotaImp<=0
   xDeudaIni:= 0
   xCuotas:= 0
else
   xDeudaIni:= (mae_Cred->ImpCuota*xCuotaImp)
endif
Return Round(xDeudaIni,2)
*/

Procedure grCupCred()
xfec1:= xfec2:= date()
while .t.
   aSeries:= {}
   aPeriodo:= {}
   sPeriodo:= {}
   xPeriodo:= 0
   xSerie:= SelSerie(@aSeries,@aPeriodo,@sPeriodo,@xPeriodo)
   if xPeriodo==0 .or. xSerie==0
      exit
   endif
   aStru:= {}
   aAdd(aStru,{"PERIODO","C",10,0})
   For i:= 1 to len(aSeries)
      aAdd(aStru,{"CUP"+aSeries[i],"N",12,2})
   EndFor
   For i:= 1 to len(aSeries)
      aAdd(aStru,{"CRE"+aSeries[i],"N",12,2})
   EndFor
   ferase("grdata.dbf")
   dbCreate("grdata.dbf",aStru)
   nuse("grdata",,.f.,.t.)
   index on periodo to grdata1
   Cierres->(dbSetOrder(1))
   Cupones->(dbSetOrder(4))
   For i:= 1 to len(aSeries)
      For j:= 1 to len(aPeriodo)
         if xSerie==1
            xFec1:= ctod( "01/"+str(aPeriodo[j,1],2)+"/"+aSeries[i])
            xFec2:= lstDay(ctod( "01/"+str(aPeriodo[j,2],2)+"/"+aSeries[i]))
         else
            if xperiodo==5
               xFec1:= ctod(str(aPeriodo[j,1],2)+"/"+strtran(aSeries[i],"_","/"))
               xFec2:= xFec1
            else
               xFec1:= ctod(str(aPeriodo[j,1],2)+"/"+strtran(aSeries[i],"_","/"))
               xFec2:= ctod(str(aPeriodo[j,2],2)+"/"+strtran(aSeries[i],"_","/"))
               if empty(xFec2)
                  xFec2:= lstday(ctod("01/"+strtran(aSeries[i],"_","/")))
               endif
            endif
         endif
         if !Empty(xFec1)
            xtotal:= 0
            Cupones->(dbSeek(dtos(xfec1),.t.))
            while Cupones->(!Eof() .and. fecPres<=xfec2)
               xtotal+= Cupones->Total
               Cupones->(dbSkip())
            enddo
            if !grdata->(dbSeek(sPeriodo[j],.f.))
               grdata->(ndbAppend())
               grdata->periodo := sPeriodo[j]
            endif
            grdata->(fieldput(fieldpos("CUP"+aSeries[i]),xtotal))
         endif
      endfor
   endfor
   bCupones->(dbSetOrder(4))
   For i:= 1 to len(aSeries)
      For j:= 1 to len(aPeriodo)
         if xSerie==1
            xFec1:= ctod( "01/"+str(aPeriodo[j,1],2)+"/"+aSeries[i])
            xFec2:= lstDay(ctod( "01/"+str(aPeriodo[j,2],2)+"/"+aSeries[i]))
         else
            if xperiodo==5
               xFec1:= ctod(str(aPeriodo[j,1],2)+"/"+strtran(aSeries[i],"_","/"))
               xFec2:= xFec1
            else
               xFec1:= ctod(str(aPeriodo[j,1],2)+"/"+strtran(aSeries[i],"_","/"))
               xFec2:= ctod(str(aPeriodo[j,2],2)+"/"+strtran(aSeries[i],"_","/"))
               if empty(xFec2)
                  xFec2:= lstday(ctod("01/"+strtran(aSeries[i],"_","/")))
               endif
            endif
         endif
         if !Empty(xFec1)
            xtotal:= 0
            bCupones->(dbSeek(dtos(xfec1),.t.))
            while bCupones->(!Eof() .and. fecPres<=xfec2)
               xtotal+= bCupones->Total
               bCupones->(dbSkip())
            enddo
            if !grdata->(dbSeek(sPeriodo[j],.f.))
               grdata->(ndbAppend())
               grdata->periodo := sPeriodo[j]
            endif
            xtotal+= grdata->(fieldget(fieldpos("CUP"+aSeries[i])))
            grdata->(fieldput(fieldpos("CUP"+aSeries[i]),xtotal))
         endif
      endfor
   endfor
   mae_Cred->(dbSetOrder(4))
   For i:= 1 to len(aSeries)
      For j:= 1 to len(aPeriodo)
         if xSerie==1
            xFec1:= ctod( "01/"+str(aPeriodo[j,1],2)+"/"+aSeries[i])
            xFec2:= lstDay(ctod( "01/"+str(aPeriodo[j,2],2)+"/"+aSeries[i]))
         else
            if xperiodo==5
               xFec1:= ctod(str(aPeriodo[j,1],2)+"/"+strtran(aSeries[i],"_","/"))
               xFec2:= xFec1
            else
               xFec1:= ctod(str(aPeriodo[j,1],2)+"/"+strtran(aSeries[i],"_","/"))
               xFec2:= ctod(str(aPeriodo[j,2],2)+"/"+strtran(aSeries[i],"_","/"))
               if empty(xFec2)
                  xFec2:= lstday(ctod("01/"+strtran(aSeries[i],"_","/")))
               endif
            endif
         endif
         if !Empty(xFec1)
            xtotal:= 0
            mae_cred->(dbSeek(dtos(xfec1),.t.))
            while mae_cred->(!Eof() .and. fecalta<=xfec2)
               xtotal+= mae_Cred->(impcuota*cuotas)
               mae_Cred->(dbSkip())
            enddo
            if !grdata->(dbSeek(sPeriodo[j],.f.))
               grdata->(ndbAppend())
               grdata->periodo := sPeriodo[j]
            endif
            grdata->(fieldput(fieldpos("CRE"+aSeries[i]),xtotal))
         endif
      endfor
   endfor
   grdata->(nuse())
   exit
enddo
Return


Procedure grCupones()
xfec1:= xfec2:= date()
while .t.
   aSeries:= {}
   aPeriodo:= {}
   sPeriodo:= {}
   xPeriodo:= 0
   xSerie:= SelSerie(@aSeries,@aPeriodo,@sPeriodo,@xPeriodo)
   if xPeriodo==0 .or. xSerie==0
      exit
   endif
   aStru:= {}
   aAdd(aStru,{"PERIODO","C",10,0})
   For i:= 1 to len(aSeries)
      aAdd(aStru,{"_"+aSeries[i],"N",12,2})
   EndFor
   ferase("grdata.dbf")
   dbCreate("grdata.dbf",aStru)
   nuse("grdata",,.f.,.t.)
   index on periodo to grdata1
   Cierres->(dbSetOrder(1))
   Cupones->(dbSetOrder(4))
   bCupones->(dbSetOrder(4))
   For i:= 1 to len(aSeries)
      For j:= 1 to len(aPeriodo)
         if xSerie==1
            xFec1:= ctod( "01/"+str(aPeriodo[j,1],2)+"/"+aSeries[i])
            xFec2:= lstDay(ctod( "01/"+str(aPeriodo[j,2],2)+"/"+aSeries[i]))
            cierres->(dbSeek(aSeries[i]+str(aPeriodo[j,1],2),.f.))
            xFec2:= cierres->fecCierre
            cierres->(dbSkip(-1))
            xFec1:= cierres->fecCierre+1
         else
            if xperiodo==5
               xFec1:= ctod(str(aPeriodo[j,1],2)+"/"+strtran(aSeries[i],"_","/"))
               xFec2:= xFec1
            else
               xFec1:= ctod(str(aPeriodo[j,1],2)+"/"+strtran(aSeries[i],"_","/"))
               xFec2:= ctod(str(aPeriodo[j,2],2)+"/"+strtran(aSeries[i],"_","/"))
               if empty(xFec2)
                  xFec2:= lstday(ctod("01/"+strtran(aSeries[i],"_","/")))
               endif
            endif
         endif
         if !Empty(xFec1)
            xtotal:= 0
            Cupones->(dbSeek(dtos(xfec1),.t.))
            while Cupones->(!Eof() .and. fecPres<=xfec2)
               xtotal+= Cupones->Total
               Cupones->(dbSkip())
            enddo
            bCupones->(dbSeek(dtos(xfec1),.t.))
            while bCupones->(!Eof() .and. fecPres<=xfec2)
               xtotal+= bCupones->Total
               bCupones->(dbSkip())
            enddo
            if !grdata->(dbSeek(sPeriodo[j],.f.))
               grdata->(ndbAppend())
               grdata->periodo := sPeriodo[j]
            endif
            grdata->(fieldput(fieldpos("_"+aSeries[i]),xtotal))
         endif
      endfor
   endfor
   grdata->(nuse())
   exit
enddo
Return

Procedure grCantCup()
xfec1:= xfec2:= date()
while .t.
   aSeries:= {}
   aPeriodo:= {}
   sPeriodo:= {}
   xPeriodo:= 0
   xSerie:= SelSerie(@aSeries,@aPeriodo,@sPeriodo,@xPeriodo)
   if xPeriodo==0 .or. xSerie==0
      exit
   endif
   aStru:= {}
   aAdd(aStru,{"PERIODO","C",10,0})
   For i:= 1 to len(aSeries)
      aAdd(aStru,{"_"+aSeries[i],"N",12,2})
   EndFor
   ferase("grdata.dbf")
   dbCreate("grdata.dbf",aStru)
   nuse("grdata",,.f.,.t.)
   index on periodo to grdata1
   Cierres->(dbSetOrder(1))
   Cupones->(dbSetOrder(4))
   bCupones->(dbSetOrder(4))
   For i:= 1 to len(aSeries)
      For j:= 1 to len(aPeriodo)
         if xSerie==1
            xFec1:= ctod( "01/"+str(aPeriodo[j,1],2)+"/"+aSeries[i])
            xFec2:= lstDay(ctod( "01/"+str(aPeriodo[j,2],2)+"/"+aSeries[i]))
            cierres->(dbSeek(aSeries[i]+str(aPeriodo[j,1],2),.f.))
            xFec2:= cierres->fecCierre
            cierres->(dbSkip(-1))
            xFec1:= cierres->fecCierre+1
         else
            if xperiodo==5
               xFec1:= ctod(str(aPeriodo[j,1],2)+"/"+strtran(aSeries[i],"_","/"))
               xFec2:= xFec1
            else
               xFec1:= ctod(str(aPeriodo[j,1],2)+"/"+strtran(aSeries[i],"_","/"))
               xFec2:= ctod(str(aPeriodo[j,2],2)+"/"+strtran(aSeries[i],"_","/"))
               if empty(xFec2)
                  xFec2:= lstday(ctod("01/"+strtran(aSeries[i],"_","/")))
               endif
            endif
         endif
         if !Empty(xFec1)
            xtotal:= 0
            Cupones->(dbSeek(dtos(xfec1),.t.))
            while Cupones->(!Eof() .and. fecPres<=xfec2)
               xtotal++
               Cupones->(dbSkip())
            enddo
            bCupones->(dbSeek(dtos(xfec1),.t.))
            while bCupones->(!Eof() .and. fecPres<=xfec2)
               xtotal++
               bCupones->(dbSkip())
            enddo
            if !grdata->(dbSeek(sPeriodo[j],.f.))
               grdata->(ndbAppend())
               grdata->periodo := sPeriodo[j]
            endif
            grdata->(fieldput(fieldpos("_"+aSeries[i]),xtotal))
         endif
      endfor
   endfor
   grdata->(nuse())
   exit
enddo
Return

Procedure grCobTot()
xfec1:= xfec2:= date()
while .t.
   aSeries:= {}
   aPeriodo:= {}
   sPeriodo:= {}
   xPeriodo:= 0
   xSerie:= SelSerie(@aSeries,@aPeriodo,@sPeriodo,@xPeriodo)
   if xPeriodo==0 .or. xSerie==0
      exit
   endif
   aStru:= {}
   aAdd(aStru,{"PERIODO","C",10,0})
   For i:= 1 to len(aSeries)
      aAdd(aStru,{"_"+aSeries[i],"N",12,2})
   EndFor
   ferase("grdata.dbf")
   dbCreate("grdata.dbf",aStru)
   nuse("grdata",,.f.,.t.)
   index on periodo to grdata1
   ImpuPago->(dbSetOrder(2))
   For i:= 1 to len(aSeries)
      For j:= 1 to len(aPeriodo)
         if xSerie==1
            xFec1:= ctod( "01/"+str(aPeriodo[j,1],2)+"/"+aSeries[i])
            xFec2:= lstDay(ctod( "01/"+str(aPeriodo[j,2],2)+"/"+aSeries[i]))
         else
            if xperiodo==5
               xFec1:= ctod(str(aPeriodo[j,1],2)+"/"+strtran(aSeries[i],"_","/"))
               xFec2:= xFec1
            else
               xFec1:= ctod(str(aPeriodo[j,1],2)+"/"+strtran(aSeries[i],"_","/"))
               xFec2:= ctod(str(aPeriodo[j,2],2)+"/"+strtran(aSeries[i],"_","/"))
               if empty(xFec2)
                  xFec2:= lstday(ctod("01/"+strtran(aSeries[i],"_","/")))
               endif
            endif
         endif
         if !Empty(xFec1)
            xtotcob:= 0
            ImpuPago->(dbSeek(dtos(xfec1),.t.))
            while ImpuPago->(!Eof() .and. fecha<=xfec2)
               xtotcob+= impupago->(capital+interes+punitorios+gastosRec-descuentos)
               ImpuPago->(dbSkip())
            enddo
            if !grdata->(dbSeek(sPeriodo[j],.f.))
               grdata->(ndbAppend())
               grdata->periodo := sPeriodo[j]
            endif
            xtotcob+= grdata->(fieldget(fieldpos("_"+aSeries[i])))
            grdata->(fieldput(fieldpos("_"+aSeries[i]),xtotcob))
         endif
      endfor
   endfor
   Cta_Tarj->(dbSetOrder(4))
   For i:= 1 to len(aSeries)
      For j:= 1 to len(aPeriodo)
         if xSerie==1
            xFec1:= ctod( "01/"+str(aPeriodo[j,1],2)+"/"+aSeries[i])
            xFec2:= lstDay(ctod( "01/"+str(aPeriodo[j,2],2)+"/"+aSeries[i]))
         else
            if xperiodo==5
               xFec1:= ctod(str(aPeriodo[j,1],2)+"/"+strtran(aSeries[i],"_","/"))
               xFec2:= xFec1
            else
               xFec1:= ctod(str(aPeriodo[j,1],2)+"/"+strtran(aSeries[i],"_","/"))
               xFec2:= ctod(str(aPeriodo[j,2],2)+"/"+strtran(aSeries[i],"_","/"))
               if empty(xFec2)
                  xFec2:= lstday(ctod("01/"+strtran(aSeries[i],"_","/")))
               endif
            endif
         endif
         if !Empty(xFec1)
            xtotcob:= 0
            Cta_Tarj->(dbSeek(dtos(xfec1),.t.))
            while Cta_Tarj->(!Eof() .and. fecalt<=xfec2)
               if Cta_Tarj->CodInt==2 .or. Cta_Tarj->CodInt==10
                  xtotcob+= Cta_Tarj->haber
               endif
               Cta_Tarj->(dbSkip())
            enddo
            if !grdata->(dbSeek(sPeriodo[j],.f.))
               grdata->(ndbAppend())
               grdata->periodo := sPeriodo[j]
            endif
            xtotcob+= grdata->(fieldget(fieldpos("_"+aSeries[i])))
            grdata->(fieldput(fieldpos("_"+aSeries[i]),xtotcob))
         endif
      endfor
   endfor
   bCta_Tar->(dbSetOrder(4))
   For i:= 1 to len(aSeries)
      For j:= 1 to len(aPeriodo)
         if xSerie==1
            xFec1:= ctod( "01/"+str(aPeriodo[j,1],2)+"/"+aSeries[i])
            xFec2:= lstDay(ctod( "01/"+str(aPeriodo[j,2],2)+"/"+aSeries[i]))
         else
            if xperiodo==5
               xFec1:= ctod(str(aPeriodo[j,1],2)+"/"+strtran(aSeries[i],"_","/"))
               xFec2:= xFec1
            else
               xFec1:= ctod(str(aPeriodo[j,1],2)+"/"+strtran(aSeries[i],"_","/"))
               xFec2:= ctod(str(aPeriodo[j,2],2)+"/"+strtran(aSeries[i],"_","/"))
               if empty(xFec2)
                  xFec2:= lstday(ctod("01/"+strtran(aSeries[i],"_","/")))
               endif
            endif
         endif
         if !Empty(xFec1)
            xtotcob:= 0
            bCta_Tar->(dbSeek(dtos(xfec1),.t.))
            while bCta_Tar->(!Eof() .and. fecalt<=xfec2)
               if bCta_Tar->CodInt==2 .or. bCta_Tar->CodInt==10
                  xtotcob+= bCta_Tar->haber
               endif
               bCta_Tar->(dbSkip())
            enddo
            if !grdata->(dbSeek(sPeriodo[j],.f.))
               grdata->(ndbAppend())
               grdata->periodo := sPeriodo[j]
            endif
            xtotcob+= grdata->(fieldget(fieldpos("_"+aSeries[i])))
            grdata->(fieldput(fieldpos("_"+aSeries[i]),xtotcob))
         endif
      endfor
   endfor
   aj_Tarj->(dbSetOrder(2))
   For i:= 1 to len(aSeries)
      For j:= 1 to len(aPeriodo)
         if xSerie==1
            xFec1:= ctod( "01/"+str(aPeriodo[j,1],2)+"/"+aSeries[i])
            xFec2:= lstDay(ctod( "01/"+str(aPeriodo[j,2],2)+"/"+aSeries[i]))
         else
            if xperiodo==5
               xFec1:= ctod(str(aPeriodo[j,1],2)+"/"+strtran(aSeries[i],"_","/"))
               xFec2:= xFec1
            else
               xFec1:= ctod(str(aPeriodo[j,1],2)+"/"+strtran(aSeries[i],"_","/"))
               xFec2:= ctod(str(aPeriodo[j,2],2)+"/"+strtran(aSeries[i],"_","/"))
               if empty(xFec2)
                  xFec2:= lstday(ctod("01/"+strtran(aSeries[i],"_","/")))
               endif
            endif
         endif
         if !Empty(xFec1)
            xtotcob:= 0
            aj_Tarj->(dbSeek(dtos(xfec1),.t.))
            while aj_Tarj->(!Eof() .and. fecmov<=xfec2)
               if aj_Tarj->CodInt==2
                  xtotcob+= aj_Tarj->haber
               endif
               aj_Tarj->(dbSkip())
            enddo
            if !grdata->(dbSeek(sPeriodo[j],.f.))
               grdata->(ndbAppend())
               grdata->periodo := sPeriodo[j]
            endif
            xtotcob+= grdata->(fieldget(fieldpos("_"+aSeries[i])))
            grdata->(fieldput(fieldpos("_"+aSeries[i]),xtotcob))
         endif
      endfor
   endfor
   baj_Tarj->(dbSetOrder(2))
   For i:= 1 to len(aSeries)
      For j:= 1 to len(aPeriodo)
         if xSerie==1
            xFec1:= ctod( "01/"+str(aPeriodo[j,1],2)+"/"+aSeries[i])
            xFec2:= lstDay(ctod( "01/"+str(aPeriodo[j,2],2)+"/"+aSeries[i]))
         else
            if xperiodo==5
               xFec1:= ctod(str(aPeriodo[j,1],2)+"/"+strtran(aSeries[i],"_","/"))
               xFec2:= xFec1
            else
               xFec1:= ctod(str(aPeriodo[j,1],2)+"/"+strtran(aSeries[i],"_","/"))
               xFec2:= ctod(str(aPeriodo[j,2],2)+"/"+strtran(aSeries[i],"_","/"))
               if empty(xFec2)
                  xFec2:= lstday(ctod("01/"+strtran(aSeries[i],"_","/")))
               endif
            endif
         endif
         if !Empty(xFec1)
            xtotcob:= 0
            baj_Tarj->(dbSeek(dtos(xfec1),.t.))
            while baj_Tarj->(!Eof() .and. fecmov<=xfec2)
               if baj_Tarj->CodInt==2
                  xtotcob+= baj_Tarj->haber
               endif
               baj_Tarj->(dbSkip())
            enddo
            if !grdata->(dbSeek(sPeriodo[j],.f.))
               grdata->(ndbAppend())
               grdata->periodo := sPeriodo[j]
            endif
            xtotcob+= grdata->(fieldget(fieldpos("_"+aSeries[i])))
            grdata->(fieldput(fieldpos("_"+aSeries[i]),xtotcob))
         endif
      endfor
   endfor
   grdata->(nuse())
   exit
enddo
Return


Procedure grCobTotDeta()
xfec1:= xfec2:= date()
while .t.
   aSeries:= {}
   aPeriodo:= {}
   sPeriodo:= {}
   xPeriodo:= 0
   xSerie:= SelSerie(@aSeries,@aPeriodo,@sPeriodo,@xPeriodo)
   if xPeriodo==0 .or. xSerie==0
      exit
   endif
   aStru:= {}
   aAdd(aStru,{"PERIODO","C",10,0})
   For i:= 1 to len(aSeries)
      aAdd(aStru,{"CR_"+aSeries[i],"N",12,2})
   EndFor
   For i:= 1 to len(aSeries)
      aAdd(aStru,{"TR_"+aSeries[i],"N",12,2})
   EndFor
   For i:= 1 to len(aSeries)
      aAdd(aStru,{"LE_"+aSeries[i],"N",12,2})
   EndFor
   ferase("grdata.dbf")
   dbCreate("grdata.dbf",aStru)
   nuse("grdata",,.f.,.t.)
   index on periodo to grdata1
   ImpuPago->(dbSetOrder(2))
   For i:= 1 to len(aSeries)
      For j:= 1 to len(aPeriodo)
         if xSerie==1
            xFec1:= ctod( "01/"+str(aPeriodo[j,1],2)+"/"+aSeries[i])
            xFec2:= lstDay(ctod( "01/"+str(aPeriodo[j,2],2)+"/"+aSeries[i]))
         else
            if xperiodo==5
               xFec1:= ctod(str(aPeriodo[j,1],2)+"/"+strtran(aSeries[i],"_","/"))
               xFec2:= xFec1
            else
               xFec1:= ctod(str(aPeriodo[j,1],2)+"/"+strtran(aSeries[i],"_","/"))
               xFec2:= ctod(str(aPeriodo[j,2],2)+"/"+strtran(aSeries[i],"_","/"))
               if empty(xFec2)
                  xFec2:= lstday(ctod("01/"+strtran(aSeries[i],"_","/")))
               endif
            endif
         endif
         if !Empty(xFec1)
            xtotcob:= 0
            xtotcobact:= 0
            ImpuPago->(dbSeek(dtos(xfec1),.t.))
            while ImpuPago->(!Eof() .and. fecha<=xfec2)
               if "3-"$impupago->recibo
                  xtotcob+= impupago->(capital+interes+punitorios+gastosRec-descuentos)
               else
                  xtotcobact+= impupago->(capital+interes+punitorios+gastosRec-descuentos)
               endif
               ImpuPago->(dbSkip())
            enddo
            if !grdata->(dbSeek(sPeriodo[j],.f.))
               grdata->(ndbAppend())
               grdata->periodo := sPeriodo[j]
            endif
            xtotcob+= grdata->(fieldget(fieldpos("LE_"+aSeries[i])))
            grdata->(fieldput(fieldpos("LE_"+aSeries[i]),xtotcob))
            xtotcobact+= grdata->(fieldget(fieldpos("CR_"+aSeries[i])))
            grdata->(fieldput(fieldpos("CR_"+aSeries[i]),xtotcobact))
         endif
      endfor
   endfor
   Cta_Tarj->(dbSetOrder(4))
   For i:= 1 to len(aSeries)
      For j:= 1 to len(aPeriodo)
         if xSerie==1
            xFec1:= ctod( "01/"+str(aPeriodo[j,1],2)+"/"+aSeries[i])
            xFec2:= lstDay(ctod( "01/"+str(aPeriodo[j,2],2)+"/"+aSeries[i]))
         else
            if xperiodo==5
               xFec1:= ctod(str(aPeriodo[j,1],2)+"/"+strtran(aSeries[i],"_","/"))
               xFec2:= xFec1
            else
               xFec1:= ctod(str(aPeriodo[j,1],2)+"/"+strtran(aSeries[i],"_","/"))
               xFec2:= ctod(str(aPeriodo[j,2],2)+"/"+strtran(aSeries[i],"_","/"))
               if empty(xFec2)
                  xFec2:= lstday(ctod("01/"+strtran(aSeries[i],"_","/")))
               endif
            endif
         endif
         if !Empty(xFec1)
            xtotcob:= 0
            xtotcobact:= 0
            Cta_Tarj->(dbSeek(dtos(xfec1),.t.))
            while Cta_Tarj->(!Eof() .and. fecalt<=xfec2)
               if Cta_Tarj->CodInt==2 .or. Cta_Tarj->CodInt==10
                  if "3-"$Cta_Tarj->nrorec
                     xtotcob+= Cta_Tarj->haber
                  else
                     xtotcobact+= Cta_Tarj->haber
                  endif
               endif
               Cta_Tarj->(dbSkip())
            enddo
            if !grdata->(dbSeek(sPeriodo[j],.f.))
               grdata->(ndbAppend())
               grdata->periodo := sPeriodo[j]
            endif
            xtotcob+= grdata->(fieldget(fieldpos("LE_"+aSeries[i])))
            grdata->(fieldput(fieldpos("LE_"+aSeries[i]),xtotcob))
            xtotcobact+= grdata->(fieldget(fieldpos("TR_"+aSeries[i])))
            grdata->(fieldput(fieldpos("TR_"+aSeries[i]),xtotcobact))
         endif
      endfor
   endfor
   bCta_Tar->(dbSetOrder(4))
   For i:= 1 to len(aSeries)
      For j:= 1 to len(aPeriodo)
         if xSerie==1
            xFec1:= ctod( "01/"+str(aPeriodo[j,1],2)+"/"+aSeries[i])
            xFec2:= lstDay(ctod( "01/"+str(aPeriodo[j,2],2)+"/"+aSeries[i]))
         else
            if xperiodo==5
               xFec1:= ctod(str(aPeriodo[j,1],2)+"/"+strtran(aSeries[i],"_","/"))
               xFec2:= xFec1
            else
               xFec1:= ctod(str(aPeriodo[j,1],2)+"/"+strtran(aSeries[i],"_","/"))
               xFec2:= ctod(str(aPeriodo[j,2],2)+"/"+strtran(aSeries[i],"_","/"))
               if empty(xFec2)
                  xFec2:= lstday(ctod("01/"+strtran(aSeries[i],"_","/")))
               endif
            endif
         endif
         if !Empty(xFec1)
            xtotcob:= 0
            xtotcobact:= 0
            bCta_Tar->(dbSeek(dtos(xfec1),.t.))
            while bCta_Tar->(!Eof() .and. fecalt<=xfec2)
               if bCta_Tar->CodInt==2 .or. bCta_Tar->CodInt==10
                  xtotcobact+= bCta_Tar->haber
               endif
               bCta_Tar->(dbSkip())
            enddo
            if !grdata->(dbSeek(sPeriodo[j],.f.))
               grdata->(ndbAppend())
               grdata->periodo := sPeriodo[j]
            endif
            xtotcobact+= grdata->(fieldget(fieldpos("TR_"+aSeries[i])))
            grdata->(fieldput(fieldpos("TR_"+aSeries[i]),xtotcobact))
         endif
      endfor
   endfor
   aj_Tarj->(dbSetOrder(2))
   For i:= 1 to len(aSeries)
      For j:= 1 to len(aPeriodo)
         if xSerie==1
            xFec1:= ctod( "01/"+str(aPeriodo[j,1],2)+"/"+aSeries[i])
            xFec2:= lstDay(ctod( "01/"+str(aPeriodo[j,2],2)+"/"+aSeries[i]))
         else
            if xperiodo==5
               xFec1:= ctod(str(aPeriodo[j,1],2)+"/"+strtran(aSeries[i],"_","/"))
               xFec2:= xFec1
            else
               xFec1:= ctod(str(aPeriodo[j,1],2)+"/"+strtran(aSeries[i],"_","/"))
               xFec2:= ctod(str(aPeriodo[j,2],2)+"/"+strtran(aSeries[i],"_","/"))
               if empty(xFec2)
                  xFec2:= lstday(ctod("01/"+strtran(aSeries[i],"_","/")))
               endif
            endif
         endif
         if !Empty(xFec1)
            xtotcob:= 0
            aj_Tarj->(dbSeek(dtos(xfec1),.t.))
            while aj_Tarj->(!Eof() .and. fecmov<=xfec2)
               if aj_Tarj->CodInt==2
                  xtotcob+= aj_Tarj->haber
               endif
               aj_Tarj->(dbSkip())
            enddo
            if !grdata->(dbSeek(sPeriodo[j],.f.))
               grdata->(ndbAppend())
               grdata->periodo := sPeriodo[j]
            endif
            xtotcob+= grdata->(fieldget(fieldpos("LE_"+aSeries[i])))
            grdata->(fieldput(fieldpos("LE_"+aSeries[i]),xtotcob))
         endif
      endfor
   endfor
   baj_Tarj->(dbSetOrder(2))
   For i:= 1 to len(aSeries)
      For j:= 1 to len(aPeriodo)
         if xSerie==1
            xFec1:= ctod( "01/"+str(aPeriodo[j,1],2)+"/"+aSeries[i])
            xFec2:= lstDay(ctod( "01/"+str(aPeriodo[j,2],2)+"/"+aSeries[i]))
         else
            if xperiodo==5
               xFec1:= ctod(str(aPeriodo[j,1],2)+"/"+strtran(aSeries[i],"_","/"))
               xFec2:= xFec1
            else
               xFec1:= ctod(str(aPeriodo[j,1],2)+"/"+strtran(aSeries[i],"_","/"))
               xFec2:= ctod(str(aPeriodo[j,2],2)+"/"+strtran(aSeries[i],"_","/"))
               if empty(xFec2)
                  xFec2:= lstday(ctod("01/"+strtran(aSeries[i],"_","/")))
               endif
            endif
         endif
         if !Empty(xFec1)
            xtotcob:= 0
            baj_Tarj->(dbSeek(dtos(xfec1),.t.))
            while baj_Tarj->(!Eof() .and. fecmov<=xfec2)
               if baj_Tarj->CodInt==2
                  xtotcob+= baj_Tarj->haber
               endif
               baj_Tarj->(dbSkip())
            enddo
            if !grdata->(dbSeek(sPeriodo[j],.f.))
               grdata->(ndbAppend())
               grdata->periodo := sPeriodo[j]
            endif
            xtotcob+= grdata->(fieldget(fieldpos("LE_"+aSeries[i])))
            grdata->(fieldput(fieldpos("LE_"+aSeries[i]),xtotcob))
         endif
      endfor
   endfor
   grdata->(nuse())
   exit
enddo
Return


Procedure grCantCred()
xfec1:= xfec2:= date()
while .t.
   aSeries:= {}
   aPeriodo:= {}
   sPeriodo:= {}
   xPeriodo:= 0
   xSerie:= SelSerie(@aSeries,@aPeriodo,@sPeriodo,@xPeriodo)
   if xPeriodo==0 .or. xSerie==0
      exit
   endif
   aStru:= {}
   aAdd(aStru,{"PERIODO","C",10,0})
   For i:= 1 to len(aSeries)
      aAdd(aStru,{"_"+aSeries[i],"N",12,2})
   EndFor
   ferase("grdata.dbf")
   dbCreate("grdata.dbf",aStru)
   nuse("grdata",,.f.,.t.)
   index on periodo to grdata1
   mae_Cred->(dbSetOrder(4))
   For i:= 1 to len(aSeries)
      For j:= 1 to len(aPeriodo)
         if xSerie==1
            xFec1:= ctod( "01/"+str(aPeriodo[j,1],2)+"/"+aSeries[i])
            xFec2:= lstDay(ctod( "01/"+str(aPeriodo[j,2],2)+"/"+aSeries[i]))
         else
            if xperiodo==5
               xFec1:= ctod(str(aPeriodo[j,1],2)+"/"+strtran(aSeries[i],"_","/"))
               xFec2:= xFec1
            else
               xFec1:= ctod(str(aPeriodo[j,1],2)+"/"+strtran(aSeries[i],"_","/"))
               xFec2:= ctod(str(aPeriodo[j,2],2)+"/"+strtran(aSeries[i],"_","/"))
               if empty(xFec2)
                  xFec2:= lstday(ctod("01/"+strtran(aSeries[i],"_","/")))
               endif
            endif
         endif
         if !Empty(xFec1)
            xcant:= 0
            mae_cred->(dbSeek(dtos(xfec1),.t.))
            while mae_cred->(!Eof() .and. fecalta<=xfec2)
               xcant++
               mae_Cred->(dbSkip())
            enddo
            if !grdata->(dbSeek(sPeriodo[j],.f.))
               grdata->(ndbAppend())
               grdata->periodo := sPeriodo[j]
            endif
            grdata->(fieldput(fieldpos("_"+aSeries[i]),xcant))
         endif
      endfor
   endfor
   grdata->(nuse())
   exit
enddo
Return

Procedure grCapOtor()
xfec1:= xfec2:= date()
while .t.
   aSeries:= {}
   aPeriodo:= {}
   sPeriodo:= {}
   xPeriodo:= 0
   xSerie:= SelSerie(@aSeries,@aPeriodo,@sPeriodo,@xPeriodo)
   if xPeriodo==0 .or. xSerie==0
      exit
   endif
   aStru:= {}
   aAdd(aStru,{"PERIODO","C",10,0})
   For i:= 1 to len(aSeries)
      aAdd(aStru,{"_"+aSeries[i],"N",12,2})
   EndFor
   ferase("grdata.dbf")
   dbCreate("grdata.dbf",aStru)
   nuse("grdata",,.f.,.t.)
   index on periodo to grdata1
   mae_Cred->(dbSetOrder(4))
   For i:= 1 to len(aSeries)
      For j:= 1 to len(aPeriodo)
         if xSerie==1
            xFec1:= ctod( "01/"+str(aPeriodo[j,1],2)+"/"+aSeries[i])
            xFec2:= lstDay(ctod( "01/"+str(aPeriodo[j,2],2)+"/"+aSeries[i]))
         else
            if xperiodo==5
               xFec1:= ctod(str(aPeriodo[j,1],2)+"/"+strtran(aSeries[i],"_","/"))
               xFec2:= xFec1
            else
               xFec1:= ctod(str(aPeriodo[j,1],2)+"/"+strtran(aSeries[i],"_","/"))
               xFec2:= ctod(str(aPeriodo[j,2],2)+"/"+strtran(aSeries[i],"_","/"))
               if empty(xFec2)
                  xFec2:= lstday(ctod("01/"+strtran(aSeries[i],"_","/")))
               endif
            endif
         endif
         if !Empty(xFec1)
            xtotcap:= 0
            mae_cred->(dbSeek(dtos(xfec1),.t.))
            while mae_cred->(!Eof() .and. fecalta<=xfec2)
               xtotcap+= mae_Cred->capital
               mae_Cred->(dbSkip())
            enddo
            if !grdata->(dbSeek(sPeriodo[j],.f.))
               grdata->(ndbAppend())
               grdata->periodo := sPeriodo[j]
            endif
            grdata->(fieldput(fieldpos("_"+aSeries[i]),xtotcap))
         endif
      endfor
   endfor
   grdata->(nuse())
   exit
enddo
Return

Procedure SelSerie(aSeries,aPeriodo,sPeriodo,xPeriodo)
local xserie:= 0
xserie:= Confirm("Serie:",{"Anual","Mensual"})
do case
case xserie==1
   SelSerieAnual(@aSeries,@aPeriodo,@sPeriodo,@xPeriodo)
case xserie==2
   SelSerieMes(@aSeries,@aPeriodo,@sPeriodo,@xPeriodo)
endcase
Return xserie


Procedure SelSerieAnual(aSeries,aPeriodo,sPeriodo,xPeriodo)
Local xAno1:= 0
Local xAno2:= 0
Local xAno3:= 0
Local xAno4:= 0
Local scr:= saveScreen()
While .t.
   cls
   xPeriodo:= 0
   aSeries:= {}
   aPeriodo:= {}
   sPeriodo:= {}
   //Anual
   xAno1:= 0
   xAno2:= 0
   xAno3:= 0
   xAno4:= 0
   @ 5,5 Say "A¤o 1:" get xAno1 Picture "9999"
   @ 6,5 Say "A¤o 2:" get xAno2 Picture "9999"
   @ 7,5 Say "A¤o 3:" get xAno3 Picture "9999"
   @ 8,5 Say "A¤o 4:" get xAno4 Picture "9999"
   read
   if lastkey()==27
      exit
   endif

   if xAno1>0
      aAdd(aSeries,str(xAno1,4))
   endif
   if xAno2>0
      aAdd(aSeries,str(xAno2,4))
   endif
   if xAno3>0
      aAdd(aSeries,str(xAno3,4))
   endif
   if xAno4>0
      aAdd(aSeries,str(xAno4,4))
   endif
   if len(aSeries)==0
      Loop
   endif

   xperiodo:= confirm("Agrupacion:",{"A¤o",;
                                     "Semestre",;
                                     "Cuatrimestre",;
                                     "Trimestre",;
                                     "Mes"})
   do case
   case xperiodo==1
      //Semestre
      aAdd(aPeriodo,{1,12})
      aAdd(sPeriodo,"A¥O")
   case xperiodo==2
      //Semestre
      l1 := .t.
      l2 := .t.

      @ 10,5 Get l1  CheckBox Caption "1§Semestre"
      @ 11,5 Get l2  CheckBox Caption "2§Semestre"
      Read
      if LastKey()==27
         Loop
      endif
      if l1
         aAdd(aPeriodo,{1,6})
      endif
      if l2
         aAdd(aPeriodo,{7,12})
      endif
      if l1
         aAdd(sPeriodo,"1§SEM.")
      endif
      if l2
         aAdd(sPeriodo,"2§SEM.")
      endif
   case xperiodo==3
      //Cuatrimestre
      l1 := .t.
      l2 := .t.
      l3 := .t.

      @ 10,5 Get l1  CheckBox Caption "1§Cuatrimestre"
      @ 11,5 Get l2  CheckBox Caption "2§Cuatrimestre"
      @ 12,5 Get l3  CheckBox Caption "3§Cuatrimestre"
      Read
      if LastKey()==27
         Loop
      endif
      if l1
         aAdd(aPeriodo,{1,4})
      endif
      if l2
         aAdd(aPeriodo,{5,8})
      endif
      if l3
         aAdd(aPeriodo,{9,12})
      endif
      if l1
         aAdd(sPeriodo,"1§CUAT.")
      endif
      if l2
         aAdd(sPeriodo,"2§CUAT.")
      endif
      if l3
         aAdd(sPeriodo,"3§CUAT.")
      endif
   case xperiodo==4
      //Trimestre
      l1 := .t.
      l2 := .t.
      l3 := .t.
      l4 := .t.

      @ 10,5 Get l1  CheckBox Caption "1§Trimestre"
      @ 11,5 Get l2  CheckBox Caption "2§Trimestre"
      @ 12,5 Get l3  CheckBox Caption "3§Trimestre"
      @ 13,5 Get l4  CheckBox Caption "4§Trimestre"
      Read
      if LastKey()==27
         Loop
      endif
      if l1
         aAdd(aPeriodo,{1,3})
      endif
      if l2
         aAdd(aPeriodo,{4,6})
      endif
      if l3
         aAdd(aPeriodo,{7,9})
      endif
      if l4
         aAdd(aPeriodo,{8,12})
      endif
      if l1
         aAdd(sPeriodo,"1§TRIM.")
      endif
      if l2
         aAdd(sPeriodo,"2§TRIM.")
      endif
      if l3
         aAdd(sPeriodo,"3§TRIM.")
      endif
      if l4
         aAdd(sPeriodo,"4§TRIM.")
      endif
   case xperiodo==5
      l1 := .t.
      l2 := .t.
      l3 := .t.
      l4 := .t.
      l5 := .t.
      l6 := .t.
      l7 := .t.
      l8 := .t.
      l9 := .t.
      l10:= .t.
      l11:= .t.
      l12:= .t.

      @ 10,5 Get l1  CheckBox Caption "Enero"
      @ 11,5 Get l2  CheckBox Caption "Febrero"
      @ 12,5 Get l3  CheckBox Caption "Marzo"
      @ 13,5 Get l4  CheckBox Caption "Abril"
      @ 14,5 Get l5  CheckBox Caption "Mayo"
      @ 15,5 Get l6  CheckBox Caption "Junio"
      @ 16,5 Get l7  CheckBox Caption "Julio"
      @ 17,5 Get l8  CheckBox Caption "Agosto"
      @ 18,5 Get l9  CheckBox Caption "Septiembre"
      @ 19,5 Get l10 CheckBox Caption "Octubre"
      @ 20,5 Get l11 CheckBox Caption "Noviembre"
      @ 21,5 Get l12 CheckBox Caption "Diciembre"
      Read
      if LastKey()==27
         Loop
      endif
      //Mes
      if l1
         aAdd(aPeriodo,{1,1})
      endif
      if l2
         aAdd(aPeriodo,{2,2})
      endif
      if l3
         aAdd(aPeriodo,{3,3})
      endif
      if l4
         aAdd(aPeriodo,{4,4})
      endif
      if l5
         aAdd(aPeriodo,{5,5})
      endif
      if l6
         aAdd(aPeriodo,{6,6})
      endif
      if l7
         aAdd(aPeriodo,{7,7})
      endif
      if l8
         aAdd(aPeriodo,{8,8})
      endif
      if l9
         aAdd(aPeriodo,{9,9})
      endif
      if l10
         aAdd(aPeriodo,{10,10})
      endif
      if l11
         aAdd(aPeriodo,{11,11})
      endif
      if l12
         aAdd(aPeriodo,{12,12})
      endif
      if l1
         aAdd(sPeriodo,"ENE")
      endif
      if l2
         aAdd(sPeriodo,"FEB")
      endif
      if l3
         aAdd(sPeriodo,"MAR")
      endif
      if l4
         aAdd(sPeriodo,"ABR")
      endif
      if l5
         aAdd(sPeriodo,"MAY")
      endif
      if l6
         aAdd(sPeriodo,"JUN")
      endif
      if l7
         aAdd(sPeriodo,"JUL")
      endif
      if l8
         aAdd(sPeriodo,"AGO")
      endif
      if l9
         aAdd(sPeriodo,"SEP")
      endif
      if l10
         aAdd(sPeriodo,"OCT")
      endif
      if l11
         aAdd(sPeriodo,"NOV")
      endif
      if l12
         aAdd(sPeriodo,"DIC")
      endif
   endcase
   exit
enddo

restore Screen From Scr
Return




Procedure SelSerieMes(aSeries,aPeriodo,sPeriodo,xPeriodo)
Local xMes1:= "     "
Local xMes2:= "     "
Local xMes3:= "     "
Local xMes4:= "     "
Local i
Local scr:= saveScreen()
While .t.
   cls
   xPeriodo:= 0
   aSeries:= {}
   aPeriodo:= {}
   sPeriodo:= {}
   //Mes
   xMes1:= "       "
   xMes2:= "       "
   xMes3:= "       "
   xMes4:= "       "
   @ 5,5 Say "Mes 1:" get xMes1 Picture "99/9999"
   @ 6,5 Say "Mes 2:" get xMes2 Picture "99/9999"
   @ 7,5 Say "Mes 3:" get xMes3 Picture "99/9999"
   @ 8,5 Say "Mes 4:" get xMes4 Picture "99/9999"
   read
   if lastkey()==27
      exit
   endif

   xMes1:= ctod('01/'+xMes1)
   xMes2:= ctod('01/'+xMes2)
   xMes3:= ctod('01/'+xMes3)
   xMes4:= ctod('01/'+xMes4)

   if !empty(xMes1)
      aAdd(aSeries,strtran(str(month(xMes1),2)+"_"+str(year(xMes1),4)," ","0"))
   endif
   if !empty(xMes2)
      aAdd(aSeries,strtran(str(month(xMes2),2)+"_"+str(year(xMes2),4)," ","0"))
   endif
   if !empty(xMes3)
      aAdd(aSeries,strtran(str(month(xMes3),2)+"_"+str(year(xMes3),4)," ","0"))
   endif
   if !empty(xMes4)
      aAdd(aSeries,strtran(str(month(xMes4),2)+"_"+str(year(xMes4),4)," ","0"))
   endif
   if len(aSeries)==0
      Loop
   endif

   xperiodo:= confirm("Agrupacion:",{"Mes",;
                                     "Quincena",;
                                     "Decena",;
                                     "Semana",;
                                     "Dia"})
   do case
   case xperiodo==1
      //Mes
      aAdd(aPeriodo,{1,31})
      aAdd(sPeriodo,"MES")
   case xperiodo==2
      //Quincena
      l1 := .t.
      l2 := .t.

      @ 10,5 Get l1  CheckBox Caption "1§Quincena"
      @ 11,5 Get l2  CheckBox Caption "2§Quincena"
      Read
      if LastKey()==27
         Loop
      endif
      if l1
         aAdd(aPeriodo,{1,15})
      endif
      if l2
         aAdd(aPeriodo,{16,31})
      endif
      if l1
         aAdd(sPeriodo,"1§QUIN.")
      endif
      if l2
         aAdd(sPeriodo,"2§QUIN.")
      endif
   case xperiodo==3
      //Decena
      l1 := .t.
      l2 := .t.
      l3 := .t.

      @ 10,5 Get l1  CheckBox Caption "1§Decena"
      @ 11,5 Get l2  CheckBox Caption "2§Decena"
      @ 12,5 Get l3  CheckBox Caption "3§Decena"
      Read
      if LastKey()==27
         Loop
      endif
      if l1
         aAdd(aPeriodo,{1,10})
      endif
      if l2
         aAdd(aPeriodo,{11,20})
      endif
      if l3
         aAdd(aPeriodo,{21,31})
      endif
      if l1
         aAdd(sPeriodo,"1§DEC.")
      endif
      if l2
         aAdd(sPeriodo,"2§DEC.")
      endif
      if l3
         aAdd(sPeriodo,"3§DEC.")
      endif
   case xperiodo==4
      //Semana
      l1 := .t.
      l2 := .t.
      l3 := .t.
      l4 := .t.

      @ 10,5 Get l1  CheckBox Caption "1§Semana"
      @ 11,5 Get l2  CheckBox Caption "2§Semana"
      @ 12,5 Get l3  CheckBox Caption "3§Semana"
      @ 13,5 Get l4  CheckBox Caption "4§Semana"
      Read
      if LastKey()==27
         Loop
      endif
      if l1
         aAdd(aPeriodo,{1,7})
      endif
      if l2
         aAdd(aPeriodo,{8,14})
      endif
      if l3
         aAdd(aPeriodo,{15,21})
      endif
      if l4
         aAdd(aPeriodo,{22,31})
      endif
      if l1
         aAdd(sPeriodo,"1§SEM.")
      endif
      if l2
         aAdd(sPeriodo,"2§SEM.")
      endif
      if l3
         aAdd(sPeriodo,"3§SEM.")
      endif
      if l4
         aAdd(sPeriodo,"4§SEM.")
      endif
   case xperiodo==5
      //diario
      For i:= 1 to 31
         aAdd(aPeriodo,{i,i})
         aAdd(sPeriodo,"DIA"+StrTran(Str(i,2)," ","0"))
      EndFor
   endcase
   exit
enddo

restore Screen From Scr
Return

Procedure ProySaldos()
Local scr:= saveScreen()
while .t.
   cls
   xFec1:= xFec2:= "  /    "
   xDM:= " "
   @ 15,5 Say "Fecha desde:" Get xFec1 Picture "99/9999" valid !empty(ctod("01/"+xFec1))
   @ 16,5 Say "      hasta:" Get xFec2 Picture "99/9999" valid ctod("01/"+xFec2)>=ctod("01/"+xFec1)
   Read
   if lastkey()==27
      exit
   endif
   aStru:= {}
   aAdd(aStru,{"CODIGO","C",3,0})
   aAdd(aStru,{"SALINI","N",12,2})
   fin:= .f.
   vFec1:= ctod("01/"+xFec1)
   vFec2:= lstday(ctod("01/"+xFec2))
   Fec:= ctod("01/"+xFec1)
   While Fec<=ctod("01/"+xFec2)
      i:= Left(TMes(Fec),3)+str(year(Fec),4)
      aAdd(aStru,{i,"N",12,2})
      incmonth(Fec,1)
   enddo
   ferase("grdata.dbf")
   dbCreate("grdata.dbf",aStru)
   nuse("grdata",,.f.,.t.)
   index on CODIGO to grdata1
   grdata->(ndbAppend())
   grdata->codigo:= "ACT"
   grdata->(ndbAppend())
   grdata->codigo:= "EXJ"
   grdata->(ndbAppend())
   grdata->codigo:= "JUD"
   cta_cte->(dbSetOrder(1))
   caj_cred->(dbSetOrder(1))
   mae_cred->(dbSetOrder(3))
   mae_cred->(dbGoTop())
   While mae_cred->(!Eof())
      if mae_cred->propio$"S "
         xsaldo:= 0
         xjud:= caj_cred->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
         if caj_cred->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
            xsaldo:= 0
            xmodo:= "ACT"
            grdata->(dbSeek("ACT",.f.))
            cta_cte->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
            While cta_cte->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nrocred)))
               if cta_cte->fecalt < caj_cred->fecha
                  xsaldo+= cta_cte->(debe-haber)
                  //es un mov. en activos
                  do case
                  case cta_cte->fecalt<vFec1
                     //es un saldo inicial
                     grData->salini+= cta_cte->(debe-haber)
                  case cta_cte->fecalt>vFec2
                     //es posterior
                  otherwise
                     //es en el medio
                     i:= Left(TMes(cta_cte->fecalt),3)+str(year(cta_cte->fecalt),4)
                     xcant:= grdata->(fieldget(fieldpos(i)))+cta_cte->(debe-haber)
                     grdata->(fieldput(fieldpos(i),xcant))
                  endcase
               endif
               cta_cte->(dbSkip())
            enddo
            do case
            case caj_cred->fecha<vFec1
               //es un saldo inicial
               grData->salini-= xsaldo
            case caj_cred->fecha>vFec2
               //es posterior
            otherwise
               //es en el medio
               i:= Left(TMes(caj_cred->fecha),3)+str(year(caj_cred->fecha),4)
               xcant:= grdata->(fieldget(fieldpos(i)))-xsaldo
               grdata->(fieldput(fieldpos(i),xcant))
            endcase

            xsaldo:= 0
            xmodo:= "EXJ"
            grdata->(dbSeek("EXJ",.f.))
            cta_cte->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
            While cta_cte->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nrocred)))
               if cta_cte->fecalt >= caj_cred->fecha .and. if(empty(caj_cred->fec2),.t.,cta_cte->fecalt < caj_cred->fec2)
                  xsaldo+= cta_cte->(debe-haber)
                  //es un mov. en activos
                  do case
                  case cta_cte->fecalt<vFec1
                     //es un saldo inicial
                     grData->salini+= cta_cte->(debe-haber)
                  case cta_cte->fecalt>vFec2
                     //es posterior
                  otherwise
                     //es en el medio
                     i:= Left(TMes(cta_cte->fecalt),3)+str(year(cta_cte->fecalt),4)
                     xcant:= grdata->(fieldget(fieldpos(i)))+cta_cte->(debe-haber)
                     grdata->(fieldput(fieldpos(i),xcant))
                  endcase
               endif
               cta_cte->(dbSkip())
            enddo
            do case
            case caj_cred->fecha<vFec1
               //es un saldo inicial
               grData->salini-= xsaldo
            case caj_cred->fecha>vFec2
               //es posterior
            otherwise
               //es en el medio
               i:= Left(TMes(caj_cred->fecha),3)+str(year(caj_cred->fecha),4)
               xcant:= grdata->(fieldget(fieldpos(i)))-xsaldo
               grdata->(fieldput(fieldpos(i),xcant))
            endcase

         else
            xsaldo:= 0
            xmodo:= "ACT"
            grdata->(dbSeek("ACT",.f.))
            cta_cte->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
            While cta_cte->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nrocred)))
               do case
               case cta_cte->fecalt<vFec1
                  //es un saldo inicial
                  grData->salini+= cta_cte->(debe-haber)
               case cta_cte->fecalt>vFec2
                  //es posterior
               otherwise
                  //es en el medio
                  i:= Left(TMes(cta_cte->fecalt),3)+str(year(cta_cte->fecalt),4)
                  xcant:= grdata->(fieldget(fieldpos(i)))+cta_cte->(debe-haber)
                  grdata->(fieldput(fieldpos(i),xcant))
               endcase
               cta_cte->(dbSkip())
            enddo
         endif
      endif
      mae_cred->(dbSkip())
      work()
   enddo
   grdata->(nuse())
   exit
enddo
restore Screen From scr
Return

Procedure grRenov()
Local scr:= saveScreen()
while .t.
   cls
   xmodo:= " "
   xLinea:= Space(5)
   xFec1:= xFec2:= ctod('')
   @ 14,5 Say "Fecha desde:" Get xFec1 valid !empty(xFec1)
   @ 15,5 Say "      hasta:" Get xFec2 valid xFec2>=xFec1
   Read
   if lastkey()==27
      exit
   endif
   pBloq:= {|| .t.}
   aStru:= {}
   aAdd(aStru,{"CODIGO","C",5,0})
   aAdd(aStru,{"NVO","N",5,0})
   aAdd(aStru,{"REN","N",5,0})
   aAdd(aStru,{"ANT","N",5,0})
   ferase("grdata.dbf")
   dbCreate("grdata.dbf",aStru)
   nuse("grdata",,.f.,.t.)
   index on CODIGO to grdata1
   mae_Cred->(dbSetOrder(4))
   mae_cred->(dbSeek(xFec1,.t.))
   While mae_cred->(!Eof() .and. fecAlta<=xFec2)
      if mae_cred->propio$"S "
         xCod:= mae_Cred->codop
         xMaeLin:= mae_oper->(dbSeek(xcod,.f.))
         xLin:= mae_oper->linea
         if !grdata->(dbSeek(xLin,.f.))
            grdata->(ndbAppend())
            grdata->codigo:= xlin
         endif
         xtpo:= 1
         xrn:= mae_cred->(recno())
         xdni:= mae_Cred->codsolic
         xfcred:= mae_cred->fecalta
         mae_Cred->(dbSetOrder(1))
         mae_cred->(dbSkip(-1))
         if mae_cred->codsolic==xdni
            //es un credito renovado o con antecedentes
            //ver fecha de cancelacion
            xtpo:= 3
            if mae_cred->CUOTADEU<=0
               //CREDITO CANC
               cta_cte->(dbSetOrder(1))
               if cta_cte->(dbSeek(mae_Cred->(CODOP+STR(NROCRED,10)+STR(CUOTAS,2)),.f.,.t.))
                  if cta_cte->fecalt>=xfcred-5 .and. cta_cte->fecalt<=xfcred+5
                     xtpo:= 2
                  endif
               endif
            endif
         else
            //es uno nuevo
            xtpo:= 1
         endif
         mae_Cred->(dbSetOrder(4))
         mae_cred->(dbGoto(xrn))
         do case
         case xtpo==1
            grdata->nvo:= grdata->nvo + 1
         case xtpo==2
            grdata->ren:= grdata->ren + 1
         case xtpo==3
            grdata->ant:= grdata->ant + 1
         endcase
      endif
      mae_cred->(dbSkip())
      work()
   enddo
   grdata->(nuse())
   exit
enddo
restore Screen From scr
Return

Procedure grRotCred()
Local scr:= saveScreen()
while .t.
   cls
   xmodo:= " "
   xLinea:= Space(5)
   xFec1:= xFec2:= ctod('')
   @ 14,5 Say "[C]ant/Ca[p]ital:" Get xmodo Picture "!" valid xmodo$"CP"
   @ 15,5 Say "Fecha desde:" Get xFec1
   @ 16,5 Say "      hasta:" Get xFec2 valid xFec2>=xFec1 when !Empty(xFec1)
   @ 17,5 Say "Linea:" Get xLinea Picture "@!"
   Read
   if lastkey()==27
      exit
   endif
   pBloq:= {|| .t.}
   if !Empty(xFec1)
      pBloq:= {|| mae_cred->fecalta>=xFec1 .and. mae_cred->fecalta<=xFec2}
   endif
   aStru:= {}
   if xmodo=="C"
      aAdd(aStru,{"CODIGO","C",5,0})
   else
      aAdd(aStru,{"CODIGO","C",12,0})
   endif
   For i:= 1 to 21
      aAdd(aStru,{"C"+StrZero(i,2),"N",12,2})
   EndFor
   ferase("grdata.dbf")
   dbCreate("grdata.dbf",aStru)
   nuse("grdata",,.f.,.t.)
   index on CODIGO to grdata1
   mae_Cred->(dbSetOrder(3))
   mae_cred->(dbGoTop())
   While mae_cred->(!Eof())
      xCod:= mae_Cred->codop
      xMaeLin:= mae_oper->(dbSeek(xcod,.f.))
      xLin:= mae_oper->linea
      if !empty(xLinea)
         if xLin<>xLinea
            //saltar a la siguiente linea de creditos
            mae_cred->(dbSeek(xcod,.f.,.t.))
            mae_Cred->(dbSkip())
            Loop
         endif
      endif
      While mae_cred->(!Eof() .and. codop==xcod)
         if mae_cred->propio$"S " .and. eval(pBloq)
            if xmodo=="P"
               xcapi:= mae_cred->capital
               do case
               case xcapi<=100
                  xcapi:= "  <100"
               case xcapi<=200
                  xcapi:= "  <200"
               case xcapi<=300
                  xcapi:= "  <300"
               case xcapi<=400
                  xcapi:= "  <400"
               case xcapi<=500
                  xcapi:= "  <500"
               case xcapi<=600
                  xcapi:= "  <600"
               case xcapi<=800
                  xcapi:= "  <800"
               case xcapi<=1000
                  xcapi:= " <1000"
               case xcapi<=1200
                  xcapi:= " <1200"
               case xcapi<=1500
                  xcapi:= " <1500"
               case xcapi<=2000
                  xcapi:= " <2000"
               case xcapi<=2500
                  xcapi:= " <2500"
               case xcapi<=3000
                  xcapi:= " <3000"
               case xcapi<=6000
                  xcapi:= " <6000"
               case xcapi<=9000
                  xcapi:= " <9000"
               case xcapi<=12000
                  xcapi:= "<12000"
               case xcapi<=15000
                  xcapi:= "<15000"
               case xcapi<=20000
                  xcapi:= "<20000"
               case xcapi<=30000
                  xcapi:= "<30000"
               case xcapi<=40000
                  xcapi:= "<40000"
               case xcapi<=50000
                  xcapi:= "<50000"
               otherwise
                  xcapi:= ">50000"
               endcase
               if !grdata->(dbSeek(xLin+xcapi,.f.))
                  grdata->(ndbAppend())
                  grdata->codigo:= xlin+xcapi
               endif
            else
               if !grdata->(dbSeek(xLin,.f.))
                  grdata->(ndbAppend())
                  grdata->codigo:= xlin
               endif
            endif
            if mae_Cred->cuotas>21
               xcta:= 21
            else
               xcta:= mae_Cred->cuotas
            endif
            xcant:= grdata->(fieldget(fieldpos("C"+strZero(xcta,2))))+1
            grdata->(fieldput(fieldpos("C"+strZero(xcta,2)),xcant))
         endif
         mae_cred->(dbSkip())
         work()
      EndDo
   enddo
   grdata->(nuse())
   exit
enddo
restore Screen From scr
Return

Procedure grCanMoraCred()
Local scr:= saveScreen()
while .t.
   cls
   lAct:= .t.
   lExJ:= .t.
   lJud:= .t.
   xFec1:= xFec2:= ctod('')
   vFec1:= vFec2:= "  /    "
   xSuc:= 0
   xMoraTope:= 5
   xModo:= " "
   xTC:= " "
   @ 10,5 Get lAct  CheckBox Caption "Activos"
   @ 11,5 Get lExJ  CheckBox Caption "ExtraJudicial"
   @ 12,5 Get lJud  CheckBox Caption "Judicial"
   @ 13,5 Say "Mora Tope:" Get xMoraTope Picture "99" valid xMoraTope>=0
   @ 14,5 Say "[S]aldo/[C]ant:" Get xModo Picture "!" valid xModo$"SC"
   @ 15,5 Say "Fecha desde:" Get xFec1
   @ 16,5 Say "      hasta:" Get xFec2 valid xFec2>=xFec1 when !Empty(xFec1)
   @ 17,5 Say "   Sucursal:" Get xSuc Picture "99"
   @ 18,5 Say "Clientes: [N]uevos,[A]nterior,[T]odos" Get xTC Picture "!" valid xTC$"ANT"
   Read
   if lastkey()==27
      exit
   endif
   pBloq:= {|| .t.}
   vBloq:= {|| .t.}
   if !Empty(xFec1)
      pBloq:= {|| mae_cred->fecalta>=xFec1 .and. mae_cred->fecalta<=xFec2}
   endif
   xlen:= 1
   if xMoraTope>9
      xlen:= 2
   endif
   aStru:= {}
   if xmodo=="S"
      aAdd(aStru,{"CODIGO","C",5,0})
      aAdd(aStru,{"FACTUR","N",12,2})
      aAdd(aStru,{"SALDO ","N",12,2})
   else
      aAdd(aStru,{"CODIGO","C",5,0})
   endif
   For i:= 0 to xMoraTope
      aAdd(aStru,{"M"+StrZero(i,xlen),"N",12,2})
   EndFor
   ferase("grdata.dbf")
   dbCreate("grdata.dbf",aStru)
   nuse("grdata",,.f.,.t.)
   index on CODIGO to grdata1
   mae_Cred->(dbSetOrder(3))
   mae_cred->(dbGoTop())
   While mae_cred->(!Eof())
      xCod:= mae_Cred->codop
      xMaeLin:= mae_oper->(dbSeek(xcod,.f.))
      if xsuc>0
         if mae_oper->sucursal<>xsuc
            mae_oper->(dbskip())
            if mae_oper->(eof())
               exit
            else
               mae_cred->(dbSeek(mae_oper->codop,.t.))
               Loop
            endif
         endif
      endif
      xLin:= mae_oper->linea
      if grdata->(dbSeek(xLin,.f.))
         grdata->(nrlock())
         xapp:= .f.
      else
         xapp:= .t.
      endif
      While mae_cred->(!Eof() .and. codop==xcod)
         if mae_cred->propio$"S " .and. eval(pBloq)
            xStatus:= "A"
            if CAJ_Cred->(dbSeek(mae_cred->codop+Str(mae_cred->nrocred),.f.))
               if caj_cred->abogado==4 .or. caj_cred->abogado==0 .or. caj_cred->abogado==5
                  xok:= lExJ
                  xStatus:= "E"
               else
                  xOk:= lJud
                  xStatus:= "J"
               endif
            else
               xok:= lAct
               xStatus:= "A"
            endif
            if xok
               //ver si es una renovacion
               if xTC<>"T"
                   //ver si es un cliente viejo
                  escli:= .f.
                  xregcred:= mae_cred->(recno())
                  mae_cred->(dbsetorder(1))
                  auxdni:= mae_cred->codsolic
                  if mae_cred->(dbseek(auxdni,.f.))
                     if mae_cred->(recno())<xregcred
                        escli:= .t.
                     endif
                  endif
                  mae_cred->(dbsetorder(2))
                  if mae_cred->(dbseek(auxdni,.f.))
                     if mae_cred->(recno())<xregcred
                        escli:= .t.
                     endif
                  endif
                  mae_cred->(dbsetorder(3))
                  mae_cred->(dbgoto(xregcred))
                  if xTC=="N"
                     xok:= !escli
                  else
                     xok:= escli
                  endif
               endif
            endif
            if xok
               xmora:= getMora()
            endif
            if xok
               if xmora>xMoraTope
                  xMora:= xMoraTope
               endif
               if xmodo=="S"
                  //sumar solo el saldo vencido
                  xvto:= mae_cred->fecvto
                  xsaldo:= 0
                  xfactu:= 0
                  For i:= 1 to mae_cred->cuotas
                     if xvto<=date()
                        cta_cte->(ordSetFocus(1))
                        cta_cte->(dbSeek(mae_cred->(codop+str(nrocred))+Str(i,2),.f.))
                        While cta_cte->(!eof()) .and. cta_cte->(codop+str(nrocred))==mae_cred->(codop+str(nrocred)) .and. cta_cte->cuota==i
                           xsaldo+=  cta_cte->debe
                           xsaldo-= cta_cte->haber
                           cta_cte->(dbSkip())
                        EndDo
                        xsaldo+=Mae_cred->impCuota
                        xfactu+=Mae_cred->impCuota
                     else
                        exit
                     endif
                     xvto:= incmonth(xvto,1)
                  EndFor
                  xok:= .t.
               else
                  xok:= .t.
               endif
               if xok
                  if xapp
                     grdata->(ndbAppend())
                     grdata->codigo:= xlin
                     xapp:= .f.
                  endif
                  if xmodo=="S"
                     grdata->factur+= xfactu
                     grdata->saldo+= xsaldo
                     xcant:= grdata->(fieldget(fieldpos("M"+strZero(xmora,xlen))))+xsaldo
                     grdata->(fieldput(fieldpos("M"+strZero(xmora,xlen)),xcant))
                  else
                     xcant:= grdata->(fieldget(fieldpos("M"+strZero(xmora,xlen))))+1
                     grdata->(fieldput(fieldpos("M"+strZero(xmora,xlen)),xcant))
                  endif
               endif
            endif
         endif
         mae_cred->(dbSkip())
         work()
      EndDo
   enddo
   grdata->(nuse())
   exit
enddo
restore Screen From scr
Return

******************
Function GetMora()
local rta:= 0
f:= date()
if CuotaAdeu(mae_Cred->Cuotas) .and. VencimCuot(PrimCuotAdeu())<f
   rta:= (year(f)-year(VencimCuot(PrimCuotAdeu())))*12+(month(f)-month(VencimCuot(PrimCuotAdeu())))
   if day(VencimCuot(1))<day(f)
      rta++
   endif
endif
Return int(rta)

****************
Function VencimCuot(x)
local rta:= incmonth(Mae_Cred->fecvto,x-1)
if vtocred->(cmpreturn(date(),,2,.f.))
   if rta==vtocred->vtocred
      rta:= vtocred->nuevto
   endif
endif
Return rta

****************
Function PrimCuotAdeu()
Return int(Mae_Cred->(cuotas-cuotAdeu+1))

****************
Function CuotaAdeu(x)
Return PrimCuotAdeu()<=x

Function en_AJC(cod,cre)
Return CAJ_Cred->(cmpReturn(COD+STR(CRE,10),,1,.f.))


function cuadro_anual()
   local scr:= saveScreen(),cod:= '   ',ano1:=ano2:= year(date())
   local hoja:= 1,K
   private datan:={},mv:={0,0,0},contar:=0
   xxmodo:= confirm("Porcentaje Pendiente Sobre",{"por linea de creditos","el total"})
   if xxmodo==0
      return
   endif
   anores:=0
   aStru:= {}
   aAdd(aStru,{"CODOP","C",5,0})
   aAdd(aStru,{"MES","N",2,0})
   aAdd(aStru,{"ANO","N",4,0})
   aAdd(aStru,{"ACOBRAR","N",12,2})
   aAdd(aStru,{"COBROCUOTA","N",12,2})
   aAdd(aStru,{"COBROLEGAL","N",12,2})
   aAdd(aStru,{"TRASPASADO","N",12,2})
   aAdd(aStru,{"PENDIENTE" ,"N",12,2})
   aAdd(aStru,{"PORCPEND"  ,"N",12,4})
   aAdd(aStru,{"PORCPEND2" ,"N",12,4})
   tmp:= getnomdbfaux("EST",".DBF")
   dbCreate(tmp,aStru)
   nUse(tmp,{},.f.,.t.,,"estadist")
   index on codop+Str(ano)+Str(mes) to (left(tmp,8))
   //listado para todos los codigos
   impupago->(ordSetFocus(1))
   mae_cred->(dbSetOrder(3))
   mae_Cred->(dbgoTop())
   While mae_Cred->(!Eof())
      if !(mae_cred->Propio$NOPROPIO)
         mae_oper->(dbSeek(mae_cred->codop,.f.))
         xLin:= mae_oper->linea
         xCred:= mae_Cred->(Codop+Str(nroCred))
         mesvto:= month(mae_cred->fecvto)
         anovto:= year(mae_Cred->fecvto)
         aVto:= {}
         For i:= 1 to mae_cred->Cuotas
             if !estadist->(dbSeek(xlin+Str(anovto,4)+Str(mesvto,2),.f.))
                estadist->(dbAppend())
                Replace estadist->codop with xlin
                Replace estadist->mes with mesvto
                Replace estadist->ano with anovto
             endif
             Replace estadist->acobrar with estadist->acobrar+mae_Cred->ImpCuota
             if !Empty(mae_Cred->cancelado)
                Replace estadist->COBROCUOTA with estadist->COBROCUOTA+mae_Cred->ImpCuota
             endif
             aAdd(aVto,{anovto,mesvto})
             mesvto++
             if mesvto>12
                mesvto:= 1
                anovto++
             endif
             Work()
         EndFor
         if Empty(mae_Cred->cancelado)
            xtotcob:= 0
            ImpuPago->(dbSeek(xCred,.f.))
            While impupago->(!Eof() .and. xCred == Codop+Str(nroCred))
               XCuota:= ImpuPago->Cuota
               if Rangos(xCuota,1,Len(aVto))
                  xCobro:= 0
                  xCobroLeg:= 0
                  While ImpuPago->(!Eof() .and. xCred == Codop+Str(nroCred) .and. Cuota=xCuota)
                     If "3-"$impupago->recibo
                        //cobro en legales
                        xCobroleg+= ImpuPago->(Capital+Interes)
                     else
                        //cobro en cartera activa
                        xCobro+= ImpuPago->(Capital+Interes)
                        xtotCob+= ImpuPago->(Capital+Interes)
                     endif
                     Work()
                     ImpuPago->(dbSkip())
                  EndDo
                  if !estadist->(dbSeek(xlin+Str(aVto[xCuota,1],4)+Str(aVto[xCuota,2],2),.f.))
                     Error(xCred)
                  else
                     Replace estadist->COBROCUOTA with estadist->COBROCUOTA+xCobro
                     Replace estadist->COBROLEGAL with estadist->COBROLEGAL+xCobroleg
                  EndIf
               Else
                  Work()
                  ImpuPago->(dbSkip())
               EndIf
            EndDo
            //si el credito esta en legales
            //hay que actualizar todo lo que no se cobro en cartera activa como pasado a legales
            if caj_cred->(dbSeek(xcred,.f.))
               /*
               desde la ultima cuota hacia atras ir poniendo como traspasado el capital+interes adeudado
               (mae_cred->montocuota*totcuotas)-xtotcob es el total adeudado en cartera activa
               */
               xtotAdeu:= mae_cred->(impcuota*cuotas)-xtotcob
               if xtotAdeu>0
                  For i:= mae_Cred->cuotas to 1 step -1
                     if xtotAdeu > mae_cred->impcuota
                        xtrascta:= mae_cred->impcuota
                        xtotAdeu-= xtrascta
                        if !estadist->(dbSeek(xlin+Str(aVto[i,1],4)+Str(aVto[i,2],2),.f.))
                           Error(xCred)
                        else
                           Replace estadist->TRASPASADO with estadist->TRASPASADO+xTrasCta
                        EndIf
                     else
                        xtrascta:= xtotAdeu
                        xtotAdeu:= 0
                        if !estadist->(dbSeek(xlin+Str(aVto[i,1],4)+Str(aVto[i,2],2),.f.))
                           Error(xCred)
                        else
                           Replace estadist->TRASPASADO with estadist->TRASPASADO+xTrasCta
                        EndIf
                        exit
                     endif
                  EndFor
               endif
            endif
         EndIf
      else
         Work()
      EndIf
      mae_cred->(dbSkip())
   EndDo
   xperifin:= Str(year(date()),4)+Str(month(date()),2)
   select estadist
   replace all pendiente with acobrar - (cobrocuota + cobrolegal)
   replace all porcpend  with (pendiente*100/acobrar)
   index on Str(ano)+Str(mes)+CodOp to (left(tmp,8)) for pendiente<>0
   dbGoTop()
   while !Eof()
      xano:= ano
      xmes:= mes
      xrn:= recno()
      totacobrar:= 0
      while !Eof() .and. ano==xano .and. mes==xmes
         totacobrar+= acobrar
         dbskip()
      enddo
      dbGoTo(xrn)
      while !Eof() .and. ano==xano .and. mes==xmes
         replace porcpend2 with (pendiente*100/totacobrar)
         dbskip()
      enddo
   enddo
   index on CodOp+Str(ano)+Str(mes) to (left(tmp,8)) for pendiente<>0 .and. Str(ano)+Str(mes)<=xperifin
   aStru:= {}
   aAdd(aStru,{"PERI"  ,"C", 7,0})
   dbGoTop()
   While !Eof()
      xcod:= CODOP
      aAdd(aStru,{xcod,"N",12,4})
      while !Eof() .and. codop==xcod
         dbskip()
      enddo
   enddo
   dbCreate("GRDATA.DBF",aStru)
   nUse("GRDATA",{},.f.,.t.)
   select estadist
   index on Str(ano)+Str(mes)+CodOp to (left(tmp,8)) for pendiente<>0 .and. Str(ano)+Str(mes)<=xperifin
   dbGoTop()
   While !Eof()
      xperi:= Str(mes)+"/"+Str(ano)
      grdata->(ndbAppend())
      grdata->peri:= Str(mes)+"/"+Right(Str(ano),2)
      while !Eof() .and. xperi == Str(mes)+"/"+Str(ano)
         xpos:= aScan(aStru,{|x| x[1]==codop })
         if xxmodo==1
            grdata->(FIELDPUT(xpos,estadist->porcpend))
         else
            grdata->(FIELDPUT(xpos,estadist->porcpend2))
         endif
         dbskip()
      enddo
   enddo
   close data
   ferase(tmp)
   ferase(left(tmp,8)+".NTX")
restore screen from scr
return nil


Procedure grPunitorios()
xfec1:= xfec2:= date()
while .t.
   aStru:= {}
   aAdd(aStru,{"LINEA" ,"C", 7,0})
   aAdd(aStru,{"CTA01"  ,"N",12,2})
   aAdd(aStru,{"CTA02"  ,"N",12,2})
   aAdd(aStru,{"CTA03"  ,"N",12,2})
   aAdd(aStru,{"CTA04"  ,"N",12,2})
   aAdd(aStru,{"CTA05"  ,"N",12,2})
   aAdd(aStru,{"CTA06"  ,"N",12,2})
   aAdd(aStru,{"CTA07"  ,"N",12,2})
   aAdd(aStru,{"CTA08"  ,"N",12,2})
   aAdd(aStru,{"CTA09"  ,"N",12,2})
   aAdd(aStru,{"CTA10"  ,"N",12,2})
   aAdd(aStru,{"CTA11"  ,"N",12,2})
   aAdd(aStru,{"CTA12"  ,"N",12,2})
   aAdd(aStru,{"CTA13"  ,"N",12,2})
   aAdd(aStru,{"CTA14"  ,"N",12,2})
   aAdd(aStru,{"CTA15"  ,"N",12,2})
   aAdd(aStru,{"CTA16"  ,"N",12,2})
   ferase("grdata.dbf")
   dbCreate("grdata.dbf",aStru)
   nuse("grdata",,.f.,.t.)
   index on LINEA to grdata1
   aTotales:= {}
   cta_cte->(dbSetOrder(1))
   mae_Cred->(dbSetOrder(3))
   mae_cred->(dbGoTop())
   While mae_cred->(!eof())
      xcod:= mae_cred->codop
      mae_oper->(dbSeek(xcod,.f.))
      xLin:= mae_oper->linea
      While mae_cred->(!eof() .and. codop==xcod)
         if !(mae_cred->Propio$NOPROPIO)
            xcuota:= mae_cred->cuotas
            if xcuota>15
               xcuota:= 16
            endif
            xLinea:= xLin+str(xcuota,2)
            aDatos:= {}
            cta_cte->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
            while cta_cte->(!Eof() .and. codop+str(nrocred) == mae_cred->(codop+str(nrocred)))
               if cta_cte->codint == 3
                  xcta:= cta_cte->cuota
                  if xcta>15
                     xcta:= 16
                  endif
                  xpos:= aScan(aDatos,{|x| x[1]==xcta})
                  if xpos==0
                     aAdd(aDatos,{xcta,cta_cte->(debe-haber),0})
                  else
                     aDatos[xpos,2]+= cta_cte->(debe-haber)
                  endif
               endif
               if cta_cte->codint == 2
                  xcta:= cta_cte->cuota
                  if xcta>15
                     xcta:= 16
                  endif
                  xpos:= aScan(aDatos,{|x| x[1]==xcta})
                  if xpos==0
                     aAdd(aDatos,{xcta,0,cta_cte->(haber-debe)})
                  else
                     aDatos[xpos,3]+= cta_cte->(haber-debe)
                  endif
               endif
               cta_cte->(dbSkip())
            enddo
            For xpos:= 1 to len(aDatos)
               xp:= aScan(aTotales,{|x| x[1]==xlinea})
               if xp==0
                  aAdd(aTotales,{xlinea,{0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0},{0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0}})
                  xp:= Len(aTotales)
               endif
               aTotales[xp,2,xpos]+= aDatos[xpos,2]
               aTotales[xp,3,xpos]+= aDatos[xpos,3]
            endfor
         endif
         mae_cred->(dbSkip())
         work()
      enddo
   enddo
   For xpos:= 1 to len(aTotales)
      xlinea:= aTotales[xpos,1]
      if !grdata->(dbSeek(xLinea,.f.))
         grdata->(ndbAppend())
         grdata->linea := xLinea
      endif
      For xp:= 1 to len(aTotales[xpos,2])
         xtot:= 100*aTotales[xpos,2,xp]/aTotales[xpos,3,xp]
         grdata->(fieldput(fieldpos("cta"+strzero(xp,2)),xTot))
      EndFor
   endfor
   grdata->(nuse())
   exit
enddo
Return

Procedure grComo()
   aKnow:= {{"TV      ",1},;
            {"DIARIO  ",2},;
            {"DIA.BOL.",11},;
            {"RADIO   ",3},;
            {"CARTA   ",4},;
            {"AMIGO   ",5},;
            {"PROMOTOR",6},;
            {"INTERNET",7},;
            {"VIDRIERA",8},;
            {"COMERCIO",10},;
            {"OTROS   ",9}}
   xfec1:= xfec2:= date()
   @ 1,1 Say "Fecha desde:" Get xfec1
   @ 2,1 Say "      hasta:" Get xfec2
   read
   if lastkey()==27
      return
   endif
   aStru:= {}
   aAdd(aStru,{"COMO","C",8,0})
   aAdd(aStru,{"CANT","N",10,0})
   ferase("grdata.dbf")
   dbCreate("grdata.dbf",aStru)
   nuse("grdata",,.f.,.t.)
   For i:= 1 to len(aKnow)
      grdata->(ndbAppend())
      grdata->como:= aKnow[i,1]
   EndFor
   index on como to grdata1
   select mae_Cli
   tmpntx:= getnomdbfaux("CLI",".NTX")
   index on conocio to (tmpntx) for !empty(conocio) .and. alta>=xfec1 .and. alta<=xfec2
   mae_cli->(dbGoTop())
   while mae_cli->(!Eof())
       xpos:= ascan(aKnow,{|x| x[2]==mae_cli->conocio})
       if xpos==0
          xcomo:= "OTROS   "
       else
          xcomo:= aKnow[xpos,1]
       endif
       if grdata->(dbSeek(xcomo,.f.))
          grdata->cant := grdata->cant + 1
       endif
       mae_Cli->(dbSkip())
   enddo
   grdata->(nuse())
Return

