#include "print.ch"
#include "inkey.ch"

Function CuadroCred()
local scr:= saveScreen(),op,h
local btarj:= {|| !PROPIO$NOPROPIO}
xfec1:= xfec2:= myDate()
aRegistros:= {}
xAbogado:= 0
xCance:= " "
xIncob:= " "
xJudic:= " "
xCedid:= " "
While .t.
	h:=1
	xPG:= " "     
	xmontocanc1:=  -999999.99
	xmontocanc2:=  9999999.99
	xFPag:= myDate()
	xFPagd:= ctod("")
	xNRP:= ctod("")
	nRecu(10,10,23,70)
	@ 11,11 Say "Fecha Desde:" Color nGetColor(6) get xfec1 valid !Empty(xfec1)
	@ 12,11 Say "Fecha Hasta:" Color nGetColor(6) get xfec2 valid xFec2>=xfec1
	@ 13,11 Say "Abogado(999-Todos):" Color nGetColor(6) get xAbogado Picture "999" valid {|| xx:= if(xAbogado==999,.t.,AyuAbogado(@xAbogado)),Say(if(xAbogado==999,'Todos                           ',abogado->nombre)),xx }
	Read
	if lastkey()==27
		exit
	endif
	aRegistros:= {}
	rabog:= 0
	xdeudaini:= 0
	xtscc:= 0
	xpanti:= 0
	xganti:= 0
	xpagospos:= 0
	xGastospos:= 0
	sst1:= sst2:= sst3:= 0
	xletra:= 18
	xCedidos:= 0
	xNoCedidos:= 0
	xCantCred:= 0
	cCancela:= nCancela:= 0
	cIncob:= nIncob:= 0

	aAbog:= {}
	aMontos:= {}

	cta_Cte->(dbSetOrder(1))
	caj_Cred->(dbGoTop())
	While caj_Cred->(!Eof())
		if caj_cred->(eval(btarj)) .and. !"^"+str(caj_cred->abogado,2)+"^"$"^ 0^ 4^ 5^ 6^30^"
			//solo creditos en abogado
			//ver si estuvo en este abogado y se lo di a otro
			_ok:= .f.
			auxfecha:= ctod("")
			aboant:= nil
			abonue:= nil
			cedidoa:= nil
			fechacedido:= nil
			cam_abo->(dbSetOrder(2))
			if cam_abo->(dbSeek(caj_cred->(codop+str(nrocred)),.f.))
				while cam_abo->(!eof() .and. caj_cred->(codop+str(nrocred))==codop+str(nrocred))
					if rangos(cam_abo->fecha,xfec1,xfec2) .and. !"^"+str(cam_abo->abognue,2)+"^"$"^ 0^ 4^ 5^ 6^30^"
						auxfecha:= cam_abo->fecha
						cedidoa:= nil
						aboant:= cam_abo->abogant
						while cam_abo->(!eof() .and. caj_cred->(codop+str(nrocred))==codop+str(nrocred) .and. fecha<=auxfecha+5)
							abonue:= cam_abo->abognue
							cam_abo->(dbskip())
						enddo
						if !"^"+str(abonue,2)+"^"$"^ 0^ 4^ 5^ 6^30^"
							if caj_Cred->abogado<>abonue
								cedidoa:= caj_Cred->abogado
								while cam_abo->(!eof() .and. caj_cred->(codop+str(nrocred))==codop+str(nrocred))
									if cam_abo->abognue==cedidoa
										fechacedido:= cam_abo->fecha
									endif
									cam_abo->(dbskip())
								enddo
								if empty(fechacedido)
									error("Error de inconsistencia de datos en credito",caj_cred->(codop+str(nrocred)))
								endif
							endif
							exit
						else
							auxfecha:= ctod("")
							abonue:= nil
							aboant:= nil
							//sigue en extrajud
						endif
					else
						cam_abo->(dbskip())
					endif
				enddo
				if abonue<>nil
					if xabogado==999
						_ok:= .t.
					else
						_ok:= abonue==xabogado
					endif
				else
					_ok:= .f. //este credito no paso a un abogado en este periodo
				endif
			else
				if rangos(caj_Cred->fec2,xfec1,xfec2)
					auxfecha:= caj_cred->fec2
					aboant:= 0
					abonue:= caj_Cred->abogado
					if xabogado==999
						_ok:= !"^"+str(abonue,2)+"^"$"^ 0^ 4^ 5^ 6^30^"
					else
						_ok:= abonue==xabogado
					endif
				else
					//este credito no paso a un abogado en este periodo
				endif
			endif
			if _ok
				mae_oper->(cmpReturn(Caj_cred->Codop,,1,.f.))
				mae_cred->(cmpReturn(Caj_cred->(Codop+Str(nrocred)),,3,.f.))
				xPrimCuota:= 0
				xDeuda:= DeudaIni(@xPrimCuota)
				xpos:= aScan(aAbog,{|x| x[1]==abonue})
				if xpos==0
					aAdd(aAbog,  {abonue,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0})
					aAdd(aMontos,{abonue,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0})
					xpos:= len(aAbog)
				endif
				aAbog[xpos,2]++
				aMontos[xpos,2]+= xdeuda
				if "^"+str(aboant,2)+"^"$"^ 0^ 4^ 5^ 6^30^"
					//en forma directa
					aAbog[xpos,7]++ 
					aMontos[xpos,7]+= xdeuda
					if cedidoa<>nil .and. fechacedido<>nil
						aAbog[xpos,16]++ 
						aMontos[xpos,16]+= xdeuda
					endif
				else
					//en forma indirecta... antes paso por otro abogado
					aAbog[xpos,3]++
					aMontos[xpos,3]+= xdeuda
					if cedidoa<>nil .and. fechacedido<>nil
						aAbog[xpos,15]++
						aMontos[xpos,15]+= xdeuda
					endif
				endif

				if !(cedidoa<>nil .and. fechacedido<>nil)
					xPagos:= 0
					cta_Cte->(dbSeek(mae_cred->(codop+str(nroCred)),.f.))
					while cta_cte->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)))
						if cta_cte->fecAlt>=auxfecha
							if cta_cte->codint==2
								xPagos+= cta_cte->(haber-debe)
							endif
						endif
						cta_cte->(dbSkip())
					enddo

					if !"^"+str(aboant,2)+"^"$"^ 0^ 4^ 5^ 6^30^"
						//indirecta
						if !empty(caj_Cred->fec3)
							aAbog[xpos,6]++
							aMontos[xpos,6]+= xdeuda
							if !empty(caj_Cred->cancela)
								aAbog[xpos,5]++
								aMontos[xpos,5]+= xdeuda
							endif
						else
							if !empty(caj_Cred->cancela)
								aAbog[xpos,4]++
								aMontos[xpos,4]+= xdeuda
							else
								if xpagos>0
									aAbog[xpos,11]++ 
									aMontos[xpos,11]+= xdeuda
								else
									aAbog[xpos,12]++ 
									aMontos[xpos,12]+= xdeuda
								endif
							endif
						endif
					else
						if !empty(caj_Cred->fec3)
							aAbog[xpos,10]++
							aMontos[xpos,10]+= xdeuda
							if !empty(caj_Cred->cancela)
								aAbog[xpos,9]++
								aMontos[xpos,9]+= xdeuda
							endif
						else
							if !empty(caj_Cred->cancela)
								aAbog[xpos,8]++
								aMontos[xpos,8]+= xdeuda
							else
								if xpagos>0
									aAbog[xpos,13]++ 
									aMontos[xpos,13]+= xdeuda
								else
									aAbog[xpos,14]++ 
									aMontos[xpos,14]+= xdeuda
								endif
							endif
						endif
					endif
				else
					//credito cedido a otro
					//si la fecha de cedido es en el periodo cargarlo a ese abogado
					if !"^"+str(cedidoa,2)+"^"$"^ 0^ 4^ 5^ 6^30^" .and. (xabogado==999 .or. cedidoa==xabogado)
						if fechacedido<>nil .and. rangos(fechacedido,xfec1,xfec2)

							xPagos:= 0
							cta_Cte->(dbSeek(mae_cred->(codop+str(nroCred)),.f.))
							while cta_cte->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)))
								if cta_cte->fecAlt>=fechacedido
									if cta_cte->codint==2
										xPagos+= cta_cte->(haber-debe)
									endif
								endif
								cta_cte->(dbSkip())
							enddo

							xpos:= aScan(aAbog,{|x| x[1]==cedidoa})
							if xpos==0
								aAdd(aAbog,  {cedidoa,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0})
								aAdd(aMontos,{cedidoa,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0})
								xpos:= len(aAbog)
							endif
							mae_oper->(cmpReturn(Caj_cred->Codop,,1,.f.))
							mae_cred->(cmpReturn(Caj_cred->(Codop+Str(nrocred)),,3,.f.))
							xPrimCuota:= 0
							xDeuda:= DeudaIni(@xPrimCuota)
							//indirecta

							aAbog[xpos,2]++
							aMontos[xpos,2]+= xdeuda
							aAbog[xpos,3]++
							aMontos[xpos,3]+= xdeuda

							if !empty(caj_Cred->fec3)
								aAbog[xpos,6]++
								aMontos[xpos,6]+= xdeuda
								if !empty(caj_Cred->cancela)
									aAbog[xpos,5]++
									aMontos[xpos,5]+= xdeuda
								endif
							else
								if !empty(caj_Cred->cancela)
									aAbog[xpos,4]++
									aMontos[xpos,4]+= xdeuda
								else
									if xpagos>0
										aAbog[xpos,11]++ 
										aMontos[xpos,11]+= xdeuda
									else
										aAbog[xpos,12]++ 
										aMontos[xpos,12]+= xdeuda
									endif
								endif
							endif
						endif
					endif
				endif
			endif
		endif
		caj_Cred->(dbSkip())
	EndDo

   StartPrn(,1)
   h:= 1
   xpar:= .t.
   for xpos:= 1 to len(aAbog)
      if !"^"+str(aAbog[xpos,1],2)+"^"$"^ 0^ 4^ 5^ 6^30^" 
		 xpar:= !xpar
   
         xcantcred  := aAbog[xpos,2]
         xcedidos   := aAbog[xpos,3]
         cCancela   := aAbog[xpos,4]
         cCancIncob := aAbog[xpos,5]
         cIncob     := aAbog[xpos,6]
         xNoCedidos := aAbog[xpos,7]
         nCancela   := aAbog[xpos,8]
         nCancIncob := aAbog[xpos,9]
         nIncob     := aAbog[xpos,10]
         cConPagos  := aAbog[xpos,11]
         cSinPagos  := aAbog[xpos,12]
         nConPagos  := aAbog[xpos,13]
         nSinPagos  := aAbog[xpos,14]
         cCedidoaOtro:= aAbog[xpos,15]
         nCedidoaOtro:= aAbog[xpos,16]
         
   
         mxcantcred  := aMontos[xpos,2]
         mxcedidos   := aMontos[xpos,3]
         mcCancela   := aMontos[xpos,4]
         mcCancIncob := aMontos[xpos,5]
         mcIncob     := aMontos[xpos,6]
         mxNoCedidos := aMontos[xpos,7]
         mnCancela   := aMontos[xpos,8]
         mnCancIncob := aMontos[xpos,9]
         mnIncob     := aMontos[xpos,10]
         mcConPagos  := aMontos[xpos,11]
         mcSinPagos  := aMontos[xpos,12]
         mnConPagos  := aMontos[xpos,13]
         mnSinPagos  := aMontos[xpos,14]
         mcCedidoaOtro:= aMontos[xpos,15]
         mnCedidoaOtro:= aMontos[xpos,16]
	 if !xpar
	    ? "Fecha de emision:",mydate(),"Periodo",xfec1,xfec2,"  HOJA:",str(h++,3)
	 endif
   
         ? aAbog[xpos,1],abogado->(cmpreturn(aAbog[xpos,1],{|| nombre},1,.f.))
         ? "+================+==========+=======+==========+=======+==========+=======+"
         ? "|POR CANTIDAD    |  DIRECTOS| PORC. |   CEDIDOS| PORC. |     TOTAL| PORC. |"
         ? "+================+==========+=======+==========+=======+==========+=======+"
         ? "|TRASPASADOS     |"+str(xNoCedidos,10,2)+"|"+str(100/xCantCred*xNoCedidos,7,2)+"|"+str(xCedidos,10,2)+"|"+str(100/xCantCred*xCedidos,7,2)+"|"+str(xCantCred,10,2)+"|       |"
         ? "+----------------+----------+-------+----------+-------+----------+-------+"
         ? "|SIN PAGOS       |"+str(nSinPagos,10,2)+"|"+str(100/xNoCedidos*nSinPagos,7,2)+"|"+str(cSinPagos,10,2)+"|"+str(100/xCedidos*cSinPagos,7,2)+"|"+str(nSinPagos+cSinPagos,10,2)+"|"+str(100/xCantCred*(nSinPagos+cSinPagos),7,2)+"|"
         ? "+----------------+----------+-------+----------+-------+----------+-------+"
         ? "|CON PAGOS       |"+str(nConPagos,10,2)+"|"+str(100/xNoCedidos*nConPagos,7,2)+"|"+str(cConPagos,10,2)+"|"+str(100/xCedidos*cConPagos,7,2)+"|"+str(nConPagos+cConPagos,10,2)+"|"+str(100/xCantCred*(nConPagos+cConPagos),7,2)+"|"
         ? "+----------------+----------+-------+----------+-------+----------+-------+"
         ? "|CANCELADOS      |"+str(nCancela,10,2)+"|"+str(100/xNoCedidos*nCancela,7,2)+"|"+str(cCancela,10,2)+"|"+str(100/xCedidos*cCancela,7,2)+"|"+str(nCancela+cCancela,10,2)+"|"+str(100/xCantCred*(nCancela+cCancela),7,2)+"|"
         ? "+----------------+----------+-------+----------+-------+----------+-------+"
         ? "|INCOBRABLES     |"+str(nIncob,10,2)+"|"+str(100/xNoCedidos*nIncob,7,2)+"|"+str(cIncob,10,2)+"|"+str(100/xCedidos*cIncob,7,2)+"|"+str(nIncob+cIncob,10,2)+"|"+str(100/xCantCred*(nIncob+cIncob),7,2)+"|"
         ? "+----------------+----------+-------+----------+-------+----------+-------+"
         ? "|CEDIDOS A OTRO  |"+str(nCedidoaOtro,10,2)+"|"+str(100/xNoCedidos*nCedidoaotro,7,2)+"|"+str(cCedidoaOtro,10,2)+"|"+str(100/xCedidos*cCedidoaOtro,7,2)+"|"+str(nCedidoaOtro+cCedidoaOtro,10,2)+"|"+str(100/xCantCred*(nCedidoaotro+cCedidoaOtro),7,2)+"|"
         ? "+================+==========+=======+==========+=======+==========+=======+"
         ? "|POR MONTOS TRASP|  DIRECTOS| PORC. |   CEDIDOS| PORC. |     TOTAL| PORC. |"
         ? "+================+==========+=======+==========+=======+==========+=======+"
         ? "|TRASPASADOS     |"+str(mxNoCedidos,10,2)+"|"+str(100/mxCantCred*mxNoCedidos,7,2)+"|"+str(mxCedidos,10,2)+"|"+str(100/mxCantCred*mxCedidos,7,2)+"|"+str(mxCantCred,10,2)+"|       |"
         ? "+----------------+----------+-------+----------+-------+----------+-------+"
         ? "|SIN PAGOS       |"+str(mnSinPagos,10,2)+"|"+str(100/mxNoCedidos*mnSinPagos,7,2)+"|"+str(mcSinPagos,10,2)+"|"+str(100/mxCedidos*mcSinPagos,7,2)+"|"+str(mnSinPagos+mcSinPagos,10,2)+"|"+str(100/mxCantCred*(mnSinPagos+mcSinPagos),7,2)+"|"
         ? "+----------------+----------+-------+----------+-------+----------+-------+"
         ? "|CON PAGOS       |"+str(mnConPagos,10,2)+"|"+str(100/mxNoCedidos*mnConPagos,7,2)+"|"+str(mcConPagos,10,2)+"|"+str(100/mxCedidos*mcConPagos,7,2)+"|"+str(mnConPagos+mcConPagos,10,2)+"|"+str(100/mxCantCred*(mnConPagos+mcConPagos),7,2)+"|"
         ? "+----------------+----------+-------+----------+-------+----------+-------+"
         ? "|CANCELADOS      |"+str(mnCancela,10,2)+"|"+str(100/mxNoCedidos*mnCancela,7,2)+"|"+str(mcCancela,10,2)+"|"+str(100/mxCedidos*mcCancela,7,2)+"|"+str(mnCancela+mcCancela,10,2)+"|"+str(100/mxCantCred*(mnCancela+mcCancela),7,2)+"|"
         ? "+----------------+----------+-------+----------+-------+----------+-------+"
         ? "|INCOBRABLES     |"+str(mnIncob,10,2)+"|"+str(100/mxNoCedidos*mnIncob,7,2)+"|"+str(mcIncob,10,2)+"|"+str(100/mxCedidos*mcIncob,7,2)+"|"+str(mnIncob+mcIncob,10,2)+"|"+str(100/mxCantCred*(mnIncob+mcIncob),7,2)+"|"
         ? "+----------------+----------+-------+----------+-------+----------+-------+"
         ? "|CEDIDOS A OTRO  |"+str(mnCedidoaOtro,10,2)+"|"+str(100/mxNoCedidos*mnCedidoaotro,7,2)+"|"+str(mcCedidoaOtro,10,2)+"|"+str(100/mxCedidos*mcCedidoaOtro,7,2)+"|"+str(mnCedidoaOtro+mcCedidoaOtro,10,2)+"|"+str(100/mxCantCred*(mnCedidoaotro+mcCedidoaOtro),7,2)+"|"
         ? "+================+==========+=======+==========+=======+==========+=======+"
	 if !xpar
	    ?
	 else
	    eject
         endif	 
      endif
   endfor
   Eject
   EndPrn()
enddo
Restore Screen From Scr
Return

Function vieCuadroCred()
local scr:= saveScreen(),op,h
local btarj:= {|| !PROPIO$NOPROPIO}
xfec1:= xfec2:= myDate()
aRegistros:= {}
xAbogado:= 0
xCance:= " "
xIncob:= " "
xJudic:= " "
xCedid:= " "
While .t.
   h:=1
   xPG:= " "     
   xmontocanc1:=  -999999.99
   xmontocanc2:=  9999999.99
   xFPag:= myDate()
   xFPagd:= ctod("")
   xNRP:= ctod("")
   nRecu(10,10,23,70)
   @ 11,11 Say "Fecha Desde:" Color nGetColor(6) get xfec1 valid !Empty(xfec1)
   @ 12,11 Say "Fecha Hasta:" Color nGetColor(6) get xfec2 valid xFec2>=xfec1
   @ 13,11 Say "Abogado(999-Todos):" Color nGetColor(6) get xAbogado Picture "999" valid {|| xx:= if(xAbogado==999,.t.,AyuAbogado(@xAbogado)),Say(if(xAbogado==999,'Todos                           ',abogado->nombre)),xx }
   Read
   if lastkey()==27
      exit
   endif
   aRegistros:= {}
   GetCAnt()
   if cierres->(!bof())
      dCierreAct:= cierres->feccierre
      dCierreAnt:= nCierre(dCierreAct,-1)
      dCierreNext:= nCierre(dCierreAct,1)
   else
      Error("Error en archivo de cierres")
      Return
   endif
   rabog:= 0
   xdeudaini:= 0
   xtscc:= 0
   xpanti:= 0
   xganti:= 0
   xpagospos:= 0
   xGastospos:= 0
   sst1:= sst2:= sst3:= 0
   xletra:= 18
   xCedidos:= 0
   xNoCedidos:= 0
   xCantCred:= 0
   cCancela:= nCancela:= 0
   cIncob:= nIncob:= 0
   
   aAbog:= {}
   aMontos:= {}
   
	cta_Cte->(dbSetOrder(1))
	caj_Cred->(dbGoTop())
	While caj_Cred->(!Eof())
		if caj_cred->(eval(btarj))
			_ok:= .f.
			if rangos(caj_Cred->fec2,xfec1,xfec2) .and. !"^"+str(caj_Cred->abogado,2)+"^"$"^ 0^ 4^ 5^ 6^30^"
				do case
				case xabogado==999
					_ok:= .t.
				case caj_Cred->abogado==xAbogado
					_ok:= .t.
				otherwise
					//ver si estuvo en este abogado y se lo di a otro
					_ok:= .f.
					cam_abo->(dbSetOrder(2))
					if cam_abo->(dbSeek(caj_cred->(codop+str(nrocred)),.f.))
						mae_oper->(cmpReturn(Caj_cred->Codop,,1,.f.))
						mae_cred->(cmpReturn(Caj_cred->(Codop+Str(nrocred)),,3,.f.))
						xPrimCuota:= 0
						xDeuda:= DeudaIni(@xPrimCuota)
						_escedido:= .f.
						auxi:= ""
						while cam_abo->(!eof() .and. caj_cred->(codop+str(nrocred))==codop+str(nrocred))
							if rangos(cam_abo->fecha,xfec1,xfec2)
								auxfecha:= cam_abo->fecha
								aboant:= cam_abo->abogant
								while cam_abo->(!eof() .and. caj_cred->(codop+str(nrocred))==codop+str(nrocred) .and. fecha<=auxfecha+5)
									abonue:= cam_abo->abognue
									cam_abo->(dbskip())
								enddo
								if abonue==xAbogado .and. aboant<>abonue
									xpos:= aScan(aAbog,{|x| x[1]==abonue})
									if xpos==0
										aAdd(aAbog,  {abonue,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0})
										aAdd(aMontos,{abonue,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0})
										xpos:= len(aAbog)
									endif			   
									aAbog[xpos,2]++ 
									aMontos[xpos,2]+= xdeuda			   
									if "^"+str(aboant,2)+"^"$"^ 0^ 4^ 5^ 6^30^" 
										//en forma directa
										aAbog[xpos,7]++ 
										aMontos[xpos,7]+= xdeuda			   
										aAbog[xpos,16]++ 
										aMontos[xpos,16]+= xdeuda			   
									else
										//en forma indirecta... antes paso por otro abogado
										aAbog[xpos,3]++ 
										aMontos[xpos,3]+= xdeuda			   
										aAbog[xpos,15]++ 
										aMontos[xpos,15]+= xdeuda			   
									endif
									exit
								endif
							else
								cam_abo->(dbskip())
							endif
						enddo
					endif
				endcase
			endif
			if _ok
				mae_oper->(cmpReturn(Caj_cred->Codop,,1,.f.))
				mae_cred->(cmpReturn(Caj_cred->(Codop+Str(nrocred)),,3,.f.))
				xPrimCuota:= 0
				xDeuda:= DeudaIni(@xPrimCuota)
				if xabogado==999
					cam_abo->(dbSetOrder(2))
					if cam_abo->(dbSeek(caj_cred->(codop+str(nrocred)),.f.))
						_escedido:= .f.
						auxi:= ""
						while cam_abo->(!eof() .and. caj_cred->(codop+str(nrocred))==codop+str(nrocred))
							if rangos(cam_abo->fecha,xfec1,xfec2)
								auxfecha:= cam_abo->fecha
								aboant:= cam_abo->abogant
								while cam_abo->(!eof() .and. caj_cred->(codop+str(nrocred))==codop+str(nrocred) .and. fecha<=auxfecha+5)
									abonue:= cam_abo->abognue
									cam_abo->(dbskip())
								enddo
								if abonue<>caj_cred->abogado .and. aboant<>abonue
									//es un movimiento de abogados entro otros abogados
									if !"^"+str(abonue,2)+"^"$"^ 0^ 4^ 5^ 6^30^" .and. !"^"+alltrim(str(abonue))+"^"$auxi
										//a un abogado
										auxi+= "^"+alltrim(str(abonue))+"^"
										xpos:= aScan(aAbog,{|x| x[1]==abonue})
										if xpos==0
											aAdd(aAbog,  {abonue,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0})
											aAdd(aMontos,{abonue,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0})
											xpos:= len(aAbog)
										endif
										aAbog[xpos,2]++ 
										aMontos[xpos,2]+= xdeuda
										if "^"+str(aboant,2)+"^"$"^ 0^ 4^ 5^ 6^30^"
											//en forma directa
											aAbog[xpos,7]++ 
											aMontos[xpos,7]+= xdeuda
											aAbog[xpos,16]++ 
											aMontos[xpos,16]+= xdeuda
										else
											//en forma indirecta... antes paso por otro abogado
											aAbog[xpos,3]++ 
											aMontos[xpos,3]+= xdeuda
											aAbog[xpos,15]++ 
											aMontos[xpos,15]+= xdeuda			   
										endif
									endif
								endif
							else
								cam_abo->(dbskip())
							endif
						enddo
					endif
				endif
				xPagos:= 0
				cta_Cte->(dbSeek(mae_cred->(codop+str(nroCred)),.f.))
				while cta_cte->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)))
					if cta_cte->fecAlt>=caj_cred->fec2
						if cta_cte->codint==2
							xPagos+= cta_cte->(haber-debe)
						endif
					endif
					cta_cte->(dbSkip())
				enddo
				xpos:= aScan(aAbog,{|x| x[1]==caj_Cred->abogado})
				if xpos==0
					aAdd(aAbog,  {caj_Cred->abogado,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0})
					aAdd(aMontos,{caj_Cred->abogado,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0})
					xpos:= len(aAbog)
				endif
				aAbog[xpos,2]++
				aMontos[xpos,2]+= xdeuda
				if cEsCedido("S")
					aAbog[xpos,3]++
					aMontos[xpos,3]+= xdeuda
					if !empty(caj_Cred->fec3)
						aAbog[xpos,6]++
						aMontos[xpos,6]+= xdeuda
						if !empty(caj_Cred->cancela)
							aAbog[xpos,5]++
							aMontos[xpos,5]+= xdeuda
						endif
					else
						if !empty(caj_Cred->cancela)
							aAbog[xpos,4]++
							aMontos[xpos,4]+= xdeuda
						else
							if xpagos>0
								aAbog[xpos,11]++ 
								aMontos[xpos,11]+= xdeuda
							else
								aAbog[xpos,12]++ 
								aMontos[xpos,12]+= xdeuda
							endif
						endif
					endif
				else
					aAbog[xpos,7]++
					aMontos[xpos,7]+= xdeuda
					if !empty(caj_Cred->fec3)
						if !empty(caj_Cred->cancela)
							aAbog[xpos,9]++
							aMontos[xpos,9]+= xdeuda
						endif
						aAbog[xpos,10]++
						aMontos[xpos,10]+= xdeuda
					else
						if !empty(caj_Cred->cancela)
							aAbog[xpos,8]++
							aMontos[xpos,8]+= xdeuda
						else
							if xpagos>0
								aAbog[xpos,13]++ 
								aMontos[xpos,13]+= xdeuda
							else
								aAbog[xpos,14]++ 
								aMontos[xpos,14]+= xdeuda
							endif
						endif
					endif
				endif
			endif
		endif
		caj_Cred->(dbSkip())
	EndDo

   StartPrn(,1)
   h:= 1
   xpar:= .t.
   for xpos:= 1 to len(aAbog)
      if !"^"+str(aAbog[xpos,1],2)+"^"$"^ 0^ 4^ 5^ 6^30^" 
		 xpar:= !xpar
   
         xcantcred  := aAbog[xpos,2]
         xcedidos   := aAbog[xpos,3]
         cCancela   := aAbog[xpos,4]
         cCancIncob := aAbog[xpos,5]
         cIncob     := aAbog[xpos,6]
         xNoCedidos := aAbog[xpos,7]
         nCancela   := aAbog[xpos,8]
         nCancIncob := aAbog[xpos,9]
         nIncob     := aAbog[xpos,10]
         cConPagos  := aAbog[xpos,11]
         cSinPagos  := aAbog[xpos,12]
         nConPagos  := aAbog[xpos,13]
         nSinPagos  := aAbog[xpos,14]
         cCedidoaOtro:= aAbog[xpos,15]
         nCedidoaOtro:= aAbog[xpos,16]
         
   
         mxcantcred  := aMontos[xpos,2]
         mxcedidos   := aMontos[xpos,3]
         mcCancela   := aMontos[xpos,4]
         mcCancIncob := aMontos[xpos,5]
         mcIncob     := aMontos[xpos,6]
         mxNoCedidos := aMontos[xpos,7]
         mnCancela   := aMontos[xpos,8]
         mnCancIncob := aMontos[xpos,9]
         mnIncob     := aMontos[xpos,10]
         mcConPagos  := aMontos[xpos,11]
         mcSinPagos  := aMontos[xpos,12]
         mnConPagos  := aMontos[xpos,13]
         mnSinPagos  := aMontos[xpos,14]
         mcCedidoaOtro:= aMontos[xpos,15]
         mnCedidoaOtro:= aMontos[xpos,16]
	 if !xpar
	    ? "Fecha de emision:",mydate(),"Periodo",xfec1,xfec2,"  HOJA:",str(h++,3)
	 endif
   
         ? aAbog[xpos,1],abogado->(cmpreturn(aAbog[xpos,1],{|| nombre},1,.f.))
         ? "+================+==========+=======+==========+=======+==========+=======+"
         ? "|POR CANTIDAD    |  DIRECTOS| PORC. |   CEDIDOS| PORC. |     TOTAL| PORC. |"
         ? "+================+==========+=======+==========+=======+==========+=======+"
         ? "|TRASPASADOS     |"+str(xNoCedidos,10,2)+"|"+str(100/xCantCred*xNoCedidos,7,2)+"|"+str(xCedidos,10,2)+"|"+str(100/xCantCred*xCedidos,7,2)+"|"+str(xCantCred,10,2)+"|       |"
         ? "+----------------+----------+-------+----------+-------+----------+-------+"
         ? "|SIN PAGOS       |"+str(nSinPagos,10,2)+"|"+str(100/xNoCedidos*nSinPagos,7,2)+"|"+str(cSinPagos,10,2)+"|"+str(100/xCedidos*cSinPagos,7,2)+"|"+str(nSinPagos+cSinPagos,10,2)+"|"+str(100/xCantCred*(nSinPagos+cSinPagos),7,2)+"|"
         ? "+----------------+----------+-------+----------+-------+----------+-------+"
         ? "|CON PAGOS       |"+str(nConPagos,10,2)+"|"+str(100/xNoCedidos*nConPagos,7,2)+"|"+str(cConPagos,10,2)+"|"+str(100/xCedidos*cConPagos,7,2)+"|"+str(nConPagos+cConPagos,10,2)+"|"+str(100/xCantCred*(nConPagos+cConPagos),7,2)+"|"
         ? "+----------------+----------+-------+----------+-------+----------+-------+"
         ? "|CANCELADOS      |"+str(nCancela,10,2)+"|"+str(100/xNoCedidos*nCancela,7,2)+"|"+str(cCancela,10,2)+"|"+str(100/xCedidos*cCancela,7,2)+"|"+str(nCancela+cCancela,10,2)+"|"+str(100/xCantCred*(nCancela+cCancela),7,2)+"|"
         ? "+----------------+----------+-------+----------+-------+----------+-------+"
         ? "|INCOBRABLES     |"+str(nIncob,10,2)+"|"+str(100/xNoCedidos*nIncob,7,2)+"|"+str(cIncob,10,2)+"|"+str(100/xCedidos*cIncob,7,2)+"|"+str(nIncob+cIncob,10,2)+"|"+str(100/xCantCred*(nIncob+cIncob),7,2)+"|"
         ? "+----------------+----------+-------+----------+-------+----------+-------+"
         ? "|CEDIDOS A OTRO  |"+str(nCedidoaOtro,10,2)+"|"+str(100/xNoCedidos*nCedidoaotro,7,2)+"|"+str(cCedidoaOtro,10,2)+"|"+str(100/xCedidos*cCedidoaOtro,7,2)+"|"+str(nCedidoaOtro+cCedidoaOtro,10,2)+"|"+str(100/xCantCred*(nCedidoaotro+cCedidoaOtro),7,2)+"|"
         ? "+================+==========+=======+==========+=======+==========+=======+"
         ? "|POR MONTOS TRASP|  DIRECTOS| PORC. |   CEDIDOS| PORC. |     TOTAL| PORC. |"
         ? "+================+==========+=======+==========+=======+==========+=======+"
         ? "|TRASPASADOS     |"+str(mxNoCedidos,10,2)+"|"+str(100/mxCantCred*mxNoCedidos,7,2)+"|"+str(mxCedidos,10,2)+"|"+str(100/mxCantCred*mxCedidos,7,2)+"|"+str(mxCantCred,10,2)+"|       |"
         ? "+----------------+----------+-------+----------+-------+----------+-------+"
         ? "|SIN PAGOS       |"+str(mnSinPagos,10,2)+"|"+str(100/mxNoCedidos*mnSinPagos,7,2)+"|"+str(mcSinPagos,10,2)+"|"+str(100/mxCedidos*mcSinPagos,7,2)+"|"+str(mnSinPagos+mcSinPagos,10,2)+"|"+str(100/mxCantCred*(mnSinPagos+mcSinPagos),7,2)+"|"
         ? "+----------------+----------+-------+----------+-------+----------+-------+"
         ? "|CON PAGOS       |"+str(mnConPagos,10,2)+"|"+str(100/mxNoCedidos*mnConPagos,7,2)+"|"+str(mcConPagos,10,2)+"|"+str(100/mxCedidos*mcConPagos,7,2)+"|"+str(mnConPagos+mcConPagos,10,2)+"|"+str(100/mxCantCred*(mnConPagos+mcConPagos),7,2)+"|"
         ? "+----------------+----------+-------+----------+-------+----------+-------+"
         ? "|CANCELADOS      |"+str(mnCancela,10,2)+"|"+str(100/mxNoCedidos*mnCancela,7,2)+"|"+str(mcCancela,10,2)+"|"+str(100/mxCedidos*mcCancela,7,2)+"|"+str(mnCancela+mcCancela,10,2)+"|"+str(100/mxCantCred*(mnCancela+mcCancela),7,2)+"|"
         ? "+----------------+----------+-------+----------+-------+----------+-------+"
         ? "|INCOBRABLES     |"+str(mnIncob,10,2)+"|"+str(100/mxNoCedidos*mnIncob,7,2)+"|"+str(mcIncob,10,2)+"|"+str(100/mxCedidos*mcIncob,7,2)+"|"+str(mnIncob+mcIncob,10,2)+"|"+str(100/mxCantCred*(mnIncob+mcIncob),7,2)+"|"
         ? "+----------------+----------+-------+----------+-------+----------+-------+"
         ? "|CEDIDOS A OTRO  |"+str(mnCedidoaOtro,10,2)+"|"+str(100/mxNoCedidos*mnCedidoaotro,7,2)+"|"+str(mcCedidoaOtro,10,2)+"|"+str(100/mxCedidos*mcCedidoaOtro,7,2)+"|"+str(mnCedidoaOtro+mcCedidoaOtro,10,2)+"|"+str(100/mxCantCred*(mnCedidoaotro+mcCedidoaOtro),7,2)+"|"
         ? "+================+==========+=======+==========+=======+==========+=======+"
	 if !xpar
	    ?
	 else
	    eject
         endif	 
      endif
   endfor
   Eject
   EndPrn()
enddo
Restore Screen From Scr
Return


Procedure lst_gastos_egj()
if !n_Login()
   Return
endif
if !Autorizado("ACJUD")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif

xfec1:= xfec2:= date()
While .t.
   nRecu(4,4,7,40)
   @ 5,5 Say "Fecha Desde:" Get xFec1
   @ 6,5 Say "      Hasta:" Get xFec2
   Read
   if lastkey()==27
      exit
   endif
   if select("FCLI")==0
      FACIL:= "/datos/sistema/facil/"
      nUSE(FACIL+"mae_cli",{FACIL+"Mae_Cli1",FACIL+"Mae_Cli2"},.T.,.T.,,"FCLI")
   endif
   h:= 1
   xtotal:= 0
   xtotal2:= 0
   startprn(,1)
   ctagjch->(dbSetOrder(3))
   ctagjch->(dbSeek(dtos(xFec1),.t.))
   while ctagjch->(!Eof() .and. fecha<=xFec2)
      if ctagjch->tipo == "GTO" 
         if entgj->(dbSeek(ctagjch->(entgj_id),.f.)) 
            fcli->(dbseek(entgj->cli_id,.f.))
	    abogado->(cmpreturn(entgj->abogado,,1,.f.))
	    if h==1 .or. prow()>60
	       if h>1
	          eject
	       endif                                               
	       ? "GASTOS CARGADOS A CHEQUES EN GESTION JUDICIAL",xfec1,xfec2," HOJA NRO",str(h++,3)
	       setcomp(.t.)
	       ? "FEC.CAR.",padr("NOMBRE/COMPROBANTE/DETALLE",80),"ORDEN PAGO","   IMPORTE","ABOGADO"
	       setcomp(.f.)
	       ? replicate("-",80)
	    endif
	    setcomp(.t.)
	    ? ctagjch->fecha,padr(left(alltrim(fcli->nombre)+"/"+alltrim(ctagjch->comprob)+"/"+alltrim(ctagjch->obs),80),80),str(ctagjch->nroop,10),str(ctagjch->(debe-haber),10,2),abogado->nombre
	    setcomp(.f.)
	    if ctagjch->nroop==0
  	       xtotal+= ctagjch->(debe-haber)
	    else
  	       xtotal2+= ctagjch->(debe-haber)
	    endif
	 endif
      endif
      ctagjch->(dbSkip())
   endDo
   ctagjch->(dbSetOrder(1))
   if xtotal<>0
      ? "Total de Gastos:",str(xtotal,12,2)
   endif
   if xtotal2<>0
      ? "Total de Gastos con Orden de Pago:",str(xtotal2,12,2)
   endif
   eject
   endprn()
enddo
Return

Procedure InfCobAbo()
xFec2:= date()
xFec1:= date()
While .t.
   nRecu(4,4,7,40)
   @ 5,5 Say "Fecha Desde:" Get xFec1
   @ 6,5 Say "      Hasta:" Get xFec2
   Read
   if lastkey()==27
      exit
   endif
   startprn(,1)
   aAbog:= {}
   rec_fac->(dbseek(dtos(xFec1),.t.))
   while rec_fac->(!eof() .and. fecha<=xFec2)
      if left(rec_fac->recibo,2)$"^B3^B5^"
	 if !empty(rec_fac->codop)
	    en_ajc(rec_fac->codop,rec_fac->nrocred)
            auxabo:= enqueabo(caj_cred->abogado,rec_fac->fecha,caj_cred->codop,caj_cred->nrocred)
	    if !empty(caj_cred->fec3)
	       if caj_cred->fec3 <= rec_Fac->fecha
	          auxabo:= 6
	       endif
	    endif
	 else
            en_ajt(rec_fac->titular)
            auxabo:= enqueabo(caj_tarj->abogado,rec_fac->fecha,,,rec_Fac->titular)
	    if !empty(caj_tarj->fec3)
               if caj_tarj->fec3 <= rec_Fac->fecha
                  auxabo:= 6
               endif
	    endif   
	 endif 

         xpos:= ascan(aAbog,{|x| x[1]==auxabo})
	 if xpos==0
	    aAdd(aAbog,{auxabo,0,0})
	    xpos:= len(aAbog)
         endif
	 if !empty(rec_fac->codop)
   	    aAbog[xpos,2]+= rec_fac->total
	 else
   	    aAbog[xpos,3]+= rec_fac->total
	 endif
      endif
      rec_fac->(dbskip())   
   enddo
   xtot1:= xtot2:= 0
   ? "                               Emitido el:",date(),time()
   ? "COBRANZA DE ABOGADOS. PERIODO:",xfec1,xfec2
   ? "ABOGADO                              CREDITOS   TARJETAS"
   for xpos:= 1 to len(aAbog)
      ? str(aAbog[xpos,1],3),abogado->(cmpreturn(aAbog[xpos,1],{|| nombre},1,.f.)),str(aAbog[xpos,2],10,2),str(aAbog[xpos,3],10,2)
      xtot1+= aAbog[xpos,2]
      xtot2+= aAbog[xpos,3]
   endfor
   ? "Total por creditos:",str(xtot1,10,2)
   ? "Total por tarjetas:",str(xtot2,10,2)
   eject() 
   endprn()
enddo
return


Procedure cuadAbog()
cls
xFec2:= date()
xFec1:= date()
xCancela:= "T"
xIncob:= "T"
While .t.
   @ 5,5 Say "Fecha Pase Desde:" Get xFec1
   @ 6,5 Say "           Hasta:" Get xFec2
   Read
   if lastkey()==27
      exit
   endif
   xdetalla:= confirm("Detallado",{"No","Si"})==2
   if lastkey()==27
      loop
   endif
   xportot:= confirm("Porcentajes",{"Sobre el Total","Por abogado"})==1
   if lastkey()==27
      loop
   endif
   //xenpesos:= confirm("Cantidades en",{"Pesos","Unidades"})==1
   if lastkey()==27
      loop
   endif
   startprn(,1)
   aAbog:= {}
   uAbog:= {}
   cam_abo->(dbsetorder(2)) //CODOP+STR(NROCRED)+DTOS(FECHA)
   select caj_cred
   dbGoTop()
   While !Eof()
      if Propio$"S " .and. !empty(Fec2) .and. Fec2<=xFec2
            amov:= {} //donde 1) es el abogado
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
	    else
	       Error("error1",caj_cred->(codop+str(nrocred)))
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
                  //if xenpesos
                     //tomar deuda inicial
                     mae_oper->(cmpReturn(Caj_cred->Codop,,1,.f.))
                     mae_cred->(cmpReturn(Caj_cred->(Codop+Str(nrocred)),,3,.f.))
                     xPrimCuota:= 0
                     xDeuda:= DeudaIni(@xPrimCuota)
                  //endif
	          i:= xsubind
	          xpos:= aScan(aAbog,{|x| x[1]==aMov[i,1] .and. x[2]==aMov[i,2]})
		  if xpos==0
		     xabog:= aMov[i,1]
		     xorig:= aMov[i,2]
		     aAdd(aAbog,{xabog,xorig,0,0,0,0,0,0,0,0,0,0,0,0,0})
		     aAdd(uAbog,{xabog,xorig,0,0,0,0,0,0,0,0,0,0,0,0,0})
		     xpos:= len(aAbog)
		  endif
                  //if xenpesos
		  // pesos
  		     aAbog[xpos,3]+= xdeuda
                     if !empty(aMov[i,6]) //cancelacion
                        aAbog[xpos,4]+= xdeuda
                     else
                        if !empty(aMov[i,5]) //incobrable
                           aAbog[xpos,5]+= xdeuda
                        else
                           if aMov[i,3]<>0 //traspasado
                              aAbog[xpos,6]+= xdeuda
                           else
                              //en este punto ver si el abogado ha cobrado algo del credito
                              xauxi:= 8
                              cta_cte->(dbSetOrder(1))
                              cta_Cte->(dbSeek(caj_cred->(codop+str(nroCred)),.f.))
                              while cta_cte->(!Eof() .and. codop+str(nrocred)==caj_cred->(codop+str(nroCred)))
                                 if cta_cte->codint==2 .and. cta_cte->fecAlt >= aMov[xini,4]
                                    xauxi:= 7
                                    exit
                                 endif
                                 cta_cte->(dbSkip())
                              enddo
			      if aAbog[xpos,1]==23 .and. aAbog[xpos,2]==8
			         error(caj_cred->(codop+str(nrocred)))
			      endif

                              aAbog[xpos,xauxi]+= xdeuda
                           endif
                        endif
                     endif
                  //else
		  //unidades
  		     uAbog[xpos,3]++
                     if !empty(aMov[i,6]) //cancelacion
                        uAbog[xpos,4]++
                     else
                        if !empty(aMov[i,5]) //incobrable
                           uAbog[xpos,5]++
                        else
                           if aMov[i,3]<>0 //traspasado
                              uAbog[xpos,6]++
                           else
                              //en este punto ver si el abogado ha cobrado algo del credito
                              xauxi:= 8
                              cta_cte->(dbSetOrder(1))
                              cta_Cte->(dbSeek(caj_cred->(codop+str(nroCred)),.f.))
                              while cta_cte->(!Eof() .and. codop+str(nrocred)==caj_cred->(codop+str(nroCred)))
                                 if cta_cte->codint==2 .and. cta_cte->fecAlt >= aMov[xini,4]
                                    xauxi:= 7
                                    exit
                                 endif
                                 cta_cte->(dbSkip())
                              enddo

                              uAbog[xpos,xauxi]++
                           endif
                        endif
                     endif
                  //endif
            endif
      endif
      dbSkip()
      work()
   endDo
   ctot:= 0
   for i:= 1 to len(aAbog)
      ctot+= aAbog[i,3]
   endfor
   utot:= 0
   for i:= 1 to len(aAbog)
      utot+= uAbog[i,3]
   endfor
   setcomp(.t.)
   ? "                               Emitido el:",date(),time()
   ? "Relacion entre creditos pasados a legales en un periodo y los gastos, cancelaciones, pases a incobrables, pases a otro"
   ? "abogado, creditos que tiene el abogado (con y sin pagos)"
   if xportot
      ? "Relacion con el total general traspasado "
   else
      ? "Relacion con el total traspasado al abogado"
   endif
   ?? "   Periodo:",xfec1,xfec2
   if xdetalla
      ? "-----------------------------------------------------------------------------------------------------------------------"
      ? "ORIG.|CRED.OTORG PORCENT|CANCELADOS PORCENT|INCOBRABLE PORCENT|TRASPASADO PORCENT| CON PAGOS PORCENT| SIN PAGOS PORCENT"
      ? "-----------------------------------------------------------------------------------------------------------------------"
   else
      ? "-----------------------------------------------------------------------------------------------------------------------"
      ? "ABOG.|CRED.OTORG PORCENT|CANCELADOS PORCENT|INCOBRABLE PORCENT|TRASPASADO PORCENT| CON PAGOS PORCENT| SIN PAGOS PORCENT"
      ? "-----------------------------------------------------------------------------------------------------------------------"
   endif
   aAbog:= aSort(aAbog,,,{|x,y| str(x[1],2)+str(x[2],2)<str(y[1],2)+str(y[2],2)})
   uAbog:= aSort(uAbog,,,{|x,y| str(x[1],2)+str(x[2],2)<str(y[1],2)+str(y[2],2)})
   ttot1:= ttot2:= ttot3:= ttot4:= ttot5:= ttot6:= ttot7:= 0
   xtot1:= xtot2:= xtot3:= xtot4:= xtot5:= xtot6:= xtot7:= 0
   tutot1:= tutot2:= tutot3:= tutot4:= tutot5:= tutot6:= tutot7:= 0
   xutot1:= xutot2:= xutot3:= xutot4:= xutot5:= xutot6:= xutot7:= 0
   for i:= 1 to len(aAbog)
      if !xportot
         xctot:= aAbog[i,3]
	 xutot:= uAbog[i,3]
      else
         xctot:= ctot	
         xutot:= utot	
      endif
      if xdetalla
        if i==1 .or. aAbog[i,1]<>aAbog[i-1,1]
          ? abogado->(cmpreturn(aAbog[i,1],{|| nombre},1,.f.))
        endif
        ? abogado->(cmpreturn(aAbog[i,2],{|| Left(nombre,5)},1,.f.))+"|"+;
        str(aAbog[i,3],10,0),;
	"%"+str(aAbog[i,3]*100/ctot,6,2)+"|"+;
        str(aAbog[i,4],10,0),;
	"%"+str(aAbog[i,4]*100/xctot,6,2)+"|"+;
        str(aAbog[i,5],10,0),;
	"%"+str(aAbog[i,6]*100/xctot,6,2)+"|"+;
        str(aAbog[i,6],10,0),;
	"%"+str(aAbog[i,6]*100/xctot,6,2)+"|"+;
        str(aAbog[i,7],10,0),;
	"%"+str(aAbog[i,7]*100/xctot,6,2)+"|"+;
        str(aAbog[i,8],10,0),;
	"%"+str(aAbog[i,8]*100/xctot,6,2)
        ? abogado->(cmpreturn(aAbog[i,2],{|| Left(nombre,5)},1,.f.))+"|"+;
        str(uAbog[i,3],10,0),;
	"%"+str(uAbog[i,3]*100/utot,6,2)+"|"+;
        str(uAbog[i,4],10,0),;
	"%"+str(uAbog[i,4]*100/xutot,6,2)+"|"+;
        str(uAbog[i,5],10,0),;
	"%"+str(uAbog[i,6]*100/xutot,6,2)+"|"+;
        str(uAbog[i,6],10,0),;
	"%"+str(uAbog[i,6]*100/xutot,6,2)+"|"+;
        str(uAbog[i,7],10,0),;
	"%"+str(uAbog[i,7]*100/xutot,6,2)+"|"+;
        str(uAbog[i,8],10,0),;
	"%"+str(uAbog[i,8]*100/xutot,6,2)
      endif
      xtot1+= aAbog[i,3]	
      xtot2+= aAbog[i,4]	
      xtot3+= aAbog[i,5]        
      xtot4+= aAbog[i,6]	
      xtot5+= aAbog[i,7]	
      xtot6+= aAbog[i,8]	
      xutot1+= uAbog[i,3]	
      xutot2+= uAbog[i,4]	
      xutot3+= uAbog[i,5]        
      xutot4+= uAbog[i,6]	
      xutot5+= uAbog[i,7]	
      xutot6+= uAbog[i,8]	
      if i==len(aAbog) .or. aAbog[i,1]<>aAbog[i+1,1]
         if !xportot
            xctot:= xtot1
            xutot:= xutot1
         else
            xctot:= ctot	
            xutot:= utot	
         endif
         if xDetalla
	    ? "SubT.|"
	 else
            ? abogado->(cmpreturn(aAbog[i,1],{|| Left(nombre,5)},1,.f.))+"|"
	 endif
	 ?? +str(xtot1,10,0),;
  	            "%"+str(xtot1*100/ctot,6,2)+"|"+;
	            str(xtot2,10,0),;
  	            "%"+str(xtot2*100/xctot,6,2)+"|"+;
	            str(xtot3,10,0),;
  	            "%"+str(xtot3*100/xctot,6,2)+"|"+;
	            str(xtot4,10,0),;
  	            "%"+str(xtot4*100/xctot,6,2)+"|"+;
	            str(xtot5,10,0),;
  	            "%"+str(xtot5*100/xctot,6,2)+"|"+;
	            str(xtot6,10,0),;
  	            "%"+str(xtot6*100/xctot,6,2)
         if xDetalla
	    ? "SubT.|"
	 else
            ? abogado->(cmpreturn(aAbog[i,1],{|| Left(nombre,5)},1,.f.))+"|"
	 endif
	 ?? +str(xutot1,10,0),;
  	            "%"+str(xutot1*100/utot,6,2)+"|"+;
	            str(xutot2,10,0),;
  	            "%"+str(xutot2*100/xutot,6,2)+"|"+;
	            str(xutot3,10,0),;
  	            "%"+str(xutot3*100/xutot,6,2)+"|"+;
	            str(xutot4,10,0),;
  	            "%"+str(xutot4*100/xutot,6,2)+"|"+;
	            str(xutot5,10,0),;
  	            "%"+str(xutot5*100/xutot,6,2)+"|"+;
	            str(xutot6,10,0),;
  	            "%"+str(xutot6*100/xutot,6,2)
         ? "-----------------------------------------------------------------------------------------------------------------------"
         ttot1+= xtot1
	 ttot2+= xtot2
	 ttot3+= xtot3
	 ttot4+= xtot4
	 ttot5+= xtot5
	 ttot6+= xtot6
         xtot1:= xtot2:= xtot3:= xtot4:= xtot5:= xtot6:= xtot7:= 0
         tutot1+= xutot1
	 tutot2+= xutot2
	 tutot3+= xutot3
	 tutot4+= xutot4
	 tutot5+= xutot5
	 tutot6+= xutot6
         xutot1:= xutot2:= xutot3:= xutot4:= xutot5:= xutot6:= xutot7:= 0
      endif	
   endfor
   if !xportot
      xctot:= ttot1
      xutot:= tutot1
   else
      xctot:= ctot	
      xutot:= utot	
   endif
   ? "Tot..|"+str(ttot1,10,0),;
	    "%"+str(ttot1*100/ctot,6,2)+"|"+;
            str(ttot2,10,0),;
	    "%"+str(ttot2*100/xctot,6,2)+"|"+;
            str(ttot3,10,0),;
	    "%"+str(ttot3*100/xctot,6,2)+"|"+;
            str(ttot4,10,0),;
	    "%"+str(ttot4*100/xctot,6,2)+"|"+;
            str(ttot5,10,0),;
	    "%"+str(ttot5*100/xctot,6,2)+"|"+;
            str(ttot6,10,0),;
	    "%"+str(ttot6*100/xctot,6,2)
   ? "Tot..|"+str(tutot1,10,0),;
	    "%"+str(tutot1*100/utot,6,2)+"|"+;
            str(tutot2,10,0),;
	    "%"+str(tutot2*100/xutot,6,2)+"|"+;
            str(tutot3,10,0),;
	    "%"+str(tutot3*100/xutot,6,2)+"|"+;
            str(tutot4,10,0),;
	    "%"+str(tutot4*100/xutot,6,2)+"|"+;
            str(tutot5,10,0),;
	    "%"+str(tutot5*100/xutot,6,2)+"|"+;
            str(tutot6,10,0),;
	    "%"+str(tutot6*100/xutot,6,2)
   ? "-----------------------------------------------------------------------------------------------------------------------"
   setcomp(.f.)
   eject
   endprn()
////
///exportar a excel
   ctot:= 0
   for i:= 1 to len(aAbog)
      ctot+= aAbog[i,3]
   endfor
   utot:= 0
   for i:= 1 to len(aAbog)
      utot+= uAbog[i,3]
   endfor
   startprint('/srv/sistema/estabo.cvs',3)
   t:= chr(9)
   ? "Emitido el:"+t,date(),t,time()
   ? "Relacion entre creditos pasados a legales en un periodo y los gastos, cancelaciones, pases a incobrables, pases a otro"
   ? "abogado, creditos que tiene el abogado (con y sin pagos)"
   if xportot
      ? "Relacion con el total general traspasado "
   else
      ? "Relacion con el total traspasado al abogado"
   endif
   ?? t+"Periodo:"+t,xfec1,t,xfec2
   if xdetalla
      ? "ORIG."+t+"CRED.OTORG"+t+"PORCENT"+t+"CANCELADOS"+t+"PORCENT"+t+"INCOBRABLE"+t+"PORCENT"+t+"TRASPASADO"+t+"PORCENT"+t+"CON PAGOS"+t+"PORCENT"+t+"SIN PAGOS"+t+"PORCENT"
   else
      ? "ABOG."+t+"CRED.OTORG"+t+"PORCENT"+t+"CANCELADOS"+t+"PORCENT"+t+"INCOBRABLE"+t+"PORCENT"+t+"TRASPASADO"+t+"PORCENT"+t+"CON PAGOS"+t+"PORCENT"+t+"SIN PAGOS"+t+"PORCENT"
   endif
   aAbog:= aSort(aAbog,,,{|x,y| str(x[1],2)+str(x[2],2)<str(y[1],2)+str(y[2],2)})
   uAbog:= aSort(uAbog,,,{|x,y| str(x[1],2)+str(x[2],2)<str(y[1],2)+str(y[2],2)})
   ttot1:= ttot2:= ttot3:= ttot4:= ttot5:= ttot6:= ttot7:= 0
   xtot1:= xtot2:= xtot3:= xtot4:= xtot5:= xtot6:= xtot7:= 0
   tutot1:= tutot2:= tutot3:= tutot4:= tutot5:= tutot6:= tutot7:= 0
   xutot1:= xutot2:= xutot3:= xutot4:= xutot5:= xutot6:= xutot7:= 0
   for i:= 1 to len(aAbog)
      if !xportot
         xctot:= aAbog[i,3]
	 xutot:= uAbog[i,3]
      else
         xctot:= ctot	
         xutot:= utot	
      endif
      if xdetalla
        if i==1 .or. aAbog[i,1]<>aAbog[i-1,1]
          ? abogado->(cmpreturn(aAbog[i,1],{|| nombre},1,.f.))
        endif
        ? abogado->(cmpreturn(aAbog[i,2],{|| Left(nombre,5)},1,.f.))+t,;
        str(aAbog[i,3],10,0)+t,;
	"%"+str(aAbog[i,3]*100/ctot,6,2)+t,;
        str(aAbog[i,4],10,0)+t,;
	"%"+str(aAbog[i,4]*100/xctot,6,2)+"|",;
        str(aAbog[i,5],10,0)+t,;
	"%"+str(aAbog[i,6]*100/xctot,6,2)+t,;
        str(aAbog[i,6],10,0)+t,;
	"%"+str(aAbog[i,6]*100/xctot,6,2)+t,;
        str(aAbog[i,7],10,0)+t,;
	"%"+str(aAbog[i,7]*100/xctot,6,2)+t,;
        str(aAbog[i,8],10,0)+t,;
	"%"+str(aAbog[i,8]*100/xctot,6,2)
        ? abogado->(cmpreturn(aAbog[i,2],{|| Left(nombre,5)},1,.f.))+t,;
        str(uAbog[i,3],10,0)+t,;
	"%"+str(uAbog[i,3]*100/utot,6,2)+t,;
        str(uAbog[i,4],10,0)+t,;
	"%"+str(uAbog[i,4]*100/xutot,6,2)+t,;
        str(uAbog[i,5],10,0)+t,;
	"%"+str(uAbog[i,6]*100/xutot,6,2)+t,;
        str(uAbog[i,6],10,0)+t,;
	"%"+str(uAbog[i,6]*100/xutot,6,2)+t,;
        str(uAbog[i,7],10,0)+t,;
	"%"+str(uAbog[i,7]*100/xutot,6,2)+t,;
        str(uAbog[i,8],10,0)+t,;
	"%"+str(uAbog[i,8]*100/xutot,6,2)
      endif
      xtot1+= aAbog[i,3]	
      xtot2+= aAbog[i,4]	
      xtot3+= aAbog[i,5]        
      xtot4+= aAbog[i,6]	
      xtot5+= aAbog[i,7]	
      xtot6+= aAbog[i,8]	
      xutot1+= uAbog[i,3]	
      xutot2+= uAbog[i,4]	
      xutot3+= uAbog[i,5]        
      xutot4+= uAbog[i,6]	
      xutot5+= uAbog[i,7]	
      xutot6+= uAbog[i,8]	
      if i==len(aAbog) .or. aAbog[i,1]<>aAbog[i+1,1]
         if !xportot
            xctot:= xtot1
            xutot:= xutot1
         else
            xctot:= ctot	
            xutot:= utot	
         endif
         if xDetalla
	    ? "SubT."+t
	 else
            ? abogado->(cmpreturn(aAbog[i,1],{|| Left(nombre,5)},1,.f.))+t
	 endif
	 ?? str(xtot1,10,0)+t,;
  	    "%"+str(xtot1*100/ctot,6,2)+t,;
	    str(xtot2,10,0)+t,;
  	    "%"+str(xtot2*100/xctot,6,2)+t,;
	    str(xtot3,10,0)+t,;
  	    "%"+str(xtot3*100/xctot,6,2)+t,;
	    str(xtot4,10,0)+t,;
  	    "%"+str(xtot4*100/xctot,6,2)+t,;
	    str(xtot5,10,0)+t,;
  	    "%"+str(xtot5*100/xctot,6,2)+t,;
	    str(xtot6,10,0)+t,;
  	    "%"+str(xtot6*100/xctot,6,2)
         if xDetalla
	    ? "SubT."+t
	 else
            ? abogado->(cmpreturn(aAbog[i,1],{|| Left(nombre,5)},1,.f.))+t
	 endif
	 ?? str(xutot1,10,0)+t,;
  	    "%"+str(xutot1*100/utot,6,2)+t,;
	    str(xutot2,10,0)+t,;
  	    "%"+str(xutot2*100/xutot,6,2)+t,;
	    str(xutot3,10,0)+t,;
  	    "%"+str(xutot3*100/xutot,6,2)+t,;
	    str(xutot4,10,0)+t,;
  	    "%"+str(xutot4*100/xutot,6,2)+t,;
	    str(xutot5,10,0)+t,;
  	    "%"+str(xutot5*100/xutot,6,2)+t,;
	    str(xutot6,10,0)+t,;
  	    "%"+str(xutot6*100/xutot,6,2)
         ttot1+= xtot1
	 ttot2+= xtot2
	 ttot3+= xtot3
	 ttot4+= xtot4
	 ttot5+= xtot5
	 ttot6+= xtot6
         xtot1:= xtot2:= xtot3:= xtot4:= xtot5:= xtot6:= xtot7:= 0
         tutot1+= xutot1
	 tutot2+= xutot2
	 tutot3+= xutot3
	 tutot4+= xutot4
	 tutot5+= xutot5
	 tutot6+= xutot6
         xutot1:= xutot2:= xutot3:= xutot4:= xutot5:= xutot6:= xutot7:= 0
      endif	
   endfor
   if !xportot
      xctot:= ttot1
      xutot:= tutot1
   else
      xctot:= ctot	
      xutot:= utot	
   endif
   ? "Tot.."+t+str(ttot1,10,0)+t,;
     "%"+str(ttot1*100/ctot,6,2)+t,;
            str(ttot2,10,0)+t,;
	    "%"+str(ttot2*100/xctot,6,2)+t,;
            str(ttot3,10,0)+t,;
	    "%"+str(ttot3*100/xctot,6,2)+t,;
            str(ttot4,10,0)+t,;
	    "%"+str(ttot4*100/xctot,6,2)+t,;
            str(ttot5,10,0)+t,;
	    "%"+str(ttot5*100/xctot,6,2)+t,;
            str(ttot6,10,0)+t,;
	    "%"+str(ttot6*100/xctot,6,2)
   ? "Tot.."+t+str(tutot1,10,0)+t,;
	    "%"+str(tutot1*100/utot,6,2)+t,;
            str(tutot2,10,0)+t,;
	    "%"+str(tutot2*100/xutot,6,2)+t,;
            str(tutot3,10,0)+t,;
	    "%"+str(tutot3*100/xutot,6,2)+t,;
            str(tutot4,10,0)+t,;
	    "%"+str(tutot4*100/xutot,6,2)+t,;
            str(tutot5,10,0)+t,;
	    "%"+str(tutot5*100/xutot,6,2)+t,;
            str(tutot6,10,0)+t,;
	    "%"+str(tutot6*100/xutot,6,2)
   endprint()
   __x:= getlstarch()
   __run("libreoffice --calc "+__x)
////

enddo
return

Procedure cuadAbog2()
cls
xFec2:= date()
xFec1:= date()
xCancela:= "T"
xIncob:= "T"
While .t.
   @ 5,5 Say "Fecha Pase Desde:" Get xFec1
   @ 6,5 Say "           Hasta:" Get xFec2
   Read
   if lastkey()==27
      exit
   endif
   startprn(,1)
   aAbog:= {}
   cam_abo->(dbsetorder(2)) //CODOP+STR(NROCRED)+DTOS(FECHA)
   select caj_cred
   dbGoTop()
   While !Eof()
      if Propio$"S " .and. !empty(Fec2) .and. Fec2<=xFec2
            amov:= {} //donde 1) es el abogado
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
	    else
	       Error("error1")
	    endif
	    xsubind:= 0
	    xok:= .f.
	    if xini>0
  	       for i:= xini to len(aMov)
	          if aMov[i,4]>=xFec1 .and. aMov[i,4]<=xFec2
	             xok:= .t.
		     xsubind:= i
		     exit
	           endif
	       endfor
	    endif
            if xok
               //tomar deuda inicial
               mae_oper->(cmpReturn(Caj_cred->Codop,,1,.f.))
               mae_cred->(cmpReturn(Caj_cred->(Codop+Str(nrocred)),,3,.f.))
               xPrimCuota:= 0
               mDeuda:= 0
               xDeuda:= DeudaIni(@xPrimCuota)
	       aMov[xini,7]:= xDeuda
               mPagos:= 0
               xPagos:= 0
               cta_cte->(dbSetOrder(1))
               cta_Cte->(dbSeek(mae_cred->(codop+str(nroCred)),.f.))
               while cta_cte->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)))
                  if cta_cte->codint==2 .and. cta_cte->fecAlt >= aMov[xini,4]
		     for i:= len(aMov) to xini step -1
		        if aMov[i,4]<=cta_cte->fecAlt
		           aMov[i,8]+= cta_cte->(haber-debe)
			   exit
			endif
		     endfor
		  endif
                  cta_cte->(dbSkip())
               enddo

               //y ver total de gastos
               mGastos:= 0
               xGastos:= 0
               Gastoscr->(dbSetOrder(2))
               Gastoscr->(dbSeek(mae_cred->(codop+str(nroCred)),.f.))
               While Gastoscr->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)))
                  if Gastoscr->fecha>=aMov[xini,4]
		     for i:= len(aMov) to xini step -1
		        if aMov[i,4]<=gastoscr->fecha
		           aMov[i,9]+= gastoscr->monto
			   exit
			endif
		     endfor
                  endif
                  Gastoscr->(dbSkip())
               EndDo
	       for i:= xini+1 to len(aMov)
	          aMov[i,7]:= aMov[i-1,7]+aMov[i-1,9]-aMov[i-1,8]
		  if aMov[i,7]<0
		     aMov[i,7]:= 0
		  endif
	       endfor
	       for i:= xsubind to len(aMov)
	          xpos:= aScan(aAbog,{|x| x[1]==aMov[i,1] .and. x[2]==aMov[i,2]})
		  if xpos==0
		     xabog:= aMov[i,1]
		     xorig:= aMov[i,2]
		     aAdd(aAbog,{xabog,xorig,0,0,0,0,0,0,0,0,0,0,0,0,0})
		     xpos:= len(aAbog)
		  endif
		  aAbog[xpos,3]+= aMov[i,7] //deudas iniciales
		  aAbog[xpos,4]+= aMov[i,8] //pagos
		  aAbog[xpos,5]+= aMov[i,9] //gastos
		  if !empty(aMov[i,6]) //cancelacion
  		     aAbog[xpos,6]+= aMov[i,7] //sumo las deudas iniciales en las cancelaciones
		  else
		     if !empty(aMov[i,5]) //incobrable
  		        aAbog[xpos,7]+= aMov[i,7] //sumo las deudas inciales en incob.
		     else
		        if aMov[i,3]<>0 //traspasado
    		           aAbog[xpos,8]+= aMov[i,7] //sumo las deudas inciales en traspasados
			else
			   aAbog[xpos,9]+= aMov[i,7] //sumo las deudas iniciales en abogado
			endif
		     endif
		  endif	
	       endfor	
            endif
      endif
      dbSkip()
      work()
   endDo
   setcomp(.t.)
   ? "Periodo:",xfec1,xfec2,"Fecha",mydate()
   ? "----------------------------------------------------------------------------------------------------------------------------------"
   ? "ORIG.|DEUDA INI.|    GASTOS PORCENT|     PAGOS PORCENT| CANCELAC. PORCENT|INCOBRABLE PORCENT|TRASPASADO PORCENT|EN ABOGADO PORCENT"
   ? "----------------------------------------------------------------------------------------------------------------------------------"
   aAbog:= aSort(aAbog,,,{|x,y| str(x[1],2)+str(x[2],2)<str(y[1],2)+str(y[2],2)})
   ttot1:= ttot2:= ttot3:= ttot4:= ttot5:= ttot6:= ttot7:= 0
   xtot1:= xtot2:= xtot3:= xtot4:= xtot5:= xtot6:= xtot7:= 0
   for i:= 1 to len(aAbog)
      if i==1 .or. aAbog[i,1]<>aAbog[i-1,1]
        ? abogado->(cmpreturn(aAbog[i,1],{|| nombre},1,.f.))
      endif
      ? abogado->(cmpreturn(aAbog[i,2],{|| Left(nombre,5)},1,.f.))+"|"+;
        str(aAbog[i,3],10,2)+"|"+;
        str(aAbog[i,5],10,2),;
	"%"+str(aAbog[i,5]*100/aAbog[i,3],6,2)+"|"+;
        str(aAbog[i,4],10,2),;
	"%"+str(aAbog[i,4]*100/aAbog[i,3],6,2)+"|"+;
        str(aAbog[i,6],10,2),;
	"%"+str(aAbog[i,6]*100/aAbog[i,3],6,2)+"|"+;
        str(aAbog[i,7],10,2),;
	"%"+str(aAbog[i,7]*100/aAbog[i,3],6,2)+"|"+;
        str(aAbog[i,8],10,2),;
	"%"+str(aAbog[i,8]*100/aAbog[i,3],6,2)+"|"+;
        str(aAbog[i,9],10,2),;
	"%"+str(aAbog[i,9]*100/aAbog[i,3],6,2)
      xtot1+= aAbog[i,3]	
      xtot2+= aAbog[i,5]	
      xtot3+= aAbog[i,4]	
      xtot4+= aAbog[i,6]	
      xtot5+= aAbog[i,7]	
      xtot6+= aAbog[i,8]	
      xtot7+= aAbog[i,9]	
      if i==len(aAbog) .or. aAbog[i,1]<>aAbog[i+1,1]
	 ? "SubT.|"+str(xtot1,10,2)+"|"+;
	                 str(xtot2,10,2),;
                         "%"+str(xtot2*100/xtot1,6,2)+"|"+;
	                 str(xtot3,10,2),;
                         "%"+str(xtot3*100/xtot1,6,2)+"|"+;
	                 str(xtot4,10,2),;
                         "%"+str(xtot4*100/xtot1,6,2)+"|"+;
	                 str(xtot5,10,2),;
                         "%"+str(xtot5*100/xtot1,6,2)+"|"+;
	                 str(xtot6,10,2),;
                         "%"+str(xtot6*100/xtot1,6,2)+"|"+;
	                 str(xtot7,10,2),;
                         "%"+str(xtot7*100/xtot1,6,2)
         ? "----------------------------------------------------------------------------------------------------------------------------------"
         ttot1+= xtot1
	 ttot2+= xtot2
	 ttot3+= xtot3
	 ttot4+= xtot4
	 ttot5+= xtot5
	 ttot6+= xtot6
	 ttot7+= xtot7
         xtot1:= xtot2:= xtot3:= xtot4:= xtot5:= xtot6:= xtot7:= 0
      endif	
   endfor
   ? "Tot..|"+str(ttot1,10,2)+"|"+;
                   str(ttot2,10,2),;
                   "%"+str(ttot2*100/ttot1,6,2)+"|"+;
                   str(ttot3,10,2),;
                   "%"+str(ttot3*100/ttot1,6,2)+"|"+;
                   str(ttot4,10,2),;
                   "%"+str(ttot4*100/ttot1,6,2)+"|"+;
                   str(ttot5,10,2),;
                   "%"+str(ttot5*100/ttot1,6,2)+"|"+;
                   str(ttot6,10,2),;
                   "%"+str(ttot6*100/ttot1,6,2)+"|"+;
                   str(ttot7,10,2),;
                   "%"+str(ttot7*100/ttot1,6,2)
   ? "----------------------------------------------------------------------------------------------------------------------------------"
   setcomp(.f.)
   eject
   endprn()
enddo
return


Procedure LstCtrlCreJud()

xfec1:= xfec2:= myDate()
xabo:= 0
xCarta:= "N"

while .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "Fecha desde:" Get xfec1 valid !empty(xfec1)
   @ 7,6 Say "      hasta:" Get xfec2 valid xfec1<=xfec2
   @ 8,6 Say "Abogado:"  Get xAbo  Picture "999" Valid {|| xx:= AyuAbogado(@xAbo),Say(abogado->nombre,6,30),xx}
   @ 9,6 Say "Carta:" Get xCarta Picture "!" valid xCarta$"SN"
   Read
   if lastkey()==27
      exit
   endif
   h:= 1
   if xcarta=="N"
      startprn(,1)
   endif
   select infabog
   infabog->(dbSetOrder(1))
   set filter to !empty(nrosecreta)
   caj_cred->(dbGoTop())
   while caj_cred->(!eof())
      if empty(caj_cred->cancela) .and. empty(caj_cred->fec3) .and. caj_cred->fec2 >= xFec1 .and. caj_cred->fec2 <= xFec2
         auxabo:= enqueabo(caj_cred->abogado,xfec2,caj_cred->codop,caj_cred->nrocred)
	 if auxabo==xabo
            if xcarta=="N" .and. (h==1 .or. prow()>60)
               if h>1
                  eject
               endif
               ? "                               Emitido el:",date(),time()
               SetComp(.t.)
               ? "Listado de Creditos en abogado:",xabo,abogado->nombre,xfec1,xfec2,"      Hoja Nº",str(h++,3)
               ? "----------------------------------------------------------------------------------------------------------------------------------------"
               ? "Credito      Nombre                                        Deuda Ini. Fec.Pase      Pagos Ult.Pago Saldo U.P. Saldo Act. Juzg. Obs."
               ? "----------------------------------------------------------------------------------------------------------------------------------------"
                //123 12345678 123456789012345678901234567890123456789012345 1234567890 12345678 1234567890 12345678 1234567890 1234567890 12345
               SetComp(.f.)
            endif
            mae_Cred->(cmpReturn(caj_Cred->(Codop+Str(nroCred)),,3,.f.))
	    if xcarta=="N"
               //SetComp(.t.)
               //? caj_Cred->(Codop+"-"+Str(nroCred)),mae_cli->(cmpReturn(mae_cred->codsolic,{|| nombre},1,.f.))
            else
               mae_cli->(cmpReturn(mae_cred->codsolic,{|| nombre},1,.f.))
	    endif	
            Mae_oper->(cmpReturn(caj_cred->codop,,1,.f.))
            nnPagos:= nnGastos:= nnDeudaIni:= 0
            fecupag:= ctod("")
            daup:= 0
            xPuniJ:= JPunitorios(,@nnPagos,@nnGastos,@nnDeudaIni,@fecupag,@daup)
	    if xcarta=="N" .and. nnDeudaIni+nnGastos+xPuniJ-nnPagos<=10
               SetComp(.t.)
               ? caj_Cred->(Codop+"-"+Str(nroCred)),mae_cli->(cmpReturn(mae_cred->codsolic,{|| nombre},1,.f.))
	    endif
            if !empty(fecupag)
               daup:= nnDeudaIni+nnGastos+daup-nnPagos	
            else
               daup:= 0
            endif
            njuz:= 0
            if infabog->(dbSeek(Space(19)+Caj_cred->(Codop+Str(nrocred)),.f.,.t.))
               if SECRETAR->(cmpReturn(infabog->nrosecreta,,1,.f.))
                  njuz:= secretar->JUZGADO
               endif
            endif
	    if xcarta=="N" .and. nnDeudaIni+nnGastos+xPuniJ-nnPagos<=10
               ?? Str(nnDeudaIni),;
                  caj_cred->fec2,;
                  Str(nnPagos,10,2),;
                  fecupag,;
                  Str(daup,10,2),;
                  Str(nnDeudaIni+nnGastos+xPuniJ-nnPagos,10,2),;
                  Str(njuz,5)
               if !empty(caj_cred->cobrojud)
                  ?? " COB.EN FACIL"
               endif
               SetComp(.f.)
	    else
	       if !empty(fecupag) .and. daup<=200
	          if daup<=100
                     if daup<0
                        xtexto1:= "cien ($100.-)"
		     else
                        xtexto1:= "cien ($100.00)"
		     endif
		  else
		     xtexto1:= ""
		     GetNumLet(daup,2,50,50,50,'',@xtexto1,"","","")
		     xtexto1+= " ($"+alltrim(str(daup,10,2))+")"
	          endif		
                  nc:= 0
                  AddCarta(nc,mae_cli->codigo,"NOTIFICACION",mae_cred->codop,mae_cred->nrocred,0,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"LEGAL","CARTA DE NOTIFICACION UNICA",xtexto1)
               endif		
	    endif
	 endif
      endif
      caj_cred->(dbSkip())
      work()
   enddo
   select infabog
   set filter to
   if xcarta=="N"
      eject
      endprn()
   endif
enddo
Return

Procedure LstIncob()
local xop

xfec1:= xfec2:= myDate()

while .t.
   h:= 1
   nRecu(5,5,10,70)
   @ 6,6 Say "Fecha desde:" Get xfec1 valid !empty(xfec1)
   @ 7,6 Say "      hasta:" Get xfec2 valid xfec1<=xfec2
   Read
   if lastkey()==27
      exit
   endif
   xop:= confirm("Pase a Incobrable por?",{"Todos","Informe","Saldo Minimo","Sin Motivo","Informe y Saldo Minimo"})
   if xop==0
      loop
   endif
   startprn(,1)
   //SetOrientation(1)
   /*
   caj_cred->(dbSetOrder(1))
   caj_cred->(dbGoTop())
   While caj_cred->(!Eof())
      if caj_cred->Propio$"S " .and. empty(caj_cred->cancela) .and. caj_cred->fec3>=xfec1 .and. caj_cred->fec3<=xfec2
         //ver si es por saldo minimo
         sm:= .f.
         pi:= .f.
         sobs:= ""
         xbuscar:= space(19)+caj_cred->codop+str(caj_cred->nrocred)
         infabog->(dbSetOrder(1))
         if infabog->(dbSeek(xbuscar,.f.))
            while infabog->(!Eof() .and. xbuscar == tarjeta+codop+str(nrocredito))
               if "SALDO MIN"$upper(infabog->(obs1+obs2+obs3))
                  sm:= .t.
               endif
               if "POR INFO"$upper(infabog->(obs1+obs2+obs3))
                  pi:= .t.
               endif
               sobs+= alltrim(infabog->obs1)+" "
               sobs+= alltrim(infabog->obs2)+" "
               sobs+= alltrim(infabog->obs3)+" "
               infabog->(dbSkip())
            enddo
         endif
         do case
         case xop==1
            xok:= .t.
         case xop==2
            xok:= pi
         case xop==3
            xok:= sm
         case xop==4
            xok:= !pi .and. !sm
         case xop==5
            xok:= pi .and. sm
         endcase
         if xok
	    if h==1 .or. prow()>60
	       if h>1
	          eject()
	       endif
               ? "                               Emitido el:",date(),time()
	       ? "Listado de Incobrables            Hoja:",str(h++,3)
	       ? "Periodo:",xfec1,xfec2
	       do case
	       case xop==1
	          ?? " Todos"
	       case xop==2
		  ?? " Por Informe"
	       case xop==3
		  ?? " Por Saldo Minimo"
	       case xop==4
		  ?? " Pase Sin Motivo"
	       endcase
            endif
            setcomp(.t.)
            mae_Cred->(cmpReturn(caj_Cred->(Codop+Str(nroCred)),,3,.f.))
            ? caj_Cred->(Codop+"-"+Str(nroCred)),str(mae_cred->codsolic,8),mae_cli->(cmpReturn(mae_cred->codsolic,{|| nombre},1,.f.))
            //if pi
            //   ?? " P/INFO "
            //else
            //   ?? "        "
            //endif
            //if sm
            //   ?? " S.MIN. "
            //else
            //   ?? "        "
            //endif
	    //sobs:= alltrim(sobs)
	    //?? left(sobs,112)
	    //sobs:= alltrim(substr(sobs,113))
	    //while !empty(sobs)
	    //   ? left(sobs,185)
            //   sobs:= alltrim(substr(sobs,186))
            //enddo
            ? "DOMICILIO:",alltrim(mae_cli->DOMICILIO),alltrim(BARRIOS(mae_cli->BARRIO)),"CP",mae_cli->CODPOST,alltrim(mae_cli->LOCALIDAD)
            if !empty(mae_cli->emprecod)
               empresas->(cmpReturn(mae_cli->emprecod,,1,.f.))
               ? "   EMPRESA..:",alltrim(empresas->nombre),alltrim(empresas->domicilio),alltrim(Barrios(empresas->barrio)),"CP",empresas->codpost,alltrim(empresas->localidad)
            else
               if !Empty(mae_cli->Trab)
                  ? "   EMPRESA..:",alltrim(mae_cli->TRAB),alltrim(mae_cli->DIRT),"CP",mae_cli->CODT
               EndIf
            endif
            setcomp(.f.)
         endif
      endif
      caj_cred->(dbSkip())
   EndDo
   Eject
   */
   caj_tarj->(dbSetOrder(1))
   caj_tarj->(dbGoTop())
   While caj_tarj->(!Eof())
      if caj_tarj->Propio$"S " .and. empty(caj_tarj->cancela) .and. caj_tarj->fec3>=xfec1 .and. caj_tarj->fec3<=xfec2
         //ver si es por saldo minimo
         sm:= .f.
         pi:= .f.
         sobs:= ""
         tarjetas->(cmpreturn(caj_tarj->titular,,1,.f.))
         xbuscar:= tarjetas->ntarj+space(3)+str(0,10)
         infabog->(dbSetOrder(1))
         if infabog->(dbSeek(xbuscar,.f.))
            while infabog->(!Eof() .and. xbuscar == tarjeta+codop+str(nrocredito))
               if "SALDO MIN"$upper(infabog->(obs1+obs2+obs3))
                  sm:= .t.
               endif
               if "POR INFO"$upper(infabog->(obs1+obs2+obs3))
                  pi:= .t.
               endif
               sobs+= alltrim(infabog->obs1)+" "
               sobs+= alltrim(infabog->obs2)+" "
               sobs+= alltrim(infabog->obs3)+" "
               infabog->(dbSkip())
            enddo
         endif
         do case
         case xop==1
            xok:= .t.
         case xop==2
            xok:= pi .and. !sm
         case xop==3
            xok:= sm .and. !pi
         case xop==4
            xok:= !pi .and. !sm
         case xop==5
            xok:= pi .and. sm
         endcase
         if xok
	    if h==1 .or. prow()>60
	       if h>1
	          eject()
	       endif
	       ? "Listado de Incobrables",date(),"Hoja:",str(h++,3)
	       ? "Periodo:",xfec1,xfec2
	       do case
	       case xop==1
	          ?? " Todos"
	       case xop==2
		  ?? " Por Informe"
	       case xop==3
		  ?? " Por Saldo Minimo"
	       case xop==4
		  ?? " Pase Sin Motivo"
	       case xop==5
		  ?? " Por ambos motivos"
	       endcase
            endif
            setcomp(.t.)
            ? tarjetas->ntarj,mae_cli->(cmpReturn(caj_tarj->titular,{|| nombre},1,.f.))
	    /*
            if pi
               ?? " P/INFO "
            else
               ?? "        "
            endif
            if sm
               ?? " S.MIN. "
            else
               ?? "        "
            endif
            ?? sobs
	    */
            ? "DOMICILIO:",alltrim(mae_cli->DOMICILIO),alltrim(BARRIOS(mae_cli->BARRIO)),"CP",mae_cli->CODPOST,alltrim(mae_cli->LOCALIDAD)
            if !empty(mae_cli->emprecod)
               empresas->(cmpReturn(mae_cli->emprecod,,1,.f.))
               ? "   EMPRESA..:",alltrim(empresas->nombre),alltrim(empresas->domicilio),alltrim(Barrios(empresas->barrio)),"CP",empresas->codpost,alltrim(empresas->localidad)
            else
               if !Empty(mae_cli->Trab)
                  ? "   EMPRESA..:",alltrim(mae_cli->TRAB),alltrim(mae_cli->DIRT),"CP",mae_cli->CODT
               EndIf
            endif
            setcomp(.f.)
         endif
      endif
      caj_tarj->(dbSkip())
   EndDo
   SetOrientation()
   Eject
   EndPrn()
enddo
Return

Procedure LstSaldoHono()
local scr:= saveScreen()
fechadesde:= ctod("")
fechatope:= fstday(myDate())-1
while .t.
   //nRecu(5,5,10,70)
   //@ 6,6 Say "Fecha Desde:" Get FechaDesde
   //@ 7,6 Say "Fecha Hasta:" Get FechaTope
   //read
   //if lastkey()==27
   //   exit
   //endif
   //xop:= Confirm("Listar",{"Todos","Saldos en negativo"})
   //if xop==0
   //   loop
   //endif
   h:= 1
   startprn(,1)
   HonoCred->(dbSetOrder(1))
   tot1:= tot2:= tot3:= tot4:= 0
   caj_cred->(dbGoTop())
   while caj_cred->(!eof())
      if caj_cred->Propio$"S " .and. (caj_cred->abogado==20 .or. caj_cred->aboant==20) .and. empty(caj_cred->cancela) .and. empty(caj_cred->fec3)
         cod:= caj_cred->codop
         cre:= caj_cred->nrocred
         totcobej:= totcob:= totdesc:= 0

         aHono:= GetHono(cod,cre)
         visto:= "  "
         tothono1:= 0
         /*
         cta_hon2->(dbSetOrder(2))
         if cta_hon2->(cmpreturn(cod+str(cre,10),,2,.f.))
            visto:= "Ok"
            While Cta_Hon2->(!Eof() .and. codop==cod .and. nrocred==cre)
               tothono1+= Cta_Hon2->Monto
               Cta_Hon2->(dbSkip())
            enddo
         endif
         cta_hon2->(dbSetOrder(1))
         */
         cta_hono->(dbSetOrder(2))
         if cta_hono->(cmpreturn(cod+str(cre,10),,2,.f.))
            while cta_hono->(!eof() .and. codop==cod .and. nrocred==cre)
               if cta_hono->abogado==20
                  visto:= "Ok"
                  exit
               endif
               cta_hono->(dbskip())
            enddo
         endif
         titlh(@h)
         ? cod,str(cre,10),visto,"" //str(tothono1,10,2),visto,""
         if len(aHono)==0
            ?? "      *4"
         endif
         pc:= pcol()
         pv:= .t.
         for i:= 1 to len(aHono)

             //abogado cargado cobrado descuento saldo
             if aHono[i,1]==20
                if !pv
                   titlh(@h)
                   ? space(pc)
                endif
                pv:= .f.
                ?? str(aHono[i,1],3),str(aHono[i,2],10,2),str(aHono[i,3],10,2),;
                   str(aHono[i,2]-aHono[i,3],10,2)
                tot1+= aHono[i,2]
                tot2+= aHono[i,3]
              //  if round(tothono1,2)<>round(aHono[i,2],2)
              //     ?? " *1"
              //  endif
                if round(aHono[i,2]-aHono[i,3],2)<0
                   ?? " *2"
                   tot3+= aHono[i,2]-aHono[i,3]
                endif
              //  if round(tothono1-aHono[i,3],2)<0
              //     ?? " *3"
              //  endif
             endif
         endfor
      endif
      caj_cred->(dbSkip())
   enddo
   ? "Total de Honorarios:",str(tot1,10,2)
   ? "           Cobranza:",str(tot2,10,2)
   ? " Saldos en Negarivo:",str(tot3,10,2)
   eject
   endprn()
   exit
enddo
restore screen from scr
Return

procedure titlh(h)
if h==1 .or. prow()>60
   if h>1
      eject
   endif
   ? "                               Emitido el:",date(),time()
   ? "Listado de Control de Honorarios           Hoja:",Str(h++,3)
   ? "------------------------------------------------------"
   ? "Credito      Vto  Abo Honorarios Cobranzas       Saldo"
   ? "------------------------------------------------------"
endif
return

Procedure CredxJuz()
local scr:= saveScreen()
local njuz:= 0
local xabog:= 999
local xmodo:= "N"
while .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "Juzgado Nº" color ngetcolor(6) Get njuz Picture "99" valid njuz>0
   @ 7,6 Say "Abogado: (999-Todos)"  color ngetcolor(6) Get xAbog  Picture "999" Valid {|| xx:= xAbog==999 .or. AyuAbogado(@xAbog),Say(if(xAbog==999,"Todos los Abogados    ",abogado->nombre),6,30),xx}
   @ 8,6 Say "Incluye Cancelados e Incobrables" color ngetcolor(6) Get xModo Picture "!" valid xmodo$"SN"
   Read
   if lastkey()==27
      exit
   endif
   startprn(,1)
   ? "                               Emitido el:",date(),time()
   ? "Juzgado",str(njuz,2),"Abogado:",str(xAbog,3),if(xAbog==999,"Todos los Abogados    ",abogado->nombre)
   infabog->(dbSetOrder(3))
   infabog->(dbGotop())
   While infabog->(!eof())
      xdni:= infabog->dni
      xsen:= .t.
      while infabog->(!Eof() .and. dni==xdni)
         if xsen .and. !empty(infabog->nrosecreta) .and. infabog->fecha>=FecIniAct.and. SECRETAR->(cmpReturn(infabog->nrosecreta,,1,.f.)) .and. secretar->juzgado==njuz
            xsen:= .f.
            mae_cli->(cmpreturn(infabog->dni,,1,.f.))
            if empty(infabog->codop)
               if en_ajt(infabog->dni)
	          if xmodo=="S"
		     xok:= .t.
		  else
		     xok:= caj_tarj->(empty(cancela) .and. empty(fec3))
		  endif
	          if xok .and. (xAbog==999 .or. caj_tarj->abogado==xAbog)
		     setcomp(.t.)
                     ? infabog->dni,mae_cli->nombre
                     ?? "",abogado->(cmpreturn(caj_tarj->abogado,{|| nombre},1,.f.))
                     ?? "",infabog->tarjeta
		     setcomp(.f.)
		  endif
               endif
            else
               if en_ajc(infabog->codop,infabog->nrocredito)
	          if xmodo=="S"
		     xok:= .t.
		  else
		     xok:= caj_cred->(empty(cancela) .and. empty(fec3))
		  endif
	          if xok .and. (xAbog==999 .or. caj_cred->abogado==xAbog)
		     setcomp(.t.)
                     ? infabog->dni,mae_cli->nombre
                     ?? "",abogado->(cmpreturn(caj_cred->abogado,{|| nombre},1,.f.))
                     ?? "",infabog->codop,infabog->nrocredito
		     setcomp(.f.)
		  endif
               endif
            endif
         endif
         infabog->(dbSkip())
         work()
      enddo
   enddo
   eject
   endprn()
enddo
Restore Screen From scr
Return

Procedure LstCtasxAbo()
local scr:= saveScreen()
local xAbog:= 0
While .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "Abogado:"  color ngetcolor(6) Get xAbog  Picture "999" Valid {|| xx:= AyuAbogado(@xAbog),Say(abogado->nombre,6,30),xx}
   Read
   if lastkey()==27
      exit
   endif
   StartPrn(,1)
   alista:= {}
   Caj_Cred->(dbGoTop())
   While Caj_Cred->(!Eof())
      if Caj_cred->abogado==xAbog
         sCtas:= GetCtaJud(caj_cred->codop,caj_cred->nrocred,nil)
         if !empty(sCtas)
            mae_cred->(cmpreturn(caj_cred->(codop+str(nrocred)),,3,.f.))
            mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
            aAdd(aLista,{mae_cli->nombre,mae_cred->codsolic,AllTrim(caj_cred->codop)+" "+AllTrim(Str(caj_cred->nrocred)),sCtas})
         endif
      endif
      Caj_cred->(dbSkip())
      Work()
   EndDo
   Caj_Tarj->(dbGoTop())
   While Caj_tarj->(!Eof())
      if Caj_Tarj->abogado==xAbog
         sCtas:= GetCtaJud(nil,nil,caj_tarj->titular)
         if !empty(sCtas)
            mae_cli->(cmpreturn(caj_tarj->titular,,1,.f.))
            aAdd(aLista,{mae_cli->nombre,caj_tarj->titular,AllTrim(Str(caj_tarj->titular)),sCtas})
         endif
      endif
      Caj_tarj->(dbSkip())
      Work()
   EndDo
   h:= 1
   aLista:= aSort(aLista,,,{|x,y| x[1] < y[1]})
   for i:= 1 to len(aLista)
      if h==1 .or. prow()>60
         if h>1
            eject()
         endif
         ? "                               Emitido el:",date(),time()
         ? "Listado de Cuentas de Abogado:",abogado->nombre,"  Hoja:",str(h++,3)
         ? Replicate("-",80)
      endif
      ?
      setComp(.t.)
      ?? aLista[i,2],aLista[i,1],PadR(aLista[i,3],10),aLista[i,4]
      setComp(.f.)
   endfor
   Eject
   EndPrn()
Enddo
restore Screen From Scr
Return

Procedure SaldoDepJud()
local xfecP1
local xfecP2
local xabog
xfecP1:= fstday(myDate())
xfecP2:= myDate()
xabog:= 0
While .t.
   nRecu(5,5,11,70)
   @ 6,6 Say "Abogado:"  color ngetcolor(6) Get xAbog  Picture "999" Valid {|| xx:= AyuAbogado(@xAbog),Say(abogado->nombre,6,30),xx}
   @ 7,6 Say "Fecha desde:" color ngetcolor(6) Get xFecP1 valid !empty(xFecP1)
   @ 8,6 Say "      hasta:" color ngetcolor(6) Get xFecP2 valid xFecP1<=xFecP2
   read
   h:=1
   if lastkey()==27
      exit
   endif
   xorden:= Confirm("Ordenado por:",{"Credito","Nombre","Importe"})
   if xorden==0
      loop
   endif
   startprn(,1)
   aReng:= {}
   select depjud
   dbSetOrder(3)
   dbSeek(dtos(xFecP1),.t.)
   While !Eof() .and. Fecha<=xFecP2
      if importe>10
         xok:= .f.
         if !empty(codop)
            xok := en_ajc(codop,nrocred) .and. caj_cred->abogado==xabog
            if xok
               mae_cred->(cmpreturn(depjud->(codop+str(nrocred)),,3,.f.))
               mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
            endif
            xcta:= PadR(AllTrim(codop)+"/"+AllTrim(str(nrocred)),10)
         else
            xok := en_ajt(titular) .and. caj_tarj->abogado==xabog
            if xok
               mae_cli->(cmpreturn(depjud->titular,,1,.f.))
            endif
            xcta:= str(titular,10)
         endif
         if xok
            xpos:= aScan(aReng,{|x| x[1]==xcta .and. x[2]==ctabanc})
            if xpos==0
               aAdd(aReng,{xcta,ctabanc,MAE_CLI->NOMBRE,IMPORTE})
            else
               aReng[xpos,4]:= importe
            endif
         endif
      endif
      dbSkip()
   Enddo
   do case
   case xorden==1 // credito nombre importe
      aReng:= aSort(aReng,,,{|x,y| x[1]+x[2] < y[1]+y[2]})
   case xorden==2
      aReng:= aSort(aReng,,,{|x,y| x[3]+x[1]+x[2] < y[3]+y[1]+y[2]})
   case xorden==3
      aReng:= aSort(aReng,,,{|x,y| str(x[4],10,2)+x[1]+x[2] < str(y[4],10,2)+y[1]+y[2]})
   endcase
   For xpos:= 1 to len(aReng)
      titSalDepJud(@h,xAbog)
      ? aReng[xpos,1],aReng[xpos,2],aReng[xpos,3],str(aReng[xpos,4],7,2)
   EndFor
   Eject
   EndPrn()
Enddo
Return

function titSalDepJud(h,xAbog)
if h==1 .or. prow()>60
   if h>1
      eject
   endif
   ? nExpande(empresa),"                    Hoja Nº",Str(h,3)
   ?
   ? "Dr.:",abogado->(cmpreturn(xabog,{|| nombre},1,.f.))
   ?
   ? "                      Solicitamos se retiren los fondos de las siguientes"
   ? "cuentas cuyas ordenes de Banco Provincia de Cordoba entregamos."
   ?
   h++
endif
return

Procedure LstGIJ()
xFec2:= myDate()
xFec1:= myDate()
xAbog:= 0
xjuz:= " "
xgas:= " "
While .t.
   nRecu(4,4,9,70)
   @ 5,5 Say "Fecha Pase Desde:" Get xFec1
   @ 6,5 Say "           Hasta:" Get xFec2
   @ 7,5 Say "         Abogado:" Get xAbog Picture "99999" valid AyuAbogado(@xAbog)
   @ 8,5 Say " Juzgado (S/N/T):" Get xJuz Picture "!" valid xjuz$"SNT"
   @ 9,5 Say "  Gastos (S/N/T):" Get xGas Picture "!" valid xgas$"SNT"
   Read
   if lastkey()==27
      exit
   endif
   StartPrn(,1)
   h:= 1
   aDatos:= {}
   select infabog
   infabog->(dbSetOrder(1))
   set filter to !empty(nrosecreta)
   select caj_cred
   dbGoTop()
   While !Eof()
      if Propio$"S " .and. abogado==xAbog
         //ver cuando paso a abogado
         xFecAbog:= Fec2
         if xFecAbog >= xFec1 .and. xFecAbog <= xFec2 .and. empty(caj_cred->cancela) .and. empty(caj_cred->fec3)
            mae_cred->(cmpReturn(Caj_cred->(Codop+Str(nrocred)),,3,.f.))
            //y ver total de gastos
            xFechaGto:= ctod('')
            xGastos:= 0
            Gastoscr->(dbSetOrder(2))
            Gastoscr->(dbSeek(mae_cred->(codop+str(nroCred)),.f.))
            While Gastoscr->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)))
               if Gastoscr->codigo==2 .and. Gastoscr->fecha>=xFecAbog
                  if empty(xFechaGto)
                     xFechaGto:= Gastoscr->fecha
                  endif
                  xGastos+= gastoscr->monto
               endif
               Gastoscr->(dbSkip())
            EndDo
            xsec:= ""
            if infabog->(dbSeek(Space(19)+Caj_cred->(Codop+Str(nrocred)),.f.,.t.))
               if SECRETAR->(cmpReturn(infabog->nrosecreta,,1,.f.))
                  xsec:= secretar->(str(juzgado,2)+" "+SECRETARIA+" "+infabog->expediente)
               endif
            endif
            do case
            case xjuz=="T"
               xok:= .t.
            case xjuz=="S"
               xok:= !empty(xsec)
            case xjuz=="N"
               xok:= empty(xsec)
            endcase
            if xok
               do case
               case xgas=="T"
                  xok:= .t.
               case xgas=="S"
                  xok:= !empty(xgastos)
               case xgas=="N"
                  xok:= empty(xgastos)
               endcase
            endif
            if xok
               titGIJ(@h)
               SetComp(.t.)
               ? caj_cred->codop,caj_cred->nrocred,mae_cli->(cmpReturn(mae_cred->codsolic,{|| nombre},1,.f.)),xFecAbog,xFechaGto,Str(xGastos,10,2),xsec
               SetComp(.f.)
            endif
         endif
      endif
      dbSkip()
      work()
   endDo
   select caj_tarj
   dbGoTop()
   While !Eof()
      if Propio$"S " .and. abogado==xAbog
         //ver cuando paso a abogado
         xFecAbog:= Fec2
         if xFecAbog >= xFec1 .and. xFecAbog <= xFec2 .and. empty(caj_tarj->cancela) .and. empty(caj_tarj->fec3)
            //y ver total de gastos
            xFechaGto:= ctod('')
            xGastos:= 0
            Gastostr->(dbSetOrder(2))
            Gastostr->(dbSeek(caj_tarj->(str(titular)),.f.))
            While Gastostr->(!Eof() .and. titular==caj_tarj->titular)
               if Gastostr->codigo==2 .and. Gastostr->fecha>=xFecAbog
                  if empty(xFechaGto)
                     xFechaGto:= Gastostr->fecha
                  endif
                  xGastos+= gastostr->monto
               endif
               Gastostr->(dbSkip())
            EndDo
            xsec:= ""
            if infabog->(dbSeek(caj_tarj->ntarj,.f.,.t.))
               if SECRETAR->(cmpReturn(infabog->nrosecreta,,1,.f.))
                  xsec:= secretar->(str(juzgado,2)+" "+SECRETARIA+" "+infabog->expediente)
               endif
            endif
            do case
            case xjuz=="T"
               xok:= .t.
            case xjuz=="S"
               xok:= !empty(xsec)
            case xjuz=="N"
               xok:= empty(xsec)
            endcase
            if xok
               do case
               case xgas=="T"
                  xok:= .t.
               case xgas=="S"
                  xok:= !empty(xgastos)
               case xgas=="N"
                  xok:= empty(xgastos)
               endcase
            endif
            if xok
               titGIJ(@h)
               SetComp(.t.)
               ? Str(caj_tarj->titular,14),mae_cli->(cmpReturn(caj_tarj->titular,{|| nombre},1,.f.)),xFecAbog,xFechaGto,Str(xGastos,10,2),xsec
               SetComp(.f.)
            endif
         endif
      endif
      dbSkip()
      work()
   endDo
   select infabog
   set filter to
   eject
   endprn()
enddo
Return

Procedure titGIJ(h)
if h==1 .or. prow()>60
   if h>1
      eject
   endif
   ? "                               Emitido el:",date(),time()
   ? "Control de Gastos de Iniciacion de Juicio",str(h++,3)
   ? "Abogado:",abogado->(cmpreturn(xabog,{|| nombre},1,.f.))
   ? "Periodo:",xfec1,xfec2
   SetComp(.t.)
   ? "-----------------------------------------------------------------------------------------------------------------------------------------"
   ? "Credito        Deudor                                    Fecha    Gastos Inic.Juicio Juzgado"
   ? "-----------------------------------------------------------------------------------------------------------------------------------------"
//    123 1234567890 1234567890123456789012345678901234567890 12345678 12345678 1234567890
   SetComp(.f.)

endif
return

Procedure CredSinGastos()
xFec2:= myDate()
xFec1:= myDate()
xAbog:= 0
While .t.
   nRecu(4,4,8,70)
   @ 5,5 Say "Fecha Pase Desde:" Get xFec1
   @ 6,5 Say "           Hasta:" Get xFec2
   @ 7,5 Say "         Abogado:" Get xAbog Picture "99999" valid AyuAbogado(@xAbog)
   Read
   if lastkey()==27
      exit
   endif
   StartPrn(,1)
   h:= 1
   aDatos:= {}
   select caj_cred
   dbGoTop()
   While !Eof()
      if Propio$"S " .and. abogado==xAbog
         //ver cuando paso a abogado
         if !empty(Fec2)
            xFecAbog:= Fec2
         else
            xFecAbog:= FecAbog
         endif
         if xFecAbog >= xFec1 .and. xFecAbog <= xFec2 .and. empty(caj_cred->cancela) .and. empty(caj_cred->fec3)
            mae_cred->(cmpReturn(Caj_cred->(Codop+Str(nrocred)),,3,.f.))
            xPagos:= 0
            fup:= ctod("")
            cta_cte->(dbSetOrder(1))
            cta_Cte->(dbSeek(mae_cred->(codop+str(nroCred)),.f.))
            while cta_cte->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)))
               if cta_cte->codint==2 .and. cta_cte->fecAlt >= xFecAbog
                  xPagos+= cta_cte->(haber-debe)
                  if fup < cta_cte->fecAlt
                     fup:= cta_cte->fecAlt
                  endif
               endif
               cta_cte->(dbSkip())
            enddo
            //y ver total de gastos
            xgastos20 := .f.
            xGastos:= 0
            Gastoscr->(dbSetOrder(2))
            Gastoscr->(dbSeek(mae_cred->(codop+str(nroCred)),.f.))
            While Gastoscr->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)))
               if Gastoscr->codigo==2 .and. Gastoscr->fecha>=xFecAbog
                  xGastos+= gastoscr->monto
               endif
               if Gastoscr->fecha>=xFecAbog .and. gastoscr->monto > 20
                  xgastos20 := .t.
               endif
               Gastoscr->(dbSkip())
            EndDo
            if xGastos <= 0
               tituCSG(@h)
               SetComp(.t.)
               ? caj_cred->codop,caj_cred->nrocred,mae_cli->(cmpReturn(mae_cred->codsolic,{|| nombre},1,.f.)),xFecAbog,Str(xPagos,10,2),fup
               if xgastos20
                  ?? " <- C/GASTOS > 20"
               endif
               SetComp(.f.)
            endif
         endif
      endif
      dbSkip()
      work()
   endDo
   eject
   endprn()
enddo
Return

Procedure tituCSG(h)
if h==1 .or. prow()>60
   if h>1
      eject
   endif
   ? "                               Emitido el:",date(),time()
   ? "Listado de Creditos Sin Gastos Cargados",str(h++,3)
   ? "Abogado:",abogado->(cmpreturn(xabog,{|| nombre},1,.f.))
   ? "Periodo:",xfec1,xfec2
   SetComp(.t.)
   ? "------------------------------------------------------------------------------------"
   ? "Credito        Deudor                                    Fecha        Pagos Ult.Pago"
   ? "------------------------------------------------------------------------------------"
//    123 1234567890 1234567890123456789012345678901234567890 12345678 1234567890 12345678
   SetComp(.f.)

endif
return

Procedure TarjSinGastos()
xFec2:= myDate()
xFec1:= myDate()
xAbog:= 0
While .t.
   nRecu(4,4,8,70)
   @ 5,5 Say "Fecha Pase Desde:" Get xFec1
   @ 6,5 Say "           Hasta:" Get xFec2
   @ 7,5 Say "         Abogado:" Get xAbog Picture "99999" valid AyuAbogado(@xAbog)
   Read
   if lastkey()==27
      exit
   endif
   StartPrn(,1)
   h:= 1
   aDatos:= {}
   select caj_tarj
   dbGoTop()
   While !Eof()
      if Propio$"S " .and. abogado==xAbog
         //ver cuando paso a abogado
         if !empty(Fec2)
            xFecAbog:= Fec2
         else
            xFecAbog:= FecAbog
         endif
         if xFecAbog >= xFec1 .and. xFecAbog <= xFec2 .and. empty(caj_tarj->cancela) .and. empty(caj_tarj->fec3)
            xPagos:= 0
            fup:= ctod("")
            aj_tarj->(dbSetOrder(1))
            aj_tarj->(dbSeek(str(caj_tarj->titular),.f.))
            while aj_tarj->(!Eof() .and. titular==caj_tarj->titular)
               if aj_tarj->codint==2 .and. aj_tarj->fecmov >= xFecAbog
                  xPagos+= aj_tarj->(haber-debe)
                  if fup < aj_tarj->fecmov
                     fup:= aj_tarj->fecmov
                  endif
               endif
               aj_tarj->(dbSkip())
            enddo
            //y ver total de gastos
            xgastos20 := .f.
            xGastos:= 0
            Gastostr->(dbSetOrder(2))
            Gastostr->(dbSeek(str(caj_tarj->titular),.f.))
            While Gastostr->(!Eof() .and. titular==caj_tarj->titular)
               if Gastostr->codigo==2 .and. Gastostr->fecha>=xFecAbog
                  xGastos+= gastostr->monto
               endif
               if Gastostr->fecha>=xFecAbog .and. gastostr->monto > 20
                  xgastos20 := .t.
               endif
               Gastostr->(dbSkip())
            EndDo
            if xGastos <= 0
               tituTSG(@h)
               SetComp(.t.)
               ? caj_tarj->titular,mae_cli->(cmpReturn(caj_tarj->titular,{|| nombre},1,.f.)),xFecAbog,Str(xPagos,10,2),fup
               if xgastos20
                  ?? " <- C/GASTOS > 20"
               endif
               SetComp(.f.)
            endif
         endif
      endif
      dbSkip()
      work()
   endDo
   eject
   endprn()
enddo
Return

Procedure tituTSG(h)
if h==1 .or. prow()>60
   if h>1
      eject
   endif
   ? "                               Emitido el:",date(),time()
   ? "Listado de Tarjetas Sin Gastos Cargados",str(h++,3)
   ? "Abogado:",abogado->(cmpreturn(xabog,{|| nombre},1,.f.))
   ? "Periodo:",xfec1,xfec2
   SetComp(.t.)
   ? "------------------------------------------------------------------------------"
   ? "Titular  Deudor                                    Fecha        Pagos Ult.Pago"
   ? "------------------------------------------------------------------------------"
//    12345678 1234567890123456789012345678901234567890 12345678 1234567890 12345678
   SetComp(.f.)
endif
return

Procedure lstPrepJud()
Local Scr:= SaveScreen()
Local xFec1:= xFec2:= myDate()
Local xCont
Local xcod:= 0
Local xIncluye:= " "
While .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "Fecha desde:" Get xFec1 Valid !empty(xFec1)
   @ 7,6 Say "      hasta:" Get xFec2 Valid xFec2 >= xFec1
   @ 8,6 Say "Codigo:" Get xCod Picture "99999"
   @ 9,6 Say "Incluye Creditos en Abogado: (S/N/A)" Get xIncluye Picture "!" valid xIncluye$"SNA"
   Read
   if lastkey()==27
      exit
   endif
   StartPrn(,1)
   h:= 1
   prepjud->(dbSetOrder(3))
   if xcod<>0
      select accion
      set filter to codint==xcod
   endif
   accion->(dbGoTop())
   while accion->(!Eof())
      h:= 1
      xcont:= 0
      prepjud->(dbSeek(str(accion->codint)+dtos(xFec1),.t.))
      while prepjud->(!Eof() .and. codint==accion->codint .and. fecha<=xFec2)
         xsale:= .t.
         credenabo:= .f.
         tarjenabo:= .f.
         areng:= {}
         aAdd(aReng,"")
         pr:= len(aReng)
         areng[pr]+= dtoc(prepjud->fecha)+" "+str(prepjud->dni)+" "+mae_cli->(cmpReturn(prepjud->dni,{|| nombre},1,.f.))+" "+prepjud->mensaje+" "+prepjud->(n_WhoAmI(UserID))
         //mostrar creditos con saldo.
         mae_cred->(ordSetFocus(1))
         if mae_Cred->(cmpReturn(prepjud->Dni,,1,.f.))
            While mae_cred->(!Eof()) .and. mae_Cred->codSolic==prepjud->Dni
               if !mae_cred->propio$nopropio
                  if en_ajc(mae_cred->codop,mae_cred->nrocred)
                     if !str(caj_cred->abogado,1)$"045" .and. empty(caj_cred->cancela)
                        credenabo:= .t.
                     endif
                     if empty(caj_cred->cancela)
                        aAdd(aReng,"")
                        pr:= len(aReng)
                        areng[pr]+= alltrim(mae_cred->codop)+"/"+AllTrim(str(mae_Cred->nrocred))
                        if str(caj_cred->abogado,1)$"045"
                           areng[pr]+= " > Ex.Jud. - "
                        else
                           areng[pr]+= " > Abog."+alltrim(abogado->(cmpreturn(caj_cred->abogado,{|| nombre},1,.f.)))+" "+dtoc(caj_cred->fec2)+" - "
                        endif
                        //imprimo el ultimo pago
                        xfecup:= ctod('')
                        xpago:= 0
                        cta_cte->(dbSetOrder(1))
                        cta_cte->(dbSeek(caj_cred->(codop+str(nrocred,10)),.t.))
                        while cta_cte->(!Eof() .and. codop==caj_cred->codop .and. nrocred==caj_cred->nrocred)
                           if cta_cte->codint==2
                              if cta_cte->fecalt>xfecup
                                 xfecup:= cta_cte->fecalt
                                 xpago:= cta_cte->(haber-debe)
                              else
                                 if cta_cte->fecalt==xfecup
                                    xpago+= cta_cte->(haber-debe)
                                 endif
                              endif
                           endif
                           cta_cte->(dbSkip())
                        enddo
                        if !empty(xfecup)
                           areng[pr]+= " Ultimo Pago: "+dtoc(xfecup)+" "+str(xpago,10,2)
                        endif
                        xPrimCuota:= 0
                        xDeuda:= DeudaIni(@xPrimCuota)
                        areng[pr]+= " PASE POR: "+str(xDeuda,10,2)+" "
                     endif
                  else
                     if mae_cred->cuotAdeu>0
                        aAdd(aReng,"")
                        pr:= len(aReng)
                        aReng[pr]+= alltrim(mae_cred->codop)+"/"+AllTrim(str(mae_Cred->nrocred))+" - "
                        //imprimo el ultimo pago
                        xfecup:= ctod('')
                        xpago:= 0
                        cta_cte->(dbSetOrder(1))
                        cta_cte->(dbSeek(caj_cred->(codop+str(nrocred,10)),.t.))
                        while cta_cte->(!Eof() .and. codop==caj_cred->codop .and. nrocred==caj_cred->nrocred)
                           if cta_cte->codint==2
                              if cta_cte->fecalt>xfecup
                                 xfecup:= cta_cte->fecalt
                                 xpago:= cta_cte->(haber-debe)
                              else
                                 if cta_cte->fecalt==xfecup
                                    xpago+= cta_cte->(haber-debe)
                                 endif
                              endif
                           endif
                           cta_cte->(dbSkip())
                        enddo
                        if !empty(xfecup)
                           aReng[pr]+= " Ultimo Pago: "+dtoc(xfecup)+" "+str(xpago,10,2)
                        endif
                        xPrimCuota:= 0
                        xDeuda:= DeudaIni(@xPrimCuota)
                        aReng[pr]+= " PASE POR: "+str(xDeuda,10,2)+" "
                     endif
                  endif
               endif
               mae_Cred->(dbSkip())
            EndDo
         endif
         if tarjetas->(cmpreturn(prepjud->dni,,2,.f.))
            tarjetas->(cmpreturn(prepjud->dni,,1,.f.))
            //busco el ultimo pago
            xfecup:= ctod('')
            xpago:= 0
            xsaldo:= 0
            cta_tarj->(dbSetOrder(1))
            cta_tarj->(dbSeek(str(prepjud->dni),.f.))
            while cta_tarj->(!Eof() .and. titular==prepjud->dni)
               if cta_tarj->codint==2 .or. cta_tarj->codint==10
                  if cta_tarj->fecmov>xfecup
                     xfecup:= cta_tarj->fecmov
                     xpago:= cta_tarj->(haber-debe)
                  else
                     if cta_tarj->fecmov==xfecup
                        xpago+= cta_tarj->(haber-debe)
                     endif
                  endif
               endif
               xsaldo+= cta_tarj->(debe-haber)
               cta_tarj->(dbskip())
            enddo
            aj_tarj->(dbSetOrder(1))
            aj_tarj->(dbSeek(str(prepjud->dni),.f.))
            while aj_tarj->(!Eof() .and. titular==prepjud->dni)
               if aj_tarj->codint==2 .or. aj_tarj->codint==10
                  if aj_tarj->fecmov>xfecup
                     xfecup:= aj_tarj->fecmov
                     xpago:= aj_tarj->(haber-debe)
                  else
                     if aj_tarj->fecmov==xfecup
                        xpago+= aj_tarj->(haber-debe)
                     endif
                  endif
               endif
               aj_tarj->(dbskip())
            enddo
            if caj_tarj->(cmpreturn(prepjud->dni,,1,.f.))
               if str(caj_tarj->abogado,1)$"045"
                  aAdd(aReng,"")
                  pr:= len(aReng)
                  aReng[pr]+= "Tarjeta en Ex.Jud."
               else
                  tarjenabo:= .t.
                  aAdd(aReng,"")
                  pr:= len(aReng)
                  aReng[pr]+= "Tarjeta en Abogado:"+alltrim(abogado->(cmpreturn(caj_tarj->abogado,{|| nombre},1,.f.)))+" "+dtoc(caj_tarj->fec2)+" - "
               endif
            else
               if xsaldo>5 .or. !empty(xfecup)
                  aAdd(aReng,"")
                  pr:= len(aReng)
                  aReng[pr]+= "Tarjeta Cartera Activa"
               endif
            endif
            if !empty(xfecup)
               aReng[pr]+= " Ultimo Pago: "+dtoc(xfecup)+" "+str(xpago,10,2)
            endif
            if en_ajt(prepjud->dni)
               xDeuda:= 0
               xdDeuda:= 0
               fCierre:= ctod('')
               if !empty(caj_Tarj->fec2)
                  fecjuicio:= caj_tarj->fec2
               else
                  fecjuicio:= myDate()
               endif
               CalcuTarj(@fCierre,@xDeuda,fecjuicio,,,@xddeuda)
            else
               xDeuda:= 0
               xdDeuda:= 0
               fCierre:= ctod('')
               fecjuicio:= myDate()
               CalcuTarj(@fCierre,@xDeuda,fecjuicio,,,@xdDeuda)
            endif
            aReng[pr]+= " PASE POR $ "+str(xDeuda,10,2)+" U$S "+str(xdDeuda,10,2)+" VTO:"+left(tmes(lstday(fcierre)+1),3)+"-"+str(year(lstday(fcierre)+1),4)
         endif
         do case
         case accion->modo=="TC"
            do case
            case xincluye=="S"
               xsale:= credenabo .or. tarjenabo
            case xincluye=="N"
               xsale:= !credenabo .or. !tarjenabo
            endcase
         case accion->modo=="T "
            do case
            case xincluye=="S"
               xsale:= tarjenabo
            case xincluye=="N"
               xsale:= !tarjenabo
            endcase
         case accion->modo=="C "
            do case
            case xincluye=="S"
               xsale:= credenabo
            case xincluye=="N"
               xsale:= !credenabo
            endcase
         endcase
         if xsale
            for pr:= 1 to len(aReng)
               if h==1 .or. prow()>60
                  if h>1
                     eject
                  endif
                  ? "                               Emitido el:",date(),time()
                  ? "Listado de Preparacion:",accion->codint,accion->descrip
                  ? "Periodo:",xFec1,xFec2,"                Hoja Nº",str(h++,3)
                  SetComp(.t.)
                  ? "  Fecha     DNI   Nombre                                   Mensaje                                            Usuario"
                   //12345678 12345678 1234567890123456789012345678901234567890 12345678901234567890123456879012345678901234567890
                  SetComp(.f.)
               endif
               SetComp(.t.)
               ? aReng[pr]
               SetComp(.f.)
            endfor
         endif
         prepjud->(dbSkip())
         xcont++
      enddo
      if xcont>0
         ? "Cantidad:",str(xcont,5)
         Eject
      endif
      accion->(dbSkip())
   EndDo
   if xcod<>0
      select accion
      set filter to
   endif
   EndPrn()
enddo
Restore Screen From Scr
Return

Procedure Caratula()
nAbo1:= 0
nAbo2:= 0
nRecu(5,5,10,70)
@ 6,6 Say "Abogado Renunciante:" Get nAbo1 Picture "999" Valid AyuAbogado(@nAbo1) .and. nAbo1<>4
@ 7,6 Say "Abogado Nuevo......:" Get nAbo2 Picture "999" Valid AyuAbogado(@nAbo2) .and. nAbo2<>4 .and. nAbo2<>nAbo1
Read
if lastkey()<>27
   xabo1:= alltrim(abogado->(cmpreturn(nAbo1,{|| nombre},1,.f.)))
   xdomi1:= alltrim(abogado->domicilio)
   xabo2:= alltrim(abogado->(cmpreturn(nAbo2,{|| nombre},1,.f.)))
   xdomi2:= alltrim(abogado->domicilio)
   startprn(,1)
   setlpi(4)
   setcourier(.t.,8)
   setnegrita(.t.)
   ? '          CONVIENEN RENUNCIA PATROCINIO LETRADO,'
   ? '            CESION DE HONORARIOS PROFESIONALES'
   setcourier(.t.,12)
   setnegrita(.t.)
   ?
   ? '           Entre FACIL S.A., con domicilio legal en calle Avenida Colón  nro.  20  2do'
   ? '        subsuelo Locales A, B y C, representada en este acto por ISAAC MAWAS y por  la'
   ? '        otra parte el Dr. '+padr(xabo1,30,'-')+', con domicilio legal en calle'
   ? '        '+padr(xdomi1,25,'-')+', todos de esta ciudad de Córdoba han acordado por el'
   ? '        presente el siguiente convenio sujeto a las siguientes cláusulas  y  condicio-'
   ? '        nes: PRIMERO: El Dr. '+padr(xabo1,30,'-')+' renuncia el patrocinio le-'
   ? '        trado y poder de las causas judiciales que en anexo UNO se detallan individua-'
   ? '        lizándose la caratula, el juzgado y la secretaria actuante. SEGUNDO: La renun-'
   ? '        cia efectuada responde a cuestiones meramente  funcionales,  permaneciendo  el'
   ? '        letrado renunciante con la tramitación de otras causas encomendadas  oportuna-'
   ? '        mente. TERCERO: FACIL S.A presta conformidad con lo establecido anteriormente.'
   ? '        CUARTO: A los efectos procedimentales, y teniendo en cuenta el convenio que da'
   ? '        origen a la relación entre Facil S.A. y el letrado renunciante, se ha conveni-'
   ? '        do que el Dr. '+padr(xabo1,53,'-')+' presentará'
   ? '        en cada expediente renuncia a su intervención en los mismos.  QUINTO:  El  Dr.'
   ? '        '+padr(xabo1,30,'-')+' cede el cincuenta por ciento (50%) del  derecho'
   ? '        al cobro de sus honorarios profesionales por todas las instancias procesales a'
   ? '        favor del Dr. '+padr(xabo2,30,'-')+' conforme lo pautado en el  conve-'
   ? '        nio con FACIL S.A. SEXTO: Las partes manifiestan que luego de la  presentación'
   ? '        procesal nada tendrán que reclamarse por los juicios  mencionados.  CONFORMES:'
   ? '        Las partes suscriben dos ejemplares de un mismo tenor y efecto en la ciudad de'
   ? '        Córdoba a los '+str(day(myDate()),2)+' dias del mes de '+tmes(myDate())+' de '+str(year(myDate()),4)+'.-'
   eject
   endprn()
endif
return


Procedure CambAbog()
Local xFec1:= xFec2:= myDate()
nAbo1:= 0
nAbo2:= 0
cModo:= " "
While .t.
   nRecu(5,5,11,70)
   @ 6,6 Say "Fecha desde:" get xFec1
   @ 7,6 Say "      hasta:" get xFec2
//   @ 8,6 Say "Abogado Renunciante:" Get nAbo1 Picture "999" Valid AyuAbogado(@nAbo1) .and. nAbo1<>4
   @ 9,6 Say "Abogado Nuevo......:" Get nAbo2 Picture "999" Valid AyuAbogado(@nAbo2) .and. nAbo2<>4 .and. nAbo2<>nAbo1
   @10,6 Say "[C]arta/[A]nexo....:" Get cModo Picture "!" valid cModo$"CA"
   Read
   if lastkey()==27
      exit
   endif
   if cModo=="A"
      startprn(,1)
   endif
   h:= 1
   cam_abo->(dbSetOrder(3))
   cam_abo->(dbSeek(dtos(xFec1),.t.))
   while cam_abo->(!Eof() .and. fecha<=xFec2)
      //if cam_abo->abogant==nAbo1.and. cam_abo->abognue==nAbo2
      if cam_abo->abognue==nAbo2
         //es un cambio de abogado
         if cModo=="A"
            if h==1 .or. prow()>60
               if h>1
                  eject
               endif
               h++
               ? nExpande("ANEXO UNO")
               ?
               SetComp(.t.)
               ? "CARATULA                                         JUZGADO SECRETARIA"
               ? "-----------------------------------------------------------------------------------------------------------"
               SetComp(.f.)
            endif
            SetComp(.t.)
            if !empty(cam_abo->codop)
               mae_cred->(cmpreturn(cam_abo->(codop+Str(nrocred)),,3,.f.))
               mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
               ? "FACIL S.A. C/"+mae_cli->nombre,verjuzgado(space(19)+cam_abo->(codop+Str(nrocred)))
            else
               mae_cli->(cmpreturn(cam_abo->titular,,1,.f.))
               caj_tarj->(cmpreturn(cam_abo->titular,,1,.f.))
               ? "FACIL S.A. C/"+mae_cli->nombre,verjuzgado(caj_tarj->ntarj+space(3)+str(0,10))
            endif
            SetComp(.f.)
         else

            if rangos(cam_abo->abogNue,20,40)
               if !empty(cam_abo->codop)
                  mae_cred->(cmpreturn(cam_abo->(codop+Str(nrocred)),,3,.f.))
                  mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
                  CartaAboInt(,cam_abo->codop,cam_abo->nrocred,cam_abo->abogNue,cam_abo->Fecha)
               else
                  cartaAboInt(cam_abo->titular,,,cam_abo->abogNue,cam_abo->Fecha)
               endif
            else
               if !empty(cam_abo->codop)
                  mae_cred->(cmpreturn(cam_abo->(codop+Str(nrocred)),,3,.f.))
                  mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
                  cartacambioabog(,cam_abo->codop,cam_abo->nrocred,cam_abo->abogAnt,cam_abo->abogNue,cam_abo->Fecha)
               else
                  cartacambioabog(cam_abo->titular,,,cam_abo->abogAnt,cam_abo->abogNue,cam_abo->Fecha)
               endif
            endif
         endif
      endif
      cam_abo->(dbSkip())
   enddo
   if cModo=="A"
      eject
      endprn()
   endif
enddo
Return

Function CEsCedido(xCedid)
local rta:= .f.
local auxfecha
local aboant:= 0
if xCedid=="T"
   rta:= .t.
else
   cam_abo->(dbSetOrder(2))
   if cam_abo->(dbSeek(caj_cred->(codop+str(nrocred)),.f.,.t.))
      auxfecha:= cam_abo->fecha
      while cam_abo->(!bof() .and. caj_cred->(codop+str(nrocred))==codop+str(nrocred))
         if cam_abo->fecha>=auxfecha-5
	    aboant:= cam_abo->abogant
	 else
	    exit
	 endif
         cam_abo->(dbskip(-1))
      enddo
      if aboant==caj_cred->abogado
         rta:= .f.
      else
         rta:= !"^"+str(aboant,2)+"^"$"^ 0^ 4^ 5^ 6^30^"
      endif
   else
      rta:= .f.
   endif
   if xCedid=="N"
      rta:= !rta
   endif
endif
Return rta


Function CFecPase(xAboOrig)
Local rta:= caj_cred->fecabog
cam_abo->(dbSetOrder(2))
if cam_abo->(dbSeek(caj_cred->(codop+str(nrocred)),.f.,.t.))
   rta:= max(rta,cam_abo->fecha)
endif
if xAboOrig<>nil .and. cam_abo->abogant<>xAboOrig
   rta:= ctod('')
endif
Return rta

Function cualabog(rabog,xFec1,xFec2)
Local rta:= ctod("")
local xini
local xabogant
local xabognue
local amov
local i
local xsubind
local xok
rabog:= 0
            amov:= {} //donde 1) es el abogado
	              //      2) es el origen
		      //      3) es el destino
		      //      4) es la fecha de movimiento
		      //      5) es el pase a incob
		      //      6) es la cancelacion
		      //      7) es la deuda inicial
		      //      8) pagos
		      //      9) gastos
	    xini:= 0
            cam_abo->(dbSetOrder(2))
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
	       rta:= aMov[xsubind,4]
	       rabog:= aMov[xsubind,1]
	    endif
Return rta

Function TFecPase()
Local rta:= caj_tarj->fecabog
cam_abo->(dbSetOrder(1))
if cam_abo->(dbSeek(str(caj_tarj->titular),.f.,.t.))
   rta:= max(rta,cam_abo->fecha)
endif
Return rta

Function TrasLegTar()
local scr:= saveScreen(),op,h
xfec1:= xfec2:= myDate()
aRegistros:= {}
xAbogado:= 0
xCance:= " "
xIncob:= " "
xJudic:= " "
xExtra:= " "
xPg:= " "
xSaldoaHoy:= "S"
xFPag := myDate()
xFPag_desde:= ctod("")
xNRP := myDate()
While .t.
   h:=1
   nRecu(10,10,23,70)
   @ 11,11 Say "Fecha Desde:" Color nGetColor(6) get xfec1 valid !Empty(xfec1)
   @ 12,11 Say "Fecha Hasta:" Color nGetColor(6) get xfec2 valid xFec2>=xfec1
   @ 13,11 Say "Abogado (999->todos):" Color nGetColor(6) get xAbogado Picture "999" valid {|| xx:= if(xAbogado==999,.t.,AyuAbogado(@xAbogado)),Say(abogado->nombre),xx }
   @ 14,11 Say "Cancelados (S/N/T):" Color nGetColor(6) get xCance Picture "!" valid xCance$"SNT"
   @ 15,11 Say "Incobrables(S/N/T):" Color nGetColor(6) get xIncob Picture "!" valid xIncob$"SNT"
   @ 16,11 Say "Judiciales (S/N/T):" Color nGetColor(6) get xJudic Picture "!" valid xJudic$"SNT"
   @ 17,11 Say "ExtraJudic (S/N/T):" Color nGetColor(6) get xExtra Picture "!" valid xExtra$"SNT"
   @ 19,11 Say "Incluye Pagos (S/N/D):" Color nGetColor(6) get xPg Picture "!" valid xPg$"SND"
   @ 20,11 Say "Pagos Desde:" Color nGetColor(6) get xFPag_desde when xPg<>"N"
   @ 20,33 Say "Hasta:" Color nGetColor(6) get xFPag when xPg<>"N" valid xFPag>=xFPag_desde
   @ 21,11 Say "No registra pagos desde:" Color nGetColor(6) get xNRP when xPg<>"N"
   @ 22,11 Say "Saldo a Hoy:" Color nGetColor(6) get xSaldoaHoy Picture "!" valid xSaldoaHoy$"SN"
   Read
   if lastkey()==27
      exit
   endif
   op:= Confirm("Seleccione pase a ->",{"DEP.LEGALES  ",;
                                        "EX.JUDICIAL  ",;
                                        "JUDICIALES   ",;
                                        "INCOBRABLES  ",;
                                        "CANCELACIONES",;
                                        "PASE ABOGADO "},10,40,"M")
   if lastkey()==27
      loop
   endif
   xxord:= confirm('Orden Por',{'DNI','NOMBRE','TARJETA'})
   if xxord==0
      loop
   endif
   if xAbogado==999
      subtit:= "TODOS LOS ABOGADOS - "
   else
      subtit:= "ABOGADO: "+allTrim(abogado->nombre)+" - "
   endif
   do case
   case xcance=="S"
      subtit+= "CANCELADOS - "
   case xcance=="N"
      subtit+= "SIN CANCELAR - "
   endcase
   do case
   case xincob=="S"
      subtit+= "INCOBRABLES - "
   case xincob=="N"
      subtit+= "NO INCOBRABLES - "
   endcase
   do case
   case xjudic=="S"
      subtit+= "EN JUICIO - "
   case xjudic=="N"
      subtit+= "SIN JUICIO - "
   endcase
   do case
   case xExtra=="S"
      subtit+= "EXTRAJUD. - "
   case xExtra=="N"
      subtit+= "SIN EXTRAJUD. - "
   endcase
   do case
   case xPG=="S"
      subtit+= "GASTOS Y PAGOS SIN DETALLAR - "
   case xPG=="D"
      subtit+= "DETALLE DE PAGOS Y GASTOS - "
   endcase
   do case
      case op==1 //DEP.LEGALES
         saux:= {|| rangos(caj_tarj->fecha,xfec1,xfec2) .and. (xAbogado==999 .or. caj_tarj->abogado==xAbogado) .and. Ctrl(xCance,caj_tarj->cancela) .and. Ctrl(xIncob,caj_tarj->fec3) .and. Ctrl(xJudic,caj_tarj->fec2) .and. Ctrl(xExtra,caj_tarj->fec1)}
      case op==2 //ex.judicial
         saux:= {|| rangos(caj_tarj->fec1,xfec1,xfec2) .and. (xAbogado==999 .or. caj_tarj->abogado==xAbogado) .and. Ctrl(xCance,caj_tarj->cancela) .and. Ctrl(xIncob,caj_tarj->fec3) .and. Ctrl(xJudic,caj_tarj->fec2) .and. Ctrl(xExtra,caj_tarj->fec1)}
      case op==3 //judicial
         saux:= {|| rangos(caj_tarj->fec2,xfec1,xfec2) .and. (xAbogado==999 .or. caj_tarj->abogado==xAbogado) .and. Ctrl(xCance,caj_tarj->cancela) .and. Ctrl(xIncob,caj_tarj->fec3) .and. Ctrl(xJudic,caj_tarj->fec2) .and. Ctrl(xExtra,caj_tarj->fec1)}
      case op==4 //incob
         saux:= {|| rangos(caj_tarj->fec3,xfec1,xfec2) .and. (xAbogado==999 .or. caj_tarj->abogado==xAbogado) .and. Ctrl(xCance,caj_tarj->cancela) .and. Ctrl(xIncob,caj_tarj->fec3) .and. Ctrl(xJudic,caj_tarj->fec2) .and. Ctrl(xExtra,caj_tarj->fec1)}
      case op==5 //cancelaciones
         saux:= {|| rangos(caj_tarj->cancela,xfec1,xfec2) .and. (xAbogado==999 .or. caj_tarj->abogado==xAbogado) .and. Ctrl(xCance,caj_tarj->cancela) .and. Ctrl(xIncob,caj_tarj->fec3) .and. Ctrl(xJudic,caj_tarj->fec2) .and. Ctrl(xExtra,caj_tarj->fec1)}
      case op==6 //pases de abogado
         saux:= {|| rangos(tfecpase(),xfec1,xfec2) .and. (xAbogado==999 .or. caj_tarj->abogado==xAbogado) .and. Ctrl(xCance,caj_tarj->cancela) .and. Ctrl(xIncob,caj_tarj->fec3) .and. Ctrl(xJudic,caj_tarj->fec2) .and. Ctrl(xExtra,caj_tarj->fec1)}
   endCase
   tot1:= tot2:= tot3:= tot4:= tot5:= 0
   auxsaldohoy:= 0
   aRegistros:= {}
   xpagostot:= 0
   ejxpagostot:= 0
   xgastostot:= 0
   xDeudas:= 0
   aj_tarj->(dbSetOrder(1))
   caj_tarj->(dbGoTop())
   While caj_Tarj->(!Eof())
      if eval(saux)
         xdeuda:= caj_tarj->deuda
         if caj_tarj->deudajudi<>0 .and. !empty(caj_tarj->fecjudi)
            xdeuda:= caj_tarj->deudajudi
         else
	         cuentas->(dbsetorder(2))
            if cuentas->(dbseek(caj_tarj->ntarj,.f.,.t.))//veo si fue a nudelman
               xdeuda:= cuentas->saldo
            endif
	         cuentas->(dbsetorder(1))
         endif
         tarjetas->(cmpreturn(caj_tarj->titular,,1,.f.))
	      mae_cli->(cmpReturn(caj_Tarj->titular,{|| nombre},1,.f.))
	      aAdd(aRegistros,{{""},caj_tarj->titular,left(mae_cli->nombre,28),caj_tarj->ntarj,.f.})
	      rpos:= len(aRegistros)
	      aRegistros[rpos,1,1]:= caj_tarj->ntarj+' '+str(tarjetas->nrosol,6)+' '+left(mae_cli->nombre,28)+' ';
           +dtoc(caj_Tarj->fecha)+' ';
           +dtoc(tFecPase())+' ';
           +dtoc(caj_Tarj->fec1)+' ';
           +dtoc(caj_Tarj->fec2)+' ';
           +dtoc(caj_Tarj->fec3)+' ';
           +dtoc(caj_Tarj->cancela)+' ';
           +str(xdeuda,10,2)+' ';
           +abogado->(cmpReturn(caj_Tarj->abogado,{|| left(nombre,6)},1,.f.))+' ';
	        +left(jestado(),6)

         auxsaldo:= 0
         if xpg$"SD"
            xpagos:= 0
            xgastos:= 0
            fecultp:= ctod('')
            ejxpagos:= 0
            ejfecultp:= ctod('')
            cta_tarj->(dbSetOrder(1))
            cta_tarj->(dbSeek(str(caj_tarj->titular),.f.))
            while cta_Tarj->(!Eof() .and. titular==caj_Tarj->titular)
               if cta_tarj->fecmov>=xFPag_desde .and. cta_tarj->fecmov<=xFPag
                  if (cta_tarj->codint==2 .or. cta_tarj->codint==10) .and. left(cta_tarj->nrorec,2)$"^B3^B5^"
					aRegistros[rpos,5]:= .t.
                     if xpg=="D"
               			aAdd(aRegistros[rpos,1],"")
		                  rrpos:= len(aRegistros[rpos,1])
		                  aRegistros[rpos,1,rrpos]+= "+----> EJ "+dtoc(cta_tarj->fecmov)+' '+str(cta_Tarj->(haber-debe),10,2)
                     endif
                     ejfecultp:= cta_Tarj->fecmov
                     ejxpagos+= cta_Tarj->(haber-debe)
                  endif
                  auxsaldo+= cta_tarj->(debe-haber)
               endif
               cta_Tarj->(dbSkip())
            enddo
            aj_tarj->(dbSeek(str(caj_tarj->titular),.f.))
            while aj_Tarj->(!Eof() .and. titular==caj_Tarj->titular)
               if aj_tarj->fecmov>=xFPag_desde .and. aj_tarj->fecmov<=xFPag
                  if aj_tarj->codint==2
					aRegistros[rpos,5]:= .t.
      		         if !empty(caj_Tarj->fecabog)
			               xdesde:= caj_Tarj->fecabog
		               else
		                  xdesde:= caj_Tarj->fec2
		               endif
                     if xpg=="D"
			               aAdd(aRegistros[rpos,1],"")
		                  rrpos:= len(aRegistros[rpos,1])
			               if aj_tarj->fecmov<xdesde .or. empty(xdesde)
		    	               aRegistros[rpos,1,rrpos]+= "+----> AE "+dtoc(aj_tarj->fecmov)+' '+str(aj_Tarj->(haber-debe),10,2)
			               else
		    	               aRegistros[rpos,1,rrpos]+= "+----> JU "+dtoc(aj_tarj->fecmov)+' '+str(aj_Tarj->(haber-debe),10,2)
			               endif
                     endif
		               if aj_tarj->fecmov<xdesde .or. empty(xdesde)
                        ejfecultp:= aj_Tarj->fecmov
                        ejxpagos+= aj_Tarj->(haber-debe)
		               else
                        fecultp:= aj_Tarj->fecmov
                        xpagos+= aj_Tarj->(haber-debe)
		               endif
                  endif
                  if aj_tarj->codint==9 .or. aj_tarj->codint==3
                     if xpg=="D"
			               aAdd(aRegistros[rpos,1],"")
		                  rrpos:= len(aRegistros[rpos,1])
		                  aRegistros[rpos,1,rrpos]+= "+----> GT "+dtoc(aj_tarj->fecmov)+' '+str(aj_Tarj->(debe-haber),10,2)+"  GASTO "
                     endif
                     xgastos+= aj_Tarj->(debe-haber)
                  endif
               endif
               aj_Tarj->(dbSkip())
            enddo

            if xSaldoaHoy=="S"
               aDatos:= {}

               _obs:= ""
               xda:= 0
               xfda:= ctod("")
               xuda:= ""

               auxrn:= caj_tarj->(recno())

               mSaldo:= Saldo_AJT(caj_tarj->titular,tarjetas->ntarj,@aDatos,.f.,@xda,@xfda,@xuda)

               caj_tarj->(dbgoto(auxrn))
               caj_tarj->(dbSetOrder(1))
               aj_tarj->(dbSetOrder(1))
            
               _mc:= str(aDatos[1],10,2)
               auxsaldohoy+= aDatos[1]
            else
               _mc:= str(xdeuda+xgastos-xpagos-ejxpagos,10,2)
            endif
   
            if xpg=="S"
	            rrpos:= len(aRegistros[rpos,1])
	            aRegistros[rpos,1,rrpos]+= " "+Str(ejxpagos,8,2)+' '+dtoc(ejfecultp)+" "+Str(xpagos,8,2)+' '+dtoc(fecultp)+' '+Str(xgastos,7,2)
               if xabogado==4 .or. xabogado==5
  	               aRegistros[rpos,1,rrpos]+= " "+str(auxsaldo,7,2)
               endif
            else
	            if ejxpagos>0
	    	         aAdd(aRegistros[rpos,1],"")
	    	         rrpos:= len(aRegistros[rpos,1])
	    	         aRegistros[rpos,1,rrpos]+= "+----> TOTAL EJ.  "+' '+Str(ejxpagos,10,2)
	            endif
	            if xpagos>0
	    	         aAdd(aRegistros[rpos,1],"")
	    	         rrpos:= len(aRegistros[rpos,1])
	    	         aRegistros[rpos,1,rrpos]+= "+----> TOTAL JUD. "+' '+Str(xpagos,10,2)
	            endif
	            if xgastos>0
	    	         aAdd(aRegistros[rpos,1],"")
	    	         rrpos:= len(aRegistros[rpos,1])
	    	         aRegistros[rpos,1,rrpos]+= "+----> TOTAL GTOS."+' '+Str(xgastos,10,2)
		         endif
            endif
	         rrpos:= len(aRegistros[rpos,1])
	         aRegistros[rpos,1,rrpos]+= " "+_mc
            xpagostot+= xpagos
	         ejxpagostot+= ejxpagos
            xgastostot+= xgastos
            xdeudas+= xdeuda
         endif
         if !empty(caj_tarj->fecha)
            tot1++
         endif
         if !empty(caj_Tarj->fec1)
            tot2++
         endif
         if !empty(caj_Tarj->fec2)
            tot3++
         endif
         if !empty(caj_Tarj->fec3)
            tot4++
         endif
         if !empty(caj_Tarj->cancela)
            tot5++
         endif
      endif
      caj_tarj->(dbSkip())
   EndDo
   //ordenar 
   StartPrn(,1)
   setOrientation(1)
   aRegistros:= asort(aRegistros,,,{|x,y| x[xxord+1]<y[xxord+1]})

	for rpos:= 1 to len(aRegistros)   
		//if aRegistros[rpos,5]
			for rrpos:= 1 to len(aRegistros[rpos,1])
				tTrasLegTar(@h,op,subtit)
				SetComp(.t.)
				? aRegistros[rpos,1,rrpos]
				SetComp(.f.)
			endfor
		//endif
	endfor
   SetComp(.t.)
   ? "Cantidad de Registros:",str(tot1,8)," Judiciales:",str(tot3,8)," Incob.",str(tot4,8)," Tot.Canc.",str(tot5,8)
   SetComp(.f.)
   if xPg$"SD"
      ?
      ? "TOTAL DE DEUDAS ->",Str(xdeudas,12,2)
      ?
      ? "TOTAL DE PAGOS EJ>",Str(ejxPagosTot,12,2)
      ?
      ? "TOTAL DE PAGOS JU>",Str(xPagosTot,12,2)
      ?
      ? "TOTAL DE GASTOS ->",Str(xGastosTot,12,2)
      ?
      ? "TOTAL DE SALDOS ->",Str(xDeudas+xGastosTot-xPagosTot-ejxpagostot,12,2)
      if xSaldoaHoy=="S"
         ?
         ? "TOTAL SALDO A HOY ->",Str(auxsaldohoy,12,2)
      endif
   EndIf
   Eject
   EndPrn()
enddo
Restore Screen From Scr
Return

Function tTrasLegTar(h,op,subtit)
if h==1 .or. prow()>40
   if h>1
      eject
   endif
   ? "                               Emitido el:",date(),time()
   ? nExpande("TARJETAS EN LEGALES")
   do case
      case op==1 //DEP.LEG
         ? nNegrita("LISTADO DE DEP.LEGAL ")
      case op==2 //ex.judicial
         ? nNegrita("LISTADO DE EXTRA JUDICIAL")
      case op==3 //judicial
         ? nNegrita("LISTADO DE JUDICIALES")
      case op==4 //incob
         ? nNegrita("LISTADO DE INCOBRABLES")
      case op==5 //cancelaciones
         ? nNegrita("LISTADO DE CANCELACIONES")
   endCase
   ? nNegrita("PERIODO: "+DTOC(xFec1)+" - "+DTOC(xFec2)+"                  HOJA:"+Str(h,3))
   ? nComprime(subtit)
   ?
   SetComp(.t.)
   ? "      TARJETA       N§SOL.               CLIENTE        DEP.LEG. ABOGADO  EX.JUD.  JUDICIAL INCOBRA. CANCELA. DEUDA INI.  ABOG. SITUA. PAG.ExJ. ULT.PAGO PAG.JUD. ULT.PAGO  GASTOS      SALDO"
//    1234567890123456789 123456 1234567890123456789012345678 12345678 12345678 12345678 12345678 12345678 12345678 1234567890 123456 123456 12345678 12/12/12 12345678 12/12/12 1234567 1234567890
   SetComp(.f.)
   h++
endif
Return

////////////////////////////////////////////////
Function CTExJud()
local scr:= saveScreen(),op,h
xfec1:= xfec2:= myDate()
xAbogado:= 0
xCance:= " "
xIncob:= " "
xJudic:= " "
xExtra:= " "
xPg:= " "
xFPag := myDate()
While .t.
   h:=1
   nRecu(10,10,21,70)
   @ 11,11 Say "Fecha Desde:" Color nGetColor(6) get xfec1 valid !Empty(xfec1)
   @ 12,11 Say "Fecha Hasta:" Color nGetColor(6) get xfec2 valid xFec2>=xfec1
   @ 14,11 Say "Cancelados (S/N/T):" Color nGetColor(6) get xCance Picture "!" valid xCance$"SNT"
   @ 15,11 Say "Incobrables(S/N/T):" Color nGetColor(6) get xIncob Picture "!" valid xIncob$"SNT"
   @ 19,11 Say "Incluye Pagos (S/N/D):" Color nGetColor(6) get xPg Picture "!" valid xPg$"SND"
   Read
   if lastkey()==27
      exit
   endif
   op:= 1
   if lastkey()==27
      loop
   endif
   subtit:= "EXTRAJUDICIAL"
   do case
   case xcance=="S"
      subtit+= "CANCELADOS - "
   case xcance=="N"
      subtit+= "SIN CANCELAR - "
   endcase
   do case
   case xincob=="S"
      subtit+= "INCOBRABLES - "
   case xincob=="N"
      subtit+= "NO INCOBRABLES - "
   endcase
   do case
   case xPG=="S"
      subtit+= "GASTOS Y PAGOS SIN DETALLAR - "
   case xPG=="D"
      subtit+= "DETALLE DE PAGOS Y GASTOS - "
   endcase
   saux:= {|| rangos(caj_tarj->fecha,xfec1,xfec2) .and. (str(caj_tarj->abogado,1)$"045") .and. Ctrl(xCance,caj_tarj->cancela) .and. Ctrl(xIncob,caj_tarj->fec3)}
   tot1:= tot2:= tot3:= tot4:= tot5:= 0
   StartPrn(,1)
   setOrientation(1)
   aStru:= {}
   aAdd(aStru,{"DNI"       ,"N", 8, 0})
   aAdd(aStru,{"CODOP"     ,"C", 3, 0})
   aAdd(aStru,{"NROCRED"   ,"N",10, 0})
   aAdd(aStru,{"TITULAR"   ,"N", 8, 0})
   aAdd(aStru,{"NTARJ"     ,"C",19, 0})
   aAdd(aStru,{"FECHA"     ,"D", 8, 0})
   aAdd(aStru,{"CANCELA"   ,"D", 8, 0})
   aAdd(aStru,{"DEUDA"     ,"N",10, 2})
   aAdd(aStru,{"TREC"      ,"N",10, 0})
   aAdd(aStru,{"CREC"      ,"N",10, 0})
   auxdbf:= getnomdbfaux("AUX",".DBF")
   dbCreate(auxdbf,aStru)
   nuse(auxdbf,{},.f.,.t.,,"TEMPO")
   auxntx:= getnomdbfaux("AUX",".NTX")
   index on DNI to (auxntx)
   xpagostot:= 0
   xgastostot:= 0
   xDeudas:= 0
   aj_tarj->(dbSetOrder(1))
   caj_tarj->(dbGoTop())
   While caj_Tarj->(!Eof())
      if eval(saux)
         xdeuda:= caj_tarj->deuda
         if caj_tarj->deudajudi<>0 .and. !empty(caj_tarj->fecjudi)
            xdeuda:= caj_tarj->deudajudi
         else
	    cuentas->(dbsetorder(2))
            if cuentas->(dbseek(caj_tarj->ntarj,.f.,.t.))//veo si fue a nudelman
               xdeuda:= cuentas->saldo
            endif
	    cuentas->(dbsetorder(1))
         endif
         tempo->(ndbAppend())
         tempo->DNI      := caj_tarj->titular
         tempo->TITULAR  := caj_tarj->titular
         tempo->NTARJ    := caj_tarj->ntarj
         tempo->FECHA    := caj_tarj->fecha
         tempo->CANCELA  := caj_tarj->cancela
         tempo->DEUDA    := xdeuda
         tempo->TREC     := caj_tarj->(recno())
      endif
      caj_tarj->(dbSkip())
   EndDo

   saux:= {|| caj_cred->propio$" S" .and. rangos(caj_cred->fecha,xfec1,xfec2) .and. (str(caj_cred->abogado,1)$"045") .and. Ctrl(xCance,caj_cred->cancela) .and. Ctrl(xIncob,caj_cred->fec3)}
   caj_cred->(dbGoTop())
   While caj_cred->(!Eof())
      if eval(saux)
         xdeuda:= caj_cred->deuda
         mae_cred->(cmpreturn(caj_cred->(codop+str(nrocred)),,3,.f.))
         tempo->(ndbAppend())
         tempo->DNI      := mae_cred->codsolic
         tempo->CODOP    := caj_cred->codop
         tempo->NROCRED  := caj_cred->nrocred
         tempo->FECHA    := caj_cred->fecha
         tempo->CANCELA  := caj_cred->cancela
         tempo->DEUDA    := xdeuda
         tempo->CREC     := caj_cred->(recno())
      endif
      caj_cred->(dbSkip())
   EndDo

   tempo->(dbGotop())
   while tempo->(!Eof())
      tTCExJud(@h,op,subtit)
      if tempo->trec<>0
         //tarjeta
         caj_tarj->(dbGoto(tempo->trec))
         SetComp(.t.)
         ? caj_tarj->ntarj,mae_cli->(cmpReturn(caj_Tarj->titular,{|| nombre},1,.f.)),;
           caj_Tarj->fecha,;
           caj_Tarj->cancela,;
           str(tempo->deuda,10,2)
         SetComp(.f.)
         auxsaldo:= 0
         if xpg$"SD"
            xupago:= 0
            xpagos:= 0
            xgastos:= 0
            fecultp:= ctod('')
            cta_tarj->(dbSetOrder(1))
            cta_tarj->(dbSeek(str(caj_tarj->titular),.f.))
            while cta_Tarj->(!Eof() .and. titular==caj_Tarj->titular)
               if cta_tarj->fecmov<=xFPag
                  if (cta_tarj->codint==2 .or. cta_tarj->codint==10) .and. left(cta_tarj->nrorec,2)$"^B3^B5^"
                     if xpg=="D"
                        tTCExJud(@h,op,subtit)
                        SetComp(.t.)
                        ? "+---->",cta_tarj->fecmov,str(cta_Tarj->(haber-debe),10,2)
                        SetComp(.f.)
                     endif
                     fecultp:= cta_Tarj->fecmov
                     xupago:= cta_Tarj->(haber-debe)
                     xpagos+= cta_Tarj->(haber-debe)
                  endif
                  auxsaldo+= cta_tarj->(debe-haber)
               endif
               cta_Tarj->(dbSkip())
            enddo
            aj_tarj->(dbSeek(str(caj_tarj->titular),.f.))
            while aj_Tarj->(!Eof() .and. titular==caj_Tarj->titular)
               if aj_tarj->fecmov<=xFPag
                  if aj_tarj->codint==2
                     if xpg=="D"
                        tTCExJud(@h,op,subtit)
                        SetComp(.t.)
                        ? "+---->",aj_tarj->fecmov,str(aj_Tarj->(haber-debe),10,2)
                        SetComp(.f.)
                     endif
                     fecultp:= aj_Tarj->fecmov
                     xupago:= aj_Tarj->(haber-debe)
                     xpagos+= aj_Tarj->(haber-debe)
                  endif
                  if aj_tarj->codint==9 .or. aj_tarj->codint==3
                     if xpg=="D"
                        tTCExJud(@h,op,subtit)
                        SetComp(.t.)
                        ? "+---->",aj_tarj->fecmov,str(aj_Tarj->(debe-haber),10,2)," GASTO "
                        SetComp(.f.)
                     endif
                     xgastos+= aj_Tarj->(debe-haber)
                  endif
               endif
               aj_Tarj->(dbSkip())
            enddo
            if xpg=="S"
               SetComp(.t.)
               ?? "",Str(xupago,10,2),fecultp,Str(xpagos,10,2)
               SetComp(.f.)
            else
               tTCExJud(@h,op,subtit)
               SetComp(.t.)
               ? "+---->",space(8),Str(xpagos,10,2)
               SetComp(.f.)
            endif
            xpagostot+= xpagos
            xgastostot+= xgastos
            xdeudas+= xdeuda
         endif
         SetComp(.f.)
      else
         //credito
         caj_cred->(dbGoto(tempo->crec))
         mae_cred->(cmpreturn(caj_cred->(codop+str(nrocred)),,3,.f.))
         SetComp(.t.)
         ? tempo->codop,tempo->nrocred,space(4),mae_cli->(cmpReturn(tempo->dni,{|| nombre},1,.f.)),;
           caj_cred->fecha,;
           caj_cred->cancela
         SetComp(.f.)
         auxsaldo:= 0
         if xpg$"SD"
	    auxisaldo:= 0
            xupago:= 0
            xpagos:= 0
            xgastos:= 0
            fecultp:= ctod('')
            if cta_cte->(dbSeek(caj_Cred->(codop+Str(nrocred)),.f.))
               xscc:= 0
               aMov1:= {}
               aMov2:= {}
               xsaldo:= 0
               xpagos:= 0
               xGastos:= 0
               ultcta:= 0
               xultpago:= ctod('')
               xpagosant:= 0
               xgastosant:= 0
               while cta_cte->(!Eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nrocred)
                  if cta_cte->fecalt<=xFPag
                     if left(cta_cte->recibo,1)=="X"
                        xrecibo:= substr(cta_cte->recibo,2)
                     else
                        xrecibo:= cta_cte->recibo
                     endif
                     if substr(xrecibo,2,1)!="3"
                        //es un movimiento en ACT. sumar el saldo.
                        xscc+= cta_cte->(debe-haber)
                        xsaldo+= cta_cte->(debe-haber)
                        if ultcta<cta_cte->cuota
                           ultcta:= cta_cte->cuota
                           xpagosant:= 0
                           aMov1:= {}
                        endif
                        if cta_cte->codint==2
                           xpagosant+= cta_cte->haber
                           aAdd(aMov1,{cta_cte->fecalt,cta_cte->haber,"A.CTA.:"})
                        endif
                     else
                        if cta_cte->codint==2
                           xpagos+= cta_cte->haber
                           xultpago:= cta_cte->fecalt
                           pmov2:= aScan(aMov2,{|x| x[1]==cta_cte->fecalt .and. x[3]=="PAGOS:"})
                           if pmov2==0
                              aAdd(aMov2,{cta_cte->fecalt,cta_cte->haber,"PAGOS:"})
                              xupago:= cta_cte->haber
                           else
                              aMov2[pmov2,2]+=cta_cte->haber
                              xupago+= cta_cte->haber
                           endif
                        endif
                     endif
                  endif
		  auxisaldo+= cta_cte->(debe-haber)
                  cta_cte->(dbSkip())
               enddo
               //controlar el saldo de cuotas
               if abs(mae_Cred->(ImpCuota*(cuotas-ultcta))-xSaldo)<1
                  //quiere decir que ultcta es una cuota canc.
                  xpagosant:= 0
                  aMov1:= {}
               else
                  xsaldo:= mae_cred->(impcuota*(cuotas-ultcta+1))
               endif
               cod:= mae_cred->codop
               cre:= mae_cred->nrocred
               aGas:= {}
               xGastosant:= 0
               xGastos:= 0
               Gastoscr->(dbSetOrder(2))
               if Gastoscr->(dbSeek(cod+Str(Cre,10),.f.))
                  While Gastoscr->(!Eof() .and. codop==cod .and. nrocred==cre)
                     if Gastoscr->fecha<=xfpag
                        mot_gast->(cmpReturn(Gastoscr->codigo,,1,.f.))
                        aAdd(aGas,{Gastoscr->fecha,Gastoscr->monto,mot_gast->descrip})
                        if Gastoscr->fecha<Caj_cred->fecha
                           xGastosant+= Gastoscr->monto
                        else
                           xGastos+= Gastoscr->monto
                        endif
                     endif
                     Gastoscr->(dbSkip())
                  EndDo
               endif
               Gastoscr->(dbSetOrder(1))
               SetComp(.t.)
               ?? "",str(xsaldo,10,2),str(xupago,10,2),xultpago,str(xpagos,10,2),"*"+str(auxisaldo,10,2)
               SetComp(.f.)
               st1:= st2:= st3:= 0
               if xpg=="D"
                  tope:= max(max(len(aMov1),len(aMov2)),len(aGas))
                  For I:= 1 to tope
                      tTCExJud(@h,op,subtit)
                      SetComp(.t.)
                      ?
                      if i<=Len(aMov1)
                         ?? PadR(aMov1[i,3],15),aMov1[i,1],Str(aMov1[i,2],12,2)
                         st1+= aMov1[i,2]
                      else
                         ?? Space(37)
                      endif
                      ?? Space(3)
                      if i<=Len(aMov2)
                         ?? PadR(aMov2[i,3],15),aMov2[i,1],Str(aMov2[i,2],12,2)
                         st2+= aMov2[i,2]
                      else
                         ?? Space(37)
                      endif
                      ?? Space(3)
                      if i<=Len(aGas)
                         ?? PadR(aGas[i,3],15),aGas[i,1],Str(aGas[i,2],12,2)
                         st3+= aGas[i,2]
                      else
                         ?? Space(37)
                      endif
                      SetComp(.f.)
                  EndFor
                  if st1<>0 .or. st2<>0 .or. st3<>0
                     tTCExJud(@h,op,subtit)
                     SetComp(.t.)
                     ? Space(15),Space(8),Str(st1,12,2)," ",Space(15),Space(8),Str(st2,12,2)," ",Space(15),Space(8),Str(st3,12,2)
                     SetComp(.f.)
                  endif
               endif
            endif
            xpagostot+= xpagos
            xgastostot+= xgastos
            xdeudas+= xSaldo
         endif
      endif
      tempo->(dbSkip())
   enddo
   if xPg$"SD"
      ?
      ? "TOTAL DE DEUDAS ->",Str(xdeudas,12,2)
      ?
      ? "TOTAL DE PAGOS  ->",Str(xPagosTot,12,2)
   EndIf
   Eject
   EndPrn()
enddo
Restore Screen From Scr
Return

Function tTCExJud(h,op,subtit)
if h==1 .or. prow()>40
   if h>1
      eject
   endif
   ? "                               Emitido el:",date(),time()
   ? nExpande("CARTERA EX.JUDICIAL")
   ? nNegrita("PERIODO: "+DTOC(xFec1)+" - "+DTOC(xFec2)+"                  HOJA:"+Str(h,3))
   ? nComprime(subtit)
   ?
   SetComp(.t.)
   ? "      TARJETA                     CLIENTE                    PASE EXJ CANCELA. DEUDA INI.   ULT.PAGO FEC.U.P.  REC.B3/B5"
//    1234567890123456789 1234567890123456789012345678901234567890 12345678 12345678 1234567890 1234567890 12/12/12 1234567890
   SetComp(.f.)
   h++
endif
Return

////////////////////////////////////////////////

Function InfoExJud(lmodo)
local scr:= saveScreen(),op,h
xfec1:= xfec2:= myDate()
xAbogado:= 0
xCance:= " "
xIncob:= " "
xJudic:= " "
xExtra:= " "
xPg:= " "
xFPag := myDate()
ifnil(@lmodo,.t.)
While .t.
   h:=1
   nRecu(10,10,21,70)
   @ 11,11 Say "Fecha Desde:" Color nGetColor(6) get xfec1 valid !Empty(xfec1)
   @ 12,11 Say "Fecha Hasta:" Color nGetColor(6) get xfec2 valid xFec2>=xfec1
   if lmodo
      @ 14,11 Say "Cancelados (S/N/T):" Color nGetColor(6) get xCance Picture "!" valid xCance$"SNT"
      @ 15,11 Say "Incobrables(S/N/T):" Color nGetColor(6) get xIncob Picture "!" valid xIncob$"SNT"
      @ 19,11 Say "Incluye Pagos (S/N/D):" Color nGetColor(6) get xPg Picture "!" valid xPg$"SND"
   else
      xCance:= "N"
      xIncob:= "N"
      xPg:= "S"
   endif
   Read
   if lastkey()==27
      exit
   endif
   op:= 1
   if lastkey()==27
      loop
   endif
   subtit:= "EXTRAJUDICIAL"
   do case
   case xcance=="S"
      subtit+= "CANCELADOS - "
   case xcance=="N"
      subtit+= "SIN CANCELAR - "
   endcase
   do case
   case xincob=="S"
      subtit+= "INCOBRABLES - "
   case xincob=="N"
      subtit+= "NO INCOBRABLES - "
   endcase
   do case
   case xPG=="S"
      subtit+= "GASTOS Y PAGOS SIN DETALLAR - "
   case xPG=="D"
      subtit+= "DETALLE DE PAGOS Y GASTOS - "
   endcase
   saux:= {|| rangos(caj_tarj->fecha,xfec1,xfec2) .and. (str(caj_tarj->abogado,1)$"045") .and. Ctrl(xCance,caj_tarj->cancela) .and. Ctrl(xIncob,caj_tarj->fec3)}
   tot1:= tot2:= tot3:= tot4:= tot5:= 0
   StartPrn(,1)
   if lmodo
      setOrientation(1)
   endif
   xpagostot:= 0
   xgastostot:= 0
   xDeudas:= 0
   aj_tarj->(dbSetOrder(1))
   caj_tarj->(dbGoTop())
   While caj_Tarj->(!Eof())
      if eval(saux)
         tInfoExJud(@h,op,subtit,lmodo)
         xdeuda:= caj_tarj->deuda
         if caj_tarj->deudajudi<>0 .and. !empty(caj_tarj->fecjudi)
            xdeuda:= caj_tarj->deudajudi
         else
	    cuentas->(dbsetorder(2))
            if cuentas->(dbseek(caj_tarj->ntarj,.f.,.t.))//veo si fue a nudelman
               xdeuda:= cuentas->saldo
            endif
	    cuentas->(dbsetorder(1))
         endif

         if !lmodo
            jDeuda:= 0
            jdDeuda:= 0
            fCierre:= ctod('')
            if !empty(caj_Tarj->fec2)
               fecjuicio:= caj_tarj->fec2
            else
               fecjuicio:= myDate()
            endif

            tarjetas->(cmpreturn(caj_tarj->titular,,1,.f.))
            CalcuTarj(@fCierre,@jDeuda,fecjuicio,,,@jddeuda)
         endif

         SetComp(.t.)
         ? caj_tarj->ntarj,mae_cli->(cmpReturn(caj_Tarj->titular,{|| nombre},1,.f.)),;
           caj_Tarj->fecha
         if lmodo
           ?? "",caj_Tarj->cancela
           ?? "",str(xdeuda,10,2)
         endif
         if !lmodo
           ?? "",str(tarjetas->nrosol,8),left(tmes(lstday(fcierre)+1),3)+"-"+str(year(lstday(fcierre)+1),4),;
           str(jDeuda,8,2),;
           str(jdDeuda,8,2)
         endif
         SetComp(.f.)
         auxsaldo:= 0
         if xpg$"SD"
            xupago:= 0
            xpagos:= 0
            xgastos:= 0
            fecultp:= ctod('')
            cta_tarj->(dbSetOrder(1))
            cta_tarj->(dbSeek(str(caj_tarj->titular),.f.))
            while cta_Tarj->(!Eof() .and. titular==caj_Tarj->titular)
               if cta_tarj->fecmov<=xFPag
                  if (cta_tarj->codint==2 .or. cta_tarj->codint==10) .and. left(cta_tarj->nrorec,2)$"^B3^B5^"
                     if xpg=="D"
                        tInfoExJud(@h,op,subtit,lmodo)
                        SetComp(.t.)
                        ? "+---->",cta_tarj->fecmov,str(cta_Tarj->(haber-debe),10,2)
                        SetComp(.f.)
                     endif
                     fecultp:= cta_Tarj->fecmov
                     xupago:= cta_Tarj->(haber-debe)
                     xpagos+= cta_Tarj->(haber-debe)
                  endif
                  auxsaldo+= cta_tarj->(debe-haber)
               endif
               cta_Tarj->(dbSkip())
            enddo
            aj_tarj->(dbSeek(str(caj_tarj->titular),.f.))
            while aj_Tarj->(!Eof() .and. titular==caj_Tarj->titular)
               if aj_tarj->fecmov<=xFPag
                  if aj_tarj->codint==2
                     if xpg=="D"
                        tInfoExJud(@h,op,subtit,lmodo)
                        SetComp(.t.)
                        ? "+---->",aj_tarj->fecmov,str(aj_Tarj->(haber-debe),10,2)
                        SetComp(.f.)
                     endif
                     fecultp:= aj_Tarj->fecmov
                     xupago:= aj_Tarj->(haber-debe)
                     xpagos+= aj_Tarj->(haber-debe)
                  endif
                  if aj_tarj->codint==9 .or. aj_tarj->codint==3
                     if xpg=="D"
                        tInfoExJud(@h,op,subtit,lmodo)
                        SetComp(.t.)
                        ? "+---->",aj_tarj->fecmov,str(aj_Tarj->(debe-haber),10,2)," GASTO "
                        SetComp(.f.)
                     endif
                     xgastos+= aj_Tarj->(debe-haber)
                  endif
               endif
               aj_Tarj->(dbSkip())
            enddo
            if xpg=="S"
               SetComp(.t.)
               if lmodo
                  ?? "",Str(xupago,10,2),fecultp,Str(xpagos,10,2)
               else
                  ?? "",fecultp
               endif
               SetComp(.f.)
            else
               tInfoExJud(@h,op,subtit,lmodo)
               SetComp(.t.)
               ? "+---->",space(8),Str(xpagos,10,2)
               SetComp(.f.)
            endif
            xpagostot+= xpagos
            xgastostot+= xgastos
            xdeudas+= xdeuda
         endif
	    //agregar si tiene creditos activos o en ex.jud
	    //aca
	    scred:= ""
            mae_cred->(ordSetFocus(1))
            if mae_Cred->(cmpReturn(caj_tarj->titular,,1,.f.))
               While mae_cred->(!Eof()) .and. mae_Cred->codSolic==caj_tarj->titular
                  if !mae_cred->propio$nopropio
                     if en_ajc(mae_cred->codop,mae_cred->nrocred)
                        if str(caj_cred->abogado,1)$"045" .and. empty(caj_cred->cancela) 
		           scred+= strtran(mae_cred->(codop+"/"+str(nrocred))," ","")+"-"
                        endif
                     endif
                  endif
                  mae_Cred->(dbSkip())
               EndDo
	       ?? "",scred
            endif
	    //fin aca

         SetComp(.f.)
      endif
      caj_tarj->(dbSkip())
   EndDo
   if lmodo
      if xPg$"SD"
         ?
         ? "TOTAL DE DEUDAS ->",Str(xdeudas,12,2)
         ?
         ? "TOTAL DE PAGOS  ->",Str(xPagosTot,12,2)
      EndIf
   endif
   Eject
   EndPrn()
enddo
Restore Screen From Scr
Return

Function tInfoExJud(h,op,subtit,lmodo)
if h==1 .or. prow()>if(lmodo,40,60)
   if h>1
      eject
   endif
   ? "                               Emitido el:",date(),time()
   ? nExpande("TARJETAS EN LEGALES")
   ? nNegrita("LISTADO DE DEP.LEGAL ")
   ? nNegrita("PERIODO: "+DTOC(xFec1)+" - "+DTOC(xFec2)+"                  HOJA:"+Str(h,3))
   ? nComprime(subtit)
   ?
   SetComp(.t.)
   if lmodo
      ? "      TARJETA                     CLIENTE                    PASE EXJ CANCELA. DEUDA INI.   ULT.PAGO FEC.U.P.  REC.B3/B5"
   //    1234567890123456789 1234567890123456789012345678901234567890 12345678 12345678 1234567890 1234567890 12/12/12 1234567890
   else
      ? "                                                                               ---PARA INICIAR JUICIO----         "
      ? "      TARJETA                     CLIENTE                    PASE EXJ NºSOLIC.   VTO    DEUDA $ DEUDA U$S FEC.U.P."
   //    1234567890123456789 1234567890123456789012345678901234567890 12345678 12345678 123 1234 12345678 12345678 12/12/12
   endif
   SetComp(.f.)
   h++
endif
Return

Function jEstado()
local rta:= space(10)
if !empty(caj_tarj->cancela)
   rta:= "CANCELADO "
else
   do case
   case !empty(caj_tarj->fec3)
      rta:= "INCOBRABLE"
   case !empty(caj_tarj->fec2) .and. !empty(caj_tarj->fec1)
      if caj_tarj->fec1>=caj_tarj->fec2
         rta:= "EXTRAJUDIC"
      else
         rta:= "JUDICIAL  "
      endif
   case !empty(caj_tarj->fec2)
      rta:= "JUDICIAL  "
   case !empty(caj_tarj->fec1)
      rta:= "EXTRAJUDIC"
   otherwise
      rta:= "DEP.LEGAL "
   endcase
endif
return rta

Function Ctrl(xModo,fechaCan)
local rta:= .t.
do Case
   case xModo=="A"
      rta:= .t.
   case xModo=="S"
      rta:= !empty(fechaCan)
   case xModo=="N"
      rta:= empty(fechaCan)
endCase
Return Rta


***********************************
Function DGILegTar()
local scr:= saveScreen(),op,h
xfec1:= xfec2:= myDate()
xAbogado:= 0
xCance:= " "
xIncob:= " "
xJudic:= " "
xExtra:= " "
xPg:= " "
While .t.
   h:=1
   nRecu(10,10,20,70)
   @ 11,11 Say "Fecha Desde:" Color nGetColor(6) get xfec1 valid !Empty(xfec1)
   @ 12,11 Say "Fecha Hasta:" Color nGetColor(6) get xfec2 valid xFec2>=xfec1
   @ 13,11 Say "Abogado (999->todos):" Color nGetColor(6) get xAbogado Picture "999" valid {|| xx:= if(xAbogado==999 .or. xAbogado==0,.t.,AyuAbogado(@xAbogado)),Say(abogado->nombre),xx }
   @ 14,11 Say "Cancelados (S/N/T):" Color nGetColor(6) get xCance Picture "!" valid xCance$"SNT"
   @ 15,11 Say "Incobrables(S/N/T):" Color nGetColor(6) get xIncob Picture "!" valid xIncob$"SNT"
   @ 16,11 Say "Judiciales (S/N/T):" Color nGetColor(6) get xJudic Picture "!" valid xJudic$"SNT"
   @ 17,11 Say "ExtraJudic (S/N/T):" Color nGetColor(6) get xExtra Picture "!" valid xExtra$"SNT"
   @ 19,11 Say "Incluye Pagos (S/N/D):" Color nGetColor(6) get xPg Picture "!" valid xPg$"SND"
   Read
   if lastkey()==27
      exit
   endif
   op:= Confirm("Seleccione pase a ->",{"DEP.LEGAL    ",;
                                        "EX.JUDICIAL  ",;
                                        "JUDICIALES   ",;
                                        "INCOBRABLES  ",;
                                        "CANCELACIONES"},10,40,"M")
   if lastkey()==27
      loop
   endif
   if xAbogado==999
      subtit:= "TODOS LOS ABOGADOS - "
   else
      subtit:= "ABOGADO: "+allTrim(abogado->nombre)+" - "
   endif
   do case
   case xcance=="S"
      subtit+= "CANCELADOS - "
   case xcance=="N"
      subtit+= "SIN CANCELAR - "
   endcase
   do case
   case xincob=="S"
      subtit+= "INCOBRABLES - "
   case xincob=="N"
      subtit+= "NO INCOBRABLES - "
   endcase
   do case
   case xjudic=="S"
      subtit+= "EN JUICIO - "
   case xjudic=="N"
      subtit+= "SIN JUICIO - "
   endcase
   do case
   case xExtra=="S"
      subtit+= "EXTRAJUD. - "
   case xExtra=="N"
      subtit+= "SIN EXTRAJUD. - "
   endcase
   do case
   case xPG=="S"
      subtit+= "GASTOS Y PAGOS SIN DETALLAR - "
   case xPG=="D"
      subtit+= "DETALLE DE PAGOS Y GASTOS - "
   endcase
   do case
      case op==1 //DEP.LEGAL
         saux:= {|| rangos(caj_tarj->fecha,xfec1,xfec2) .and. (xAbogado==999 .or. caj_tarj->abogado==xAbogado) .and. Ctrl(xCance,caj_tarj->cancela) .and. Ctrl(xIncob,caj_tarj->fec3) .and. Ctrl(xJudic,caj_tarj->fec2) .and. Ctrl(xExtra,caj_tarj->fec1)}
      case op==2 //ex.judicial
         saux:= {|| rangos(caj_tarj->fec1,xfec1,xfec2) .and. (xAbogado==999 .or. caj_tarj->abogado==xAbogado) .and. Ctrl(xCance,caj_tarj->cancela) .and. Ctrl(xIncob,caj_tarj->fec3) .and. Ctrl(xJudic,caj_tarj->fec2) .and. Ctrl(xExtra,caj_tarj->fec1)}
      case op==3 //judicial
         saux:= {|| rangos(caj_tarj->fec2,xfec1,xfec2) .and. (xAbogado==999 .or. caj_tarj->abogado==xAbogado) .and. Ctrl(xCance,caj_tarj->cancela) .and. Ctrl(xIncob,caj_tarj->fec3) .and. Ctrl(xJudic,caj_tarj->fec2) .and. Ctrl(xExtra,caj_tarj->fec1)}
      case op==4 //incob
         saux:= {|| rangos(caj_tarj->fec3,xfec1,xfec2) .and. (xAbogado==999 .or. caj_tarj->abogado==xAbogado) .and. Ctrl(xCance,caj_tarj->cancela) .and. Ctrl(xIncob,caj_tarj->fec3) .and. Ctrl(xJudic,caj_tarj->fec2) .and. Ctrl(xExtra,caj_tarj->fec1)}
      case op==5 //cancelaciones
         saux:= {|| rangos(caj_tarj->cancela,xfec1,xfec2) .and. (xAbogado==999 .or. caj_tarj->abogado==xAbogado) .and. Ctrl(xCance,caj_tarj->cancela) .and. Ctrl(xIncob,caj_tarj->fec3) .and. Ctrl(xJudic,caj_tarj->fec2) .and. Ctrl(xExtra,caj_tarj->fec1)}
   endCase
   tot1:= tot2:= tot3:= tot4:= tot5:= 0
   StartPrn(,1)
   xinteres:= 0
   xpagostot:= 0
   xgastostot:= 0
   xDeudas:= 0
   cxinteres:= 0
   cxpagostot:= 0
   cxgastostot:= 0
   cxDeudas:= 0
   aj_tarj->(dbSetOrder(1))
   caj_tarj->(dbGoTop())
   While caj_Tarj->(!Eof())
      if eval(saux)
         tDGITrasLegTar(@h,op,subtit)
         xdeuda:= caj_tarj->deuda
         if caj_tarj->deudajudi<>0 .and. !empty(caj_tarj->fecjudi)
            xdeuda:= caj_tarj->deudajudi
         else
	    cuentas->(dbsetorder(2))
            if cuentas->(dbseek(caj_tarj->ntarj,.f.,.t.))//veo si fue a nudelman
               xdeuda:= cuentas->saldo
            endif
	    cuentas->(dbsetorder(1))
         endif
         SetComp(.t.)
         ? caj_tarj->ntarj,mae_cli->(cmpReturn(caj_Tarj->titular,{|| nombre},1,.f.)),;
           str(xdeuda,10,2)
         if xpg$"SD"
            xpagos:= 0
            xgastos:= 0
            fecultp:= ctod('')
            aj_tarj->(dbSeek(str(caj_tarj->titular),.f.))
            while aj_Tarj->(!Eof() .and. titular==caj_Tarj->titular)
               if aj_tarj->codint==2
                  if xpg=="D"
                     ? "+---->",aj_tarj->fecmov,str(aj_Tarj->(haber-debe),10,2)
                     fecultp:= aj_Tarj->fecmov
                  endif
                  xpagos+= aj_Tarj->(haber-debe)
               endif
               if aj_tarj->codint==9 .or. aj_tarj->codint==3
                  if xpg=="D"
                     ? "+---->",aj_tarj->fecmov,str(aj_Tarj->(debe-haber),10,2)," GASTO "
                  endif
                  xgastos+= aj_Tarj->(debe-haber)
               endif
               aj_Tarj->(dbSkip())
            enddo
            xUltPago:= fstDay(caj_tarj->fec2)
            xMeses:= 0
            While xUltPago<fstDay(myDate())
               xMeses++
               xUltPago:= IncMonth(xUltPago,1)
            endDo
            xinteresaldia:=xDeuda*(xMeses*Param->tasaJUT)
            if xpg=="S"
               ?? "",Str(xgastos,7,2),Str(xInteresaldia,10,2),Str(xpagos,10,2)
            else
               ? "+---->",space(8),Str(xpagos,10,2)
               ? "+---->",space(8),Str(xgastos,10,2)
            endif
            ?? "",Str(xdeuda+xgastos+xInteresaldia-xpagos,10,2)
            ?? "",verjuzgado(caj_tarj->ntarj+space(3)+str(0,10))
            if xdeuda+xgastos+xInteresaldia-xpagos>=0
               xinteres+= xinteresaldia
               xpagostot+= xpagos
               xgastostot+= xgastos
               xdeudas+= xdeuda
            else
               cxinteres+= xinteresaldia
               cxpagostot+= xpagos
               cxgastostot+= xgastos
               cxdeudas+= xdeuda
            endif
         endif
         SetComp(.f.)
      endif
      caj_tarj->(dbSkip())
   EndDo
   ? "TOTALES:  DEUDA:",Str(xdeudas,12,2)
   ? "         GASTOS:",Str(xgastostot,12,2)
   ? " INTERES AL DIA:",Str(xinteres,12,2)
   ? "          PAGOS:",Str(xpagostot,12,2)
   ? "         SALDOS:",Str(xdeudas+xgastostot+xinteres-xpagostot,12,2)
   ? "SALDOS MENOR QUE CERO:"
   ? "TOTALES:  DEUDA:",Str(cxdeudas,12,2)
   ? "         GASTOS:",Str(cxgastostot,12,2)
   ? " INTERES AL DIA:",Str(cxinteres,12,2)
   ? "          PAGOS:",Str(cxpagostot,12,2)
   ? "         SALDOS:",Str(cxdeudas+cxgastostot+cxinteres-cxpagostot,12,2)
   Eject
   EndPrn()
enddo
Restore Screen From Scr
Return

Function tDgiTrasLegTar(h,op,subtit)
if h==1 .or. prow()>60
   if h>1
      eject
   endif
   ? "                               Emitido el:",date(),time()
   ? nExpande("TARJETAS EN LEGALES")
   do case
      case op==1 //DEP.LEG
         ? nNegrita("LISTADO DE DEP.LEGAL ")
      case op==2 //ex.judicial
         ? nNegrita("LISTADO DE EXTRA JUDICIAL")
      case op==3 //judicial
         ? nNegrita("LISTADO DE JUDICIALES")
      case op==4 //incob
         ? nNegrita("LISTADO DE INCOBRABLES")
      case op==5 //cancelaciones
         ? nNegrita("LISTADO DE CANCELACIONES")
   endCase
   ? nNegrita("PERIODO: "+DTOC(xFec1)+" - "+DTOC(xFec2)+"                  HOJA:"+Str(h,3))
   ? nComprime(subtit)
   ?
   SetComp(.t.)
   ? "      TARJETA                     CLIENTE                    DEUDA INI.  GASTOS I.PUNITOR.      PAGOS      SALDO    JUZGADO"
//    1234567890123456789 1234567890123456789012345678901234567890 1234567890 1234567 1234567890 1234567890 1234567890 1234567890
   SetComp(.f.)
   h++
endif
Return

Function vernjuzgado(xbuscar)
local rta:= space(20)
local secr:= 0
if infabog->(dbSeek(xbuscar,.f.))
   while infabog->(!Eof() .and. xbuscar == tarjeta+codop+str(nrocredito))
      if infabog->nrosecreta<>0
         secr:= infabog->nrosecreta
      endif
      infabog->(dbSkip())
   EndDo
   SECRETAR->(cmpReturn(secr,,1,.f.))
   rta:= alltrim(secretar->(STR(JUZGADO)))
endif
Return alltrim(rta)

Function verjuzgado(xbuscar)
local rta:= space(20)
local secr:= 0
if infabog->(dbSeek(xbuscar,.f.))
   while infabog->(!Eof() .and. xbuscar == tarjeta+codop+str(nrocredito))
      if infabog->nrosecreta<>0
         secr:= infabog->nrosecreta
      endif
      infabog->(dbSkip())
   EndDo
   SECRETAR->(cmpReturn(secr,,1,.f.))
   rta:= left(secretar->(STR(JUZGADO)+'-'+SECRETARIA),20)
endif
Return rta

Function espTrasLegCre(h,op,xAboOrig,xAbogado)
if h==1 .or. prow()>60
   if h>1
      eject
   endif
   //setOrientation(1)
   ? "                               Emitido el:",date(),time()
   ? nExpande("CREDITOS EN LEGALES")
   do case
      case op==1 //DEP.LEGAL
         ? nNegrita("LISTADO DE DEP.LEGAL ")
      case op==2 //ex.judicial
         ? nNegrita("LISTADO DE EXTRA JUDICIAL")
      case op==3 //judicial
         ? nNegrita("LISTADO DE JUDICIALES")
      case op==4 //incob
         ? nNegrita("LISTADO DE INCOBRABLES")
      case op==5 //cedidos
         ? nNegrita("LISTADO DE CEDIDOS")
      case op==6 //cancelaciones
         ? nNegrita("LISTADO DE CANCELACIONES")
      case op==7 //pase
         ? nNegrita("LISTADO DE PASES DE DR."+abogado->(cmpreturn(xAboOrig,{|| alltrim(nombre)},1,.f.))+" A DR."+abogado->(cmpreturn(xAbogado,{|| alltrim(nombre)},1,.f.)))
   endCase
   ? nNegrita("PERIODO: "+DTOC(xFec1)+" - "+DTOC(xFec2)+"                  HOJA:"+Str(h,3))
   SetCourier(.t.,xletra)
   ? "      CREDITO                CLIENTE                   JUDICIAL  DEUDA INI. GASTOS"
   SetCourier(.f.)
   SetComp(.f.)
   h++
endif
Return


Function InfoEspTrasCre()
local scr:= saveScreen(),op,h
local btarj:= {|| !PROPIO$NOPROPIO}
xfec1:= xfec2:= myDate()
xAbogado:= 0
xAboOrig:= 0
xCance:= " "
xIncob:= " "
xJudic:= " "
xCedid:= " "
While .t.
   h:=1
   xPG:= " "
   xFPag:= myDate()
   xCance:= "N"
   xIncob:= "N"
   xJudic:= "T"
   xCedid:= "T"
   xPg:= "N"
   nRecu(10,10,21,70)
   @ 11,11 Say "Fecha Desde:" Color nGetColor(6) get xfec1 valid !Empty(xfec1)
   @ 12,11 Say "Fecha Hasta:" Color nGetColor(6) get xfec2 valid xFec2>=xfec1
   @ 13,11 Say "Abogado Origen.:" Color nGetColor(6) get xAboOrig Picture "999" valid {|| xx:= AyuAbogado(@xAboOrig),Say(abogado->nombre),xx }
   @ 14,11 Say "Abogado Destino:" Color nGetColor(6) get xAbogado Picture "999" valid {|| xx:= AyuAbogado(@xAbogado),Say(abogado->nombre),xx }
   //@ 14,11 Say "Cancelados (S/N/T):" Color nGetColor(6) get xCance Picture "!" valid xCance$"SNT"
   //@ 15,11 Say "Incobrables(S/N/T):" Color nGetColor(6) get xIncob Picture "!" valid xIncob$"SNT"
   //@ 16,11 Say "Judiciales (S/N/T):" Color nGetColor(6) get xJudic Picture "!" valid xJudic$"SNT"
   //@ 17,11 Say "Cedidos    (S/N/T):" Color nGetColor(6) get xCedid Picture "!" valid xCedid$"SNT"
   //@ 19,11 Say "Incluye Pagos (S/N/D):" Color nGetColor(6) get xPg Picture "!" valid xPg$"SND"
   //@ 20,11 Say "Fecha Tope Pagos:" Color nGetColor(6) get xFPag when xPg<>"N"
   Read
   if lastkey()==27
      exit
   endif
   /*
   op:= Confirm("Seleccione pase a ->",{"DEP.LEGAL    ",;
                                        "EX.JUDICIAL  ",;
                                        "JUDICIALES   ",;
                                        "INCOBRABLES  ",;
                                        "CEDIDOS      ",;
                                        "CANCELACIONES",;
                                        "PASE ABOGADO "},10,40,"M")
   */
   op:= 7					
   if lastkey()==27
      loop
   endif
   do case
      case op==1 //DEP.LEGAL
         saux:= {|| rangos(caj_Cred->fecha,xfec1,xfec2) .and. (xAbogado==999 .or. caj_Cred->abogado==xAbogado) .and. Ctrl(xCance,caj_Cred->cancela) .and. Ctrl(xIncob,caj_Cred->fec3) .and. Ctrl(xJudic,caj_Cred->fec2) .and. Ctrl(xCedid,caj_Cred->fec4)}
      case op==2 //ex.judicial
         saux:= {|| rangos(caj_Cred->fec1,xfec1,xfec2) .and. (xAbogado==999 .or. caj_Cred->abogado==xAbogado) .and. Ctrl(xCance,caj_Cred->cancela) .and. Ctrl(xIncob,caj_Cred->fec3) .and. Ctrl(xJudic,caj_Cred->fec2) .and. Ctrl(xCedid,caj_Cred->fec4)}
      case op==3 //judicial
         saux:= {|| rangos(caj_Cred->fec2,xfec1,xfec2) .and. (xAbogado==999 .or. caj_Cred->abogado==xAbogado) .and. Ctrl(xCance,caj_Cred->cancela) .and. Ctrl(xIncob,caj_Cred->fec3) .and. Ctrl(xJudic,caj_Cred->fec2) .and. Ctrl(xCedid,caj_Cred->fec4)}
      case op==4 //incob
         saux:= {|| rangos(caj_Cred->fec3,xfec1,xfec2) .and. (xAbogado==999 .or. caj_Cred->abogado==xAbogado) .and. Ctrl(xCance,caj_Cred->cancela) .and. Ctrl(xIncob,caj_Cred->fec3) .and. Ctrl(xJudic,caj_Cred->fec2) .and. Ctrl(xCedid,caj_Cred->fec4)}
      case op==5 //cedidos
         saux:= {|| rangos(caj_Cred->fec4,xfec1,xfec2) .and. (xAbogado==999 .or. caj_Cred->abogado==xAbogado) .and. Ctrl(xCance,caj_Cred->cancela) .and. Ctrl(xIncob,caj_Cred->fec3) .and. Ctrl(xJudic,caj_Cred->fec2) .and. Ctrl(xCedid,caj_Cred->fec4)}
      case op==6 //cancelaciones
         saux:= {|| rangos(caj_Cred->cancela,xfec1,xfec2) .and. (xAbogado==999 .or. caj_Cred->abogado==xAbogado) .and. Ctrl(xCance,caj_Cred->cancela) .and. Ctrl(xIncob,caj_Cred->fec3) .and. Ctrl(xJudic,caj_Cred->fec2) .and. Ctrl(xCedid,caj_Cred->fec4)}
      case op==7 //pase a abogado
         saux:= {|| rangos(CFecPase(xAboOrig),xfec1,xfec2) .and. (xAbogado==999 .or. caj_Cred->abogado==xAbogado) .and. Ctrl(xCance,caj_Cred->cancela) .and. Ctrl(xIncob,caj_Cred->fec3) .and. Ctrl(xJudic,caj_Cred->fec2) .and. Ctrl(xCedid,caj_Cred->fec4)}
   endCase
   xdeudaini:= 0
   xtscc:= 0
   xpanti:= 0
   xganti:= 0
   xpagospos:= 0
   xGastospos:= 0
   sst1:= sst2:= sst3:= 0
   xletra:= 18
   StartPrn(,1)
   cta_Cte->(dbSetOrder(1))
   caj_Cred->(dbGoTop())
   While caj_Cred->(!Eof())
      if caj_cred->(eval(btarj))
         if eval(saux)
            xok:= .t.
            if xPg<>"N"
               areacta:= 0
               if cta_cte->(dbSeek(caj_Cred->(codop+Str(nrocred)),.f.))
                  areacta:= select("CTA_CTE")
               else
                  if cta_hist->(dbSeek(caj_Cred->(codop+Str(nrocred)),.f.))
                     areacta:= select("CTA_HIST")
                  endif
               endif
               if areacta<>0
                  auxirec:= (areacta)->(recno())
                  while (areacta)->(!Eof() .and. codop==caj_Cred->codop .and. nrocred==caj_Cred->nrocred)
                     if (areacta)->codint==2
                        if (areacta)->fecalt>xFPag
                           xok:= .f.
                        endif
                     endif
                     (areacta)->(dbSkip())
                  enddo
                  (areacta)->(dbgoto(auxirec))
               endif
            endif
            if xok
               espTrasLegCre(@h,op,xAboOrig,xAbogado)
               SetCourier(.t.,xletra)
               mae_Cred->(cmpReturn(caj_Cred->(Codop+Str(nroCred)),,3,.f.))
               ? caj_Cred->(Codop+"-"+Str(nroCred)),mae_cli->(cmpReturn(mae_cred->codsolic,{|| nombre},1,.f.)),;
                 caj_Cred->fec2
               xscc:= 0
               if xPg<>"N"
                  if areacta<>0
                     aMov1:= {}
                     aMov2:= {}
                     aGas:= {}
                     xsaldo:= 0
                     xpagos:= 0
                     xGastos:= 0
                     ultcta:= 0
                     xultpago:= ctod('')
                     xpagosant:= 0
                     xgastosant:= 0
                     if !empty(caj_cred->fec2)
                        //en jucio
                        while (areacta)->(!Eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nrocred)
                           if (areacta)->fecalt<=xFPag
                              if (areacta)->fecalt<=caj_cred->fec2
                                 //es un movimiento en ACT. o extraJUDIC sumar el saldo.
                                 xsaldo+= (areacta)->(debe-haber)
                                 xscc+= (areacta)->(debe-haber)
                                 if ultcta<(areacta)->cuota
                                    ultcta:= (areacta)->cuota
                                    xpagosant:= 0
                                    aMov1:= {}
                                 endif
                                 if (areacta)->codint==5 .and. (areacta)->fecalt>=caj_cred->fecha
                                    xgastosant+= (areacta)->debe
                                    aAdd(aGas,{(areacta)->fecalt,(areacta)->debe,"GASTOS*"})
                                 endif
                                 if (areacta)->codint==2
                                    xpagosant+= (areacta)->haber
                                    aAdd(aMov1,{(areacta)->fecalt,(areacta)->haber,"A.CTA.:"})
                                 endif
                              else
                                 if (areacta)->codint==5 .and. (areacta)->fecalt>=caj_cred->fecha
                                    xgastos+= (areacta)->debe
                                    aAdd(aGas,{(areacta)->fecalt,(areacta)->debe,"G.JUD.*"})
                                 endif
                                 if (areacta)->codint==2
                                    xpagos+= (areacta)->haber
                                    xultpago:= (areacta)->fecalt
                                    pmov2:= aScan(aMov2,{|x| x[1]==(areacta)->fecalt .and. x[3]=="P.JUD:"})
                                    if pmov2==0
                                       aAdd(aMov2,{(areacta)->fecalt,(areacta)->haber,"P.JUD:"})
                                    else
                                       aMov2[pmov2,2]+=(areacta)->haber
                                    endif
                                 endif
                              endif
                           endif
                           (areacta)->(dbSkip())
                        enddo
                        //controlar el saldo de cuotas
                        if abs(mae_Cred->(ImpCuota*(cuotas-ultcta))-xSaldo)<1
                           //quiere decir que ultcta es una cuota canc.
                           xpagosant:= 0
                           aMov1:= {}
                        else
                           xsaldo:= mae_cred->(impcuota*(cuotas-ultcta+1))
                        endif
                     else
                        while (areacta)->(!Eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nrocred)
                           if (areacta)->fecalt<=xFPag
                              if left((areacta)->recibo,1)=="X"
                                 xrecibo:= substr((areacta)->recibo,2)
                              else
                                 xrecibo:= (areacta)->recibo
                              endif
                              if substr(xrecibo,2,1)!="3"
                                 //es un movimiento en ACT. sumar el saldo.
                                 xscc+= (areacta)->(debe-haber)
                                 xsaldo+= (areacta)->(debe-haber)
                                 if ultcta<(areacta)->cuota
                                    ultcta:= (areacta)->cuota
                                    xpagosant:= 0
                                    aMov1:= {}
                                 endif
                                 if (areacta)->codint==5 .and. (areacta)->fecalt>=caj_cred->fecha
                                    xgastosant+= (areacta)->debe
                                    aAdd(aGas,{(areacta)->fecalt,(areacta)->debe,"GASTOS*"})
                                 endif
                                 if (areacta)->codint==2
                                    xpagosant+= (areacta)->haber
                                    aAdd(aMov1,{(areacta)->fecalt,(areacta)->haber,"A.CTA.:"})
                                 endif
                              else
                                 if (areacta)->codint==5 .and. (areacta)->fecalt>=caj_cred->fecha
                                    xgastos+= (areacta)->debe
                                    aAdd(aGas,{(areacta)->fecalt,(areacta)->debe,"GASTOS*"})
                                 endif
                                 if (areacta)->codint==2
                                    xpagos+= (areacta)->haber
                                    xultpago:= (areacta)->fecalt
                                    pmov2:= aScan(aMov2,{|x| x[1]==(areacta)->fecalt .and. x[3]=="PAGOS:"})
                                    if pmov2==0
                                       aAdd(aMov2,{(areacta)->fecalt,(areacta)->haber,"PAGOS:"})
                                    else
                                       aMov2[pmov2,2]+=(areacta)->haber
                                    endif
                                 endif
                              endif
                           endif
                           (areacta)->(dbSkip())
                        enddo
                        //controlar el saldo de cuotas
                        if abs(mae_Cred->(ImpCuota*(cuotas-ultcta))-xSaldo)<1
                           //quiere decir que ultcta es una cuota canc.
                           xpagosant:= 0
                           aMov1:= {}
                        else
                           xsaldo:= mae_cred->(impcuota*(cuotas-ultcta+1))
                        endif
                     endif
                     cod:= mae_cred->codop
                     cre:= mae_cred->nrocred
                     Gastoscr->(dbSetOrder(2))
                     if Gastoscr->(dbSeek(cod+Str(Cre,10),.f.))
                        if caj_cred->fecha>ctod("21/6/95")
                           aGas:= {}
                           xGastosant:= 0
                           xGastos:= 0
                        endif
                        While Gastoscr->(!Eof() .and. codop==cod .and. nrocred==cre)
                           if Gastoscr->fecha<=xfpag
                              mot_gast->(cmpReturn(Gastoscr->codigo,,1,.f.))
                              aAdd(aGas,{Gastoscr->fecha,Gastoscr->monto,mot_gast->descrip})
                              if !empty(caj_Cred->fec2)
                                 if Gastoscr->fecha<= Caj_cred->fec2
                                    xGastosant+= Gastoscr->monto
                                 else
                                    xGastos+= Gastoscr->monto
                                 endif
                              else
                                 if Gastoscr->fecha<Caj_cred->fecha
                                    xGastosant+= Gastoscr->monto
                                 else
                                    xGastos+= Gastoscr->monto
                                 endif
                              endif
                           endif
                           Gastoscr->(dbSkip())
                        EndDo
                     endif
                     Gastoscr->(dbSetOrder(1))
                     ?? '',str(xSaldo,10,2),Str(xgastos+xGastosAnt,8,2)
                     st1:= st2:= st3:= 0
                     if xpg=="D"
                        For I:= 1 to len(aMov2)
			    espTrasLegCre(@h,op,xAboOrig,xAbogado)
                            SetCourier(.t.,xletra)
                            ? PadR("Pago:",15),aMov2[i,1],Str(aMov2[i,2],12,2)
                            st2+= aMov2[i,2]
                        EndFor
                        if st2<>0
                           espTrasLegCre(@h,op,xAboOrig,xAbogado)
                           SetCourier(.t.,xletra)
                           ? Space(15),Space(8),Str(st2,12,2)
                        endif
                     endif
                     sst1:= st1
                     sst2:= st2
                     sst3:= st3
                     xtscc+= xscc
                     xdeudaini+= xSaldo
                     xpanti+= xPagosAnt
                     xganti+= xGastosAnt
                     xpagospos+= xPagos
                     xgastospos+= xGastos
                  else
                     ?? "ERROR EN CTACTE"
                  endif
               endif
               SetCourier(.f.)
            endif
         endif
      endif
      caj_Cred->(dbSkip())
   EndDo
   espTrasLegCre(@h,op,xAboOrig,xabogado)
   ?
   ? "Total de deudas iniciales.:",str(xdeudaini,12,2)
   ? "Total de pagos a cuenta...:",str(xpanti,12,2)
   ? "Total de pagos en legales.:",str(xpagospos,12,2)
   ? "Total de gastos en legales:",str(xgastospos,12,2)
   ? "Total de otros gastos.....:",str(xganti,12,2)
   ? "Total de Saldo Traspasado.:",str(xtscc,12,2)
   Eject
   EndPrn()
enddo
Restore Screen From Scr
Return


Function TrasLegCre()
local scr:= saveScreen(),op,h
local btarj:= {|| !PROPIO$NOPROPIO}
xfec1:= xfec2:= myDate()
aRegistros:= {}
xAbogado:= 0
xCance:= " "
xIncob:= " "
xJudic:= " "
xCedid:= " "
While .t.
   h:=1
   xPG:= " "     
   xmontocanc1:=  -999999.99
   xmontocanc2:=  9999999.99
   xFPag:= myDate()
   xFPagd:= ctod("")
   xNRP:= ctod("")
   nRecu(10,10,23,70)
   @ 11,11 Say "Fecha Desde:" Color nGetColor(6) get xfec1 valid !Empty(xfec1)
   @ 12,11 Say "Fecha Hasta:" Color nGetColor(6) get xfec2 valid xFec2>=xfec1
   @ 13,11 Say "Abogado(999-Todos):" Color nGetColor(6) get xAbogado Picture "999" valid {|| xx:= if(xAbogado==999,.t.,AyuAbogado(@xAbogado)),Say(if(xAbogado==999,'Todos                           ',abogado->nombre)),xx }
   @ 14,11 Say "Cancelados (S/N/T):" Color nGetColor(6) get xCance Picture "!" valid xCance$"SNT"
   @ 15,11 Say "Incobrables(S/N/T):" Color nGetColor(6) get xIncob Picture "!" valid xIncob$"SNT"
   @ 16,11 Say "Judiciales (S/N/T):" Color nGetColor(6) get xJudic Picture "!" valid xJudic$"SNT"
   @ 17,11 Say "Cedidos    (S/N/T):" Color nGetColor(6) get xCedid Picture "!" valid xCedid$"SNT"
   @ 19,11 Say "Incluye Pagos (S/N/D):" Color nGetColor(6) get xPg Picture "!" valid xPg$"SND"
   @ 20,11 Say "Pagos desde:" Color nGetColor(6) get xFPagd when xPg<>"N"
   @ 21,11 Say "      hasta:" Color nGetColor(6) get xFPag when xPg<>"N"
   @ 22,11 Say "No registra pagos desde:" Color nGetColor(6) get xNRP when xPg<>"N"
   @ 20,40 Say "Monto para cancelar desde:" get xmontocanc1 Picture "9999999.99"
   @ 21,40 Say "                    hasta:" get xmontocanc2 Picture "9999999.99"
   Read
   if lastkey()==27
      exit
   endif
   op:= Confirm("Seleccione pase a ->",{"DEP.LEGAL    ",;
                                        "EX.JUDICIAL  ",;
                                        "JUDICIALES   ",;
                                        "INCOBRABLES  ",;
                                        "CEDIDOS      ",;
                                        "CANCELACIONES",;
                                        "PASE ABOGADO "},10,40,"M")
   if lastkey()==27
      loop
   endif
   xop:= confirm("Modo",{"Completo","Resumido","Resumen 2"})
   if xop==0
      loop
   endif 
   xxord:= confirm('Orden Por',{'DNI','NOMBRE','CREDITO'})
   if xxord==0
      loop
   endif
   aRegistros:= {}
   GetCAnt()
   if cierres->(!bof())
      dCierreAct:= cierres->feccierre
      dCierreAnt:= nCierre(dCierreAct,-1)
      dCierreNext:= nCierre(dCierreAct,1)
   else
      Error("Error en archivo de cierres")
      Return
   endif
   rabog:= 0
   do case
      case op==1 //DEP.LEGAL
         saux:= {|| rangos(caj_Cred->fecha,xfec1,xfec2) .and. (xAbogado==999 .or. caj_Cred->abogado==xAbogado) .and. Ctrl(xCance,caj_Cred->cancela) .and. Ctrl(xIncob,caj_Cred->fec3) .and. Ctrl(xJudic,caj_Cred->fec2) .and. cEsCedido(xCedid)}
      case op==2 //ex.judicial
         saux:= {|| rangos(caj_Cred->fec1,xfec1,xfec2) .and. (xAbogado==999 .or. caj_Cred->abogado==xAbogado) .and. Ctrl(xCance,caj_Cred->cancela) .and. Ctrl(xIncob,caj_Cred->fec3) .and. Ctrl(xJudic,caj_Cred->fec2) .and. cEsCedido(xCedid)}
      case op==3 //judicial
         saux:= {|| rangos(caj_Cred->fec2,xfec1,xfec2) .and. (xAbogado==999 .or. caj_Cred->abogado==xAbogado) .and. Ctrl(xCance,caj_Cred->cancela) .and. Ctrl(xIncob,caj_Cred->fec3) .and. Ctrl(xJudic,caj_Cred->fec2) .and. cEsCedido(xCedid)}
      case op==4 //incob
         saux:= {|| rangos(caj_Cred->fec3,xfec1,xfec2) .and. (xAbogado==999 .or. caj_Cred->abogado==xAbogado) .and. Ctrl(xCance,caj_Cred->cancela) .and. Ctrl(xIncob,caj_Cred->fec3) .and. Ctrl(xJudic,caj_Cred->fec2) .and. cEsCedido(xCedid)}
      case op==5 //cedidos
         saux:= {|| rangos(caj_Cred->fec4,xfec1,xfec2) .and. (xAbogado==999 .or. caj_Cred->abogado==xAbogado) .and. Ctrl(xCance,caj_Cred->cancela) .and. Ctrl(xIncob,caj_Cred->fec3) .and. Ctrl(xJudic,caj_Cred->fec2) .and. cEsCedido(xCedid)}
      case op==6 //cancelaciones
         saux:= {|| rangos(caj_Cred->cancela,xfec1,xfec2) .and. (xAbogado==999 .or. caj_Cred->abogado==xAbogado) .and. Ctrl(xCance,caj_Cred->cancela) .and. Ctrl(xIncob,caj_Cred->fec3) .and. Ctrl(xJudic,caj_Cred->fec2) .and. cEsCedido(xCedid)}
      case op==7 //pase a abogado
         saux:= {|| rangos(cualabog(@rabog,xFec1,xFec2),xfec1,xfec2) .and. (xAbogado==999 .or. rabog==xAbogado) .and. Ctrl(xCance,caj_Cred->cancela) .and. Ctrl(xIncob,caj_Cred->fec3) .and. Ctrl(xJudic,caj_Cred->fec2) .and. cEsCedido(xCedid)}
   endCase
   xdeudaini:= 0
   xtscc:= 0
   xpanti:= 0
   xganti:= 0
   xpagospos:= 0
   xGastospos:= 0
   sst1:= sst2:= sst3:= 0
   xletra:= 18
   xCedidos:= 0
   xNoCedidos:= 0
   xCantCred:= 0
   cCancela:= nCancela:= 0
   cIncob:= nIncob:= 0
   //StartPrn(,1)
   cta_Cte->(dbSetOrder(1))
   caj_Cred->(dbGoTop())
   While caj_Cred->(!Eof())
      if caj_cred->abogado==xAbogado
         xcantcred++
	 if cEsCedido("S")
	    xCedidos++
	    if !empty(caj_Cred->cancela)
	       cCancela++
	    endif
	    if !empty(caj_Cred->fec3)
	       cIncob++
	    endif
         else
	    xNoCedidos++
	    if !empty(caj_Cred->cancela)
	       nCancela++
	    endif
	    if !empty(caj_Cred->fec3)
	       nIncob++
	    endif
	 endif
      endif
      if caj_cred->(eval(btarj))
         if eval(saux)
            xok:= .t.
	    areacta:= 0
            if xPg<>"N"
	       xok:= empty(xFPagd)
	       auxultpago:= ctod("")
               areacta:= 0
               if cta_cte->(dbSeek(caj_Cred->(codop+Str(nrocred)),.f.))
                  areacta:= select("CTA_CTE")
               else
                  if cta_hist->(dbSeek(caj_Cred->(codop+Str(nrocred)),.f.))
                     areacta:= select("CTA_HIST")
                  endif
               endif
               if areacta<>0
                  auxirec:= (areacta)->(recno())
                  while (areacta)->(!Eof() .and. codop==caj_Cred->codop .and. nrocred==caj_Cred->nrocred)
                     if (areacta)->codint==2
                        if (areacta)->fecalt<=xFPag .and. (areacta)->fecalt>=xFPagd
                           xok:= .t.
                        endif
			if (areacta)->fecalt>auxultpago
			   auxultpago:= (areacta)->fecalt
			endif
                     endif
                     (areacta)->(dbSkip())
                  enddo
                  (areacta)->(dbgoto(auxirec))
               endif
            endif
	    if !empty(xNRP) .and. auxultpago>xNRP
	       xok:= .f.
	    endif
	    smpc:= ""
	    smpc2:= ""
	    smpcd:= ""
	    smpc2d:= ""
	    if xok
               Mae_oper->(cmpReturn(caj_Cred->codop,,1,.f.))
               mae_Cred->(cmpReturn(caj_Cred->(Codop+Str(nroCred)),,3,.f.))
               //calcular el monto para cancelar
               if empty(caj_cred->cancela) .and. !rangos(caj_cred->abogado,20,40) .and. !str(caj_cred->abogado,1)$"0456" .and. !empty(caj_cred->fec2) .and. caj_cred->fec3<caj_cred->fec2
                  nnPagos:= nnGastos:= nnDeudaIni:= 0
         	  xda:= 0
         	  xfda:= ctod("")
         	  xuda:= ""
		  _fup:= ctod("")
                  xPuniJ:= JPunitorios(,@nnPagos,@nnGastos,@nnDeudaIni,@_fup,,@xda,@xfda,@xuda,mydate())
                  if !empty(xfda) 
         	     if xfda>=mydate()
         	        _mc:= xda
		        xok:= xda>=xmontocanc1 .and. xda<=xmontocanc2
			if xop>=2
             	           smpcd+= n_whoami(xuda)
             	           smpc+= str(xda,10,2)
			else   
             	           smpc+= "P/CANCELAR: $"+alltrim(str(xda,10,2))+" ("+n_whoami(xuda)+")"
			endif
         	     else
         	        if nnDeudaIni+nnGastos+xPuniJ-nnPagos>xda
           	           _mc:= nnDeudaIni+nnGastos+xPuniJ-nnPagos
  			   if xop>=2
             	              smpc+= str(_mc,10,2)
			   else   
                  	      smpc+= "P/CANCELAR: $"+alltrim(str(_mc,10,2))
			   endif
  		           xok:= _mc>=xmontocanc1 .and. _mc<=xmontocanc2
         	        else
         	           _mc:= xda
  			   if xop>=2
             	              smpc+= str(xda,10,2)
               	              smpcd+= n_whoami(xuda)
			   else   
               	              smpc+= "P/CANCELAR: $"+alltrim(str(xda,10,2))+" ("+n_whoami(xuda)+")"
			   endif      
  		           xok:= _mc>=xmontocanc1 .and. _mc<=xmontocanc2
         	        endif
         	     endif   
         	  else
         	     _mc:= nnDeudaIni+nnGastos+xPuniJ-nnPagos
		     xok:= _mc>=xmontocanc1 .and. _mc<=xmontocanc2
  		     if xop>=2
             	        smpc+= str(_mc,10,2)
		     else   
  		        smpc+= "P/CANELAR: $"+alltrim(str(_mc,10,2))
		     endif	
         	  endif	    	 
/////////////////////////////////////////////////////
                  //calcular aca el monto adeudado a la fecha del ultimo pago
		  if !empty(_fup)
                     nnPagos:= nnGastos:= nnDeudaIni:= 0
         	     xda:= 0
         	     xfda:= ctod("")
         	     xuda:= ""
                     xPuniJ:= JPunitorios(,@nnPagos,@nnGastos,@nnDeudaIni,,,@xda,@xfda,@xuda,_fup)
                     if !empty(xfda) 
         	        if xfda>=mydate()
         	           _mc:= xda
			   if xop>=2
             	              smpc2+= str(xda,10,2)
             	              smpc2d+= n_whoami(xuda)
                           else			      
             	              smpc2+= "P/CANC("+dtoc(_fup)+") $"+alltrim(str(xda,10,2))+" ("+n_whoami(xuda)+")"
			   endif
         	        else
         	           if nnDeudaIni+nnGastos+xPuniJ-nnPagos>xda
           	              _mc:= nnDeudaIni+nnGastos+xPuniJ-nnPagos
			      if xop>=2
              	                 smpc2+= str(_mc,10,2)
			      else
              	                 smpc2+= "P/CANC("+dtoc(_fup)+") $"+alltrim(str(_mc,10,2))
			      endif
         	           else
         	              _mc:= xda
			      if xop>=2
               	                 smpc2+= str(xda,10,2)
             	                 smpc2d+= n_whoami(xuda)
                              else			      
              	                 smpc2+= "P/CANC("+dtoc(_fup)+") $"+alltrim(str(xda,10,2))+" ("+n_whoami(xuda)+")"
			      endif	 
         	           endif
         	        endif   
         	     else
         	        _mc:= nnDeudaIni+nnGastos+xPuniJ-nnPagos
 		        if xop>=2
              	           smpc2+= str(_mc,10,2)
			else
  		           smpc2+= "P/CANC("+dtoc(_fup)+") $"+alltrim(str(_mc,10,2))
			endif   
         	     endif	    	 
                  endif   
		  //fin calculo
/////////////////////////////////////////////////////
               endif
               if areacta<>0
                  (areacta)->(dbgoto(auxirec))
               endif
	    endif
            if xok
               //tTrasLegCre(@h,op,xop)
               //SetCourier(.t.,xletra)
               mae_Cred->(cmpReturn(caj_Cred->(Codop+Str(nroCred)),,3,.f.))
	       if xop>=2      
	          if xop==3             //1                                                                                                          //2           //3                  //4                 
  	             aAdd(aRegistros,{{caj_Cred->(Codop+"-"+Str(nroCred))+' '+left(mae_cli->(cmpReturn(mae_cred->codsolic,{|| nombre},1,.f.)),10)},mae_cred->codsolic,mae_cli->nombre,mae_cred->(codop+str(nrocred))})
		  else
  	             aAdd(aRegistros,{{caj_Cred->(Codop+"-"+Str(nroCred))+' '+mae_cli->(cmpReturn(mae_cred->codsolic,{|| nombre},1,.f.))},mae_cred->codsolic,mae_cli->nombre,mae_cred->(codop+str(nrocred))})
		  endif
		  rpos:= len(aRegistros)
                  //? caj_Cred->(Codop+"-"+Str(nroCred)),mae_cli->(cmpReturn(mae_cred->codsolic,{|| nombre},1,.f.))
	       else
	          aAdd(aRegistros,{{caj_Cred->(Codop+"-"+Str(nroCred))+' '+str(mae_cred->codsolic)+' '+mae_cli->(cmpReturn(mae_cred->codsolic,{|| nombre},1,.f.))+" MC:"+alltrim(str(getmora()))},mae_cred->codsolic,mae_cli->nombre,mae_cred->(codop+str(nrocred))})
		  rpos:= len(aRegistros)
                  //? caj_Cred->(Codop+"-"+Str(nroCred)),mae_cred->codsolic,mae_cli->(cmpReturn(mae_cred->codsolic,{|| nombre},1,.f.))
  	          //?? " MC:"+alltrim(str(getmora())) 
                  if tarjetas->(cmpreturn(mae_cred->codsolic,,2,.f.))
	             if en_ajt(mae_cred->codsolic)
		        if empty(caj_tarj->cancela) .and. str(caj_tarj->abogado,1)$"045"
			   aRegistros[rpos,1,1]+= " "+tarjetas->ntarj+" "+str(tarjetas->nrosol)+" MT:"+alltrim(str(GetMoraTarj(tarjetas->titular,dCierreNext,dCierreAct,.t.,0.30))) 
    	                   //?? "",tarjetas->ntarj,str(tarjetas->nrosol)
  	                   //?? " MT:"+alltrim(str(GetMoraTarj(tarjetas->titular,dCierreNext,dCierreAct,.t.,0.30))) 
		        endif	
		     endif     
	          endif
		  aAdd(aRegistros[rpos,1],"      +-» "+dtoc(caj_Cred->fecha)+" "+;
                    dtoc(CFecPase())+" "+;
                    dtoc(caj_Cred->fec1)+" "+;
                    dtoc(caj_Cred->fec2)+" "+;
                    dtoc(caj_Cred->fec3)+" "+;
                    dtoc(caj_Cred->fec4)+" "+;
                    dtoc(caj_Cred->cancela))
                  /*
                  ? "      +-»",caj_Cred->fecha,;
                    CFecPase(),;
                    caj_Cred->fec1,;
                    caj_Cred->fec2,;
                    caj_Cred->fec3,;
                    caj_Cred->fec4,;
                    caj_Cred->cancela*/
	       endif
               xscc:= 0
               if xPg<>"N"
                  if areacta<>0
                     aMov1:= {}
                     aMov2:= {}
                     aGas:= {}
                     xsaldo:= 0
                     xpagos:= 0
                     xGastos:= 0
                     ultcta:= 0
                     xultpago:= ctod('')
                     xpagosant:= 0
                     xgastosant:= 0
                     if !empty(caj_cred->fec2)
                        //en jucio
                        while (areacta)->(!Eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nrocred)
                           if (areacta)->fecalt<=xFPag
                              if (areacta)->fecalt<=caj_cred->fec2
                                 //es un movimiento en ACT. o extraJUDIC sumar el saldo.
                                 xsaldo+= (areacta)->(debe-haber)
                                 xscc+= (areacta)->(debe-haber)
                                 if ultcta<(areacta)->cuota
                                    ultcta:= (areacta)->cuota
                                    xpagosant:= 0
                                    aMov1:= {}
                                 endif
                                 if (areacta)->codint==5 .and. (areacta)->fecalt>=caj_cred->fecha .and. (areacta)->fecalt>=xfpagd
                                    xgastosant+= (areacta)->debe
                                    aAdd(aGas,{(areacta)->fecalt,(areacta)->debe,"GASTOS*"})
                                 endif
                                 if (areacta)->codint==2 .and. (areacta)->fecalt>=xfpagd
                                    xpagosant+= (areacta)->haber
                                    aAdd(aMov1,{(areacta)->fecalt,(areacta)->haber,"A.CTA.:"})
                                 endif
                              else
                                 if (areacta)->codint==5 .and. (areacta)->fecalt>=caj_cred->fecha .and. (areacta)->fecalt>=xfpagd
                                    xgastos+= (areacta)->debe
                                    aAdd(aGas,{(areacta)->fecalt,(areacta)->debe,"G.JUD.*"})
                                 endif
                                 if (areacta)->codint==2 .and. (areacta)->fecalt>=xfpagd
                                    xpagos+= (areacta)->haber
                                    xultpago:= (areacta)->fecalt
                                    pmov2:= aScan(aMov2,{|x| x[1]==(areacta)->fecalt .and. x[3]=="P.JUD:"})
                                    if pmov2==0
                                       aAdd(aMov2,{(areacta)->fecalt,(areacta)->haber,"P.JUD:"})
                                    else
                                       aMov2[pmov2,2]+=(areacta)->haber
                                    endif
                                 endif
                              endif
                           endif
                           (areacta)->(dbSkip())
                        enddo
                        //controlar el saldo de cuotas
                        if abs(mae_Cred->(ImpCuota*(cuotas-ultcta))-xSaldo)<1
                           //quiere decir que ultcta es una cuota canc.
                           xpagosant:= 0
                           aMov1:= {}
                        else
                           xsaldo:= mae_cred->(impcuota*(cuotas-ultcta+1))
                        endif
                     else
                        while (areacta)->(!Eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nrocred)
                           if (areacta)->fecalt<=xFPag
                              if left((areacta)->recibo,1)=="X"
                                 xrecibo:= substr((areacta)->recibo,2)
                              else
                                 xrecibo:= (areacta)->recibo
                              endif
                              if substr(xrecibo,2,1)!="3"
                                 //es un movimiento en ACT. sumar el saldo.
                                 xscc+= (areacta)->(debe-haber)
                                 xsaldo+= (areacta)->(debe-haber)
                                 if ultcta<(areacta)->cuota
                                    ultcta:= (areacta)->cuota
                                    xpagosant:= 0
                                    aMov1:= {}
                                 endif
                                 if (areacta)->codint==5 .and. (areacta)->fecalt>=caj_cred->fecha .and. (areacta)->fecalt>=xfpagd
                                    xgastosant+= (areacta)->debe
                                    aAdd(aGas,{(areacta)->fecalt,(areacta)->debe,"GASTOS*"})
                                 endif
                                 if (areacta)->codint==2 .and. (areacta)->fecalt>=xfpagd
                                    xpagosant+= (areacta)->haber
                                    aAdd(aMov1,{(areacta)->fecalt,(areacta)->haber,"A.CTA.:"})
                                 endif
                              else
                                 if (areacta)->codint==5 .and. (areacta)->fecalt>=caj_cred->fecha .and. (areacta)->fecalt>=xfpagd
                                    xgastos+= (areacta)->debe
                                    aAdd(aGas,{(areacta)->fecalt,(areacta)->debe,"GASTOS*"})
                                 endif
                                 if (areacta)->codint==2 .and. (areacta)->fecalt>=xfpagd
                                    xpagos+= (areacta)->haber
                                    xultpago:= (areacta)->fecalt
                                    pmov2:= aScan(aMov2,{|x| x[1]==(areacta)->fecalt .and. x[3]=="PAGOS:"})
                                    if pmov2==0
                                       aAdd(aMov2,{(areacta)->fecalt,(areacta)->haber,"PAGOS:"})
                                    else
                                       aMov2[pmov2,2]+=(areacta)->haber
                                    endif
                                 endif
                              endif
                           endif
                           (areacta)->(dbSkip())
                        enddo
                        //controlar el saldo de cuotas
                        if abs(mae_Cred->(ImpCuota*(cuotas-ultcta))-xSaldo)<1
                           //quiere decir que ultcta es una cuota canc.
                           xpagosant:= 0
                           aMov1:= {}
                        else
                           xsaldo:= mae_cred->(impcuota*(cuotas-ultcta+1))
                        endif
                     endif
                     cod:= mae_cred->codop
                     cre:= mae_cred->nrocred
                     Gastoscr->(dbSetOrder(2))
                     if Gastoscr->(dbSeek(cod+Str(Cre,10),.f.))
                        if caj_cred->fecha>ctod("21/6/95")
                           aGas:= {}
                           xGastosant:= 0
                           xGastos:= 0
                        endif
                        While Gastoscr->(!Eof() .and. codop==cod .and. nrocred==cre)
                           if Gastoscr->fecha<=xfpag  .and. gastoscr->fecha>=xfpagd
                              mot_gast->(cmpReturn(Gastoscr->codigo,,1,.f.))
                              aAdd(aGas,{Gastoscr->fecha,Gastoscr->monto,mot_gast->descrip})
                              if !empty(caj_Cred->fec2)
                                 if Gastoscr->fecha<= Caj_cred->fec2
                                    xGastosant+= Gastoscr->monto
                                 else
                                    xGastos+= Gastoscr->monto
                                 endif
                              else
                                 if Gastoscr->fecha<Caj_cred->fecha
                                    xGastosant+= Gastoscr->monto
                                 else
                                    xGastos+= Gastoscr->monto
                                 endif
                              endif
                           endif
                           Gastoscr->(dbSkip())
                        EndDo
                     endif
                     Gastoscr->(dbSetOrder(1))
		     if xop>=2
		        rrpos:= len(aRegistros[rpos,1])
			if xop==3
			
			   xfp:= CFecPase()
			   if !empty(xfp)
  	   		      xfj:= strzero(month(xfp),2)+"/"+substr(str(year(xfp),4),3)
			   else
  	   		      xfj:= strzero(month(caj_cred->fec2),2)+"/"+substr(str(year(caj_cred->fec2),4),3)
			   endif
   		           aRegistros[rpos,1,rrpos]+= " "+xfj+" "+str(xSaldo,10,2)+" "+dtoc(xultpago)+" "+str(xpagos,10,2)
			else
   		           aRegistros[rpos,1,rrpos]+= " "+str(xSaldo,10,2)+" "+smpc+" "+dtoc(xultpago)+" "+str(xpagos,10,2)
			endif
		        //?? "",str(xSaldo,10,2),smpc,xultpago,str(xpagos,10,2)
		     else
		        rrpos:= len(aRegistros[rpos,1])
		        aRegistros[rpos,1,rrpos]+= ' '+str(xSaldo,10,2)+' '+str(xpagosant,10,2)+' '+Str(xgastos+xGastosAnt,8,2)+' '+Str(xscc,8,2)
		        aRegistros[rpos,1,rrpos]+= ' '+abogado->(cmpReturn(caj_Cred->abogado,{|| left(nombre,10)},1,.f.))
		        aRegistros[rpos,1,rrpos]+= ' '+str(xpagos,10,2)+' '+dtoc(xultpago)
		        aRegistros[rpos,1,rrpos]+= ' '+smpc+' '+smpc2
			/*
                        ?? '',str(xSaldo,10,2),str(xpagosant,10,2),Str(xgastos+xGastosAnt,8,2),Str(xscc,8,2)
                        ?? '',abogado->(cmpReturn(caj_Cred->abogado,{|| left(nombre,10)},1,.f.))
                        ?? '',str(xpagos,10,2),xultpago
      		        ?? '',smpc,smpc2
			*/
		     endif
                     st1:= st2:= st3:= 0
                     if xpg=="D"
                        tope:= max(max(len(aMov1),len(aMov2)),len(aGas))
                        For I:= 1 to tope
			    aAdd(aRegistros[rpos,1],"")
                            //?
                            if i<=Len(aMov1)
  		               rrpos:= len(aRegistros[rpos,1])
  		               aRegistros[rpos,1,rrpos]+= PadR(aMov1[i,3],15)+' '+dtoc(aMov1[i,1])+' '+Str(aMov1[i,2],12,2)
                               //?? PadR(aMov1[i,3],15),aMov1[i,1],Str(aMov1[i,2],12,2)
                               st1+= aMov1[i,2]
                            else
  		               rrpos:= len(aRegistros[rpos,1])
  		               aRegistros[rpos,1,rrpos]+= Space(37)
                               //?? Space(37)
                            endif
  		            aRegistros[rpos,1,rrpos]+= Space(3)
                            //?? Space(3)
                            if i<=Len(aMov2)
  		               aRegistros[rpos,1,rrpos]+= PadR(aMov2[i,3],15)+' '+dtoc(aMov2[i,1])+' '+Str(aMov2[i,2],12,2)
                               //?? PadR(aMov2[i,3],15),aMov2[i,1],Str(aMov2[i,2],12,2)
                               st2+= aMov2[i,2]
                            else
  		               aRegistros[rpos,1,rrpos]+= Space(37)
                               //?? Space(37)
                            endif
  		            aRegistros[rpos,1,rrpos]+= Space(3)
                            //?? Space(3)
                            if i<=Len(aGas)
  		               aRegistros[rpos,1,rrpos]+= PadR(aGas[i,3],15)+' '+dtoc(aGas[i,1])+' '+Str(aGas[i,2],12,2)
                               //?? PadR(aGas[i,3],15),aGas[i,1],Str(aGas[i,2],12,2)
                               st3+= aGas[i,2]
                            else
  		               aRegistros[rpos,1,rrpos]+= Space(37)
                               //?? Space(37)
                            endif
                        EndFor
                        if st1<>0 .or. st2<>0 .or. st3<>0
			   aAdd(aRegistros[rpos,1],"")
  		           rrpos:= len(aRegistros[rpos,1])
  		           aRegistros[rpos,1,rrpos]+= Space(15)+' '+Space(8)+' '+Str(st1,12,2)+'   '+Space(15)+' '+Space(8)+' '+Str(st2,12,2)+'   '+Space(15)+' '+Space(8)+' '+Str(st3,12,2)
                           //? Space(15),Space(8),Str(st1,12,2)," ",Space(15),Space(8),Str(st2,12,2)," ",Space(15),Space(8),Str(st3,12,2)
                        endif
                     endif
                     sst1:= st1
                     sst2:= st2
                     sst3:= st3
                     xtscc+= xscc
                     xdeudaini+= xSaldo
                     xpanti+= xPagosAnt
                     xganti+= xGastosAnt
                     xpagospos+= xPagos
                     xgastospos+= xGastos
                  else
  		     rrpos:= len(aRegistros[rpos,1])
  		     aRegistros[rpos,1,rrpos]+= "ERROR EN CTACTE"
                     //?? "ERROR EN CTACTE"
                  endif
               endif
               //SetCourier(.f.)
            endif
         endif
      endif
      caj_Cred->(dbSkip())
   EndDo
   //aca ordenar el array
   aRegistros:= asort(aRegistros,,,{|x,y| x[xxord+1]<y[xxord+1]})

   StartPrn(,1)
   for rpos:= 1 to len(aRegistros)   
      tTrasLegCre(@h,op,xop)
      SetCourier(.t.,xletra)
      for rrpos:= 1 to len(aRegistros[rpos,1])
         ? aRegistros[rpos,1,rrpos]
      endfor
      SetCourier(.f.)
   endfor
   
   if sst1<>0 .or. sst2<>0 .or. sst3<>0
      SetCourier(.t.,xletra)
      ? Space(15),Space(8),Str(sst1,12,2)," ",Space(15),Space(8),Str(sst2,12,2)," ",Space(15),Space(8),Str(sst3,12,2)
      SetCourier(.f.)
   endif
   if xop<2
      ?
      ? "Total de deudas iniciales.:",str(xdeudaini,12,2)
      ?
      ? "Total de pagos a cuenta...:",str(xpanti,12,2)
      ?
      ? "Total de pagos en legales.:",str(xpagospos,12,2)
      ?
      ? "Total de gastos en legales:",str(xgastospos,12,2)
      ?
      ? "Total de otros gastos.....:",str(xganti,12,2)
      ?
      ? "Total de Saldo Traspasado.:",str(xtscc,12,2)
   endif
   if xop==3
      ?
      ? "+----------------+----------+-------+----------+-------+----------+-------+"
      ? "|DETALLE         |  DIRECTOS| PORC. |   CEDIDOS| PORC. |     TOTAL| PORC. |"
      ? "+----------------+----------+-------+----------+-------+----------+-------+"
      ? "|TRASPASADOS     |"+str(xNoCedidos,10,2)+"|"+str(100/xCantCred*xNoCedidos,7,2)+"|"+str(xCedidos,10,2)+"|"+str(100/xCantCred*xCedidos,7,2)+"|"+str(xCantCred,10,2)+"|       |"
      ? "+----------------+----------+-------+----------+-------+----------+-------+"
      ? "|CANCELADOS      |"+str(nCancela,10,2)+"|"+str(100/xNoCedidos*nCancela,7,2)+"|"+str(cCancela,10,2)+"|"+str(100/xCedidos*cCancela,7,2)+"|"+str(nCancela+cCancela,10,2)+"|"+str(100/xCantCred*(nCancela+cCancela),7,2)+"|"
      ? "+----------------+----------+-------+----------+-------+----------+-------+"
      ? "|INCOBRABLES     |"+str(nIncob,10,2)+"|"+str(100/xNoCedidos*nIncob,7,2)+"|"+str(cIncob,10,2)+"|"+str(100/xCedidos*cIncob,7,2)+"|"+str(nIncob+cIncob,10,2)+"|"+str(100/xCantCred*(nIncob+cIncob),7,2)+"|"
      ? "+----------------+----------+-------+----------+-------+----------+-------+"
   endif
   Eject
   EndPrn()
enddo
Restore Screen From Scr
Return


Function tTrasLegCre(h,op,xop)
if h==1 .or. prow()>if(xop==1,40,55)
   if h>1
      eject
   endif
   if xop==1
      setOrientation(1)
   endif
   ? "                               Emitido el:",date(),time()
   ? nExpande("CREDITOS EN LEGALES")
   do case
      case op==1 //DEP.LEGAL
         ? nNegrita("LISTADO DE DEP.LEGAL ")
      case op==2 //ex.judicial
         ? nNegrita("LISTADO DE EXTRA JUDICIAL")
      case op==3 //judicial
         ? nNegrita("LISTADO DE JUDICIALES")
      case op==4 //incob
         ? nNegrita("LISTADO DE INCOBRABLES")
      case op==5 //cedidos
         ? nNegrita("LISTADO DE CEDIDOS")
      case op==6 //cancelaciones
         ? nNegrita("LISTADO DE CANCELACIONES")
   endCase
   ? nNegrita("PERIODO: "+DTOC(xFec1)+" - "+DTOC(xFec2)+"                  HOJA:"+Str(h,3))
   ?
   ?
   SetCourier(.t.,xletra)
   do case
   case xop==3
      ? "CREDITO        CLIENTE    F.JU. DEUDA INI. ULT.PAGO      PAGOS"
    //   123-1234567890 1234567890 12/12 1234567890 12/12/12 1234567890
   case xop==2
      ? "CREDITO        CLIENTE                                 DEUDA INI. DEUDA ACT. ULT.PAGO      PAGOS"
    //   123-1234567890 1                                       1234567890 1234567890 12/12/12 1234567890
   otherwise
      ? "      CREDITO                CLIENTE                   "
      ? "      +-» DEP.LEG  ABOGADO  EX.JUD.  JUDICIAL INCOBRA. CEDIDO   CANCELA. DEUDA INI. PAGO A CTA  GASTOS  Cta.Cte.  ABOGADO   PAGO LEG.  ULT.PAGO"
   endcase
   SetCourier(.f.)
   SetComp(.f.)
   h++
endif
Return

Function dgiLegCre()
local scr:= saveScreen(),op,h
local btarj:= {|| !PROPIO$NOPROPIO}
xfec1:= xfec2:= myDate()
xAbogado:= 0
xCance:= " "
xIncob:= " "
xJudic:= " "
xCedid:= " "
While .t.
   h:=1
   xPG:= " "
   nRecu(10,10,20,70)
   @ 11,11 Say "Fecha Desde:" Color nGetColor(6) get xfec1 valid !Empty(xfec1)
   @ 12,11 Say "Fecha Hasta:" Color nGetColor(6) get xfec2 valid xFec2>=xfec1
   @ 13,11 Say "Abogado....:" Color nGetColor(6) get xAbogado Picture "999" valid {|| xx:= if(xAbogado==999 .or. xAbogado==0,.t.,AyuAbogado(@xAbogado)),Say(abogado->nombre),xx }
   @ 14,11 Say "Cancelados (S/N/T):" Color nGetColor(6) get xCance Picture "!" valid xCance$"SNT"
   @ 15,11 Say "Incobrables(S/N/T):" Color nGetColor(6) get xIncob Picture "!" valid xIncob$"SNT"
   @ 16,11 Say "Judiciales (S/N/T):" Color nGetColor(6) get xJudic Picture "!" valid xJudic$"SNT"
   @ 17,11 Say "Cedidos    (S/N/T):" Color nGetColor(6) get xCedid Picture "!" valid xCedid$"SNT"
   @ 19,11 Say "Incluye Pagos (S/N/D):" Color nGetColor(6) get xPg Picture "!" valid xPg$"SND"
   Read
   if lastkey()==27
      exit
   endif
   op:= Confirm("Seleccione pase a ->",{"DEP.LEG.     ",;
                                        "EX.JUDICIAL  ",;
                                        "JUDICIALES   ",;
                                        "INCOBRABLES  ",;
                                        "CEDIDOS      ",;
                                        "CANCELACIONES"},10,40,"M")
   if lastkey()==27
      loop
   endif
   do case
      case op==1 //DEP.LEG.
         saux:= {|| rangos(caj_Cred->fecha,xfec1,xfec2) .and. (xAbogado==999 .or. caj_Cred->abogado==xAbogado) .and. Ctrl(xCance,caj_Cred->cancela) .and. Ctrl(xIncob,caj_Cred->fec3) .and. Ctrl(xJudic,caj_Cred->fec2) .and. Ctrl(xCedid,caj_Cred->fec4)}
      case op==2 //ex.judicial
         saux:= {|| rangos(caj_Cred->fec1,xfec1,xfec2) .and. (xAbogado==999 .or. caj_Cred->abogado==xAbogado) .and. Ctrl(xCance,caj_Cred->cancela) .and. Ctrl(xIncob,caj_Cred->fec3) .and. Ctrl(xJudic,caj_Cred->fec2) .and. Ctrl(xCedid,caj_Cred->fec4)}
      case op==3 //judicial
         saux:= {|| rangos(caj_Cred->fec2,xfec1,xfec2) .and. (xAbogado==999 .or. caj_Cred->abogado==xAbogado) .and. Ctrl(xCance,caj_Cred->cancela) .and. Ctrl(xIncob,caj_Cred->fec3) .and. Ctrl(xJudic,caj_Cred->fec2) .and. Ctrl(xCedid,caj_Cred->fec4)}
      case op==4 //incob
         saux:= {|| rangos(caj_Cred->fec3,xfec1,xfec2) .and. (xAbogado==999 .or. caj_Cred->abogado==xAbogado) .and. Ctrl(xCance,caj_Cred->cancela) .and. Ctrl(xIncob,caj_Cred->fec3) .and. Ctrl(xJudic,caj_Cred->fec2) .and. Ctrl(xCedid,caj_Cred->fec4)}
      case op==5 //cedidos
         saux:= {|| rangos(caj_Cred->fec4,xfec1,xfec2) .and. (xAbogado==999 .or. caj_Cred->abogado==xAbogado) .and. Ctrl(xCance,caj_Cred->cancela) .and. Ctrl(xIncob,caj_Cred->fec3) .and. Ctrl(xJudic,caj_Cred->fec2) .and. Ctrl(xCedid,caj_Cred->fec4)}
      case op==6 //cancelaciones
         saux:= {|| rangos(caj_Cred->cancela,xfec1,xfec2) .and. (xAbogado==999 .or. caj_Cred->abogado==xAbogado) .and. Ctrl(xCance,caj_Cred->cancela) .and. Ctrl(xIncob,caj_Cred->fec3) .and. Ctrl(xJudic,caj_Cred->fec2) .and. Ctrl(xCedid,caj_Cred->fec4)}
   endCase
   xdeudaini:= 0
   xpanti:= 0
   xganti:= 0
   xpagospos:= 0
   xGastospos:= 0
   xpunitpos:= 0
   sst1:= sst2:= sst3:= 0
   StartPrn(,1)
   cta_Cte->(dbSetOrder(1))
   caj_Cred->(dbGoTop())
   While caj_Cred->(!Eof())
      if caj_cred->(eval(btarj))
         if eval(saux)
            tdgiLegCre(@h,op)
            SetComp(.t.)
            mae_Cred->(cmpReturn(caj_Cred->(Codop+Str(nroCred)),,3,.f.))
            ? caj_Cred->(Codop+"-"+Str(nroCred)),mae_cli->(cmpReturn(mae_cred->codsolic,{|| nombre},1,.f.))
            if xPg<>"N"
               if cta_cte->(dbSeek(mae_Cred->(codop+Str(nrocred)),.f.))
                  aMov1:= {}
                  aMov2:= {}
                  aGas:= {}
                  xsaldo:= 0
                  xpagos:= 0
                  xGastos:= 0
                  ultcta:= 0
                  xultpago:= ctod('')
                  xpagosant:= 0
                  xgastosant:= 0
                  nnPagos:= nnGastos:= nnDeudaIni:= 0
                  Mae_oper->(cmpReturn(mae_Cred->codop,,1,.f.))
                  xPuniJ:= JPunitorios(,@nnPagos,@nnGastos,@nnDeudaIni)
                  nnGastos:= -nnGastos
                  /*
                  if !empty(caj_cred->fec2)
                     //en jucio
                     while cta_Cte->(!Eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nrocred)
                        if cta_Cte->fecalt<=caj_cred->fec2
                           //es un movimiento en act. o extrajudi  sumar el saldo.
                           xsaldo+= cta_cte->(debe-haber)
                           if ultcta<cta_Cte->cuota
                              ultcta:= cta_Cte->cuota
                              xpagosant:= 0
                              aMov1:= {}
                           endif
                           if cta_Cte->codint==5 .and. cta_cte->fecalt>=caj_cred->fecha
                              xgastosant+= cta_Cte->debe
                              aAdd(aGas,{cta_cte->fecalt,cta_cte->debe,"GASTOS*"})
                           endif
                           if cta_Cte->codint==2
                              xpagosant+= cta_Cte->haber
                              aAdd(aMov1,{cta_cte->fecalt,cta_cte->haber,"A.CTA.:"})
                           endif
                        else
                           if cta_Cte->codint==5 .and. cta_cte->fecalt>=caj_cred->fecha
                              xgastos+= cta_Cte->debe
                              aAdd(aGas,{cta_cte->fecalt,cta_cte->debe,"G.JUD.*"})
                           endif
                           if cta_Cte->codint==2
                              xpagos+= cta_cte->haber
                              xultpago:= cta_cte->fecalt
                              aAdd(aMov2,{cta_cte->fecalt,cta_cte->haber,"P.JUD:"})
                           endif
                        endif
                        cta_cte->(dbSkip())
                     enddo
                     //controlar el saldo de cuotas
                     if abs(mae_Cred->(ImpCuota*(cuotas-ultcta))-xSaldo)<1
                        //quiere decir que ultcta es una cuota canc.
                        xpagosant:= 0
                        aMov1:= {}
                     else
                        xsaldo:= mae_cred->(impcuota*(cuotas-ultcta+1))
                     endif
                  else
                     while cta_Cte->(!Eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nrocred)
                        if left(cta_cte->recibo,1)=="X"
                           xrecibo:= substr(cta_cte->recibo,2)
                        else
                           xrecibo:= cta_cte->recibo
                        endif
                        if substr(xrecibo,2,1)!="3"
                           //es un movimiento en judi sumar el saldo.
                           xsaldo+= cta_cte->(debe-haber)
                           if ultcta<cta_Cte->cuota
                              ultcta:= cta_Cte->cuota
                              xpagosant:= 0
                              aMov1:= {}
                           endif
                           if cta_Cte->codint==5 .and. cta_cte->fecalt>=caj_cred->fecha
                              xgastosant+= cta_Cte->debe
                              aAdd(aGas,{cta_cte->fecalt,cta_cte->debe,"GASTOS*"})
                           endif
                           if cta_Cte->codint==2
                              xpagosant+= cta_Cte->haber
                              aAdd(aMov1,{cta_cte->fecalt,cta_cte->haber,"A.CTA.:"})
                           endif
                        else
                           if cta_Cte->codint==5 .and. cta_cte->fecalt>=caj_cred->fecha
                              xgastos+= cta_Cte->debe
                              aAdd(aGas,{cta_cte->fecalt,cta_cte->debe,"GASTOS*"})
                           endif
                           if cta_Cte->codint==2
                              xpagos+= cta_cte->haber
                              xultpago:= cta_cte->fecalt
                              aAdd(aMov2,{cta_cte->fecalt,cta_cte->haber,"PAGOS:"})
                           endif
                        endif
                        cta_cte->(dbSkip())
                     enddo
                     //controlar el saldo de cuotas
                     if abs(mae_Cred->(ImpCuota*(cuotas-ultcta))-xSaldo)<1
                        //quiere decir que ultcta es una cuota canc.
                        xpagosant:= 0
                        aMov1:= {}
                     else
                        xsaldo:= mae_cred->(impcuota*(cuotas-ultcta+1))
                     endif
                  endif
                  cod:= mae_cred->codop
                  cre:= mae_cred->nrocred
                  Gastoscr->(dbSetOrder(2))
                  if Gastoscr->(dbSeek(cod+Str(Cre,10),.f.))
                     if caj_cred->fecha>ctod("21/6/95")
                        aGas:= {}
                        xGastosant:= 0
                        xGastos:= 0
                     endif
                     While Gastoscr->(!Eof() .and. codop==cod .and. nrocred==cre)
                        mot_gast->(cmpReturn(Gastoscr->codigo,,1,.f.))
                        aAdd(aGas,{Gastoscr->fecha,Gastoscr->monto,mot_gast->descrip})
                        if !empty(caj_Cred->fec2)
                           if Gastoscr->fecha<= Caj_cred->fec2
                              xGastosant+= Gastoscr->monto
                           else
                              xGastos+= Gastoscr->monto
                           endif
                        else
                           if Gastoscr->fecha<Caj_cred->fecha
                              xGastosant+= Gastoscr->monto
                           else
                              xGastos+= Gastoscr->monto
                           endif
                        endif
                        Gastoscr->(dbSkip())
                     EndDo
                  endif
                  Gastoscr->(dbSetOrder(1))
                  */
                  ?? '',str(nnDeudaini,10,2)
                  ?? '',Str(nngastos,8,2)
                  ?? '',str(xpunij,10,2)
                  ?? '',str(nnpagos,10,2)
                  ?? '',str(nnDeudaIni+nnGastos+xpunij-nnpagos,10,2)
                  ?? "",verjuzgado(space(19)+mae_Cred->(codop+Str(nrocred)))
                  st1:= st2:= st3:= 0
                  if xpg=="D"
                     tope:= max(max(len(aMov1),len(aMov2)),len(aGas))
                     For I:= 1 to tope
                         ?
                         if i<=Len(aMov1)
                            ?? PadR(aMov1[i,3],15),aMov1[i,1],Str(aMov1[i,2],12,2)
                            st1+= aMov1[i,2]
                         else
                            ?? Space(37)
                         endif
                         ?? Space(3)
                         if i<=Len(aMov2)
                            ?? PadR(aMov2[i,3],15),aMov2[i,1],Str(aMov2[i,2],12,2)
                            st2+= aMov2[i,2]
                         else
                            ?? Space(37)
                         endif
                         ?? Space(3)
                         if i<=Len(aGas)
                            ?? PadR(aGas[i,3],15),aGas[i,1],Str(aGas[i,2],12,2)
                            st3+= aGas[i,2]
                         else
                            ?? Space(37)
                         endif
                     EndFor
                     if st1<>0 .or. st2<>0 .or. st3<>0
                        ? Space(15),Space(8),Str(st1,12,2)," ",Space(15),Space(8),Str(st2,12,2)," ",Space(15),Space(8),Str(st3,12,2)
                     endif
                  endif
                  sst1:= st1
                  sst2:= st2
                  sst3:= st3
                  xdeudaini+= nnDeudaIni
                  xpagospos+= nnPagos
                  xgastospos+= nnGastos
                  xpunitpos+= xpunij
               else
                  ?? "ERROR EN CTACTE"
               endif
            endif
            SetComp(.f.)
         endif
      endif
      caj_Cred->(dbSkip())
   EndDo
   ?
   ? "Total de deudas iniciales.:",str(xdeudaini,12,2)
   ?
   ? "Total de gastos en legales:",str(xgastospos,12,2)
   ?
   ? "Total de punitorios al dia:",str(xpunitpos,12,2)
   ?
   ? "Total de pagos en legales.:",str(xpagospos,12,2)
   ?
   ? "Total saldo total ........:",str(xdeudaini+xgastospos+xpunitpos-xpagospos,12,2)
   Eject
   EndPrn()
enddo
Restore Screen From Scr
Return


Function tdgiLegCre(h,op)
if h==1 .or. prow()>60
   if h>1
      eject
   endif
   ? "                               Emitido el:",date(),time()
   ? nExpande("CREDITOS EN LEGALES")
   do case
      case op==1 //dep.jud
         ? nNegrita("LISTADO DE DEP.LEGAL ")
      case op==2 //ex.judicial
         ? nNegrita("LISTADO DE EXTRA JUDICIAL")
      case op==3 //judicial
         ? nNegrita("LISTADO DE JUDICIALES")
      case op==4 //incob
         ? nNegrita("LISTADO DE INCOBRABLES")
      case op==5 //cedidos
         ? nNegrita("LISTADO DE CEDIDOS")
      case op==6 //cancelaciones
         ? nNegrita("LISTADO DE CANCELACIONES")
   endCase
   ? nNegrita("PERIODO: "+DTOC(xFec1)+" - "+DTOC(xFec2)+"                  HOJA:"+Str(h,3))
   ? nNegrita("ABOGADO: "+allTrim(abogado->nombre))
   ?
   SetComp(.t.)
   ? "      CREDITO                CLIENTE                    DEUDA INI.  GASTOS I.PUNITOR.      PAGOS      SALDO    JUZGADO"
//    123 1234567890 1234567890123456789012345678901234567890 1234567890 1234567 1234567890 1234567890 1234567890 1234567890
   SetComp(.f.)
   h++
endif
Return

Function Lista_Gastos()
local Scr:= SaveScreen(),xCod:= 0,xFec1:= xFec2:= myDate(),tmpntx
if !n_Login()
   Return
endif
xtodos:= Autorizado("EXTRASUP")
While .t.
   h:= 1
   xCod:= 0
   xnint:= 0
   nRecu(10,10,20,70)
   if xtodos
      @11,11 Say "Codigo: (99 todos)" Get xCod Picture "99" Valid xcod==99 .or. ayuMotGast(xCod)
   else
      @11,11 Say "Codigo:" Get xCod Picture "99" Valid ayuMotGast(xCod)
   endif
   @12,11 Say "Desde:" Get xFec1 Valid !Empty(xFec1)
   @13,11 Say "Hasta:" Get xFec2 Valid xFec2>=xFec1
   @14,11 Say "Nº Int:" Get xnint Picture "99999"
   Read
   if lastkey()==27
      exit
   endif
   StartPrn(,1)
   select gastoscr
   gastoscr->(dbSetOrder(1))
   gastoscr->(dbSeek(dtos(xFec1),.t.))
   tmpntx:= getnomdbfaux("gto",".NTX")
   if xnint==0
      auxi:= "'"+dtos(xFec2)+"'"
      if xCod==99
         auxi2:= "codigo"
      else
         auxi2:= alltrim(str(xCod))
      endif
      index on NROINT+CODOP+STR(NROCRED) to (tmpntx)  while dtos(fecha)<=&auxi for codigo==&auxi2
   else
      auxi:= "'"+dtos(xFec2)+"'"
      if xCod==99
         auxi2:= "codigo"
      else
         auxi2:= alltrim(str(xCod))
      endif
      auxi3:= alltrim(str(xnInt))
      index on NROINT+CODOP+STR(NROCRED) to (tmpntx) ;
         while dtos(fecha)<=&auxi ;
         for codigo==&auxi2 .and. val(substr(nroint,5))==&auxi3
   endif
   cCred:= {}
   cAbo:= {}
   cTip:= {}
   cGto:= {}
   tot:= 0
   While gastoscr->(!Eof())
      xint:= gastoscr->nroint
      xsubtot:= 0
      h:= 1
      While gastoscr->(!Eof() .and. nroint==xint)
         if xcod<>99
            if h==1 .or. prow()>60
               if h>1
                  eject
               endif
               ? "                               Emitido el:",date(),time()
               ? nNegrita("Listado de gastos cargados")
               ? nNegrita("Código:"+Str(xCod,3)+' '+mot_gast->Descrip)
               ? nNegrita("Periodo:"+dtoc(xFec1)+' -  '+dtoc(xFec2)+'      Hoja:'+Str(h,3))
               ? nNegrita("Nº Interno: "+xint)
               SetComp(.t.)
               ? "  Fecha  Crédito          Nombre                                    Monto   Abogado                        Operador"
               SetComp(.f.)
               h++
            endif
	 endif
         mae_cred->(cmpReturn(gastoscr->(codop+str(nrocred)),,3,.f.))
         mae_cli->(cmpReturn(mae_cred->codSolic,,1,.f.))
         caj_cred->(cmpReturn(gastoscr->(codop+str(nrocred)),,1,.f.))
         abogado->(cmpReturn(caj_cred->abogado,,1,.f.))
	 if xcod<>99
            SetComp(.t.)
            ? gastoscr->fecha,;
              gastoscr->codop,;
              gastoscr->nrocred,;
              mae_cli->nombre,;
              gastoscr->monto,;
              vernjuzgado(space(19)+caj_cred->(codop+Str(nrocred))),;
              abogado->nombre,;
              gastoscr->(n_WhoAmI(UserID))
            SetComp(.f.)
	 else
	    xabo:= enqueabo(caj_cred->abogado,gastoscr->fecha,gastoscr->codop,gastoscr->nrocred)
	    if xabo==0
	       xAbo:= 4
	    endif
            xpos:= ascan(cGto,{|x| x[1]==xabo .and. x[2]==gastoscr->codigo})	    
	    if xpos==0
	       aAdd(cGto,{xabo,gastoscr->codigo,gastoscr->monto})
	    else
	       cGto[xpos,3]+= gastoscr->monto
	    endif
            xpos:= ascan(cAbo,{|x| x==xabo })	    
	    if xpos==0
	       aAdd(cAbo,xabo)
	    endif
            xpos:= ascan(cTip,{|x| x[1]==gastoscr->codigo })	    
	    if xpos==0
	       aAdd(cTip,{gastoscr->codigo,0})
	    endif
            xpos:= ascan(cCred,{|x| x[1]==gastoscr->codop .and. x[2]==gastoscr->nrocred .and. x[3]==xAbo })	    
	    if xpos==0
	       aAdd(cCred,{gastoscr->codop,gastoscr->nrocred,xabo})
	    endif
	 endif
         tot+= gastoscr->monto
         xsubtot+= gastoscr->monto
         gastoscr->(dbSkip())
      enddo
      if xCod<>99
         ?
         ? "              Subtotal:",Str(xsubtot,10,2)
         Eject
      endif
   EndDo
   /*
   ?
   ? "Total                  ",Str(tot,10,2)
   Eject
   */
   gastoscr->(nuse())
   fErase(tmpntx)
   if xCod==99
      setorientation(1)
      ? "PERIODO:",xfec1,xfec2,"GASTOS DE CREDITOS"
      SetComp(.t.)
      ? Padc("Abogado/Gastos",34)+"|Cant.Cred."
      for g:= 1 to len(cTip)
         mot_gast->(cmpreturn(cTip[g,1],,1,.f.))
         ?? "|"+left(mot_gast->Descrip,10)
      endfor
      ?? "|     TOTAL"
      xtt:= 0
      for a:= 1 to len(cAbo)
         xtota:= 0
         abogado->(cmpReturn(cAbo[a],,1,.f.))
         ? cAbo[a],abogado->nombre
	 xcc:= 0
	 for j:= 1 to len(cCred)
	    if cCred[j,3]==cAbo[a]
   	       xcc++
	    endif
	 endfor
	 xtt+= xcc
	 ?? "|"+str(xcc,10)
	 for g:= 1 to len(cTip)
            xpos:= ascan(cGto,{|x| x[1]==cAbo[a] .and. x[2]==cTip[g,1]})	    
	    if xpos==0
	       xx:= 0
	    else
	       xx:= cGto[xpos,3]
	    endif
	    ?? "|"+str(xx,10,2)
	    xtota+= xx
	    cTip[g,2]+= xx
	 endfor         
         ?? "|"+str(xtota,10,2)
      endfor
      xtota:= 0
      ? Padl("Total",34)
      ?? "|"+str(xtt,10)
      for g:= 1 to len(cTip)
         ?? "|"+str(cTip[g,2],10,2)
	 xtota+= cTip[g,2]
      endfor      
      ?? "|"+str(xtota,10,2)
      SetComp(.f.)
      setorientation(0)
      eject
   endif
   EndPrn()
EndDo
Restore Screen From Scr
Return

Function TLista_Gastos()
local Scr:= SaveScreen(),xCod:= 0,xFec1:= xFec2:= myDate()
if !n_Login()
   Return
endif
xtodos:= Autorizado("EXTRASUP")
While .t.
   h:= 1
   xCod:= 0
   xnint:= 0
   nRecu(10,10,20,70)
   if xtodos
      @11,11 Say "Codigo: (99 todos)" Get xCod Picture "99" Valid xcod==99 .or. ayuMotGast(xCod)
   else
      @11,11 Say "Codigo:" Get xCod Picture "99" Valid ayuMotGast(xCod)
   endif
   @12,11 Say "Desde:" Get xFec1 Valid !Empty(xFec1)
   @13,11 Say "Hasta:" Get xFec2 Valid xFec2>=xFec1
   @14,11 Say "Nº Int:" Get xnint Picture "99999"
   Read
   if lastkey()==27
      exit
   endif
   StartPrn(,1)
   select gastostr
   gastostr->(dbSetOrder(1))
   gastostr->(dbSeek(dtos(xFec1),.t.))
   tmpntx:= getnomdbfaux("gto",".NTX")
   if xcod==99
      if xnint==0
         index on NROINT+STR(TITULAR) to (tmpntx) while fecha<=xFec2
      else
         index on NROINT+STR(TITULAR) to (tmpntx) while fecha<=xFec2 for val(substr(nroint,5))==xnint
      endif
   else
      if xnint==0
         index on NROINT+STR(TITULAR) to (tmpntx) while fecha<=xFec2 for codigo==xcod
      else
         index on NROINT+STR(TITULAR) to (tmpntx) while fecha<=xFec2 for codigo==xcod .and. val(substr(nroint,5))==xnint
      endif
   endif
   cCred:= {}
   cAbo:= {}
   cTip:= {}
   cGto:= {}
   tot:= 0
   While gastostr->(!Eof())
      xint:= gastostr->nroint
      xsubtot:= 0
      h:= 1
      While gastostr->(!Eof() .and. nroint==xint)
         if xcod<>99
            if h==1 .or. prow()>60
               if h>1
                  eject
               endif
               ? "                               Emitido el:",date(),time()
               ? nNegrita("Listado de gastos cargados (Tarjetas)")
               ? nNegrita("Código:"+Str(xCod,3)+' '+mot_gast->Descrip)
               ? nNegrita("Periodo:"+dtoc(xFec1)+' -  '+dtoc(xFec2)+'      Hoja:'+Str(h,3))
               ? nNegrita("Nº Interno: "+xint)
               SetComp(.t.)
               ? "  Fecha  Tarjetas     Nombre                                    Monto   Abogado                        Operador"
               SetComp(.f.)
               h++
            endif
	 endif    
         mae_cli->(cmpReturn(gastostr->titular,,1,.f.))
         caj_tarj->(cmpReturn(gastostr->(titular),,1,.f.))
         abogado->(cmpReturn(caj_tarj->abogado,,1,.f.))
	 if xcod<>99
            SetComp(.t.)
            ? gastostr->fecha,;
              gastostr->titular,;
              mae_cli->nombre,;
              gastostr->monto,;
              vernjuzgado(caj_tarj->ntarj+space(3)+str(0,10)),;
              abogado->nombre,;
              gastostr->(n_WhoAmI(UserID))
            SetComp(.f.)
	 else
	    xabo:= enqueabo(caj_tarj->abogado,gastostr->fecha,,,gastostr->titular)
	    if xabo==0
	       xAbo:= 4
	    endif
            xpos:= ascan(cGto,{|x| x[1]==xabo .and. x[2]==gastostr->codigo})	    
	    if xpos==0
	       aAdd(cGto,{xabo,gastostr->codigo,gastostr->monto})
	    else
	       cGto[xpos,3]+= gastostr->monto
	    endif
            xpos:= ascan(cAbo,{|x| x==xabo })	    
	    if xpos==0
	       aAdd(cAbo,xabo)
	    endif
            xpos:= ascan(cTip,{|x| x[1]==gastostr->codigo })	    
	    if xpos==0
	       aAdd(cTip,{gastostr->codigo,0})
	    endif
            xpos:= ascan(cCred,{|x| x[1]==gastostr->titular .and. x[2]==xAbo })	    
	    if xpos==0
	       aAdd(cCred,{gastostr->titular,xabo})
	    endif
         endif	    
         tot+= gastostr->monto
         xsubtot+= gastostr->monto
         gastostr->(dbSkip())
      enddo
      if xcod<>99
         ?
         ? "              Subtotal:",Str(xsubtot,10,2)
         Eject
      endif
   EndDo
   /*
   ?
   ? "Total                  ",Str(tot,10,2)
   Eject
   */
   gastostr->(nuse())
   fErase(tmpntx)
   if xCod==99
      setorientation(1)
      ? "PERIODO:",xfec1,xfec2,"GASTOS DE TARJETAS"
      SetComp(.t.)
      ? Padc("Abogado/Gastos",34)+"|Cant.Tarj."
      for g:= 1 to len(cTip)
         mot_gast->(cmpreturn(cTip[g,1],,1,.f.))
         ?? "|"+left(mot_gast->Descrip,10)
      endfor
      ?? "|     TOTAL"
      xtt:= 0
      for a:= 1 to len(cAbo)
         xtota:= 0
         abogado->(cmpReturn(cAbo[a],,1,.f.))
         ? cAbo[a],abogado->nombre
	 xcc:= 0
	 for j:= 1 to len(cCred)
	    if cCred[j,2]==cAbo[a]
   	       xcc++
	    endif
	 endfor
	 xtt+= xcc
	 ?? "|"+str(xcc,10)
	 for g:= 1 to len(cTip)
            xpos:= ascan(cGto,{|x| x[1]==cAbo[a] .and. x[2]==cTip[g,1]})	    
	    if xpos==0
	       xx:= 0
	    else
	       xx:= cGto[xpos,3]
	    endif
	    ?? "|"+str(xx,10,2)
	    xtota+= xx
	    cTip[g,2]+= xx
	 endfor         
         ?? "|"+str(xtota,10,2)
      endfor
      xtota:= 0
      ? Padl("Total",34)
      ?? "|"+str(xtt,10)
      for g:= 1 to len(cTip)
         ?? "|"+str(cTip[g,2],10,2)
	 xtota+= cTip[g,2]
      endfor      
      ?? "|"+str(xtota,10,2)
      SetComp(.f.)
      setorientation(0)
      eject
   endif
   EndPrn()
EndDo
Restore Screen From Scr
Return
