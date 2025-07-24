procedure main()

if file("/datos/fotos/fotos.txt")

	use /datos/sistema/fotos index /datos/sistema/fotos1.ntx,/datos/sistema/fotos2.ntx new shared
	use /datos/sistema/confdat index /datos/sistema/confdat1.ntx,/datos/sistema/confdat2.ntx,/datos/sistema/confdat3.ntx,/datos/sistema/confdat4.ntx new shared

	buff:= memoread("/datos/fotos/fotos.txt")

	buff:= strtran(buff,"Fwd:","")

	while !empty(buff)
		xpos:= at(chr(10),buff)
		if xpos>0
			?? left(buff,xpos-1)
			aux:= left(buff,xpos-1)
		else
			?? buff
			aux:= buff
			exit
		endif
		?
		buff:= substr(buff,xpos+1)
		xpos:= at("^",aux)
		if xpos>0
			do case
			case upper(left(alltrim(aux),3))=="DNI"
				_dni:= val(alltrim(strtran(left(upper(aux),xpos-1),"DNI","")))
				_foto:= substr(aux,xpos+1)

				//busco si _dni tiene una confirmacion de domicilio de hace unos dias
				fotos->(dbappend())
				fotos->foto:= _foto
				fotos->fecha:= date()
				fotos->dni:= _dni
				fotos->detalle:= ""
				fotos->userid:= "CELULAR"
				confdat->(dbsetorder(1))
				if !confdat->(dbseek(_dni,.f.,.t.)) 
					fotos->tipo:= "FOTO SIN INFORME"
				else
					if confdat->fecha>=date()-30
						fotos->tipo:= "CONF. DE DOMICILIO" //16/07/2024
						fotos->detalle:= confdat->(alltrim(domicilio)+"|"+alltrim(barrio)+"|"+alltrim(localidad)) //16/07/2024
					else
						fotos->tipo:= "FOTO SIN INFORME"
					endif
				endif
				fotos->(dbunlock())
				fotos->(dbcommit())

			case upper(left(alltrim(aux),4))=="PROP"
				_prop:= upper(alltrim(strtran(left(upper(aux),xpos-1),"PROP","")))
				_foto:= substr(aux,xpos+1)
				fotos->(dbappend())
				fotos->foto:= _foto
				fotos->fecha:= date()
				fotos->tipo:= "ALQ"
				fotos->dni:= 0 //_dni
				fotos->detalle:= _prop
				fotos->userid:= "CELULAR"
				fotos->(dbunlock())
				fotos->(dbcommit())
			endcase
		endif
	enddo

	close data

	ferase("/datos/fotos/fotos.txt")

endif
return
