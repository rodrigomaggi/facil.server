procedure main()

	? '****'
	use /datos/sistema/fotos index /datos/sistema/fotos1.ntx,/datos/sistema/fotos2.ntx new shared
	use /datos/sistema/confdat index /datos/sistema/confdat1.ntx,/datos/sistema/confdat2.ntx,/datos/sistema/confdat3.ntx,/datos/sistema/confdat4.ntx new shared

	confdat->(dbsetorder(1))
	select fotos
	dbsetorder(0)
	dbGoBottom()
	while !bof()
		if alltrim(fotos->tipo)=="FOTO SIN INFORME"
			_dni:= fotos->dni
			if confdat->(dbseek(_dni,.f.,.t.)) 
				while confdat->(!bof() .and. dni==_dni)
					if confdat->fecha>=fotos->fecha-30 .and. confdat->fecha<=fotos->fecha
						fotos->(rlock())
						fotos->tipo:= "CONF. DE DOMICILIO" //16/07/2024
						fotos->detalle:= confdat->(alltrim(domicilio)+"|"+alltrim(barrio)+"|"+alltrim(localidad)) //16/07/2024
						fotos->(dbunlock())
						fotos->(dbcommit())
						exit
					else
						? _dni
					endif
					confdat->(dbskip(-1))
				enddo
			endif
		endif
		fotos->(dbskip(-1))
	enddo

	close data

return
