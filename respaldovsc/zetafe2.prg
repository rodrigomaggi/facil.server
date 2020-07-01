
procedure main()
//programa para hacer cierre z web service
local pv
local aTC:= {1,3,6,8}

_sourcedbf:= '/datos'
if !empty(getenv('SDBF'))
    _sourcedbf:= alltrim(getenv('SDBF'))
endif

Carred(.f.)


Error("1111")

for pv:= 3 to 3
	for t:= 1 to len(aTC)
		tc:= aTC[t]
		if faact_ws->(dbseek(str(tc,2)+str(pv,4),.f.,.t.))
			xuc:= faact_ws->compr+1
			Error(str(xuc))
		else
			xuc:= 1
		endif
		_arch:= "/srv/sistema/fe2/"+alltrim(str(pv))+"."+alltrim(str(tc))+".fac_uc"
		ferase(_arch)
		hb_run("php -f /srv/sistema/fe2/fecons.php "+alltrim(str(pv))+" "+alltrim(str(tc))+" "+alltrim(str(xuc)))
		while !file(_arch)
		enddo
		ninkey(1)
		xuc2:= val(memoread(_arch))
		ferase(_arch)
		for f:= xuc to xuc2
			_interno:= alltrim(str(pv))+"."+alltrim(str(tc))+"."+alltrim(str(f))+".fac"
			//leer respuesta
			_arch:= "/srv/sistema/fe2/"+_interno
			if file(_arch)
				if !faact_ws->(dbseek(str(tc,2)+str(pv,4)+str(f,8),.f.))
					_ferta:= memoread(_arch)
					faact_ws->(ndbappend())
					faact_ws->tipo:= tc
					faact_ws->punto:= pv
					faact_ws->compr:= f
					faact_ws->resultado:= leerfe(_ferta,"Resultado")
					faact_ws->doctipo:= val(leerfe(_ferta,"DocTipo"))
					faact_ws->docnro:= val(leerfe(_ferta,"DocNro"))
					faact_ws->cbtedesde:= val(leerfe(_ferta,"CbteDesde"))
					faact_ws->cbtehasta:= val(leerfe(_ferta,"CbteHasta"))
					faact_ws->cbtefch:= leerfe(_ferta,"CbteFch")
					faact_ws->imptotal:= val(leerfe(_ferta,"ImpTotal"))
					faact_ws->imptotconc:= val(leerfe(_ferta,"ImpTotConc"))
					faact_ws->impneto:= val(leerfe(_ferta,"ImpNeto"))
					faact_ws->impopex:= val(leerfe(_ferta,"ImpOpEx"))
					faact_ws->imptrib:= val(leerfe(_ferta,"ImpTrib"))
					faact_ws->impiva:= val(leerfe(_ferta,"ImpIVA"))
					faact_ws->codautoriz:= leerfe(_ferta,"CodAutorizacion")
					faact_ws->emisiontip:= leerfe(_ferta,"EmisionTipo")
					faact_ws->fchvto:= leerfe(_ferta,"FchVto")
					faact_ws->fchproceso:= leerfe(_ferta,"FchProceso")
					faact_ws->(dbunlock())
					faact_ws->(dbcommit())
				endif
			endif
		endfor
	endfor
endfor
return
