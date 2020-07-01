
procedure main()
//programa para hacer cierre z web service
local pv
local aTC:= {8}

_sourcedbf:= '/datos'
if !empty(getenv('SDBF'))
    _sourcedbf:= alltrim(getenv('SDBF'))
endif

Carred(.f.)

//use /srv/sistema/fe/anamar/fact_ws index /srv/sistema/fe/anamar/fact_ws1.ntx,/srv/sistema/fe/anamar/fact_ws2.ntx shared new

for pv:= 2 to 2
    for t:= 1 to len(aTC)
	tc:= aTC[t]
	//if fact_ws->(dbseek(str(tc,2)+str(pv,4),.f.,.t.))
	//    xuc:= fact_ws->compr+1
	//else
	    xuc:= 115
	//endif
	_arch:= "/srv/sistema/fe/anamar/"+alltrim(str(pv))+"."+alltrim(str(tc))+".fac_uc"
	ferase(_arch)
	hb_run("php -f /srv/sistema/fe/anamar/fecons.php "+alltrim(str(pv))+" "+alltrim(str(tc))+" "+alltrim(str(xuc)))
	while !file(_arch)
	enddo
	ninkey(1)
	xuc2:= val(memoread(_arch))
	ferase(_arch)
	for f:= xuc to xuc2
	    _interno:= alltrim(str(pv))+"."+alltrim(str(tc))+"."+alltrim(str(f))+".fac"
	    //leer respuesta
	    _arch:= "/srv/sistema/fe/anamar/"+_interno
	    if file(_arch)
		if !fact_ws->(dbseek(str(tc,2)+str(pv,4)+str(f,8),.f.))
		    _ferta:= memoread(_arch)
		    fact_ws->(ndbappend())
		    fact_ws->tipo:= tc
		    fact_ws->punto:= pv
		    fact_ws->compr:= f
		    fact_ws->resultado:= leerfe(_ferta,"Resultado")
    		    fact_ws->doctipo:= val(leerfe(_ferta,"DocTipo"))
	            fact_ws->docnro:= val(leerfe(_ferta,"DocNro"))
    		    fact_ws->cbtedesde:= val(leerfe(_ferta,"CbteDesde"))
	            fact_ws->cbtehasta:= val(leerfe(_ferta,"CbteHasta"))
    		    fact_ws->cbtefch:= leerfe(_ferta,"CbteFch")
	            fact_ws->imptotal:= val(leerfe(_ferta,"ImpTotal"))
    		    fact_ws->imptotconc:= val(leerfe(_ferta,"ImpTotConc"))
    		    fact_ws->impneto:= val(leerfe(_ferta,"ImpNeto"))
    		    fact_ws->impopex:= val(leerfe(_ferta,"ImpOpEx"))
    		    fact_ws->imptrib:= val(leerfe(_ferta,"ImpTrib"))
    		    fact_ws->impiva:= val(leerfe(_ferta,"ImpIVA"))
		    fact_ws->codautoriz:= leerfe(_ferta,"CodAutorizacion")
		    fact_ws->emisiontip:= leerfe(_ferta,"EmisionTipo")
		    fact_ws->fchvto:= leerfe(_ferta,"FchVto")
		    fact_ws->fchproceso:= leerfe(_ferta,"FchProceso")
		    fact_ws->(dbunlock())
		    fact_ws->(dbcommit())
		endif
	    endif
	endfor
    endfor
endfor
return
