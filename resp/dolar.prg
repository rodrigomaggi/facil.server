
procedure main()
dolarc:= 0
dolarv:= 0
euroc:= 0
eurov:= 0

_sourcedbf:= '/datos'
if !empty(getenv('SDBF'))
    _sourcedbf:= alltrim(getenv('SDBF'))
endif

Carred(.f.)

fhl:= FOpen("monedas",66)
if fhl<>0
   fl:= FSeek(fhl,0,2)
   FSeek(fhl,0,0)
   ft:= Space(fl)
   fAux:= ""
   if FRead(fhl,@ft,fl)==fl
      fteuro:= ft
      //dolar
      xpos:= at("lar USA</td>",ft)
      if xpos>0
         ft:= substr(ft,xpos)
         xpos:= at("center",ft)
	 if xpos>0
	    dolarc:= val(substr(ft,xpos+8,6))
	    ft:= substr(ft,xpos+14)
            xpos:= at("center",ft)
  	    if xpos>0
	       dolarv:= val(substr(ft,xpos+8,6))
	    endif
	 endif	 
      endif
      //euro
      ft:= fteuro
      xpos:= at("Euro</td>",ft)
      if xpos>0
         ft:= substr(ft,xpos)
         xpos:= at("center",ft)
	 if xpos>0
	    euroc:= val(substr(ft,xpos+8,6))
	    ft:= substr(ft,xpos+14)
            xpos:= at("center",ft)
  	    if xpos>0
	       eurov:= val(substr(ft,xpos+8,6))
	    endif
	 endif	 
      endif

   endif
endif
if dolarc>0 .and. dolarv>0 .and. euroc>0 .and. eurov>0
   //guardar en archivo historico
   //en cotizacion del dolar
   coti->(dbgotop())
   coti->(nrlock())
   coti->cd:= dolarc
   coti->vd:= dolarv*1.045
   coti->ce:= euroc
   coti->ve:= eurov*1.045
   coti->(dbunlock())
   coti->(dbcommit())
endif
return 