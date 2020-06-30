procedure main(_cuit,_tipocomp,_pvta,_cae,_caefchvto)
if _cuit==nil
    ? 'gencodbar cuit tipo pto cae caevto'
else
    _codbar:= codbar(_cuit,_tipocomp,_pvta,_cae,_caefchvto)
    ? _codbar
endif
return
