procedure main()
//esta rutina devuelve el string del codigo de barras
//parametros
//cuit contribuyente
//tipo comprobante
//punto de venta
//cae
//vto cae
? codbar('20203694343','15','0003','66113063634066','20160327')
return

function codbar(_cuit,_tc,_pv,_cae,_vto)
local _codvar:= _cuit+_tc+_pv+_cae+_vto
local x
local espar:= .f.
local sumapar:= 0
local sumaimpar:= 0
local suma:= 0
if len(_codvar)<>39
    return "error"
endif
for x:= 1 to len(_codvar)
    if espar
	sumapar+= val(substr(_codvar,x,1))
    else
	sumaimpar+= val(substr(_codvar,x,1))
    endif
    espar:= !espar
endfor
sumaimpar:= sumaimpar * 3
suma:= val(right(alltrim(str(sumaimpar+sumapar)),1))
if suma==0
    _codvar:= _codvar+"0"
else
    _codvar:= _codvar+str(10-suma,1)
endif
return _codvar