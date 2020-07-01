
procedure main()
//programa para hacer cierre z web service
local pv
local aTC:= {6}

_sourcedbf:= '/datos'
if !empty(getenv('SDBF'))
    _sourcedbf:= alltrim(getenv('SDBF'))
endif

Carred(.f.)

select anamar6
//set filter to punto==2 .and. compr>=4450 .and. compr<=4510

set filter to punto==2 .and. compr>=4511 .and. compr<=4574
dbsetorder(0)
dbgotop()
while !eof()
    //facturar
    //nota de credito
    _pvta:= '0002'
    _tipocomp:= '08'
    _tipodoc:= strzero(anamar6->doctipo,2)
    _dni:= alltrim(str(anamar6->docnro))
    _tneto:= anamar6->impneto
    _tiva:=  anamar6->impiva
    _texento:= anamar6->impopex
    _interno:= "B2-"+alltrim(str(anamar6->compr))

    __run('php -f /srv/sistema/fe/anamar/fe.php '+_pvta+' '+_tipocomp+' '+_tipodoc+' '+_dni+' '+alltrim(str(_tneto,13,2))+' '+alltrim(str(_tiva,13,2))+' '+alltrim(str(_texento,13,2))+' '+_interno)

    error(_interno)
    dbskip()
enddo
return
