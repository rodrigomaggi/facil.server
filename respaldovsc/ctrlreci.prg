

procedure main()
set delete on
use rec_fac shared new
index on dtos(fecha)+left(recibo,3)+str(val(substr(recibo,4)),8) to xxx.ntx for left(recibo,2)$"B2B3"
//use
//use rec_fac index xxx.ntx shared new

set date french

buff:= ""

xfec:= date()
xprimb2:= 413295
xprimb3:= 58298
xini:= ctod("26/04/1999")
rc:= chr(10)
while xfec>=xini
    xfec--
    if dbseek(dtos(xfec)+"B2-",.f.,.t.)
	xultb2:= val(substr(recibo,4))
	if xultb2+1<>xprimb2
	    buff+= "error B2 "+dtoc(xfec)+" "+str(xultb2,8)+" "+str(xprimb2,8)+rc
	endif
	dbseek(dtos(xfec)+"B2-",.f.,.f.)
	xprimb2:= val(substr(recibo,4))
    endif
    if dbseek(dtos(xfec)+"B3-",.f.,.t.)
	xultb3:= val(substr(recibo,4))
	if xultb3+1<>xprimb3
	    buff+= "error B3 "+dtoc(xfec)+" "+str(xultb3,8)+" "+str(xprimb3,8)+rc
	endif
	dbseek(dtos(xfec)+"B3-",.f.,.f.)
	xprimb3:= val(substr(recibo,4))
    endif
enddo
memowrit("error.rec",buff)
return