procedure main()
Local aDir

use qpr.dbf shared new
_auxsec:= seconds() //para que la primera vez actualize
_auxfec:= date()
while .t.

    _senactu:= .f.
    if date()>_auxfec .or. seconds()>_auxsec 
        qpr->(nrlock())
        qpr->fecha:= date()
        qpr->hora:= time()
        qpr->status:= "0"
        qpr->(dbunlock())
        qpr->(dbcommit())
        _auxsec:= seconds()+(60*10)
        _auxfec:= date()
        _senactu:= .t.
    endif
   
    aDir:= Directory("*.zip")
    if len(aDir)>0
        aDir:= aSort(aDir,,,{|x,y| val(left(x[1],8))<val(left(y[1],8))})
        for i:= 1 to len(aDir)
            azip := aDir[i,1]
            if internet(azip,"")
                __run("./qpr.local.sh "+azip+" > "+azip+".res")
                buff:= memoread(azip+".res")
                if "transferido"$buff
                    ferase(azip)
                    ferase(azip+".res")
                endif
            endif
        end for
    endif

    conpausa1:= len(aDir)==0

    if _senactu    
        qpr->(nrlock())
        qpr->fecha1:= date()
        qpr->hora1:= time()
        qpr->status:= "1"
        qpr->(dbunlock())
        qpr->(dbcommit())
    endif

    aDir:= Directory("*.txt")
    if len(aDir)>0
        aDir:= aSort(aDir,,,{|x,y| val(left(x[1],8))<val(left(y[1],8))})
        sarch:= ""
        fa:= 0
        for i:= 1 to len(aDir)
            buff:= memoread(aDir[i,1])
            if right(buff,3)=="EOF"
                sarch+= aDir[i,1]+" "
                fa:= i
            endif      
        endfor
        if fa>0
            azip := strtran(aDir[fa,1],".txt",".zip")
    	    __run("zip "+azip+" -m "+sarch)
        endif
    endif

    conpausa2:= len(aDir)==0

    if _senactu    
        qpr->(nrlock())
        qpr->fecha2:= date()
        qpr->hora2:= time()
        qpr->status:= "2"
        qpr->(dbunlock())
        qpr->(dbcommit())
    endif

    if conpausa1 .and. conpausa2
        //hacer pausas de 15 segundos
    	__fec:= date()
        _sec:= second()+15

        while second()<_sec
	        if __fec<>date()
		        exit
	        endif
   	        hb_idlestate()
	    enddo
    endif

enddo
return

function internet(p1,p2)
local buff
IF hb_DirExists( "/srv/sistema/tesoreria/sistema/qpr/" )
    return .t. //en servidor local
else
    return .f.
endif
__run("php -f /var/www/test.php > /tmp/conexion.log")
buff:= memoread("/tmp/conexion.log")
ferase("/tmp/conexion.log")
if "conectado"$buff
   return .t.
else
   //agregar al log.
   h:= fopen("/srv/fallas.log",2)
   if h<=0
      h:= fcreate("/srv/fallas.log",0)
   endif
   
   fseek(h,0,2) //voy al final del archivo
   
   fwrite(h,dtoc(date())+" "+time()+" "+p1+" "+p2+chr(13)+chr(10))
   
   fclose(h)   
   //hacer una pausa de 2 minutos antes de reintentar
   xsec:= second()+120
   while second()<=xsec
       hb_idlestate()
   enddo

   return .f.
endif

return

Function nRLock()

Local Rta:= .T.
While !RLock()
EndDo
Return Rta
