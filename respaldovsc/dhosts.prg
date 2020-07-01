procedure main()
ipgame:= "/datos/sistema/ipgame"
if file(ipgame)
    buff:= memoread(ipgame)
    buff:= alltrim(buff)
    buff:= left(buff,len(buff)-1)
    //? buff
    if len(buff)>5 .and. len(buff)<=16
	auxbuff:= memoread("/etc/hosts")
	if buff$auxbuff
	    //? "la ip ya esta registrada en hosts"
	    if file("/srv/sistema/ipgame.bad")
		if file("/srv/sistema/logipgame.txt")
		    fh:= fopen("/srv/sistema/logipgame.txt",66)
		else
		    fh:= fcreate("/srv/sistema/logipgame.txt")
		endif
		FSeek(fh,0,2) //voy al final
    		fWrite(fh,dtoc(date())+" "+time()+" "+buff+chr(13)+chr(10))
		fclose(fh)
		ferase("/srv/sistema/ipgame.bad")
	    endif
	else
	    //? "la ip cambio"	
	    //buscar #notocar
	    auxpos1:= at("#notocar",auxbuff)
	    auxpos2:= at("#finnotocar",auxbuff)
	    auxpos1+= 8
	    auxbuff:= left(auxbuff,auxpos1)+buff+chr(9)+"ipgame"+chr(10)+substr(auxbuff,auxpos2)
	    //? auxbuff
	    //funciona solo como root
	    memowrit("/etc/hosts",auxbuff)
	    //
	    //escribir en el log que la ip cambio
	    if file("/srv/sistema/logipgame.txt")
		fh:= fopen("/srv/sistema/logipgame.txt",66)
	    else
		fh:= fcreate("/srv/sistema/logipgame.txt")
	    endif
	    FSeek(fh,0,2) //voy al final
            fWrite(fh,dtoc(date())+" "+time()+" "+buff+chr(13)+chr(10))
	    fclose(fh)
	endif
    else
	bad:= memoread("/srv/sistema/ipgame.bad")
	if bad<>buff
	    if file("/srv/sistema/logipgame.txt")
		fh:= fopen("/srv/sistema/logipgame.txt",66)
	    else
		fh:= fcreate("/srv/sistema/logipgame.txt")
	    endif
	    FSeek(fh,0,2) //voy al final
    	    fWrite(fh,dtoc(date())+" "+time()+" "+buff+chr(13)+chr(10))
	    fclose(fh)
	    memowrit("/srv/sistema/ipgame.bad",buff)
	endif
	//? "no es una ip valida"
    endif
endif
//?
return
