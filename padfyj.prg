procedure main()
    local i

    SET DATE FRENCH
    SET EPOCH TO 1930
    
    ? "INICIO"

    if !file("/media/cdrom0/fecha_novedad.txt")
	? 'NO HAY CD INSERTADO'
	?
	return
    endif
    buff:= memoread("/media/cdrom0/fecha_novedad.txt")
    ? buff
    ?
    
    feccd:= ctod(left(buff,10))
    
    ? feccd
    ?

    ? "abriendo rcuil"
    ?
    use rcuil new exclusive
    While NetErr()
	use rcuil new exclusive
    EndDo
    dbsetindex("rcuil1")
    
    ? "abriendo ultcd"
    ?
    use ultcd new exclusive
    While NetErr()
	use ultcd new exclusive
    EndDo
    
    if feccd<=ultcd->ultcd
	? 'EL CD ES VIEJO'
	?
	run("eject /media/cdrom0")
	return
    endif
    ultcd->ultcd:= feccd
    ultcd->fecha:= date()
    ultcd->horaini:= time()
    ultcd->horafin:= ""

    auxletra:= "abcdefghijklmnopqrst"
    dbcommitall()
    ? "actualizo el codact"
    ? 
    use codact new exclusive
    While NetErr()
	use codact new exclusive
    EndDo
    zap
    append from ("/media/cdrom0/codact.txt") sdf
    index on codigo to codact1
    use
    run("chmod 777 codact*.*")

    ? "borro archivos padfyj*.txt"
    ?
    
    aDir:= Directory("padfyj_*.txt")
    aEval(aDir,{|aFile| FErase(lower(aFile[1])) })
    
    ? "comienzo a descomprimir"
    ?
    
    run("unzip /media/cdrom0/padfyj.zip")
    
    ?
    ? "descompresion finalizada"
    ?
    
    ? "borro todos los archivos de cuit"
    ?
    
    aDir:= Directory("padfyj_*.txt")
    
    select rcuil
    lr:= lastrec()
    for i:= 1 to len(aDir)
	if i<=lr
    	    dbgoto(i)
	    rcuil->cuil:= ""
	else
	    append blank
	    rcuil->base:= "cuit"+substr(auxletra,i,1)
	endif
    endfor

    aDir2:= Directory("cuit*.dbf")
    aEval(aDir2,{|aFile| if(lower(aFile[1])=="cuit.dbf",nil,FErase(lower(aFile[1]))) })

    sinerror:= .t.
    
    ? auxletra
    ?
    
    for i:= 1 to len(aDir)
    	xbase:= "cuit"+substr(auxletra,i,1)
	? xbase,"...",i
	?
	if !file(xbase+".dbf")
	    copy file cuit.dbf to (xbase+".dbf")
	    use (xbase) new exclusive
	    While NetErr()
		use (xbase) new exclusive
	    EndDo
	    ? "agregando"
	    ?

	    append from ("padfyj_"+str(i-1,1)+".txt") sdf
	    ? "indexando"
	    ?
	    index on cuit to (xbase)
	    dbgobottom()
	    ultcuit:= cuit
	    use
	    run("chmod 777 "+xbase+".*")
	    select rcuil
	    dbgoto(i)
	    rcuil->cuil:= ultcuit
	    ferase("padfyj_"+str(i-1,1)+".txt")
	    ? xbase,'OK'
	    ?
	else
	    ? xbase,"error"
	    ?
	    sinerror:= .f.
	endif
    endfor
    if sinerror
	? 'PROCESO COMPLETADO'
	?
	ultcd->horafin:= time()
	run("eject /media/cdrom0")
    else
	? "PROCESO CON ERROR"
	?
    endif
    dbcommitall()
    return
