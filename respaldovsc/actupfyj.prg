//actualizar las personas fisicas y juridicas
//los archivos estan en mysql
//base facilsa
//tabla cuits
//usuario root
//password rm1403

//paso 1 - buscar si hay archivos para descomprimir (y validar contra una base - para no hacerlo dos veces)
//paso 2 - descomprimir el archivo
//paso 3 - procesar las bajas
//paso 4 - insertar las novedades
//paso 5 - dar por concluido el proceso

procedure main()
    use pfyj index pfyj1 shared new
    aDir:= Directory("/home/matilde/Descargas/*.zip")
    if len(aDir)>0
        aDir:= aSort(aDir,,,{|x,y| x[1]<y[1]})
        for i:= 1 to 2 //len(aDir)
            azip := aDir[i,1]
	    if !dbseek(azip,.f.)
		__run("unzip /home/matilde/Descargas/"+azip)
		? azip
		append blank
		pfyj->padron:= azip
		pfyj->fbajas:= date()
		dbcommitall()
		bajas:= memoread("bajas.txt")
		totrec:= len(bajas)/12
		cant:= 0
		while len(bajas)>=11
		    cuit:= left(bajas,11)
		    bajas:= substr(bajas,13)
		    memowrit('/tmp/bajas.sql',"delete from cuits where cuit='"+cuit+"';")
		    __run('mysql -u root -prm1403 facilsa < /tmp/bajas.sql > result.txt')
		    cant++
		    ? str(cant,10),str(totrec,10),cuit
		    hb_idlestate()
		enddo
		? str(totrec)
		ferase("bajas.txt")
		pfyj->hbajas:= time()
		pfyj->fnove:= date()
		dbcommitall()
		? "actualizando novedades"
		copy file novedades.txt to /tmp/novedades.txt
		__run('mysql -u root -prm1403 facilsa < /tmp/novedades.sql > resnovedades.txt')
		ferase("novedades.txt")
		ferase("/tmp/novedades.txt")
		pfyj->hnove:= time()
		dbunlockall()
		dbcommitall()
	    endif
        endfor
    endif
return