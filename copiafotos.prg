
procedure main()
sdir:= "/srv/fotos/"
ydir:= "/home/facil/Imágenes/"
yaDir := Directory(ydir,"HSD")
aArch:= {}
auxArch:= {}
For y:= 1 to len(yaDir)
    // /srv/fotos/2013/
    //            2014/ etc 
    if !"."$yadir[y,1]
       mdir:= ydir+yaDir[y,1]+"/"
       __run("chmod 777 "+mdir)
       maDir:= Directory(mdir,"HSD")
       For m:= 1 to len(maDir)
          // srv/fotos/2013/05
          //                06
          if !"."$madir[m,1]
             ddir:= mdir+maDir[m,1]+"/"
             __run("chmod 777 "+ddir)
             daDir:= Directory(ddir,"HSD")
             For d:= 1 to len(daDir)
                // srv/fotos/2013/05/15
                //                05/16
                if !"."$dadir[d,1]
                   fdir:= ddir+daDir[d,1]+"/"
                   __run("chmod 777 "+fdir)
                   faDir:= Directory(fdir,"HSD")
                   for f:= 1 to len(faDir)
                      hdir:= fdir+faDir[f,1]
                      __run("chmod 777 "+hdir)
		      __copyfile(fdir+faDir[f,1],sdir+lower(faDir[f,1]))
                      hdir:= sdir+lower(faDir[f,1])
                      __run("chmod 777 "+hdir)
		      if file(sdir+lower(faDir[f,1]))
		         ferase(fdir+faDir[f,1])
		      endif
                   endfor
		endif
             endfor
	  endif     
       endfor
    endif
endfor
yaDir := Directory(sdir+"*.JPG")
for y:= 1 to len(yaDir)
    f1:= sdir+yaDir[y,1]
    f2:= sdir+strtran(yaDir[y,1],".JPG",".jpg")
    __run("mv "+f1+" "+f2)
endfor

Return

function error(x1,x2)
? x1,x2
inkey(0)
return
