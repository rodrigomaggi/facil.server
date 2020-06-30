//borrar los archivos con mas de 15 dias....
Procedure main(xdias)
set date to british
if xdias==nil
   xdias:= 15
else
   xdias:= val(xdias)
endif
fectope:= date()-xdias
idir:= "/datos/respaldo/*.*"
aSubDir:= Directory(idir,"HSD")
for i:= 1 to len(aSubDir)
    if aSubDir[i,3] < fectope
       /*
       ? 
       for j:= 1 to len(aSubDir[i])
           ?? "",aSubDir[i,j]
       endfor
       */
       ferase('/datos/respaldo/'+aSubDir[i,1])
    endif   
endfor
Return
