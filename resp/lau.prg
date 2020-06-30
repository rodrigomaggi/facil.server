
use linea

h:= fopen("\mov.txt",2)

lon:= fseek(h,0,2)
fseek(h,0,0)

l:= 123
reng:= space(l)
while .t.
   fread(h,@reng,l)
   appen blank
   replace linea with reng
   xp:= fseek(h,0,1)
   if xp>=lon
      exit
   endif
enddo
fclose(h)

