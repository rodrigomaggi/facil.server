set console off
set printer on
set printer to ppp.txt
use pp1 index pp new
go top
while !Eof()
   xtarj:= tarjeta
   an:= {}
   afec:= {}
   xvto:= strzero(month(vto),2)+"/"+str(year(vto),4)
   xcant:= 0
   while !Eof() .and. xtarj == tarjeta .and. xvto == strzero(month(vto),2)+"/"+str(year(vto),4)
      aAdd(aFec,{fecha,nombre})
      xcant++
      dbskip()
   enddo
   if xcant>1
      //tarjeta repetida
      ? xtarj,xvto,str(xcant,2)
      for i:= 1 to len(aFec)
         if i==1
            ?? "",aFec[i,1],aFec[i,2]
         else
            ? space(17),space(7),space(2),aFec[i,1],aFec[i,2]
         endif
      endfor
      //
   endif
enddo
set printer off
set console on
set printer to

