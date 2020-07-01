procedure main()
use stock2 new
use stock new
select stock
while !eof()
   for i:= 1 to stock->cantidad
      select stock2
      append blank
      stock2->id := stock->id
      stock2->marcaid:= stock->marcaid
      if alltrim(stock->talle)=="000"
         stock2->codigo:= stock->(alltrim(str(codigo)))
      else
         stock2->codigo:= stock->(alltrim(str(codigo))+"T"+alltrim(talle))
      endif
    endfor
    select stock
    dbskip()
enddo
return