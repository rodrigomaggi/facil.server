carred(.f.)

close data
nuse("bases",{"Bases1"},.t.,.t.)
bases->(dbGotop())
while !bases->(Eof())
   if empty(bases->camino)
      ppp:= bases->alias
      nuse(ppp,{},.t.,.t.)
      dbcommitall()
      nuse()
   endif
   bases->(dbskip())
enddo
