
carred(.f.)

cam_abo->(dbSetOrder(1))
select caj_tarj
dbgotop()
while !Eof()
   rta:= 0
   if cam_abo->(dbSeek(str(caj_tarj->titular,8),.f.))
      while cam_abo->(!Eof() .and. titular==caj_tarj->titular)
         rta:= cam_abo->abognue
         cam_abo->(dbSkip())
      enddo
   endif
   if rta==0
      if abogado<>4
         ? "error",titular
      endif
   else
      if abogado<>rta
         ? "error2",titular,abogado,rta
      endif
   endif
   dbskip()
enddo

