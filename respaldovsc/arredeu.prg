
carred(.f.)

select cta_tarj
set order to 1
select caj_tarj
dbgotop()
while !eof()
   xdeu:= 0
   cta_tarj->(dbSeek(str(caj_tarj->titular),.f.))
   while cta_tarj->(!Eof() .and. titular==caj_tarj->titular .and. fecmov<=caj_tarj->fecha)
      if cta_tarj->codint<>11
         xdeu+= cta_tarj->(debe-haber)
      endif
      cta_tarj->(dbskip())
   enddo
   if round(caj_tarj->deuda,2) <> round(xdeu,2)
      caj_tarj->(nrlock())
      caj_tarj->deuda:= xdeu
   endif
   dbskip()
enddo
