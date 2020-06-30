
carred(.f.)
select imputarj
set order to 0
dbgotop()
While !Eof()
  if     capital==0 ;
   .and. interes==0 ;
   .and. gastos==0 ;
   .and. sellados==0 ;
   .and. punitorios==0 ;
   .and. acuenta==0 ;
   .and. excesos==0 ;
   .and. ajustes==0
   nrlock()
   dbDelete()
   dbunlock()
   dbcommit()
  endif
  dbskip()
enddo
