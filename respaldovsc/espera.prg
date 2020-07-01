procedure espera(t)
@ 1,1 Say "Esperando hasta las "+t+" para el respaldo."
while .t.
   if left(time(),5)==t
      exit
   endif
   @ 2,1 Say "Hora Actual: "+time()
   ol_yield()
enddo
return
