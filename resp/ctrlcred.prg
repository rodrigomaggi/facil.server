
carred(.f.)

select mae_cred
set filter to propio$"S "
dbsetorder(3)
select impupago
set filter to propio$"S "
dbsetorder(1)
dbgotop()
while !eof()
   xsaldoimpu:= 0
   xsaldocta:= 0
   xcred:= codop+str(nrocred)
   while !eof() .and. xcred==codop+str(nrocred)
      xsaldoimpu-= capital+interes+punitorios+gastosrec
      dbskip()
   enddo
   if mae_cred->(dbSeek(xcred,.f.))
      cta_cte->(dbSeek(xcred,.f.))
      while cta_cte->(!eof() .and. xcred==codop+str(nrocred))
         if str(cta_cte->codint,1)$"1358"
             xsaldoimpu+= cta_cte->(debe-haber)
         endif
         xsaldocta+= cta_cte->(debe-haber)
         cta_cte->(dbskip())
      enddo
   endif
   if abs(xsaldocta-xsaldoimpu)>0.001
      ? xcred,xsaldocta,xsaldoimpu,xsaldocta-xsaldoimpu
   endif
enddo
