#include "print.ch"

carred(.f.)

//tomar archivo de recibos
//solo los b3
//armar un array con los creditos y punitorios imputados si el recibo es
//si fec2 es menor que fecha de recibo y no esta vacio
//luego el mismo array con las cuentas corrientes y buscar los punitorios
//generados por el mismo recibo

fec1:= ctod('01/09/2001')
fec2:= lstday(fec1)

startprn(,1)

cta_cte->(dbSetOrder(3))
impupago->(dbSetOrder(2))

select rec_fac
dbsetorder(1)
dbSeek(dtos(fec1),.t.)
while !Eof() .and. fecha <= fec2
   if left(recibo,2)=="B3"
      if !empty(codop)
         xrecibo:= recibo
         xcod:= codop
         xcre:= nrocred
         caj_cred->(dbSeek(xcod+str(xcre,10),.f.))
         if !empty(caj_cred->fec2) .and. caj_cred->fec2 <= rec_fac->fecha
            aRec1:= {}
            ximpu:= 0
            xsuma:= 0
            cta_cte->(dbSeek(xrecibo,.f.))
            while cta_cte->(!Eof() .and. recibo==xrecibo)
               if cta_cte->codop==xcod .and. cta_cte->nrocred==xcre .and. cta_cte->codint==3
                  if cta_cte->debe<>0
                     aAdd(aRec1,cta_cte->(recno()))
                  endif
                  xsuma+= cta_cte->debe
               endif
               cta_cte->(dbskip())
            enddo
            aRec2:= {}
            impupago->(dbSeek(dtos(rec_fac->fecha)+xrecibo,.f.))
            while impupago->(!Eof() .and. recibo==xrecibo .and. fecha==rec_fac->fecha)
               if impupago->codop==xcod .and. impupago->nrocred==xcre
                  if impupago->punitorios<>0
                     aAdd(aRec2,impupago->(recno()))
                  endif
                  ximpu+= impupago->punitorios
               endif
               impupago->(dbskip())
            enddo
            if ximpu>0
               aRec1:= aSort(aRec1,,,{|x,y| x > y})
               aRec2:= aSort(aRec2,,,{|x,y| x > y})
               ? "---------->",xrecibo,xcod,xcre,str(xsuma,10,2),str(ximpu,10,2),str(xsuma-ximpu,10,2)
               do case
               case round(ximpu,2)==round(xsuma,2)
                  //se imputo lo que se genero
                  for j:= 1 to len(aRec1)
                     cta_cte->(dbgoto(aRec1[j]))
                     cta_cte->(nrlock())
                     cta_cte->codint:= 5
                  endfor
                  for j:= 1 to len(aRec2)
                     impupago->(dbgoto(aRec2[j]))
                     impupago->(nrlock())
                     impupago->gastosrec:= impupago->gastosrec+impupago->punitorios
                     impupago->punitorios:= 0
                  endfor
                  gastoscr->(ndbAppend())
                  gastoscr->CODOP   := xcod
                  gastoscr->NROCRED := xcre
                  gastoscr->MONTO   := ximpu
                  gastoscr->FECHA   := rec_fac->fecha
                  gastoscr->CODIGO  := 10
                  gastoscr->GXIJ    := .f.
               case round(ximpu,2)>round(xsuma,2)
                  //se imputo mas de lo que el recibo genero
                  //o sea que debo transformar solo lo que el recibo genero
                  //o sea xsuma
                  //se imputo lo que se genero
                  xtope:= xsuma
                  for j:= 1 to len(aRec1)
                     cta_cte->(dbgoto(aRec1[j]))
                     cta_cte->(nrlock())
                     cta_cte->codint:= 5
                  endfor
                  for j:= 1 to len(aRec2)
                     impupago->(dbgoto(aRec2[j]))
                     impupago->(nrlock())
                     if impupago->punitorios >= xtope
                        impupago->punitorios:= impupago->punitorios - xtope
                        impupago->gastosrec:= impupago->gastosrec + xtope
                        xtope := 0
                     else
                        impupago->gastosrec:= impupago->gastosrec + impupago->punitorios
                        xtope -= impupago->punitorios
                        impupago->punitorios:= 0
                     endif
                  endfor
                  gastoscr->(ndbAppend())
                  gastoscr->CODOP   := xcod
                  gastoscr->NROCRED := xcre
                  gastoscr->MONTO   := xsuma
                  gastoscr->FECHA   := rec_fac->fecha
                  gastoscr->CODIGO  := 10
                  gastoscr->GXIJ    := .f.
               case round(ximpu,2)<round(xsuma,2)
                  //se imputo menos de lo que el recibo genero
                  //o sea que debo transformar solo lo que se imputo
                  //o sea ximpu
               endcase
            endif
         endif
      endif
   endif
   dbSkip()
enddo
eject
endprn()
