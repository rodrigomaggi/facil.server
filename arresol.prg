
carred(.f.)
/*
select sol_Tarj
dbSetOrder(0)
dbGoTop()
while !Eof()
   if venc <> lstday(venc)
      nrlock()
      sol_tarj->venc:= lstday(venc)
   endif
   dbSkip()
enddo
dbSetOrder(1)
*/
select tarjetas
set order to 2
dbgotop()
while !Eof()
   if tarjetas->venc <> lstday(tarjetas->venc)
      tarjetas->(nrlock())
      tarjetas->venc:= lstday(tarjetas->venc)
   endif
   if titular==dni .and. nrosol<>0
      /*
         1
         2
         3
         7 */
      //solic tarjeta
      pfec:= buscarpf(tarjetas->nrosol,tarjetas->ntarj,tarjetas->venc,1)
      if empty(pfec)
         pfec:= tarjetas->fecalta
      else
         pfec:= pfec-1
      endif
      if !ctrlsol(tarjetas->titular,tarjetas->dni,tarjetas->nrosol,tarjetas->ntarj,tarjetas->venc,1)
         sol_tarj->(ndbAppend())
         sol_tarj->nsolic:= tarjetas->nrosol
         sol_tarj->titular:= tarjetas->titular
         sol_tarj->fecha:= pfec
         sol_tarj->codint:= 1
         sol_tarj->ntarj:= tarjetas->ntarj
         sol_tarj->venc:= tarjetas->venc
         sol_Tarj->nproceso:= -4
      endif
      if !ctrlsol(tarjetas->titular,tarjetas->dni,tarjetas->nrosol,tarjetas->ntarj,tarjetas->venc,2)
         sol_tarj->(ndbAppend())
         sol_tarj->nsolic:= tarjetas->nrosol
         sol_tarj->titular:= tarjetas->titular
         sol_tarj->fecha:= pfec
         sol_tarj->codint:= 2
         sol_tarj->ntarj:= tarjetas->ntarj
         sol_tarj->venc:= tarjetas->venc
         sol_Tarj->nproceso:= -4
      endif
      if !ctrlsol(tarjetas->titular,tarjetas->dni,tarjetas->nrosol,tarjetas->ntarj,tarjetas->venc,3)
         sol_tarj->(ndbAppend())
         sol_tarj->nsolic:= tarjetas->nrosol
         sol_tarj->titular:= tarjetas->titular
         sol_tarj->fecha:= pfec
         sol_tarj->codint:= 3
         sol_tarj->ntarj:= tarjetas->ntarj
         sol_tarj->venc:= tarjetas->venc
         sol_Tarj->nproceso:= -4
      endif
      if !ctrlsol(tarjetas->titular,tarjetas->dni,tarjetas->nrosol,tarjetas->ntarj,tarjetas->venc,7)
         sol_tarj->(ndbAppend())
         sol_tarj->nsolic:= tarjetas->nrosol
         sol_tarj->titular:= tarjetas->titular
         sol_tarj->fecha:= tarjetas->fecalta
         sol_tarj->codint:= 7
         sol_tarj->ntarj:= tarjetas->ntarj
         sol_tarj->venc:= tarjetas->venc
         sol_Tarj->nproceso:= -4
      endif
   else
      rn:= recno()
      set order to 1
      xsol:= 0
      if dbSeek(tarjetas->titular,.f.)
         xsol:= nrosol
      endif
      set order to 2
      dbgoto(rn)
      /*
         10
         2
         3
         7 */
         //solic tarjeta
      pfec:= buscarpf(xsol,tarjetas->ntarj,tarjetas->venc,1)
      if empty(pfec)
         pfec:= tarjetas->fecalta
      else
         pfec:= pfec-1
      endif
      if !ctrlsol(tarjetas->titular,tarjetas->dni,xsol,tarjetas->ntarj,tarjetas->venc,10)
         sol_tarj->(ndbAppend())
         sol_tarj->nsolic:= xsol
         sol_tarj->titular:= tarjetas->titular
         sol_tarj->adicional:= tarjetas->dni
         sol_tarj->fecha:= pfec
         sol_tarj->codint:= 10
         sol_tarj->ntarj:= tarjetas->ntarj
         sol_tarj->venc:= tarjetas->venc
         sol_Tarj->nproceso:= -4
      endif
      if !ctrlsol(tarjetas->titular,tarjetas->dni,xsol,tarjetas->ntarj,tarjetas->venc,2)
         sol_tarj->(ndbAppend())
         sol_tarj->nsolic:= xsol
         sol_tarj->titular:= tarjetas->titular
         sol_tarj->adicional:= tarjetas->dni
         sol_tarj->fecha:= pfec
         sol_tarj->codint:= 2
         sol_tarj->ntarj:= tarjetas->ntarj
         sol_tarj->venc:= tarjetas->venc
         sol_Tarj->nproceso:= -4
      endif
      if !ctrlsol(tarjetas->titular,tarjetas->dni,xsol,tarjetas->ntarj,tarjetas->venc,3)
         sol_tarj->(ndbAppend())
         sol_tarj->nsolic:= xsol
         sol_tarj->titular:= tarjetas->titular
         sol_tarj->adicional:= tarjetas->dni
         sol_tarj->fecha:= pfec
         sol_tarj->codint:= 3
         sol_tarj->ntarj:= tarjetas->ntarj
         sol_tarj->venc:= tarjetas->venc
         sol_Tarj->nproceso:= -4
      endif
      if !ctrlsol(tarjetas->titular,tarjetas->dni,xsol,tarjetas->ntarj,tarjetas->venc,7)
         sol_tarj->(ndbAppend())
         sol_tarj->nsolic:= xsol
         sol_tarj->titular:= tarjetas->titular
         sol_tarj->adicional:= tarjetas->dni
         sol_tarj->fecha:= tarjetas->fecalta
         sol_tarj->codint:= 7
         sol_tarj->ntarj:= tarjetas->ntarj
         sol_tarj->venc:= tarjetas->venc
         sol_Tarj->nproceso:= -4
      endif
   endif
   dbskip()
enddo
dbcommitall()
close data
Return

Function ctrlsol(xtitular,xdni,xnrosol,xntarj,xvenc,xcodint)
local rta
//SOL_TAR1.NTX  >>>>  STR(NSOLIC)+NTARJ+DTOS(VENC)+STR(CODINT)+DTOS(FECHA)
rta:=  sol_tarj->(dbSeek(STR(xnrosol,10)+xNTARJ+DTOS(xVENC)+STR(xCODINT,2),.f.))
return rta

Function buscarpf(xnrosol,xntarj,xvenc)
local rta:= ctod('')
if sol_tarj->(dbSeek(STR(xnrosol,10)+xNTARJ+DTOS(xVENC),.f.))
   rta:= sol_tarj->fecha
   While sol_tarj->(!Eof() .and. nsolic==xnrosol .and. ntarj==xntarj .and. venc==xvenc)
      if sol_tarj->fecha < rta
         rta:= sol_tarj->fecha
      endif
      sol_tarj->(dbSkip())
   enddo
endif
return rta
