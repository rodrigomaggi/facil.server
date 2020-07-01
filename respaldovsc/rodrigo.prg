*********************
Function ActRecurso(x,lpt,tprn)
Local rta
rta:= val(recursos->(cmpReturn(x,{|| nRLock(),lpt:= pLaser,tprn:= 1,Field->NUMERO:= Field->NUMERO+1,ndbunlock(),dbCommit(),Field->NUMERO},1,.f.)))
Return Rta
