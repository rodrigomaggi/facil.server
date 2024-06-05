Procedure Main()

  set date to FRENCH
  
  xpuni := CalcPuniJud(1000,date(),ctod("01/01/2020"))
  ? str(xpuni),"Puni"


return 

  Function CalcPuniJud(sCap,xhasta,xdesde)
    local t:= 0
    local p:= 0
    local xd
    local xh
    local xdias:= 0
    local rta:= 0
    local pdesde:= 0
    local phasta:= 0
    local aTasas:= {{ctod("01/06/2023"),0.035},;
            {ctod("01/12/2021"),0.025},;
            {ctod(""),0.01}}
  
    pdesde:= aScan(aTasas, {|x| xDesde>=x[1] })
    phasta:= aScan(aTasas, {|x| xHasta>=x[1] })
  
    if pdesde==phasta
      t:= aTasas[pdesde,2]
      xdias:= xHasta-xDesde
      rta:= (sCap)*(t/30)*xDias
    else
      for p:= pdesde to phasta step -1
        if p==pdesde
          xd:= xdesde
        else
          xd:= aTasas[p,1]
        endif
        if p==phasta
          xh:= xhasta
        else
          xh:= aTasas[p-1,1]-1
        endif
        rta+= CalcPuniJud(sCap,xh,xd)
      end for
    endif
  return rta
  
