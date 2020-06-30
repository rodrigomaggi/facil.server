#include "print.ch"
// listado de cupones procesados para liquidar en un periodo
local scr:= saveScreen()
local  narea,tmp,h:= 1,dmodo,aj,ok
Private Gstation:=Right(Netname(),8)
tirap:= {}
_lstVal:= 0
_strVal:= ""
_curVal:= 0
_lstOper:= " "
_Deci:= 2
Telef     :='Tel. 240358'
Direcc    :='Olmos 20 2§ Sub - Cba.'
empresa   :='FAMA S.R.L.'
mcuit     :='30-63332661-0'
mingbru   :='250169787'
StrFec :=Str(Day(Date()),2)+' de '+AllTrim(tMes(Month(date())))+' de '+Str(year(date()),4)+'.'

carred(.f.)

private dmes:=month(date()),dano:=year(date()),mesmod,anomod,conhoj,mes,totfecimp,totfeccup

while .t.
   dmodo:= " "
   nRecu(10,10,20,70)
   @ 11,11 Say "Mes:" Get dmes Picture '99' Valid dmes>=1 .and. dmes<=12
   @ 12,11 Say "A¤o:" Get dano Picture '9999'
   @ 13,11 Say "Accion [J]udicial [F]ama [A]mbos:" Get dmodo Picture '!' valid dmodo$"JFA"
   Read
   if lastkey()!=27
      cup_item->(ordSetFocus(1))
      if !cup_item->(cmpReturn(str(dano,4)+str(dmes,2),,1,.f.))
         error("no hay datos para listar")
         loop
      endif
      tmp:= getnomdbfAux("cup")
      aStru:={}
      aAdd(aStru,{'impcuota','N',10,2})
      aAdd(aStru,{'cuotas  ','N',2,0})
      aAdd(aStru,{'cupones ','N',10,0})
      aAdd(aStru,{'mes     ','N',2,0})
      aAdd(aStru,{'ano     ','N',4,0})
      dbCreate(tmp,aStru)
      nUse(tmp,{},.f.,.t.)
      narea:= select()
      index on str(ano,4)+str(mes,2)+str(cuotas,2) to (left(tmp,8))
      totcup:= totcta:= tcup:= 0
      xtotcup:= xtotcta:= xtcup:= 0
      conhoj=0
      mesaux=0
      totfecimp=0
      totfeccup=0
      startprn(,1)
      while cup_item->(!eof() .and. mes==dmes .and. ano==dano)
         if cupones->(cmpReturn(cup_item->nrocupon,,2,.f.))
             //fijarse si tarjeta en aj
             ok:= .f.
            if dmodo$"JF"
               tarjetas->(cmpReturn(cupones->titular,,1,.f.))
               aj:= en_AJT(tarjetas->titular,,tarjetas->ntarj)
               if dmodo=="J" .and. aj
                  ok:= .t.
               endif
               if dmodo=="F" .and. !aj
                  ok:= .t.
               endif
            else
               ok:= .t.
            endif
            if ok
               calculo(dmes,dano)
               if !(nArea)->(dbSeek(cupones->(str(anomod,4)+str(mesmod,2)+Str(Cuotas)),.f.))
                  (narea)->(ndbAppend())
               endif
               replace (nArea)->impcuota with (nArea)->impCuota+cupones->impcuota
               replace (nArea)->cuotas   with cupones->cuotas
               replace (nArea)->cupones  with (nArea)->cupones+1
               replace (nArea)->mes      with mesmod
               replace (nArea)->ano      with anomod

            endif
         endif
         cup_item->(dbskip())
         work()
      enddo
      (nArea)->(dbGoTop())
      mesaux=mes
      tit_cup()
      while (nArea)->(!eof())
         if prow()>67
             tit_cup()
         endif
         if mes<>mesaux
              ? Replicate('Ä',80)
              ? '                                 Total de importe de cuota:'+str(totfecimp,10,2)
              ? '                                 Cantidad de cupones      :'+str(totfeccup,10)
              ? Replicate('Ä',80)
              totfecimp=0
              totfeccup=0
              ?
              ? tmes(mes)+' de '+str(ano,4)
              ? replicate('-',80)
         endif
         ? '                          '+str((nArea)->Cuotas,2)+'        '+transform((nArea)->ImpCuota,"9999999.99")+'           '+str((nArea)->Cupones,10)
         mesaux=mes
         totfecimp+=(nArea)->ImpCuota
         totfeccup+=(nArea)->Cupones
         xtotcta+= (nArea)->ImpCuota
         xtcup+= (nArea)->Cupones
         (nArea)->(dbSkip())
      enddo
      ? Replicate('Ä',80)
      ? '                                 Total de importe de cuota:',str(xtotcta,10,2)
      ? '                                 Cantidad de cupones      :',str(xtcup,10)
      ? Replicate('Ä',80)
      eject
      endprn()
      (nArea)->(nUse())
      fErase(tmp)
      fErase(left(tmp,8)+OrdBagExt())
   else
      exit
   endIf
enddo
Restore Screen From Scr
Return
