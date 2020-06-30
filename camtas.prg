#include "print.ch"
REQUEST DBFNTXAX
AX_SetRdd("DBFNTXAX")

carred(.f.)

PlanTarj->(dbSetOrder(1))
Comercio->(dbGoTop())
While Comercio->(!Eof())
   if !Str(Comercio->Comercio)$"^   99^  100^  106^  115^ 1109^ 3000^"
      Say(Comercio->(Nombre+"-"+Str(Comercio)))
      Pt->(dbGoTop())
      While Pt->(!Eof())
         if PlanTarj->(dbSeek(STR(Comercio->COMERCIO)+STR(PT->CUOTAS),.f.))
            PlanTarj->(nrlock())
         else
            PlanTarj->(ndbAppend())
            PlanTarj->Comercio:= Comercio->Comercio
         endif
         PlanTarj->CUOTAS      := Pt->CUOTAS
         PlanTarj->DIACIERRE   := Pt->DIACIERRE
         PlanTarj->DIAPAGO     := Pt->DIAPAGO
         PlanTarj->DIAPAGO2    := Pt->DIAPAGO2
         PlanTarj->COMISION    := Pt->COMISION
         PlanTarj->DIAPMODO    := Pt->DIAPMODO
         PlanTarj->USERID      := ""
         Pt->(dbSkip())
         Work()
      EndDo
   EndIf
   Comercio->(dbSkip())
EndDo
Close Data
