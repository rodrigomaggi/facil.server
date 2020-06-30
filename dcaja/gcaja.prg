#include "print.ch"
#include "inkey.ch"

Procedure ABM_plan()
Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"CUENTA","M","CUENTA" ,"@!@S60",".T.",".T.",Nil   })
aAdd(aDatos,{"DETALLE","M","DETALLE","" ,".T.",".T.",Nil   })

aAdd(aIndices,{"CUENTA:",1,'',.t.,.t.})

plan->(abmTabla(,,,,aDatos,,,aIndices))

Return

