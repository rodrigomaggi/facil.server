local a,op,ok:= okr:= okd:= .f.
local cfec:= getenv("FEC")
a:= directory("d:\")
if len(a)==0
   op:= fcreate("d:\testa")
   if op>1
      ok:= .t.
   endif
else
   ok:= .t.
endif
if ok
   //ver subdirectorio
   a:= directory("d:\respaldo")
   if len(a)==0
      op:= fcreate("d:\respaldo\testb")
      if op>1
         okr:= .t.
      endif
   else
      okr:= .t.
   endif
   if okr
      //ver subdirectorio
      a:= directory("d:\respaldo\"+cfec)
      if len(a)==0
         op:= fcreate("d:\respaldo\"+cfec+"\testc")
         if op>1
            okd:= .t.
         endif
      else
         okd:= .t.
      endif
   endif
endif
if ok
   do case
   case okd //subdir creados
      errorlevel(0)
   case okr //subdir resp creado fecha no creado
      errorlevel(1)
   otherwise //subdir no creados
      errorlevel(2)
   endcase
else //sin disco
   errorlevel(3)
endif
