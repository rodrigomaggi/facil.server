local a,b,ok:= .f.
local cfec:= getenv("FEC")
a:= directory("d:\respaldo\"+cfec+"\prbases.zip")
if len(a)<>1
   ok:= .f.
else
   ok:= .t.
   b:= directory("c:\respaldo\dbf.zip")
   if len(b)<>1
      ok:= .f.
   else
      ok:= .t.
      if b[1,2] <> b[1,2] .or. ;
         b[1,3] <> b[1,3] .or. ;
         b[1,4] <> b[1,4] .or. ;
         b[1,5] <> b[1,5]
         ok:= .f.
      else
         ok:= .t.
      endif
   endif
endif
if ok
   errorlevel(0)
else
   errorlevel(1)
endif
