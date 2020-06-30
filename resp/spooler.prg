#INCLUDE "INKEY.CH"

Procedure spooler(lpt,sdir)
local aDir:= {}
local a
local arch
cls
ol_autoyield(.t.)
if sdir==nil
   sdir:= "G:\SISTEMA\SPOOLER\"
endif
if lpt==nil
   lpt:= "LPT1"
endif
Seg:= 10

While .t.
   @ 1,1 Say time()
   @ 2,1 Say "Esperando Datos                                    "
   tecla:= nInkey(3)
   ol_yield()
   if tecla==K_F10
      exit
   endif
   aDir:= Directory(sDir+"*.*")
   if len(aDir)>0
      for a:= 1 to len(aDir)
         ARCH:= sDir+aDir[a,1]
         fh:= FOpen(ARCH,16) //MODO EXCLUSIVO
         if fh>0
            cls
            @ 2,1 Say "Enviando a "+LPT+" - "+arch
            fClose(fh)
            Copy File (arch) to (lpt)
            fErase(ARCH)
            @ 2,1 Say "Esperando Datos                                    "
         endif
      endfor
   endif
EndDo
return

Function nInkey(x)

local rta:= 0,bAct

If x==nil
   rta:= Inkey()
Else
   rta:= Inkey(x)
Endif
if (bAct:= SetKey(rta)) != NIL
   SetKey(rta, nil)
   Eval(bAct, ProcName(), ProcLine(), ReadVar())
   SetKey(rta, bAct)
   Return 0
endif
Return rta
