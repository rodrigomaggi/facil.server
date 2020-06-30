#INCLUDE "inkey.ch"

Procedure main(lpt,sdir)
local aDir:= {}
local a
local arch
cls
if sdir==nil
   sdir:= "/datos/sistema/spooler4/"
endif
if lpt==nil
   lpt:= "RECB4"
endif
Seg:= 10

While .t.
   @ 1,1 Say time()
   @ 2,1 Say "Esperando Datos                                                                "
   tecla:= nInkey(3)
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
            __run("lpr -P "+lpt+" "+arch)	    
            fErase(ARCH)
            @ 2,1 Say "Esperando Datos                                                                "
         endif
      endfor
   endif
EndDo
return

Function nInkey(x)
local rta:= 0,bAct
local xsec

If x==nil
   hb_idlestate()
   rta:= Inkey()
Else
   if x==0
      while nextkey()==0
         hb_idlestate()
      enddo
      rta:= inkey()
   else
      xsec:= second()+x
      while nextkey()==0 .and. second()<=xsec
          hb_idlestate()
      enddo
      rta:= inkey()
   endif
Endif
if (bAct:= SetKey(rta)) != NIL
   SetKey(rta, nil)
   Eval(bAct, ProcName(), ProcLine(), ReadVar())
   SetKey(rta, bAct)
   Return 0
endif
Return rta
