#INCLUDE "inkey.ch"

Procedure main()
local aDir:= {}
local a
local arch
cls
lpt:= {"RECB4","RECB5","HPLaserJet4Plus"}
sdir:= {"sb4/","sb5/","slaser/"}
Seg:= 10

While .t.
   @ 1,1 Say time()
   @ 2,1 Say "Esperando Datos                                                                "
   tecla:= nInkey(3)
   if tecla==K_F10
      exit
   endif
   //traer del servidor 
   for xd:= 1 to len(sDir)
      aborraserv:= {}
      __run("sftp -b copia"+str(xd,1)+".txt suc4@nrg")
      aDir:= Directory(sdir[xd]+"*.*")
      if len(aDir)>0
         for a:= 1 to len(aDir)
            ARCH:= sdir[xd]+aDir[a,1]
            fh:= FOpen(ARCH,16) //MODO EXCLUSIVO
            if fh>0
               cls
               @ 2,1 Say "Enviando a "+LPT[xd]+" - "+arch
               fClose(fh)
               __run("lpr -P "+lpt[xd]+" "+arch)	    
               fErase(ARCH)
               @ 2,1 Say "Esperando Datos                                                                "
               aAdd(aborraserv,arch)
            endif
         endfor
      endif
      if len(aborraserv)>0
         ferase("borra.txt")
         fh:= fcreate("borra.txt")
         for i:= 1 to len(aborraserv)
            fwrite(fh,"rm /datos/sistema/"+aborraserv[i]+chr(13)+chr(10))
         endfor
         fclose(fh)
         __run("sftp -b borra.txt suc4@nrg")
      endif	 
   endfor      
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
