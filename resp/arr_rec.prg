
Procedure main()
cls
_sourcedbf:= '/datos'
if !empty(getenv('SDBF'))
    _sourcedbf:= alltrim(getenv('SDBF'))
endif

Carred(.f.)

While .t.
   dbcommitall()
   close data
   suc:= 0
   desde:= 0
   hasta:= 0
   incr:= 0
   fec:= ctod("")
   xcodop:= space(3)
   xnrocred:= 0
   xtitu:= 0

   @ 5,5 say "Recibo.... B:" get suc picture "9"
   @ 6,5 say "Recibo desde:" get desde picture "99999999"
   @ 7,5 say "       hasta:" get hasta picture "99999999"
   @ 8,5 say "Incremento..:" get incr picture "9999999" //incremento 0 es intercambio
   @ 9,5 say "Fecha.......:" get fec
   @10,5 say "Codigo:" Get xCodop Picture "@!" when incr<>0
   @11,5 say "Credito:" Get xNroCred Picture "9999999999" when incr<>0
   @12,5 say "Titular:" Get xTitu Picture "99999999" when incr<>0
   Read
   if lastkey()==27
      return
   endif
   
   xfiltro:= (!empty(xcodop) .or. !empty(xtitu))
   filtcred:= xcodop+str(xnrocred,10)


   //corregir impupago
   prefijo:= "B"+Str(suc,1)+"-"

   if empty(fec)
      Rec_Fac->(dbSetOrder(1))
      For xFec:= date()-60 to date()
         if Rec_Fac->(dbSeek(dtos(xfec)+prefijo+AllTrim(Str(desde,10)),.f.))
            fec:= xfec
            exit
         endif
      endFor
      if empty(fec)
         Error("Error en fecha")
         Loop
      endif
      if !Rec_Fac->(dbSeek(dtos(fec)+prefijo+AllTrim(Str(hasta,10)),.f.))
         Error("Error en fecha 2")
         Loop
      endif
   endif
   aReg:= {}
   if incr==0
      impupago->(dbSetOrder(2))
      impupago->(dbSeek(Dtos(fec)+prefijo+AllTrim(Str(desde,10)),.t.))
      while impupago->(!Eof() .and. fecha==fec .and. recibo<=prefijo+AllTrim(Str(desde,10)))
         cnumero:= prefijo+AllTrim(Str(hasta,10))
         aAdd(aReg,{impupago->(recno()),cnumero })
         impupago->(dbSkip())
      endDo
      impupago->(dbSeek(Dtos(fec)+prefijo+AllTrim(Str(hasta,10)),.t.))
      while impupago->(!Eof() .and. fecha==fec .and. recibo<=prefijo+AllTrim(Str(hasta,10)))
         cnumero:= prefijo+AllTrim(Str(desde,10))
         aAdd(aReg,{impupago->(recno()),cnumero })
         impupago->(dbSkip())
      endDo
   else
      impupago->(dbSetOrder(2))
      impupago->(dbSeek(Dtos(fec)+prefijo+AllTrim(Str(desde,10)),.t.))
      while impupago->(!Eof() .and. fecha==fec .and. recibo<=prefijo+AllTrim(Str(hasta,10)))
         if !empty(xcodop)
	    xok:= impupago->(codop+str(nrocred))==filtcred
	 else
            if xfiltro
               xok:= .f.
            else
               xok:= .t.
            endif	
	 endif
	 if xok
            cnumero:= prefijo+AllTrim(Str(Val(SubStr(impupago->recibo,4))+Incr,10))
            aAdd(aReg,{impupago->(recno()),cnumero })
	 endif    
         impupago->(dbSkip())
      endDo
   endif
   for i:= 1 to len(aReg)
      impupago->(dbGoto(aReg[i,1]))
      impupago->(nrLock())
      replace impupago->recibo with aReg[i,2]
      impupago->(dbUnLock())
      impupago->(dbCommit())
   EndFor
   impupago->(dbSetOrder(1))

   //corregir cta_cte
   prefijo:= "B"+Str(suc,1)+"-"
   aReg:= {}
   if incr==0
      cta_cte->(dbSetOrder(3))
      cta_cte->(dbSeek(prefijo+AllTrim(Str(desde,10)),.t.))
      while cta_cte->(!Eof() .and. recibo<=prefijo+AllTrim(Str(desde,10)))
         if cta_cte->fecalt==fec
            cnumero:= prefijo+AllTrim(Str(hasta,10))
            aAdd(aReg,{cta_cte->(recno()),cnumero })
         endif
         cta_cte->(dbSkip())
      endDo
      cta_cte->(dbSeek(prefijo+AllTrim(Str(hasta,10)),.t.))
      while cta_cte->(!Eof() .and. recibo<=prefijo+AllTrim(Str(hasta,10)))
         if cta_cte->fecalt==fec
            cnumero:= prefijo+AllTrim(Str(desde,10))
            aAdd(aReg,{cta_cte->(recno()),cnumero })
         endif
         cta_cte->(dbSkip())
      endDo
   else
      cta_cte->(dbSetOrder(3))
      cta_cte->(dbSeek(prefijo+AllTrim(Str(desde,10)),.t.))
      while cta_cte->(!Eof() .and. recibo<=prefijo+AllTrim(Str(hasta,10)))
         if cta_cte->fecalt==fec
            if !empty(xcodop)
   	       xok:= cta_cte->(codop+str(nrocred))==filtcred
	    else
	       if xfiltro
  	          xok:= .f.
	       else
  	          xok:= .t.
	       endif	
	    endif
	    if xok
               cnumero:= prefijo+AllTrim(Str(Val(SubStr(cta_cte->recibo,4))+Incr,10))
               aAdd(aReg,{cta_cte->(recno()),cnumero })
	    endif   
         endif
         cta_cte->(dbSkip())
      endDo
   endif
   for i:= 1 to len(aReg)
      cta_cte->(dbGoto(aReg[i,1]))
      cta_cte->(nrLock())
      replace cta_cte->recibo with aReg[i,2]
      cta_cte->(dbUnLock())
      cta_cte->(dbCommit())
   EndFor
   cta_cte->(dbSetOrder(1))

   //corregir morapag
   prefijo:= "B"+Str(suc,1)+"-"
   aReg:= {}
   if incr==0
      morapag->(dbSetOrder(3))
      morapag->(dbSeek(dtos(fec)+prefijo+AllTrim(Str(desde,10)),.t.))
      while morapag->(!Eof() .and. fecpago==fec .and. recibo<=prefijo+AllTrim(Str(desde,10)))
         cnumero:= prefijo+AllTrim(Str(hasta,10))
         aAdd(aReg,{morapag->(recno()),cnumero })
         morapag->(dbSkip())
      endDo
      morapag->(dbSeek(dtos(fec)+prefijo+AllTrim(Str(hasta,10)),.t.))
      while morapag->(!Eof() .and. fecpago==fec .and. recibo<=prefijo+AllTrim(Str(hasta,10)))
         cnumero:= prefijo+AllTrim(Str(desde,10))
         aAdd(aReg,{morapag->(recno()),cnumero })
         morapag->(dbSkip())
      endDo
   else
      morapag->(dbSetOrder(3))
      morapag->(dbSeek(dtos(fec)+prefijo+AllTrim(Str(desde,10)),.t.))
      while morapag->(!Eof() .and. fecpago==fec .and. recibo<=prefijo+AllTrim(Str(hasta,10)))
         cnumero:= prefijo+AllTrim(Str(Val(SubStr(morapag->recibo,4))+Incr,10))
         aAdd(aReg,{morapag->(recno()),cnumero })
         morapag->(dbSkip())
      endDo
   endif
   for i:= 1 to len(aReg)
      morapag->(dbGoto(aReg[i,1]))
      morapag->(nrLock())
      replace morapag->recibo with aReg[i,2]
      morapag->(dbUnLock())
      morapag->(dbCommit())
   EndFor
   morapag->(dbSetOrder(1))

   //corregir rec_Fac
   prefijo:= "B"+Str(suc,1)+"-"
   aReg:= {}
   if incr==0
      Rec_Fac->(dbSetOrder(1))
      Rec_Fac->(dbSeek(dtos(fec)+prefijo+AllTrim(Str(desde,10)),.t.))
      while Rec_Fac->(!Eof() .and. fecha==fec .and. recibo<=prefijo+AllTrim(Str(desde,10)))
         cnumero:= prefijo+AllTrim(Str(hasta,10))
         aAdd(aReg,{Rec_Fac->(recno()),cnumero })
         Rec_Fac->(dbSkip())
      endDo
      Rec_Fac->(dbSeek(dtos(fec)+prefijo+AllTrim(Str(hasta,10)),.t.))
      while Rec_Fac->(!Eof() .and. fecha==fec .and. recibo<=prefijo+AllTrim(Str(hasta,10)))
         cnumero:= prefijo+AllTrim(Str(desde,10))
         aAdd(aReg,{Rec_Fac->(recno()),cnumero })
         Rec_Fac->(dbSkip())
      endDo
   else
      Rec_Fac->(dbSetOrder(1))
      Rec_Fac->(dbSeek(dtos(fec)+prefijo+AllTrim(Str(desde,10)),.t.))
      while Rec_Fac->(!Eof() .and. fecha==fec .and. recibo<=prefijo+AllTrim(Str(hasta,10)))
         if xfiltro
	    xok:= .f.
  	    if !empty(xcodop)
  	       xok:= Rec_Fac->(codop+str(nrocred))==filtcred
  	    endif
	    if !xok
  	       if !empty(xtitu)
  	          xok:= Rec_Fac->titular==xtitu
               endif
	    endif   
	 else
	    xok:= .t.
	 endif
	 if xok
            cnumero:= prefijo+AllTrim(Str(Val(SubStr(Rec_Fac->recibo,4))+Incr,10))
            aAdd(aReg,{Rec_Fac->(recno()),cnumero })
	 endif    
         Rec_Fac->(dbSkip())
      endDo
   endif
   for i:= 1 to len(aReg)
      Rec_Fac->(dbGoto(aReg[i,1]))
      Rec_Fac->(nrLock())
      replace Rec_Fac->recibo with aReg[i,2]
      Rec_Fac->(dbUnLock())
      Rec_Fac->(dbCommit())
   EndFor
   Rec_Fac->(dbSetOrder(1))

   //corregir cta_tarj
   prefijo:= "B"+Str(suc,1)+"-"
   aReg:= {}
   if incr==0
      cta_tarj->(dbSetOrder(3))
      cta_tarj->(dbSeek(prefijo+AllTrim(Str(desde,10)),.t.))
      while cta_tarj->(!Eof() .and. nrorec<=prefijo+AllTrim(Str(desde,10)))
         if cta_tarj->fecalt==fec
            cnumero:= prefijo+AllTrim(Str(hasta,10))
            aAdd(aReg,{cta_tarj->(recno()),cnumero })
         endif
         cta_tarj->(dbSkip())
      endDo
      cta_tarj->(dbSeek(prefijo+AllTrim(Str(hasta,10)),.t.))
      while cta_tarj->(!Eof() .and. nrorec<=prefijo+AllTrim(Str(hasta,10)))
         if cta_tarj->fecalt==fec
            cnumero:= prefijo+AllTrim(Str(desde,10))
            aAdd(aReg,{cta_tarj->(recno()),cnumero })
         endif
         cta_tarj->(dbSkip())
      endDo
   else
      cta_tarj->(dbSetOrder(3))
      cta_tarj->(dbSeek(prefijo+AllTrim(Str(desde,10)),.t.))
      while cta_tarj->(!Eof() .and. nrorec<=prefijo+AllTrim(Str(hasta,10)))
         if cta_tarj->fecalt==fec
            if !empty(xtitu)
   	       xok:= cta_tarj->titular==xtitu
	    else
	       if xfiltro
  	          xok:= .f.
	       else
  	          xok:= .t.
	       endif	
	    endif
	    if xok
               cnumero:= prefijo+AllTrim(Str(Val(SubStr(cta_tarj->nrorec,4))+Incr,10))
               aAdd(aReg,{cta_tarj->(recno()),cnumero })
	    endif   
         endif
         cta_tarj->(dbSkip())
      endDo
   endif
   for i:= 1 to len(aReg)
      cta_tarj->(dbGoto(aReg[i,1]))
      cta_tarj->(nrLock())
      replace cta_tarj->nrorec with aReg[i,2]
      cta_tarj->(dbUnLock())
      cta_tarj->(dbCommit())
   EndFor
   cta_tarj->(dbSetOrder(1))

   //corregir aj_Tarj
   prefijo:= "B"+Str(suc,1)+"-"
   aReg:= {}
   if incr==0
      aj_tarj->(dbSetOrder(3))
      aj_tarj->(dbSeek(dtos(fec)+Str(desde,10),.t.))
      while aj_tarj->(!Eof() .and. fecmov==fec .and. recibo<=desde)
         cnumero:= hasta
         aAdd(aReg,{aj_tarj->(recno()),cnumero })
         aj_tarj->(dbSkip())
      endDo
      aj_tarj->(dbSeek(dtos(fec)+Str(hasta,10),.t.))
      while aj_tarj->(!Eof() .and. fecmov==fec .and. recibo<=hasta)
         cnumero:= desde
         aAdd(aReg,{aj_tarj->(recno()),cnumero })
         aj_tarj->(dbSkip())
      endDo
   else
      aj_tarj->(dbSetOrder(3))
      aj_tarj->(dbSeek(dtos(fec)+Str(desde,10),.t.))
      while aj_tarj->(!Eof() .and. fecmov==fec .and. recibo<=hasta)
         if !empty(xtitu)
 	    xok:= aj_tarj->titular==xtitu
	 else
            if xfiltro
  	       xok:= .f.
	    else
  	       xok:= .t.
	    endif	
	 endif
	 if xok
            cnumero:= aj_tarj->recibo+Incr
            aAdd(aReg,{aj_tarj->(recno()),cnumero })
	 endif    
         aj_tarj->(dbSkip())
      endDo
   endif
   for i:= 1 to len(aReg)
      aj_tarj->(dbGoto(aReg[i,1]))
      aj_tarj->(nrLock())
      replace aj_tarj->recibo with aReg[i,2]
      aj_tarj->(dbUnLock())
      aj_tarj->(dbCommit())
   EndFor
   aj_tarj->(dbSetOrder(1))

   //corregir moracpag
   prefijo:= "B"+Str(suc,1)+"-"
   aReg:= {}
   if incr==0
      moracpag->(dbSetOrder(3))
      moracpag->(dbSeek(Dtos(fec)+prefijo+AllTrim(Str(desde,10)),.t.))
      while moracpag->(!Eof() .and. fecpago==fec .and. recibo<=prefijo+AllTrim(Str(desde,10)))
         cnumero:= prefijo+AllTrim(Str(hasta,10))
         aAdd(aReg,{moracpag->(recno()),cnumero })
         moracpag->(dbSkip())
      endDo
      moracpag->(dbSeek(Dtos(fec)+prefijo+AllTrim(Str(hasta,10)),.t.))
      while moracpag->(!Eof() .and. fecpago==fec .and. recibo<=prefijo+AllTrim(Str(hasta,10)))
         cnumero:= prefijo+AllTrim(Str(desde,10))
         aAdd(aReg,{moracpag->(recno()),cnumero })
         moracpag->(dbSkip())
      endDo
   else
      moracpag->(dbSetOrder(3))
      moracpag->(dbSeek(Dtos(fec)+prefijo+AllTrim(Str(desde,10)),.t.))
      while moracpag->(!Eof() .and. fecpago==fec .and. recibo<=prefijo+AllTrim(Str(hasta,10)))
         if !empty(xcodop)
  	    xok:= moracpag->(codop+str(nrocred))==filtcred
	 else
            if xfiltro
  	       xok:= .f.
	    else
  	       xok:= .t.
	    endif	
	 endif
	 if xok
            cnumero:= prefijo+AllTrim(Str(Val(SubStr(moracpag->recibo,4))+Incr,10))
            aAdd(aReg,{moracpag->(recno()),cnumero })
	 endif    
         moracpag->(dbSkip())
      endDo
   endif
   for i:= 1 to len(aReg)
      moracpag->(dbGoto(aReg[i,1]))
      moracpag->(nrLock())
      replace moracpag->recibo with aReg[i,2]
      moracpag->(dbUnLock())
      moracpag->(dbCommit())
   EndFor
   moracpag->(dbSetOrder(1))

   //corregir moratpag
   prefijo:= "B"+Str(suc,1)+"-"
   aReg:= {}
   if incr==0
      moratpag->(dbSetOrder(3))
      moratpag->(dbSeek(Dtos(fec)+prefijo+AllTrim(Str(desde,10)),.t.))
      while moratpag->(!Eof() .and. fecpago==fec .and. recibo<=prefijo+AllTrim(Str(desde,10)))
         cnumero:= prefijo+AllTrim(Str(hasta,10))
         aAdd(aReg,{moratpag->(recno()),cnumero })
         moratpag->(dbSkip())
      endDo
      moratpag->(dbSeek(Dtos(fec)+prefijo+AllTrim(Str(hasta,10)),.t.))
      while moratpag->(!Eof() .and. fecpago==fec .and. recibo<=prefijo+AllTrim(Str(hasta,10)))
         cnumero:= prefijo+AllTrim(Str(desde,10))
         aAdd(aReg,{moratpag->(recno()),cnumero })
         moratpag->(dbSkip())
      endDo
   else
      moratpag->(dbSetOrder(3))
      moratpag->(dbSeek(Dtos(fec)+prefijo+AllTrim(Str(desde,10)),.t.))
      while moratpag->(!Eof() .and. fecpago==fec .and. recibo<=prefijo+AllTrim(Str(hasta,10)))
         if !empty(xtitu)
 	    xok:= moratpag->titular==xtitu
	 else
            if xfiltro
               xok:= .f.
            else
               xok:= .t.
            endif	
	 endif
	 if xok
            cnumero:= prefijo+AllTrim(Str(Val(SubStr(moratpag->recibo,4))+Incr,10))
            aAdd(aReg,{moratpag->(recno()),cnumero })
         endif	    
         moratpag->(dbSkip())
      endDo
   endif
   for i:= 1 to len(aReg)
      moratpag->(dbGoto(aReg[i,1]))
      moratpag->(nrLock())
      replace moratpag->recibo with aReg[i,2]
      moratpag->(dbUnLock())
      moratpag->(dbCommit())
   EndFor
   moratpag->(dbSetOrder(1))
   Error("Ok")
enddo
