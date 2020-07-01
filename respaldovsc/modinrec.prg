
Procedure main()
local aStru:= {}
local aDatos:= {}
cls
_sourcedbf:= '/datos'
if !empty(getenv('SDBF'))
    _sourcedbf:= alltrim(getenv('SDBF'))
endif

Carred(.f.)

aAdd(aStru,{"RECIBO"  ,"C",14,0})
aAdd(aStru,{"TITULAR" ,"N", 8,0})
aAdd(aStru,{"CODOP"   ,"C", 3,0})
aAdd(aStru,{"NROCRED" ,"N",10,0})
aAdd(aStru,{"TOTAL"   ,"N",10,2})
aAdd(aStru,{"RECNO"   ,"N", 7,0})
aAdd(aStru,{"RECNUE"  ,"N", 8,0})
aAdd(aStru,{"MARCA"   ,"N", 1,0})

__ultmarca:= 0

aAdd(aDatos,{"TITULAR"        ,"V","TITULAR"         ,"99999999"        ,".f.",".f."               ,Nil   })
aAdd(aDatos,{"CODIGO"         ,"V","CODOP"           ,"@!"              ,".f.",".f."               ,Nil   })
aAdd(aDatos,{"CREDITO"        ,"V","NROCRED"         ,"9999999999"      ,".f.",".f."               ,Nil   })
aAdd(aDatos,{"TOTAL"          ,"V","TOTAL"           ,"9999999.99"      ,".f.",".f."               ,Nil   })
aAdd(aDatos,{"RECIBO;SISTEMA" ,"V","RECIBO"          ,"@!"              ,".f.",".f."               ,Nil   })
aAdd(aDatos,{"RECIBO;RESMA"   ,"M","RECNUE"          ,"99999999"        ,"tempo->recnue:= val(substr(tempo->recibo,4)),.t.",".t."               ,Nil   })
aAdd(aDatos,{"*"              ,"F","IF(MARCA==9,'*',' ')"     ,"@!"     ,"marca()",".t."               ,Nil   })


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

   @ 4,5 say "Fecha...... :" get fec valid !empty(fec)
   @ 5,5 say "Recibo.... B:" get suc picture "9" valid !empty(suc)
   Read
   if lastkey()==27
      return
   endif

   prefijo:= "B"+Str(suc,1)+"-"

   tmpdbf:= getnomdbfaux("MR",".DBF")
   dbcreate(tmpdbf,astru)
   nuse(tmpdbf,{},.t.,.t.,,"TEMPO")

  
   Rec_Fac->(dbSeek(dtos(fec)+prefijo,.t.))
   while rec_fac->(!eof() .and. fecha==fec .and. left(recibo,3)==prefijo)
      tempo->(ndbappend())
      tempo->recibo:= rec_fac->recibo  
      tempo->titular:= rec_fac->titular
      tempo->codop:= rec_fac->codop
      tempo->nrocred:= rec_fac->nrocred
      tempo->total:= rec_fac->total
      tempo->recno:= rec_fac->(recno())
      rec_Fac->(dbskip())
   enddo
   
   tempo->(abmTabla(,,,,aDatos,2,{|| .f.},,{|| .f.}))
   
   
   aReg:= {}
   tempo->(dbgotop())
   while tempo->(!eof())
      if !empty(tempo->recnue)
         //arreglar el rec_fac
	 rec_fac->(dbgoto(tempo->recno))
	 rec_fac->(nrlock())
	 rec_fac->recibo:= tempo->(prefijo+AllTrim(Str(recnue,10)))
	 
	 //ojo solo modificar codigo y credito o tarjeta segun corresponda
	 
	 xcod:= tempo->codop
	 xcre:= tempo->nrocred
	 xtit:= tempo->titular	 
	 
	 
	 xrecnue:= tempo->(prefijo+AllTrim(Str(recnue,10)))
	 xrecvie:= tempo->recibo
	 
	 //arreglar el impupago
         impupago->(dbSetOrder(2))
         impupago->(dbSeek(Dtos(fec)+xrecvie,.t.))
         while impupago->(!Eof() .and. fecha==fec .and. recibo<=xrecvie)
	    if impupago->codop==xcod .and. impupago->nrocred==xcre
               cnumero:= xrecnue
               aAdd(aReg,{impupago->(recno()),cnumero, "IMPUPAGO" })
	    endif   
            impupago->(dbSkip())
         endDo
         
	 //arreglar la cta_cte
         cta_cte->(dbSetOrder(3))
         cta_cte->(dbSeek(xrecvie,.t.))
         while cta_cte->(!Eof() .and. recibo<=xrecvie)
            if cta_cte->fecalt==fec
	       if cta_cte->codop==xcod .and. cta_cte->nrocred==xcre
                  cnumero:= xrecnue
                  aAdd(aReg,{cta_cte->(recno()),cnumero, "CTA_CTE" })
	       endif	  
            endif
            cta_cte->(dbSkip())
         endDo

         cta_tarj->(dbSetOrder(3))
         cta_tarj->(dbSeek(xrecvie,.t.))
         while cta_tarj->(!Eof() .and. nrorec<=xrecvie)
            if cta_tarj->fecalt==fec
  	       if cta_tarj->titular==xtit
                  cnumero:= xrecnue
                  aAdd(aReg,{cta_tarj->(recno()),cnumero, "CTA_TARJ" })
	       endif	  
            endif
            cta_tarj->(dbSkip())
         endDo
	 
         aj_tarj->(dbSetOrder(3))
         aj_tarj->(dbSeek(dtos(fec)+Str(val(substr(xrecvie,4)),10),.t.))
         while aj_tarj->(!Eof() .and. fecmov==fec .and. recibo<=val(substr(xrecvie,4)))
            if aj_tarj->titular==xtit
               cnumero:= val(substr(xrecnue,4))
               aAdd(aReg,{aj_tarj->(recno()),cnumero,"AJ_TARJ"})
	    endif   
            aj_tarj->(dbSkip())
         endDo

         moracpag->(dbSetOrder(3))
         moracpag->(dbSeek(Dtos(fec)+xrecvie,.t.))
         while moracpag->(!Eof() .and. fecpago==fec .and. recibo<=xrecvie)
           if moracpag->codop==xcod .and. moracpag->nrocred==xcre
               cnumero:= xrecnue
               aAdd(aReg,{moracpag->(recno()),cnumero,"MORACPAG" })
	    endif   
            moracpag->(dbSkip())
         endDo

         moratpag->(dbSetOrder(3))
         moratpag->(dbSeek(Dtos(fec)+xrecvie,.t.))
         while moratpag->(!Eof() .and. fecpago==fec .and. recibo<=xrecvie)
            if moratpag->titular==xtit
               cnumero:= xrecnue
               aAdd(aReg,{moratpag->(recno()),cnumero,"MORATPAG" })
	    endif   
            moratpag->(dbSkip())
         endDo
	 
      endif
      tempo->(dbskip())
   enddo  
   for i:= 1 to len(aReg)
      do case
      case alltrim(aReg[i,3])=="IMPUPAGO"
         impupago->(dbGoto(aReg[i,1]))
         impupago->(nrLock())
         replace impupago->recibo with aReg[i,2]
         impupago->(dbUnLock())
         impupago->(dbCommit())
      case alltrim(aReg[i,3])=="CTA_CTE"
         cta_cte->(dbGoto(aReg[i,1]))
         cta_cte->(nrLock())
         replace cta_cte->recibo with aReg[i,2]
         cta_cte->(dbUnLock())
         cta_cte->(dbCommit())
      case alltrim(aReg[i,3])=="CTA_TARJ"
         cta_tarj->(dbGoto(aReg[i,1]))
         cta_tarj->(nrLock())
         replace cta_tarj->nrorec with aReg[i,2]
         cta_tarj->(dbUnLock())
         cta_tarj->(dbCommit())
      case alltrim(aReg[i,3])=="MORACPAG"
         moracpag->(dbGoto(aReg[i,1]))
         moracpag->(nrLock())
         replace moracpag->recibo with aReg[i,2]
         moracpag->(dbUnLock())
         moracpag->(dbCommit())
      case alltrim(aReg[i,3])=="MORATPAG"
         moratpag->(dbGoto(aReg[i,1]))
         moratpag->(nrLock())
         replace moratpag->recibo with aReg[i,2]
         moratpag->(dbUnLock())
         moratpag->(dbCommit())
      case alltrim(aReg[i,3])=="AJ_TARJ"
         aj_tarj->(dbGoto(aReg[i,1]))
         aj_tarj->(nrLock())
         replace aj_tarj->recibo with aReg[i,2]
         aj_tarj->(dbUnLock())
         aj_tarj->(dbCommit())
      endcase	
   EndFor

   Error("Ok")
   select tempo
   nuse()
   ferase(tmpdbf)
enddo

Return

Function marca()
local xxx:= tempo->(recno())
local getlist:= {}
local scr:= saveScreen()
local xinc:= 0
local xr1:= 0
local xr2:= 0
local xxxrecibo
tempo->(nrlock())
if tempo->marca==0
   if __ultmarca<>0
      //aca hay un bloque
      //desde ultmarca hasta recno
      //procesar el bloque
      //incrementando o decrementando el bolque
      //luego borrar las marcas
      xinc:= 0
      nRecu(5,5,10,70)
      @ 6,6 Say "Incremento:" Get xInc Picture "9999999" 
      read
      tempo->(dbgoto(__ultmarca))
      tempo->(nrlock())
      tempo->marca:= 0
      xr1:= val(substr(tempo->recibo,4))
      tempo->(dbgoto(xxx))
      xr2:= val(substr(tempo->recibo,4))
      if xinc==0
         //intercambio
         tempo->(dbgoto(xxx))
	 xxxrecibo:= tempo->recibo
	 while tempo->(!bof() .and. recibo==xxxrecibo)
	    tempo->(dbskip(-1))
	 enddo
	 if tempo->(!bof())
  	    tempo->(dbskip())
	 endif    
	 while tempo->(!eof() .and. recibo==xxxrecibo)
  	    tempo->(nrlock())
	    tempo->recnue:= xr1
	    tempo->(dbskip())
	 enddo
         tempo->(dbgoto(__ultmarca))
	 xxxrecibo:= tempo->recibo
	 while tempo->(!bof() .and. recibo==xxxrecibo)
	    tempo->(dbskip(-1))
	 enddo
	 if tempo->(!bof())
  	    tempo->(dbskip())
	 endif    
	 while tempo->(!eof() .and. recibo==xxxrecibo)
  	    tempo->(nrlock())
	    tempo->recnue:= xr2
	    tempo->(dbskip())
	 enddo
         tempo->(dbgoto(xxx))
      else
         if xxx < __ultmarca
            tempo->(dbgoto(xxx))
	    while tempo->(!eof() .and. recno()<=__ultmarca)
  	       tempo->(nrlock())
               xr1:= val(substr(tempo->recibo,4))
	       xr1:= xr1 + xinc
	       tempo->recnue:= xr1
	       tempo->(dbskip())
	    enddo	    
            tempo->(dbgoto(xxx))
	 else
            tempo->(dbgoto(__ultmarca))
	    while tempo->(!eof() .and. recno()<=xxx)
  	       tempo->(nrlock())
               xr1:= val(substr(tempo->recibo,4))
	       xr1:= xr1 + xinc
	       tempo->recnue:= xr1
	       tempo->(dbskip())
	    enddo	    
            tempo->(dbgoto(xxx))
	 endif	 
      endif
      __ultmarca:= 0     
   else
      tempo->marca:= 9
      __ultmarca:= tempo->(recno())
   endif
else
   tempo->marca:= 0
   __ultmarca:= 0
endif
tempo->(ndbunlock())
Return .f.