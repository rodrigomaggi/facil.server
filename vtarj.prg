#include "print.ch"
#include "inkey.ch"
#include "getmemo.ch"

Procedure setgtores()
local xgto:= param->montores
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
nRecu(5,5,10,78)
@ 6,6 Say "Gasto de Resumen:" Get xgto Picture "9999999.99"
Read
if lastkey()==13
   param->(nrlock())
   param->montores:= xgto
   param->(dbunlock())
   param->(dbcommit())
endif
Return 

Function tienewav(xdni)
rta:= file("/mnt/TLP10WIN/WAVNOM/"+alltrim(str(xdni,8))+".0000.vox")
/*
local sdni:= alltrim(left(alltrim(str(xdni,8))+"0000",6))+"~?.VOX"
local adir
local h
local buff:= ""
local rta:= .f.
aDir:= directory("N:\"+sdni)
if len(aDir)==0
   rta:= .f.
else
   //puede ser...
   //Mendesde("Armando archivo temporal")
   SwpRunCmd("GETVOX "+sdni,0,"","")
   buff:= memoread("vox.tmp")
   rta:= at(alltrim(str(xdni,8))+".0000.VOX",UPPER(buff))>0
   //menhasta()
endif
*/
return rta


Procedure WavSinGrabar()
//obtener el listado de directorio
local aStru:= {}
Startprn(,1)
/*
mendesde("Armando archivo temporal")
SwpRunCmd("DIRVOX",0,"","")
aAdd(aStru,{"FILLER","C",44,0})
aAdd(aStru,{"ARCH","C",50,0})
auxdbf:= getnomdbfaux("VOX",".DBF")
dbcreate(auxdbf,astru)
nUse(auxdbf,{},.t.,.t.,,"VOX")
append from vox.txt sdf
auxntx:= getnomdbfaux("VOX",".NTX")
index on upper(arch) to (auxntx)
menhasta()
*/
cantgrab:= 0
cantnograb:= 0
h:= 1
xcol:= 3
Select tarjetas
dbGoTop()
while !eof()
   mal:= .f.
   if tarjetas->venc>myDate()
      if !en_ajt(titular,,tarjetas->ntarj)
         xtitular:= tarjetas->titular
         mae_cred->(dbSetOrder(1))
         mae_Cred->(cmpreturn(xtitular,,1,.f.))
         while mae_Cred->(!eof() .and. CODSOLIC==xtitular)
            if mae_cred->propio$" S"
               if en_ajc(mae_cred->codop,mae_cred->nrocred)
                  mal:= .t.
                  exit
               endif
            endif
            mae_cred->(dbSkip())
         enddo
         if !mal
            mae_cred->(dbSetOrder(2))
            mae_Cred->(cmpreturn(xtitular,,1,.f.))
            while mae_Cred->(!eof() .and. CODGARA==xtitular)
               if mae_cred->propio$" S"
                  if en_ajc(mae_cred->codop,mae_cred->nrocred)
                     mal:= .t.
                     exit
                  endif
               endif
               mae_cred->(dbSkip())
            enddo
            mae_cred->(dbSetOrder(1))
         endif
      else
         mal:= .t.
      endif
   else
      mal:= .t.
   endif
   if !mal
      cantgrab++
      if !tienewav(tarjetas->dni) //!vox->(dbseek(alltrim(str(tarjetas->dni))+".0000.VOX",.f.))
         if xcol==3
            xcol:= 1
            if h==1 .or. prow()>60
               if h>1
                  eject
               endif
               ? "Tarjetas que no tienen grabado el archivo wav   Hoja",str(h++,3)
            endif
            ?
         endif
         setcomp(.t.)
         ?? tarjetas->nrosol,tarjetas->dni,mae_cli->(cmpreturn(tarjetas->dni,{|| nombre},1,.f.))+" | "
         setcomp(.f.)
         xcol++
         cantnograb++
         cantgrab--
      endif
   endif
   dbSkip()
enddo
/*
vox->(dbclosearea())
ferase(auxdbf)
ferase(auxntx)
*/
? "Tarjetas Grabadas...:",str(cantgrab,10)
? "Tarjetas No Grabadas:",str(cantnograb,10)
eject
endprn()
Return

Procedure ctrlTarjRep()
startprn()  
? "------------------------------------------------------------------------------"
? "TIRA       RECIBO     TARJETA           VENC     SOLIC      FECHA    REP"
? "------------------------------------------------------------------------------"
select enviost
dbsetorder(2)
dbgotop()
while !eof()
   xrec:= recibo_id
   while !eof() .and. recibo_id==xrec
      rta:=  enviost->entsal
      xrepartidor:= enviost->userid
      xobs:= enviost->obs
      xfecha:= enviost->fecha
      xtarj:= enviost->ntarj
      xvenc:= enviost->venc
      xsolic:= enviost->solic
      xtira:= enviost->tira
      dbskip()
   enddo
   if rta=="S"
      ? xtira,xrec,xtarj,xvenc,xsolic,xfecha,n_whoami(xrepartidor)
   endif
enddo
eject()
endprn()
Return

Procedure LstNuevoSegVida()

atransito:= {}
h:= 1
select sol_tarj
dbSetOrder(5)
dbSeek(Str(1,10),.t.)
while !eof()
   xrecno:= recno()
   xxtarj:= ntarj
   xvenc:= venc
   xsolic:= nsolic
   xdni:= 0
   xreci:= recibo
   xtitular:= sol_tarj->titular
   if sol_tarj->adicional<>0
      xdni:= sol_tarj->adicional
   else
      xdni:= sol_tarj->titular
   endif
   xrep:= ""
   xobs:= ""
   xfecha:= ctod("")
   tstatus:= rectarst(xreci,@xrep,@xobs,@xfecha)
   dbsetorder(1)
   xtarj:= STR(NSOLIC)+NTARJ+DTOS(VENC)
   xok:= .t.
   while !eof() .and. xtarj==STR(NSOLIC)+NTARJ+DTOS(VENC)
      if recno() > xrecno
         xok:= .f.
      endif
      dbskip()
   enddo
   dbsetOrder(5)
   dbgoto(xrecno)
   if xok .and. xtitular==xdni
      xok:= tstatus$"DAFES"  
   endif
   if xok
      aAdd(aTransito,xtitular)
   endif
   dbskip()
   work()
enddo
dbSetOrder(1)
select tarjetas
dbSetOrder(2) //por titular
dbgotop()
while !eof()
  if titular==dni 
     if ascan(aTransito,titular)==0
        xsvok:= .t.
        segvida->(dbsetorder(2))
        if segvida->(dbseek(tarjetas->titular,.f.)) 
           if !empty(segvida->fh)
              xsvok:= .f.
           endif
        endif
        segvida->(dbsetorder(1))
	if !xsvok        
           if !en_ajt(titular,,tarjetas->ntarj)
	      xok:= .f.
	      if lstday(venc)==lstday(mydate())
	         xok:= .t.
		 mmm:= ""
	      else
	         /*
	         xsaldo:= 0
	         cta_tarj->(dbsetorder(1))
		 cta_tarj->(dbseek(str(tarjetas->titular),.f.))
		 while cta_tarj->(!eof() .and. titular==tarjetas->titular)
		    xsaldo+= cta_tarj->(debe-haber)
		    cta_tarj->(dbskip())
		 enddo
		 xok:= xsaldo>5
		 mmm:= str(xsaldo,10,2)
		 */
		 xok:= .f.
	      endif
	      if xok
////////////////////////
                 xgestion:= 0
                 segvida->(dbsetorder(2))
                 if !segvida->(dbseek(tarjetas->titular,.f.))
                    segvida->(dbsetorder(1))   
                    segvida->(dbgobottom())
                    xgestion:= segvida->id+1
                    segvida->(ndbappend())
                    segvida->dni:= tarjetas->titular
                    segvida->titular:= tarjetas->titular
                    segvida->id:= xgestion
                    segvida->fecha:= ctod("21/06/2009")
                    segvida->(dbunlock())
                    segvida->(dbcommit())
       	         else
	            xgestion:= segvida->id
  	            movsv->(ndbappend())
	            movsv->fecha:= ctod("21/06/2009")
	            movsv->hora:= time()
	            movsv->id := segvida->id
	            movsv->fh:= segvida->fh
	            movsv->uid:= segvida->userid	 
	            movsv->userid:= n_userid()
                    segvida->(nrlock())
                    segvida->fh:= ""
                    segvida->userid:= ""
	            segvida->(dbunlock())
	            segvida->(dbcommit())
	         endif
                 mae_cli->(cmpreturn(tarjetas->titular,,1,.f.))
                 param->(nrlock())
                 ncarta:= param->numcarta+1
                 param->numcarta:= ncarta
                 param->(dbunlock())
                 param->(dbcommit())
                 if tarjetas->endomi
                    Barrios->(CmpReturn(mae_cli->Barrio,{||Descrip}))
                    AddCarta(ncarta,mae_cli->codigo,"SEGURO VIDA","",0,tarjetas->titular,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"GESTION: "+alltrim(str(xgestion,10)),"SEGURO DE VIDA")
                 else
                    Barrios->(CmpReturn(tarjetas->Barrio,{||Descrip}))
                    AddCarta(ncarta,mae_cli->codigo,"SEGURO VIDA","",0,tarjetas->titular,tarjetas->domicilio,tarjetas->barrio,tarjetas->codpost,tarjetas->localidad,,,"GESTION: "+alltrim(str(xgestion,10)),"SEGURO DE VIDA")
                 endif
	      endif	 
	   endif
	endif
     endif
  endif
  dbskip()
enddo

return

Procedure ActivoTodosSegVida()
select segvida
dbSetOrder(2) //por titular
dbgotop()
while !eof()
  if !empty(fh)
     xsvok:= .t.
//     if gtores->(dbseek(str(segvida->titular),.f.,.t.))
//        xsvok:= .f.
//     endif
     if xsvok        
        xgestion:= segvida->id
        movsv->(ndbappend())
        movsv->fecha:= ctod("21/06/2009")
        movsv->hora:= time()
        movsv->id := segvida->id
        movsv->fh:= segvida->fh
        movsv->uid:= segvida->userid	 
        movsv->userid:= n_userid()
        segvida->(nrlock())
        segvida->fh:= ""
        segvida->userid:= ""
        segvida->(dbunlock())
        segvida->(dbcommit())
     endif
  endif
  dbskip()     
  work()
enddo

return

Procedure ControlSegVida()
startprn()
select ctrlcart
set filter to fecha>=ctod("01/06/2009") .and. tipocart=="SEGURO V"
dbsetorder(3)
dbgotop()
select tarjetas
dbSetOrder(2) //por titular
dbgotop()
while !eof()
  if titular==dni .and. !en_ajt(titular,,tarjetas->ntarj)
     if tarjetas->venc>=date()
        xok:= .t.
	mmm:= ""
     else
        xsaldo:= 0
        cta_tarj->(dbsetorder(1))
        cta_tarj->(dbseek(str(tarjetas->titular),.f.))
        while cta_tarj->(!eof() .and. titular==tarjetas->titular)
	    xsaldo+= cta_tarj->(debe-haber)
	    cta_tarj->(dbskip())
        enddo
	xok:= xsaldo>5
	mmm:= "VENCIDA CON SALDO: "+str(xsaldo,10,2)
     endif
     if xok
        xp:= .f.
        xmensaje:= ""
        segvida->(dbsetorder(2))
        if segvida->(dbseek(tarjetas->titular,.f.)) 
           if !empty(segvida->fh)
              xmensaje:= "seguro desactivado "+s2d(left(segvida->fh,8))
	      xp:= .t.
	   else
	      xng:= segvida->id
	      if movsv->(dbseek(xng,.f.,.t.))
	         xmensaje:= "seguro activado "+dtoc(movsv->fecha)+" desactivado el "+s2d(left(movsv->fh,8))
		 xp:= movsv->fecha>=ctod("01/06/2009")
	      else
	         xmensaje:= "seguro activado "+dtoc(segvida->fecha)
		 xp:= segvida->fecha>=ctod("01/06/2009")
	      endif
           endif
	else
	   xmensaje:= "seguro activado por defecto "+dtoc(tarjetas->venc)
	   xp:= .t.
        endif
	if xp
  	   xp:= !ctrlcart->(dbseek(str(tarjetas->titular),.f.))
	endif
	if xp
           segvida->(dbsetorder(1))
	   ? tarjetas->titular,xmensaje	
  	   ?? "",mmm
	endif
     endif
  endif
  dbskip()
enddo
eject
endprn()

return



Procedure LstTarjenRep()
//ver las tarjetas pendientes

xopc:= confirm("Tarjetas en transito",{"en facil","en la calle"})
if xopc==0
   return
endif
ximpsv:= 1
if xopc==1
   ximpsv:= confirm("Imprime Seguro de Vida",{"No","Si"})
endif
if ximpsv==0
   return
endif
asv:= {}
h:= 1
startprn(,1)
select sol_tarj
dbSetOrder(5)
dbSeek(Str(1,10),.t.)
while !eof()
   xrecno:= recno()
   xxtarj:= ntarj
   xvenc:= venc
   xsolic:= nsolic
   xdni:= 0
   xreci:= recibo
   xtitular:= sol_tarj->titular
   if sol_tarj->adicional<>0
      xdni:= sol_tarj->adicional
   else
      xdni:= sol_tarj->titular
   endif
   xrep:= ""
   xobs:= ""
   xfecha:= ctod("")
   tstatus:= rectarst(xreci,@xrep,@xobs,@xfecha)
   dbsetorder(1)
   xtarj:= STR(NSOLIC)+NTARJ+DTOS(VENC)
   xok:= .t.
   while !eof() .and. xtarj==STR(NSOLIC)+NTARJ+DTOS(VENC)
      if recno() > xrecno
         xok:= .f.
      endif
      dbskip()
   enddo
   dbsetOrder(5)
   dbgoto(xrecno)
   if xok
      if xopc==1
         //en facil
         xok:= tstatus$"DAFE"  //nota e es entregada pero no esta cargado la
                                //recepcion del envio
      else
         //calle
         xok:= tstatus$"S"
      endif
   endif
   if xok
      if h==1 .or. prow()>60
         if h>1
            eject
         endif
         ? "Listado de Tarjetas en Transito",myDate(),time(),"         Hoja Nº",str(h++,3)
         SetComp(.t.)
         ? "    Recibo Tarjeta              Vencim.  Solicitud      Dni Nombre                      Estado Fecha  Obs/Repartidor"
         SetComp(.f.)
         // 1234567890 1234567890123456789 12345678 1234567890 12345678 1234567890123456789012345678901234567890 1 12345678
      endif
      setcomp(.t.)
      if ximpsv==2 .and. xtitular==xdni .and. xrep<>"2F000001" //no imprimir los pedidos de Roman
         aadd(asv,{xtitular,xreci,xxtarj})
      endif
      ? xreci,xxtarj,xvenc,xsolic,str(xdni,8),left(mae_cli->(cmpreturn(xdni,{|| nombre},1,.f.)),30),tstatus,xfecha
      //ver si el plastico actual si es que tiene no esta en boletin
      if tarjetas->(cmpreturn(xtitular,,1,.f.))
         tarjetas->(nrlock())
         tv:= tarjetas->ntarj
         //cuando cambia la tarjeta --- ver si la condicion del boletin no debe cambiar tambien
         boletin->(dbsetorder(1))
         if boletin->(dbseek(tv,.f.))
            while boletin->(!eof() .and. ntarj==tv)
               ?? " Bol:",alltrim(mot_bole->(cmpreturn(boletin->codigo,{|| descrip},1,.f.)))
	       boletin->(dbskip())
            enddo
         endif
      endif
      /////

      xpbobs:= ""
      _autoriza:= .f.
      xpbl:= pedbloqueado(xtitular,@xpbobs,@_autoriza)
      //ver si el titular no esta en el seven ni tiene credito en mora
      crmal:= ""
      mae_cred->(dbSetOrder(1))
      mae_Cred->(cmpreturn(xtitular,,1,.f.))
      while mae_Cred->(!eof() .and. CODSOLIC==xtitular)
         if mae_cred->propio$" S"
            if en_ajc(mae_cred->codop,mae_cred->nrocred)
        	if empty(caj_cred->cancela)
		    crmal+= mae_cred->(codop+"/"+str(nrocred))+"-"
		else
		    if sol_tarj->fecha<caj_cred->cancela //20/12/2011 pedido por matilde
			crmal+= mae_cred->(codop+"/"+str(nrocred))+"-"
		    endif
		endif
	    else	
                if GetMora()>0
		    crmal+= mae_cred->(codop+"/"+str(nrocred))+"-"
	        endif
	    endif	
         endif
         mae_cred->(dbSkip())
      enddo
      mae_cred->(dbSetOrder(2))
      mae_Cred->(cmpreturn(xtitular,,1,.f.))
      while mae_Cred->(!eof() .and. CODGARA==xtitular)
         if mae_cred->propio$" S"
            if en_ajc(mae_cred->codop,mae_cred->nrocred)
		if empty(caj_cred->cancela)
  		   crmal+= mae_cred->(codop+"/"+str(nrocred))+"-"
		else
		    if sol_tarj->fecha<caj_cred->cancela //20/12/2011 pedido por matilde
  		        crmal+= mae_cred->(codop+"/"+str(nrocred))+"-"
		    endif
		endif
	    else	
               if GetMora()>0
  		  crmal+= mae_cred->(codop+"/"+str(nrocred))+"-"
	       endif
	    endif	
         endif
         mae_cred->(dbSkip())
      enddo
      crmal:= strtran(crmal," ","")
      //ver seven
      xsexo:= ""
      sevdni:= val(rdni(xdni,@xsexo))
      
      sevenmal:= .f.
	
      cantseven:= iSeven(sevdni,xsexo,,.t.,30)
      if cantseven[1]<0
	 sevenmal:= .t.
      else
         if cantseven[1]+cantseven[2]>1
	    sevenmal:= .t.
	 endif
      endif
      if xdni<>xtitular
         //ver seven
	 xsexo:= ""
         sevdni:= val(rdni(xtitular,@xsexo))
	
         cantseven:= iSeven(sevdni,xsexo,,.t.,30)
         if cantseven[1]<0
            sevenmal:= .t.
         else
            if cantseven[1]+cantseven[2]>1
	       sevenmal:= .t.
	    endif
         endif
      endif
      ////////
      
      ?? "",alltrim(xobs),crmal,if(sevenmal,"SEVEN",""),if(_autoriza,"AUTO",""),if(!empty(xrep),n_whoami(xrep),"")

      setcomp(.f.)
   endif
   dbskip()
   work()
enddo
dbSetOrder(1)
eject
endprn()
for i:= 1 to len(asv)
          xgestion:= 0
	  xtitular:= asv[i,1]
	  xreci:= asv[i,2]
	  xxtarj:= asv[i,3]
          segvida->(dbsetorder(2))
          if !segvida->(dbseek(xtitular,.f.))
             segvida->(dbsetorder(1))   
             segvida->(dbgobottom())
             xgestion:= segvida->id+1
             segvida->(ndbappend())
             segvida->dni:= xtitular
             segvida->titular:= xtitular
             segvida->id:= xgestion
             segvida->fecha:= mydate()
	     segvida->recibo:= xreci
             segvida->(dbunlock())
             segvida->(dbcommit())
	     mae_cli->(cmpreturn(xtitular,,1,.f.))
	  
             StartPrn(.f.,1)
             ?
             ?
	     ?
	     ?
             ?
             ? nNegrita('                                              N.INT: '+str(xreci,10))
             ?
             ? nNegrita('                                              CORDOBA, '+strfec)
             ?
             ? nNegrita('    Estimado Cliente de Tarjeta Facil Card.   Nro de Gestion:'+str(xgestion,8,0))
             ?
             ? nNegrita('    Se¤or/a: '+mae_Cli->nombre)
             ? nNegrita('                                              USUARIO N§ '+xxtarj)
             ?
             ?
             ?   
             PrnPlantilla('seguro.txt')          
             EndPrn(1,.f.,,,,pLaser,.f.)	  
	endif     

endfor
return

Procedure mailTarj()
local aStru:= {}
local supid:= ""
Local aDatos:= {}

aAdd(aDatos,{"RECIBO"              ,"V","RECIBO"              ,"9999999999"         ,".F.",".T."  ,Nil   })
aAdd(aDatos,{"NTARJ"               ,"V","NTARJ"               ,"@!"                 ,".F.",".T."  ,Nil   })
aAdd(aDatos,{"VENC"                ,"V","VENC"                ,""                   ,".F.",".T."  ,Nil   })
aAdd(aDatos,{"NOMBRE"              ,"V","LEFT(NOMBRE,25)"     ,"@!"                 ,".F.",".T."  ,Nil   })
aAdd(aDatos,{"RETIRO"              ,"M","RETIRO"              ,"@!"                 ,".T.","RETIRO$'SN'"  ,Nil   })

xlista:= 0

aAdd(aStru,{"RECIBO" ,"N",10,0})
aAdd(aStru,{"NTARJ"  ,"C",19,0})
aAdd(aStru,{"VENC"   ,"D", 8,0})
aAdd(aStru,{"NOMBRE" ,"C",40,0})
aAdd(aStru,{"SOLIC"  ,"N",10,0})
aAdd(aStru,{"DNI"    ,"N", 8,0})
aAdd(aStru,{"TITULAR","N", 8,0})
aAdd(aStru,{"RECNO"  ,"N",10,0})
aAdd(aStru,{"RETIRO" ,"C", 1,0})
aAdd(aStru,{"OBS"    ,"C",50,0})
aAdd(aStru,{"STATUS" ,"C", 1,0})
aAdd(aStru,{"FECDEV" ,"D", 8,0})
aAdd(aStru,{"REPARTIO","C",20,0})
aAdd(aStru,{"EMAIL","C",40,0})

auxdbf:= getnomdbfaux("TMP",".DBF")
dbcreate(auxdbf,astru)
nUse(auxdbf,{},.t.,.t.,,"TEMPO")
//ver las tarjetas pendientes
select sol_tarj
dbSetOrder(5)
dbSeek(Str(1,10),.t.)
while !eof()
   xrecno:= recno()
   xxtarj:= ntarj
   xvenc:= venc
   xsolic:= nsolic
   xdni:= 0
   xreci:= recibo
   xtitular:= sol_tarj->titular
   if sol_tarj->adicional<>0
      xdni:= sol_tarj->adicional
   else
      xdni:= sol_tarj->titular
   endif
   xrep:= ""
   xobs:= ""
   xfecha:= ctod("")
   if sol_tarj->nsolic==-1
      tstatus:= " "
   else	
      tstatus:= rectarst(xreci,@xrep,@xobs,@xfecha)
   endif	
   if tstatus$"FDA"
      dbsetorder(1)
      xtarj:= STR(NSOLIC)+NTARJ+DTOS(VENC)
      xok:= .t.
      while !eof() .and. xtarj==STR(NSOLIC)+NTARJ+DTOS(VENC)
         if recno() > xrecno
            xok:= .f.
         endif
         dbskip()
      enddo
      dbsetOrder(5)
      dbgoto(xrecno)
      _autoriza:= .f.
      if xok
         xpbobs:= ""
         if pedbloqueado(xtitular,@xpbobs,@_autoriza)
	    xok:= .f.
         endif
      endif
      if xok
         //ver si el plastico actual si es que tiene no esta en boletin
         if tarjetas->(cmpreturn(xtitular,,1,.f.))
            tarjetas->(nrlock())
            tv:= tarjetas->ntarj
            //cuando cambia la tarjeta --- ver si la condicion del boletin no debe cambiar tambien
            boletin->(dbsetorder(1))
            if boletin->(dbseek(tv,.f.))
               while boletin->(!eof() .and. ntarj==tv)
                  //if boletin->(((codigo>=1 .and. codigo<=3) .or. (codigo>=7 .and. codigo<=11) .or. codigo==13) .and. imprime$" S")
                  if boletin->codigo<>4
                     xok:= .f.
		     exit		
		  endif
		  boletin->(dbskip())
	       enddo
	    endif
	 endif
      endif
      if xok
         //ver si el titular no esta en el seven ni tiene credito en mora
         mae_cred->(dbSetOrder(1))
         mae_Cred->(cmpreturn(xtitular,,1,.f.))
         while mae_Cred->(!eof() .and. CODSOLIC==xtitular)
            if mae_cred->propio$" S"
               if en_ajc(mae_cred->codop,mae_cred->nrocred)
	          if empty(caj_cred->cancela)
		     /*
                     if str(caj_cred->abogado,1)$"045"
                        if GetMora()>0
   		           xok:= .f.
		        endif
		     else
		        xok:= .f.
		     endif
		     */
		     xok:= .f. //20/12/2011 pedido por matilde
		  else
		     if sol_tarj->fecha<caj_cred->cancela //20/12/2011 pedido por matilde
		        xok:= .f.
		     endif
		  endif
	       else	
                  if GetMora()>0
                     xok:= .f.
	           endif
	       endif	
            endif
	    if !xok
	       exit
	    endif
            mae_cred->(dbSkip())
         enddo
      endif
      if xok
         mae_cred->(dbSetOrder(2))
         mae_Cred->(cmpreturn(xtitular,,1,.f.))
         while mae_Cred->(!eof() .and. CODGARA==xtitular)
            if mae_cred->propio$" S"
               if en_ajc(mae_cred->codop,mae_cred->nrocred)
	          if empty(caj_cred->cancela)
		     /*
                     if str(caj_cred->abogado,1)$"045"
                        if GetMora()>0
   		           xok:= .f.
		        endif
		     else
		        xok:= .f.
		     endif
		     */
		     xok:= .f. //20/12/2011 pedido por matilde
		  else
		     if sol_tarj->fecha<caj_cred->cancela //20/12/2011 pedido por matilde
		        xok:= .f.
		     endif
		  endif
	       else	
                  if GetMora()>0
                     xok:= .f.
	           endif
	       endif	
            endif
	    if !xok
	       exit
	    endif
            mae_cred->(dbSkip())
         enddo
      endif
      if xok
         //ver seven
	 xsexo:= ""
         sevdni:= val(rdni(xdni,@xsexo))
	
         cantseven:= iSeven(sevdni,xsexo,,.t.,30)
         if cantseven[1]<0
            xok:= .f.
         else
            if cantseven[1]+cantseven[2]>1
	       xok:= .f.
	    endif
         endif
      endif
      if xok .and. xdni<>xtitular
         //ver seven
	 xsexo:= ""
         sevdni:= val(rdni(xtitular,@xsexo))
	
         cantseven:= iSeven(sevdni,xsexo,,.t.,30)
         if cantseven[1]<0
            xok:= .f.
         else
            if cantseven[1]+cantseven[2]>1
	       xok:= .f.
	    endif
         endif
      endif
      if _autoriza
         xok:= .t.
      endif
      if xok 
         tempo->(ndbappend())
         tempo->recibo:= xreci
         tempo->ntarj:= xxtarj
         tempo->venc:= xvenc
         tempo->solic:= xsolic
	 if mae_cli->(cmpreturn(xdni,,1,.f.))
            tempo->nombre:= mae_cli->nombre
	    tempo->email:= mae_cli->email
	 else
	    if plastico->(cmpreturn(str(xdni,8),,2,.f.,.f.))
               tempo->nombre:= plastico->nombre
	    endif
	 endif
         tempo->titular:= xtitular
         tempo->dni:= xdni
         tempo->recno:= xrecno
         tempo->obs:= xobs
         tempo->status:= tstatus
         tempo->fecdev:= xfecha
      endif
   endif
   dbskip()
   work()
enddo
dbSetOrder(1)

tempo->(dbGotop())
while tempo->(!eof())
   if "@"$tempo->email .and. "."$tempo->email
      //envio mail
      
       lf:= chr(10)
       datos:= "<?php"+lf
       datos+= "$nombre = '"+alltrim(tempo->nombre)+"';"+lf
       datos+= "$htmlnombre = '"+alltrim(str2html(tempo->nombre))+"';"+lf
       datos+= "$email  = '"+alltrim(tempo->email)+"';"+lf
       //datos+= "$email  = '"+"rodrigomaggi@gmail.com"+"';"+lf
       datos+= "$tema   = 'Facil Card';"+lf

       datos+= "$body = file_get_contents('/var/www/phpmailer/tarjeta.html', dirname(__FILE__));"+lf
       //datos+= "$body = eregi_replace('[\]','',$body);"+lf

       datos+= "$body = str_replace('%htmlnombre%',$htmlnombre,$body);"+lf
       datos+= "$body = str_replace('%nombre%',$nombre,$body);"+lf
       datos+= "$body = str_replace('%email%',$email,$body);"+lf
       datos+= "?>"
       memowrit('/datos/sistema/datos.php',datos)
	    
       __run('php -f /var/www/phpmailer/enviar.php')

      ctrlcart->(ndbappend())
      ctrlcart->fecha:= mydate()
      ctrlcart->hora:= time()
      ctrlcart->dni:= tempo->dni
      ctrlcart->tipocart:= "AVISO RETIRA TARJETA"
      ctrlcart->titular:= tempo->titular
      ctrlcart->email:= tempo->email
      ctrlcart->adj:= 'tarjeta.html'
      ctrlcart->(dbunlock())
      ctrlcart->(dbcommit())
      
      //fin envio mail      
   endif
   tempo->(dbSkip())
enddo
Return



Procedure RetiraTarj()
local aStru:= {}
local supid:= ""
Local aDatos:= {}

aAdd(aDatos,{"RECIBO"              ,"V","RECIBO"              ,"9999999999"         ,".F.",".T."  ,Nil   })
aAdd(aDatos,{"NTARJ"               ,"V","NTARJ"               ,"@!"                 ,".F.",".T."  ,Nil   })
aAdd(aDatos,{"VENC"                ,"V","VENC"                ,""                   ,".F.",".T."  ,Nil   })
aAdd(aDatos,{"NOMBRE"              ,"V","LEFT(NOMBRE,25)"     ,"@!"                 ,".F.",".T."  ,Nil   })
aAdd(aDatos,{"RETIRO"              ,"M","RETIRO"              ,"@!"                 ,".T.","RETIRO$'SN'"  ,Nil   })

/*
if !n_Login()
   Return
endif
if !Autorizado({"SUPER","SUPLENTE"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif

supid:= n_userid()
*/
supid:= ""

if !n_Login(,,"USUARIO QUE REPARTE...")
   Return
endif

entuserid:= n_userid()

xlista:= 0
xxop:= confirm("es de alguna lista?",{"No","Si"})
if xxop==2
   xlista:= 0
   nRecu(5,5,10,70)
   @ 6,6 Say "Lista:" Get xlista Picture "99999"
   read
endif

aAdd(aStru,{"RECIBO" ,"N",10,0})
aAdd(aStru,{"NTARJ"  ,"C",19,0})
aAdd(aStru,{"VENC"   ,"D", 8,0})
aAdd(aStru,{"NOMBRE" ,"C",40,0})
aAdd(aStru,{"SOLIC"  ,"N",10,0})
aAdd(aStru,{"DNI"    ,"N", 8,0})
aAdd(aStru,{"TITULAR","N", 8,0})
aAdd(aStru,{"RECNO"  ,"N",10,0})
aAdd(aStru,{"RETIRO" ,"C", 1,0})
aAdd(aStru,{"OBS"    ,"C",50,0})
aAdd(aStru,{"STATUS" ,"C", 1,0})
aAdd(aStru,{"FECDEV" ,"D", 8,0})
aAdd(aStru,{"REPARTIO","C",20,0})

auxdbf:= getnomdbfaux("TMP",".DBF")
dbcreate(auxdbf,astru)
nUse(auxdbf,{},.t.,.t.,,"TEMPO")
//ver las tarjetas pendientes
select sol_tarj
dbSetOrder(5)
dbSeek(Str(1,10),.t.)
while !eof()
   xrecno:= recno()
   xxtarj:= ntarj
   xvenc:= venc
   xsolic:= nsolic
   xdni:= 0
   xreci:= recibo
   xtitular:= sol_tarj->titular
   if sol_tarj->adicional<>0
      xdni:= sol_tarj->adicional
   else
      xdni:= sol_tarj->titular
   endif
   xrep:= ""
   xobs:= ""
   xfecha:= ctod("")
   if xlista>0
      if left(sol_tarj->obs,5)==str(xlista,5)
         tstatus:= rectarst(xreci,@xrep,@xobs,@xfecha)
      else
         tstatus:= " "	
      endif
   else
      if sol_tarj->nsolic==-1
         tstatus:= " "
      else	
         tstatus:= rectarst(xreci,@xrep,@xobs,@xfecha)
      endif	
   endif
   if tstatus$"FDA"
      dbsetorder(1)
      xtarj:= STR(NSOLIC)+NTARJ+DTOS(VENC)
      xok:= .t.
      while !eof() .and. xtarj==STR(NSOLIC)+NTARJ+DTOS(VENC)
         if recno() > xrecno
            xok:= .f.
         endif
         dbskip()
      enddo
      _autoriza:= .f.
      dbsetOrder(5)
      dbgoto(xrecno)
      if xok
         xpbobs:= ""
         if pedbloqueado(xtitular,@xpbobs,@_autoriza)
	    xok:= .f.
         endif
      endif
      if xok
         //ver si el plastico actual si es que tiene no esta en boletin
         if tarjetas->(cmpreturn(xtitular,,1,.f.))
            tarjetas->(nrlock())
            tv:= tarjetas->ntarj
            //cuando cambia la tarjeta --- ver si la condicion del boletin no debe cambiar tambien
            boletin->(dbsetorder(1))
            if boletin->(dbseek(tv,.f.))
               while boletin->(!eof() .and. ntarj==tv)
                  //if boletin->(((codigo>=1 .and. codigo<=3) .or. (codigo>=7 .and. codigo<=11) .or. codigo==13) .and. imprime$" S")
                  if boletin->codigo<>4
                     xok:= .f.
		     exit		
		  endif
		  boletin->(dbskip())
	       enddo
	    endif
	 endif
      endif
      if xok
         //ver si el titular no esta en el seven ni tiene credito en mora
         mae_cred->(dbSetOrder(1))
         mae_Cred->(cmpreturn(xtitular,,1,.f.))
         while mae_Cred->(!eof() .and. CODSOLIC==xtitular)
            if mae_cred->propio$" S"
               if en_ajc(mae_cred->codop,mae_cred->nrocred)
	          if empty(caj_cred->cancela)
		     /*
                     if str(caj_cred->abogado,1)$"045"
                        if GetMora()>0
   		           xok:= .f.
		        endif
		     else
		        xok:= .f.
		     endif
		     */
		     xok:= .f. //20/12/2011 pedido por matilde
		  else
		     if sol_tarj->fecha<caj_cred->cancela //20/12/2011 pedido por matilde
		        xok:= .f.
		     endif
		  endif
	       else	
                  if GetMora()>0
                     xok:= .f.
	           endif
	       endif	
            endif
	    if !xok
	       exit
	    endif
            mae_cred->(dbSkip())
         enddo
      endif
      if xok
         mae_cred->(dbSetOrder(2))
         mae_Cred->(cmpreturn(xtitular,,1,.f.))
         while mae_Cred->(!eof() .and. CODGARA==xtitular)
            if mae_cred->propio$" S"
               if en_ajc(mae_cred->codop,mae_cred->nrocred)
	          if empty(caj_cred->cancela)
		     /*
                     if str(caj_cred->abogado,1)$"045"
                        if GetMora()>0
   		           xok:= .f.
		        endif
		     else
		        xok:= .f.
		     endif
		     */
		     xok:= .f. //20/12/2011 pedido por matilde
		  else
		     if sol_tarj->fecha<caj_cred->cancela //20/12/2011 pedido por matilde
		        xok:= .f.
		     endif
		  endif
	       else	
                  if GetMora()>0
                     xok:= .f.
	           endif
	       endif	
            endif
	    if !xok
	       exit
	    endif
            mae_cred->(dbSkip())
         enddo
      endif
      if xok
         //ver seven
	 xsexo:= ""
         sevdni:= val(rdni(xdni,@xsexo))
	
         cantseven:= iSeven(sevdni,xsexo,,.t.,30)
         if cantseven[1]<0
            xok:= .f.
         else
            if cantseven[1]+cantseven[2]>1
	       xok:= .f.
	    endif
         endif
      endif
      if xok .and. xdni<>xtitular
         //ver seven
	 xsexo:= ""
         sevdni:= val(rdni(xtitular,@xsexo))
	
         cantseven:= iSeven(sevdni,xsexo,,.t.,30)
         if cantseven[1]<0
            xok:= .f.
         else
            if cantseven[1]+cantseven[2]>1
	       xok:= .f.
	    endif
         endif
      endif
      if _autoriza
        xok:= .t.
      endif
      if xok
         tempo->(ndbappend())
         tempo->recibo:= xreci
         tempo->ntarj:= xxtarj
         tempo->venc:= xvenc
         tempo->solic:= xsolic
	 if mae_cli->(cmpreturn(xdni,,1,.f.))
            tempo->nombre:= mae_cli->nombre
	 else
	    if plastico->(cmpreturn(str(xdni,8),,2,.f.,.f.))
               tempo->nombre:= plastico->nombre
	    endif
	 endif
         tempo->titular:= xtitular
         tempo->dni:= xdni
         tempo->recno:= xrecno
         tempo->obs:= xobs
         tempo->status:= tstatus
         tempo->fecdev:= xfecha
         if !empty(xrep)
            tempo->repartio:= n_whoami(xrep)
         endif
      endif
   endif
   dbskip()
   work()
enddo
dbSetOrder(1)

while .t.
   nRecu(1,1,11,70)
   @ 11,2 Say "F6 para cargar observaciones" color ngetcolor(6)
   tempo->(dbGotop())
   ok6:= setkey(K_F6,{|| saveobs(tempo->recibo)})
   tempo->(abmTabla(12,,,,aDatos,2,{|| .f.},,{|| .f.},,{|| verDomi()}))
   setkey(K_F6,ok6)
   tempo->(dbgotop())
   xcant:= 0
   while tempo->(!eof())
      if tempo->retiro=="S"
         xcant++
      endif
      tempo->(dbSkip())
   enddo
   if xcant>0
      if confirm("Confirma el retiro de "+alltrim(str(xcant,10))+" tarj.?",{"Si","No"})==1
         xtira:= ActRecurso(64)
         tempo->(dbgotop())
         while tempo->(!eof())
            if tempo->retiro=="S"
               enviost->(ndbappend())
               enviost->tira:= xtira
               enviost->entsal:= "S"
               enviost->fecha:= myDate()
               enviost->hora:= time()
               enviost->recibo_id:= tempo->recibo
               enviost->solic:= tempo->solic
               enviost->ntarj:= tempo->ntarj
               enviost->venc:= tempo->venc
               enviost->userid:= entuserid
               enviost->superid:= supid
               enviost->obs:= tempo->obs //agregado el 5/5/2006
            endif
            tempo->(dbSkip())
         enddo
	 dbcommitall()
	 mendesde("Aguarde hasta que se imprima la tira")
         while file(__tiraaux)
         enddo
         fh:= fCreate(__tiraaux)
         fWrite(fh,"Comprobante Nº: "+alltrim(Str(xtira,10))+""+chr(13)+chr(10))
         fWrite(fh,"ENTREGA DE TARJETAS:"+dtoc(myDate())+""+chr(13)+chr(10))
         fWrite(fh,"ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÂÄÄÄÂÄÄÄ¿"+chr(13)+chr(10))
         fWrite(fh,"Reci. Tarjeta           Venc. ³Ent³Dev³"+chr(13)+chr(10))
         fWrite(fh,"ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÅÄÄÄÅÄÄÄ´"+chr(13)+chr(10))
         tempo->(dbgotop())
         while tempo->(!eof())
            if tempo->retiro=="S"
               tempo->(fWrite(fh,str(recibo,5)+" "+alltrim(ntarj)+" "+strzero(month(venc),2)+"/"+right(str(year(venc),4),2)+" ³   ³   ³"+chr(13)+chr(10)))
            endif
            tempo->(dbSkip())
         enddo
         fWrite(fh,"ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÙ"+chr(13)+chr(10))
         fWrite(fh,"Reparte: "+n_whoami(entuserid)+""+chr(13)+chr(10))
         fWrite(fh," "+chr(13)+chr(10))
         fWrite(fh," "+chr(13)+chr(10))
         fWrite(fh," "+chr(13)+chr(10))
         fWrite(fh," "+chr(13)+chr(10))
         fWrite(fh," "+chr(13)+chr(10))
         fWrite(fh,"-------------------- --------------------"+chr(13)+chr(10))
         fWrite(fh," Control de Entrega   Control de Recepc. "+chr(13)+chr(10))
         fClose(fh)
         grabatira(__tiraaux)
         __t:= spooler_tira(__tiraaux,__tira)
	 menhasta()
         exit
      else
         exit
      endif
   else
      exit
   endif
enddo
Return

Function SaveObs(xreci)
      Local scr:= saveScreen()
      local xtime
      local _ml
      local _lin
      local xren
      xmen:= ""
      nRecu(5,5,20,55,"Observaciones")
      @ 8,6 Say "" MEMO xmen TOP 8 LEFT 5 BOTTOM 19 RIGHT 54 EDIT .T. LONG 50
      read
      xtime:= time()
      _ml:= mlcount( xmen , 50 , 4)
      for _lin:= 1 to _ml
         xren:= memoLine(xmen,50,_lin,4,.t.)
         if !empty(xren)
            enttarob->(ndbAppend())
            enttarob->recibo:= xreci
            enttarob->FECHA:= myDate()
            enttarob->HORA:= xTIME
            enttarob->OBS:= xren
            enttarob->userid:= n_UserId()
            enttarob->(ndbunlock())
            enttarob->(dbCommit())
         endif
      endfor
      Restore Screen From Scr
      Return

Function verDomi()
local xr:= row()
local xc:= col()
local auxiscr
local pv
mae_cli->(cmpreturn(tempo->dni,,1,.f.))

if tarjetas->(cmpreturn(tempo->dni,,1,.f.))
   if tarjetas->endomi
      xdomi:= mae_cli->domicilio
      xbarrio:= mae_cli->barrio
      xcpost:= mae_cli->codpost
      xlocal:= mae_cli->localidad
   else
      xdomi:= tarjetas->domicilio
      xbarrio:= tarjetas->barrio
      xcpost:= tarjetas->codpost
      xlocal:= tarjetas->localidad
   endif
else
   xdomi:= mae_cli->domicilio
   xbarrio:= mae_cli->barrio
   xcpost:= mae_cli->codpost
   xlocal:= mae_cli->localidad
endif
//al trabajo
if mae_cli->emprecod<>0 .and. empresas->(cmpReturn(mae_cli->emprecod,,1,.f.))
   xempre:= empresas->nombre
   xdomie:= empresas->Domicilio
   xbarrioe:= empresas->barrio
   xcposte:= empresas->codpost
   xlocale:= empresas->localidad
else
   xempre:= mae_cli->trab
   xdomie:= mae_cli->dirt
   xbarrioe:= 0
   xcposte:= mae_cli->codt
   xlocale:= space(20)
endif
xenombarrio:= barrios->(cmpReturn(xbarrioe,{|| descrip },1,.f.))
xnombarrio:= barrios->(cmpReturn(xbarrio,{|| descrip },1,.f.))

@ 2,2 Say "Domicilio: "+xdomi
@ 3,2 Say "Barrio...: "+xnombarrio
@ 4,2 Say "Localidad: "+xlocal+"  Cod.Postal: "+str(xcpost,5)
//empresa
@ 5,2 Say "Empresa..: "+xempre
@ 6,2 Say "Domicilio: "+xdomie
@ 7,2 Say "Barrio...: "+xenombarrio
@ 8,2 Say "Localidad: "+xlocale+"  Cod.Postal: "+str(xcposte,5)
@ 9,2 Say "Est: "+tempo->status+" "+dtoc(tempo->fecdev)+" Rep: "+alltrim(tempo->repartio)
@10,2 Say "Obs: "+tempo->obs

//ver si hay observaciones
xreng:= 5
hh:= 2
if enttarob->(cmpreturn(tempo->recibo,,1,.f.))
   auxiscr:= savescreen()
   nRecu(2,1,11,78,"Obs."+mae_cli->nombre+" Hoja 1")
   while enttarob->(!eof() .and. recibo==tempo->recibo)
      xkey:= enttarob->(dtos(fecha)+hora+userid)
      pv:= .t.
      while enttarob->(!eof() .and. recibo==tempo->recibo .and. xkey==dtos(fecha)+hora+userid)
         if pv
            @ xreng,2 Say enttarob->(dtoc(fecha)+" "+hora+" "+obs+" "+n_whoami(userid)) color ngetcolor(6)
	    pv:= .f.
	 else
	    @ xreng,2 Say enttarob->("                  "+obs) color ngetcolor(6)
	 endif
         xreng++
         enttarob->(dbskip())
	 if xreng>10
	    ninkey(0)	
	    pv:= .t.
	    xreng:= 5
            nRecu(2,1,11,78,"Obs."+mae_cli->nombre+" Hoja"+str(hh++,2))
         endif	
      enddo	
   enddo
   ninkey(0)
   restore Screen From auxiscr
endif
setpos(xr,xc)
Return

Function valisolic()
sol_tarj->(dbsetorder(1))
if sol_tarj->(dbseek(str(tempo->solic),.f.))
   rta:= .f.
else
   rta:= tempo->solic>0
endif
Return rta

Function EntDev()
Local rta:= ENTDEV$'EDA '
tempo->destruye:= .f.
if ENTDEV=="D" .and. solic==-1
   if Confirm("Destruye Plastico?",{"No","Si"})==2
      tempo->destruye:= .t.
   else
      tempo->destruye:= .f.
   endif
endif
Return rta


Procedure DevuelveTarj()
local aStru:= {}
local supid:= ""
Local aDatos:= {}

aAdd(aDatos,{"RECIBO"              ,"V","RECIBO"              ,"9999999999"         ,".F.",".T."  ,Nil   })
aAdd(aDatos,{"NTARJ"               ,"V","NTARJ"               ,"@!"                 ,".F.",".T."  ,Nil   })
aAdd(aDatos,{"VENC"                ,"V","VENC"                ,""                   ,".F.",".T."  ,Nil   })
aAdd(aDatos,{"ENT/DEV/AVI"         ,"M","ENTDEV"              ,"!"                  ,".T.","ENTDEV()"  ,Nil   })
aAdd(aDatos,{"RES."                ,"M","RESUMEN"             ,"!"                  ,"ENTDEV=='E'","RESUMEN$'SN'"  ,Nil   })
aAdd(aDatos,{"OBS"                 ,"M","OBS"                 ,"@S20@!"             ,".T.",".T."  ,Nil   })
aAdd(aDatos,{"SOLIC"               ,"M","SOLIC"               ,"9999999999"         ,"SOLIC==-1","VALISOLIC()"  ,Nil   })

if !n_Login()
   Return
endif
if !Autorizado({"SUPER","SUPLENTE"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif

supid:= n_userid()

if !n_Login(,,"USUARIO QUE DEVUELVE...")
   Return
endif

entuserid:= n_userid()

n_relogin(supid)

xtira:= 0
nRecu(1,1,5,70)
@ 2,2 Say "Numero de Tira:" Get xtira Picture "9999999999" valid xtira>0
read
if lastkey()==27
   return
endif

aAdd(aStru,{"RECIBO","N",10,0})
aAdd(aStru,{"NTARJ" ,"C",19,0})
aAdd(aStru,{"VENC"  ,"D", 8,0})
aAdd(aStru,{"NOMBRE","C",40,0})
aAdd(aStru,{"SOLIC" ,"N",10,0})
aAdd(aStru,{"ENTDEV","C", 1,0})
aAdd(aStru,{"RECNO" ,"N",10,0})
aAdd(aStru,{"OBS"   ,"C",50,0})
aAdd(aStru,{"DESTRUYE","L",1,0})
aAdd(aStru,{"ACTIVADO","C",1,0})
aAdd(aStru,{"ADICIONAL","N",8,0})
aAdd(aStru,{"TITULAR" ,"N",8,0})
aAdd(aStru,{"RESUMEN" ,"C",1,0})

auxdbf:= getnomdbfaux("TMP",".DBF")
dbcreate(auxdbf,astru)
nUse(auxdbf,{},.t.,.t.,,"TEMPO")
xerror:= 0
enviost->(dbSetOrder(1))
enviost->(dbSeek(str(xtira,10),.f.))
while enviost->(!eof() .and. tira==xtira)
   if enviost->userid<>entuserid
      xerror:= 1
   endif
   if empty(enviost->userrecibe) .and. enviost->userid==entuserid
      tempo->(ndbappend())
      tempo->recibo:= enviost->recibo_id
      tempo->ntarj:= enviost->ntarj
      tempo->venc:= enviost->venc
      tempo->solic:= enviost->solic
      tempo->recno:= enviost->(recno())
      tempo->obs:= enviost->obs //agregado 5/5/2006
      tarjetas->(dbsetorder(1))
      sol_Tarj->(dbSetOrder(5))
      if sol_tarj->(dbSeek(str(tempo->recibo),.f.))
         if tarjetas->(dbSeek(sol_tarj->titular,.f.))
            tempo->resumen:= if(tarjetas->resumen,"S","N")
         endif
         tempo->solic:= sol_tarj->nsolic
         tempo->titular:= sol_tarj->titular
         if sol_tarj->adicional<>0 .and. sol_tarj->adicional<>sol_tarj->titular
	    tempo->adicional:= sol_tarj->adicional
            tempo->nombre:= mae_cli->(cmpreturn(sol_tarj->adicional,{|| nombre},1,.f.))
         else
            tempo->nombre:= mae_cli->(cmpreturn(sol_tarj->titular,{|| nombre},1,.f.))
         endif
      endif
   endif
   enviost->(dbSkip())
enddo
tempo->(dbgotop())
if tempo->(eof())
   if xerror==1
      error("Tira pertenece a otro repartidor")
   else
      error("No hay tarjetas pendientes para esta tira")
   endif
   return
endif
while .t.
   tempo->(dbGotop())
   tempo->(abmTabla(,,,,aDatos,2,{|| .f.},,{|| .f.}))
   tempo->(dbgotop())
   xcant:= 0
   xcantdev:= 0
   xerror:= .f.
   while tempo->(!eof())
      xcant++
      if tempo->entdev$"DA"
         xcantdev++
      endif
      if EMPTY(tempo->entdev)
         xcant--
         xerror:= .t.
      endif
      tempo->(dbSkip())
   enddo
   if xerror
      Error("Faltan cargar todos los datos")
      if confirm("seleccione:",{"Volver","Continuar"})<>2
         loop
      endif
   endif
   if confirm("Confirma Ent.: "+alltrim(str(xcant-xcantdev,10))+" Dev.: "+alltrim(str(xcantdev,10)),{"Si","No"})==1
      tempo->(dbgotop())
      while tempo->(!eof())
         if !empty(tempo->entdev)
            enviost->(dbgoto(tempo->recno))
            enviost->(nrlock())
            if tempo->entdev$"AD"
               enviost->entsal:= tempo->entdev
            else
               enviost->entsal:= "E"
            endif
            enviost->userrecibe:= supid
            enviost->obs:= tempo->obs
            enviost->fecdev:= myDate()
            if tempo->solic <> enviost->solic .and. enviost->solic==-1
	       //cambiar el numero de solicitud
               sol_Tarj->(dbSetOrder(5))
               if sol_tarj->(dbSeek(str(tempo->recibo),.f.))
     	          xtitu:= sol_tarj->titular
                  sol_Tarj->(dbSetOrder(3))
                  sol_tarj->(dbSeek(xtitu,.f.))
                  While sol_tarj->(!eof() .and. titular==xtitu)
                     sol_tarj->(nrlock())
                     sol_Tarj->nsolic:= tempo->solic
                     sol_Tarj->(dbSkip())
                     work()
                  enddo
	       endif
               sol_tarj->(dbunlock())
               sol_tarj->(dbCommit())
	    endif
	    if tempo->destruye .and. tempo->solic==-1
    	       //agregar destruccion del plastico
               sol_Tarj->(dbSetOrder(5))
               if sol_tarj->(dbSeek(str(tempo->recibo),.f.))
     	          xtitu:= sol_tarj->titular
		  xtarjeta:= sol_tarj->ntarj
		  xvenc:= sol_tarj->venc
		  xobs:= sol_tarj->obs
                  sol_tarj->(ndbAppend())
                  sol_tarj->nsolic:= -1
                  sol_tarj->titular:= xtitu
                  sol_tarj->fecha:= myDate()
                  sol_tarj->codint:= 11
                  sol_tarj->ntarj:= xtarjeta
                  sol_tarj->venc:= lstday(xvenc)
                  sol_tarj->userid:= n_userid()
	
		  sol_tarj->obs:= xobs
                  sol_tarj->(dbunlock())
                  sol_tarj->(dbCommit())
	       endif	
	    endif
	    if tempo->entdev=="E"
	       //cargar la recepcion y la activacion
	       xxok:= .t.
	       talta:= .f.
	       tmodi:= .f.
               if tempo->adicional<>0
                  tarjetas->(dbsetorder(1))
                  if !tarjetas->(dbSeek(tempo->titular,.f.))
                     Error("Titular debe ser cargado primero",str(tempo->adicional))
		     tempo->(nrlock())
		     tempo->activado:= "N"
		     xxok:= .f.
                  else
                     tarjetas->(dbsetorder(1))
                     if tarjetas->(dbSeek(tempo->adicional,.f.))
		        tmodi:= .t.
                     else
		        talta:= .t.
                     endif
                  endif
               else
	          tarjetas->(dbsetorder(1))
                  if tarjetas->(dbSeek(tempo->titular,.f.))
		     tmodi:= .t.
		  else
		     talta:= .t.
		  endif
	       endif
	       if xxok
                  if tmodi
		     if tarjetas->titular==tarjetas->dni
                        xLimCre:= Tarjetas->LimCre
                        xLimCom:= Tarjetas->LimCom
		     else
		        xLimCre:= 0
			xLimCom:= 0
		     endif
                     xCambio:= "N"
                     xModo:= "D"
		     
		     adni:= tempo->adicional
		     tdni:= tempo->titular
		     fvenc:= tempo->venc
		     tarj:= tempo->ntarj
		     cResumen:= tempo->resumen
		     xsolici:= tempo->solic		     
                     Tarjetas->(nRLock())
                     Replace Tarjetas->VENC with lstday(fVenc)
                     Replace Tarjetas->LIMCRE with xLimCre
                     Replace Tarjetas->LIMCOM with xLimCom
                     Replace Tarjetas->USERID with supid
                     Replace Tarjetas->Resumen with tempo->resumen<>"N" 
		     
		     if tarjetas->titular==tarjetas->dni
                        addlimite(tarjetas->titular,tarjetas->limcre,tarjetas->limcom)
		     endif
                     tarjant:= tarjetas->nTarj
                     if CambioTarjeta(tarjetas->nTarj,XMODO,.F.,tempo->ntarj)
                        sol_tarj->(ndbAppend())
                        sol_tarj->nsolic:= tarjetas->nrosol
                        sol_tarj->titular:= tarjetas->titular
                        if tarjetas->dni<>tarjetas->titular
                           sol_tarj->adicional:= tarjetas->dni
                        endif
                        sol_tarj->fecha:= myDate()
                        sol_tarj->codint:= 5
                        sol_tarj->ntarj:= tarjetas->ntarj
                        sol_tarj->venc:= lstday(tarjetas->venc)
                        sol_tarj->userid:= supid
                        sol_tarj->(ndbAppend())
                        sol_tarj->nsolic:= tarjetas->nrosol
                        sol_tarj->titular:= tarjetas->titular
                        if tarjetas->dni<>tarjetas->titular
                           sol_tarj->adicional:= tarjetas->dni
                        endif
                        sol_tarj->fecha:= myDate()
                        sol_tarj->codint:= 7
                        sol_tarj->ntarj:= tarjetas->ntarj
                        sol_tarj->venc:= lstday(tarjetas->venc)
                        sol_tarj->userid:= supid
                     endif
                  else
		     adni:= tempo->adicional
		     tdni:= tempo->titular
		     fvenc:= tempo->venc
		     tarj:= tempo->ntarj
		     cResumen:= tempo->resumen
		     xsolici:= tempo->solic
		     dlimcre:= 0
		     dlimcom:= 0
		     if adni==0
                        setlimcre(tdni,@dlimcre,@dlimcom)
		     endif		     
		     ////
                     tarjetas->(nDBAppend())
                     replace tarjetas->userid  with supid
                     replace tarjetas->ntarj   with tarj
                     replace tarjetas->dni     with if(empty(adni),tdni,adni)
                     replace tarjetas->titular with tdni
                     replace tarjetas->venc    with lstday(fvenc)
                     replace tarjetas->limcre  with dlimcre
                     replace tarjetas->limcom  with dlimcom
                     replace tarjetas->fecalta with myDate()
                     replace tarjetas->provis  with .f.
                     replace tarjetas->garante with 0
                     replace tarjetas->NroSol  With xSolici
                     replace tarjetas->resumen with cResumen=="S"
                     replace tarjetas->EnDomi  With .t.
		     if adni==0
                        addlimite(tarjetas->titular,tarjetas->limcre,tarjetas->limcom)
		     endif
                     ////aca
                     Plastico->(dbSetOrder(2))
                     Plastico->(dbSeek(str(tarjetas->dni,8),.f.))
                     While Plastico->(!Eof() .and. titular==tarjetas->dni)
                        if plastico->status=="N" .and. alltrim(plastico->tarjeta)==alltrim(strtran(tarjetas->ntarj,"-"," ")) .and. fstday(plastico->vto)==fstday(tarjetas->venc)
                           plastico->(nrlock())
                           plastico->status:= "A"
                           plastico->(dbunlock())
                           plastico->(dbCommit())
                           exit
                        endif
                        Plastico->(dbSkip())
                        work()
                     enddo
                     Plastico->(dbSetOrder(1))
                     sol_tarj->(ndbAppend())
                     sol_tarj->nsolic:= xsolici
                     sol_tarj->titular:= tdni
                     if !empty(aDni) .and. adni<>tdni
                        sol_tarj->adicional:= adni
                     endif
                     sol_tarj->fecha:= myDate()
                     sol_tarj->codint:= 5
                     sol_tarj->ntarj:= tarj
                     sol_tarj->venc:= lstday(fvenc)
                     sol_tarj->userid:= supid
                     sol_tarj->(ndbAppend())
                     sol_tarj->nsolic:= xsolici
                     sol_tarj->titular:= tdni
                     if !empty(aDni) .and. adni<>tdni
                        sol_tarj->adicional:= adni
                     endif
                     sol_tarj->fecha:= myDate()
                     sol_tarj->codint:= 7
                     sol_tarj->ntarj:= tarj
                     sol_tarj->venc:= lstday(fvenc)
                     sol_tarj->userid:= supid
                     tarjetas->(ndbunlock())
                     tarjetas->(dbCommit())
                  endif
               endif       
	    endif
            enviost->(dbunlock())
            enviost->(dbCommit())
         endif
         tempo->(dbSkip())
      enddo
      //ACA
      mendesde("Aguarde hasta que se imprima la tira")
      while file(__tiraaux)
      enddo
      fh:= fCreate(__tiraaux)
      fWrite(fh,"Comprobante Nº: "+alltrim(Str(xtira,10))+""+chr(13)+chr(10))
      fWrite(fh,"CONTROL ENT. DE TARJETAS:"+dtoc(myDate())+""+chr(13)+chr(10))
      fWrite(fh,"ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄ"+chr(13)+chr(10))
      fWrite(fh,"Reci. Tarjeta           Venc. ³ Status "+chr(13)+chr(10))
      fWrite(fh,"ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄ"+chr(13)+chr(10))
      tempo->(dbgotop())
      while tempo->(!eof())
         if !empty(tempo->entdev)
	    xstatus:= ""
	    do case
	    case tempo->entdev=="E"
  	       xstatus:= "ENT."
	       if tempo->activado=="N"
	          xstatus:= "ENT.S/ACT"
	       endif
	    case tempo->entdev=="A"
	       xstatus:= "AVISO"
	    case tempo->entdev=="D"
	       xstatus:= "DEV."
	    endcase   
            tempo->(fWrite(fh,str(recibo,5)+" "+alltrim(ntarj)+" "+strzero(month(venc),2)+"/"+right(str(year(venc),4),2)+" ³"+xstatus+""+chr(13)+chr(10)))
            if !empty(tempo->obs)
               tempo->(fWrite(fh,"      "+alltrim(obs)+""+chr(13)+chr(10)))
	    endif   
	 else
            tempo->(fWrite(fh,str(recibo,5)+" "+alltrim(ntarj)+" "+strzero(month(venc),2)+"/"+right(str(year(venc),4),2)+" ³FALTA"+chr(13)+chr(10)))
         endif
         tempo->(dbSkip())
      enddo
      fWrite(fh,"ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"+chr(13)+chr(10))
      fWrite(fh,"Reparte: "+n_whoami(entuserid)+""+chr(13)+chr(10))
      fWrite(fh,"Recibe.: "+n_whoami(supid)+""+chr(13)+chr(10))
      fWrite(fh," "+chr(13)+chr(10))
      fWrite(fh," "+chr(13)+chr(10))
      fWrite(fh," "+chr(13)+chr(10))
      fWrite(fh," "+chr(13)+chr(10))
      fWrite(fh," "+chr(13)+chr(10))
      fWrite(fh,"-------------------- --------------------"+chr(13)+chr(10))
      fWrite(fh," Control de Entrega   Control de Recepc. "+chr(13)+chr(10))
      fClose(fh)
      grabatira(__tiraaux)
      __t:= spooler_tira(__tiraaux,__tira)
      copy file (__t) to ('/datos/sistema/tiras/'+alltrim(str(xtira,10))+'.txt')
      __run('chmod 777 /datos/sistema/tiras/'+alltrim(str(xtira,10))+'.txt')
      menhasta()
      Error("Proceso Concluido","Buscar tira...")
      exit
   endif
enddo
Return

function spooler_tira(__tiraaux,__tira,imprime)
local __t:= __tira+"tkt"+dtos(date())+strtran(time(),":","")+".txt"
ifnil(@imprime,.t.)
if imprime
	frename(__tiraaux,__t)
else
	ferase(__tiraaux)
endif
return __t

Function rectarst(xrec,xrepartidor,xobs,xfecha)
local rn:= enviost->(recno())
local or:= enviost->(indexord())
local rta:= "F"
xrepartidor:= ""
xobs:= ""
xfecha:= ctod("")
enviost->(dbSetOrder(2))
if enviost->(dbSeek(str(xrec,10),.f.,.t.))
   rta:=  enviost->entsal
   xrepartidor:= enviost->userid
   xobs:= enviost->obs
   xfecha:= enviost->fecdev
endif
enviost->(dbSetOrder(or))
enviost->(dbgoto(rn))
return rta



Function valirectar()
local rta:= .f.
local tstatus
local xxrec:= 0
local auxrec:= 0
if tempo->recibo>0
   sol_tarj->(dbSetOrder(5))
   if sol_tarj->(dbSeek(str(tempo->recibo),.f.))
      rta:= .t.
      xxrec:= sol_tarj->(recno())
      xkey:= sol_tarj->(STR(NSOLIC)+NTARJ+DTOS(VENC))
      sol_tarj->(dbSetOrder(1))
      while sol_tarj->(!eof() .and. xkey==STR(NSOLIC)+NTARJ+DTOS(VENC))
         if sol_tarj->(recno())>xxrec
            rta:= .f.
            Error("El envio a domicilio no es el ultimo movimiento")
            exit
         endif
         sol_tarj->(dbSkip())
      enddo
      sol_tarj->(dbSetOrder(5))
      sol_tarj->(dbGoto(xxrec))
      if rta
         //ver que no este en otra tira
         tstatus:= rectarst(tempo->recibo)
         do case
         case tstatus=="F"
            rta:= .t.
         case tstatus=="S"
            rta:= .f.
            Error("Tarjeta figura en reparto")
         case tstatus=="E"
            rta:= .f.
            Error("Tarjeta figura entregada")
         case tstatus=="D"
            rta:= .t.
         case tstatus=="A"
            rta:= .t.
         endcase
      endif
      if rta
         tempo->(nrlock())
         tempo->ntarj:= sol_tarj->ntarj
         tempo->venc:= sol_tarj->venc
         tempo->solic:= sol_tarj->nsolic
         if sol_tarj->adicional<>0
            tempo->nombre:= mae_cli->(cmpreturn(sol_tarj->adicional,{|| nombre},1,.f.))
         else
            tempo->nombre:= mae_cli->(cmpreturn(sol_tarj->titular,{|| nombre},1,.f.))
         endif
      else
         tempo->(nrlock())
         tempo->ntarj:= ""
         tempo->venc:= ctod("")
         tempo->nombre:= ""
         tempo->solic:= 0
      endif
   else
      tempo->(nrlock())
      tempo->ntarj:= ""
      tempo->venc:= ctod("")
      tempo->nombre:= ""
      tempo->solic:= 0
   endif
   sol_tarj->(dbSetOrder(1))
else
   xrecibo:= 0
   @ 1,1 Say "Recibo:" Get xrecibo Picture "999999999"
   read
   sol_tarj->(dbGoto(tempo->recno))
   sol_tarj->(nrlock())
   sol_tarj->recibo:= xrecibo
   sol_tarj->(dbunlock())
   sol_tarj->(dbcommit())
endif
return rta

Procedure GtoRes()
local scr:= savescreen()
local xtitu:= 0
local xtarj:= ""
local xnombre:= space(40)
local ximpo:= 0
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
while .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "Titular:" get xtitu Picture "99999999" valid ayutarj(@xtitu,@xtarj,.t.)
   @ 7,6 Say "Cliente:" get xnombre when {|| xnombre:= mae_cli->nombre,.f.}
   @ 8,6 Say "Importe Gasto:" get ximpo Picture "9999999.99" valid ximpo>=0
   read
   if lastkey()==27
      exit
   endif
   if gtores->(dbSeek(str(xtitu,8),.f.,.t.))
      Error("Gasto de Resumen ya cargado el dia "+dtoc(gtores->fecha),"Importe: $"+str(gtores->importe,10,2))
   endif
   if confirm("Confirma Datos",{"Si","No"})==1
      gtores->(ndbappend())
      gtores->fecha:= myDate()
      gtores->hora:= time()
      gtores->titular:= xtitu
      gtores->importe:= ximpo
      gtores->userid:= n_userid()
   endif
enddo
restore screen from scr
Return

***************************
Function AyuTarj(x,xtarj,soloTitu,lm,lt,retefe,retze)
local rta:= .f.,aDatos:={},opc,scr:= saveScreen(),pr,pc
local xcod
local enbole
local xerror
local aCDatos:= {}
local xxnombre
local acr:= auto_cup->(recno())
lm:= lt:= retefe:= retze:= 0
pr:= prow()
pc:= pcol()
ifnil(@solotitu,.f.)
if AyuCli(@x)
   if !Tarjetas->(cmpReturn(x,,1,.f.))
      Error("Cliente no tiene tarjeta")
   else
      if !Tarjetas->(cmpReturn(tarjetas->titular,,2,.f.))
         Error("Error de Indices de Tarjetas")
      else
         Tarjetas->(ordSetFocus(2))
         xTit:= Tarjetas->titular
         While Tarjetas->(!eof() .and. titular==xtit )
            aAdd(aDatos,tarjetas->(propio+'-'+nTarj))
	    xxnombre:= mae_cli->(cmpreturn(tarjetas->dni,{|| nombre},1,.f.,.t.))
            aAdd(aCDatos,tarjetas->(propio+'-'+nTarj+'|'+substr(dtoc(venc),4))+'|'+xxnombre)
            if tarjetas->titular==tarjetas->dni .and. !tarjetas->propio$NOPROPIO
               topc:= len(aDatos)
            endif
            Tarjetas->(dbSkip())
         endDo
         Tarjetas->(ordSetFocus(1))
         if !soloTitu
            //aSort(aDatos,,,{|x,y| right(alltrim(x),2)<right(alltrim(y),2) })
            aSort(aDatos,,,{|x,y| substr(x,19,2)<substr(y,19,2) })
            aSort(aCDatos,,,{|x,y| substr(x,19,2)<substr(y,19,2) })
            opc:= Confirm(mae_cli->(cmpreturn(xTit,{|| AllTrim(Left(nombre,22))},1,.f.)),aCDatos,4,14,"M")
         else
            opc:= topc
         endif
         if opc>0
            if !left(aDatos[opc],1)$NOPROPIO
               Rta:= .t.
               xTarj:= substr(aDatos[opc],3)
               Tarjetas->(cmpReturn(xTarj,,3,.f.))
	       //// control de boletin
               xcod:= ""
               enbole:= .f.
               enb:= .f.
               lm:= 0
               lt:= 0
               retefe:= 0
               retze:= 0
               xerror:= chkboletin(x,tarjetas->titular,tarjetas->ntarj,@xcod,@enbole,.f.,@lm,@lt,@retefe,@enb,@retze)
               error(if(enb,"EN BOLETIN","NO ESTA EN BOLETIN")," LM:"+alltrim(str(lm,10,2))+" LT:"+alltrim(str(lt,10,2))+" RE:"+alltrim(str(retefe,10,2))+" ZE:"+alltrim(str(retze,10,2)),str(xError,2)+"-"+xcod)
	       ////
            endif
         endif
      endif
   endif
endif
Restore Screen From Scr
setPos(pr,pc)
auto_cup->(dbgoto(acr))
Return rta

*************************
Function RecibeResumen()
*
local scr:= saveScreen(),xdni:= 0,Tarj:= Space(19)
if !n_Login()
   Return
endif
if !Autorizado("FACTURACION")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
While .t.
   nRecu(10,10,21,70)
   xdni:= _UltDni
   @ 11,11 Say "DNI:" color ngetcolor(6) Get xDNI Picture "99999999" Valid {|| xx:= ayuTarj(@xDNI,@Tarj,.f.), If(xx,Say(mae_cli->nombre,11,38),Say(space(50),11,38)),If(xx,Say(tarjetas->ntarj,12,38),Say(space(50),12,38)),xx}
   Read
   if lastkey()==27
      Exit
   endif
   if tarjetas->titular==tarjetas->dni
      cResumen:= if(tarjetas->Resumen,"S","N")
      cEnDomi:= if(tarjetas->enDomi,"S","N")
      cDOMICILIO := tarjetas->DOMICILIO
      nBARRIO    := tarjetas->BARRIO
      nCODPOST   := tarjetas->CODPOST
      cLOCALIDAD := tarjetas->LOCALIDAD
      @ 13,11 Say "TARJETA: "+Tarjetas->NTARJ
      @ 14,11 Say "TITULAR: "+Str(Tarjetas->TITULAR)
      @ 15,11 Say "DESEA RECIBIR RESUMEN DE CUENTA:" Get cResumen Picture "!" valid cResumen$"SN"
      @ 16,11 Say "RECIBE EL RESUMEN EN SU DOMICILIO PART." Get cEnDomi Picture "!" valid cEnDomi$"SN" when cResumen=="S"
      @ 17,11 Say "BARRIO..............:" Color nGetColor(6) Get nBarrio    Picture "9999"       When cResumen=="S" .and. cEnDomi=="N" Valid {|| xx:= ayuBarrio2(@nBarrio),xx:= if(!xx,xx:=Carga_Barrios(@nBarrio),xx), if(xx,Say(BARRIOS->DESCRIP,17,37),Say(Space(25),17,37)), xx}
      @ 18,11 Say "DOMICILIO...........:" Color nGetColor(6) Get cDomicilio Picture "@!"         When cResumen=="S" .and. cEnDomi=="N" Valid !Empty(cDomicilio)
      @ 19,11 Say "C.POSTAL............:" Color nGetColor(6) Get nCodPost   Picture "9999999999" When cResumen=="S" .and. cEnDomi=="N" Valid !Empty(nCodPost)
      @ 20,11 Say "LOCALIDAD...........:" Color nGetColor(6) Get cLocalidad Picture "@!"         When cResumen=="S" .and. cEnDomi=="N" Valid !Empty(cLocalidad)
      Read
      If LastKey()!=27 .and. Confirm("Confirma operación:",{"Si","No"})==1
         // grabo cambios
         Tarjetas->(nRLock())
         replace tarjetas->Resumen With cResumen=="S"
         replace tarjetas->enDomi With cEnDomi=="S"
         replace tarjetas->domicilio with cDomicilio
         replace tarjetas->barrio with nBarrio
         replace tarjetas->codpost with nCodPost
         replace tarjetas->localidad with cLocalidad
         Tarjetas->(ndbunlock())
         Tarjetas->(dbCommit())
      endif
   endif
EndDo
Restore Screen From Scr
Return

*************************
Function ABM_Tarj(lVenc,auxdni,auxsol,auxvenc,auxtarj)
* ABM de Tarjetas mono registro
local scr:= saveScreen(),xdni:= 0,Tarj:= Space(19),gl,op,xMODO:= " "
local rta:= .f.
if auxdni==nil
   if !n_Login()
      Return .f.
   endif
   if !Autorizado("FACTURACION")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return .f.
   endif
endif
ifnil(@lVenc,.f.)
While .t.
   tt:= 0
   nRecu(10,10,21,70)
   if auxdni==nil
      xdni:= _UltDni
      @ 11,11 Say "DNI:" color ngetcolor(6) Get xDNI Picture "99999999" Valid {|| xx:= ayuTarj(@xDNI,@Tarj,.f.), If(xx,Say(mae_cli->nombre,11,38),Say(space(50),11,38)),If(xx,Say(tarjetas->ntarj,12,38),Say(space(50),12,38)),xx}
      Read
      if lastkey()==27
         Exit
      endif
   else
      xdni:= auxdni
      //ayuTarj(@xDNI,@Tarj,.f.)
      tarjetas->(cmpreturn(xdni,,1,.f.))
   endif
   xSolici:= 0
   if auxdni==nil
      buscosolic(tarjetas->titular,@xsolici)
      if xsolici==0
         Loop
      endif
      fVenc:= ctod('')
      sTarj:= ""
      adni:= 0
      if tarjetas->titular<>tarjetas->dni
         adni:= tarjetas->dni
      endif
      buscoVenc(tarjetas->titular,adni,@fvenc,@starj)
   else
      xsolici:= auxsol
      fVenc:= auxvenc
      sTarj:= auxtarj
   endif
   fVSol:= fVenc
   xLimCre:= Tarjetas->LimCre
   xLimCom:= Tarjetas->LimCom
   xCambio:= "N"
   xModo:= "D"
   xGarante:= Tarjetas->Garante
   @ 13,11 Say "TARJETA.............: "+Tarjetas->NTARJ+if(auxtarj<>nil,"  "+auxtarj,"")
   @ 14,11 Say "TITULAR.............: "+Str(Tarjetas->TITULAR)
   @ 15,11 Say "VENCIMIENTO.........:" Get fVenc Valid !empty(fVenc) When .f.
   @ 16,11 Say "LIMITE CREDITO......:" Get xLimCre  Picture "999999.99" When !lVenc .and. Autorizado("EXTRASUP")
   @ 17,11 Say "LIMITE COMPRA.......:" Get xLimCom  Picture "999999.99" When !lVenc .and. Autorizado("EXTRASUP")
   @ 18,11 Say "GARANTE.(999->Ayuda):" Get xGarante Picture "99999999"  When !lVenc .and. Autorizado("EXTRASUP") valid {|| tt:= tarjetas->(recno()),CG:= xGarante!=0, xGarante:= if(xGarante==999,0,xGarante),xx:= if(CG,ayuCliCarga(@xGarante,"GARANTE",18,32),.t.),tarjetas->(dbgoto(tt)), xx}
   if auxdni==nil
      @ 19,11 Say "CAMBIO TARJETA:" Get xCambio Picture "!" When !lVenc Valid xCambio$"SN"
   else
      xCambio:= "S"
   endif
   gl:= GetList
   GetList:= {}
   if auxdni==nil
      if !lVenc
         op:= Confirm("Seleccione...",{"Modifica","Borra","Cancela"})
      else
         op:= 1
      endif
   else
      op:= 1
   endif
   do case
      case op==1
         GetList:= gl
         Read
         If LastKey()!=27 .and. Confirm("Confirma operación:",{"Si","No"})==1
            if xCambio=="S"
               if auxdni==nil
                  //verificar que la tarjeta se haya pedido y se haya recibido
                  xrn:= 0
                  ultcod:= 0
                  xcanped:= 0
                  xcanrec:= 0
                  xcanact:= 0
                  sol_tarj->(dbSetOrder(1))
                  sol_tarj->(dbSeek(STR(xsolici,10)+padr(alltrim(starj),19)+DTOS(fvsol),.f.))
                  while sol_tarj->(!Eof() .and. STR(NSOLIC)+NTARJ+DTOS(VENC)==STR(xsolici,10)+padr(alltrim(starj),19)+DTOS(fvsol))
                     if sol_tarj->codint==2
                        xcanped++
                     endif
                     if sol_tarj->codint==3
                        xcanrec++
                     endif
                     if sol_tarj->codint==7
                        xcanact++
                     endif
                     ultcod:= sol_tarj->codint
                     sol_tarj->(dbSkip())
                  enddo
                  if xcanped==0
                     //error tarjeta no pedida a boretini
                     Error("Tarjeta no pedida")
                     Loop
                  endif
                  if xcanrec==0
                     //error tarjeta no recibida de boretini
                     Error("Tarjeta no recibida")
                     Loop
                  endif
                  if xcanact>=xcanrec .and. xcanact>0
                     //error tarjetas recibidas ya esta activadas
                     Error("Tarjeta ya activada")
                     Loop
                  endif
                  if !str(ultcod,1)$"^3^6"
                     Error("Tarjeta no esta en poder de facil")
                     Loop
                  endif
               endif
            endif
            // grabo cambios
            Tarjetas->(nRLock())
            Replace Tarjetas->VENC with lstday(fVenc)
	    if tarjetas->titular==tarjetas->dni
               Replace Tarjetas->LIMCRE with xLimCre
               Replace Tarjetas->LIMCOM with xLimCom
            else
               Replace Tarjetas->LIMCRE with 0
               Replace Tarjetas->LIMCOM with 0 	    
	    endif
            Replace Tarjetas->GARANTE with xGarante
            Replace Tarjetas->USERID with n_UserId()
            Tarjetas->(ndbunlock())
            Tarjetas->(dbCommit())
	    if tarjetas->titular==tarjetas->dni
               addlimite(tarjetas->titular,tarjetas->limcre,tarjetas->limcom)
	    endif 
            if xCambio=="S"
               tarjant:= tarjetas->nTarj
               if CambioTarjeta(tarjetas->nTarj,XMODO,.F.,auxtarj)
                  if auxdni<>nil
                     sol_tarj->(ndbAppend())
                     sol_tarj->nsolic:= tarjetas->nrosol
                     sol_tarj->titular:= tarjetas->titular
                     if tarjetas->dni<>tarjetas->titular
                        sol_tarj->adicional:= tarjetas->dni
                     endif
                     sol_tarj->fecha:= myDate()
                     sol_tarj->codint:= 5
                     sol_tarj->ntarj:= tarjetas->ntarj
                     sol_tarj->venc:= lstday(tarjetas->venc)
                     sol_tarj->userid:= n_userid()
                  endif
                  sol_tarj->(ndbAppend())
                  sol_tarj->nsolic:= tarjetas->nrosol
                  sol_tarj->titular:= tarjetas->titular
                  if tarjetas->dni<>tarjetas->titular
                     sol_tarj->adicional:= tarjetas->dni
                  endif
                  sol_tarj->fecha:= myDate()
                  sol_tarj->codint:= 7
                  sol_tarj->ntarj:= tarjetas->ntarj
                  sol_tarj->venc:= lstday(tarjetas->venc)
                  sol_tarj->userid:= n_userid()
                  //imprimo recibo de la tarjeta
                  //if confirm("Imprime Recibo de Tarjeta?",{"Si","No"})==1
                  //   print_Rec_Tar(tarjetas->ntarj,"CAMBIO")
                  //endif
                  Error("Nuevo número de Tarjeta:",Tarjetas->NTarj,"Verifique!!!")
               endif
            endif
            rta:= .t.
         EndIf
      case op==2
         if !n_Login()
            Return .f.
         endif
         if !Autorizado("EXTRASUP")
            Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
            Return .f.
         endif
         Tarjetas->(dbSetOrder(2))
         xTitu:= Tarjetas->Titular
         if Tarjetas->Titular==Tarjetas->Dni
            //verificar movimientos de cuenta corriente
            if !cta_tarj->(cmpreturn(Str(xTitu,8),,1,.f.))
               recamigo:= ""
               Tarjetas->(dbSeek(xTitu,.f.))
               While Tarjetas->(!Eof() .and. Titular==xTitu)
                  Tarjetas->(nRLock())
                  amigo->(dbSetOrder(3))
                  if amigo->(cmpReturn(tarjetas->ntarj,,3,.f.))
                     amigo->(nRLock())
                     recamigo+= alltrim(str(amigo->recibo))+"-"
                     amigo->(dbDelete())
                     amigo->(ndbunlock())
                     amigo->(dbCommit())
                  endif
                  //borrar la activacion de la tarjeta
                  rrrnnn:= 0
                  sol_tarj->(dbSetOrder(3))
                  sol_tarj->(dbSeek(tarjetas->titular,.f.))
                  while sol_tarj->(!Eof() .and. titular==tarjetas->titular)
                     if sol_tarj->codint==7 .and. alltrim(sol_Tarj->ntarj)==alltrim(tarjetas->ntarj)
                        if rrrnnn < sol_tarj->(recno())
                           rrrnnn:= sol_tarj->(recno())
                        endif
                     endif
                     sol_tarj->(dbSkip())
                  enddo
                  if rrrnnn>0
                     sol_Tarj->(dbGoto(rrrnnn))
                     sol_tarj->(nrlock())
                     sol_tarj->(dbDelete())
                     sol_tarj->(dbCommit())
                     sol_Tarj->(ndbunlock())
                  endif
                  ////aca
                  Plastico->(dbSetOrder(2))
                  Plastico->(dbSeek(str(xTitu,8),.f.))
                  While Plastico->(!Eof() .and. titular==xtitu)
                     if plastico->status=="A" .and. alltrim(plastico->tarjeta)==alltrim(strtran(tarjetas->ntarj,"-"," "))
                        plastico->(nrlock())
                        plastico->status:= "N"
                        plastico->(dbunlock())
                        plastico->(dbCommit())
                     endif
                     Plastico->(dbSkip())
                     work()
                  enddo
                  Plastico->(dbSetOrder(1))
                  Tarjetas->(dbDelete())
                  Tarjetas->(ndbunlock())
                  Tarjetas->(dbCommit())
                  Tarjetas->(dbSkip())
               EndDo
               if !empty(recamigo)
                  error("Atencion","Anular recibo "+recamigo,"PREMIO AMIGO")
               endif
            Else
               Error("Cuenta con movimientos","No se puede borrar")
            EndIf
         else
            Tarjetas->(nRLock())
            //borrar la activacion de la tarjeta adicional
            rrrnnn:= 0
            sol_tarj->(dbSetOrder(4))
            sol_tarj->(dbSeek(tarjetas->dni,.f.))
            while sol_tarj->(!Eof() .and. adicional==tarjetas->dni)
               if sol_tarj->codint==7 .and. alltrim(sol_tarj->ntarj)==alltrim(tarjetas->ntarj)
                  if rrrnnn < sol_tarj->(recno())
                     rrrnnn:= sol_tarj->(recno())
                  endif
               endif
               sol_tarj->(dbSkip())
            enddo
            if rrrnnn>0
               sol_Tarj->(dbGoto(rrrnnn))
               sol_tarj->(nrlock())
               sol_tarj->(dbDelete())
               sol_tarj->(dbCommit())
               sol_Tarj->(ndbunlock())
            endif
            ////aca
            Plastico->(dbSetOrder(2))
            Plastico->(dbSeek(str(tarjetas->dni,8),.f.))
            While Plastico->(!Eof() .and. titular==tarjetas->dni)
               if plastico->status=="A" .and. alltrim(plastico->tarjeta)==alltrim(strtran(tarjetas->ntarj,"-"," "))
                  plastico->(nrlock())
                  plastico->status:= "N"
                  plastico->(dbunlock())
                  plastico->(dbCommit())
               endif
               Plastico->(dbSkip())
               work()
            enddo
            Plastico->(dbSetOrder(1))
            Tarjetas->(dbDelete())
            Tarjetas->(ndbunlock())
            Tarjetas->(dbCommit())
         endif
         Tarjetas->(dbSetOrder(1))
   endcase
   if auxdni<>nil
      exit
   endif
EndDo
Restore Screen From Scr
RETURN rta

FUNCTION setlimcre(xtitu,xlimcre,xlimcom)
   LOCAL lc
   LOCAL sal
   lc:= getlimcre(xtitu)
   IF lc[1]==0 .AND. lc[2]==0
      sal:= getsalario(xtitu,,ctod("30/03/2023")) //fecha tope para salarios como limite
      IF sal>0
         lc[1]:= round(sal*0.30,2)
         lc[2]:= round(sal*2,2)
      ENDIF
   ENDIF
   xlimcre:= lc[1]
   xlimcom:= lc[2]
RETURN .t.

Function CargoLimites()
local scr:=SaveScreen(), tarj:= Space(19),adni:= tdni:= 0,fvenc:= myDate()+30,dlimcre:= dlimcom:= 0,xGarante:= 0
local btarj
Local cResumen:= " "
if !n_Login()
   return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   return
endif

While .t.
   tt:= 0
   tarj:= Space(19)
   adni:= tdni:= 0
   fvenc:= ctod('')
   dlimcre:= dlimcom:= 0
   xSolici:= 0
   sTarj:= ""
   xsalario:= 0
   fvsol:= ctod('')
   fsolic:= 0
   btarj:= {|| !Propio$NOPROPIO}
   xvco:= ctod("")
   nRecu(10,10,20,70)
    @ 11,11 Say "DNI Titular.....:" Get tdni Picture "99999999" valid validni_limite(tDNI,@dLimCre,@dLimCom)
    @ 12,11 Say "Venc.Contrato...:" Get xvco when {|| xvco:= getVencCont(tdni),.f.}
    @ 13,11 Say "Salario.........:" Get xsalario when {|| xsalario:= getsalario(tdni),.t.} valid valisal(xsalario) Picture "9999999.99"
    @ 14,11 Say "Limite Cr‚dito..:" Get dLimCre when {|| xx:=empty(aDNI),dLimCre:= if(xx,dLimCre,0),xx} valid dLimCre>=0 Picture "9999999.99"
    @ 15,11 Say "Limite Compras..:" Get dLimCom when {|| xx:=empty(aDNI),dLimCom:= if(xx,dLimCom,0),xx} valid dLimCom>=0 Picture "9999999.99"
   Read
   if lastkey()==27
      exit
   endif
   if lastkey()!=27 .and. Confirm("Confirma Datos:",{"Si","No"})==1
      if dlimcre+dlimcom<>0
         if tarjetas->(cmpreturn(tdni,,1,.f.)) .and. tarjetas->titular==tarjetas->dni
            tarjetas->(nrlock())
            tarjetas->limcre:= dlimcre
            tarjetas->limcom:= dlimcom
         endif
         addlimite(tdni,dlimcre,dlimcom)
      endif
      if xsalario<>0
         addsalario(tdni,xsalario)
      endif
   endif
enddo
Restore Screen From Scr
Return .f.

Function validni_limite(tDNI,dLimCre,dLimCom)
local rta:= ayuCli(@tDNI) .and. ctrldni(tdni,.f.) .AND. setlimcre(tdni,@dlimcre,@dlimcom)
local lrta
if !rta
    if confdat->(dbseek(tDni,.f.,.t.))
		Error("Cliente no registrado en la base de datos","pero con pedido de informe",str(tdni,8)+" "+alltrim(confdat->nombre))
		verfotos(tdni)
		rta:= confirm("Carga limites igualmente?",{"Si","No"})==1
    else
		Error("No es cliente ni tiene pedido de informes")
		verfotos(tdni)
    endif
endif
if rta
   lrta := getlimcre(tdni)
   if !empty(lrta[3])
      Error("Fecha: "+dtoc(lrta[3]),"Limites cargados por "+n_WhoAmi(lrta[4]),alltrim(str(lrta[1],15,2))+" - "+alltrim(str(lrta[2],15,2)))
   endif
endif
return rta


Function valisal(xsalario)
if xsalario>0
   @ 13,45 Say "Sugerido: "+str(xsalario*0.30,10,2)
   @ 14,45 Say "Sugerido: "+str(xsalario*2,10,2)
   return .t.
else
   return .f.
endif


Function TarjProv()
local scr:=SaveScreen(), tarj:= Space(19),adni:= tdni:= 0,fvenc:= myDate()+30,dlimcre:= dlimcom:= 0,xGarante:= 0
local btarj
Local dAmigo:= 0
Local cResumen:= " "
if !n_Login()
   return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   return
endif
While .t.
   tt:= 0
   tarj:= Space(19)
   adni:= tdni:= 0
   fvenc:= ctod('')
   dlimcre:= dlimcom:= 0
   xProvisoria:= "D"
   xGarante:= 0
   xSolici:= 0
   sTarj:= ""
   fvsol:= ctod('')
   fsolic:= 0
   //buscar fecha de vencimiento en el archivo de plasticos recibidos
   btarj:= {|| !Propio$NOPROPIO}
   nRecu(10,10,20,70)
   @ 11,11 Say "DNI Titular.....:" Get tdni Picture "99999999" valid ayuCliCarga(@tDNI,"TITULAR",11,32,.t.) .AND. setlimcre(tdni,@dlimcre,@dlimcom)
   @ 13,11 Say "Límite Crédito..:" Get dLimCre when {|| xx:=empty(aDNI),dLimCre:= if(xx,dLimCre,0),xx} valid dLimCre>0
   @ 14,11 Say "Límite Compras..:" Get dLimCom when {|| xx:=empty(aDNI),dLimCom:= if(xx,dLimCom,0),xx} valid dLimCom>0
   @ 15,11 Say "Garante.........:" Get xGarante Picture "99999999" When {|| tt:= tarjetas->(recno()),xx:=empty(aDNI),xGarante:= if(xx,xGarante,0),xx} valid {|| CG:= xGarante!=0, xGarante:= if(xGarante==999,0,xGarante),xx:= if(CG,ayuCliCarga(@xGarante,"GARANTE",15,32),.t.), tarjetas->(dbGoto(tt)), xx}
   @ 16,11 Say "Solicitud.......:" Get xSolici Picture "9999999999" When buscosolic(tdni,@xsolici)
   @ 17,11 Say "¿Desea Recibir Resumen?" Get cResumen Picture "!" Valid cResumen$"SN"
   Read
   if lastkey()==27
      exit
   endif
   if empty(xsolici)
      Loop
   endif
   if lastkey()!=27 .and. Confirm("Confirma Alta Tarjeta:",{"Si","No"})==1
      tarj:= "10-00-"+strzero(tdni,8)+"-01PR"
      if tarjetas->(cmpreturn(tdni,,1,.f.))
         tarj:= left(tarjetas->ntarj,17)+"PR"
      endif
      mae_cli->(cmpReturn(tdni,,1,.f.))
      if mae_cli->amigo<>0
         //controlar que el solicitante no tenga ni creditos ni tarjeta
         //ni como solicitante ni garante ni blue card
         damigo:= 0
         while .t.
            if tarjetas->(cmpreturn(tdni,,1,.f.))
               exit
            endif
            if tarjetas->(cmpreturn(tdni,,4,.f.))
               exit
            endif
            if btarjeta->(cmpreturn(tdni,,1,.f.))
               exit
            endif
            if btarjeta->(cmpreturn(tdni,,4,.f.))
               exit
            endif
            if mae_Cred->(cmpreturn(tdni,,1,.f.))
               exit
            endif
            if mae_Cred->(cmpreturn(tdni,,2,.f.))
               exit
            endif
            damigo:= mae_cli->amigo
            exit
         enddo
      endif
      if tarjetas->(cmpreturn(tdni,,1,.f.))
         tarjetas->(nrlock())
	 tv:= tarjetas->ntarj
         tarjhist->(ndbAppend())
         replace tarjhist->fecha    with myDate()
         replace tarjhist->hora     with TToN(time())
         replace tarjhist->ntarjvie with tarjetas->ntarj
         replace tarjhist->ntarjnue with tarj
         replace tarjhist->provis   with tarjetas->provis
         replace tarjhist->titular  with tarjetas->titular
         replace tarjhist->dni      with tarjetas->dni
         replace tarjhist->anulada  with tarjetas->provis
         tarjhist->(ndbunlock())
         tarjhist->(dbCommit())
         //cuando cambia la tarjeta --- ver si la condicion del boletin no debe cambiar tambien
         boletin->(dbsetorder(1))
         if boletin->(dbseek(tv,.f.)) .and. tv<>tarj
            while boletin->(!eof() .and. ntarj==tv)
               if boletin->(((codigo>=1 .and. codigo<=3) .or. (codigo>=7 .and. codigo<=11) .or. codigo==13) .and. imprime$" S")
                  boletin->(nrlock())
                  boletin->ntarj:= tarj
	          boletin->(dbunlock())
	          boletin->(dbcommit())
                  modibole->(ndbappend())
                  replace modibole->Fecmod     with myDate(),;
                          modibole->horamod    with left(time(),5),;
                          modibole->UserId     with n_UserId(),;
                          modibole->Operacion  with "B",;
                          modibole->ntarj      with tv,;
                          modibole->VieNMotiv  with boletin->codigo,;
                          modibole->NueNMotiv  with boletin->codigo,;
                          modibole->viefec     with boletin->fecha
                  modibole->(ndbappend())
                  replace modibole->Fecmod     with myDate(),;
                          modibole->horamod    with left(time(),5),;
                          modibole->UserId     with n_UserId(),;
                          modibole->Operacion  with "A",;
                          modibole->ntarj      with tarj,;
                          modibole->NueNMotiv  with boletin->codigo
                  modibole->(ndbunlock())
                  modibole->(dbcommit())
                  if !boletin->(dbseek(tv,.f.))
		     exit
		  endif
               else	    	
                  boletin->(dbskip())
	       endif
            enddo
         endif
         //fin
      else
         tarjetas->(nDBAppend())
      endif
      replace tarjetas->userid  with n_UserId()
      replace tarjetas->ntarj   with tarj
      replace tarjetas->dni     with TDNI
      replace tarjetas->titular with tdni
      replace tarjetas->venc    with myDate()
      replace tarjetas->limcre  with dlimcre
      replace tarjetas->limcom  with dlimcom
      replace tarjetas->fecalta with myDate()
      replace tarjetas->provis  with .t.
      replace tarjetas->garante with xGarante
      replace tarjetas->NroSol  With xSolici
      replace tarjetas->Resumen With cResumen=="S"
      replace tarjetas->EnDomi  With .t.
      tarjetas->(ndbunlock())
      tarjetas->(dbCommit())
      addlimite(tarjetas->titular,tarjetas->limcre,tarjetas->limcom)
      if damigo<>0
         //grabo amigo
         recamigo:= ActRecurso(39)
         amigo->(ndbAppend())
         amigo->amigo:= damigo
         amigo->solic:= tdni
         amigo->ntarj:= tarjetas->ntarj
         amigo->fecha:= myDate()
         amigo->recibo:= recamigo
         amigo->importe:= 5
         amigo->codint:= 1
         amigo->(ndbunlock())
         amigo->(dbCommit())
      endif
      print_Rec_Tar(tarjetas->ntarj,"PROV")
      if dAmigo<>0
         PrnRecAmigo(dAmigo,tdni,"TARJETA:"+tarjetas->ntarj,recamigo)
      endif
      Error("TARJETA Nº",tarjetas->ntarj)
   endif
enddo
Restore Screen From Scr
Return .f.

Function Alta_Tarj(auxdni,xaDni,auxsol,xvenc,ptarj,autom)
local scr:=SaveScreen(), tarj:= Space(19),adni:= tdni:= 0,fvenc:= myDate()+30,dlimcre:= dlimcom:= 0,xGarante:= 0
local btarj
Local dAmigo:= 0
Local cResumen:= " "
local rta:= .f.
if auxdni==nil
   if !n_Login()
      return .f.
   endif
   if !Autorizado("FACTURACION")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      return .f.
   endif
endif
While .t.
   tt:= 0
   tarj:= Space(19)
   adni:= tdni:= 0
   fvenc:= ctod('')
   dlimcre:= dlimcom:= 0
   xProvisoria:= "D"
   xGarante:= 0
   xSolici:= 0
   sTarj:= ""
   fvsol:= ctod('')
   fsolic:= 0
   //buscar fecha de vencimiento en el archivo de plasticos recibidos
   btarj:= {|| !Propio$NOPROPIO}
   if auxdni<>nil
      xsolici:= auxsol
      fvenc:= xvenc
      starj:= ptarj
      tdni:= auxdni
      if xadni<>nil
         adni:= xadni
      endif
   endif
   nRecu(10,10,20,70)
   if auxdni==nil
      @ 11,11 Say "DNI Titular.....:" Get tdni Picture "99999999" valid ayuCliCarga(@tDNI,"TITULAR",11,32,.t.) .AND. setlimcre(tdni,@dlimcre,@dlimcom)
      @ 12,11 Say "DNI Adicional...:" Get adni Picture "99999999" when tarjetas->(cmpreturn(tdni,,2,.f.,,btarj)) valid  ayuCliCarga(@aDNI,"ADICIONAL",12,32) .and. !tarjetas->(cmpreturn(adni,,1,.f.,,btarj)) .and. !empty(adni)
   ELSE
      setlimcre(auxdni,@dlimcre,@dlimcom)
   endif
   @ 13,11 Say "Límite Crédito..:" Get dLimCre when {|| xx:=empty(aDNI),dLimCre:= if(xx,dLimCre,0),.f.} valid dLimCre>0
   @ 14,11 Say "Límite Compras..:" Get dLimCom when {|| xx:=empty(aDNI),dLimCom:= if(xx,dLimCom,0),.f.} valid dLimCom>0
   if auxdni==nil
      @ 15,11 Say "Garante.........:" Get xGarante Picture "99999999" When {|| tt:= tarjetas->(recno()),xx:=empty(aDNI),xGarante:= if(xx,xGarante,0),xx} valid {|| CG:= xGarante!=0, xGarante:= if(xGarante==999,0,xGarante),xx:= if(CG,ayuCliCarga(@xGarante,"GARANTE",15,32),.t.), tarjetas->(dbGoto(tt)), xx}
      @ 16,11 Say "Solicitud.......:" Get xSolici Picture "9999999999" When buscosolic(tdni,@xsolici)
      @ 17,11 Say "Fecha Vencimien.:" Get fvenc when {|| xx:= !empty(xsolici) .and. buscoVenc(tdni,adni,@fvenc,@starj),fvsol:= fvenc,xx} valid !Empty(fvenc)
   endif
   @ 18,11 Say "¿Desea Recibir Resumen?" Get cResumen Picture "!" Valid cResumen$"SN"
   Read
   if lastkey()==27
      exit
   endif
   if empty(xsolici)
      if auxdni<>nil
         exit
      else
         Loop
      endif
   endif
   fvenc:= lstday(fvenc)
   if auxdni==nil
      if fvenc<>fvsol
         if confirm("confirma cambio de fecha de venc.?",{"Si","No"})<>1
            loop
         endif
         if !Autorizado("EXTRASUP")
            Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
            loop
         endif
      endif
   endif
   //busco en el archivo de solicitudes que la tarjeta se haya recibido
   if auxdni==nil
      xcanped:= 0
      xcanrec:= 0
      xcanact:= 0
      ultcod:= 0
      auxrn:= 0
      sol_tarj->(dbSetOrder(1))
      sol_tarj->(dbSeek(STR(xsolici,10)+padr(alltrim(starj),19)+DTOS(fvsol),.f.))
      while sol_tarj->(!Eof() .and. STR(NSOLIC)+NTARJ+DTOS(VENC)==STR(xsolici,10)+padr(alltrim(starj),19)+DTOS(fvsol))
         if sol_tarj->codint==2
            xcanped++
         endif
         if sol_tarj->codint==3
            xcanrec++
         endif
         if sol_tarj->codint==7
            xcanact++
         endif
         if sol_tarj->(recno())>auxrn
            auxrn:= sol_tarj->(recno())
            ultcod:= sol_tarj->codint
         endif
         sol_tarj->(dbSkip())
      enddo
      if xcanped==0
         //error tarjeta no pedida a boretini
         Error("Tarjeta no pedida")
         if auxdni<>nil
            exit
         else
            Loop
         endif
      endif
      if xcanrec==0
         //error tarjeta no recibida de boretini
         Error("Tarjeta no recibida")
         if auxdni<>nil
            exit
         else
            Loop
         endif
      endif
      if xcanact>=xcanrec .and. xcanact>0
         //error tarjetas recibidas ya esta activadas
         Error("Tarjeta ya activada")
         if auxdni<>nil
            exit
         else
            Loop
         endif
      endif
      if !str(ultcod,1)$"^3^6"
         Error("Tarjeta no esta en poder de facil")
         if auxdni<>nil
            exit
         else
            Loop
         endif
      endif
   endif
   //
   if lastkey()!=27 .and. Confirm("Confirma Alta Tarjeta: "+sTarj,{"Si","No"})==1
      tarj:= starj
      mae_cli->(cmpReturn(tdni,,1,.f.))
      if mae_cli->amigo<>0 .and. empty(adni)
         //controlar que el solicitante no tenga ni creditos ni tarjeta
         //ni como solicitante ni garante ni blue card
         damigo:= 0
         while .t.
            if tarjetas->(cmpreturn(tdni,,1,.f.))
               exit
            endif
            if tarjetas->(cmpreturn(tdni,,4,.f.))
               exit
            endif
            if btarjeta->(cmpreturn(tdni,,1,.f.))
               exit
            endif
            if btarjeta->(cmpreturn(tdni,,4,.f.))
               exit
            endif
            if mae_Cred->(cmpreturn(tdni,,1,.f.))
               exit
            endif
            if mae_Cred->(cmpreturn(tdni,,2,.f.))
               exit
            endif
            damigo:= mae_cli->amigo
            exit
         enddo
      endif
      if lstday(fvenc)<>lstday(fvsol)
         //cambiar vencimiento del plastico en solicitud de tarjeta
         if adni<>0
            sol_tarj->(dbSetOrder(4))
            sol_tarj->(cmpreturn(adni,,4,.f.))
            while sol_Tarj->(!Eof() .and. adicional==adni)
               if sol_Tarj->ntarj==tarj
                  if sol_tarj->venc==lstday(fvsol)
                     sol_tarj->(nrlock())
                     sol_tarj->venc:= lstday(fvenc)
                  endif
               endif
               sol_tarj->(dbskip())
               work()
            enddo
            sol_tarj->(dbSetOrder(1))
         else
            sol_tarj->(dbSetOrder(3))
            sol_tarj->(cmpreturn(tdni,,3,.f.))
            while sol_Tarj->(!Eof() .and. titular==tdni)
               if sol_Tarj->ntarj==tarj
                  if sol_tarj->venc==lstday(fvsol)
                     sol_tarj->(nrlock())
                     sol_tarj->venc:= lstday(fvenc)
                  endif
               endif
               sol_tarj->(dbskip())
               work()
            enddo
            sol_tarj->(dbSetOrder(1))
         endif
      endif
      tarjetas->(nDBAppend())
      replace tarjetas->userid  with n_UserId()
      replace tarjetas->ntarj   with tarj
      replace tarjetas->dni     with if(empty(aDni),tdni,adni)
      replace tarjetas->titular with tdni
      replace tarjetas->venc    with lstday(fvenc)
      replace tarjetas->limcre  with dlimcre
      replace tarjetas->limcom  with dlimcom
      replace tarjetas->fecalta with myDate()
      replace tarjetas->provis  with .f.
      replace tarjetas->garante with xGarante
      replace tarjetas->NroSol  With xSolici
      replace tarjetas->resumen with cResumen=="S"
      replace tarjetas->EnDomi  With .t.
      addlimite(tarjetas->titular,tarjetas->limcre,tarjetas->limcom)
      ////aca
      Plastico->(dbSetOrder(2))
      Plastico->(dbSeek(str(tarjetas->dni,8),.f.))
      While Plastico->(!Eof() .and. titular==tarjetas->dni)
         if plastico->status=="N" .and. alltrim(plastico->tarjeta)==alltrim(strtran(tarjetas->ntarj,"-"," ")) .and. fstday(plastico->vto)==fstday(tarjetas->venc)
            plastico->(nrlock())
            plastico->status:= "A"
            plastico->(dbunlock())
            plastico->(dbCommit())
            exit
         endif
         Plastico->(dbSkip())
         work()
      enddo
      Plastico->(dbSetOrder(1))
      if auxdni<>nil
         sol_tarj->(ndbAppend())
         sol_tarj->nsolic:= xsolici
         sol_tarj->titular:= tdni
         if !empty(aDni) .and. adni<>tdni
            sol_tarj->adicional:= adni
         endif
         sol_tarj->fecha:= myDate()
         sol_tarj->codint:= 5
         sol_tarj->ntarj:= tarj
         sol_tarj->venc:= lstday(fvenc)
         sol_tarj->userid:= n_userid()
      endif
      sol_tarj->(ndbAppend())
      sol_tarj->nsolic:= xsolici
      sol_tarj->titular:= tdni
      if !empty(aDni) .and. adni<>tdni
         sol_tarj->adicional:= adni
      endif
      sol_tarj->fecha:= myDate()
      sol_tarj->codint:= 7
      sol_tarj->ntarj:= tarj
      sol_tarj->venc:= lstday(fvenc)
      sol_tarj->userid:= n_userid()
      tarjetas->(ndbunlock())
      tarjetas->(dbCommit())
      if damigo<>0
         //grabo amigo
         recamigo:= ActRecurso(39)
         amigo->(ndbAppend())
         amigo->amigo:= damigo
         amigo->solic:= tdni
         amigo->ntarj:= tarjetas->ntarj
         amigo->fecha:= myDate()
         amigo->recibo:= recamigo
         amigo->importe:= 5
         amigo->codint:= 1
         amigo->(ndbunlock())
         amigo->(dbCommit())
      endif
      //if confirm("Tarjeta Activada",{"Imprime Recibo","No Imprime Recibo"})==1
      //   print_Rec_Tar(tarjetas->ntarj,"ALTA")
      //endif
      if dAmigo<>0
         PrnRecAmigo(dAmigo,tdni,"TARJETA:"+tarjetas->ntarj,recamigo)
      endif
      Error("TARJETA Nº",tarjetas->ntarj)
      rta:= .t.
   endif
   if auxdni<>nil
      exit
   endif
enddo
Restore Screen From Scr
Return rta

Function buscosolic(tdni,xsolic)
if sol_tarj->(cmpreturn(tdni,,3,.f.))
   xsolic:= sol_tarj->nsolic
   return .f.
else
   error("Solicitud no registrada","Verifique")
   return .f.
endif
return .f.

Function buscoVenc(tdni,adni,fvenc,starj)
local ultvenc:= ctod('')
local fechaPed:= ctod('')
if adni<>0
   sol_tarj->(dbSetOrder(4))
   sol_tarj->(cmpreturn(adni,,4,.f.))
   while sol_Tarj->(!Eof() .and. adicional==adni)
      if sol_tarj->codint==10
         if sol_tarj->fecha >= fechaped
            fechaped:= sol_tarj->fecha
            fvenc:= sol_tarj->venc
            starj:= sol_tarj->ntarj
         endif
      endif
      if ultvenc<sol_tarj->venc
         ultvenc:= sol_tarj->venc
      endif
      sol_tarj->(dbskip())
      work()
   enddo
   sol_tarj->(dbSetOrder(1))
else
   sol_tarj->(dbSetOrder(3))
   sol_tarj->(cmpreturn(tdni,,3,.f.))
   while sol_Tarj->(!Eof() .and. titular==tdni)
      if sol_tarj->codint==1
         if sol_tarj->fecha >= fechaped
            fechaped:= sol_tarj->fecha
            fvenc:= sol_tarj->venc
            starj:= sol_tarj->ntarj
         endif
      endif
      sol_tarj->(dbskip())
      work()
   enddo
   sol_tarj->(dbSetOrder(1))
endif
Return .t.


************************
Function Cambio_Fecha()
local scr:= saveScreen()
if !n_Login()
   Return
endif
if !Autorizado("SUPER")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
nRecu(10,10,20,70)
cFec:= myDate()
cHora:= time()
@ 11,11 Say "FECHA:" Get cFec valid !empty(cFec)
@ 12,11 Say "HORA.:" Get cHora Picture "99:99:99" valid ValiTime(cHora)
Read
if lastkey()!=27
   cFec1:= str(month(cFec),2)+"/"+str(day(cFec),2)+"/"+str(year(cFec),4)
   run ("date "+cFec1)
   run ("time "+cHora)
   StrFec :=Str(Day(myDate()),2)+' de '+AllTrim(tMes(Month(myDate())))+' de '+Str(year(myDate()),4)+'.'
endif
Restore Screen From Scr
Return

*******************
Function ctrl_Cambios_Tarj()
local scr:= saveScreen()
local fecini:=fecfin:= myDate()
nRecu(10,10,20,70)
@ 11,11 Say "Desde:" Get fecini valid !empty(fecini)
@ 12,11 Say "Hasta:" Get fecfin valid fecfin>=fecini
Read
if lastkey()==27
   restore screen from scr
   return
endif
h:= 1
tarjhist->(ordSetFocus(1))
tarjhist->(dbSeek(dtos(fecini),.t.))
startprn(,1)
while tarjhist->(!eof() .and. fecha<=fecfin)
   if h==1 .or. prow()>60
      if h>1
         eject
      endif
      ? nNegrita("Listado de cambios de tarjetas entre el "+dtoc(fecini)+" y el "+dtoc(fecfin))
      ? Space(40),nNegrita("Hoja Nº "+Str(H,3))
      SetComp(.t.)
      ? " FECHA   HORA  TARJETA ANTERIOR    TARJETA NUEVA   MOTIVO TITULAR  DNI      OBSERVACIONES"
      SetComp(.f.)
      h++
   endif
   SetComp(.t.)
   ? tarjhist->fecha,tarjhist->hora,tarjhist->ntarjvie,tarjhist->ntarjnue,tarjhist->motivo,;
     tarjhist->titular,tarjhist->dni,tarjhist->observ
   SetComp(.f.)
   tarjhist->(dbSkip())
enddo
eject
Endprn()
Restore Screen From Scr
Return
Procedure ABM_Tarjetas()

Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"TARJETA"             ,"V","NTARJ"               ,"@!"                 ,".T.",".T."  ,Nil   })
aAdd(aDatos,{"NOMBRE"              ,"V","NOMCLI(DNI)"         ,"@!"                 ,".T.",".T."  ,Nil   })
aAdd(aDatos,{"DOCUMENTO"           ,"M","DNI"                 ,"99999999"           ,".F.",".T."  ,Nil   })
aAdd(aDatos,{"FECHA;VENCIM."       ,"M","VENC"                ,""                   ,".F.",".T."  ,Nil   })
aAdd(aDatos,{"LIMITE;CRED."        ,"M","LIMCRE"              ,"9999999.99"         ,".F.",".T."  ,Nil   })
aAdd(aDatos,{"LIMITE;COMP."        ,"M","LIMCOM"              ,"9999999.99"         ,".F.",".T."  ,Nil   })
aAdd(aDatos,{"FECHA;ALTA"          ,"M","FECALTA"             ,""                   ,".F.",".T."  ,Nil   })
aAdd(aDatos,{"SOLICITUD"           ,"M","NROSOL"              ,"9999999999"         ,".F.",".T."  ,Nil   })
aAdd(aDatos,{"HISTORICO"           ,"F","'ENTER'"             ,"@!"                 ,"VerHist(DNI)"            ,".T."  ,Nil   })
aAdd(aDatos,{"RECUPERACION"        ,"F","'ENTER'"             ,"@!"                 ,"Recupera(DNI)"           ,".T."  ,Nil   })

aAdd(aIndices,{"DNI:"       ,1,'',.t.,.t.})
aAdd(aIndices,{"TARJETA:"   ,3,'',.t.,.t.})

tarjetas->(abmTabla(,,,,aDatos,2,{|| .f.},aIndices,{|| .f.}))
Return

***************************
* CARGA DE TARJETAS PARA MANDAR A HACER NUEVAS
Function Tar_Nue()
local scr:= saveScreen(),xdni:= 0,xNombre:= Space(28),op,xTitular:= 0
While .t.
   xdni:= 0
   xNombre:= Space(28)
   xTarjeta:= Space(17)
   xTitular:= 0
   xVenc:= ctod('')
   nRecu(10,10,17,70)
   @ 12,12 Say "DNI (0 -> ayuda)..:" color nGetColor(6) get xdni picture "99999999" valid {|| ayucli(@xdni), ctrldni(xdni,.f.), ok:= Carga_Datos(xdni,@xTarjeta,@xNombre,@xVenc,@xTitular) ,ok}
   @ 13,12 Say "TITULAR...........:" color nGetColor(6) get xTitular picture "99999999" when xTitular==0 valid {|| ok:= ayucli(@xtitular), ok:= if(ok,ctrldni(xtitular,.f.),ok), .T.}
   @ 14,12 Say "NOMBRE DEL USUARIO:" color nGetColor(6) get xNombre Picture "@!" valid !Empty(xNombre)
   @ 15,12 Say "TARJETA ..........:" color nGetColor(6) get xTarjeta Picture "@!" valid valinumTarj(xTarjeta,xdni,xTitular)
   @ 16,12 Say "VENCIMIENTO.......:" color nGetColor(6) get xVenc Valid xVenc>myDate()
   read
   if lastkey()==27
      exit
   endif
   if confirm("Confirma operación",{"Si","No"})==1
      plastico->(cmpReturn(Str(xdni,8)+dtos(myDate()-dow(myDate())+2),,2,.t.))
      if plastico->titular==xdni .and. rangos(plastico->fecha,myDate()-dow(myDate())+2,myDate()-dow(myDate())+8)
         //persona ya fue cargada
         if plastico->norden>0
            error("persona ya enviada.")
            loop
         endif
         op:= confirm("persona ya fue enviada",{"Borra","Modifica"})
         if op==0
            loop
         endif
         plastico->(nrLock())
         if op==1
            plastico->(dbDelete())
            plastico->(ndbunlock())
            plastico->(dbCommit())
            Loop
         endif
      else
         plastico->(ndbAppend())
      endif
      replace plastico->fecha   with myDate()
      replace plastico->norden  with 0
      replace plastico->nombre  with xnombre
      replace plastico->tarjeta with xtarjeta
      replace plastico->vto     with xVenc
      replace plastico->titular with xDni
      replace plastico->status  with "N"
      plastico->(ndbunlock())
      plastico->(dbCommit())
   endif
endDo
Restore Screen From Scr
Return

Function RePedido()
Local scr:= SaveScreen()
Local cTarj:= Space(19)
Local nTitu:= 0
Local rn:= 0
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
While .t.
   rn:= 0
   nRecu(5,5,10,70)
   @ 6,6 Say "Titular:" Get nTitu Picture "99999999"
   @ 7,6 Say "Nº Tarjeta:" Get cTarj Picture "99-99-99999999-99"
   Read
   if lastkey()==27
      exit
   endif
   sol_Tarj->(dbSetOrder(3))
   sol_tarj->(dbSeek(nTitu,.f.))
   While sol_tarj->(!Eof() .and. titular==nTitu)
      if alltrim(sol_tarj->ntarj)==alltrim(ctarj) .and. (sol_Tarj->codint==1 .or. sol_Tarj->codint==10)
         rn:= sol_tarj->(recno())
      endif
      sol_Tarj->(dbSkip())
   EndDo
   if rn==0
      Error("Tarjeta no fue pedida","Verifique!!!")
   else
      sol_tarj->(dbGoto(rn))
      af:= sol_tarj->(GETAFIELD2())
      xpos:= sol_tarj->(FIELDPOS("NPROCESO"))
      af[xpos]:= 0
      xpos:= sol_tarj->(FIELDPOS("FECHA"))
      af[xpos]:= myDate()
      xpos:= sol_tarj->(FIELDPOS("VENC"))
      af[xpos]:= lstday(incmonth(sol_tarj->(FIELDGET(xpos)),1))
      sol_Tarj->(PUTAFIELD2(AF,1))
      Error("Proceso Realizado")
   endif
EndDo
Restore Screen From Scr
Return

Function AnulaPedTarj()
Local scr:= SaveScreen()
Local cTarj:= Space(19)
Local nTitu:= 0
Local rn:= 0
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
While .t.
   rn:= 0
   aRecRenov:= {}
   dFecRenov:= ctod("")
   esRenov:= " "
   nRecu(5,5,10,70)
   @ 6,6 Say "Titular:" Get nTitu Picture "99999999"
   @ 7,6 Say "Nº Tarjeta:" Get cTarj Picture "99-99-99999999-99"
   @ 8,6 Say "Es Renovacion:" Get esRenov Picture "!" valid esRenov$"SN"
   @ 9,6 Say "Fecha Renov:" Get dFecRenov valid !empty(dFecRenov) when esRenov=="S"
   Read
   if lastkey()==27
      exit
   endif
   xok:= .t.
   sol_Tarj->(dbSetOrder(3))
   sol_tarj->(dbSeek(nTitu,.f.))
   if esRenov=="S"
      While sol_tarj->(!Eof() .and. titular==nTitu)
         if alltrim(sol_tarj->ntarj)==alltrim(ctarj) .and. sol_tarj->fecha==dFecRenov
            if (sol_Tarj->codint==1 .or. sol_Tarj->codint==10 .or. sol_Tarj->codint==9)
               aAdd(aRecRenov,sol_tarj->(recno()))
            endif
         endif
         sol_Tarj->(dbSkip())
      EndDo
      if len(aRecRenov)==0
         Error("Tarjeta no fue renovada","Verifique!!!")
      else
         if confirm("Confirma Anulacion del Pedido",{"Si","No"})==1
            for rn:= 1 to len(aRecRenov)
               sol_tarj->(dbGoto(aRecRenov[rn]))
               sol_Tarj->(nrlock())
               sol_tarj->(dbDelete())
               sol_tarj->(dbCommit())
               sol_Tarj->(dbunlock())
            endfor
            Error("Proceso Realizado")
         endif
      endif
   else
      While sol_tarj->(!Eof() .and. titular==nTitu)
         if alltrim(sol_tarj->ntarj)==alltrim(ctarj)
            if (sol_Tarj->codint==1 .or. sol_Tarj->codint==10)
               rn:= sol_tarj->(recno())
            else
               xok:= .f.
            endif
         endif
         sol_Tarj->(dbSkip())
      EndDo
      if rn==0
         Error("Tarjeta no fue pedida","Verifique!!!")
      else
         if !xok
            Error("No puede ser anulado el pedido")
         else
            if confirm("Confirma Anulacion del Pedido",{"Si","No"})==1
               sol_tarj->(dbGoto(rn))
               sol_Tarj->(nrlock())
               sol_tarj->(dbDelete())
               sol_tarj->(dbCommit())
               sol_Tarj->(dbunlock())
               Error("Proceso Realizado")
            endif
         endif
      endif
   endif
EndDo
Restore Screen From Scr
Return

Function AutorizaPedidoTarj()
Local scr:= SaveScreen()
Local cTarj:= Space(19)
Local nTitu:= 0
Local rn:= 0
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
While .t.
   rn:= 0
   nfv:= ctod("")
   aRecRenov:= {}
   dFecRenov:= ctod("")
   esRenov:= " "
   nRecu(5,5,10,70)
   @ 6,6 Say "Titular:" Get nTitu Picture "99999999"
   @ 7,6 Say "Nº Tarjeta:" Get cTarj Picture "99-99-99999999-99"
   /*
   @ 8,6 Say "Es Renovacion:" Get esRenov Picture "!" valid esRenov$"SN"
   @ 9,6 Say "Fecha Renov:" Get dFecRenov valid !empty(dFecRenov) when esRenov=="S"
   */
   @ 8,6 Say "Cambio Fecha de Vencimiento:" Get nfv valid nfv >= myDate() .or. empty(nfv)
   Read
   if lastkey()==27
      exit
   endif
   xok:= .t.
   sol_Tarj->(dbSetOrder(3))
   sol_tarj->(dbSeek(nTitu,.f.))
   if esRenov=="S"
      While sol_tarj->(!Eof() .and. titular==nTitu)
         if alltrim(sol_tarj->ntarj)==alltrim(ctarj) .and. sol_tarj->fecha==dFecRenov
            if (sol_Tarj->codint==1 .or. sol_Tarj->codint==10 .or. sol_Tarj->codint==9)
               aAdd(aRecRenov,sol_tarj->(recno()))
            endif
         endif
         sol_Tarj->(dbSkip())
      EndDo
      if len(aRecRenov)==0
         Error("Tarjeta no fue renovada","Verifique!!!")
      else
         if confirm("Confirma Autorizacion de Tarjeta",{"Si","No"})==1
            for rn:= 1 to len(aRecRenov)
               sol_tarj->(dbGoto(aRecRenov[rn]))
               sol_Tarj->(nrlock())
               sol_tarj->autoriza:= n_userid()
               sol_tarj->fecauto:= myDate()
               sol_tarj->(dbCommit())
               sol_Tarj->(dbunlock())
            endfor
            Error("Proceso Realizado")
         endif
      endif
   else
      auxfec:= ctod("")
      While sol_tarj->(!Eof() .and. titular==nTitu)
         if alltrim(sol_tarj->ntarj)==alltrim(ctarj)
            if sol_tarj->nproceso==0 .and. (sol_Tarj->codint==1 .or. sol_Tarj->codint==10)
               if sol_tarj->fecha >= auxfec
                  rn:= sol_tarj->(recno())
                  auxfec:= sol_tarj->fecha
               endif
            endif
         endif
         sol_Tarj->(dbSkip())
      EndDo
      if rn==0
         Error("Tarjeta no fue pedida","Verifique!!!")
      else
         if confirm("Confirma Autorizacion de Tarjeta",{"Si","No"})==1
            sol_tarj->(dbGoto(rn))
            sol_Tarj->(nrlock())
            sol_tarj->autoriza:= n_userid()
            sol_tarj->fecauto:= myDate()
            if !empty(nfv)
               sol_tarj->venc:= lstday(nfv)
            endif
            sol_tarj->(dbCommit())
            sol_Tarj->(dbunlock())
            Error("Proceso Realizado")
         endif
      endif
   endif
EndDo
Restore Screen From Scr
Return


***************
Function LstDisco_Tarj()
local scr:= saveScreen(),scr2
local nFec:= myDate()-dow(myDate())+2,error1:= error2:= .f.,uni,nFec2:= myDate()-dow(myDate())+8
local rr
   error1:=nerror2:= .f.
   Sol_tarj->(dbSetOrder(2))
   Sol_Tarj->(cmpReturn(str(0,10),,2,.t.))
   StartPrn(,1)
   aSol:= {}
   nFec:= ctod('')
   nFec2:= ctod('')
   pRec:= {}
   select sol_tarj
   ii:= 0
   While !Eof() .and. nproceso==0
      dbskip()
      rr:= recno()
      dbSkip(-1)
      if !Deleted()
         if (codint==1 .or. codint==10)
            xcanc:= .f.
            auxobs:= ""
            if CtrlPedirTarj(sol_tarj->titular,@xcanc,sol_tarj->ntarj,@auxobs)
               ii++
               select sol_tarj
               if sol_tarj->adicional<>0
                  xnombre:= mae_cli->(cmpreturn(sol_tarj->adicional,{|| nombre},1,.f.))
               else
                  xnombre:= mae_cli->(cmpreturn(sol_tarj->titular,{|| nombre},1,.f.))
               endif
               ? sinenie(xnombre),strtran(sol_tarj->ntarj,"-"," "),"VTO. "+SubStr(dtoc(sol_tarj->venc),4)
            else
               select sol_tarj
               if sol_tarj->adicional<>0
                  xnombre:= mae_cli->(cmpreturn(sol_tarj->adicional,{|| nombre},1,.f.))
               else
                  xnombre:= mae_cli->(cmpreturn(sol_tarj->titular,{|| nombre},1,.f.))
               endif
               ? sinenie(xnombre),strtran(sol_tarj->ntarj,"-"," "),"VTO. "+SubStr(dtoc(sol_tarj->venc),4),if(xcanc,"Abo","Pend")
               if !empty(auxobs)
                  ? "   Obs:",auxobs
               endif
            endif
         endif
      endif
      dbgoto(rr)
   EndDo
   Eject
   EndPrn()
Return


Function bloqtarj()
local xobs:= ""
local rta:= ""
local xtitular:= 0
if !n_Login()
   Return
endif
if !(Autorizado("SUPER"))
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
while .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "DNI:" Get xTitular Picture "99999999" valid mae_cli->(cmpreturn(xtitular,,1,.f.))
   read
   if lastkey()==27
      exit
   endif
   tarbloq->(dbsetorder(1))
   if tarbloq->(dbseek(xtitular,.f.,.t.))
      do case
      case tarbloq->status=="B"
         xobs:= n_whoami(tarbloq->userid)
         rta:= "B"
      case tarbloq->status=="D"
         rta:= "D"
      case tarbloq->status=="A"
         if tarbloq->fecha+7>=mydate()
            rta:= "A"
            xobs:= n_whoami(tarbloq->userid)
	 else
	    rta:= "D"
	 endif
      endcase
   else
      rta:= "D"
   endif
   do case
   case rta=="B"
      //bloqueada 
      xop:= confirm("Tarjeta ya bloqueada por "+xobs,{"Ok","Desbloquear","Autorizar 7 dias"})
      if xop==2 .or. xop==3
         tarbloq->(ndbappend())
         tarbloq->titular:= xtitular
         if xop==2 
            tarbloq->status := "D"
	 else
            tarbloq->status := "A"
	 endif
         tarbloq->fecha := mydate()
         tarbloq->hora := time()
         tarbloq->userid := n_userid()
         tarbloq->(dbunlock())
         tarbloq->(dbcommit())
      endif    
   case rta=="D"
      xop:= confirm("Tarjeta sin bloquear",{"Ok","Bloquear","Autorizar 7 dias"})
      if xop==2 .or. xop==3
         tarbloq->(ndbappend())
         tarbloq->titular:= xtitular
         if xop==2 
            tarbloq->status := "B"
	 else
            tarbloq->status := "A"
	 endif
         tarbloq->fecha := mydate()
         tarbloq->hora := time()
         tarbloq->userid := n_userid()
         tarbloq->(dbunlock())
         tarbloq->(dbcommit())
      endif    
   case rta=="A"
      xop:= confirm("Tarjeta autorizada",{"Ok","Bloquear","Desbloquear"})
      if xop==2 .or. xop==3
         tarbloq->(ndbappend())
         tarbloq->titular:= xtitular
         if xop==2 
            tarbloq->status := "B"
	 else
            tarbloq->status := "D"
	 endif
         tarbloq->fecha := mydate()
         tarbloq->hora := time()
         tarbloq->userid := n_userid()
         tarbloq->(dbunlock())
         tarbloq->(dbcommit())
      endif    
   endcase
enddo
Return 

Function pedbloqueado(xtitular,xobs,_autoriza)
local rta:= .f.
_autoriza:= .f.
xobs:= ""
tarbloq->(dbsetorder(1))
if tarbloq->(dbseek(xtitular,.f.,.t.))
   do case
   case tarbloq->status=="B"
      xobs:= n_whoami(tarbloq->userid)
      rta:= .t.
   case tarbloq->status=="D"
      rta:= .f.
   case tarbloq->status=="A"
      if tarbloq->fecha+7>=mydate()
    	 //autorizado
	 _autoriza:= .t.
      endif
      rta:= .f.
   endcase
else
   rta:= .f.
endif
return rta

Function CtrlPedirTarj(xtitular,cancelar,xtarj,obsaux,xautoriza)
//controlar el seven
local xseven
local xok
local xlegal
local xatra
local xpagos
local xpago2
local xcant
LOCAL aDisp
LOCAL xexcedido:= .f.
local xobs:= ""
obsAux:= ""

ifnil(@xautoriza,sol_tarj->autoriza)

if sol_anu->(cmpreturn(sol_tarj->nsolic,,1,.f.))
   obsAux:= "SOLICITUD ANULADA"
   cancelar:= .t.
   return .f.
endif

_autoriza:= .f.

if !empty(xautoriza)
   obsAux:= "PLASTICO AUTORIZADO"
   xobs:= ""
   if pedbloqueado(xtitular,@xobs,@_autoriza)
      obsaux+= "-PEDIDO BLOQUEADO POR "+xobs
      return .f.
   else     
      return .t.
   endif
endif

cancelar:= .f.

xsexo:= ""
sevdni:= val(rdni(xtitular,@xsexo))
xok:= .f.
//controlo creditos
//primero veo si tiene credito o tarjeta en facil
clifacil:= .f.
if tarjetas->(cmpreturn(xtitular,,2,.f.))
   clifacil:= .t.
else
   mae_cred->(dbSetOrder(1))
   mae_Cred->(cmpreturn(xtitular,,1,.f.))
   while mae_Cred->(!eof() .and. CODSOLIC==xtitular)
      if mae_cred->propio$" S" .and. empty(mae_cred->codgara)
         clifacil:= .t.
         exit
      endif
      mae_cred->(dbskip())
   enddo
endif

xlegal:= .f.
xatra:= .f.
xpago2:= .f.
xcant:= 0
xcantf:= 0
if !clifacil .and. bcaj_tar->(dbSeek(xtitular,.f.))
   xlegal:= .t.
   obsAux+= "-BLUE CARD EN LEGALES"
   if !str(bcaj_tar->abogado,1)$"045"
      obsAux+= "-EN ABOGADO"
      cancelar:= .t.
   endif
endif
if caj_tarj->(dbSeek(xtitular,.f.))
   xlegal:= .t.
   obsAux+= "-FACIL CARD EN LEGALES"
   if !str(caj_tarj->abogado,1)$"045"
      obsAux+= "-EN ABOGADO"
      cancelar:= .t.
   endif
endif
if !xlegal
   mae_cred->(dbSetOrder(1))
   mae_Cred->(cmpreturn(xtitular,,1,.f.))
   while mae_Cred->(!eof() .and. CODSOLIC==xtitular)
      if en_ajc(mae_cred->codop,mae_cred->nrocred)
         if clifacil
            if mae_cred->propio$" S"
               xxoo:= .t.
            else
               xxoo:= .f.
            endif
         else
            xxoo:= .t.
         endif
         if xxoo
            obsAux+= "-"+alltrim(mae_cred->codop)+"/"+Alltrim(str(mae_cred->nrocred))+" EN LEGALES"
            xlegal:= .t.
            if !str(caj_cred->abogado,1)$"045"
               obsAux+= "-EN ABOGADO"
               cancelar:= .t.
            endif
         endif
      else
         if mae_cred->propio$" S"
            if GetMora()>0
               obsAux+= "-"+alltrim(mae_cred->codop)+"/"+Alltrim(str(mae_cred->nrocred))+" EN MORA"
               xatra:= .t.
               exit
            endif
            if PrimCuotAdeu()>1
               xpago2:= .t.
	    else
	       if fstday(mae_cred->fecvto)==ctod("01/12/2005")
	          xpago2:= .t.
		  //si la cuota es de dic de 2005 hago de cuenta que ya me pago la primer cuota
	       endif
            endif
            xcant++
         else
            xcantf++
         endif
      endif
      mae_cred->(dbSkip())
   enddo
   mae_cred->(dbSetOrder(2))
   mae_Cred->(cmpreturn(xtitular,,1,.f.))
   while mae_Cred->(!eof() .and. CODGARA==xtitular)
      if en_ajc(mae_cred->codop,mae_cred->nrocred)
         if clifacil
            if mae_cred->propio$" S"
               xxoo:= .t.
            else
               xxoo:= .f.
            endif
         else
            xxoo:= .t.
         endif
         if xxoo
            obsAux+= "-"+alltrim(mae_cred->codop)+"/"+Alltrim(str(mae_cred->nrocred))+" EN LEGALES"
            xlegal:= .t.
            if !str(caj_cred->abogado,1)$"045"
               obsAux+= "-EN ABOGADO"
               cancelar:= .t.
            endif
         endif
      else
         if mae_cred->propio$" S"
            if GetMora()>0
               obsAux+= "-"+alltrim(mae_cred->codop)+"/"+Alltrim(str(mae_cred->nrocred))+" EN MORA"
               xatra:= .t.
               exit
            endif
            if PrimCuotAdeu()>1
               xpago2:= .t.
	    else
	       if fstday(mae_cred->fecvto)==ctod("01/12/2005")
	          xpago2:= .t.
		  //si la cuota es de dic de 2005 hago de cuenta que ya me pago la primer cuota
	       endif
            endif
            xcant++
         else
            xcantf++
         endif
      endif
      mae_cred->(dbSkip())
   enddo
endif
if !xpago2
   //ver si pago la tarjeta hasta un 50%
   //o si el titular ya tiene una tarjeta definitiva
   if (tarjetas->(cmpreturn(xtitular,,1,.f.)) .and. !"PR"$tarjetas->ntarj)
      xpago2:= .t.
   else
      liquida->(dbsetorder(2))
      if liquida->(dbSeek(str(xtitular,8),.f.,.t.))
         if liquida->sald_act>0
            xpagos:= 0
            cta_tarj->(dbsetorder(1))
   	    cta_tarj->(dbseek(str(xtitular,8)+dtos(liquida->feccierre+1),.t.))
	    while cta_tarj->(!eof() .and. titular==xtitular)
	       if cta_tarj->codint==2
	          xpagos+= cta_tarj->(haber-debe)
	       endif
	       cta_tarj->(dbskip())
	    enddo
	    if xpagos > liquida->sald_act // /2
	       xpago2:= .t.
            endif	
         endif	
      endif	
   endif
endif
//ver si no esta excedido
aDisp:= CredDispo(xtitular)
IF aDisp[1]<0 .OR. aDisp[2]<0
   obsAux+= "-EXCEDIDO"
   xexcedido:= .t.
ENDIF
if xlegal .or. xatra .OR. xexcedido
   xok:= .f.
else
   if xcant==0
      xok:= .t.
   else
      if xcant>1
         xok:= .t.
      else
         if xcantf>0
            xok:= .t.
         else
            xok:= xpago2 .or. left(xtarj,2)=="25"
            if !xok
               if !xpago2
                  obsAux+= "-NO PAGO LA PRIMER CUOTA DEL CREDITO"
               endif
            endif
         endif
      endif
   endif
endif
if xok
   cantseven:= iSeven(sevdni,xsexo,,.t.,30)
   if cantseven[1]<0
      xseven:= 99
      obsAux+= "-ERROR EN SEVEN"
   else
      xseven:= cantseven[1]+cantseven[2]
      if xseven>1
         obsAux+= "-PENDIENTE POR SEVEN"
      endif
   endif
   if xseven>1
      xok:= .f.
   endif
endif
_autoriza:= .f.
xobs:= ""
if pedbloqueado(xtitular,@xobs,@_autoriza)
   obsaux+= "-PEDIDO BLOQUEADO POR "+xobs
   xok:= .f.
endif
if _autoriza
    obsaux+= "-AUTORIZADO 7 DIAS"
    xok:= .t.
endif

return xok

Function xTitSP(h)
if h==1 .or. prow()>60
   if h>1
      eject
   endif
   ? nExpande(empresa)
   ? nNegrita("FECHA "+DtoC(myDate())+"                     Hoja "+Str(h,3))
   setcomp(.t.)
   ?
   ? "ORDEN      NOMBRE                       TARJETA      VTO   Nº SOLIC. FECHA"
   ?
   setcomp(.f.)
   h++
endif
return

****************
Procedure Lst_SolPend()
local scr:= saveScreen(),scr2
local nFec:= myDate()-dow(myDate())+2,error1:= error2:= .f.,uni,nFec2:= myDate()-dow(myDate())+8
local aPend:= {}
local rr
local aAnula:= {}
if !n_Login()
   Return
endif
if !(Autorizado("SUPER") .or. n_WhoAmi()=="JORGE"  .or. n_WhoAmi()=="AUGUSTO")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
While .t.
   StartPrn(,1)
   error1:=nerror2:= .f.
   xProce:= 0
   Sol_tarj->(dbSetOrder(2))
   Sol_Tarj->(cmpReturn(str(xProce,10),,2,.t.))
   if xProce>0
      numproc:= xProce
   else
      numproc:= nil
   endif
   Save Screen to scr2
   aSol:= {}
   nFec:= ctod('')
   nFec2:= ctod('')
   pRec:= {}
   select sol_tarj
   ii:= 0
   While !Eof() .and. nproceso==xProce
      dbskip()
      rr:= recno()
      dbSkip(-1)
      if !Deleted()
         if (codint==1 .or. codint==10)
            select sol_tarj
            xcanc:= .f.
            xobs:= ""
            if CtrlPedirTarj(sol_tarj->titular,@xcanc,sol_tarj->ntarj,@xobs)
               ii++
               aAdd(aSol,sol_tarj->(recno()))
               xxok:= .t.
            else
               xxok:= .f.
               if xcanc
                  if !("SOLICITUD ANULADA"$xobs .or. "EN ABOGADO"$xobs)
                     //anular el pedido de tarjeta
                     aAdd(aAnula,{sol_tarj->(recno()),xobs})
                  endif
               else
                  //listar como pedido pendiente.
                  aAdd(aPend,{sol_tarj->(recno()),xobs})
               endif
            endif
            select sol_tarj
         endif
      endif
      dbgoto(rr)
      work()
   EndDo
   h:= 1
   xTitSP(@h)
   ?
   ? "Listado de Pendientes en Condiciones de ser entregadas"
   ? "------------------------------------------------------"
   For p:= 1 to len(aSol)
      sol_tarj->(dbGoto(aSol[p]))
      xTitSP(@h)
      xxd:= sol_tarj->titular
      if !empty(sol_tarj->adicional) .and. sol_tarj->adicional<>sol_tarj->titular
         xxd:= sol_tarj->adicional
      endif	
      setcomp(.t.)
      ? space(4),left(mae_cli->(cmpreturn(xxd,{|| nombre},1,.f.)),28),left(sol_tarj->ntarj,17),SubStr(dtoc(sol_tarj->venc),4),sol_tarj->nsolic,sol_tarj->fecha
      clinuevo:= .t.
      if tarjetas->(cmpreturn(xxd,,2,.f.))
         ?? " T.Act."
	 clinuevo:= .f.
      else
         mae_cred->(dbsetorder(1))
	 mae_cred->(dbseek(sol_tarj->titular,.f.))
	 while mae_cred->(!eof() .and. codsolic==sol_tarj->titular)
	    if mae_cred->fecalta<ctod("01/06/2007")
	       clinuevo:= .f.
	       exit
	    endif
	    mae_cred->(dbskip())
	 enddo	 
	 if clinuevo
            mae_cred->(dbsetorder(2))
   	    mae_cred->(dbseek(sol_tarj->titular,.f.))
	    while mae_cred->(!eof() .and. codgara==sol_tarj->titular)
	       if mae_cred->fecalta<ctod("01/06/2007")
	          clinuevo:= .f.
	          exit
	       endif
	       mae_cred->(dbskip())
	    enddo	 
            mae_cred->(dbsetorder(1))
	 endif    
      endif
      if clinuevo
         ?? " Cliente Nuevo"
      else
         ?? " Cliente Viejo"
      endif
      setcomp(.f.)

   endfor
   ?
   xTitSP(@h)
   ?
   ? "Listado de Pendientes"
   ? "---------------------"
   For p:= 1 to len(aPend)
      sol_tarj->(dbGoto(aPend[p,1]))
      xTitSP(@h)
      xxd:= sol_tarj->titular
      if !empty(sol_tarj->adicional) .and. sol_tarj->adicional<>sol_tarj->titular
         xxd:= sol_tarj->adicional
      endif	
      setcomp(.t.)
      ? space(4),left(mae_cli->(cmpreturn(xxd,{|| nombre},1,.f.)),28),left(sol_tarj->ntarj,17),SubStr(dtoc(sol_tarj->venc),4),sol_tarj->nsolic,sol_tarj->fecha
      clinuevo:= .t.
      if tarjetas->(cmpreturn(xxd,,2,.f.))
         ?? " T.Act."
	 clinuevo:= .f.
      else
         mae_cred->(dbsetorder(1))
	 mae_cred->(dbseek(sol_tarj->titular,.f.))
	 while mae_cred->(!eof() .and. codsolic==sol_tarj->titular)
	    if mae_cred->fecalta<ctod("01/06/2007")
	       clinuevo:= .f.
	       exit
	    endif
	    mae_cred->(dbskip())
	 enddo	 
	 if clinuevo
            mae_cred->(dbsetorder(2))
   	    mae_cred->(dbseek(sol_tarj->titular,.f.))
	    while mae_cred->(!eof() .and. codgara==sol_tarj->titular)
	       if mae_cred->fecalta<ctod("01/06/2007")
	          clinuevo:= .f.
	          exit
	       endif
	       mae_cred->(dbskip())
	    enddo	 
            mae_cred->(dbsetorder(1))
	 endif    
      endif
      if clinuevo
         ?? " Cliente Nuevo"
      else
         ?? " Cliente Viejo"
      endif
      ? space(4),"+->",aPend[p,2]
      setcomp(.f.)
   endfor
   ?
   xTitSP(@h)
   ?
   ? "Listado para anular por estar en legales"
   ? "----------------------------------------"
   For p:= 1 to len(aAnula)
      sol_tarj->(dbGoto(aAnula[p,1]))
      xTitSP(@h)
      xxd:= sol_tarj->titular
      if !empty(sol_tarj->adicional) .and. sol_tarj->adicional<>sol_tarj->titular
         xxd:= sol_tarj->adicional
      endif	
      setcomp(.t.)
      ? space(4),left(mae_cli->(cmpreturn(xxd,{|| nombre},1,.f.)),28),left(sol_tarj->ntarj,17),SubStr(dtoc(sol_tarj->venc),4),sol_tarj->nsolic,sol_tarj->fecha
      if tarjetas->(cmpreturn(xxd,,2,.f.))
         ?? " T.Act."
      endif
      ? space(4),"+->",aAnula[p,2]
      setcomp(.f.)
   endfor
   Eject
   EndPrn()
   Restore Screen from scr2
   exit
enddo
Return

***************
Function Disco_Tarj()
local scr:= saveScreen(),scr2
local nFec:= myDate()-dow(myDate())+2,error1:= error2:= .f.,uni,nFec2:= myDate()-dow(myDate())+8
local aPend:= {}
local rr
local aAnula:= {}
if !n_Login()
   Return
endif
if !(Autorizado("SUPER") .or. n_WhoAmi()=="JORGE" .or. n_WhoAmi()=="AUGUSTO")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
While .t.
   error1:=nerror2:= .f.
   xProce:= 0
   xO1:= xO2:= 0
   uni:= "A"
   xMail:= space(50)
   nRecu(10,10,16,70)
   @ 11,11 Say "[M]ail [D]isquete [A]mbos:" Get uni Picture "!" valid uni$"MDA"
   @ 12,11 Say "Proceso Nº:" Get xProce Picture "99999" valid xProce>=0
   @ 13,11 Say "Orden Desde:" Get xO1 Picture "9999" valid xO1 > 0 when xProce>0
   @ 14,11 Say "      Hasta:" Get xO2 Picture "9999" valid xO2 >= xO1 when xProce>0
   @ 15,11 Say "Enviar por mail:" Get xMail when uni$"MA"
   Read
   if lastkey()==27
      exit
   endif
   Sol_tarj->(dbSetOrder(2))
   Sol_Tarj->(cmpReturn(str(xProce,10),,2,.t.))
   if xProce>0
      numproc:= xProce
   else
      numproc:= nil
   endif
   Save Screen to scr2
   ErrorZ("COPIANDO DATOS")
   Set Console Off
   Set Print On
   Set Print To ("tarjetas.txt")
   aSol:= {}
   nFec:= ctod('')
   nFec2:= ctod('')
   pRec:= {}
   select sol_tarj
   ii:= 0
   While !Eof() .and. nproceso==xProce
      dbskip()
      rr:= recno()
      dbSkip(-1)
      if !Deleted()
         if (codint==1 .or. codint==10)
            if numproc==nil
               numproc:= ActRecurso(40)
            endif
            select sol_tarj
            if xproce==0
               xcanc:= .f.
               xobs:= ""
               if CtrlPedirTarj(sol_tarj->titular,@xcanc,sol_tarj->ntarj,@xobs)
                  if sol_tarj->adicional<>0
		     xdoc:= sol_tarj->adicional
                     xnombre:= mae_cli->(cmpreturn(sol_tarj->adicional,{|| nombre},1,.f.))
                  else
		     xdoc:= sol_tarj->titular
                     xnombre:= mae_cli->(cmpreturn(sol_tarj->titular,{|| nombre},1,.f.))
                  endif
		  if confirm("Pedir Tarjeta: "+str(xdoc,8)+" "+alltrim(xnombre),{"Si","No"})==1
                    ii++
                    nrlock()
                    replace nproceso with numproc
                    select plastico
                    ndbAppend()
                    aAdd(pRec,recno())
                    aAdd(aSol,sol_tarj->nsolic)
                    replace plastico->nproceso with numproc
                    replace plastico->fecha   with myDate()
                    replace plastico->norden  with ii
                    if sol_tarj->adicional<>0
                     replace plastico->titular with sol_tarj->adicional
                     xnombre:= mae_cli->(cmpreturn(sol_tarj->adicional,{|| nombre},1,.f.))
                    else
                     replace plastico->titular with sol_tarj->titular
                     xnombre:= mae_cli->(cmpreturn(sol_tarj->titular,{|| nombre},1,.f.))
                    endif
                    replace plastico->nombre  with xnombre
                    replace plastico->tarjeta with strtran(sol_tarj->ntarj,"-"," ")
                    replace plastico->vto     with sol_tarj->venc
                    replace plastico->status  with "N"
                    xxok:= .t.
		  else
		    xxok:= .f.
		  endif
               else
                  xxok:= .f.
                  /*
                  if xcanc
                     //anular el pedido de tarjeta
                     aAdd(aAnula,sol_tarj->(recno()))
                  else
                     //listar como pedido pendiente.
                     aAdd(aPend,sol_tarj->(recno()))
                  endif
                  */
               endif
            else
               xxok:= .f.
               select plastico
               set order to 2 // STR(TITULAR)+DTOS(FECHA)
               if sol_tarj->adicional<>0
                  xdni:= sol_tarj->adicional
               else
                  xdni:= sol_tarj->titular
               endif
               dbSeek(str(xdni,8),.f.)
               while !Eof() .and. titular==xdni
                  if nproceso==xproce
                     if norden>=xO1 .and. norden<=xO2
                        aAdd(pRec,recno())
                        aAdd(aSol,sol_tarj->nsolic)
                        xxok:= .t.
                        ii:= norden
                     endif
                     exit
                  endif
                  dbSkip()
               enddo
            endif
            if xxok
               qQout(strTran(Str(ii,6),' ','0')+' '+sinenie(nombre)+' '+tarjeta+" VTO. "+SubStr(dtoc(vto),4)+"F"+chr(13))
               Qout("")
               //?? strTran(Str(ii,6),' ','0'),sinenie(nombre),tarjeta,"VTO. "+SubStr(dtoc(vto),4)+"F"
               //?
            endif
            if xproce==0
               if xxok
                  ndbunlock()
                  dbCommit()
                  select sol_tarj
                  rrr:= recno()
                  _solic     := sol_tarj->nsolic
                  _titular   := sol_tarj->titular
                  _adicional := sol_tarj->adicional
                  _tarjeta   := sol_tarj->ntarj
                  _venc      := sol_tarj->venc
                  sol_tarj->(ndbAppend())
                  sol_tarj->nproceso := numproc
                  sol_tarj->nsolic:= _solic
                  sol_tarj->titular:= _titular
                  sol_tarj->adicional:= _adicional
                  sol_tarj->fecha:= myDate()
                  sol_tarj->codint:= 2
                  sol_tarj->ntarj:= _tarjeta
                  sol_tarj->venc:= lstday(_venc)
                  sol_tarj->userid:= n_userid()
               endif
            else
               select sol_tarj
            endif
         endif
      endif
      dbgoto(rr)
   EndDo
   Set Print To
   Set Print off
   Set Console On
   if len(prec)==0
      error("NO HAY PLASTICOS SIN PROCESAR")
      exit
   endif
   if uni$"DA"
      mntfloppy(.t.)
      copy file /datos/sistema/tarjetas.txt to /srv/floppy/tarjetas.txt
   endif
   h:= 1
   StartPrn(.f.,1)
   select plastico
   for p:= 1 to len(prec)
       dbgoto(prec[p])
       xtitulo(@h,numproc,1)
       ? norden,sinenie(nombre),tarjeta,"VTO. "+SubStr(dtoc(vto),4)
   Endfor
   xTitulo(@h,numproc,1)
   if uni$"DA"
      aDir:= Directory("/srv/floppy/tarjetas.txt")
      ?
      ? "Nota: este listado corresponde al archivo TARJETAS.TXT"
      ? "Bytes del archivo:",Str(aDir[1,2],10)
      ? "Fecha del archivo:",aDir[1,3]
      ? "Hora  del archivo:",aDir[1,4]
   endif
   Eject
   EndPrn(1,.f.)
   h:= 1
   StartPrn(.f.,1)
   select plastico
   for p:= 1 to len(prec)
       dbgoto(prec[p])
       xtitulo(@h,numproc,2)
       setcomp(.t.)
       ? norden,titular,nombre,tarjeta,"VTO. "+SubStr(dtoc(vto),4),allTrim(str(aSol[p]))
       if tienewav(titular) //es el dni del titular o del adicional
          ?? " *"
       endif
       setcomp(.f.)
   Endfor
   xTitulo(@h,numproc,2)
   if uni$"DA"
      aDir:= Directory("/srv/floppy/tarjetas.txt")
      ?
      ? "Nota: este listado corresponde al archivo TARJETAS.TXT"
      ? "Bytes del archivo:",Str(aDir[1,2],10)
      ? "Fecha del archivo:",aDir[1,3]
      ? "Hora  del archivo:",aDir[1,4]
   endif
   eject
   if uni$"DA"
      mntfloppy(.t.)
   endif
   /*
   h:= 1
   xtitulo(@h,numproc,2)
   ?
   ? "Listado de Pendientes"
   ? "---------------------"
   For p:= 1 to len(aPend)
      sol_tarj->(dbGoto(aPend[p]))
      xtitulo(@h,numproc,2)
      ? space(6),left(mae_cli->(cmpreturn(sol_tarj->titular,{|| nombre},1,.f.)),28),left(sol_tarj->ntarj,17),"VTO. "+SubStr(dtoc(sol_tarj->venc),4),sol_tarj->nsolic
   endfor
   xtitulo(@h,numproc,2)
   ?
   ? "Listado para anular por estar en legales"
   ? "----------------------------------------"
   For p:= 1 to len(aAnula)
      sol_tarj->(dbGoto(aAnula[p]))
      xtitulo(@h,numproc,2)
      ? space(6),left(mae_cli->(cmpreturn(sol_tarj->titular,{|| nombre},1,.f.)),28),left(sol_tarj->ntarj,17),"VTO. "+SubStr(dtoc(sol_tarj->venc),4),sol_tarj->nsolic
   endfor
   Eject
   */
   EndPrn(1,.f.)
   if !empty(xMail)
      if confirm("Enviar archivo en formato:",{"Texto","Zip"})==2
         __run('zip /datos/sistema/tarjetas.zip /datos/sistema/tarjetas.txt')
         __run(_mail+' -compose to='+alltrim(xMail)+',subject=Plasticos Facil S.A.,body=ver archivo adjunto,attachment=file:///datos/sistema/tarjetas.zip')
      else
         __run(_mail+' -compose to='+alltrim(xMail)+',subject=Plasticos Facil S.A.,body=ver archivo adjunto,attachment=file:///datos/sistema/tarjetas.txt')
      endif
   endif
   Restore Screen from scr2
enddo
Return

Function sinenie(x)
x:= strtran(x,"¥","n")
x:= strtran(x,"¤","n")
x:= strtran(x,"ñ","n")
return strtran(x,"š","U")

Function xTitulo(h,np,modo)
if h==1 .or. prow()>60
   if h>1
      eject
   endif
   ? nExpande(empresa)
   ? nNegrita("PROCESO N§ "+alltrim(str(np,10,2)))
   ? nNegrita("FECHA "+DtoC(myDate())+"                     Hoja "+Str(h,3))
   ?
   if modo==1
      ? "ORDEN      NOMBRE                       TARJETA           VTO"
   else
      ? nNegrita("Copia de Control.")
      ? "ORDEN      NOMBRE                       TARJETA           VTO   Nº SOLIC."
   endif
   ?
   h++
endif
return

***************
Function Listado_Tarj()
local scr:= saveScreen(),scr2
local nFec:= myDate()-dow(myDate())+2,error1:= error2:= .f.,uni,nFec2:= myDate()-dow(myDate())+8
While .t.
   error1:=nerror2:= .f.
   nRecu(10,10,14,70)
   @ 11,11 Say "Fecha desde:" Get nFec Valid !Empty(nFec)
   @ 12,11 Say "Fecha hasta:" Get nFec2 Valid nFec2>=nFec
   Read
   if lastkey()==27
      exit
   endif
   Plastico->(cmpReturn(dtos(nfec),,1,.t.))
   if Plastico->fecha>nfec2
      error("PERIODO SIN DATOS","VERIFIQUE!!!")
      Loop
   endif
   h:= 1
   StartPrn(,1)
   Plastico->(cmpReturn(dtos(nfec),,1,.T.))
   While Plastico->(!Eof() .and. fecha<=nfec2)
      if !Plastico->(Deleted())
         ? plastico->nombre,plastico->tarjeta,"VTO. "+SubStr(dtoc(plastico->vto),4)
      endif
      skip
   EndDo
   Eject
   EndPrn()
   Restore Screen from scr2
enddo
Return

Procedure LstTActxFec()
local scr:= saveScreen()
xFec1:= xFec2:= myDate()
While .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "Fecha desde:" get xfec1 valid !Empty(xFec1)
   @ 7,6 Say "Fecha hasta:" get xfec2 valid xFec2>=xFec1
   Read
   if lastkey()==27
      exit
   endif
   startprn(,1)
   h:= 1
   aj_Tarj->(dbSetOrder(1))
   cta_Tarj->(dbSetOrder(1))
   select tarjetas

   ntxaux:= getnomdbfaux("TAR",".NTX")
   auxi:= "'"+dtos(xFec1)+"'"
   auxi2:= "'"+dtos(xFec2)+"'"
   index on Str(NroSol)+NTarj to (ntxaux) for dtos(fecalta)>=&auxi. .and. dtos(fecalta)<=&auxi2. .and. dni==titular
   dbgotop()
   While !Eof()
      xok:= .t.
      if cta_Tarj->(dbSeek(str(tarjetas->titular),.f.))
         While cta_Tarj->(!Eof() .and. titular==tarjetas->titular)
            if Cta_Tarj->CodInt==2 .or. Cta_Tarj->CodInt==10 // pagos y Cartas
               xok:= .f.
               exit
            endif
            cta_tarj->(dbSkip())
         enddo
         if xok
            if aj_Tarj->(dbSeek(str(tarjetas->titular),.f.))
               While aj_Tarj->(!Eof() .and. titular==tarjetas->titular)
                  if aj_Tarj->CodInt==2
                     xok:= .f.
                     exit
                  endif
                  aj_tarj->(dbSkip())
               enddo
            endif
         endif
      endif
      if xok
         if h==1 .or. prow()>60
            if h>1
               eject
            endif
            ? nExpande(empresa)
            ? "Listado de Tarjetas Activadas",myDate(),"       Hoja Nº",str(h++,3)
            ? "Periodo:",xFec1,xFec2
            ? "Sin pagos registrados"
            setComp(.t.)
            ? "Fecha    Solicitud     Plastico       Cliente                                    Telefono  Abogado"
            setComp(.f.)
         endif
         xdni:= dni
         mae_cli->(cmpreturn(xdni,,1,.f.))
         xnombre:= mae_cli->nombre
         setComp(.t.)
         ? fecalta,nrosol,ntarj,xnombre,mae_cli->telefono,str(mae_cli->codpost,5),getbarrio(mae_cli->barrio)
         if en_ajt(titular,,tarjetas->ntarj)
            ?? "",abogado->(cmpReturn(caj_tarj->abogado,{|| nombre},1,.f.))
         endif
         setComp(.f.)
      endif
      dbskip()
   EndDo
   tarjetas->(nuse())
   fErase(ntxaux)
   eject
   endprn()
enddo
restore Screen from scr
Return

Procedure LstTarjAct()
local scr:= saveScreen()
Local xop
xop:= confirm("Listado de Tarjetas Activadas",{"Activos","Ext.Jud.","Legales."})
if xop>0

   startprn(,1)
   h:= 1
   select tarjetas
   ntxaux:= getnomdbfaux("TAR",".NTX")
   index on Str(NroSol)+NTarj to (ntxaux)
   dbgotop()
   While !Eof()
      if en_ajt(tarjetas->titular)
         if str(caj_tarj->abogado,1)$"0456" .or. caj_tarj->abogado==30
            xstatus:= 2
         else
            xstatus:= 3
         endif
      else
         xstatus:= 1
      endif
      if xop==xstatus
         if h==1 .or. prow()>60
            if h>1
               eject
            endif
            ? nExpande(empresa)
            do case
            case xop==1
               ? "Tarjetas en Activos"
            case xop==2
               ? "Tarjetas en Ex.Jud"
            case xop==3
               ? "Tarjetas en Legales"
            endcase
            ? "Listado de Tarjetas Activadas",myDate(),"       Hoja Nº",str(h++,3)
            ? "Solicitud  Plastico       Cliente                                 DNI"
         endif
         xdni:= dni
         mae_cli->(cmpreturn(xdni,,1,.f.))
         xnombre:= mae_cli->nombre
         ? nrosol,ntarj,xnombre
         setComp(.t.)
         ?? "",xdni
         setComp(.f.)
      endif
      dbskip()
   EndDo
   tarjetas->(nuse())
   fErase(ntxaux)
   eject
   endprn()
endif
restore Screen from scr
Return


Procedure LstTarSinAct()
local scr:= saveScreen()
Local xop
xop:= confirm("Listado de Tarjetas Sin Activar",{"Si","No","-1","En Legales"})
if xop==1 .or. xop>=3
   tarjhist->(dbSetOrder(3))
   select plastico
   ntxaux:= getnomdbfaux("PL",".NTX")
   index on tarjeta+dtos(lstday(vto)) to (ntxaux)
   aux:= " 3^ 6^"
   aReng:= {}
   startprn(,1)
   select sol_tarj
   dbSetOrder(1) //STR(NSOLIC)+NTARJ+DTOS(VENC)+STR(CODINT)+DTOS(FECHA)
   do case
   case xop==1
      set filter to nsolic>0
   case xop==3
      set filter to nsolic==-1
   case xop==4
      set filter to nsolic>0
   endcase
   dbgotop()
   While !Eof()
      xsolic:= nsolic
      xtitular:= titular
      xadicional:= adicional
      xtarj:= ntarj
      xvenc:= venc
      xrec:= recno()
      xcodint:= codint
      xultfec:= ctod('')
      While !Eof() .and. xsolic==nsolic .and. xtarj==ntarj .and. xvenc==venc
         if xrec<recno()
            xrec:= recno()
            xcodint:= codint
            xultfec:= fecha
         endif
         dbskip()
      enddo
      if Str(xcodint,2)$aux
         //ver que la tarjeta no este activada
         xerror:= .f.
         if val(right(alltrim(xtarj),2))>1
            xdni:= xadicional
            if xadicional==0 .or. xadicional==xtitular
               xerror:= .t.
               plastico->(dbSeek(strtran(alltrim(xtarj),"-"," "),.f.,.t.))
               xdni:= plastico->titular
            endif
         else
            xdni:= xtitular
         endif
         xprint:= .f.
         xtarjacti:= .f.
         if tarjetas->(cmpreturn(xdni,,1,.f.))
            anro1:= val(substr(tarjetas->ntarj,16,2))
            anro2:= val(substr(xtarj,16,2))
            if anro1==anro2
               xnro1:= val(substr(tarjetas->ntarj,4,2))
               xnro2:= val(substr(xtarj,4,2))
               do case
               case xnro1==xnro2
                  if fstday(tarjetas->venc)==fstday(xvenc)
                     //ver si la fecha de alta es menor que la fecha de la devol
                     //o recep
                     if tarjhist->(dbSeek(tarjetas->ntarj,.f.,.t.))
                        auxfec:= tarjhist->fecha
                     else
                        auxfec:= tarjetas->fecalta
                     endif
                     if auxfec>=xultfec
                        xtarjacti:= .t.
                     else
                        xtarjacti:= .f.
                     endif
                  endif
               case xnro1>xnro2
                  xtarjacti:= .t.
               endcase
            else
               xprint:= .t.
               //esta sin activar
            endif
         endif
         if !xtarjacti
            xleg:= .f.
            if xop==4
               //ver si esta en legales
               //el credito o la tarjeta
               if caj_tarj->(cmpreturn(xtitular,,1,.f.))
                  //tarjeta en legales
                  xleg:= .t.
               else
                  mae_cred->(dbSetOrder(1))
                  mae_cred->(dbSeek(xtitular,.f.))
                  while mae_cred->(!eof() .and. codsolic==xtitular)
                     if en_ajc(mae_cred->codop,mae_cred->nrocred)
                        xleg:= .t.
                        exit
                     endif
                     mae_cred->(dbSkip())
                  enddo
               endif
            endif
            if xop<>4 .or. xleg
               if plastico->(dbSeek(strtran(alltrim(xtarj),"-"," "),.f.,.t.))
                  xnombre:= plastico->nombre
               else
                  mae_cli->(cmpreturn(xdni,,1,.f.))
                  xnombre:= mae_cli->nombre
               endif
               aAdd(aReng,{padr(xnombre,40),xsolic,xtarj,xvenc,xerror})
            endif
         endif
      endif
   EndDo
   set filter to
   aReng:= aSort(aReng,,,{|x,y| x[1] < y[1]})
   h:= 1
   i:= 1
   while i<=len(aReng)
      if h==1 .or. prow()>60
         if h>1
            eject
         endif
         ? nExpande(empresa)
         if xop==4
            ?? " EN LEGALES"
         endif
         ? "Listado de tarjetas sin activar",myDate(),"       Hoja Nº",str(h++,3)
         ? "Solicitud  Cliente                   Error  Plastico"
      endif
      ? str(aReng[i,2],10),aReng[i,1]
      if aReng[i,5]
         ?? " ***"
      Else
         ?? "    "
      Endif
      setComp(.t.)
      ?? aReng[i,3],strzero(month(aReng[i,4]),2)+"/"+str(year(aReng[i,4]),4)
      xcant1:= 0
      xcant2:= 0
      Plastico->(dbSeek(strtran(alltrim(aReng[i,3]),"-"," ")+dtos(lstday(aReng[i,4])),.f.))
      While Plastico->(!Eof() .and. tarjeta==strtran(alltrim(aReng[i,3]),"-"," ") .and. lstday(vto)==lstday(aReng[i,4]))
         if plastico->status=="A"
            xcant1++
         else
            xcant2++
         endif
         Plastico->(dbSkip())
         Work()
      Enddo
      ?? str(xcant1,2),str(xcant2,2)
      setComp(.f.)
      I++
   enddo
   plastico->(nuse())
   fErase(ntxaux)
   eject
   endprn()
endif
restore Screen from scr
Return

Procedure LstSolSinAct()
local scr:= saveScreen()
Local xop
xop:= confirm("Solicitudes Sin Activar",{"Sin Destruir","Destruidas"})
if xop>=1
   aReng:= {}
   startprn(,1)
   select sol_tarj
   dbSetOrder(1) //STR(NSOLIC)+NTARJ+DTOS(VENC)+STR(CODINT)+DTOS(FECHA)
   set filter to nsolic>0
   dbgotop()
   While !Eof()
      xsolic:= nsolic
      xdni:= titular
      xdestru:= .f.
      if !tarjetas->(cmpreturn(xdni,,1,.f.))
         xrn:= 0
         while sol_tarj->(!Eof() .and. nsolic==xsolic)
            if sol_tarj->titular==xdni .and. (sol_tarj->adicional==xdni .or. sol_tarj->adicional==0)
               if sol_tarj->codint==11
                  xdestru:= .t.
                  xrn:= sol_tarj->(recno())
               else
                  if sol_tarj->(recno())>xrn .and. xdestru
                     xdestru:= .f.
                  endif
               endif
            endif
            sol_tarj->(dbSkip())
         enddo
         if xop==1
            //veo que el titular no tenga tarjeta destruida
            xok:= !xdestru
         else
            xok:= xdestru
         endif
         if xok
            mae_cli->(cmpreturn(xdni,,1,.f.))
            aAdd(aReng,{mae_cli->nombre,xsolic})
         endif
      endif
      dbSeek(str(xsolic+1,10),.t.)
      work()
   EndDo
   set filter to
   aReng:= aSort(aReng,,,{|x,y| x[2] < y[2]})
   h:= 1
   i:= 1
   while i<=len(aReng)
      if h==1 .or. prow()>60
         if h>1
            eject
         endif
         ? nExpande(empresa)
         ? "Listado de Solicitudes sin activar",myDate(),"       Hoja Nº",str(h++,3)
         if xop==1
            ? " *** Sin Destruir ***"
         else
            ? " *** Destruidas ***"
         endif
         ? "Solicitud  Cliente"
      endif
      ? str(aReng[i,2],10),aReng[i,1]
      I++
   enddo
   eject
   endprn()
endif
restore Screen from scr
Return


Procedure LstEntregaTar()
local scr:= saveScreen()
local nZona:= 0
local aNoSale:= {}
nRecu(5,5,10,70)
@ 6,6 Say "ZONA (-1) Todas:" Get nZona Picture "999" Valid nZona==-1 .or. AyuZonas(nZona)
read
if lastkey()==27
   restore screen From scr
   return
endif
if confirm("Emite listado de Entrega de Tarjetas",{"Si","No"})==1
   aReng:= {}
   startprn(,1)
   tarjhist->(dbSetOrder(4))
   select sol_tarj
   dbSetOrder(1) //STR(NSOLIC)+NTARJ+DTOS(VENC)+STR(CODINT)+DTOS(FECHA)
   set filter to nsolic>0
   dbgotop()
   While !Eof()
      xsolic:= nsolic
      xtitular:= titular
      xadicional:= adicional
      xtarj:= ntarj
      xvenc:= venc
      xrec:= recno()
      xcodint:= codint
      xultfec:= ctod('')
      xautoriza:= ""
      While !Eof() .and. xsolic==nsolic .and. xtarj==ntarj .and. xvenc==venc
         if xrec<recno()
            xrec:= recno()
            xcodint:= codint
            xultfec:= fecha
         endif
         if codint==1 .or. codint==10
            if !empty(sol_tarj->autoriza)
               xautoriza:= sol_tarj->autoriza
            endif
         endif
         dbskip()
      enddo
      if Str(xcodint,2)$" 3^ 6^"
         xxxok:= .f.
         mae_cli->(cmpreturn(if(xadicional<>0,xadicional,xtitular),,1,.f.))
         if nZona<>-1
            getbarrio(mae_cli->barrio)
            if barrios->zona==nZona .or. empty(barrios->zona)
               xxxok:= .t.
            endif
         else
            xxxok:= .t.
         endif
         if xxxok
            //ver que la tarjeta no este activada
            clifacil:= .f.
            xtarjacti:= .f.
            if tarjetas->(cmpreturn(xtarj,,3,.f.))
               clifacil:= .t.
               if fstday(tarjetas->venc)==fstday(xvenc)
                  if tarjhist->(dbSeek(xtarj))
                     auxfec:= tarjhist->fecha
                  else
                     auxfec:= tarjetas->fecalta
                  endif
                  if auxfec>=xultfec
                     xtarjacti:= .t.
                  else
                     xtarjacti:= .f.
                  endif
               endif
            else
               mae_cred->(dbSetOrder(1))
               mae_Cred->(cmpreturn(xtitular,,1,.f.))
               while mae_Cred->(!eof() .and. CODSOLIC==xtitular)
                  if mae_cred->propio$" S" .and. empty(mae_cred->codgara)
                     clifacil:= .t.
                     exit
                  endif
                  mae_cred->(dbskip())
               enddo
            endif
            if !xtarjacti
               if .t. //empty(xautoriza)
                  //controlar el seven
                  xseven:= 0
                  xsexo:= ""
                  sevdni:= val(rdni(xtitular,@xsexo))
                  cantseven:= iSeven(sevdni,xsexo,,.t.)
                  if cantseven[1]<0
                     xseven:= 99
                  else
                     xseven:= cantseven[1]+cantseven[2]
                  endif
                  xok:= .f.
                  if xseven<=1 .or. xseven==99
                     //controlo creditos
                     xlegal:= .f.
                     xatra:= .f.
                     xpago2:= .f.
                     xcant:= 0
                     xcantf:= 0
                     if !clifacil
                        if bcaj_tar->(dbSeek(xtitular,.f.))
                           xlegal:= .t.
                           aAdd(aNoSale,{xsolic,xtitular,xadicional,xtarj,xvenc,"BLUE CARD EN LEGALES"})
                        endif
                     endif
                     if caj_tarj->(dbSeek(xtitular,.f.))
                        xlegal:= .t.
                        aAdd(aNoSale,{xsolic,xtitular,xadicional,xtarj,xvenc,"FACIL CARD EN LEGALES"})
                     endif
                     if !xlegal
                        mae_cred->(dbSetOrder(1))
                        mae_Cred->(cmpreturn(xtitular,,1,.f.))
                        while mae_Cred->(!eof() .and. CODSOLIC==xtitular)
                           if en_ajc(mae_cred->codop,mae_cred->nrocred)
                              if clifacil
                                 if mae_cred->propio$" S"
                                    xxoo:= .t.
                                 else
                                    xxoo:= .f.
                                 endif
                              else
                                 xxoo:= .t.
                              endif
                              if xxoo
                                 xlegal:= .t.
                                 aAdd(aNoSale,{xsolic,xtitular,xadicional,xtarj,xvenc,"CREDITO EN LEGALES"})
                                 exit
                              endif
                           endif
                           if mae_cred->propio$" S"
                              if GetMora()>0
                                 xatra:= .t.
                                 aAdd(aNoSale,{xsolic,xtitular,xadicional,xtarj,xvenc,"CREDITO ATRASADO"})
                                 exit
                              endif
                              if PrimCuotAdeu()>1
                                 xpago2:= .t.
                              endif
                              xcant++
                           else
                              xcantf++
                           endif
                           mae_cred->(dbSkip())
                        enddo
                     endif
                     if xlegal .or. xatra
                        xok:= .f.
                     else
                        if xcant==0
                           xok:= .t.
                        else
                           if xcant>1
                              xok:= .t.
                           else
                              if xcantf>0
                                 xok:= .t.
                              else
                                 xok:= xpago2 .or. left(xtarj,2)=="25"
                                 if !xok
                                    aAdd(aNoSale,{xsolic,xtitular,xadicional,xtarj,xvenc,"CREDITO NO PAGO LA PRIMER CUOTA"})
                                 endif
                              endif
                           endif
                        endif
                     endif
                  else
                     xok:= .f.
                     aAdd(aNoSale,{xsolic,xtitular,xadicional,xtarj,xvenc,"SEVEN"})
                  endif
                  if xok
                     //ver si esta excedido
                     aDisp:= CredDispo(xtitular)
                     IF aDisp[1]<0 .OR. aDisp[2]<0
                        xok:= .f.
                        aAdd(aNoSale,{xsolic,xtitular,xadicional,xtarj,xvenc,"EXCEDIDO"})
                     ENDIF
                  endif
               else
                  xok:= .t.
               endif
               if xok
                  //ver si tiene los limites cargados
                  xlimcre:= GetLimCre(xtitular)
                  if xlimcre[1]==0 .or. xlimcre[2]==0
                     xok:= .f.
                     aAdd(aNoSale,{xsolic,xtitular,xadicional,xtarj,xvenc,"SIN LIMITE CARGADO"})
                  endif
               endif
               if xok
                  mae_cli->(cmpreturn(if(xadicional<>0,xadicional,xtitular),,1,.f.))
                  aAdd(aReng,{getbarrio(mae_cli->barrio),mae_cli->domicilio,mae_cli->codigo,xsolic,xtarj,xvenc,zonas->(cmpreturn(barrios->zona,{|| zona},1,.f.)),mae_cli->nomandardo,xautoriza,xseven})
               endif
            endif
         endif
      endif
   EndDo
   aReng:= aSort(aReng,,,{|x,y| if(empty(x[7]),Replicate("z",len(x[7])),x[7])+x[1]+x[2] <= if(empty(y[7]),Replicate("z",len(y[7])),y[7])+y[1]+y[2]})
   h:= 1
   i:= 1
   while i<=len(aReng)
      xzona:= aReng[i,7]
      tituEntrTar(@h)
      ? nExpande("ZONA:"+xzona)
      while i<=len(aReng) .and. xzona==aReng[i,7]
         xbarrio:= aReng[i,1]
         tituEntrTar(@h)
         ? nNegrita(xbarrio)
         while i<=len(aReng) .and. xzona==aReng[i,7] .and. xbarrio==aReng[i,1]
            tituEntrTar(@h)
            SetComp(.t.)
            ? aReng[i,2],aReng[i,3],mae_cli->(cmpreturn(aReng[i,3],{|| left(nombre,35)},1,.f.))
            ?? "",if(aReng[i,10]==99,"ERROR",Str(aReng[i,10],5)),Str(aReng[i,4],6),aReng[i,5],aReng[i,6]
            if aReng[i,8]
               ? " ^---- Problemas con el domicilio."
            endif
            if !empty(aReng[i,9])
               ? " ^---- Tarjeta Autorizada Controlar Nuevamente."
            endif
            SetComp(.f.)
            i++
         enddo
      enddo
   enddo
   ?
   ? Replicate("-",80)
   For i:= 1 to len(aNoSale)
      if i==1 .or. prow()>60
         if i>1
            eject
         endif
         ? "Listado de Tarjetas que no se reparten por algun problema"
         if i==1
            ?? "    Hoja Nº",str(h-1,3)
         else
            ?? "    Hoja Nº",str(h++,3)
         endif
         SetComp(.t.)
         ? " Nº Solic. Titular Adicional Nombre                              Tarjeta             Vencim.  Motivo"
         SetComp(.f.)
          //1234567890 12345678 12345678 12345678901234567890123456789012345 1234567890123456789 12345678
      endif
      SetComp(.t.)
      auxdni:= aNoSale[i,2]
      if aNoSale[i,3] <> 0
         auxdni:= aNoSale[i,3]
      endif
      ? Str(aNoSale[i,1],10),;
        Str(aNoSale[i,2],8),;
        if(aNoSale[i,2]<>auxdni,Str(auxdni,8),Space(8)),;
        mae_cli->(cmpreturn(auxdni,{|| left(nombre,35)},1,.f.)),;
        aNoSale[i,4],;
        aNoSale[i,5],;
        aNoSale[i,6]
      SetComp(.f.)
   endfor
   eject
   endprn()
   set filter to
endif
restore Screen from scr
Return

Procedure tituEntrTar(h)
if h==1 .or. prow()>60
   if h>1
      eject
   endif
   ? nNegrita(empresa),"   Fecha",myDate()
   ? "LISTADO DE REPARTO DE PLASTICOS FACIL CARD        Hoja Nº",str(h++,3)
   ?
   ? nNegrita("BARRIO")
   SetComp(.t.)
   ? "DOMICILIO                                DOCUMEN. NOMBRE                              SEVEN SOLIC. Nº DE TARJETA       VENCIM."
   SetComp(.f.)
//    1234567890123456789012345678901234567890 12345678 12345678901234567890123456789012345 12123 123456 1234567890123456789 12345678
endif
return

*********************
Procedure ABM_PlanEsp()

Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"PLAN"                ,"M","PLAN"           ,"@!"        ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"NOMBRE"              ,"M","DESCRIP"        ,"@!"        ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"MONEDA"              ,"M","MONEDA"         ,"!"         ,".T.","MONEDA$dp"         ,Nil   })
aAdd(aDatos,{"COEFICIENTES"        ,"F","'ENTER'"        ,"@!"        ,"c_tarj(PLAN)",".T."      ,Nil   })
aAdd(aDatos,{"MAXIMO"              ,"M","MAXIMO"         ,"9999999.99",".T.",".T."     ,Nil   })
aAdd(aDatos,{"HABILITADO"          ,"M","HABILITADO"     ,"@!"        ,".T.","HABILITADO$sn"     ,Nil   })

aAdd(aIndices,{"PLAN:"  ,1,'',.t.,.t.})

dp:= "DP"
sn:= "SN"

if !n_Login()
   Return
endif
if !Autorizado("SUPER")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
p_tarj->(abmTabla(,,,,aDatos,2,,aIndices))
Return

Function C_tarj(xx)

Local aDatos:= {}, aIndices:= {}

Private x:=xx
aAdd(aDatos,{"PLAN              ","V","PLAN"     ,"@!"       ,".T.",".T."           ,"x" })
aAdd(aDatos,{"CUOTAS            ","M","CUOTAS"   ,"99"        ,".T.","!Empty(cuotas)",Nil })
aAdd(aDatos,{"DIA DE;PAGO       ","M","DIASPAGO" ,"999"       ,".T.",".T."           ,Nil })
aAdd(aDatos,{"COEFICIENTE       ","M","COEF"     ,"999.999999",".T.",".T."           ,Nil })
aAdd(aDatos,{"MINIMO            ","M","MINIMO"   ,"9999999.99",".T.",".T."           ,Nil })
aAdd(aDatos,{"MAXIMO            ","M","MAXIMO"   ,"9999999.99",".T.",".T."           ,Nil })

aAdd(aIndices,{"CUOTAS:",c_tarj->(indexcount())+1,'',.t.,.t.})

c_tarj->(abmTabla(8,,,,aDatos,,,aIndices,,{1,x,"PLAN=='"+x+"'",".t.","CUOTAS"}))
return


*******************************
Procedure ABM_VtoCred()

Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"DIA;VTO"             ,"M","VTOCRED"        ,""          ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"NUEVO;VTO"           ,"M","NUEVTO"         ,""          ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"EL DIA"              ,"M","ELDIA"          ,""          ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"EXCEPTO"             ,"M","EXCEPTO"        ,"@!"        ,".T.",".T."               ,Nil   })

aAdd(aIndices,{"DIA CAMBIO.:",1,'',.f.,.t.})
aAdd(aIndices,{"VENCIMIENTO:",2,'',.f.,.t.})

if !n_Login()
   Return
endif
if !Autorizado("SUPER")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
vtocred->(abmTabla(,,,,aDatos,,,aIndices))
Return

********************
Function CambioTarjeta(tarjeta,modo,confir,auxtarj)
local rta:= '',getlist:= {},obs:= Space(40),mot:= 0,scr:= saveScreen()
local xOper,xFec,xMot,xscr
local btarj:= {|| !PROPIO$NOPROPIO}
local xok:= .f.
ifnil(@confir,.t.)
if tarjetas->(cmpreturn(tarjeta,,3,.f.,,btarj))
   while .t.
      nRecu(10,10,16,70)
      @ 12,12 Say "MOTIVO:" GET mot Picture "99" Valid {|| xx:= AyuMotivos(mot),Say(MOTIVOS->DESCRIP),xx }
      @ 14,12 Say "OBSERVACION:" GET obs Picture "@!" Valid !Empty(obs)
      read
      if lastkey()==27
         loop
      endif
      exit
   enddo
   if confir .and. confirm("CONFIRMA:",{"Si","No"})!=1
      Return xok
   endif
   rta:= tarjetas->ntarj
   if auxtarj==nil
      rta:= GetTarjeta(tarjetas->titular,if(tarjetas->dni!=tarjetas->titular,tarjetas->dni,0),modo)
   else
      rta:= auxtarj
   endif
   rta2:= rta
   if auxtarj==nil
      Error(rta)
      save Screen to xscr
      nRecu(14,10,16,70)
      @ 15,12 Say "TARJETA:" Get rta Picture "99-99-99999999-99"
      Read
      restore Screen From xscr
      if lastkey()==27
         Return xok
      endif
      if rta!=rta2
         if !n_Login()
            Return xok
         endif
         if !Autorizado("EXTRASUP")
            Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
            Return xok
         endif
      endif
   endif
   Start_TTS()
   tv:= tarjetas->ntarj
   tarjhist->(ndbAppend())
   replace tarjhist->fecha    with myDate()
   replace tarjhist->hora     with TToN(time())
   replace tarjhist->ntarjvie with tarjetas->ntarj
   replace tarjhist->ntarjnue with rta
   replace tarjhist->provis   with tarjetas->provis
   replace tarjhist->titular  with tarjetas->titular
   replace tarjhist->dni      with tarjetas->dni
   replace tarjhist->motivo   with mot
   replace tarjhist->observ   with obs
   replace tarjhist->anulada  with tarjetas->provis
   tarjhist->(ndbunlock())
   tarjhist->(dbCommit())
   tarjetas->(nRLock())
   replace tarjetas->provis with .f.
   replace tarjetas->ntarj with rta
   //cuando cambia la tarjeta --- ver si la condicion del boletin no debe cambiar tambien
   boletin->(dbsetorder(1))
   if boletin->(dbseek(tv,.f.)) .and. tv<>rta
      while boletin->(!eof() .and. ntarj==tv)
         if boletin->(((codigo>=1 .and. codigo<=3) .or. (codigo>=7 .and. codigo<=11) .or. codigo==13) .and. imprime$" S")
            boletin->(nrlock())
	    boletin->ntarj:= rta
	    boletin->(dbunlock())
	    boletin->(dbcommit())
            modibole->(ndbappend())
            replace modibole->Fecmod     with myDate(),;
                    modibole->horamod    with left(time(),5),;
                    modibole->UserId     with n_UserId(),;
                    modibole->Operacion  with "B",;
                    modibole->ntarj      with tv,;
                    modibole->VieNMotiv  with boletin->codigo,;
                    modibole->NueNMotiv  with boletin->codigo,;
                    modibole->viefec     with boletin->fecha
            modibole->(ndbappend())
            replace modibole->Fecmod     with myDate(),;
                    modibole->horamod    with left(time(),5),;
                    modibole->UserId     with n_UserId(),;
                    modibole->Operacion  with "A",;
                    modibole->ntarj      with rta,;
                    modibole->NueNMotiv  with boletin->codigo
            modibole->(ndbunlock())
            modibole->(dbcommit())
            if !boletin->(dbseek(tv,.f.))
	       exit
	    endif	    	
	 else
            boletin->(dbskip())
         endif	
      enddo
   endif
   //fin
   ////aca
   Plastico->(dbSetOrder(2))
   Plastico->(dbSeek(str(tarjetas->dni,8),.f.))
   While Plastico->(!Eof() .and. titular==tarjetas->dni)
      if plastico->status=="N" .and. alltrim(plastico->tarjeta)==alltrim(strtran(tarjetas->ntarj,"-"," ")) .and. fstday(plastico->vto)==fstday(tarjetas->venc)
         plastico->(nrlock())
         plastico->status:= "A"
         plastico->(dbunlock())
         plastico->(dbCommit())
         exit
      endif
      Plastico->(dbSkip())
      work()
   enddo
   Plastico->(dbSetOrder(1))
   tarjetas->(ndbunlock())
   tarjetas->(dbCommit())
   xok:= .t.
endif
restore Screen From Scr
Return xok

Function print_Rec_Tar(xtarj,XMODO)
local xdni:= 0,xDniTitu:= 0
local xNombre:= Space(40)
local xLimCre:= xLimCom:= 0
local xTarjTitu:= Space(19)
local xNombreTitu:= Space(40)
local xAdicional:= Val(SubStr(AllTrim(xTarj),16,2))
local btarj:= {|| !PROPIO$NOPROPIO}
xDni:= val(tarjetas->(cmpReturn(xtarj,{|| dni},3,.f.,.t.)))
xNombre:= mae_cli->(cmpReturn(xdni,{|| nombre},1,.f.,.t.))
if xAdicional==1
   xTarjTitu:= xTarj
   xNombreTitu:= xNombre
   xDniTitu:= xDni
else
   xDniTitu:= val(tarjetas->(cmpReturn(xtarj,{|| titular},3,.f.,.t.)))
   xNombreTitu:= mae_cli->(cmpReturn(xdniTitu,{|| nombre},1,.f.,.t.))
   xTarjTitu:= tarjetas->(cmpReturn(xdnititu,{|| ntarj},1,.f.,.t.))
endif
xLimCre:= val(tarjetas->(cmpReturn(xDniTitu,{|| LimCre },1,.f.,.t.)))
xLimCom:= val(tarjetas->(cmpReturn(xDniTitu,{|| LimCom },1,.f.,.t.)))
startprint(,1)
? nNegrita(empresa)
? nNegrita(direcc+" "+telef)
?
? nNegrita("                                 C¢rdoba, "+strfec)
?
? nNegrita("Recibi conforme Tarjeta de Credito FACIL CARD N§"+xTarj)
? nNegrita("a nombre de "+AllTrim(xNombre))
? nNegrita("que ser  utilizada bajo las clausulas y condiciones firmadas en")
? nNegrita("la solicitud N§"+Str(tarjetas->nrosol)+" a nombre de "+xNombreTitu)
?
?
? nNegrita("L¡mite de Cr‚dito: "+Str(xLimCre,10,2))
? nNegrita("L¡mite de Compra.: "+Str(xLimCom,10,2))
?
?
if xAdicional>1
   ? nNegrita("Adicional N§ "+Str(xAdicional-1,2)+"        "+xTarj)
   ? nNegrita("              Nombre.: "+xNombre)
else
   ? nNegrita("Titular de la Tarjeta: "+xTarjTitu)
   ? nNegrita("              Nombre.: "+xNombreTitu)
endif
?
if tarjetas->resumen
   ?
   ? "Si deseo recibir Resumen de Cuenta."
   ?
else
   ?
   ? "No deseo recibir Resumen de Cuenta. El mismo sera retirado por mi en"
   ? "nuestras oficinas comerciales."
   ?
endif
? "   Por la presente AUTORIZO a FACIL S.A., a utilizar y efectuar  el  trata-"
? "   miento de mis datos personales en relacion a la Tarjeta Facil  Card  que"
? "   he solicitado para el proceder que entienda y comunicar a las  Organiza-"
? "   ciones de Riesgo, solvencia, dias de mora en el cumplimiento de  mis  o-"
? "   bligaciones y efectuar la calificación de solvencia que crea entender."
? "   Asimismo he sido informado en que los datos personales declarado, podran"
? "   ser utilizados por la empresa, para mecanismos de  control,  detalle  de"
? "   solvencia y contribución al sistema de información de créditos. Autorizo"
? "   a que los mismos sean suministrados en caso de mora de una sola  de  mis"
? "   obligaciones dineraia al SEVEN S.R.L., con domicilio en la  calle  9  de"
? "   Julio 151/57 3º Piso, Ciudad de Cordoba, Rep.Argentina. Las tasas de in-"
? "   teres compensatorio, punitorio, y por adelantos en efectivo, podran  ser"
? "   modificadas segun lo establezca la normativa de B.C.R.A."
? "   Me notifico que se me debitar  por saldos deudores el seguro de vida."
?
?
?
? nNegrita("                 "+Replicate("_",Len(AllTrim(xNombre))+13))
? nNegrita("                   "+Str(xDni,8)+'-'+AllTrim(xNombre))
?
? nComprime("Para Control Interno: "+dtoc(tarjetas->venc)+" ("+xmodo+")")
Eject
endprint()
Return nil

Procedure RecTarj()
if !n_Login()
   Return
endif
xsolic:= 0
xlimcre:= 0
xlimcom:= 0
xEntrega:= Space(15)
while .t.
   nrecu(5,5,10,70)
   @ 6,6 Say "Nº de Solicitud:" Get xSolic Picture "9999999999"
   @ 7,6 Say "Entrega..........:" get xEntrega Picture "@!" valid !empty(xEntrega)
   read
   if lastkey()==27
      exit
   endif
   lrenovacion:= .f.
   xdni:= 0
   xobs:= ""
   if xSolic==-1
      @ 8,6 Say "DNI..............:" get xDni     Picture "99999999" valid !empty(xDNI)
      Read
      if lastkey()==27
         loop
      endif
      xobs:= ""
      select sol_tarj
      dbSetorder(3)
      if dbSeek(xdni,.f.,.t.)
         if nsolic==-1
	    if codint<>2
	       Error("Tarjeta ya recibida")
	       Loop
	    endif
	    //ver que el codigo interno sea 2
	    xobs:= sol_tarj->obs
	    xlimcom:= 0
	    xlimcre:= 0
            xtarjtitu:= ""
            aDni:= {}
            aVenc:= {}
            aTarj:= {}
            xtarjtitu:= ntarj
            aAdd(aTarj,ntarj+' vto:'+dtoc(lstday(venc)))
            aAdd(aVenc,venc)
            aAdd(aDni,{xdni,xdni})
	 else
	    Error("Solicitud no es -1")
	    loop
         endif	
      else
         loop	
      endif	
   else
      xtarjtitu:= ""
      xdni:= 0
      aVenc:= {}
      aTarj:= {}
      aDni:= {}
      select sol_tarj
      dbSetorder(1)
      if dbSeek(str(xsolic,10),.f.)
         while !Eof() .and. nsolic==xsolic
            if aScan(aTarj,ntarj+' vto:'+dtoc(lstday(venc)))==0
               aAdd(aTarj,ntarj+' vto:'+dtoc(lstday(venc)))
               aAdd(aVenc,venc)
               if adicional==0
                  aAdd(aDni,{titular,titular})
                  xtarjtitu:= ntarj
                  xdni:= titular
                  setlimcre(xdni,@xlimcre,@xlimcom)
               else
                  aAdd(aDni,{titular,adicional})
                  setlimcre(titular,@xlimcre,@xlimcom)
               endif
            endif
            dbskip()
         enddo
      endif
   endif
   if len(aTarj)>0
      @ 8,6 Say "Limite de Compra.:" get xlimcom Picture "9999999.99" when .f.
      @ 9,6 Say "Limite de Credito:" get xlimcre Picture "9999999.99" when .f.
      read
      if lastkey()==27
         loop
      endif
      xpos:= confirm("Tarjeta:",aTarj,5,5,"M")
      if xpos>0
         if xsolic>0
            addlimite(xdni,xlimcre,xlimcom)
            if tarjetas->(cmpreturn(xdni,,1,.f.))
               tarjetas->(nrlock())
               tarjetas->limcre:= xlimcre
               tarjetas->limcom:= xlimcom
               tarjetas->(dbunlock())
               tarjetas->(dbCommit())
            endif
	 endif
         xrn:= 0
         ultcod:= 0
         if xsolic>0 .and. dbSeek(str(xsolic,10),.f.)
            while !Eof() .and. nsolic==xsolic
               if left(aTarj[xpos],19)==ntarj .and. aVenc[xpos]==lstday(venc) .and. recno()>xrn
                  ultcod:= codint
                  xrn:= recno()
               endif
	       if sol_Tarj->codint==9 
	          lrenovacion:= .t.
	       endif
               dbskip()
            enddo
         endif
         if xsolic==-1 .or. str(ultcod,1)$"^3^6"
            xrecibo:= actrecurso(63)
            prnRecTar(aTarj[xpos],aDni[xpos,2],xdni,xtarjtitu,xlimcom,xlimcre,xsolic,aVenc[xpos],xEntrega,xrecibo,xobs)
            //grabar la salida de la tarjeta
	    if xsolic==-1
	       //grabar tambien la recepcion
               sol_tarj->(ndbAppend())
               sol_tarj->nsolic:= xsolic
               sol_tarj->titular:= xdni
               sol_tarj->adicional:= aDni[xpos,2]
               sol_tarj->fecha:= myDate()
               sol_tarj->codint:= 3 //RECEPCION DEL PLASTICO
               sol_tarj->entrega:= xentrega
               sol_tarj->ntarj:= left(aTarj[xpos],19)
               sol_tarj->venc:= lstday(aVenc[xpos])
               sol_tarj->userid:= n_userid()
	       sol_tarj->obs:= xobs
	    endif
            sol_tarj->(ndbAppend())
            sol_tarj->nsolic:= xsolic
            sol_tarj->titular:= xdni
            sol_tarj->adicional:= aDni[xpos,2]
            sol_tarj->fecha:= myDate()
            sol_tarj->codint:= 4 //ENVIO A DOMICILIO
            sol_tarj->entrega:= xentrega
            sol_tarj->ntarj:= left(aTarj[xpos],19)
            sol_tarj->venc:= lstday(aVenc[xpos])
            sol_tarj->recibo:= xrecibo
            sol_tarj->userid:= n_userid()
	    sol_tarj->obs:= xobs
            //fin de grabar
         else
            Error("Tarjeta no esta en poder de FACIL")
         endif
      endif
   else
      Error("Solicitud no registrada")
   endif
enddo
Return


Procedure reimprerectar()
xrec:= 0
while .t.
   nRecu(5,5,10,70)
   @ 6,6 Say "Recibo:" Get xrec Picture "9999999999" valid xrec>0
   read
   if lastkey()==27
      exit
   endif
   sol_tarj->(dbsetorder(5)) //str(Recibo)+str(nrorec())
   if !sol_tarj->(dbseek(str(xrec,10),.f.))
      error("no encontrado")
      Loop
   endif


   xvenc:= ctod("31/12/2014") //aVenc[xpos]

   xtarjvto:= sol_tarj->ntarj+' vto:'+dtoc(lstday(xvenc))

   xtarjtitu:= sol_tarj->ntarj
   xEntrega:= sol_tarj->entrega
   xlimcre:= tarjetas->limcre
   xlimcom:= tarjetas->limcom
   lrenovacion:= .f.
   
   prnRecTar(xtarjvto,sol_tarj->adicional,sol_tarj->titular,xtarjtitu,xlimcom,xlimcre,sol_tarj->nsolic,xvenc,sol_tarj->entrega,sol_tarj->recibo,sol_tarj->obs)
   
enddo
return

Procedure prnRecTar(xtarj,xdni,xtitular,xtarjtitu,xlimcom,xlimcre,xsolic,xvenc,xEntrega,xrecibo,xobs)
local xDniTitu:= 0
local xNombre:= Space(40)
local xNombreTitu:= Space(40)
local xAdicional:= Val(SubStr(AllTrim(xTarj),16,2))
local btarj:= {|| !PROPIO$NOPROPIO}
ifnil(@xobs,"")
if xsolic==-1
   xNombre:= plastico->(cmpReturn(str(xdni,8),{|| nombre},2,.f.,.t.))
else
   xNombre:= mae_cli->(cmpReturn(xdni,{|| nombre},1,.f.,.t.))
endif
if xAdicional==1
   xTarjTitu:= xTarj
   xNombreTitu:= xNombre
   xDniTitu:= xDni
else
   xDniTitu:= xTitular
   xNombreTitu:= mae_cli->(cmpReturn(xdniTitu,{|| nombre},1,.f.,.t.))
endif
startprint(,1)
? nNegrita(empresa)
? nNegrita(direcc+" "+telef+"    Recibo N§"+alltrim(str(xrecibo)))
?
? nNegrita("                                 C¢rdoba, "+strfec)
?
? nNegrita("Recibi conforme Tarjeta FACIL CARD N§"+xTarj)
? nNegrita("a nombre de "+AllTrim(xNombre))
? nNegrita("que ser  utilizada bajo las clausulas y condiciones firmadas en")
if xsolic==-1
   ? nNegrita("la solicitud N§__________ a nombre de "+xNombreTitu)
else
   ? nNegrita("la solicitud N§"+Str(xsolic,10)+" a nombre de "+xNombreTitu)
endif
?
? nNegrita("Límite de Cr‚dito: "+Str(xLimCre,10,2))
? nNegrita("Límite de Compra.: "+Str(xLimCom,10,2))
?
if xAdicional>1
   ? nNegrita("Adicional N§ "+Str(xAdicional-1,2)+"        "+xTarj)
   ? nNegrita("              Nombre.: "+xNombre)
else
   ? nNegrita("Titular de la Tarjeta: "+xTarjTitu)
   ? nNegrita("              Nombre.: "+xNombreTitu)
endif
?
? nNegrita("                 "+Replicate("_",Len(AllTrim(xNombre))+13))
? nNegrita("                   "+Str(xDni,8)+'-'+AllTrim(xNombre))
?
? nNegrita("Se deja constancia que la tarjeta, es entregada en el domicilio")
? nNegrita("por el titular declarado.")
? "                                  ÚÄÄÄÄ¿  ÚÄÄÄÄ¿    "
? "Desea recibir Resumen de Cuenta? ³ Si ³  ³ No ³    "
? "                                  ÀÄÄÄÄÙ  ÀÄÄÄÄÙ    "
? "                                marque con una cruz "
? "                                 lo que corresponda "
?
? "   Por la presente AUTORIZO a FACIL S.A., a utilizar y efectuar  el  trata-"
? "   miento de mis datos personales en relacion a la Tarjeta Facil  Card  que"
? "   he solicitado para el proceder que entienda y comunicar a las  Organiza-"
? "   ciones de Riesgo, solvencia, dias de mora en el cumplimiento de  mis  o-"
? "   bligaciones y efectuar la calificaci¢n de solvencia que crea entender."
? "   Asimismo he sido informado en que los datos personales declarado, podran"
? "   ser utilizados por la empresa, para mecanismos de  control,  detalle  de"
? "   solvencia y contribuci¢n al sistema de informaci¢n de cr‚ditos. Autorizo"
? "   a que los mismos sean suministrados en caso de mora de una sola  de  mis"
? "   obligaciones dineraia al SEVEN S.R.L., con domicilio en la  calle  9  de"
? "   Julio 151/57 3º Piso, Ciudad de Cordoba, Rep.Argentina. Las tasas de in-"
? "   teres compensatorio, punitorio, y por adelantos en efectivo, podran  ser"
? "   modificadas segun lo establezca la normativa de B.C.R.A."
? "   Me notifico que se me debitar  por saldos deudores el seguro de vida."
?
?
? nNegrita("Recibio: ____________________________ _________________")
? nNegrita("            Apellido(s), Nombre(s)    Tipo y N§ de Doc.")
?
?
? nNegrita("Caracter Invocado: __________________")
?
?
? nNegrita("         ____________________________")
? nNegrita("               Firma y Aclaracion")
? nComprime("Para Control Interno: "+dtoc(xvenc))
?
? nNegrita("Caracteristicas de Fachada: _______________________________________________")
?
? nNegrita("Lado Derecho: _____________________________________________________________")
?
? nNegrita("Lado Izquierdo: ___________________________________________________________")
?
? nNegrita("Entregado por:                Devuelta a Facil:            ")
? nNegrita("              ---------------                  ------------")
? nNegrita("              "+padc(alltrim(xentrega),15))
if !empty(xobs)
   ? nNegrita(alltrim(xobs))
endif
Eject
if xadicional==1
   xgestion:= 0
   xreci:= xrecibo
   xxtarj:= xtarjtitu
   segvida->(dbsetorder(2))
   if !segvida->(dbseek(xtitular,.f.))
             segvida->(dbsetorder(1))   
             segvida->(dbgobottom())
             xgestion:= segvida->id+1
             segvida->(ndbappend())
             segvida->dni:= xtitular
             segvida->titular:= xtitular
             segvida->id:= xgestion
             segvida->fecha:= mydate()
	     segvida->recibo:= xreci
             segvida->(dbunlock())
             segvida->(dbcommit())
	     /*
             ?
             ?
             ? nExpande(empresa)
             ? nNegrita("Préstamos personales")
             ? "---------------------------------------------------------------------------"
             ? nExpande(direcc+" - "+telef)
             ?
             ?
             ? nNegrita('                                              N.INT: '+str(xreci,10))
             ?
             ? nNegrita('                                              CORDOBA, '+strfec)
             ?
             ? nNegrita('    Estimado Cliente de Tarjeta Facil Card.   Nro de Gestion:'+str(xgestion,8,0))
             ?
             ? nNegrita('    Se¤or/a: '+xnombretitu)
             ? nNegrita('                                              USUARIO N§ '+xxtarj)
             ?
             ?
             ?   
             PrnPlantilla('seguro.txt')          
	     */
   endif     
   if lrenovacion
      ?
      ?
      ? nExpande(empresa)
      ? nNegrita("Préstamos personales")
      ? "---------------------------------------------------------------------------"
      ? nExpande(direcc+" - "+telef)
      ?
      ?
      ? nNegrita('                                              CORDOBA, '+strfec)
      ?
      ? nNegrita('    Estimado/a: '+xnombretitu)
      ? nNegrita('                                              USUARIO N§ '+left(xxtarj,19))
      ?
      ?
      ?   
      PrnPlantilla('renovacion.txt')          
   endif   
endif
endprint()
Return


*************************************************************
Function GetTarjeta(xtitular,xadicional,modo)
local str:= '',dniaux:= 0,adic:= 1,xInc:= 0
local xx:= 1,ultTarj:= ""
local btarj
btarj:= {|| !Propio$NOPROPIO}
if empty(xadicional)
   dniaux:=xtitular //es una tarjeta de titular
else
   dniaux:=xadicional //es una tarjeta de adicional
endif
if tarjetas->(cmpreturn(dniaux,,1,.f.))
   str:= tarjetas->ntarj //buscamos la tarjeta de la persona correspondiente (por dni)
else
   tarjetas->(cmpreturn(xtitular,,2,.f.)) //no encontramos, buscamos al titular
   tarjetas->(ordSetFocus(2))
   while tarjetas->(!eof()) .and. tarjetas->titular==xtitular
      adic++ //sumamos cuantos adicionales tenemos
      tarjetas->(dbSkip())
   enddo
   tarjetas->(ordSetFocus(1))
   /*
   sobres->(dbSetOrder(1)) //STR(DNI)+STR(CODSOB)+DTOS(FECHA)
   if sobres->(dbSeek(str(xtitular,8)+str(77,3),.f.))
      str:= '25-0000-'+StrTran(Str(xtitular,8),' ','0')+'-'+StrTran(Str(adic,2),' ','0')
   else
      str:= '10-0000-'+StrTran(Str(xtitular,8),' ','0')+'-'+StrTran(Str(adic,2),' ','0')
   endif
   */
   str:= '10-0000-'+StrTran(Str(xtitular,8),' ','0')+'-'+StrTran(Str(adic,2),' ','0')
endif
//en str tenemos el numero de copia actual
ultTarj:= str
copias:= val(subStr(str,4,2))
xInc:= 0
if substr(Str,8,1) == "-" //la anterior es una tarjeta provisoria
   copias:= 0             //tengo que ver del archivo historico
   xInc:= 0               //cual fue la ultima tarjeta definitiva que tuvo
   tarjhist->(cmpreturn(dniaux,,2,.f.,,btarj))
   tarjhist->(ordSetFocus(2))
   while tarjhist->(!eof()) .and. tarjhist->dni==dniaux
      if tarjhist->(eval(btarj))
         if substr(tarjhist->nTarjNue,8,1) != "-"
            if val(subStr(tarjhist->nTarjNue,4,2))>=copias
               copias:=val(subStr(tarjhist->nTarjNue,4,2))
               ultTarj:= tarjhist->ntarjnue
            endif
         endif
         if substr(tarjhist->nTarjvie,8,1) != "-"
            if val(subStr(tarjhist->nTarjvie,4,2))>=copias
               copias:=val(subStr(tarjhist->nTarjvie,4,2))
               ultTarj:= tarjhist->ntarjvie
            endif
         endif
      endif
      tarjhist->(dbSkip())
   enddo
   tarjhist->(ordSetFocus(1))
else
   copias:= val(subStr(str,4,2))
   ultTarj:= str
   xInc:= 0
endif
//ver el motivo por el cual ulttarj esta en boletin
xinc:= 0
boletin->(dbSetOrder(1))
boletin->(dbSeek(ulttarj,.f.))
while boletin->(!Eof() .and. ntarj==ulttarj)
   if boletin->codigo==4
      xinc:= 1
      exit
   endif
   if boletin->codigo==8
      copias:= 50
      xinc:= 0
      exit
   endif
   boletin->(dbSkip())
endDo
str:= left(str,3)+StrTran(Str(copias+xInc,2),' ','0')+SubStr(str,pos('-',str,2),12)+'  '
Return str //string de 19

Function Pos(substr,str,occ)
local straux:= str, rta:= 0,rtaAux:= 0, i
for i:= 1 to occ
   rta:= at(substr,straux)
   if rta==0
      exit
   else
      strAux:=left(strAux,rta-1)+subStr(strAux,rta+len(substr))
      rta:= rta+((i-1)*len(subStr))
   endif
endfor
Return rta

Function Carga_Datos(xdni,xTarjeta,xNombre,xVenc,xTitular)
local rta:= .t.
if xdni>0
   if tarjetas->(cmpReturn(xdni,,1,.f.))
      if len(allTrim(tarjetas->ntarj))>17
         xTarjeta:= left(tarjetas->(strTran(left(ntarj,2)+"    "+subStr(ntarj,9),'-',' ')),17)
      else
         xTarjeta:= Left(strTran(tarjetas->ntarj,'-',' '),17)
      endif
      xVenc:= tarjetas->venc
      xTitular:= tarjetas->titular
   else
      xTitular:= 0
      xTarjeta:= Space(17)
      xVenc:= myDate()
      rta:= .t.
   endif
   xNombre:= mae_cli->nombre
else
   rta:= .f.
endif
if rta
   redrawGet(getList)
endif
Return rta



Function valinumTarj(xTarjeta,xdni,xTitular)
local i,ok:= .t.
if !StrTran(str(xTitular,8),' ','0')$xTarjeta
   return .f.
endif
if len(alltrim(xtarjeta))!=17
   return .f.
endif
For i:= 1 to 17
   if i==3 .or. i==6 .or. i==15
      if SubStr(xTarjeta,i,1)!=' '
         return .f.
      endif
   else
      if !isDigit(SubStr(xTarjeta,i,1))
         return .f.
      endif
   endif
EndFor
Return .t.


