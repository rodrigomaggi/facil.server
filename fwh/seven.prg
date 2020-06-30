#include "print.ch"
#include "inkey.ch"

Function cinco(xcred)
local xcambio:= ""
local xsen:= .t.
local srn:= seven->(recno())
xcred:= padr(xcred,12)
xcred2:= padr(alltrim(xcred)+".",12)
seven->(dbSetOrder(2))
if seven->(dbSeek(xcred2,.f.,.t.))
   xcambio:= "."
else
   if seven->(dbSeek(xcred,.f.,.t.))
      while seven->(!bof() .and. nro_credit==xcred)
         if seven->codigo_act=="0"
            if seven->fecha_ingr<myDate()-(350*5)
               xcambio:= "."
            endif
            xsen:= .f.
            exit
         endif
         seven->(dbSkip(-1))
      enddo
   endif
   if xsen
      arn:= altas->(recno())
      altas->(dbSetOrder(2))
      if altas->(dbSeek(xcred,.f.,.t.))
         if altas->vigencia<myDate()-(350*5)
            xcambio:= "."
         endif
      endif
      altas->(dbSetOrder(1))
      altas->(dbGoTo(arn))
   endif
endif
seven->(dbSetOrder(1))
seven->(dbGoTo(srn))
Return padr(alltrim(xcred)+xcambio,12)

Procedure SevenCompleto()
Local scr:= saveScreen()
if !n_Login()
   Return
endif
if !Autorizado("SUPER")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
if confirm("confirma proceso",{"No","Si"})==2

   nRecu(5,5,23,70,"PROCESO DE SEVEN")
   @ 9,6 Say " 1- Actualiza Moroso    "
   @10,6 Say " 2- Alta de Creditos    "
   @11,6 Say " 3- Alta de Tarjetas    "
   @12,6 Say " 4- Alta Cred.en Legales"
   @13,6 Say " 5- Alta Tarj.en Legales"
   @14,6 Say " 6- Listado de Altas    "
   @15,6 Say " 7- Baja de Creditos    "
   @16,6 Say " 8- Baja de Tarjetas    "
   @17,6 Say " 9- Baja Cred.en Legales"
   @18,6 Say "10- Baja Tarj.en Legales"
   @19,6 Say "11- Listado de Bajas    "
   @20,6 Say "12- Cambio de Estado    "
   @21,6 Say "13- Carga Disco Seven   "
   @22,6 Say "14- Actualizacion DBF   "
   @23,6 Say "15- Mail                "
   scr:= saveScreen()

   tilde(1,scr)
   CambiaMorosos()
   tilde(2,scr)
   Altas_Seven(.t.)
   tilde(3,scr)
   Altas_SBlue(.t.)
   tilde(4,scr)
   Altas_JSeven(.t.)
   tilde(5,scr)
   Altas_BJSeven(.t.)
   tilde(6,scr)
   lisSeven("A",.t.)
   tilde(7,scr)
   Bajas_Seven(.t.)
   tilde(8,scr)
   Bajas_SBlue(.t.)
   tilde(9,scr)
   Bajas_JSeven(.t.)
   tilde(10,scr)
   Bajas_SJBlue(.t.)
   tilde(11,scr)
   lisSeven("B",.t.)
   tilde(12,scr)
   CambioEstado(.t.)
   tilde(13,scr)
   Carga_Disco(.t.)
   tilde(14,scr)
   ModiMoroso(.t.)
   tilde(15,scr)
   mailseven(.t.)
   Error("Seven Completo")
   restore screen from scr
endif
Return

Procedure mailseven(xmodo)

attach:= '"attachment='
attach+= "'file:///datos/seven/novedad.dbf,file:///datos/seven/modseven.dbf'"
attach+= '"'
to:= '"to='
to+= "'seven@seven.com.ar,mpereyra@seven.com.ar'"
to+= '"'
__run(_mail+" -compose "+to+",subject=Seven de Facil S.A. "+dtoc(mydate())+",body=ver archivo adjunto,"+attach)

return


Procedure tilde(x,scr)
local j
restore screen from scr
for j:= 1 to x-1
    @ 8+j,32 Say "*"
endfor
@ 8+x,32 Say "«"
close data
Return

Procedure CambiaMorosos()
Local aDir
while .t.
   aDir:= Directory("/datos/sistema/a1813.dbf")
   if len(aDir)<>1
      Error("El archivo A1813.DBF no esta guardado","en la carpeta G:\SISTEMA\")
      if confirm("Seleccione:",{"Reintentar","Seguir sin el archivo"})==2
         return
      else
         Loop
      endif
   else
      if aDir[1,3]<=myDate()-5
         Error("El archivo A1813.DBF es muy antiguo ("+dtoc(aDir[1,3])+")",;
               "por favor solicite al seven uno actualizado.",;
               "el mismo llega por mail y debe guardarse en la carpeta G:\SISTEMA")
         if confirm("Seleccione:",{"Reintentar","Continuar"})==2
            exit
         else
            Loop
         endif
      else
         Error("Archivo A1813.DBF",;
               "Fecha: "+dtoc(aDir[1,3])+" "+aDir[1,4],;
               "Tamaño: "+alltrim(Str(aDir[1,2],15,0))+"kb")
      endif
   endif
   exit
enddo
if confirm("Actualiza base de morosos",{"No","Si"})==2
   Select a1813
   index on NRO_DOCUME+NRO_CREDIT to a1813
   dbGoTop()
   Select Moroso
   dbSetOrder(2)
   dbSeek("1813",.F.)
   aAltas:= {}
   aBajas:= {}
   finmoroso:= .f.
   fina1813:= .f.
   while !(finmoroso .and. fina1813)
      xkey1:= moroso->(adh+doc+cred)
      xkey2:= a1813->("1813"+NRO_DOCUME+NRO_CREDIT)
      do case
      case fina1813
         moroso->(aAdd(aBajas,{doc,cred,recno()}))
         moroso->(dbSkip())
      case finmoroso
         a1813->(aAdd(aAltas,{NRO_DOCUME,NRO_CREDIT,recno()}))
         a1813->(dbSkip())
      otherwise
         do case
         case xkey1==xkey2
            moroso->(dbSkip())
            a1813->(dbSkip())
         case xkey1>xkey2
            a1813->(aAdd(aAltas,{NRO_DOCUME,NRO_CREDIT,recno()}))
            a1813->(dbSkip())
         otherwise
            moroso->(aAdd(aBajas,{doc,cred,recno()}))
            moroso->(dbSkip())
         endcase
      endcase
      if moroso->(eof() .or. adh<>"1813")
         finmoroso:= .t.
      endif
      if a1813->(eof())
         fina1813:= .t.
      endif
   EndDo
   StartPrn(.f.,1)
   if len(aAltas)>0
      ? "**** Altas ****"
      for i:= 1 to len(aAltas)
         a1813->(dbGoto(aAltas[i,3]))
         moroso->(ndbAppend())
         moroso->adh  := "1813"
         moroso->cred := a1813->NRO_CREDIT
         moroso->doc  := a1813->NRO_DOCUME
         moroso->sexo := a1813->SEXO
         moroso->fecha:= a1813->FECHA_INGR
         moroso->quien:= a1813->CODIGO_COB
         moroso->ape  := a1813->AYN
         chgsev->(ndbappend())
         chgsev->cred := moroso->CRED
         chgsev->doc  := moroso->DOC
         chgsev->sexo := moroso->SEXO
         chgsev->fecha:= moroso->FECHA
         chgsev->quien:= moroso->QUIEN
         chgsev->fecmov:= myDate()
         chgsev->oper := "A"
         ? chgsev->doc,chgsev->cred,chgsev->quien
      EndFor
   endif
   if len(aBajas)>0
      ? "**** Bajas ****"
      for i:= 1 to len(aBajas)
         moroso->(dbGoto(aBajas[i,3]))
         chgsev->(ndbappend())
         chgsev->cred := moroso->CRED
         chgsev->doc  := moroso->DOC
         chgsev->sexo := moroso->SEXO
         chgsev->fecha:= moroso->FECHA
         chgsev->quien:= moroso->QUIEN
         chgsev->fecmov:= myDate()
         chgsev->oper := "B"
         ? chgsev->doc,chgsev->cred,chgsev->quien
         moroso->(nrlock())
         moroso->(dbDelete())
      EndFor
   endif
   eject
   EndPrn(2,.f.)
   dbunlockall()
   dbcommitall()
endif
Return

Procedure ModiMoroso(auto)
ifnil(@auto,.f.)
if !auto
   if !n_Login()
      Return
   endif
   if !Autorizado("EXTRASUP")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
endif
select seven
dbSetOrder(1)
dbSeek(dtos(fstday(myDate())),.t.)
while !Eof()
   if codigo_act=="0"
      noesta:= .t.
      moroso->(dbSeek(seven->nro_docume,.f.))
      while moroso->(!eof() .and. doc==seven->nro_docume)
         if moroso->adh == "1813"
            if moroso->cred == NRO_CREDIT
               noesta:= .f.
            endif
         endif
         moroso->(dbSkip())
      enddo
      if noesta
         moroso->(ndbAppend())
         moroso->adh  := "1813"
         moroso->cred := NRO_CREDIT
         moroso->doc  := NRO_DOCUME
         moroso->sexo := SEXO
         moroso->tipo := TIPO
         moroso->ape  := AYN
         moroso->dom  := DOMICILIO
         moroso->fecha:= FECHA_INGR
         moroso->quien:= CODIGO_COB
      endif
   else
      moroso->(dbSeek(seven->nro_docume,.f.))
      while moroso->(!eof() .and. doc==seven->nro_docume)
         if moroso->adh == "1813"
            if moroso->cred == NRO_CREDIT
               moroso->(nrlock())
               moroso->(dbDelete())
            endif
         endif
         moroso->(dbSkip())
      enddo
   endif
   dbSkip()
enddo
select actseven
locate for fecha_ingr>=fstday(myDate())
while !eof()
   if fecha_ingr>=fstday(myDate())
      moroso->(dbSeek(actseven->nro_docume,.f.))
      while moroso->(!eof() .and. doc==actseven->nro_docume)
         if moroso->adh == "1813"
            if moroso->cred == NRO_CREDIT
               moroso->(nrlock())
               moroso->quien:= CODIGO_NUE
            endif
         endif
         moroso->(dbSkip())
      enddo
   endif
   dbSkip()
enddo
Return

************************************
Procedure CambioEstado(auto)
//cambio de estado de MOROSO A AC_JUD
Local xop,nrec
Local aLista:= {}
ifnil(@auto,.f.)
if !auto
   xop:= Confirm("Seleccione:",{"Listado","Listado y Disquete"})
   if xop==0
      return
   endif
else
   xop:= 2
endif
if xop==2
   select actseven
   locate for fecha_ingr>=fstday(myDate())
   if found()
      Error("Disco ya armado")
      //reimprimir y rearmar disquete
      nrec:= recno()
      h:= 1
      startprn(,1)
      aLista:= {}
      while !eof()
         xdni:= val(nro_docume)
	 rdni:= rdni(xdni)
	 xcred:= nro_credit
         aadd(aLista,{xcred,rdni,ayn,padr(xcred,12),codigo_ant,"x "+codigo_nue})
	 dbskip()
      enddo	
      aLista:= aSort(aLista,,,{|x,y| x[1]<y[1]})
      for i:= 1 to len(aLista)
         titCambio(@h,xop)
         ? aLista[i,2],aLista[i,3],aLista[i,4],aLista[i,5],aLista[i,6]
      endfor              
      select actseven
      copy to modseven for recno()>nrec
      select modseven
      auxntx:= getnomdbfaux("ACTS",".NTX")
      index on NRO_CREDIT to (auxntx)
      dbgotop()
      copy file modseven.dbf to /datos/seven/modseven.dbf
      mntfloppy(.t.)
      copy file modseven.dbf to /mnt/floppy/modseven.dbf
      mntfloppy(.f.)
      dbCloseArea()
      ferase(auxntx)
      ? "**************DISCO COPIADO****************"
      eject
      EndPrn()
      return
   endif
   dbGoBottom()
   nrec:= recno()
endif
h:= 1
if !auto
   startprn(,1)
else
   StartPrn(.f.,1)
endif
select caj_tarj
dbGoTop()
While !Eof()
   if empty(cancela)
      xdni:= titular
      rdni:= rdni(xdni)
      if estaEnSeven(xdni,strtran(str(titular,8),' ','0'))
         if moroso->quien<>"AJ"
            //titCambio(@h,xop)
            //? rdni,mae_cli->(cmpreturn(caj_tarj->titular,{|| nombre},1,.f.)),padr(strzero(titular,8),12),moroso->quien,"x AJ"
            aadd(aLista,{strzero(titular,8),rdni,mae_cli->(cmpreturn(caj_tarj->titular,{|| nombre},1,.f.)),padr(strzero(titular,8),12),moroso->quien,"x AJ"})
            if xop==2
               RegCambio(rdni,strzero(titular,8),mae_cli->nombre,moroso->quien,mae_cli->sexo,str(mae_cli->tipodoc),"AJ")
            endif
         endif
      endif
      tarjetas->(cmpreturn(caj_tarj->titular,,1,.f.))
      xdni:= tarjetas->garante
      rdni:= rdni(xdni)
      if xdni<>0 .and. xdni<>titular
         if estaEnSeven(xdni,strtran(str(titular,8),' ','0'))
            if moroso->quien<>"JG"
               //titCambio(@h,xop)
               //? rdni,mae_cli->(cmpreturn(xdni,{|| nombre},1,.f.)),padr(strzero(titular,8),12),moroso->quien,"x JG"
               aadd(aLista,{strzero(titular,8),rdni,mae_cli->(cmpreturn(xdni,{|| nombre},1,.f.)),padr(strzero(titular,8),12),moroso->quien,"x JG"})
               if xop==2
                  RegCambio(rdni,strzero(titular,8),mae_cli->nombre,moroso->quien,mae_cli->sexo,str(mae_cli->tipodoc),"JG")
               endif
            endif
         endif
      endif
   endif
   dbSkip()
   work()
enddo
select caj_cred
dbGoTop()
While !Eof()
   if empty(cancela) .and. propio$" S"
      mae_cred->(cmpreturn(caj_cred->(codop+str(nrocred)),,3,.f.))
      xdni:= mae_cred->codsolic
      rdni:= rdni(xdni)
      xcred:= mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop))
      if estaEnSeven(xdni,xcred)
         if moroso->quien<>"AJ"
            //titCambio(@h,xop)
            //? rdni,mae_cli->(cmpreturn(xdni,{|| nombre},1,.f.)),padr(xcred,12),moroso->quien,"x AJ"
            aadd(aLista,{xcred,rdni,mae_cli->(cmpreturn(xdni,{|| nombre},1,.f.)),padr(xcred,12),moroso->quien,"x AJ"})
            if xop==2
               RegCambio(rdni,xcred,mae_cli->nombre,moroso->quien,mae_cli->sexo,str(mae_cli->tipodoc),"AJ")
            endif
         endif
      endif
      xdni:= mae_cred->codgara
      rdni:= rdni(xdni)
      if xdni<>0 .and. xdni<>mae_cred->codsolic
         if estaEnSeven(xdni,xcred)
            if moroso->quien<>"JG"
               //titCambio(@h,xop)
               //? rdni,mae_cli->(cmpreturn(xdni,{|| nombre},1,.f.)),padr(xcred,12),moroso->quien,"x JG"
               aadd(aLista,{xcred,rdni,mae_cli->(cmpreturn(xdni,{|| nombre},1,.f.)),padr(xcred,12),moroso->quien,"x JG"})
               if xop==2
                  RegCambio(rdni,xcred,mae_cli->nombre,moroso->quien,mae_cli->sexo,str(mae_cli->tipodoc),"JG")
               endif
            endif
         endif
      endif
   endif
   dbSkip()
   work()
enddo
aLista:= aSort(aLista,,,{|x,y| x[1]<y[1]})
for i:= 1 to len(aLista)
   titCambio(@h,xop)
   ? aLista[i,2],aLista[i,3],aLista[i,4],aLista[i,5],aLista[i,6]
endfor
if xop==2
   select actseven
   copy to modseven for recno()>nrec
   select modseven
   auxntx:= getnomdbfaux("ACTS",".NTX")
   index on NRO_CREDIT to (auxntx)
   dbgotop()
   copy file modseven.dbf to /datos/seven/modseven.dbf
   mntfloppy(.t.)
   copy file modseven.dbf to /mnt/floppy/modseven.dbf
   mntfloppy(.f.)
   dbCloseArea()
   ferase(auxntx)
   ? "**************DISCO COPIADO****************"
endif
eject
if !auto
   EndPrn()
else
   EndPrn(2,.f.)
endif
Return

Procedure RegCambio(xdni,xcred,xnom,xcodant,xsexo,xtip,xcodnue)
actseven->(ndbAppend())
actseven->FECHA_INGR  := myDate()
actseven->ADHERENTE   := "1813"
actseven->NRO_CREDIT  := xcred
actseven->NRO_DOCUME  := xdni
actseven->AYN         := xnom
actseven->CODIGO_ANT  := xcodant
actseven->CODIGO_NUE  := xcodnue
actseven->SEXO        := xsexo
actseven->TIPO        := xtip
actseven->AVAL        := "03"
actseven->(ndbunlock())
Return

Procedure titCambio(h,xop)
if h==1 .or. prow()>60
   if h>1
      eject
   endif
   ? "Listado de cambios de estado de SEVEN:",myDate(),"  Nº",Str(h++,3)
   if xop==2
      ? "(Con creacion de disco)"
   endif
   ? "----------------------------------------------------------------------------"
   ? "DOC.     NOMBRE                                   CREDITO       CAMBIAR     "
   ? "----------------------------------------------------------------------------"
   // 12345678 1234567890123456789012345678901234567890 123456789012  12 X 12
endif
Return

Function ControlCartas(xcod,xnro,sog,xtitu)
local xok:= .f.
local cartaenviada:= .f.
if xtitu<>nil
   carseven->(dbSetOrder(2))
   if sog=="S"
      cartaenviada:= carseven->(dbSeek(str(tarjetas->titular)+"T ",.f.))
   else
      cartaenviada:= carseven->(dbSeek(str(tarjetas->titular)+"GT",.f.))
   endif
else
   carseven->(dbSetOrder(1))
   if sog=="S"
      cartaenviada:= carseven->(dbSeek(xcod+str(xnro,10)+"C ",.f.))
   else
      cartaenviada:= carseven->(dbSeek(xcod+str(xnro,10)+"GC",.f.))
   endif
endif
Return cartaenviada

Function vControlCartas(xcod,xnro,sog,xtitu)
local xok:= .f.
local cartaenviada:= .f.
//si no mande la carta entonces lo mando igual visto con contador y con
//matilde por telefono
if xtitu<>nil
   carseven->(dbSetOrder(2))
   carseven->(dbSeek(str(xtitu,8),.f.))
   while carseven->(!Eof() .and. titular==xtitu)
      if sog=="G"
         if carseven->modo=="GC" ;
           .and. empty(carseven->rechazado) ;
           .and. empty(carseven->fecha_alta)
           cartaenviada:= .t.
           if carseven->recibida=="R"
              xok:= .t.
              exit
           endif
         endif
      else
         if carseven->modo<>"GC" ;
           .and. empty(carseven->rechazado) ;
           .and. empty(carseven->fecha_alta)
           cartaenviada:= .t.
           if carseven->recibida=="R"
              xok:= .t.
              exit
           endif
         endif
      endif
      carseven->(dbSkip())
   enddo
   if xok
      carseven->(nrlock())
      carseven->fecha_alta:= myDate()
   endif
else
   carseven->(dbSetOrder(1))
   carseven->(dbSeek(xcod+str(xnro,10),.f.))
   while carseven->(!Eof() .and. codop==xcod .and. nrocred==xnro)
      if sog=="G"
         if carseven->modo=="GC" ;
           .and. empty(carseven->rechazado) ;
           .and. empty(carseven->fecha_alta)
           cartaenviada:= .t.
           if carseven->recibida=="R"
              xok:= .t.
              exit
           endif
         endif
      else
         if carseven->modo<>"GC" ;
           .and. empty(carseven->rechazado) ;
           .and. empty(carseven->fecha_alta)
           cartaenviada:= .t.
           if carseven->recibida=="R"
              xok:= .t.
              exit
           endif
         endif
      endif
      carseven->(dbSkip())
   enddo
   if xok
      carseven->(nrlock())
      carseven->fecha_alta:= myDate()
   endif
endif
Return xok .or. !cartaenviada

************************************
Procedure Altas_Seven(auto)
local scr:= saveScreen(),xCod:= "   "
ifnil(@auto,.f.)
if !auto
   if !n_Login()
      Return
   endif
   if !Autorizado("SUPER")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
   nRecu(5,5,7,50)
   @ 6,6 Say "Codigo (nada -> total):" Get xCod Picture "@!" valid Empty(xCod) .or. ayucodoper(xCod)
   Read
   If lastkey()==K_ENTER .AND. confirm("Confirma altas al SEVEN?",{"No","Si"})!=2
      return
   endif
endif
mae_cred->(ordSetFocus(3))
mae_cred->(dbGoTop())
if !empty(xcod)
   mae_Cred->(dbSeek(xcod,.f.))
endif
while mae_cred->(!eof() .and. if(empty(xcod),.t.,mae_Cred->codop==xCod))
   ss:= gg:= .f.
   if !mae_cred->propio$NOPROPIO
      if mandoalseven(mae_cred->codsolic,mae_cred->codgara,@ss,@gg,xcod)
         Start_TTS()
         if ss
            if mae_cli->(cmpReturn(mae_cred->codsolic,,1,.f.))
               xnom:= mae_cli->nombre
               xdom:= mae_cli->domicilio
               xtip:=  str(mae_cli->tipodoc)
               xsexo:= mae_cli->sexo
            else
               xdom:= ""
               xnom:= ""
               xtip:= ""
               xsexo:= ""
            endif

            //if ControlCartas(mae_cred->codop,mae_cred->nrocred,"S")

               seven->(ndbAppend())
               seven->ADHERENTE   := "1813"
               seven->NRO_CREDIT  := cinco(mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)))
               seven->NRO_DOCUME  := rdni(mae_cred->codsolic) //strTran(str(mae_cred->codsolic),' ','0')
               seven->TIPO        := xtip
               seven->SEXO        := xsexo
               seven->AYN         := xnom
               seven->DOMICILIO   := xdom
               seven->CODIGO_COB  := "M "
               seven->FECHA_INGR  := myDate()
               seven->CODIGO_ACT  := "0"
               seven->AVAL        := "03"
               seven->BARRIO      := barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
               seven->LOCALIDAD   := mae_cli->localidad
               seven->CPOSTAL     := allTrim(str(mae_cli->codpost))
               seven->PROVINCIA   := "CORDOBA"
               seven->(ndbunlock())

               boleAutom(3,mae_Cred->codsolic)

            //endif
         endif
         if !empty(mae_cred->codgara) .and. gg
            if mae_cli->(cmpReturn(mae_cred->codgara,,1,.f.))
               xnom:= mae_cli->nombre
               xdom:= mae_cli->domicilio
               xtip:=  str(mae_cli->tipodoc)
               xsexo:= mae_cli->sexo
            else
               xdom:= ""
               xnom:= ""
               xtip:= ""
               xsexo:= ""
            endif

            //if ControlCartas(mae_cred->codop,mae_cred->nrocred,"G")
               seven->(ndbAppend())
               seven->ADHERENTE   := "1813"
               seven->NRO_CREDIT  := cinco(mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)))
               seven->NRO_DOCUME  := rdni(mae_cred->codgara) //strTran(str(mae_cred->codgara),' ','0')
               seven->TIPO        := xtip
               seven->SEXO        := xsexo
               seven->AYN         := xnom
               seven->DOMICILIO   := xdom
               seven->CODIGO_COB  := "MG"
               seven->FECHA_INGR  := myDate()
               seven->CODIGO_ACT  := "0"
               seven->AVAL        := "03"
               seven->BARRIO      := barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
               seven->LOCALIDAD   := mae_cli->localidad
               seven->CPOSTAL     := allTrim(str(mae_cli->codpost))
               seven->PROVINCIA   := "CORDOBA"
               seven->(ndbunlock())

               boleAutom(11,mae_Cred->codgara)
            //endif
         endif
         ctrl_cre->(ndbAppend())
         replace ctrl_cre->nrocred with mae_cred->nrocred
         replace ctrl_cre->codop   with mae_cred->codop
         replace ctrl_cre->fecing  with myDate()
         replace ctrl_cre->estado  with 1 //seven
         replace ctrl_cre->userid  with n_userid()
         ctrl_cre->(ndbunlock())
         End_TTS()
      endif
   endif
   mae_cred->(dbSkip())
   Say(mae_cred->(codop+str(nrocred)),maxrow(),1)
endDo
Restore Screen From Scr
Return

Function MandoAlSeven(xdni,xgar,ss,gg,xcod)
local rta:= .f.
local mm
local btarj:= {|| !PROPIO$NOPROPIO}
if mae_cred->propio$NOPROPIO
   return .f.
endif
ss:= .t.
gg:= xgar!=nil .and. xgar>0
Mae_Oper->(cmpReturn(mae_cred->codop,,1,.f.))
if mae_cred->ctrlseve=="N"
   return .f.
endif
if empty(xcod) .and. (mae_oper->mutual .and. mae_cred->mutual!="N")
   Return .f.
endif
/*
if mae_oper->moneda==2 //aca para creditos en dolares
   return .f.
endif
*/
if TotAnti(mae_cred->codop,mae_cred->nrocred)>0
   return .f.
endif
if estaEnSeven(xdni,mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)))
   ss:= .f.
   if xgar!=nil .and. xgar>0
      if estaEnSeven(xgar,mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)))
         Return .f.
      else
         gg:= .t.
      endif
   else
      Return .f.
   endif
else
   //ver si el garante esta en seven
   gg:= .f.
   if xgar!=nil .and. xgar>0
      if !estaEnSeven(xgar,mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)))
         gg:= .t.
      endif
   endif
endif
/* si esta en la otra pantalla no va al seven porque va por otro proceso*/
if caj_cred->(cmpReturn(mae_cred->(codop+Str(nrocred)),,1,.f.,,btarj))
   return .f.
endif
stacta:= statusacta()
if str(stacta,1)$"12" //acta sin firmar o acta sin cancelar
   if stacta==2
      cardolar->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
      xdeuda := cardolar->deuda
      xcuotas:= cardolar->cuotas
      xvto   := cardolar->vto
      xsaldo := cardolar->deuda
      xtotpago:= 0
      cobdolar->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
      while cobdolar->(!eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nrocred)))
         xtotpago+= cobdolar->total
         cobdolar->(dbSkip())
      enddo
      auxpago:= xtotpago
      xpvto:= ctod('')
      xsaldovenc:= 0
      For i:= 1 to xcuotas
         xsalcta:= round(xdeuda/xcuotas,2)
         if auxpago>xsalcta
            auxpago-=xsalcta
            xsalcta:= 0
         else
            xsalcta-= auxpago
            auxpago:= 0
         endif
         xsalcta:= round(xsalcta,2)
         if xsalcta>0 .and. xvto<=myDate()-30
            if empty(xpvto)
               xpvto:= xvto
            endif
            xsaldovenc+= xsalcta
         endif
         xvto:= incmonth(xvto,1)
      EndFor
      if !empty(xpvto)
         //acta vencida
         rta:= .t.
         return rta
      endif
   else
      rta:= .t.
      return rta
   endif
endif
mm:= GetMora()
do case
   case mm>=2
      rta:= .t.
   case mm==1
      rta:= .f.
      /*
      //ver si nunca fue al seven por este credito
      //verificar archivos de alta
      if seven->(cmpreturn(padr(mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)),16)+"0",,2,.f.))
         //si ya estuvo en seven
         rta:= .t.
      else
         rta:= .f.
      endif
      */
endcase
Return rta

************************************
Procedure Altas_SBlue(auto)
local scr:= saveScreen()
local btarj:= {|| !PROPIO$NOPROPIO}
ifnil(@auto,.f.)
if !auto
   if !n_Login()
      Return
   endif
   if !Autorizado("SUPER")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
   If confirm("Confirma altas al SEVEN de Facil Card?",{"No","Si"})!=2
      return
   endif
endif
GetCAnt()
if cierres->(!bof())
   dCierreAct:= cierres->feccierre
   dCierreAnt:= nCierre(dCierreAct,-1)
   dCierreNext:= nCierre(dCierreAct,1)
else
   Error("Error en archivo de cierres")
   Return
endif
tarjetas->(ordSetFocus(2))
tarjetas->(dbGoTop())
While tarjetas->(!eof())
   if tarjetas->(eval(btarj))
      if tarjetas->ctrlseve!="N" //tarjetas->dni==tarjetas->titular .and.
         ss:= gg:= .f.
         if bmandoalseven(tarjetas->titular,dCierreAct,dCierreNext,tarjetas->garante,@ss,@gg,tarjetas->dni)
            Start_TTS()
            if ss
               if mae_cli->(cmpReturn(tarjetas->dni,,1,.f.))
                  xnom:= mae_cli->nombre
                  xdom:= mae_cli->domicilio
                  xtip:=  str(mae_cli->tipodoc)
                  xsexo:= mae_cli->sexo
               else
                  xdom:= ""
                  xnom:= ""
                  xtip:= ""
                  xsexo:= ""
               endif

               seven->(ndbAppend())
               seven->ADHERENTE   := "1813"
               seven->NRO_CREDIT  := cinco(strTran(str(tarjetas->titular),' ','0'))
               seven->NRO_DOCUME  := rdni(tarjetas->dni) //strTran(str(tarjetas->titular),' ','0')
               seven->TIPO        := xtip
               seven->SEXO        := xsexo
               seven->AYN         := xnom
               seven->DOMICILIO   := xdom
               if tarjetas->titular==tarjetas->dni
                  seven->CODIGO_COB  := "M "
               else
                  seven->CODIGO_COB  := "MG"
               endif
               seven->FECHA_INGR  := myDate()
               seven->CODIGO_ACT  := "0"
               seven->AVAL        := "03"
               seven->BARRIO      := barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
               seven->LOCALIDAD   := mae_cli->localidad
               seven->CPOSTAL     := allTrim(str(mae_cli->codpost))
               seven->PROVINCIA   := "CORDOBA"
               seven->(ndbunlock())

               boleAutom(3,tarjetas->dni)
            endif
            if !empty(tarjetas->garante) .and. gg
               if mae_cli->(cmpReturn(tarjetas->garante,,1,.f.))
                  xnom:= mae_cli->nombre
                  xdom:= mae_cli->domicilio
                  xtip:=  str(mae_cli->tipodoc)
                  xsexo:= mae_cli->sexo
               else
                  xdom:= ""
                  xnom:= ""
                  xtip:= ""
                  xsexo:= ""
               endif
               seven->(ndbAppend())
               seven->ADHERENTE   := "1813"
               seven->NRO_CREDIT  := cinco(strTran(str(tarjetas->titular),' ','0'))
               seven->NRO_DOCUME  := rdni(tarjetas->garante) //strTran(str(tarjetas->garante),' ','0')
               seven->TIPO        := xtip
               seven->SEXO        := xsexo
               seven->AYN         := xnom
               seven->DOMICILIO   := xdom
               seven->CODIGO_COB  := "MG"
               seven->FECHA_INGR  := myDate()
               seven->CODIGO_ACT  := "0"
               seven->AVAL        := "03"
               seven->BARRIO      := barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
               seven->LOCALIDAD   := mae_cli->localidad
               seven->CPOSTAL     := allTrim(str(mae_cli->codpost))
               seven->PROVINCIA   := "CORDOBA"
               seven->(ndbunlock())

               boleAutom(11,tarjetas->garante)
            endif
            ctrl_tar->(ndbAppend())
            replace ctrl_tar->titular with tarjetas->titular
            replace ctrl_tar->fecing  with myDate()
            replace ctrl_tar->estado  with 1 //seven
            replace ctrl_tar->userid  with n_userid()
            ctrl_tar->(ndbunlock())
            End_TTS()
         endif
      endif
   endif
   tarjetas->(dbSkip())
   Say(str(tarjetas->dni),maxrow(),1)
endDo
Restore Screen From Scr
Return

***********************
Function bMandoAlSeven(xdni,dCierreAct,dCierreNext,xgar,ss,gg,tdni)
local btarj:= {|| !PROPIO$NOPROPIO}
local rta:= .f.
local mm
ss:= .t.
gg:= xgar!=nil .and. xgar>0
if estaEnSeven(tdni,strtran(str(xdni,8),' ','0'))
   ss:= .f.
   if xgar!=nil .and. xgar>0
      if estaEnSeven(xgar,strtran(str(xdni,8),' ','0'))
         Return .f.
      else
         gg:= .t.
      endif
   else
      Return .f.
   endif
else
   gg:= .f.
   if xgar!=nil .and. xgar>0
      if !estaEnSeven(xgar,strtran(str(xdni,8),' ','0'))
         gg:= .t.
      endif
   endif
endif
/* si esta en la otra pantalla y cancelo y el numero de tarjeta es igual al
actual significa que la tarjeta no esta activa */
if caj_Tarj->(cmpReturn(xdni,,1,.f.,,btarj))
   if !empty(caj_tarj->cancela)
      return .f.
   else
      return .f.
   endif
endif
mm:= GetMoraTarj(xdni,dCierreNext,dCierreAct,.t.,0.10)
if mm>=2
   rta:= .t.
endif
Return rta

************************************
Procedure Altas_JSeven(auto)
local scr:= saveScreen()
local btarj:= {|| !PROPIO$NOPROPIO }
ifnil(@auto,.f.)
if !auto
   if !n_Login()
      Return
   endif
   if !Autorizado("SUPER")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
   If confirm("Confirma altas al SEVEN Acción Judicial?",{"No","Si"})!=2
      return
   endif
endif
caj_cred->(dbGoTop())
While caj_cred->(!eof())
   if caj_cred->(eval(btarj))
      if mae_cred->(cmpReturn(caj_cred->(codop+str(nrocred)),,3,.f.)) .and. mae_cred->ctrlseve!="N"
         ss:= gg:= .f.
         if jmandoalseven(mae_cred->codsolic,mae_cred->codgara,@ss,@gg)
            Start_TTS()
            if ss
               if mae_cli->(cmpReturn(mae_cred->codsolic,,1,.f.))
                  xnom:= mae_cli->nombre
                  xdom:= mae_cli->domicilio
                  xtip:=  str(mae_cli->tipodoc)
                  xsexo:= mae_cli->sexo
               else
                  xdom:= ""
                  xnom:= ""
                  xtip:= ""
                  xsexo:= ""
               endif

               //if ControlCartas(mae_cred->codop,mae_cred->nrocred,"S")

                  seven->(ndbAppend())
                  seven->ADHERENTE   := "1813"
                  seven->NRO_CREDIT  := cinco(mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)))
                  seven->NRO_DOCUME  := rdni(mae_cred->codsolic) //strTran(str(mae_cred->codsolic),' ','0')
                  seven->TIPO        := xtip
                  seven->SEXO        := xsexo
                  seven->AYN         := xnom
                  seven->DOMICILIO   := xdom
                  seven->CODIGO_COB  := "AJ"
                  seven->FECHA_INGR  := myDate()
                  seven->CODIGO_ACT  := "0"
                  seven->AVAL        := "03"
                  seven->BARRIO      := barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
                  seven->LOCALIDAD   := mae_cli->localidad
                  seven->CPOSTAL     := allTrim(str(mae_cli->codpost))
                  seven->PROVINCIA   := "CORDOBA"
                  seven->(ndbunlock())

                  boleAutom(3,mae_cred->codsolic)
               //endif
            endif
            if !empty(mae_cred->codgara) .and. gg
               if mae_cli->(cmpReturn(mae_cred->codgara,,1,.f.))
                  xnom:= mae_cli->nombre
                  xdom:= mae_cli->domicilio
                  xtip:=  str(mae_cli->tipodoc)
                  xsexo:= mae_cli->sexo
               else
                  xdom:= ""
                  xnom:= ""
                  xtip:= ""
                  xsexo:= ""
               endif
               //if ControlCartas(mae_cred->codop,mae_cred->nrocred,"G")
                  seven->(ndbAppend())
                  seven->ADHERENTE   := "1813"
                  seven->NRO_CREDIT  := cinco(mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)))
                  seven->NRO_DOCUME  := rdni(mae_cred->codgara)  //strTran(str(mae_cred->codgara),' ','0')
                  seven->TIPO        := xtip
                  seven->SEXO        := xsexo
                  seven->AYN         := xnom
                  seven->DOMICILIO   := xdom
                  seven->CODIGO_COB  := "JG"
                  seven->FECHA_INGR  := myDate()
                  seven->CODIGO_ACT  := "0"
                  seven->AVAL        := "03"
                  seven->BARRIO      := barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
                  seven->LOCALIDAD   := mae_cli->localidad
                  seven->CPOSTAL     := allTrim(str(mae_cli->codpost))
                  seven->PROVINCIA   := "CORDOBA"
                  seven->(ndbunlock())

                  boleAutom(11,mae_cred->codgara)
               //endif
            endif
            ctrl_cre->(ndbAppend())
            replace ctrl_cre->nrocred with mae_cred->nrocred
            replace ctrl_cre->codop   with mae_cred->codop
            replace ctrl_cre->fecing  with myDate()
            replace ctrl_cre->estado  with 1 //seven
            replace ctrl_cre->userid  with n_userid()
            ctrl_cre->(ndbunlock())
            End_TTS()
         endif
      endif
   endif
   caj_cred->(dbSkip())
   Say(caj_cred->(codop+str(nrocred)),maxrow(),1)
endDo
Restore Screen From Scr
Return

Function jMandoAlSeven(xdni,xgar,ss,gg)
local rta:= .f.
local mm
ss:= .t.
gg:= xgar!=nil .and. xgar>0
Mae_Oper->(cmpReturn(mae_cred->codop,,1,.f.)) //aca para creditos en dolares
/*
if mae_oper->moneda==2
   return .f.
endif */
if TotAnti(mae_cred->codop,mae_cred->nrocred)>0
   return .f.
endif
if estaEnSeven(xdni,mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)))
   ss:= .f.
   if xgar!=nil .and. xgar>0
      if estaEnSeven(xgar,mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)))
         Return .f.
      else
         gg:= .t.
      endif
   else
      Return .f.
   endif
else
   gg:= .f.
   if xgar!=nil .and. xgar>0
      if !estaEnSeven(xgar,mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)))
         gg:= .t.
      endif
   endif
endif
if !str(caj_cred->abogado,1)$"0456"
   Rta:= empty(caj_cred->cancela)
else
   if !empty(caj_cred->cancela)
      rta:= .f.
   else
      Rta:= GetMora()>=2
      if !rta
         stacta:= statusacta()
         if str(stacta,1)$"12" //acta sin firmar o acta sin cancelar
            if stacta==2
               cardolar->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
               xdeuda := cardolar->deuda
               xcuotas:= cardolar->cuotas
               xvto   := cardolar->vto
               xsaldo := cardolar->deuda
               xtotpago:= 0
               cobdolar->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
               while cobdolar->(!eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nrocred)))
                  xtotpago+= cobdolar->total
                  cobdolar->(dbSkip())
               enddo
               auxpago:= xtotpago
               xpvto:= ctod('')
               xsaldovenc:= 0
               For i:= 1 to xcuotas
                  xsalcta:= round(xdeuda/xcuotas,2)
                  if auxpago>xsalcta
                     auxpago-=xsalcta
                     xsalcta:= 0
                  else
                     xsalcta-= auxpago
                     auxpago:= 0
                  endif
                  xsalcta:= round(xsalcta,2)
                  if xsalcta>0 .and. xvto<=myDate()-30
                     if empty(xpvto)
                        xpvto:= xvto
                     endif
                     xsaldovenc+= xsalcta
                  endif
                  xvto:= incmonth(xvto,1)
               EndFor
               if !empty(xpvto)
                  //acta vencida
                  rta:= .t.
                  return rta
               endif
            else
               rta:= .t.
               return rta
            endif
         endif
      endif
   endif
endif
Return rta

************************************
Procedure Altas_BJSeven(auto)
local scr:= saveScreen()
local btarj:= {|| !PROPIO$NOPROPIO}
ifnil(@auto,.f.)
if !auto
   if !n_Login()
      Return
   endif
   if !Autorizado("SUPER")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
   If confirm("Confirma altas al SEVEN Acción Judicial?",{"No","Si"})!=2
      return
   endif
endif
GetCAnt()
if cierres->(!bof())
   dCierreAct:= cierres->feccierre
   dCierreAnt:= nCierre(dCierreAct,-1)
   dCierreNext:= nCierre(dCierreAct,1)
else
   Error("Error en archivo de cierres")
   Return
endif
caj_tarj->(dbGoTop())
While caj_tarj->(!eof())
   if caj_tarj->(eval(btarj))
      //hacer un bucle por cada adicional
      tarjetas->(dbSetOrder(2))
      tarjetas->(cmpReturn(caj_tarj->titular,,2,.f.))
      while tarjetas->(!eof() .and. titular==caj_tarj->titular)
         rntarj:= tarjetas->(recno())
         if tarjetas->ctrlseve!="N"
            if bjmandoalseven(caj_Tarj->titular,tarjetas->dni)
               Start_TTS()
               if mae_cli->(cmpReturn(tarjetas->dni,,1,.f.))
                  xnom:= mae_cli->nombre
                  xdom:= mae_cli->domicilio
                  xtip:=  str(mae_cli->tipodoc)
                  xsexo:= mae_cli->sexo
               else
                  xdom:= ""
                  xnom:= ""
                  xtip:= ""
                  xsexo:= ""
               endif
               //if ControlCartas(,,"S",tarjetas->titular)
                  seven->(ndbAppend())
                  seven->ADHERENTE   := "1813"
                  seven->NRO_CREDIT  := cinco(strTran(str(tarjetas->titular),' ','0'))
                  seven->NRO_DOCUME  := rdni(tarjetas->dni)  //strTran(str(tarjetas->titular),' ','0')
                  seven->TIPO        := xtip
                  seven->SEXO        := xsexo
                  seven->AYN         := xnom
                  seven->DOMICILIO   := xdom
                  if tarjetas->titular==tarjetas->dni
                     seven->CODIGO_COB  := "AJ"
                  else
                     seven->CODIGO_COB  := "JG"
                  endif
                  seven->FECHA_INGR  := myDate()
                  seven->CODIGO_ACT  := "0"
                  seven->AVAL        := "03"
                  seven->BARRIO      := barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
                  seven->LOCALIDAD   := mae_cli->localidad
                  seven->CPOSTAL     := allTrim(str(mae_cli->codpost))
                  seven->PROVINCIA   := "CORDOBA"
                  seven->(ndbunlock())

                  boleAutom(3,tarjetas->dni)
               //endif
               if !empty(tarjetas->garante)
                  if mae_cli->(cmpReturn(tarjetas->garante,,1,.f.))
                     xnom:= mae_cli->nombre
                     xdom:= mae_cli->domicilio
                     xtip:=  str(mae_cli->tipodoc)
                     xsexo:= mae_cli->sexo
                  else
                     xdom:= ""
                     xnom:= ""
                     xtip:= ""
                     xsexo:= ""
                  endif
                  //if ControlCartas(,,"G",tarjetas->titular)
                     seven->(ndbAppend())
                     seven->ADHERENTE   := "1813"
                     seven->NRO_CREDIT  := cinco(strTran(str(tarjetas->titular),' ','0'))
                     seven->NRO_DOCUME  := rdni(tarjetas->garante)  //strTran(str(tarjetas->garante),' ','0')
                     seven->TIPO        := xtip
                     seven->SEXO        := xsexo
                     seven->AYN         := xnom
                     seven->DOMICILIO   := xdom
                     seven->CODIGO_COB  := "JG"
                     seven->FECHA_INGR  := myDate()
                     seven->CODIGO_ACT  := "0"
                     seven->AVAL        := "03"
                     seven->BARRIO      := barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
                     seven->LOCALIDAD   := mae_cli->localidad
                     seven->CPOSTAL     := allTrim(str(mae_cli->codpost))
                     seven->PROVINCIA   := "CORDOBA"
                     seven->(ndbunlock())

                     boleAutom(11,tarjetas->garante)
                  //endif
               endif
               ctrl_tar->(ndbAppend())
               replace ctrl_tar->titular with tarjetas->titular
               replace ctrl_tar->fecing  with myDate()
               replace ctrl_tar->estado  with 1 //seven
               replace ctrl_tar->userid  with n_userid()
               ctrl_tar->(ndbunlock())
               End_TTS()
            endif
         endif
         tarjetas->(dbSetOrder(2))
         tarjetas->(dbGoto(rntarj))
         tarjetas->(dbSkip())
      enddo
   endif
   caj_tarj->(dbSkip())
   Say(caj_tarj->titular,maxrow(),1)
endDo
Restore Screen From Scr
Return

Function BJMandoAlSeven(xdni,xadi)
local rta:= .f.
if estaEnSeven(xadi,strtran(str(xdni,8),' ','0'))
   Return .f.
endif
/////////////
if !str(caj_tarj->abogado,1)$"045"
   Rta:= empty(caj_tarj->cancela)
else
   if !empty(caj_tarj->cancela)
      rta:= .f.
   else
      Rta:= GetMoraTarj(xdni,dCierreNext,dCierreAct,.t.,0.10)>=2
   endif
endif
////////////
Return rta




************************************
Procedure Bajas_Seven(auto)
local scr:= saveScreen()
local btarj:= {|| !PROPIO$NOPROPIO}
ifnil(@auto,.f.)
if !auto
   if !n_Login()
      Return
   endif
   if !Autorizado("SUPER")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
   If confirm("Confirma bajas al SEVEN?",{"No","Si"})!=2
      return
   endif
endif
mae_cred->(ordSetFocus(3))
mae_cred->(dbGoTop())
While mae_cred->(!eof())
   if mae_cred->(eval(btarj))
      if !en_ajc(mae_Cred->codop,mae_Cred->nrocred)
         Start_TTS()
         if bajoseven(mae_cred->codsolic)
            if mae_cli->(cmpReturn(mae_cred->codsolic,,1,.f.))
               xnom:= mae_cli->nombre
               xdom:= mae_cli->domicilio
               xtip:=  str(mae_cli->tipodoc)
               xsexo:= mae_cli->sexo
            else
               xdom:= ""
               xnom:= ""
               xtip:= ""
               xsexo:= ""
            endif
            seven->(ndbAppend())
            seven->ADHERENTE   := "1813"
            seven->NRO_CREDIT  := cinco(mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)))
            seven->NRO_DOCUME  := rdni(mae_cred->codsolic)  //strTran(str(mae_cred->codsolic),' ','0')
            seven->TIPO        := xtip
            seven->SEXO        := xsexo
            seven->AYN         := xnom
            seven->DOMICILIO   := xdom
            seven->CODIGO_COB  := "M "
            seven->FECHA_INGR  := myDate()
            seven->CODIGO_ACT  := "1"
            seven->AVAL        := "03"
            seven->BARRIO      := barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
            seven->LOCALIDAD   := mae_cli->localidad
            seven->CPOSTAL     := allTrim(str(mae_cli->codpost))
            seven->PROVINCIA   := "CORDOBA"
            seven->(ndbunlock())

            ctrl_cre->(ndbAppend())
            replace ctrl_cre->nrocred with mae_cred->nrocred
            replace ctrl_cre->codop   with mae_cred->codop
            replace ctrl_cre->fecegr  with myDate()
            replace ctrl_cre->estado  with 1 //seven
            replace ctrl_cre->userid  with n_userid()
            ctrl_cre->(ndbunlock())
         endif
         if !empty(mae_cred->codgara)
            if bajoseven(mae_cred->codgara)
               if mae_cli->(cmpReturn(mae_cred->codgara,,1,.f.))
                  xnom:= mae_cli->nombre
                  xdom:= mae_cli->domicilio
                  xtip:=  str(mae_cli->tipodoc)
                  xsexo:= mae_cli->sexo
               else
                  xdom:= ""
                  xnom:= ""
                  xtip:= ""
                  xsexo:= ""
               endif
               seven->(ndbAppend())
               seven->ADHERENTE   := "1813"
               seven->NRO_CREDIT  := cinco(mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)))
               seven->NRO_DOCUME  := rdni(mae_cred->codgara)  //strTran(str(mae_cred->codgara),' ','0')
               seven->TIPO        := xtip
               seven->SEXO        := xsexo
               seven->AYN         := xnom
               seven->DOMICILIO   := xdom
               seven->CODIGO_COB  := "MG"
               seven->FECHA_INGR  := myDate()
               seven->CODIGO_ACT  := "1"
               seven->AVAL        := "03"
               seven->BARRIO      := barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
               seven->LOCALIDAD   := mae_cli->localidad
               seven->CPOSTAL     := allTrim(str(mae_cli->codpost))
               seven->PROVINCIA   := "CORDOBA"
               seven->(ndbunlock())

               ctrl_cre->(ndbAppend())
               replace ctrl_cre->nrocred with mae_cred->nrocred
               replace ctrl_cre->codop   with mae_cred->codop
               replace ctrl_cre->fecegr  with myDate()
               replace ctrl_cre->estado  with 99 //seven
               replace ctrl_cre->userid  with n_userid()
               ctrl_cre->(ndbunlock())
            endif
         endif
         End_TTS()
      endif
   endif
   mae_cred->(dbSkip())
   Say(mae_cred->(codop+str(nrocred)),maxrow(),1)
endDo
Restore Screen From Scr
Return

Function BajoSeven(xdni)
local rta:= .f.
local btarj:= {|| !PROPIO$NOPROPIO}
if mae_cred->(eval(btarj))
   if GetMora()==0 .or. SaldoCre()<=5
      stacta:= statusacta()
      if str(stacta,1)$"023" //sin acta o con acta firmada al dia o cancelada
         if stacta==2
            cardolar->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
            xdeuda := cardolar->deuda
            xcuotas:= cardolar->cuotas
            xvto   := cardolar->vto
            xsaldo := cardolar->deuda
            xtotpago:= 0
            cobdolar->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
            while cobdolar->(!eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nrocred)))
               xtotpago+= cobdolar->total
               cobdolar->(dbSkip())
            enddo
            auxpago:= xtotpago
            xpvto:= ctod('')
            xsaldovenc:= 0
            For i:= 1 to xcuotas
               xsalcta:= round(xdeuda/xcuotas,2)
               if auxpago>xsalcta
                  auxpago-=xsalcta
                  xsalcta:= 0
               else
                  xsalcta-= auxpago
                  auxpago:= 0
               endif
               xsalcta:= round(xsalcta,2)
               if xsalcta>0 .and. xvto<=myDate()-30
                  if empty(xpvto)
                     xpvto:= xvto
                  endif
                  xsaldovenc+= xsalcta
               endif
               xvto:= incmonth(xvto,1)
            EndFor
            if !empty(xpvto)
               //acta vencida
               rta:= .f.
               return rta
            endif
         endif
         rta:= estaEnSeven(xdni,mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)))
      endif
   endif
endif
Return rta

************************************
Procedure Bajas_SBlue(auto)
local scr:= saveScreen(),dCierreAct
local btarj:= {|| !PROPIO$NOPROPIO}
ifnil(@auto,.f.)
if !auto
   if !n_Login()
      Return
   endif
   if !Autorizado("SUPER")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
   If confirm("Confirma bajas del SEVEN de Facil Card?",{"No","Si"})!=2
      return
   endif
endif
GetCAnt()
if cierres->(!bof())
   dCierreAct:= cierres->feccierre
else
   Error("Error en archivo de cierres")
   Return
endif
tarjetas->(ordSetFocus(2))
tarjetas->(dbGoTop())
While tarjetas->(!eof())
   if tarjetas->(eval(btarj))
      if !en_ajt(tarjetas->titular,,tarjetas->ntarj)
         Start_TTS()
         if bBajoSeven(tarjetas->titular,dCierreAct,,tarjetas->dni)
            if mae_cli->(cmpReturn(tarjetas->dni,,1,.f.))
               xnom:= mae_cli->nombre
               xdom:= mae_cli->domicilio
               xtip:=  str(mae_cli->tipodoc)
               xsexo:= mae_cli->sexo
            else
               xdom:= ""
               xnom:= ""
               xtip:= ""
               xsexo:= ""
            endif
            seven->(ndbAppend())
            seven->ADHERENTE   := "1813"
            seven->NRO_CREDIT  := cinco(strTran(str(tarjetas->titular),' ','0'))
            seven->NRO_DOCUME  := rdni(tarjetas->dni)  //strTran(str(tarjetas->titular),' ','0')
            seven->TIPO        := xtip
            seven->SEXO        := xsexo
            seven->AYN         := xnom
            seven->DOMICILIO   := xdom
            seven->CODIGO_COB  := "M "
            seven->FECHA_INGR  := myDate()
            seven->CODIGO_ACT  := "1"
            seven->AVAL        := "03"
            seven->BARRIO      := barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
            seven->LOCALIDAD   := mae_cli->localidad
            seven->CPOSTAL     := allTrim(str(mae_cli->codpost))
            seven->PROVINCIA   := "CORDOBA"
            seven->(ndbunlock())

            ctrl_tar->(ndbAppend())
            replace ctrl_tar->titular with tarjetas->titular
            replace ctrl_tar->fecegr  with myDate()
            replace ctrl_tar->estado  with 1 //seven
            replace ctrl_tar->userid  with n_userid()
            ctrl_tar->(ndbunlock())
         endif
         if !empty(tarjetas->garante)
            if bBajoSeven(tarjetas->titular,dCierreAct,tarjetas->garante,tarjetas->dni)
               if mae_cli->(cmpReturn(tarjetas->garante,,1,.f.))
                  xnom:= mae_cli->nombre
                  xdom:= mae_cli->domicilio
                  xtip:=  str(mae_cli->tipodoc)
                  xsexo:= mae_cli->sexo
               else
                  xdom:= ""
                  xnom:= ""
                  xtip:= ""
                  xsexo:= ""
               endif
               seven->(ndbAppend())
               seven->ADHERENTE   := "1813"
               seven->NRO_CREDIT  := cinco(strTran(str(tarjetas->titular),' ','0'))
               seven->NRO_DOCUME  := rdni(tarjetas->garante) //strTran(str(tarjetas->garante),' ','0')
               seven->TIPO        := xtip
               seven->SEXO        := xsexo
               seven->AYN         := xnom
               seven->DOMICILIO   := xdom
               seven->CODIGO_COB  := "MG"
               seven->FECHA_INGR  := myDate()
               seven->CODIGO_ACT  := "1"
               seven->AVAL        := "03"
               seven->BARRIO      := barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
               seven->LOCALIDAD   := mae_cli->localidad
               seven->CPOSTAL     := allTrim(str(mae_cli->codpost))
               seven->PROVINCIA   := "CORDOBA"
               seven->(ndbunlock())

               ctrl_tar->(ndbAppend())
               replace ctrl_tar->titular with tarjetas->titular
               replace ctrl_tar->fecegr  with myDate()
               replace ctrl_tar->estado  with 99 //seven
               replace ctrl_tar->userid  with n_userid()
               ctrl_tar->(ndbunlock())
            endif
         endif
         End_TTS()
      endif
   endif
   tarjetas->(dbSkip())
   Say(str(tarjetas->titular),maxrow(),1)
endDo
Restore Screen From Scr
Return

******************
Function bBajoSeven(xdni,dCierreAct,xgar,xadi)
local rta:= .f.
local xPagos:= 0
local btarj:= {|| !PROPIO$NOPROPIO}
if estaEnSeven(xadi,strtran(str(xdni,8),' ','0')) .or. (xgar!=nil .and. estaEnSeven(xgar,strtran(str(xdni,8),' ','0')))
   xAjustes:= 0
   xDescu:= 0
   xPagos:= PagosTarj(xdni,myDate(),dCierreAct,@xAjustes,@xDescu)
   liquida->(cmpReturn(str(xdni+1,8),,2,.t.))
   liquida->(ordSetFocus(2))
   liquida->(dbSkip(-1))
   While liquida->(!Bof() .and. titular==xdni)
      If liquida->(eval(btarj))
         exit
      endif
      liquida->(dbSkip(-1))
   endDo
   liquida->(ordSetFocus(1))
   if liquida->titular==xdni .and. liquida->(eval(btarj))
      if liquida->feccierre<dCierreAct
         rta:= .t.
      else
         rta:= xPagos+xAjustes+xDescu>=Liquida->Sald_Act*.95 .or. Liquida->Sald_Act<=5
      endif
   endif
endif
Return rta

************************************
Procedure Bajas_SJBlue(auto)
local scr:= saveScreen(),dCierreAct
local btarj:= {|| !PROPIO$NOPROPIO}
ifnil(@auto,.f.)
if !auto
   if !n_Login()
      Return
   endif
   if !Autorizado("SUPER")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
   If confirm("Confirma bajas del SEVEN de Facil Card (A.J.)?",{"No","Si"})!=2
      return
   endif
endif
caj_tarj->(dbGoTop())
While caj_tarj->(!eof())
   if caj_tarj->(eval(btarj))
      tarjetas->(dbSetOrder(2))
      tarjetas->(cmpReturn(caj_tarj->titular,,2,.f.))
      while tarjetas->(!eof() .and. titular==caj_tarj->titular)
         Start_TTS()
         if bJBajoSeven(tarjetas->titular,,tarjetas->dni)
            if mae_cli->(cmpReturn(tarjetas->dni,,1,.f.))
               xnom:= mae_cli->nombre
               xdom:= mae_cli->domicilio
               xtip:=  str(mae_cli->tipodoc)
               xsexo:= mae_cli->sexo
            else
               xdom:= ""
               xnom:= ""
               xtip:= ""
               xsexo:= ""
            endif
            seven->(ndbAppend())
            seven->ADHERENTE   := "1813"
            seven->NRO_CREDIT  := cinco(strTran(str(tarjetas->titular),' ','0'))
            seven->NRO_DOCUME  := rdni(tarjetas->dni)  //strTran(str(tarjetas->titular),' ','0')
            seven->TIPO        := xtip
            seven->SEXO        := xsexo
            seven->AYN         := xnom
            seven->DOMICILIO   := xdom
            seven->CODIGO_COB  := "AJ"
            seven->FECHA_INGR  := myDate()
            seven->CODIGO_ACT  := "1"
            seven->AVAL        := "03"
            seven->BARRIO      := barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
            seven->LOCALIDAD   := mae_cli->localidad
            seven->CPOSTAL     := allTrim(str(mae_cli->codpost))
            seven->PROVINCIA   := "CORDOBA"
            seven->(ndbunlock())

            ctrl_tar->(ndbAppend())
            replace ctrl_tar->titular with tarjetas->titular
            replace ctrl_tar->fecegr  with myDate()
            replace ctrl_tar->estado  with 1 //seven
            replace ctrl_tar->userid  with n_userid()
            ctrl_tar->(ndbunlock())
         endif
         if !empty(tarjetas->garante)
            if bJBajoSeven(tarjetas->titular,tarjetas->garante)
               if mae_cli->(cmpReturn(tarjetas->garante,,1,.f.))
                  xnom:= mae_cli->nombre
                  xdom:= mae_cli->domicilio
                  xtip:=  str(mae_cli->tipodoc)
                  xsexo:= mae_cli->sexo
               else
                  xdom:= ""
                  xnom:= ""
                  xtip:= ""
                  xsexo:= ""
               endif
               seven->(ndbAppend())
               seven->ADHERENTE   := "1813"
               seven->NRO_CREDIT  := cinco(strTran(str(tarjetas->titular),' ','0'))
               seven->NRO_DOCUME  := rdni(tarjetas->garante)  //strTran(str(tarjetas->garante),' ','0')
               seven->TIPO        := xtip
               seven->SEXO        := xsexo
               seven->AYN         := xnom
               seven->DOMICILIO   := xdom
               seven->CODIGO_COB  := "JG"
               seven->FECHA_INGR  := myDate()
               seven->CODIGO_ACT  := "1"
               seven->AVAL        := "03"
               seven->BARRIO      := barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
               seven->LOCALIDAD   := mae_cli->localidad
               seven->CPOSTAL     := allTrim(str(mae_cli->codpost))
               seven->PROVINCIA   := "CORDOBA"
               seven->(ndbunlock())

               ctrl_tar->(ndbAppend())
               replace ctrl_tar->titular with tarjetas->titular
               replace ctrl_tar->fecegr  with myDate()
               replace ctrl_tar->estado  with 99 //seven
               replace ctrl_tar->userid  with n_userid()
               ctrl_tar->(ndbunlock())
            endif
         endif
         End_TTS()
         tarjetas->(dbSkip())
      enddo
   endif
   caj_tarj->(dbSkip())
   Say(str(caj_tarj->titular),maxrow(),1)
endDo
Restore Screen From Scr
Return

******************
Function bJBajoSeven(xdni,xgar,xadi)
local rta:= .f.
local xPagos:= 0
if xgar!=nil
   if estaEnSeven(xgar,strtran(str(xdni,8),' ','0'))
      rta:= !empty(caj_tarj->cancela)
   endif
else
   if estaEnSeven(xadi,strtran(str(xdni,8),' ','0'))
      rta:= !empty(caj_tarj->cancela)
   endif
endif
Return rta

************************************
Procedure Bajas_JSeven(auto)
local scr:= saveScreen(),dCierreAct
local btarj:= {|| !PROPIO$NOPROPIO}
ifnil(@auto,.f.)
if !auto
   if !n_Login()
      Return
   endif
   if !Autorizado("SUPER")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
   If confirm("Confirma bajas del SEVEN de Creditos (A.J.)?",{"No","Si"})!=2
      return
   endif
endif
caj_cred->(dbGoTop())
While caj_cred->(!eof())
   if caj_cred->(eval(btarj))
      if mae_cred->(cmpReturn(caj_cred->(codop+str(nrocred)),,3,.f.))
         Start_TTS()
         if JBajoSeven(mae_cred->codsolic)
            if mae_cli->(cmpReturn(mae_cred->codsolic,,1,.f.))
               xnom:= mae_cli->nombre
               xdom:= mae_cli->domicilio
               xtip:=  str(mae_cli->tipodoc)
               xsexo:= mae_cli->sexo
            else
               xdom:= ""
               xnom:= ""
               xtip:= ""
               xsexo:= ""
            endif
            seven->(ndbAppend())
            seven->ADHERENTE   := "1813"
            seven->NRO_CREDIT  := cinco(mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)))
            seven->NRO_DOCUME  := rdni(mae_cred->codsolic)  //strTran(str(mae_cred->codsolic),' ','0')
            seven->TIPO        := xtip
            seven->SEXO        := xsexo
            seven->AYN         := xnom
            seven->DOMICILIO   := xdom
            seven->CODIGO_COB  := "AJ"
            seven->FECHA_INGR  := myDate()
            seven->CODIGO_ACT  := "1"
            seven->AVAL        := "03"
            seven->BARRIO      := barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
            seven->LOCALIDAD   := mae_cli->localidad
            seven->CPOSTAL     := allTrim(str(mae_cli->codpost))
            seven->PROVINCIA   := "CORDOBA"
            seven->(ndbunlock())

            ctrl_cre->(ndbAppend())
            replace ctrl_cre->nrocred with mae_cred->nrocred
            replace ctrl_cre->codop   with mae_cred->codop
            replace ctrl_cre->fecegr  with myDate()
            replace ctrl_cre->estado  with 1 //seven
            replace ctrl_cre->userid  with n_userid()
            ctrl_cre->(ndbunlock())
         endif
         if !empty(mae_cred->codgara)
            if JBajoSeven(mae_cred->codsolic,mae_Cred->codgara)
               if mae_cli->(cmpReturn(mae_cred->codgara,,1,.f.))
                  xnom:= mae_cli->nombre
                  xdom:= mae_cli->domicilio
                  xtip:=  str(mae_cli->tipodoc)
                  xsexo:= mae_cli->sexo
               else
                  xdom:= ""
                  xnom:= ""
                  xtip:= ""
                  xsexo:= ""
               endif
               seven->(ndbAppend())
               seven->ADHERENTE   := "1813"
               seven->NRO_CREDIT  := cinco(mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)))
               seven->NRO_DOCUME  := rdni(mae_cred->codgara) //strTran(str(mae_cred->codgara),' ','0')
               seven->TIPO        := xtip
               seven->SEXO        := xsexo
               seven->AYN         := xnom
               seven->DOMICILIO   := xdom
               seven->CODIGO_COB  := "JG"
               seven->FECHA_INGR  := myDate()
               seven->CODIGO_ACT  := "1"
               seven->AVAL        := "03"
               seven->BARRIO      := barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
               seven->LOCALIDAD   := mae_cli->localidad
               seven->CPOSTAL     := allTrim(str(mae_cli->codpost))
               seven->PROVINCIA   := "CORDOBA"
               seven->(ndbunlock())

               ctrl_cre->(ndbAppend())
               replace ctrl_cre->nrocred with mae_cred->nrocred
               replace ctrl_cre->codop   with mae_cred->codop
               replace ctrl_cre->fecegr  with myDate()
               replace ctrl_cre->estado  with 99 //seven
               replace ctrl_cre->userid  with n_userid()
               ctrl_cre->(ndbunlock())
            endif
         endif
         End_TTS()
      endif
   endif
   caj_cred->(dbSkip())
   Say(caj_cred->(codop+str(nrocred)),maxrow(),1)
endDo
Restore Screen From Scr
Return

******************
Function JBajoSeven(xdni,xgar)
local rta:= .f.
local xPagos:= 0
local _rn:= 0
if xgar!=nil
   if estaEnSeven(xgar,mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)))
      if !empty(caj_cred->cancela)
         rta:= .t.
      else
         if str(caj_cred->abogado,1)$"0456"
            //rta := mae_cred->cuotadeu<=0 cambiado el 17/01/2006
            if GetMora()==0 .or. SaldoCre()<=5
	       //ver si tiene acta
               stacta:= statusacta()
               if str(stacta,1)$"023" //sin acta o con acta firmada al dia o cancelada
                  if stacta==2
                     cardolar->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
                     xdeuda := cardolar->deuda
                     xcuotas:= cardolar->cuotas
                     xvto   := cardolar->vto
                     xsaldo := cardolar->deuda
                     xtotpago:= 0
                     cobdolar->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
                     while cobdolar->(!eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nrocred)))
                        xtotpago+= cobdolar->total
                        cobdolar->(dbSkip())
                     enddo
                     auxpago:= xtotpago
                     xpvto:= ctod('')
                     xsaldovenc:= 0
                     For i:= 1 to xcuotas
                        xsalcta:= round(xdeuda/xcuotas,2)
                        if auxpago>xsalcta
                           auxpago-=xsalcta
                           xsalcta:= 0
                        else
                           xsalcta-= auxpago
                           auxpago:= 0
                        endif
                        xsalcta:= round(xsalcta,2)
                        if xsalcta>0 .and. xvto<=myDate()-30
                           if empty(xpvto)
                              xpvto:= xvto
                           endif
                           xsaldovenc+= xsalcta
                        endif
                        xvto:= incmonth(xvto,1)
                     EndFor
                     if !empty(xpvto)
                        //acta vencida
                        rta:= .f.
                     endif
                  endif
		  rta:= .t.
               else
	          rta:= .f.	
               endif
	       
	    else
	       rta:= .f.
	    endif	    
         endif
      endif
   endif
else
   if estaEnSeven(xdni,mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)))
      if !empty(caj_cred->cancela)
         rta:= .t.
      else
         if str(caj_cred->abogado,1)$"0456"
            //rta := mae_cred->cuotadeu<=0 cambiado el 17/01/2006
            if GetMora()==0 .or. SaldoCre()<=5
	       //ver si tiene acta
               stacta:= statusacta()
               if str(stacta,1)$"023" //sin acta o con acta firmada al dia o cancelada
                  if stacta==2
                     cardolar->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
                     xdeuda := cardolar->deuda
                     xcuotas:= cardolar->cuotas
                     xvto   := cardolar->vto
                     xsaldo := cardolar->deuda
                     xtotpago:= 0
                     cobdolar->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
                     while cobdolar->(!eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nrocred)))
                        xtotpago+= cobdolar->total
                        cobdolar->(dbSkip())
                     enddo
                     auxpago:= xtotpago
                     xpvto:= ctod('')
                     xsaldovenc:= 0
                     For i:= 1 to xcuotas
                        xsalcta:= round(xdeuda/xcuotas,2)
                        if auxpago>xsalcta
                           auxpago-=xsalcta
                           xsalcta:= 0
                        else
                           xsalcta-= auxpago
                           auxpago:= 0
                        endif
                        xsalcta:= round(xsalcta,2)
                        if xsalcta>0 .and. xvto<=myDate()-30
                           if empty(xpvto)
                              xpvto:= xvto
                           endif
                           xsaldovenc+= xsalcta
                        endif
                        xvto:= incmonth(xvto,1)
                     EndFor
                     if !empty(xpvto)
                        //acta vencida
                        rta:= .f.
                     endif
                  endif
		  rta:= .t.
               else
	          rta:= .f.	
               endif
	       
	    else
	       rta:= .f.
	    endif	    
         endif
      endif
   endif
endif
/*
if rta
   if str(caj_cred->abogado,1)$"0456"
      stacta:= statusacta()
      if str(stacta,1)$"023" //sin acta o con acta firmada al dia o cancelada
         if stacta==2
            cardolar->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
            xdeuda := cardolar->deuda
            xcuotas:= cardolar->cuotas
            xvto   := cardolar->vto
            xsaldo := cardolar->deuda
            xtotpago:= 0
            cobdolar->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
            while cobdolar->(!eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nrocred)))
               xtotpago+= cobdolar->total
               cobdolar->(dbSkip())
            enddo
            auxpago:= xtotpago
            xpvto:= ctod('')
            xsaldovenc:= 0
            For i:= 1 to xcuotas
               xsalcta:= round(xdeuda/xcuotas,2)
               if auxpago>xsalcta
                  auxpago-=xsalcta
                  xsalcta:= 0
               else
                  xsalcta-= auxpago
                  auxpago:= 0
               endif
               xsalcta:= round(xsalcta,2)
               if xsalcta>0 .and. xvto<=myDate()-30
                  if empty(xpvto)
                     xpvto:= xvto
                  endif
                  xsaldovenc+= xsalcta
               endif
               xvto:= incmonth(xvto,1)
            EndFor
            if !empty(xpvto)
               //acta vencida
               rta:= .f.
            else
               rta:= .t.
            endif
         else
            rta:= .t.
         endif
      else
         rta:= .f.
      endif
   endif
endif
*/
if rta
   //ver si es una refinanciacion
   if reficred->(cmpreturn(mae_cred->(codop+str(nrocred,10)),,1,.f.))
      _rn:= mae_cred->(recno())
      if mae_cred->(cmpreturn(reficred->(ncodop+str(nnrocred,10)),,3,.f.))
         if PrimCuotAdeu() <= reficred->cuotpagas
            rta:= .f.
         endif
      endif
      mae_cred->(dbgoto(_rn))
   endif
endif
Return rta


***************
Function Carga_Disco(auto)
local scr:= saveScreen(),scr2
local nFec:= myDate(),error1:= error2:= .f.,uni
While .t.
   error1:=nerror2:= .f.
   uni:= "A"
   ifnil(@auto,.f.)
   if !auto
      nRecu(10,10,13,70)
      @ 11,11 Say "Fecha:" Get nFec Valid !Empty(nFec)
      Read
      if lastkey()==27
         exit
      endif
   endif
   uni:= "F"
   if !Seven->(cmpReturn(dtos(nfec),,1,.f.))
      error("FECHA SIN MOVIMIENTOS","VERIFIQUE!!!")
      error1:= .t.
      LOOP
   endif
   Save Screen to scr2
   ErrorZ("COPIANDO ALTAS Y BAJAS")
   select seven
   Copy To ('/datos/seven/novedad.dbf') While SEVEN->FECHA_INGR==nfec For !delete()
   mntfloppy(.t.)
   Copy File /datos/seven/novedad.dbf To /mnt/floppy/novedad.dbf
   mntfloppy(.f.)
   Restore Screen from scr2
   Close Data
   Error("PROCESO DE COPIA FINALIZO OK")
   Close Data
   if auto
      exit
   endif
enddo
Return


****************************************************
* Listado de Cancelados de Acción Judicial en SEVEN
****************************************************
Procedure cance_seven
private pan1,conhoj,pone1:=pone2:= '',xcs:=' ',fech1:=fech2:=myDate()
save screen to pan1
nrecu(4,10,6,70)
@ 5,12 say " LISTADO DE CANCELADOS DE ACCION JUDICIAL EN SEVEN"
nrecu(10,18,13,70)
@ 11,20 say "Ingrese fecha comienzo de Período    : " get fech1
@ 12,20 say "Ingrese fecha finalización de Período: " get fech2  valid (fech2>=fech1)
Read
if lastkey()<>27
   startprn(,1)
   sele Caj_cred
   go top
   conhoj=0
   tit_seve()
   do while !eof()
      if prow()>67
          tit_seve()
      endif
      pone1=" "
      pone2=" "
      if cancela>=fech1 .and. cancela<=fech2
         sele mae_cred
         set order to 3
         dbseek(caj_cred->(codop+str(nrocred)),.f.)
         If EstaEnSeven(CodSolic,mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)))
                     pone1=" SEVEN"
         endif
         If EstaEnSeven(CodGara,mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)))
                     pone2=" SEVEN"
         endif
         If pone1=" SEVEN" .or. pone2=" SEVEN"
             ? " "+codop+" "+str(nrocred,10)+" "+str(codsolic,8)+"   "+mae_cli->(cmpreturn(mae_cred->codsolic,{|| nombre},1,.f.))+" "+dtoc(caj_cred->cancela)+pone1
             if codgara<>0
                  ? "                "+str(codgara,8)+"   "+mae_cli->(cmpreturn(mae_cred->codgara,{|| nombre},1,.f.))+"         "+pone2
             endif
         endif
      endif
      sele caj_cred
      skip
   enddo
eject
endprn()
endif
restore screen from pan1
Return

procedure tit_seve()
conhoj=conhoj+1
if conhoj>1
   eject
endif
? nexpande(" CANCELADOS DE ACCION JUDICIAL EN SEVEN")
? nnegrita(empresa)+"                                                    HOJA: "+str(conhoj,3)
? "         Cancelados de A. J. en Seven en el Período: "+dtoc(fech1)+" al "+dtoc(fech2)
? " "
? Replicate('-',80)
?" CodOp. NroCred.    DNI                 Nombre                Fecha Cancel."
? Replicate('-',80)
return



********************************
Function ABM_BSEVEN()
Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"CRED."               ,"M","CRED"           ,"@!"        ,".T.",".T.",Nil  })
aAdd(aDatos,{"DNI"                 ,"M","DOC"            ,"@!"        ,".T.",".T.",Nil  })
aAdd(aDatos,{"NOMBRE"              ,"M","APE"            ,"@!"        ,".T.",".T.",Nil  })
aAdd(aDatos,{"DOMICILIO"           ,"M","DOM"            ,"@!"        ,".T.",".T.",Nil  })
aAdd(aDatos,{"TIPO"                ,"M","QUIEN"          ,"@!"        ,".T.",".T.",Nil  })
aAdd(aDatos,{"VIGENCIA"            ,"M","VIGENCIA"       ,"@!"        ,".T.",".T.",Nil  })

aAdd(aIndices,{"FECHA:",1,'',.t.,.t.})

if !n_Login()
   Return
endif
if !Autorizado("SUPER")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
bajas->(abmTabla(,,,,aDatos,1,,aIndices))

Return

********************************
Function ABM_ABSEVEN()
Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"CRED."               ,"M","NRO_CREDIT"          ,"@!"        ,".T.",".T.",Nil  })
aAdd(aDatos,{"TIPO;3-DNI"          ,"M","TIPO"                ,"@!"        ,".T.",".T.",Nil  })
aAdd(aDatos,{"DNI"                 ,"M","NRO_DOCUME"          ,"@!"        ,".T.",".T.",Nil  })
aAdd(aDatos,{"SEXO"                ,"M","SEXO"                ,"@!"        ,".T.",".T.",Nil  })
aAdd(aDatos,{"NOMBRE"              ,"M","AYN"                 ,"@!"        ,".T.",".T.",Nil  })
aAdd(aDatos,{"DOMICILIO"           ,"M","DOMICILIO"           ,"@!"        ,".T.",".T.",Nil  })
aAdd(aDatos,{"TIPO"                ,"M","CODIGO_COB"          ,"@!"        ,".T.",".T.",Nil  })
aAdd(aDatos,{"VIGENCIA"            ,"M","FECHA_INGR"          ,""        ,".T.",".T.",Nil  })
aAdd(aDatos,{"0-ALTA;1-BAJA"       ,"M","CODIGO_ACT"          ,"@!"        ,".T.",".T.",Nil  })

aAdd(aIndices,{"FECHA:",1,'',.t.,.t.})

if !n_Login()
   Return
endif
if !Autorizado("SUPER")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
seven->(abmTabla(,,,,aDatos,1,,aIndices))

Return

///LISTADO NUEVO DE SEVEN

Function lisSeven(xmodo,auto)

data1:= data2:= myDate()
cconf:= "S"

   aob:= xmodo //"A o B"

   select seven
   dbSeek(dtos(fstday(data1)),.t.)
   auxi:= "'"+dtos(lstday(data1))+"'"
   if aob=="A"
      index on nro_Credit to /datos/seven/seven1 while dtos(FECHA_INGR)<=&auxi For codigo_Act=="0"
   else
      index on nro_Credit to /datos/seven/seven1 while dtos(FECHA_INGR)<=&auxi For codigo_Act=="1"
   endif
   go top
   data1:= fecha_ingr

   ifnil(@auto,.f.)
   if !auto
      StartPrn(,1)
   else
      StartPrn(.f.,1)
   endif
   MSel(0)
   SetComp(.T.)
   TituSeven(AoB)


while !eof()
     If Prow() > 41
         If AoB=='A'
            ? "+-------------------------------------------------------------------------------------------------------------------------+"
         ElseIf AoB=='B'
            ? "                   +--------------------------------------------------------------------------------------+"
         EndIf
         PieSeven()
         Eject
         TituSeven(AoB)
      EndIf


      if aob=="A" .and. codigo_Act=="0"
         ? "¦  "+Sexo+" ¦ "+SubStr(ayn,1,28)+" ¦ "+left(Domicilio,25)+"   ¦    "+TIPO+" ¦ "+Nro_Docume+"  ¦ "+left(Nro_Credit,10)+" ¦    "+codigo_cob+"    ¦   "+aval+"  ¦     ¦"
      endif
      if aob=="B" .and. codigo_Act=="1"
         ? "                   ¦     ¦  "+Sexo+"  ¦ "+SubStr(ayn,1,28)+"              ¦ "+Nro_Docume+"  ¦ "+LEFT(Nro_Credit,10)+" ¦     ¦"
      endif
      Skip
   EndDo
   If AoB=='A'
      Do while Prow() < 42
         ? "¦    ¦                              ¦                             ¦      ¦           ¦            ¦          ¦      ¦     ¦"
      Enddo
      ? "+-------------------------------------------------------------------------------------------------------------------------+"
   Else
      Do while Prow() < 42
         ? "                   ¦     ¦     ¦                                           ¦           ¦            ¦     ¦"
      Enddo
         ? "                   +--------------------------------------------------------------------------------------+"
   EndIf
   PieSeven()
   Eject
   SetComp(.F.)
   if !auto
      EndPrn()
   else
      EndPrn(2,.f.)
   endif
   //TSEVE->(NUSE())
   SEVEN->(NUSE())
Return

***********

Function TituSeven(AB)
   If AB=='A'
      Movim:='  A L T A S '
   Else
      Movim:='  B A J A S '
   EndIf
   ? "                                                                                                          "
   ? "                                                                                                          "
   ? "                                                                                                          "
   ? "                                                                                                          "
   ? "                                                                                                          "
   ? "                                                                                                          "
   ? "Señores de                                                                                                Adherente Nº 1813 "
   ? "SEVEN S.R.L.                                                                                          Córdoba  : "+ DTOC(myDate())
   ? "CORDOBA                                                                        "
   ? ""
   ? "Comunicamos a ustedes las siguientes "+Movim+" registradas durante el mes de "+tMes(data1)+" de "+str(year(data1),4)+" para ser publicadas mediante"
   ? "el Servicio de Deudores Morosos, de uso confidencial y estrictamente resevado para Adherentes."
   ?
   ?
   If AB=='A'
      ? "+-------------------------------------------------------------------------------------------------------------------------+"
      ? "¦SEXO¦      APELLIDO Y NOMBRE       ¦          DOMICILIO          ¦ TIPO ¦ DOCUMENTO ¦ Nº CREDITO ¦ GESTION  ¦ AVAL ¦ USO ¦"
      ? "¦    ¦                              ¦                             ¦      ¦ IDENTIDAD ¦            ¦ COBRANZA ¦      ¦ INT.¦"
      ? "+----+------------------------------+-----------------------------+------+-----------+------------+----------+------+-----¦"
   Else
      ? "                   +--------------------------------------------------------------------------------------+"
      ? "                   ¦ USO ¦ SEXO¦            APELLIDO Y NOMBRE              ¦ DOCUMENTO ¦ Nº CREDITO ¦ USO ¦"
      ? "                   ¦ INT.¦     ¦                                           ¦ IDENTIDAD ¦            ¦ INT.¦"
      ? "                   +-----+-----+-------------------------------------------+-----------+------------+-----¦"
   Endif
Return Nil

**********

Procedure PieSeven
   ?      ""
   ?      "Observaciones:_____________________________________________________________________________________________________________"
   ?      "                                                                                                                           "
   ?      "---------------------------------------------------------------------------------------------------------------------------"
   ?      ""
   ?      ""
   ?      "        +--------------------------------------+"
   ?      "        ¦           Para Uso Interno           ¦"
   ?      "        +--------------------------------------¦"
   ?      "        ¦ Ingreso:                             ¦"
   ?      "        +--------------------------------------¦"
   ?      "        ¦          ¦    F.A.M.   ¦   Proceso   ¦"
   ?      "        +----------+-------------+-------------¦"
   ?      "        ¦ Controlo ¦             ¦             ¦"
   ?      "        ¦          ¦             ¦             ¦"
   ?      "        +--------------------------------------¦                                    ----------------------------------     "
   ?      "        ¦ Planilla Nº                          ¦                                              Firma y Sello                "
   ?      "        +--------------------------------------+                                                                           "
Return




Function GetAltaBaja(cC)
   Local cRta:=Space(5)
   Do Case
      Case cC='A'
         cRta := 'Altas'
      Case cC='A'
         cRta := 'Bajas'
   EndCase
Return cRta


procedure mandocred()

   if mae_cli->(cmpReturn(mae_cred->codsolic,,1,.f.))
      xnom:= mae_cli->nombre
      xdom:= mae_cli->domicilio
      xtip:=  str(mae_cli->tipodoc)
      xsexo:= mae_cli->sexo
   else
      xdom:= ""
      xnom:= ""
      xtip:= ""
      xsexo:= ""
   endif

   seven->(ndbAppend())
   seven->ADHERENTE   := "1813"
   seven->NRO_CREDIT  := cinco(mae_cred->(padl(alltrim(str(nrocred)),6,'0')+'/'+alltrim(codop)))
   seven->NRO_DOCUME  := rdni(mae_cred->codsolic) //strTran(str(mae_cred->codsolic),' ','0')
   seven->TIPO        := xtip
   seven->SEXO        := xsexo
   seven->AYN         := xnom
   seven->DOMICILIO   := xdom
   seven->CODIGO_COB  := "M "
   seven->FECHA_INGR  := myDate()
   seven->CODIGO_ACT  := "0"
   seven->AVAL        := "03"
   seven->BARRIO      := barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
   seven->LOCALIDAD   := mae_cli->localidad
   seven->CPOSTAL     := allTrim(str(mae_cli->codpost))
   seven->PROVINCIA   := "CORDOBA"
   seven->(ndbunlock())

   boleAutom(3,mae_Cred->codsolic)

return
