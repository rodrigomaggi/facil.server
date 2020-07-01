#include "print.ch"
#include "inkey.ch"
#define ctx color ngetcolor(6)

Procedure DiscoFamily()
Local r
Local reng
Local txt
Local cTipoMov
Local nDNI
Local cTipoAfi
Local nDNIAfi
Local cNombreAfi
Local cTarjeta
Local cVencim
Local nImporte
Local nPorcent
Local tImporte
Local tAPagar
Local xok
Local fn:= ""
fn:= "DB"+str(year(myDate()),4)+str(month(myDate()),2)+".TXT"
__CopyFile( "A:\"+fn, "F:\SISTEMA\"+fn )
if file(fn)
   txt:= memoread("DB200101.TXT")
   for r:= 1 to mlcount(txt,98)
      reng:= memoline(txt,98,r)
      cTipoMov:= substr(reng,1,1)
      nDNI:= val(substr(reng,2,8))
      cTipoAfi:= substr(reng,10,1)
      nDNIAfi:= val(substr(reng,11,8))
      cNombreAfi:= substr(reng,19,40)
      cTarjeta:= substr(reng,59,14)
      cVencim:= substr(reng,73,6)
      nImporte:= val(substr(reng,79,10))
      nPorcent:= val(substr(reng,89,10))
      //control de lectura de datos
      xok:= cTipoMov$"AB" ;
            .and. cTipoAfi$"TCHA" ;
            .and. nDni>0 ;
            .and. ndniafi>0 ;
            .and. !empty(cNombreAfi) ;
            .and. !empty(cTarjeta) ;
            .and. !empty(cVencim) ;
            .and. if(cTipoAfi=="T",ndni==ndniafi,ndni<>ndniafi) ;
            .and. nImporte>0 ;
            .and. nPorcent>0
      if xok
         //controlar datos del titular
         if !tarjetas->(cmpreturn(ndni,,1,.f.))
            Error("Titular no tiene tarjeta")
            xok:= .f.
         endif
      else
         Error("Error en datos")
      endif
      if xok
         cTarjeta:= substr(cTarjeta,1,2)+"-"+substr(cTarjeta,3,2)+"-"+substr(cTarjeta,5,8)+"-"+substr(cTarjeta,13,2)
         if cTipoMov=="A"
            //es una alta
            //controlar fecha de vencimiento de la tarjeta y numero de tarjeta
            if left(tarjetas->ntarj,17)==cTarjeta
               if left(dtos(tarjetas->venc),6)<>substr(cVencim,3,4)+left(cVencim,2)
                  Error("Error en vencimiento de tarjeta")
                  xok:= .f.
               endif
            else
               Error("Error en numero de tarjeta")
               xok := .f.
            endif
            if xok
               //verificar que no este en legales
               if en_ajt(ndni)
                  Error("Tarjeta en legales")
                  xok:= .f.
               else
                  //verificar creditos en legales
                  mae_Cred->(dbSetOrder(1))
                  mae_Cred->(dbSeek(ndni,.f.))
                  while mae_cred->(!Eof() .and. codsolic==ndni)
                     if mae_Cred->propio$"S "
                        if en_ajc(mae_cred->codop,mae_cred->nrocred)
                           error("Credito en legales")
                           xok:= .f.
                           exit
                        endif
                     endif
                     mae_Cred->(dbSkip())
                  enddo
               endif
               if xok
                  //verificar que no este en boletin
                  boletin->(dbSetOrder(1))
                  boletin->(dbSeek(cTarjeta,.t.))
                  if left(boletin->ntarj,17)==cTarjeta
                     Error("Tarjeta en boletin")
                     xok:= .f.
                  endif
               endif
               if xok
                  //verificar que no este de alta anteriormente.
                  carg_Afi->(dbSetOrder(1))
                  if carg_afi->(dbSeek(str(ndni,8)+str(500,5)+str(ndniafi,8),.f.))
                     carg_afi->(nrlock())
                  else
                     carg_afi->(ndbAppend())
                  endif
                  carg_afi->USERID  := n_userid()
                  carg_afi->TITULAR := ndni
                  carg_afi->CODIGO  := 500
                  carg_afi->DNI     := ndniafi
                  carg_afi->NOMBRE  := cNombreAfi
                  carg_afi->AFTIPO  := cTipoAfi
                  Carg_Afi->ACOBRAR := nImporte
                  Carg_Afi->APAGAR  := nImporte-(nImporte*(nPorcent/100))
                  xpersonas:= 0
                  tImporte:= 0
                  tAPagar:= 0
                  Carg_Afi->(dbSeek(Str(ndni,8)+Str(500,5),.f.))
                  While Carg_Afi->(!eof() .and. Titular==ndni .and. Codigo==500)
                     xPersonas++
                     tImporte+= Carg_afi->acobrar
                     tAPagar+= Carg_afi->tAPagar
                     Carg_Afi->(dbSkip())
                  EndDo
                  Serv_Afi->(dbSetOrder(1))
                  if Serv_Afi->(dbseek(str(500,5)+str(ndni,8),.f.))
                     Serv_Afi->(nrlock())
                  else
                     Serv_Afi->(ndbAppend())
                  endif
                  Replace Serv_Afi->USERID          with n_UserID()
                  Replace Serv_Afi->TITULAR         with ndni
                  Replace Serv_Afi->CODIGO          with 500
                  Replace Serv_Afi->PERSONAS        with xPersonas
                  Replace Serv_Afi->PERMANENTE      with .t.
                  if empty(serv_afi->fec_alta)
                     Replace Serv_Afi->FEC_ALTA        with myDate()
                  endif
                  Replace Serv_Afi->FEC_BAJA        with ctod('')
                  Replace Serv_Afi->ACOBRAR         with tImporte
                  Replace Serv_Afi->APAGAR          with tAPagar
               endif
            endif
         else
            //es una baja
            //verificar que este de alta anteriormente.
            carg_Afi->(dbSetOrder(1))
            if carg_afi->(dbSeek(str(ndni,8)+str(500,5)+str(ndniafi,8),.f.))
               carg_afi->(nrlock())
               carg_afi->(dbdelete())
            endif
            xpersonas:= 0
            tImporte:= 0
            tAPagar:= 0
            Carg_Afi->(dbSeek(Str(ndni,8)+Str(500,5),.f.))
            While Carg_Afi->(!eof() .and. Titular==ndni .and. Codigo==500)
               xPersonas++
               tImporte+= Carg_afi->acobrar
               tAPagar+= Carg_afi->tAPagar
               Carg_Afi->(dbSkip())
            EndDo
            Serv_Afi->(dbSetOrder(1))
            if Serv_Afi->(dbseek(str(500,5)+str(ndni,8),.f.))
               Serv_Afi->(nrlock())
            else
               Serv_Afi->(ndbAppend())
            endif
            Replace Serv_Afi->USERID          with n_UserID()
            Replace Serv_Afi->TITULAR         with ndni
            Replace Serv_Afi->CODIGO          with 500
            Replace Serv_Afi->PERSONAS        with xPersonas
            Replace Serv_Afi->PERMANENTE      with .t.
            if empty(serv_afi->fec_alta)
               Replace Serv_Afi->FEC_ALTA        with myDate()
            endif
            if xpersonas==0
               Replace Serv_Afi->FEC_BAJA        with myDate()
            else
               Replace Serv_Afi->FEC_BAJA        with ctod('')
            endif
            Replace Serv_Afi->ACOBRAR         with tImporte
            Replace Serv_Afi->APAGAR          with tAPagar
         endif
      endif
   endfor
   dbcommitall()
   dbunlockAll()
else
   error("Archivo no encontrado")
endif
Return

Procedure ABM_BenSer()

Local aDatos:={},aIndices:={},Scr:=SaveScreen(),op,scr2

Private vTitular:=0
Private vServicio:= 0

if !n_Login()
   Return
endif
if !Autorizado({"SUPER","SUPLENTE"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif

aAdd(aDatos,{"TITULAR"           ,"V","TITULAR","99999999",".T.",".T."                               ,"vTitular" })
aAdd(aDatos,{"CODIGO DE;SERVICIO","V","CODIGO" ,"99999"   ,".T.",".T."                               ,"vServicio"})
aAdd(aDatos,{"DNI"               ,"M","DNI"    ,"@!"      ,".T.","VerDni()"                          ,Nil        })
aAdd(aDatos,{"NOMBRE"            ,"M","NOMBRE" ,"@!"      ,".T.",".T."                               ,Nil        })
aAdd(aDatos,{"TIPO;AFILIADO"     ,"M","AFTIPO" ,"@!"      ,".T.","VerTipo()"                         ,Nil        })

aAdd(aIndices,{"CODIGO DE SERVICIO:",carg_afi->(indexcount())+1,'',.t.,.t.})

nRecu(4,5,20,75)
Say(n_WhoAmi(),5,7)
While .T.
  @ 5, 6 Say "Titular......:" Color nGetColor(6) Get vTitular  Picture "99999999" Valid ValiDebCli(@vTitular)
  @ 6, 6 Say "Servicio.....:" Color nGetColor(6) Get vServicio Picture "99999" Valid VerCodigo(vServicio)
  Read
  if LastKey()=27
    Restore Screen From Scr
    Return
  Endif
  If !Serv_Afi->(DbSeek(Str(vServicio,5)+Str(vTitular,8),.f.))
     Save Screen to scr2
     ErrorZ("Usuario no registrado para","este servicio")
     op:= Confirm("Agrega?",{"Si","No","Cancela"})
     restore screen from scr2
     if op==0 .or. op==3
        loop
     endif
     xPersonas:= 0
     xPermanente:= " "
     xVencim:= ctod('')
     xCuotas:= 0
     xCantTit:= 0
     xCantAdh:= 0
     xacobrar:= 0
     xapagar:= 0
     xCantHijo:= 0
     xCantCony:= 0
     xPlan   := 0
     xAdher  := 0
     if vservicio >= 1000
        xPermanente:= " "
        @ 8,6 Say "Importe a Cobrar:" Get xACobrar Picture "999999.99" valid xAcobrar>0
        @ 9,6 Say "Importe a Pagar.:" Get xAPagar  Picture "999999.99" valid xAPagar>0 when {|| xApagar:= xAcobrar-(xACobrar*(Servicio->Comision/100)), .f.}
        @10,6 Say "Servicio permanente.:" Get xPermanente Picture "!" Valid xPermanente$"SN"
        @11,6 Say "Cuotas .............:" Get xCuotas Picture "99" When {|| xCuotas:= if(xPermanente=="S",0,xCuotas), xPermanente=="N" } Valid xCuotas>=0
        @12,6 Say "Vencimiento ........:" Get xVencim When {|| xVencim:= if(xPermanente=="S" .or. xCuotas==0,ctod(""),xVencim), xPermanente=="N" .and. xCuotas==0 } Valid xVencim > myDate()
     else
        xAcobrar:= 0
        xApagar:= 0
        @ 9,6 Say "Vencimiento ........:" Get xVencim When {|| xVencim:= if(xPermanente=="S",ctod(""),xVencim), xPermanente=="N" } Valid xVencim >= myDate()
        @10,6 Say "Cuotas .............:" Get xCuotas Picture "99" When {|| xCuotas:= if(xPermanente=="S",0,xCuotas), xPermanente=="N" } Valid xCuotas>0
        @11,6 Say "Plan   .............:" Get xPlan   Picture "99" Valid xPlan>=0
        @12,6 Say "Adherentes .........:" Get xAdher  Picture "99" Valid xAdher>=0 When xPlan>0
     endif
     Read
     if lastkey()==27
        loop
     endif
     xCancela:= .f.
     if xPlan==0
        while .t.
           zInSitu:=.T.
           Carg_Afi->(abmTabla(8,,,,aDatos,,,aIndices,,;
           {1,Str(vTitular,8)+Str(vServicio,5),"Titular=="+AllTrim(Str(vTitular,8))+" .and. Codigo=="+AllTrim(Str(vServicio,5)),".t.","Str(TITULAR,8)+Str(CODIGO,5)+Str(DNI,8)"}))
           zInSitu:=.F.
           xPersonas:= 0
           Carg_Afi->(cmpReturn(Str(vTitular,8)+Str(vServicio,5),,1,.f.))
           Carg_Afi->(ordSetFocus(1))
           While Carg_Afi->(!eof() .and. Titular==vTitular .and. Codigo==vServicio)
              xPersonas++
              Carg_Afi->(dbSkip())
           EndDo
           if xPersonas==0
              if Confirm("No se han cargado los adherentes",{"Cancela operación?","Vuelve a cargar?"})==2
                 Loop
              endif
              xCancela:= .t.
              exit
           else
              op2:= Confirm("Confirma Carga de "+Str(xPersonas,2)+" personas?",{"Si","Vuelve a cargar?","Cancela Operación?"})
              if op2==3 .or. op2==0
                 xCancela:= .t.
                 exit
              endif
              if op2==2
                 loop
              endif
              exit
           endif
        enddo
     else
        xCancela:= .f.
     endif
     if xCancela
        if xPersonas>0
           Start_TTS()
           Carg_Afi->(cmpReturn(Str(vTitular,8)+Str(vServicio,5),,1,.f.))
           Carg_Afi->(ordSetFocus(1))
           While Carg_Afi->(!eof() .and. Titular==vTitular .and. Codigo==vServicio)
              Carg_Afi->(nRLock())
              Carg_Afi->(dbDelete())
              Carg_Afi->(ndbunlock())
              Carg_Afi->(dbCommit())
              Carg_Afi->(dbSkip())
           EndDo
           End_TTS()
        endif
        loop
     endif
     Start_TTS()
     Serv_Afi->(ndbAppend())
     Replace Serv_Afi->USERID          with n_UserID()
     Replace Serv_Afi->TITULAR         with vTitular
     Replace Serv_Afi->CODIGO          with vServicio
     Replace Serv_Afi->PERSONAS        with xPersonas
     Replace Serv_Afi->PERMANENTE      with xPermanente<>"N"
     if xPermanente=="N"
        Replace Serv_Afi->VENCIM          with xVencim
        Replace Serv_Afi->CUOTAS          with xCuotas
     endif
     Replace Serv_Afi->FEC_ALTA        with myDate()
     Replace Serv_Afi->PLAN            with xPlan
     Replace Serv_Afi->ADHER           with xCantAdh
     Replace Serv_Afi->ACOBRAR         with xACOBRAR
     Replace Serv_Afi->APAGAR          with xAPAGAR
     Serv_Afi->(ndbunlock())
     Serv_Afi->(dbCommit())
     End_TTS()
  else
     if !Empty(Serv_Afi->Fec_Baja)
        if Confirm("Debito dado de baja el "+dtoc(Serv_Afi->Fec_Baja),{"Salir","Quita Baja"})!=2
           Loop
        else
           if !n_Login()
              Return
           endif
           if !Autorizado("SUPER")
              Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
              Return
           endif
           Serv_Afi->(nrLock())
           Replace Serv_afi->Fec_Baja With ctod('')
           Serv_afi->(ndbunlock())
           Serv_Afi->(dbCommit())
        endif
     endif
     // es una modificacion o baja
     xPersonas:= 0
     Carg_Afi->(cmpReturn(Str(vTitular,8)+Str(vServicio,5),,1,.f.))
     Carg_Afi->(ordSetFocus(1))
     While Carg_Afi->(!eof() .and. Titular==vTitular .and. Codigo==vServicio)
        xPersonas++
        Carg_Afi->(dbSkip())
     EndDo
     xPermanente:= if(Serv_Afi->Permanente,"S","N")
     xVencim:= Serv_Afi->Vencim
     xCuotas:= Serv_Afi->Cuotas
     xFecAlta:= Serv_Afi->Fec_alta
     xCantTit:= 0
     xCantAdh:= 0
     xCantHijo:= 0
     xCantCony:= 0
     xPlan:= Serv_Afi->Plan
     xAdher:= Serv_Afi->Adher
     if xPersonas==0
        xModiAdi:= "S"
     else
        xModiAdi:= " "
     endif
     if xPlan>0
        xModiAdi:= "N"
        xPersonas:= 0
     endif
     @ 8,6 Say "Servicio permanente.:" Get xPermanente Picture "!" Valid xPermanente$"SN"
     @ 9,6 Say "Vencimiento ........:" Get xVencim When {|| xVencim:= if(xPermanente=="S",ctod(""),xVencim), xPermanente=="N" } Valid xVencim >= myDate()
     @10,6 Say "Cuotas .............:" Get xCuotas Picture "99" When {|| xCuotas:= if(xPermanente=="S",0,xCuotas), xPermanente=="N" } Valid xCuotas>0
     @11,6 Say "Plan   .............:" Get xPlan   Picture "99" Valid xPlan>=0
     @12,6 Say "Adherentes .........:" Get xAdher  Picture "99" Valid xAdher>=0 When xPlan>0
     @13,6 Say "Personas............:" Get xPersonas Picture "99" When .f.
     @14,6 Say "Modifica Adicionales:" Get xModiAdi When xPersonas>0 Picture "!" Valid xModiAdi$"SN"
     @15,6 Say "Fecha de Alta.......:" Get xFecAlta When .f. Valid !Empty(xFecAlta)
     gl:= getlist
     getlist:= {}
     op3:= Confirm("Seleccione?",{"MODIFICA","BAJA","CANCELA OPERACION"})
     do case
        case op3==0 .or. op3==3
           loop
        case op3==1
           getlist:= gl
           Read
           if lastkey()==27 .or. Confirm("Confirma modificación",{"Si","No"})!=1
              loop
           endif
           if (xModiAdi=="S" .or. xPersonas==0) .and. xPlan==0
              xCancela:= .f.
              while .t.
                 zInSitu:=.T.
                 Carg_Afi->(abmTabla(8,,,,aDatos,,,aIndices,,;
                 {1,Str(vTitular,8)+Str(vServicio,5),"Titular=="+AllTrim(Str(vTitular,8))+" .and. Codigo=="+AllTrim(Str(vServicio,5)),".t.","Str(TITULAR,8)+Str(CODIGO,5)+Str(DNI,8)"}))
                 zInSitu:=.F.
                 xPersonas:= 0
                 Carg_Afi->(cmpReturn(Str(vTitular,8)+Str(vServicio,5),,1,.f.))
                 Carg_Afi->(ordSetFocus(1))
                 While Carg_Afi->(!eof() .and. Titular==vTitular .and. Codigo==vServicio)
                    xPersonas++
                    Carg_Afi->(dbSkip())
                 EndDo
                 if xPersonas==0
                    if Confirm("No se han cargado los adherentes",{"Cancela operación?","Vuelve a cargar?"})==2
                       Loop
                    endif
                    xCancela:= .t.
                    exit
                 else
                    op2:= Confirm("Confirma Carga de "+Str(xPersonas,2)+" personas?",{"Si","Vuelve a cargar?","Cancela Operación?"})
                    if op2==3 .or. op2==0
                       xCancela:= .t.
                       exit
                    endif
                    if op2==2
                       loop
                    endif
                    exit
                 endif
              enddo
              if xCancela
                 if xPersonas>0
                    Start_TTS()
                    Carg_Afi->(cmpReturn(Str(vTitular,8)+Str(vServicio,5),,1,.f.))
                    Carg_Afi->(ordSetFocus(1))
                    While Carg_Afi->(!eof() .and. Titular==vTitular .and. Codigo==vServicio)
                       Carg_Afi->(nRLock())
                       Carg_Afi->(dbDelete())
                       Carg_Afi->(ndbunlock())
                       Carg_Afi->(dbCommit())
                       Carg_Afi->(dbSkip())
                    EndDo
                    End_TTS()
                 endif
                 loop
              endif
           endif
           Start_TTS()
           Serv_Afi->(nRLock())
           Replace Serv_Afi->USERID          with n_UserID()
           Replace Serv_Afi->PERSONAS        with xPersonas
           Replace Serv_Afi->PERMANENTE      with xPermanente=="S"
           Replace Serv_Afi->VENCIM          with xVencim
           Replace Serv_Afi->CUOTAS          with xCuotas
           Replace Serv_Afi->FEC_ALTA        with xFecAlta
           Replace Serv_Afi->PLAN            with xPlan
           Replace Serv_Afi->ADHER           with xAdher
           Serv_Afi->(ndbunlock())
           Serv_Afi->(dbCommit())
           End_TTS()
        case op3==2
           if Confirm("Confirma Baja?",{"No","Si"})==2
              Start_TTS()
              Serv_Afi->(nRLock())
              Replace Serv_Afi->Fec_Baja With myDate()
              Serv_Afi->(ndbunlock())
              Serv_Afi->(dbCommit())
              End_TTS()
           endif
     endcase
  Endif
Enddo
Return

****************

Function VerDni()

Mae_Cli->(ordSetFocus(1))
If Mae_Cli->(DbSeek(Carg_Afi->Dni,.T.))
  nRlock()
  Replace Nombre With Mae_Cli->Nombre
  ndbUnlock()
Endif
Return(.T.)

****************
Function VerTipo()
local op
if Carg_Afi->AFTipo$"TCHA"
   Return .t.
else
   op:=Confirm("Seleccione...",{"Titular","Conyuge","Hijo","Adherentes"})
   do case
      case op==0
         Carg_Afi->(nrLock())
         Replace Carg_Afi->AFTipo with " "
         Carg_Afi->(ndbunlock())
         Return .f.
      case op==1
         Carg_Afi->(nrLock())
         Replace Carg_Afi->AFTipo with "T"
         Carg_Afi->(ndbunlock())
         Return .T.
      case op==2
         Carg_Afi->(nrLock())
         Replace Carg_Afi->AFTipo with "C"
         Carg_Afi->(ndbunlock())
         Return .T.
      case op==3
         Carg_Afi->(nrLock())
         Replace Carg_Afi->AFTipo with "H"
         Carg_Afi->(ndbunlock())
         Return .T.
      case op==4
         Carg_Afi->(nrLock())
         Replace Carg_Afi->AFTipo with "A"
         Carg_Afi->(ndbunlock())
         Return .T.
   endCase
endif

Function ValiDebCli(x)
local rta:= .f.
local xTitu:= 0
if x==nil
   xTitu:= Titular
else
   xTitu:= x
endif
if VerCliente(xTitu)
   if tarjetas->(cmpReturn(xTitu,,2,.f.))
      rta:= .t.
   else
      if tarjetas->(cmpReturn(xTitu,,1,.f.))
         Error("El cliente es un adicional","Se debe cargar el titular")
         xTitu:= tarjetas->titular
         if tarjetas->(cmpReturn(xTitu,,2,.f.))
            rta:= .t.
         endif
      endif
   endif
endif
if rta
   if x==nil
      Serv_Afi->Titular:= tarjetas->titular
   else
      x:= tarjetas->titular
   endif
   VerCliente(tarjetas->Titular)
endif
Return rta

****************

Procedure ABM_ServAfi()

Local aDatos:={}, aIndices:={},SCR:=SaveScreen()
Private vComercio:=0

If !Autorizado("FACTURACION")
   Error("USUARIO NO AUTORIZADO")
   Return
endif
aAdd(aDatos,{"DNI DEL; TITULAR"    ,"M","TITULAR"         ,"99999999"  ,".T.","ValiDebCli()",Nil   })
aAdd(aDatos,{"NOMBRE"              ,"V","TITULAR(TITULAR)","@!"        ,".T.",".T."                 ,Nil      })
aAdd(aDatos,{"CODIGO DE;SERVICIO"  ,"M","CODIGO"          ,"99999"     ,".T.","VerCodigo(CODIGO)"   ,Nil      })
aAdd(aDatos,{"CANT."               ,"M","PERSONAS"        ,"99"        ,".T.","!Empty(Personas)"    ,"1"      })
aAdd(aDatos,{"PERMA-;NENTE"        ,"M","PERMANENTE"      ,"!"         ,".T.","SN"                  ,Nil      })
aAdd(aDatos,{"VENCIMIENTO"         ,"M","VENCIM"          ,"999"       ,".T.",".T."                 ,Nil      })
aAdd(aDatos,{"CUOTAS"              ,"M","CUOTAS"          ,"99"        ,".T.",".T."                 ,Nil      })
aAdd(aDatos,{"FECHA;ALTA"          ,"M","FEC_ALTA"        ,""          ,".T.",".T."                 ,"myDate()" })
aAdd(aDatos,{"FECHA;BAJA"          ,"M","FEC_BAJA"        ,""          ,".T.",".T."                 ,Nil      })

aAdd(aIndices,{"DNI:",2,'',.t.,.t.})
aAdd(aIndices,{"CODIGO+DNI:",1,'',.t.,.t.})

zInSitu:=.T.
Serv_Afi->(abmTabla(5,,,,aDatos,3,,aIndices))
zInSitu:=.F.
Return

**********

Function GenLiqDeb()

Local SCR:=SaveScreen(),Fec1:=myDate(),vMes:=Month(myDate()),vAno:=Year(myDate()),LoginId:=n_UserId()
if !n_Login()
   Return
endif
if !Autorizado({"SUPER","SUPLENTE"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif

nRecu(9,5,12,75)
Say(n_WhoAmi(),9,7)
@ 10, 6 Say "Periodo a generar liquiación:" Color nGetColor(6) Get vMes Picture "99" Valid vMes>0 .And. vMes<13
@ 10,39 Say "/" Color nGetColor(6) Get vAno Picture "9999" Valid vAno>=1994
Read
if LastKey()=27
  Restore Screen From Scr
  Return
Endif
Fec1:=AToD({1,vMes,vAno})
If Debitos->(DbSeek(Dtos(Fec1),.T.))
  Error("Este mes ya se encuentra liquidado","Verifique.........!","Operación cancelada")
  Restore Screen From Scr
  Return
Endif
If Confirm("Seguro de generar liquidación",{"SI","NO"})==1
  GetCAnt()
  xcierre:= cierres->feccierre
  Start_TTS()
  Serv_Afi->(DbGoTop())
  While !Serv_Afi->(Eof())
    If !Empty(Serv_Afi->Fec_Baja)
        Serv_afi->(dbSkip())
        Loop
    endif
    if !Serv_Afi->permanente
       if !empty(Serv_Afi->Vencim)
         if Serv_Afi->Vencim<myDate()
            Serv_afi->(dbSkip())
            Loop
         endif
       endif
       if Serv_afi->Cuotas>0
          if Serv_afi->(Cuotas-Cuot_Canc)<=0
             Serv_afi->(dbSkip())
             Loop
          endif
       endif
    endif
    If Servicio->(DbSeek(Serv_Afi->Codigo,.F.))
      if Serv_afi->codigo >= 1000
         Cobrar:= Serv_afi->acobrar
         Pagar := Serv_afi->apagar
         Debitos->(nDbAppend())
         Replace Debitos->Fecha      With Fec1
         Replace Debitos->Titular    With Serv_Afi->Titular
         Replace Debitos->Codigo     With Serv_Afi->Codigo
         Replace Debitos->Personas   With Serv_Afi->Personas
         Replace Debitos->Importe    With Cobrar
         Replace Debitos->ImpPagar   With Pagar
         Replace Debitos->FechaCarga With myDate()
         Replace Debitos->UserId     With LoginId
         Debitos->(ndbunlock())
         Debitos->(dbCommit())
         if Serv_Afi->(Cuotas-cuot_Canc)>0
            Serv_Afi->(nRLock())
            Replace Serv_Afi->Cuot_Canc with Serv_Afi->cuot_Canc+1
            Serv_Afi->(ndbunlock())
            Serv_Afi->(dbCommit())
         endif
      else
         If Serv_Afi->Plan>0
            Cobrar:="Servicio->(Plan"+StrTran(Str(Serv_Afi->Plan,2),' ','0')+"+(Adherentes*Serv_Afi->Adher))"
            Pagar:= Cobrar
            Debitos->(nDbAppend())
            Replace Debitos->Fecha      With Fec1
            Replace Debitos->Titular    With Serv_Afi->Titular
            Replace Debitos->Codigo     With Serv_Afi->Codigo
            Replace Debitos->Personas   With Serv_Afi->Personas
            Replace Debitos->Importe    With &Cobrar
            Replace Debitos->ImpPagar   With &Pagar
            Replace Debitos->FechaCarga With myDate()
            Replace Debitos->UserId     With LoginId
            Debitos->(ndbunlock())
            Debitos->(dbCommit())
            if Serv_Afi->(Cuotas-cuot_Canc)>0
               Serv_Afi->(nRLock())
               Replace Serv_Afi->Cuot_Canc with Serv_Afi->cuot_Canc+1
               Serv_Afi->(ndbunlock())
               Serv_Afi->(dbCommit())
            endif
         Else
            If Serv_Afi->Personas>0 .And. Serv_Afi->Personas<11
              if serv_afi->acobrar<>0
                 Cobrar:= "Serv_afi->acobrar"
                 Pagar := "Serv_afi->apagar"
              else
                 Cobrar:="Servicio->Cobro"+Alltrim(Str(Serv_Afi->Personas,2))
                 Pagar :="Servicio->Importe"+Alltrim(Str(Serv_Afi->Personas,2))
              endif
              Debitos->(nDbAppend())
              Replace Debitos->Fecha      With Fec1
              Replace Debitos->Titular    With Serv_Afi->Titular
              Replace Debitos->Codigo     With Serv_Afi->Codigo
              Replace Debitos->Personas   With Serv_Afi->Personas
              Replace Debitos->Importe    With &Cobrar
              Replace Debitos->ImpPagar   With &Pagar
              Replace Debitos->FechaCarga With myDate()
              Replace Debitos->UserId     With LoginId
              Debitos->(ndbunlock())
              Debitos->(dbCommit())
              if Serv_Afi->(Cuotas-cuot_Canc)>0
                 Serv_Afi->(nRLock())
                 Replace Serv_Afi->Cuot_Canc with Serv_Afi->cuot_Canc+1
                 Serv_Afi->(ndbunlock())
                 Serv_Afi->(dbCommit())
              endif
            Else
              Error("No se encuentra Correc.def. la cantidad","en Titular:"+Str(Serv_Afi->Titular,8),"Código:"+Str(Serv_Afi->Codigo,5))
            Endif
         EndIf
      endif
    Else
      Error("No se encontro el servicio liquidado en","en Titular:"+Str(Serv_Afi->Titular,8),"Código:"+Str(Serv_Afi->Codigo,5))
    Endif
    Serv_Afi->(DbSkip())
  Enddo
  End_TTS()
Else
  Error("Operacion cancelada")
Endif
Restore Screen From Scr
Return

**********

Function AnuLiqDeb()

Local SCR:=SaveScreen(),Fec1:=myDate(),vMes:=Month(myDate()),vAno:=Year(myDate()),LoginNombre:=n_WhoAmi()

nRecu(9,5,12,75)
Say(LoginNombre,9,7)
@ 10, 6 Say "Periodo a Anular liquiación :" Color nGetColor(6) Get vMes Picture "99" Valid vMes>0 .And. vMes<13
@ 10,39 Say "/" Color nGetColor(6) Get vAno Picture "9999" Valid vAno>=1994
Read
if LastKey()=27
  Restore Screen From Scr
  Return
Endif
Fec1:=AToD({1,vMes,vAno})
If !Debitos->(DbSeek(Dtos(Fec1),.T.))
  Error("Este mes no se encuentra liquidado","Verifique.........!","Operación cancelada")
  Restore Screen From Scr
  Return
Endif
If Confirm("Seguro de anular la liquidación",{"SI","NO"})==1
  Start_TTS()
  While !Debitos->(Eof()) .And. Debitos->Fecha==Fec1
    if Serv_Afi->(dbSeek(debitos->(str(codigo)+str(titular)),.f.))
       if Serv_Afi->Cuotas>0
          Serv_Afi->(nRLock())
          Replace Serv_Afi->Cuot_Canc with Serv_Afi->cuot_Canc-1
          Serv_Afi->(ndbunlock())
          Serv_Afi->(dbCommit())
       endif
    endif
    Debitos->(nRlock())
    Debitos->(dbDelete())
    Debitos->(ndbunlock())
    Debitos->(DbSkip())
  Enddo
  End_TTS()
Else
  Error("Operacion cancelada")
Endif
Restore Screen From Scr
Return

**********

Function TITULAR(CODIGO)

Return(Mae_Cli->(CmpReturn(Codigo,{||Nombre},1,.F.)))

**********

Function VerComercios(Cod)

Local Campos:={'{"Nombre              ","Nombre Comercio       ","L",".T.         ","@!"   }',;
               '{"Comercio            ","Código                ","L",".T.         ","99999"}'}

Local Indices:={'{"Denominación        ","Comerci2","2"}',;
                '{"Código comercio     ","Comerci1","1"}'}

Return(!Empty(Ver(Campos,'Comercio',Indices,'Comercio','Nombre',Cod,0,35,13,78,1)))

**********

Function VerCliente(Cod)

Local Campos:={'{"Nombre              ","Nombre del Cliente    ","L",".T.         ","@!"      }',;
               '{"Codigo              ","Documento Cliente     ","L",".T.         ","99999999"}'}

Local Indices:={'{"Nombre del Cliente  ","Mae_Cli2","2"}',;
                '{"Documento           ","Mae_Cli1","1"}'}

Return(!Empty(Ver(Campos,'Mae_Cli',Indices,'Codigo','Nombre',Cod,0,27,13,78,1)))

**********

Function VerCodigo(Cod)

Local Campos :={'{"Descrip           ","Denominación     ","L",".T.         ","@!"   }',;
                '{"Codigo            ","Código           ","L",".T.         ","99999"}'}

Local Indices:={'{"Denominación     ","Servici2","2"}',;
                '{"Código           ","Servici1","1"}'}

Return(!Empty(Ver(Campos,'Servicio',Indices,'Codigo','Descrip',Cod,0,27,13,78,1)))


*************************************************
* INFORMES

Procedure LDebitos
parameters tipo
local scr:=savescreen()
if !n_Login()
   Return
endif
if !Autorizado({"SUPER","SUPLENTE"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
private mmes,mano
xper:=GetCact()
mmes=xper[2]
mano=xper[1]
do while .t.
  cajas(15,58,18,78)
  @16,60 say "MES a Listar:" ctx get mmes picture "99" valid mmes>0 .and. mmes<13
  @17,60 say "AÑO a Listar:" ctx get mano picture "9999" valid mano>=0
  read
  if lastkey()=27
     exit
  endif
  sl=select()
  select debitos
  or=indexord()
  set order to if(tipo="T",1,2)
  f:=AtoD({01,mmes,mano})
  fnd:=debitos->(cmpreturn(f,,.f.,.t.))
  if eof() .or. month(debitos->fecha)#mmes
    error("No hubo débitos en el mes especificado")
  else
   do case
     case tipo="S"
         InfoDebito(tipo)
     case tipo="T"
         InfoDebito(tipo)
   endcase
  endif
  set order to or
  select (sl)
  rest scre from scr
enddo
rest scre from scr
return

Procedure InfoDebito
parameters tipo
private title,otitu,ocod
if tipo="T"
    xcond:="titular==otitu"
  else
    xcond:="codigo==ocod"
endif
subtit:={}
abimpr:=.f.
title:={}
startprn(,1)
if lastkey()=27
    return
endif
nlistado(-1) //resetear numero de hoja
tgap=0
tgim=0
do while !eof() .and. month(debitos->fecha)=mmes .and. !abimpr
  otitu=titular
  ocod=codigo
  title:=filltit(title)
  nlistado(title,subtit,6,63)
  nlistado()
  tap=0
  tim=0
  do while !eof().and. month(debitos->fecha)=mmes .and. !abimpr .and. &xcond
     nlistado(ObtUltLin()-3)
     setelite(.t.)
     if tipo="T"
          ?codigo," "+servicio->(CMPRETURN(debitos->codigo,{||descrip},1,,.t.)),"  ",personas,"  "
          ??"",importe,"",imppagar,"",str(importe-imppagar,10,2),"",nroliq
       else
          ?titular,mae_cli->(CMPRETURN(debitos->titular,{||nombre},1,,.t.)),"  ",personas,"  "
          ??importe,imppagar,str(importe-imppagar,10,2),nroliq
     endif
     setelite(.f.)
     tap+=imppagar
     tim+=importe
     if !prdev()
        ??chr(27)+"P"
     endif
     skip
     if(lastkey()=27,abimpr:=.t.,0)
  enddo
  if(tipo="T",nn:=12,nn:=11)
  if(tipo="T",nn2:=-4,nn2:=3)
  setelite(.t.)
  if tipo="T"
     ?space(46+nn2)+"----------  ----------  ----------"
   else
     ?space(45+nn2)+"---------- ---------- ----------"
  endif
  ?"TOTALES --->"+space(31+nn2),str(tim,nn,2)+str(tap,nn,2)+str(tim-tap,nn,2)
  setelite(.f.)
  tgap+=tap
  tgim+=tim
enddo
  ?
  setelite(.t.)
  ?"TOTALES GENERALES --->"+space(21+nn2),str(tgim,nn,2)+str(tgap,nn,2)+str(tgim-tgap,nn,2)
  setelite(.f.)
eject
endprn()
return

Procedure filltit(title)
title:={}
s01:=preptit("LISTADO DE DEBITOS AGRUPADOS POR "+IF(tipo="T","TITULAR","SERVICIO"))
s02:=padc("PARA EL MES DE "+upper(tmes(mmes))+" DE "+str(mano,4),78)
IF TIPO="T"
     SS:="TITULAR: "+STR(TITULAR,8)+" - "+rtrim(mae_cli->(CMPRETURN(debitos->titular,{||nombre},1,,.t.)))
 else
     SS:="SERVICIO: "+alltrim(STR(codigo,5))+" - "+rtrim(servicio->(CMPRETURN(debitos->codigo,{||descrip},1,,.t.)))
endif
s03:=padc(ss,76)
aadd(title,s01)
aadd(title,s02)
aadd(title,s03)
aadd(title,empresa)
s1:=""
if !prdev()
   s1:=chr(27)+"M"
endif
s1+=replicate("-",92)
if tipo="T"
   s2:="   SERVICIO                                       IMPORTES"
   s3:="CODIGO NOMBRE                    PERSONAS   A COBRAR     A PAGAR  DIFERENCIA  NUM. LIQ."
  else
   s1+=replicate("-",3)
   s2:="    TITULAR                                            IMPORTES"
   s3:=" D.N.I.  NOMBRE                         PERSONAS  A COBRAR    A PAGAR DIFERENCIA NUM. LIQ."
endif
s4:=s1
if !prdev()
   s4+=chr(27)+"P"
endif
aadd(title,S1)
aadd(title,S2)
aadd(title,S3)
aadd(title,S4)
return title

Procedure Preptit(a)
return a

Procedure nlistado(p1,p2,p3,p4)
/* Rutina genérica para listados
   p1: tipo --> array: definicion de titulo (un elemento por linea)
                       OBS: una linea que empieza con "--","--",o "@@"
                       indica "encabezado de campos", en el caso de las "@@",
                       esa linea se ignora y se supone que los encab. empiezan
                       en la siguiente.
            --> numero: si p1>0, salto de hoja+titulos si se llego a la linea p1
                        si p1=0 salto de hoja+titulos si se llego a la linea
                                predefinida por p4
                        si p1<0, numero de hoja=abs(p1)
   p2: tipo --> array: definicion de subtitulo (agrupacion), un el. por linea
   p3: saltos de hoja: bit  0: salto antes de primera pagina     +1
                            1: salto despues de ultima pagina    +2
                            2: salto entre agrupaciones          +4
   p4: linea en la cual se salta de hoja por defecto
   p1,p2,p3,p4:nil --> imprimir encabezado (previo salto de h. de ser necesario)
*/
local i
static plen,hoja,tit,subtit,presalto,possalto,entresalto,firstime,encabcampo
if firstime==nil
   plen:=63
   presalto=.f.
   possalto:=.t.
   entresalto:=.t.
   hoja:=1
   tit:={}
   subtit:={}
   firstime:=.f.
endif
if valtype(p1)="A"
    tit:={}
    for i=1 to len(p1)
        aadd(tit,p1[i])
    next
endif
if valtype(p2)="A"
    subtit:={}
    for i=1 to len(p2)
        aadd(subtit,p2[i])
    next
endif
if !(p4==nil)
    plen:=p4
endif
if !(p3==nil)
   presalto:=(getbit(p3,0)=1)
   possalto:=(getbit(p3,1)=1)
   entresalto:=(getbit(p3,2)=1)
endif
if (p1==nil).and.(p2==nil).and.(p3==nil).and.(p4==nil)
     if hoja=1
        if presalto
            eject
        endif
      else
        eject
     endif
     nlisit(@hoja,tit)
endif
if valtype(p1)="N"
  if p1>=0
    if(p1=0,p1:=plen,0)
    if prow()>=p1
       eject
       ?"porsalto, tit[1]:=",tit[1]
       nlisit(@hoja,tit)
    endif
  else
    hoja:=abs(p1)
  endif
endif
return

static procedure nlisit(h,tit)
local s
   if prdev()
      ?
      ?
      ?
   endif
   setcomp(.f.)
   s=tit[1]
   ?space(38-len(s))+nexpande(s)
   s=alltrim(left(tit[2],66))
   ?space((76-len(s))/2)+s+space((76-len(s))/2-4)
   ??"Hoja:"+Transform(h,"999")
   for i=3 to len(tit)
     ?tit[i]
   next
   h++
return


*********************************
* Informes de debitos automaticos
*
* Antes de liquidar
*
*
Function Print_DebAuto()

Local SCR:=SaveScreen(),Fec1:=myDate(),vMes:=Month(myDate()),vAno:=Year(myDate()),LoginId:=n_UserId()
Local vModo:= "D",bBloque
if !n_Login()
   Return
endif
if !Autorizado({"SUPER","SUPLENTE"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif

nRecu(9,5,12,75)
Say(n_WhoAmi(),9,7)
@ 10, 6 Say "Periodo a imprimir:" Color nGetColor(6) Get vMes Picture "99" Valid vMes>0 .And. vMes<13
@ 10,30 Say "/" Color nGetColor(6) Get vAno Picture "9999" Valid vAno>=1994
@ 11, 6 Say "[D]ebitos/[B]ajas:" Get vModo Picture "!" valid vModo$"DB"
Read
if LastKey()=27
  Restore Screen From Scr
  Return
Endif
h:= 1
GetCAnt()
xcierre:= cierres->feccierre
Fec1:=AToD({1,vMes,vAno})
Serv_Afi->(DbGoTop())
Serv_Afi->(ordSetFocus(1))
servi:= 0
StartPrn(,1)
t1:= t2:= t3:= t4:= 0
x1:= x2:= x3:= x4:= 0
if vModo=="D"
   bBloque:= {|| Empty(Serv_Afi->Fec_Baja) .and. if(Serv_Afi->permanente,.t.,if(empty(Serv_Afi->Vencim),.t.,Serv_Afi->Vencim>myDate()) .and. if(Serv_afi->Cuotas==0,.t.,Serv_afi->(Cuotas-Cuot_Canc)>0)) }
else
   bBloque:= {|| ((Serv_Afi->Fec_Baja>xCierre .and. Serv_Afi->Fec_Baja<=myDate()) .and. (Serv_Afi->Fec_Alta <= xCierre))}
endif
While !Serv_Afi->(Eof())
  If Eval(bBloque)
     If Serv_Afi->Personas>0 .And. Serv_Afi->Personas<11
        if Servi!=Serv_Afi->Codigo
           if Servi!=0
              ? nNegrita("---------------------------------------------------------------------------")
              ? nNegrita("Total ->"+Space(29)+Str(x1,5)+Str(x2,11,2)+Str(x3,11,2)+Str(x4,11,2))
           endif
           x1:= x2:= x3:= x4:= 0
           Servi:=Serv_Afi->Codigo
           tituDebito(Servi,@h,Fec1,.t.,VMODO)
        endif
        tituDebito(Servi,@h,Fec1,.f.,VMODO)
        if serv_afi->codigo<>2000 .and. en_ajt(serv_afi->titular)
           ? nNegrita(Str(Serv_Afi->Titular)+' '+mae_cli->(cmpReturn(Serv_Afi->titular,{|| left(nombre,30) },1,.f.))+' '+Str(Serv_Afi->Personas)+" LEGALES Anulado")
           Serv_Afi->(nrlock())
           Carg_Afi->(cmpReturn(Str(Serv_Afi->Titular,8)+Str(Serv_Afi->codigo,5),,1,.f.))
           Carg_Afi->(ordSetFocus(1))
           While Carg_Afi->(!eof() .and. Titular==Serv_Afi->Titular .and. Codigo==Serv_Afi->codigo)
              Carg_Afi->(nRLock())
              Carg_Afi->(dbDelete())
              Carg_Afi->(ndbunlock())
              Carg_Afi->(dbCommit())
              Carg_Afi->(dbSkip())
           EndDo
           arec:= serv_afi->(getAField2())
           baja_ser->(PUTAFIELD2(arec,1))
           baja_ser->(nrlock())
           baja_ser->fechabaja:= myDate()
           baja_ser->(dbunlock())
           baja_ser->(dbcommit())
           Serv_Afi->(dbDelete())
           Serv_Afi->(dbunlock())
           Serv_Afi->(dbCommit())
        else
           if serv_afi->codigo >= 1000
              Cobrar:= "Serv_afi->acobrar"
              Pagar := "Serv_afi->apagar"
           else
              if Serv_Afi->Plan>0
                 Cobrar:="Servicio->(Plan"+StrTran(Str(Serv_Afi->Plan,2),' ','0')+"+(Adherentes*Serv_Afi->Adher))"
                 Pagar:= Cobrar
              else
                 if serv_afi->acobrar<>0
                    Cobrar:= "Serv_afi->acobrar"
                    Pagar := "Serv_afi->apagar"
                 else
                    Cobrar:="Servicio->Cobro"+Alltrim(Str(Serv_Afi->Personas,2))
                    Pagar :="Servicio->Importe"+Alltrim(Str(Serv_Afi->Personas,2))
                 endif
              endif
           endif
           ? nNegrita(Str(Serv_Afi->Titular)+' '+mae_cli->(cmpReturn(Serv_Afi->titular,{|| left(nombre,30) },1,.f.))+' '+Str(Serv_Afi->Personas)+Str(&Cobrar,11,2)+Str(&Pagar,11,2)+Str(&Cobrar-&Pagar,11,2))
           if Serv_Afi->Cuotas>0
              ? nNegrita("         Cuota Nº "+Str(Serv_Afi->Cuot_canc+1,3)+" de "+Str(Serv_Afi->Cuotas,2))
              if Serv_Afi->Cuotas==Serv_Afi->Cuot_canc
                 ?? nNegrita(" ULTIMA CUOTA")
              endif
           endif
           xok:= .t.
           If !Empty(Serv_Afi->Fec_Baja)
              ?? " BAJA"
           endif
           if !Serv_Afi->permanente
              if !empty(Serv_Afi->Vencim)
                if Serv_Afi->Vencim<myDate()
                   ?? " VENCIDO"
                endif
              endif
              if Serv_afi->Cuotas>0
                 if Serv_afi->(Cuotas-Cuot_Canc)<=0
                    ?? " RENOVAR"
                 endif
              endif
           endif
           t1+= Serv_Afi->Personas
           t2+= &Cobrar
           t3+= &Pagar
           t4+= &Cobrar-&Pagar
           x1+= Serv_Afi->Personas
           x2+= &Cobrar
           x3+= &Pagar
           x4+= &Cobrar-&Pagar
        endif
     Endif
  EndIf
  Serv_Afi->(DbSkip())
Enddo
if Servi!=0
   ? nNegrita("---------------------------------------------------------------------------")
   ? nNegrita("Total ->"+Space(29)+Str(x1,5)+Str(x2,11,2)+Str(x3,11,2)+Str(x4,11,2))
endif
tituDebito(servi,@h,Fec1,.T.,VMODO)
?
? nNegrita("    TOTAL GENERAL")
?
? nNegrita("---------------------------------------------------------------------------")
? nNegrita("Total ->"+Space(29)+Str(t1,5)+Str(t2,11,2)+Str(t3,11,2)+Str(t4,11,2))
? nNegrita("---------------------------------------------------------------------------")
Eject
EndPrn()
Restore Screen From Scr
Return

Function tituDebito(servi,h,vFec,salto,vmodo)
if salto .or. h==1 .or. prow()>55
   if h>1
      eject
   endif
   ? nNegrita(empresa)
   ? nNegrita(direcc+' '+telef)
   ?
   if vmodo=="D"
      ? nExpande("LISTADO DE DEBITOS AUTOMATICOS")
   else
      ? nExpande("LISTADO DE BAJA DE DEBITOS AUTOMATICOS")
   endif
   ?
   ? nNegrita("PARA EL MES DE "+cMonth(vFec)+" DE "+str(year(vFec)))
   ?
   ? nNegrita("SERVICIO: "+SERVICIO->(CmpReturn(servi,{|| str(codigo)+' '+descrip},1,.f.))),nNegrita("   Hoja Nº"+Str(h,3))
   ?
   ?
   ? nNegrita("---------------------------------------------------------------------------")
   ? nNegrita(" D.N.I.  NOMBRE                   PERSONAS   A COBRAR    A PAGAR DIFERENCIA")
   ? nNegrita("---------------------------------------------------------------------------")
   h++
endif
return

Function lstBajaDA()

Local SCR:=SaveScreen(),Fec1:=myDate(),vMes:=Month(myDate()),vAno:=Year(myDate()),LoginId:=n_UserId()
Local vModo:= "D",bBloque
if !n_Login()
   Return
endif
if !Autorizado("SUPER")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
vmodo:= " "
nRecu(9,5,12,75)
Say(n_WhoAmi(),9,7)
@ 10, 6 Say "Periodo a imprimir:" Color nGetColor(6) Get vMes Picture "99" Valid vMes>0 .And. vMes<13
@ 10,30 Say "/" Color nGetColor(6) Get vAno Picture "9999" Valid vAno>=1994
@ 11, 6 Say "[L]istado/[C]arta:" Get vModo Picture "!" valid vmodo$"LC"
Read
if LastKey()=27
  Restore Screen From Scr
  Return
Endif
h:= 1
cierres->(dbSetOrder(1))
cierres->(cmpReturn(Str(vAno,4)+Str(vMes,2),,1,.f.))
Fec2:= cierres->feccierre
cierres->(dbSkip(-1))
Fec1:= cierres->feccierre+1
select baja_ser
Baja_Ser->(DbGoTop())
Baja_Ser->(ordSetFocus(1))
Baja_Ser->(dbSeek(dtos(Fec1),.t.))
tmpdbf:= getnomdbfaux("BS",".DBF")
Copy to (tmpdbf) while baja_ser->fechabaja<=fec2
nuse(tmpdbf,,.f.,.t.,,"BS")
if vmodo=="L"
   Select serv_afi
   dbGoTop()
   While !Eof()
      if serv_afi->fec_baja>=fec1 .and. serv_afi->fec_baja<=fec2
         arec:= serv_afi->(getAField2())
         bs->(PUTAFIELD2(arec,1))
         bs->(nrlock())
         bs->fechabaja:= serv_afi->fec_baja
         bs->(dbunlock())
         bs->(dbcommit())
      endif
      skip
   enddo
endif
Select bs
replace all fec_baja with fechabaja for empty(fec_baja)
tmpntx:= getnomdbfaux("BS",".NTX")
index on STR(CODIGO)+STR(TITULAR) to (tmpntx)
servi:= 0
if vmodo=="L"
   StartPrn(,1)
endif
t1:= t2:= t3:= t4:= 0
x1:= x2:= x3:= x4:= 0
While !bs->(Eof())
  if vmodo=="L"
     if Servi!=bs->Codigo
        if Servi!=0
           ? nNegrita("---------------------------------------------------------------------------")
           ? nNegrita("Total ->"+Space(29)+Str(x1,5)+Str(x2,11,2)+Str(x3,11,2)+Str(x4,11,2))
        endif
        x1:= x2:= x3:= x4:= 0
        Servi:=bs->Codigo
        tituDebito(Servi,@h,Fec1,.t.,"B")
     endif
     tituDebito(Servi,@h,Fec1,.f.,"B")
     if bs->codigo >= 1000
        Cobrar:= "bs->acobrar"
        Pagar := "bs->apagar"
     else
        if bs->Plan>0
           Cobrar:="Servicio->(Plan"+StrTran(Str(bs->Plan,2),' ','0')+"+(Adherentes*bs->Adher))"
           Pagar:= Cobrar
        else
           if bs->acobrar<>0
              Cobrar:= "bs->acobrar"
              Pagar := "bs->apagar"
           else
              Cobrar:="Servicio->Cobro"+Alltrim(Str(bs->Personas,2))
              Pagar :="Servicio->Importe"+Alltrim(Str(bs->Personas,2))
           endif
        endif
     endif
     ? nNegrita(Str(bs->Titular)+' '+mae_cli->(cmpReturn(bs->titular,{|| left(nombre,30) },1,.f.))+' '+Str(bs->Personas)+Str(&Cobrar,11,2)+Str(&Pagar,11,2)+Str(&Cobrar-&Pagar,11,2))
     if bs->Cuotas>0
        ? nNegrita("         Cuota Nº "+Str(bs->Cuot_canc+1,3)+" de "+Str(bs->Cuotas,2))
        if bs->Cuotas==bs->Cuot_canc
           ?? nNegrita(" ULTIMA CUOTA")
        endif
     endif
     xok:= .t.
     If !Empty(bs->Fec_Baja)
        ?? " BAJA"
     endif
     if !bs->permanente
        if !empty(bs->Vencim)
          if bs->Vencim<myDate()
             ?? " VENCIDO"
          endif
        endif
        if bs->Cuotas>0
           if bs->(Cuotas-Cuot_Canc)<=0
              ?? " RENOVAR"
           endif
        endif
     endif
     t1+= bs->Personas
     t2+= &Cobrar
     t3+= &Pagar
     t4+= &Cobrar-&Pagar
     x1+= bs->Personas
     x2+= &Cobrar
     x3+= &Pagar
     x4+= &Cobrar-&Pagar
  else
     cartabajadeb(bs->titular,bs->codigo,bs->fechabaja)
  endif
  bs->(DbSkip())
Enddo
if vmodo=="L"
   if Servi!=0
      ? nNegrita("---------------------------------------------------------------------------")
      ? nNegrita("Total ->"+Space(29)+Str(x1,5)+Str(x2,11,2)+Str(x3,11,2)+Str(x4,11,2))
   endif
   tituDebito(servi,@h,Fec1,.T.,"B")
   ?
   ? nNegrita("    TOTAL GENERAL")
   ?
   ? nNegrita("---------------------------------------------------------------------------")
   ? nNegrita("Total ->"+Space(29)+Str(t1,5)+Str(t2,11,2)+Str(t3,11,2)+Str(t4,11,2))
   ? nNegrita("---------------------------------------------------------------------------")
   Eject
   EndPrn()
endif
bs->(dbCloseArea())
ferase(tmpdbf)
ferase(tmpntx)
Restore Screen From Scr
Return

Procedure cartabajadeb(ptitular,pcodigo,pfechabaja)
Servicio->(DbSeek(pCodigo,.F.))
StartPrint(plaser,1)
?? nExpande(empresa)
? nNegrita("Préstamos personales")
? "---------------------------------------------------------------------------"
? nComprime(direcc+" - "+telef)
?
? nNegrita(PADL(UPPER(FmtDay(pfechabaja,"CORDOBA,")),75))
?
? nNegrita('       Señores:  '+mae_Cli->(cmpReturn(ptitular,{|| nombre},1,.f.)))
? nNegrita('       Domicilio:'+mae_cli->domicilio)
? nNegrita('                 Barrio '+Barrios->(CmpReturn(mae_cli->Barrio,{||Descrip})))
? nNegrita('                 '+Str(mae_cli->CodPost,4)+"-"+mae_cli->Localidad)
?
SetNegrita(.t.)
?
?
?
?
?
? "   Estimado Cliente:"
?
? "                      Nos dirijimos a ud con el motivo de informarle que el"
?
? "   Servicio de Debito Automatico por Tarjeta de Crédito FACIL CARD fue sus-"
?
? "   pendido debido a que su tarjeta de credito se encuentra en  el  DEPARTA-"
?
? "   MENTO LEGALES de la empresa.-"
?
? "   Por lo tanto, queda suspendido a partir del dia de la fecha el servicio"
?
? "   "+alltrim(servicio->descrip)+".-"
?
? "   Para mas informacion llamar al (0351) 4218991  o  Dirijirse  a  nuestras"
?
? "   oficinas citas en",AllTrim(Direcc)+"-"
?
?
?
? "                           Sin otro particular Saluda muy atte."
SetNegrita(.f.)
eject
EndPrint()
Return
