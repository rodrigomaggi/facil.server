#include "print.ch"
#include "inkey.ch"

Procedure DistCapInt()
Local scr:= saveScreen()
Local pos
Local aCapi
Local aInte
Local xctatope
Local xVto
Local cod:= space(3)
Local cre:= 0
While .t.
   nRecu(5,5,10,70)
   @ 6,6 Say " Codigo:" Get Cod Picture "@!" Valid ayudaCred(@Cre,@Cod,1)
   @ 7,6 Say "Credito:" Get Cre Picture "9999999999" Valid ayudaCred(@Cre,@Cod,2)
   Read
   if LastKey()==27
      exit
   endif
   aCapi:= {}
   aInte:= {}
   StartPrn(,1)
   if en_ajc(mae_cred->codop,mae_cred->nrocred)
      ? "Credito en Legales"
   endif
   ? "Cliente:",Mae_Cli->(cmpreturn(Mae_cred->codsolic,{|| str(codigo)+' '+left(nombre,30)},1,.f.))
   ? "Fecha de Otorgamiento:",Mae_Cred->FecAlta
   ? "Importe de Cuota:",Mae_Cred->ImpCuota
   ? "Cantidad de Cuotas:",Mae_Cred->Cuotas
   ? "Fecha Primer Vencimiento:",Mae_Cred->FecVto
   ? "Capital Otorgado:",Mae_Cred->Capital
   ? "Distribucion de Capital e Interes"
   ? "CT   VTO.      CAPITAL    INTERES"
   For pos:= 1 to mae_cred->cuotas
      aAdd(aCapi,0)
      aAdd(aInte,0)
   EndFor
   if mae_cred->coddev>0
      do case
      case mae_cred->coddev==1
         xctatope:= 2
      case mae_cred->coddev==2
         xctatope:= 3
      case mae_cred->coddev==3
         xctatope:= 4
      case mae_cred->coddev==4
         xctatope:= 7
      endcase
      For pos:= 1 to xctatope
          aCapi[pos]:= round(mae_cred->impCuota,2)
          aInte[pos]:= 0
      endFor
      xcapiaux:= mae_cred->((capital-(impcuota*xctatope))/(cuotas-xctatope))
      For pos:= xctatope+1 to mae_cred->cuotas
          aCapi[pos]:= round(xcapiaux,2)
          aInte[pos]:= round(mae_cred->(impCuota-xcapiaux),2)
      endFor
   else
      For pos:= 1 to mae_cred->cuotas
          aCapi[pos]:= round(mae_cred->(capital/cuotas),2)
          aInte[pos]:= round(mae_cred->(impCuota-(capital/cuotas)),2)
      endFor
   endif
   xvto:= Mae_Cred->FecVto
   For pos:= 1 to mae_cred->cuotas
      ? str(pos,2),xvto,Str(aCapi[pos],10,2),Str(aInte[pos],10,2)
      xvto:= incmonth(xvto,1)
   EndFor
   Eject
   EndPrn()
enddo
Restore Screen From Scr
Return

Function Consulta(pCre)
Local Scr:= SaveScreen(),Cod:= '   ',Cre:= 0,oldColor:= SetColor(nGetColor(6))
Local I,ADatos:= {},aStr:= {},aColor:= {},punitAux:= 0,tDias:= tPunit:= tSaldo:= carta:= saldCuot:= 0
Local tarje:= 0,rechono:= phono:= thono:= 0,abona:= 0,descu:= 0,gasto:= 0,descuTarj:= gastotarj:=0,numrec,xMarti:= ImpreJu:= " ",totalAux,gastoAux,descuAux,abonaAux,aAux,xCancela:= " ",xPuniJ:= 0
local oldkey3,oldkey5,oldkey6,oldkey8,oldkey9,oldkeyas,fin:= .f.,wTarje,xInteres,xSalGast,xIntCob,xNroLiq,xCartas
local capiant:= inteant:= 0,xmodo:= 0,smora:= .t.,pvez:= .t.,stmora:= 0,rtamorato:= {.f.}
local f
local gastosjudi:= 0
While .t.
   auddescu:= .f.
   xSalGast:= 0
   if fin
      exit
   else
      if pcre!=nil
         fin:= .t.
      endif
   endif
   xLetra:= "B"
   tDias:= tPunit:= tSaldo:= 0
   tarje:= 0
   abona:= 0
   rechono:= 0
   phono:= 0
   thono:= 0
   descu:= 0
   auddescu:= .f.
   gasto:= 0
   gastosjudi:= 0
   gastoTarj:= 0
   descuTarj:= 0
   xCartas:= 0
   carta:= 0
   aDatos:= {}
   aStr:= {}
   aFP:= {}
   aColor:= {}
   SetPos(0,0)
Text
 ÚDNI:            ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ¿
 ³CODIGO:    CREDITO:                 DESCRIPCION:                           ³
 ÃÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ´
 ³SOLICITANTE:                                         TE:                   ³
 ³GARANTE....:                                         TE:                   ³
 ÆÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÑÍÍÑÍÍÍÍÍÍÍÍÑÍÍÍÍÍÍÍÍÑÍÍÍÍÑÍÍÍÍÍÍÍÑÍÍÍÍÍÍÍµ
 ³Fecha Liquidaci¢n:               ³CT³ VENCIM.³ULT.PAGO³DIAS³PUNITO.³ SALDO ³
 ³Monto Cuota......:               ³  ³        ³        ³    ³       ³       ³
 ³Cuotas...........:               ³  ³        ³        ³    ³       ³       ³
 ³Cuotas adeudadas.:               ³  ³        ³        ³    ³       ³       ³
 ³1§ Vencimiento...:               ³  ³        ³        ³    ³       ³       ³
 ³Mora.............:               ³  ³        ³        ³    ³       ³       ³
 ³Gastos...........:               ³  ³        ³        ³    ³       ³       ³
 ³Capital..........:               ³  ³        ³        ³    ³       ³       ³
 ³ ÉÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍ» ³  ³        ³        ³    ³       ³       ³
 ³ º IMPORTE ABONADO:            º ³  ³        ³        ³    ³       ³       ³
 ³ º GASTOS ........:            º ³  ³        ³        ³    ³       ³       ³
 ³ º DESCUENTO......:            º ³  ³        ³        ³    ³       ³       ³
 ³ º TARJETA CREDITO:            º ³  ³        ³        ³    ³       ³       ³
 ³ º         CARTAS.:            º ³  ³        ³        ³    ³       ³       ³
 ³ º       DESCUENTO:            º ³  ³        ³        ³    ³       ³       ³
 ÆÍÊ TOTAL GENERAL  :            ÊÍÏÍÍÏÍÍÍÍÍÍÍÍÏÍÍÍÍÍÍÍÍØÍÍÍÍØÍÍÍÍÍÍÍØÍÍÍÍÍÍÍµ
 ³                                                TOTAL ³    ³       ³       ³
 ³                                                      ÃÄÄÄÄÁÄÄÄÄÄÄÄÁÄÄÄÄÄÄÄÙ
EndText
   if pCre==Nil
      xdni:= _UltDni
      @ 1,10 Get xDni  Valid {|| AyuCli(@xdni), verCredito(xDni,@Cre,@Cod), .t. } Picture "99999999"
      @ 2,10 Get Cod Picture "@!" Valid ayudaCred(@Cre,@Cod,1)
      @ 2,22 Get Cre Picture "9999999999" Valid ayudaCred(@Cre,@Cod,2)
      Read
      if LastKey()==27
         exit
      endif
   else
      Cre:= Val(SubStr(pCre,4))
      Cod:= Left(pCre,3)
      if !mae_cred->(cmpreturn(pCre,,3,.f.))
         exit
      endif
   endif

   Cod:= mae_cred->codop
   @ 2,10 Say Cod Picture "@!"
   @ 2,22 Say Cre Picture "9999999999"
   @ 2,51 Say Mae_oper->(cmpReturn(Cod,{|| descrip },1,.f.)) Picture "@!"
   if mae_cred->comercio>0
      @ 3,30 Say " COMERCIO: "+Comercio->(cmpReturn(mae_cred->comercio,{|| nombre },1,.f.))
   endif
   @ 4,15 Say Mae_Cli->(cmpreturn(Mae_cred->codsolic,{|| str(codigo)+' '+left(nombre,30)},1,.f.)) Picture "@!"
   @ 4,59 Say Mae_Cli->Telefono
   @ 5,15 Say Mae_Cli->(cmpreturn(Mae_cred->codgara ,{|| str(codigo)+' '+left(nombre,30)},1,.f.)) Picture "@!"
   @ 5,59 Say Mae_Cli->Telefono

   if mae_cli->(cmpreturn(mae_cred->codsolic,,1,.f.))

      if pcre==nil
         verSolTarj(mae_cred->codsolic)
         VerCheques(mae_cred->codsolic)
         //VerMensajes(mae_cred->codsolic)
      endif

   endif
   if mae_cred->codgara<>0 .and. mae_cli->(cmpreturn(mae_cred->codgara,,1,.f.))

      if pcre==nil
         verSolTarj(mae_cred->codgara)
         VerCheques(mae_cred->codgara)
         //VerMensajes(mae_cred->codgara)
      endif

   endif
   aMsg:= {}
   if mae_cred->propio$NOPROPIO
      do case
      case mae_cred->propio=="F"
         aAdd(aMsg,{"ATENCION","CREDITO DE FAMA RESIDUAL"})
      case mae_cred->propio=="N"
         aAdd(aMsg,{"ATENCION","CREDITO DE OTORGADO A "+Competencia})
      otherwise
         aAdd(aMsg,{"ATENCION","CREDITO NO PERTENECE A LA FIRMA"})
      endcase
   endif
   if pcre<>nil
      if infocob->(cmpReturn(_ultdni,,1,.f.))
         pv:= .t.
         While infoCob->(!Eof() .and. titular==_ultdni)
             aAdd(aMsg,{Mae_Cli->(cmpreturn(_ultdni,{|| alltrim(nombre)},1,.f.,.t.))+" esta en cobrador desde "+dtoc(infoCob->FecCob),;
                         Str(infoCob->codcob)+"-"+cobrador->(cmpReturn(infoCob->codcob,{|| nombre},1,.f.))})
             if !empty(AllTrim(infoCob->informe1))
                aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe1))
             endif
             if !empty(AllTrim(infoCob->informe2))
                aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe2))
             endif
             if !empty(AllTrim(infoCob->informe3))
                aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe3))
             endif
             if !empty(AllTrim(infoCob->(informe1+informe2+informe3)))
                aAdd(aMsg[len(aMsg)],"Fecha del informe: "+dtoc(infoCob->fecinfo))
             endif
             pv:= .f.
             infoCob->(dbSkip())
         EndDo
      endif
   else
      if infocob->(cmpReturn(mae_Cred->codsolic,,1,.f.))
         pv:= .t.
         While infoCob->(!Eof() .and. titular==mae_cred->codsolic)
             aAdd(aMsg,{Mae_Cli->(cmpreturn(mae_cred->codsolic,{|| alltrim(nombre)},1,.f.,.t.))+" esta en cobrador desde "+dtoc(infoCob->FecCob),;
                         Str(infoCob->codcob)+"-"+cobrador->(cmpReturn(infoCob->codcob,{|| nombre},1,.f.))})
             if !empty(AllTrim(infoCob->informe1))
                aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe1))
             endif
             if !empty(AllTrim(infoCob->informe2))
                aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe2))
             endif
             if !empty(AllTrim(infoCob->informe3))
                aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe3))
             endif
             if !empty(AllTrim(infoCob->(informe1+informe2+informe3)))
                aAdd(aMsg[len(aMsg)],"Fecha del informe: "+dtoc(infoCob->fecinfo))
             endif
             pv:= .f.
             infoCob->(dbSkip())
         EndDo
      endif
      if mae_Cred->codgara<>0 .and. infocob->(cmpReturn(mae_Cred->codgara,,1,.f.))
         pv:= .t.
         While infoCob->(!Eof() .and. titular==mae_cred->codgara)
             aAdd(aMsg,{Mae_Cli->(cmpreturn(mae_cred->codsolic,{|| alltrim(nombre)},1,.f.,.t.))+" esta en cobrador desde "+dtoc(infoCob->FecCob),;
                         Str(infoCob->codcob)+"-"+cobrador->(cmpReturn(infoCob->codcob,{|| nombre},1,.f.))})
             if !empty(AllTrim(infoCob->informe1))
                aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe1))
             endif
             if !empty(AllTrim(infoCob->informe2))
                aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe2))
             endif
             if !empty(AllTrim(infoCob->informe3))
                aAdd(aMsg[len(aMsg)],AllTrim(infoCob->informe3))
             endif
             if !empty(AllTrim(infoCob->(informe1+informe2+informe3)))
                aAdd(aMsg[len(aMsg)],"Fecha del informe: "+dtoc(infoCob->fecinfo))
             endif
             pv:= .f.
             infoCob->(dbSkip())
         EndDo
      endif
   endif
   if en_AJC(cod,cre)
      xmmm:= if(!Empty(Caj_cred->Cancela),"Canc. "+dtoc(caj_Cred->Cancela),"")
      xmmm+= if(!Empty(Caj_cred->Fec1)," Ex.J. "+dtoc(caj_Cred->Fec1),"")
      xmmm+= if(!Empty(Caj_cred->Fec3)," Inc. "+dtoc(caj_Cred->Fec3),"")
      xmmm+= if(!Empty(Caj_cred->Fec2)," Jud. "+dtoc(caj_Cred->Fec2),"")
      aAdd(aMsg,{"ATENCION CREDITO EN LEGALES",;
                 "ABOGADO:"+Abogado->(cmpReturn(caj_cred->abogado,{|| Nombre},1,.f.)),;
                  xmmm})
      @ 6,02 Say "EN LEGALES" color nGetColor(14)
      xbuscar:= space(19)+cod+str(cre,10)
      //veo cuentas bancarias
      ctajud->(dbSetOrder(2))
      if ctajud->(dbSeek(cod+str(cre,10),.f.))
         aAdd(aMsg,{"CTA.BANC.DEP.JUDICIALES:"})
         mp:= len(aMsg)
         while ctajud->(!Eof() .and. codop==cod .and. nrocred==cre)
            aAdd(aMsg[mp],"CTA:"+alltrim(ctajud->ctabanc)+" Fec.Alta:"+dtoc(ctajud->fecha))
            ctajud->(dbSkip())
         enddo
         depjud->(dbSetOrder(1))
         if depjud->(dbSeek(cod+str(cre,10),.f.))
            while depjud->(!Eof() .and. codop==cod .and. nrocred==cre)
               aAdd(aMsg[mp],"SALDO AL:"+dtoc(depjud->fecha)+" "+alltrim(depjud->ctabanc)+" "+str(depjud->importe,10,2))
               xfecant:= depjud->fecha
               xfectop:= date()
               depjud->(dbSkip())
               xmostrar:= .f.
               if depjud->(!Eof() .and. codop==cod .and. nrocred==cre)
                  if depjud->fecha <> xfecant
                     //mostrar pagos entre fechas
                     xfectop:= depjud->fecha-1
                     xmostrar:= .t.
                  endif
               else
                  xmostrar:= .t.
               endif
               if xmostrar
                  xpagos:= 0
                  cta_cte->(dbSetOrder(1))
                  if cta_cte->(dbSeek(cod+str(cre,10),.f.))
                     while cta_cte->(!Eof() .and. codop==cod .and. nrocred==cre)
                        if cta_cte->codint==2
                           if cta_cte->fecalt >= xfecant .and. cta_cte->fecalt <= xfectop
                              //sumo los pagos
                              xpagos += cta_cte->(haber-debe)
                           endif
                        endif
                        cta_cte->(dbSkip())
                     enddo
                  endif
                  aAdd(aMsg[mp]," *** PAGOS:"+str(xpagos,10,2))
               endif
            enddo
         endif
      endif
   endif
   //agregar gastos
   Gastoscr->(dbSetOrder(2))
   if Gastoscr->(dbSeek(cod+Str(Cre,10),.f.))
      aAdd(aMsg,{"CONTROL DE GASTOS"})
      mp:= len(aMsg)
      While Gastoscr->(!Eof() .and. codop==cod .and. nrocred==cre)
         aAdd(aMsg[mp],DTOC(Gastoscr->fecha)+" "+Str(gastoscr->monto,10,2)+" "+mot_gast->(cmpreturn(gastoscr->codigo,{|| descrip },1,.f.)))
         Gastoscr->(dbSkip())
      EndDo
   endif
   //fin agregar gastos
   vermsgcred(aMsg)
   if en_AJC(cod,cre)
      lstInformeAbo(xbuscar,Mae_cred->codsolic,0,.t.)
   endif
   if mae_cred->propio$NOPROPIO
      f:= feciniact
   else
      f:= date()
   endif
   @ 7,21 Say DToC(Mae_Cred->FecAlta)+' '+Str(Mae_Cred->HoraAlta)
   @ 8,21 Say Mae_Cred->ImpCuota Picture "9999999.99"
   @ 9,21 Say Mae_Cred->Cuotas   Picture "99"
   @10,21 Say Mae_Cred->CuotAdeu Picture "99"
   @11,21 Say Mae_Cred->FecVto
   @12,21 Say GetMora() Picture "999"
   @13,21 Say Mae_Cred->Gastos  Picture "9999999.99"
   @14,21 Say Mae_Cred->Capital Picture "9999999.99"
   cuotasAdeuCtrl:= 0
   For I:= 1 To Mae_Cred->Cuotas
       if Empty(mae_Cred->cancelado)
          if !en_AJC(cod,cre)
             punitAux:= Punitorios(I,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,round(0.09/30,10)))
          else
             if !empty(caj_Cred->fec2) .and. empty(caj_cred->fec3)
                punitAux:= 0
             else
                punitAux:= Punitorios(I,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,round(0.09/30,10)))
             endif
          endif
          saldoCuot:= SaldoCuota(I)
          dp:= DiasPunit(I)
          up:= UltPago(I)
       else
          punitAux:= 0
          saldoCuot:= 0
          dp:= 0
          up:= CUltPago(I)
       endif
       aAdd(aDatos,{I,VencimCuot(I),up,dp,Round(SaldoCuot*PunitAux,2),0})
       aDatos[i,6]:= Round(SaldoCuot+Round(aDatos[i,5],2),2)
       aAdd(aStr,Str(aDatos[i,1],2)+'³'+DtoC(aDatos[i,2])+'³'+DtoC(aDatos[i,3])+'³'+Str(aDatos[i,4],4)+'³'+Str(aDatos[i,5],7,2)+'³'+Str(aDatos[i,6],7,2))
       if aDatos[i,2]>lstday(date())
          //aca control de descuento

       endif
       if nIsColor()==1
          do case
          case !empty(aDatos[i,6]) .and. aDatos[i,2]<f
               //cuota vencida
               if i==PrimCuotAdeu()
                  // primer cuota impaga
                  aAdd(aColor,{'R/G+','R/W+'})
               else
                  aAdd(aColor,{'R/G','R/W'})
               endif
          case !empty(aDatos[i,6])
               //cuota impaga no vencida
               if i==PrimCuotAdeu()
                  // primer cuota impaga
                  aAdd(aColor,{'B/G+','B/W+'})
               else
                  aAdd(aColor,{'B/G','B/W'})
               endif
          otherwise
               //cuota paga
               aAdd(aColor,{'W/G+','W/W+'})
          endcase
       else
          do case
          case !empty(aDatos[i,6]) .and. aDatos[i,2]<f
               //cuota vencida
               if i==PrimCuotAdeu()
                  // primer cuota impaga
                  aAdd(aColor,{'B/G+','I'})
               else
                  aAdd(aColor,{'W/G+','I'})
               endif
          case !empty(aDatos[i,6])
               //cuota impaga no vencida
               if i==PrimCuotAdeu()
                  // primer cuota impaga
                  aAdd(aColor,{'B/G','I'})
               else
                  aAdd(aColor,{'W/G','I'})
               endif
          otherwise
               //cuota paga
               aAdd(aColor,{'W/G','I'})
          endcase
       endif
       if abs(round(aDatos[i,6],2))>=0.01
          cuotasAdeuCtrl++
       endif
       tDias += aDatos[i,4]
       tPunit+= aDatos[i,5]
       tSaldo+= aDatos[i,6]
   EndFor
   @23,57 Say tDias  Picture "9999"
   @23,62 Say tPunit Picture "9999.99"
   @23,70 Say tSaldo Picture "9999.99"
   if cuotasAdeuCtrl!=mae_Cred->CuotAdeu
      Error("ERROR EN CANTIDAD DE CUOTAS ADEUDADAS",;
            "SE RECOMIENDA REORGANIZAR INDICES")
      if Confirm("SELECCIONE: ",{"ARREGLAR","CONTINUAR"})==1
         mae_cred->(nrLock())
         replace mae_cred->cuotAdeu with cuotasAdeuCtrl
         mae_cred->(ndbunlock())
         mae_cred->(dbCommit())
      endif
      Loop
   endif
   @ 23,02 Say "<Enter> Continuar  <Esc> Cancelar"
   nChoice(8,36,21,76,aStr,aColor,PrimCuotAdeu())
   @ 23,02 Clear to 23,49
   if lastkey()==27
      loop
   endif
   if en_AJC(cod,cre)
      @ 6,02 Say "EN LEGALES (F3->MAS DATOS)" color nGetColor(14)
   endif
   if empty(Round(tSaldo,2)) .and. if(en_ajc(cod,cre),!Empty(caj_Cred->cancela),.t.)
      @ 23,02 Say "*** CREDITO CANCELADO ***    <F5> Cta.Cte Cr‚dito.  "
      @ 24,02 Say "<F6> Ver Tarjeta Credito            <F8> Cobrador.  "
      oldkey3:= SetKey(K_F3)
      oldkey5:= SetKey(K_F5)
      oldkey6:= SetKey(K_F6)
      oldkey8:= SetKey(K_F8)
      oldkeyas:= SetKey(K_ALT_S)
      SetKey(K_F3,{|| xx:= SetKey(K_F3,oldkey3),infLegales(cod,cre),SetKey(K_F3,xx)})
      SetKey(K_F5,{|| xx:= SetKey(K_F5,oldkey5),infcuecor(cod,cre),SetKey(K_F5,xx)})
      SetKey(K_F6,{|| xx:= SetKey(K_F6,oldkey6),consu_tarj(tarjetas->(cmpReturn(Mae_cred->codsolic,{|| NTarj },2,.f.))),SetKey(K_F6,xx)})
      SetKey(K_F8,{|| xx:= SetKey(K_F8,oldkey8),cobrador(mae_cred->codsolic),SetKey(K_F8,xx)})
      SetKey(K_ALT_S,{|| xx:= SetKey(K_ALT_S,oldkeyAS),Print_Sol(cod,cre),AnexoDatosPers(cod,cre,.t.),if(mae_cred->codgara>0,AnexoDatosPers(cod,cre,.f.),nil),SetKey(K_ALT_S,xx)})
      nInkey(0)
      SetKey(K_F3,oldKey3)
      SetKey(K_F5,oldKey5)
      SetKey(K_F6,oldKey6)
      SetKey(K_F8,oldKey8)
      SetKey(K_ALT_S,oldKeyas)
      loop
   endif
   if pcre!=nil .or. mae_cred->Propio$NOPROPIO
      @ 23,02 Say "<F5> Ver Cta.Cte Cr‚dito  <F8> Cobrador"
      @ 24,02 Say "<F6> Ver Tarjeta Cr‚dito  <F9> Morator."
      oldkey3:= SetKey(K_F3)
      oldkey5:= SetKey(K_F5)
      oldkey6:= SetKey(K_F6)
      oldkey8:= SetKey(K_F8)
      oldkeyas:= SetKey(K_ALT_S)
      SetKey(K_F3,{|| xx:= SetKey(K_F3,oldkey3),infLegales(cod,cre),SetKey(K_F3,xx)})
      SetKey(K_F5,{|| xx:= SetKey(K_F5,oldkey5),infcuecor(cod,cre),SetKey(K_F5,xx)})
      SetKey(K_F6,{|| xx:= SetKey(K_F6,oldkey6),consu_tarj(tarjetas->(cmpReturn(Mae_cred->codsolic,{|| NTarj },2,.f.))),SetKey(K_F6,xx)})
      SetKey(K_F8,{|| xx:= SetKey(K_F8,oldkey8),cobrador(mae_cred->codsolic),SetKey(K_F8,xx)})
      SetKey(K_ALT_S,{|| xx:= SetKey(K_ALT_S,oldkeyAS),Print_Sol(cod,cre),AnexoDatosPers(cod,cre,.t.),if(mae_cred->codgara>0,AnexoDatosPers(cod,cre,.f.),nil),SetKey(K_ALT_S,xx)})
      nInkey(0)
      SetKey(K_F3,oldKey3)
      SetKey(K_F5,oldKey5)
      SetKey(K_F6,oldKey6)
      SetKey(K_F8,oldKey8)
      SetKey(K_ALT_S,oldKeyas)
      loop
   endif
   while .t.
      xtaraldia:= .t.
      abona:= round(aDatos[nPrimCuotAdeu(),6],2)
      xSalGast:= 0
      if !en_ajc(cod,cre) .and. tarjetas->(cmpReturn(Mae_cred->codsolic,,2,.f.))
         tarje:= saldo_tarj(Mae_cred->codsolic,@xInteres,@xIntCob,@xNroLiq,@wtarje,@xCartas,,,,,@xSalGast)
         liquida->(ordSetFocus(2))
         liquida->(dbSeek(str(tarjetas->titular+1,8),.t.))
         liquida->(dbSkip(-1))
         liquida->(ordSetFocus(1))
         if liquida->Titular==tarjetas->titular .and. liquida->feccierre<date()
            if max(tarje,0) > round(max(0,liquida->(sald_act+dsald_act)/2),2)  //solo comparo saldos positivos
               xtaraldia:= .f.
            endif
         endif
      else
         tarje:= 0
         wtarje:= .f.
      endif
      auddescu:= .f.
      descu:= 0
      gasto:= Mae_Cred->Gastos
      gastotarj:= xSalGast
      descuTarj:= 0
      tarje-= round(gastotarj,2)
      //
      rtamorato:= EnMoratoria(cod,cre,nil)
      //
      if !rtamorato[1]
         smora:= .f.
         pagosmor:= 0
         morator->(cmpReturn(cod+Str(cre,10)+dtos(date()),,1,.t.))
         if morator->(codop+str(nroCred)==cod+Str(cre,10))
            smora:= .t.
            pagosmor:= 0
            morapag->(cmpReturn(cod+Str(cre,10),,1,.t.))
            while morapag->(!Eof() .and. codop==cod .and. nrocred==cre)
               if Rangos(morapag->FecPago,morator->fecha,morator->fecven)
                  pagosmor+= morapag->monto
               endif
               morapag->(dbSkip())
            enddo
            stmora:= morator->montoCR-pagosmor
            abona:= morator->montoCR-pagosmor
            descu:= tSaldo-abona
            gasto:= 0
            descuTarj:= 0
            tarje:= 0
            gastotarj:= 0
         endif
      else
         smora:= .t.
         pagosmor:= rtamorato[5]
         abona   := rtamorato[11]
         stmora  := rtamorato[3]
         phono   := rtamorato[17]
         thono   := rtamorato[15]
         descu   := 0
         gasto   := 0
         if abs(abona-stmora)<0.001
            if tSaldo>stmora
               descu:= tSaldo-stmora
            else
               gasto:= stmora-tSaldo
               abona-= gasto
            endif
         else
            if tSaldo<Abona //agregado para que se carguen gastos
               gasto:= Abona-tSaldo
               Abona-= gasto
            endif
         endif
         descuTarj:= 0
         tarje:= 0
         gastotarj:= 0
      endif
      if smora
         BEEP_ERROR()
         BEEP_ERROR()
         BEEP_ERROR()
         BEEP_ERROR()
         if rtamorato[1]
            if !rangos(caj_cred->abogado,20,40)
               if rtamorato[7]=="A"
                  cPlanMora()
               endif
               volver:= .f.
               ok4:= SetKey(K_F4,{|| volver:= .t.,pasePlanMora("C",tsaldo)})
               Error("CREDITO EN MORATORIA","F4 - Cambio Plan","PLAN ACT.:"+rtamorato[7]+if(rtamorato[7]=="A"," VENC:"+dtoc(rtamorato[9]),""))
               SetKey(K_F4,ok4)
               if volver
                  Loop
               endif
            endif
            if rtamorato[7]=="C"
               cPlanMora()
            endif
         else
            Error("CREDITO EN MORATORIA")
         endif
      endif
      @ 23,02 Say "<F5> Ver Cta.Cte Cr‚dito  <F8> Cobrador"
      @ 24,02 Say "<F6> Ver Tarjeta Cr‚dito  <F9> Morator."
      oldkey3:= SetKey(K_F3)
      oldkey5:= SetKey(K_F5)
      oldkey6:= SetKey(K_F6)
      oldkey8:= SetKey(K_F8)
      oldkey9:= SetKey(K_F9)
      oldkeyas:= SetKey(K_ALT_S)
      SetKey(K_F3,{|| xx:= SetKey(K_F3,oldkey3),infLegales(cod,cre),SetKey(K_F3,xx)})
      SetKey(K_F5,{|| xx:= SetKey(K_F5,oldkey5),infcuecor(cod,cre),SetKey(K_F5,xx)})
      SetKey(K_F6,{|| xx:= SetKey(K_F6,oldkey6),consu_tarj(tarjetas->(cmpReturn(Mae_cred->codsolic,{|| NTarj },2,.f.))),SetKey(K_F6,xx)})
      SetKey(K_F8,{|| xx:= SetKey(K_F8,oldkey8),cobrador(mae_cred->codsolic),SetKey(K_F8,xx)})
      regmora:= 0
      emiteanti:= .f.
      if rangos(caj_cred->abogado,20,40)
         if !empty(caj_cred->fec2)
            //si estoy en abogado y no tengo plan preguntar si cargo plan
            moracred->(cmpReturn(cod+Str(cre,10)+dtos(date()),,1,.t.))
            if !(moracred->(codop+str(nrocred)==cod+Str(cre,10)) .and. moracred->fecven>=date())
               MoraAboCr()
            endif
         endif
      else
         SetKey(K_F9,{|| xx:= SetKey(K_F9,oldkey9),moratoria(),kesc(),SetKey(K_F9,xx)})
      endif
      SetKey(K_ALT_S,{|| xx:= SetKey(K_ALT_S,oldkeyAS),Print_Sol(cod,cre),AnexoDatosPers(cod,cre,.t.),if(mae_cred->codgara>0,AnexoDatosPers(cod,cre,.f.),nil),SetKey(K_ALT_S,xx)})
      if mae_oper->mutual .and. mae_cred->mutual!="N"
         descu:= mae_cred->(impcuota*(mae_oper->descmut/100))
         abona-= descu
         gasto:= 0
      endif
      benefaux:= 0
      beneficio:= 0
      if mae_cred->porcpunt>0 .and. xtaraldia
         //if mae_cred->montopunt==0
            beneficio:= mae_cred->(capital*(mae_cred->porcpunt/100))
         //else
         //   beneficio:= mae_cred->montopunt
         //endif
         for i:= 1 to len(aDatos)
            vtoaux:= VencimCuot(I)
            if vtocred->(cmpreturn(vtoaux,,1,.f.))
               vtoaux:= vtocred->nuevto
            endif
            if vtoaux<aDatos[i,3] //esto es para controlar el premio puntualidad
               beneficio:= 0
               exit
            else
               if val(str(aDatos[i,5],10,2)) > val(str(mae_cred->impcuota,10,2)) .or. aDatos[i,4] > 0 //esto es para controlar el premio puntualidad
                  beneficio:= 0
                  exit
               endif
            endif
         endfor
      endif
      if !emiteanti
         auxabona:= abona
         benefaux:= beneficio
         @ 16,22 Get abona Picture "9999999.99" valid valiAbo(abona,gasto,smora,stmora)
         @ 17,22 Get gasto Picture "9999999.99" when {|| gasto:= if(smora,if(abona==auxabona,gasto,0),gasto),.f.}
         @ 18,22 Get descu Picture "9999999.99" when {|| beneficio:= benefaux,descu:=if(smora,if(abona==stmora,descu,0),if(CtrlPuntual(@abona,@descu,tsaldo,@beneficio),descu,descu)),!smora} valid descu==0 .or. rangos(descu,0,round(tsaldo+gasto-abona,2))
         if mae_oper->mutual .and. mae_cred->mutual!="N"
            tarje:= 0
            gastotarj:= 0
            descutarj:= 0
         else
            @ 19,22 Get tarje Picture "9999999.99" when !en_ajc(cod,cre) valid rangos(tarje,0)
            @ 20,22 Get gastotarj Picture "9999999.99" when .f.
            @ 21,22 Get descuTarj Picture "9999999.99" when tarje>0 Valid rangos(descuTarj,0,tarje+gastoTarj)
         endif
         Read
         if lastkey()<>27
            if thono > 0
               if rtamorato[7]=="C"
                  auxihono:= phono
                  hscr:= saveScreen()
                  nrecu(5,5,8,40)
                  @ 6,6 Say "Saldo de Honorarios: "+str(thono,10,2)
                  @ 7,6 Say " Pago de honorarios:" Get phono Picture "9999999.99" valid phono >= auxihono .and. phono<=thono
                  Read
                  restore Screen From hscr
               else
                  auxihono:= phono
                  hscr:= saveScreen()
                  nrecu(5,5,8,40)
                  @ 6,6 Say "Saldo de Honorarios: "+str(thono,10,2)
                  @ 7,6 Say " Pago de honorarios:" Get phono Picture "9999999.99" valid phono >= 0 .and. phono<=thono
                  Read
                  restore Screen From hscr
               endif
            endif
         endif
      else
         smora:= .t.
         moracred->(dbGoto(regmora))
         if moracred->planact=="C"
            phono:= moracred->antihono
            thono:= moracred->hono
            abona:= moracred->anti
         else
            phono:= moracred->hono
            thono:= moracred->hono
            abona:= moracred->plan_a
         endif
         benefaux:= 0
         gasto:= 0
         descu := 0
         tarje:= 0
         gastotarj:= 0
         descutarj:= 0
         keyboard chr(13)
         inkey(0)
      endif
      SetKey(K_F3,oldKey3)
      SetKey(K_F5,oldKey5)
      SetKey(K_F6,oldKey6)
      SetKey(K_F8,oldKey8)
      SetKey(K_F9,oldKey9)
      SetKey(K_ALT_S,oldKeyas)
      @ 23,02 Clear to 24,49
      if !sMora .and. !(mae_oper->mutual .and. mae_cred->mutual!="N")
         gasto:= Mae_Cred->Gastos
         if abona<0
            gasto:= gasto+abona
            abona:= 0
         endif
         gastotarj:= xSalGast
      endif
      @ 22,22 Say abona+gasto+tarje+gastotarj+phono Picture "9999999.99" color "W+*"
      if LastKey()==27
         exit
      endif
      abog:= 0
      if en_ajc(cod,cre)
         abog:= caj_Cred->abogado
         if abog==0
            abog:= 4
         endif
      endif
      auditar:= .f.
      if !emiteanti
         aFP:= FormaPago(abona,gasto,tarje,gastotarj,Getmora(),mae_cred->codop,abog,smora,descu,descutarj,en_ajc(cod,cre),rtamorato,1)
         if LastKey()==27 .or. Empty(aFP)
            exit
         endif
      else
         aFP:= FormaPago(abona,gasto,tarje,gastotarj,Getmora(),mae_cred->codop,abog,smora,descu,descutarj,en_ajc(cod,cre),rtamorato,1)
      endif
      if !en_ajc(cod,cre)
         if mae_oper->mutual .and. mae_cred->mutual!="N"
            if pvez
               if !n_Login()
                  Return
               endif
               if !Autorizado("SUPER")
                  Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
                  Loop
               endif
            endif
            pvez:= .f.
            xmodo:= 3
         else
            xmodo:= 1
         endif
      else
         xmodo:= 1
      endif
      if en_ajc(cod,cre) .and. !str(caj_cred->abogado,1)$"045" .and. empty(caj_cred->fec3)
         exit
      else
         do case
         case round(abona-descu,2)>round(tSaldo,2)
              Error("ERROR EN CARGA DE DATOS","USTED ESTA ABONANDO UN IMPORTE MAYOR QUE EL SALDO","VERIFIQUE Y VUELVA A INTENTAR.")
              Loop
              if !n_Login()
                 Loop
              endif
              if !Autorizado("SUPER")
                 Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
                 loop
              endif
              exit
         case abs(round(abona+gasto-descu,2))<0.001
              Error("ERROR EN CARGA DE DATOS","NO SE PUEDE EMITIR RECIBOS CON IMPORTE CERO","VERIFIQUE Y VUELVA A INTENTAR.")
              if !n_Login()
                 Loop
              endif
              if !Autorizado("SUPER")
                 Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
                 loop
              endif
              auddescu:= .t.
              exit
         case round(descu,2)>round(abona+gasto,2) .and. !smora
              Error("ERROR EN CARGA DE DATOS","USTED ESTA DESCONTANDO UN IMPORTE MAYOR QUE EL PAGO","VERIFIQUE Y VUELVA A INTENTAR.")
              if !n_Login()
                 Loop
              endif
              if !Autorizado("SUPER")
                 Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
                 loop
              endif
              auddescu:= .t.
              exit
         otherwise
              exit
         endCase
      endif
   endDo
   if lastkey()!=27 .and. round(descu+descuTarj,2)<>0 .and. !smora .and. descu!=beneficio
      if !(mae_oper->mutual .and. mae_cred->mutual!="N")
         if !n_Login()
            Return
         endif
         if !Autorizado("SUPER")
            Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
            loop
         endif
      endif
   endif
   if lastkey()!=27 .and. en_ajc(cod,cre)
      save Screen to scraux
      numrec:= 0
      impreJu:= "S"
      xMarti:= " "
      xCancela:= " "
      xPuniJ:= 0
      if !emiteanti
         nRecu(10,10,14,40)
         @ 11,11 Say "Cancela:" Get xCancela Picture "!" valid xCancela$"SN"
         @ 12,11 Say "Imprime:" Get impreJu Picture "!" valid impreJu$"SN" when !(Rangos(caj_cred->abogado,20,40) .or. str(caj_cred->abogado,1)$"0456")
         @ 13,11 Say "Martillero:" Get xMarti Picture "!" valid xMarti$"SN"
         Read
      else
         if moracred->planact=="C"
            xCancela:= "N"
            impreju:= "S"
            xmarti:= "N"
         else
            xCancela:= "S"
            impreju:= "S"
            xmarti:= "N"
         endif
      endif
      Restore Screen From ScrAux
      GSUC:= "3"
      xmodo:=1
      if !emiteanti
         if xCancela=="S"
            if thono-phono>=0.01
               Error("No esta cancelado el honorario","No se puede cancelar la cuenta","Saldo de Honorarios: "+Str(thono-phono,10,2))
               Loop
            endif
            if !Empty(caj_Cred->fec2) .and. empty(caj_cred->fec3)
               //calcular el punitorio judicial
               nnPagos:= nnGastos:= nnDeudaIni:= 0
               xPuniJ:= JPunitorios(mae_oper->TasaJInt,@nnPagos,@nnGastos,@nnDeudaIni)
               //controlar si el saldo + punitorios de judiciales <= pago
               if Round(nnDeudaIni+nnGastos+xPuniJ,2)>Round(nnPagos+abona,2)
                  Error("No se puede cancelar","Saldo+Gastos+Punitorios Judiciales:"+Str(nnDeudaIni+nnGastos+xPuniJ+Mae_cred->Gastos,10,2),"Pago:"+Str(nnPagos+abona+Mae_cred->Gastos,10,2))
                  if Confirm("Cancela igualmente:",{"Si","No"})==1
                     if !n_Login()
                        Loop
                     endif
                     if !Autorizado("SUPER")
                        Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
                        Loop
                     endif
                  else
                     Loop
                  endif
               endif
               if round(abona,2)>round(tSaldo,2)
                  gasto+= Round(abona-tSaldo,2)
                  gastosjudi:= Round(abona-tSaldo,2)
                  abona-= gastosjudi
                  //aDatos[nPrimCuotAdeu(),5]+= Round(abona-tSaldo,2) //aca //tendira que aumentar los gastos y no los punitorios
                  //aDatos[nPrimCuotAdeu(),6]+= Round(abona-tSaldo,2)
               else
                  //poner descuento
                  descu:= tsaldo-abona
                  auddescu:= .t.
               endif
            else
               if round(abona,2)<round(tSaldo-descu,2)
                  if !n_Login()
                     Loop
                  endif
                  if smora
                     if !Autorizado("EXTRASUP")
                        Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
                        Loop
                     endif
                  else
                     if !Autorizado("SUPER")
                        Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
                        Loop
                     endif
                  endif
                  //poner descuento
                  descu:= tsaldo-abona
                  auddescu:= .t.
               else
                  if round(abona,2)>round(tSaldo-descu,2)
                     //poner recargo
                     aDatos[nPrimCuotAdeu(),5]+= Round(abona-tSaldo,2)
                     aDatos[nPrimCuotAdeu(),6]+= Round(abona-tSaldo,2)
                  endif
               endif
            EndIf
         else
            if round(abona,2)>round(tSaldo,2)
               if !Empty(caj_Cred->fec2)
                  gasto+= Round(abona-tSaldo,2)
                  gastosjudi:= Round(abona-tSaldo,2)
                  abona-= gastosjudi
               else
                  aDatos[nPrimCuotAdeu(),5]+= Round(abona-tSaldo,2)
                  aDatos[nPrimCuotAdeu(),6]+= Round(abona-tSaldo,2)
               endif
            endif
         endif
      else
         if xCancela=="S"
            if round(abona,2)>round(tSaldo,2)
               if !Empty(caj_Cred->fec2)
                  gasto+= Round(abona-tSaldo,2)
                  gastosjudi:= Round(abona-tSaldo,2)
                  abona-= gastosjudi
               else
                  aDatos[nPrimCuotAdeu(),5]+= Round(abona-tSaldo,2) //aca
                  aDatos[nPrimCuotAdeu(),6]+= Round(abona-tSaldo,2)
               endif
            else
               //poner descuento
               descu:= tsaldo-abona
            endif
         endif
      endif
      if impreju!='S'
         //controlar la cantidad de creditos o tarjetas que entran en el recibo
         //si es de abogado
         impupago->(dbSetOrder(2))
         aaAux:= {}
         xkey := impupago->(Dtos(Date())+'B3-'+AllTrim(Str(nroRecibo(caj_cred->abogado),10)))
         impupago->(dbSeek(xkey,.f.))
         While impupago->(!Eof() .and. dtos(fecha)+AllTrim(Recibo)==xkey)
            pos:= aScan(aaAux,{|x| x[1]+str(x[2],10) == impupago->(codop+Str(nroCred)) })
            if pos==0
               aAdd(aaAux,{impupago->codop,impupago->nrocred})
            endif
            impupago->(dbSkip())
         endDo
         impupago->(dbSetOrder(1))
         if len(aaAux)>40
            impreju:= 'S'
         endif
      endif
      //y controlar que todos sean creditos y esten el mismo abogado y no sean
      //extrajudi.
   endif
   if lastkey()!=27 .and. (emiteanti .or. Confirm("SELECCIONE:",{"GRABAR","CANCELAR"},23)==1)
      Start_TTS()
   // grabar e imprimir recibo
      if xCancela == "S"
         caj_cred->(nrlock())
         replace caj_cred->cancela with date()
         caj_Cred->(ndbunlock())
         caj_Cred->(dbCommit())
      endif
      totalgeneral:= 0
      gastoaux:= round(gasto,2)
      descuaux:= round(descu,2)
      abonaAux:= round(abona+gasto,2)
      totalAux:= 0
      aAux:= {}
      aReg:= {}
      if !en_ajc(cod,cre)
         GSUC:= GetEnv("SUC")
         do case
            case xmodo==1
               numrec:= ActRecurso(if(val(GetEnv("SUC"))==1,6,8)) // tomo numerador de recibos 6-SUC1  8-SUC2
            case xmodo==2
               numrec:= ActRecurso(if(val(GetEnv("SUC"))==1,29,30)) // tomo numerador de pagos sin recibo
            case xmodo==3
               numrec:= 0
         endCase
      else
         if ImpreJu=='S'
            numrec:= actRecurso(34)
            //cambiar
            impupago->(dbSetOrder(2))
            while impupago->(dbSeek(Dtos(Date())+'B3-'+AllTrim(Str(nroRecibo(caj_cred->abogado),10)),.f.))
               impupago->(nrLock())
               replace impupago->recibo with 'B3-'+AllTrim(Str(numrec,10))
               impupago->(ndbunlock())
               impupago->(dbCommit())
            endDo
            impupago->(dbSetOrder(1))
            cta_Cte->(dbSetOrder(3))
            while cta_Cte->(dbSeek('B3-'+AllTrim(Str(nroRecibo(caj_cred->abogado),10)),.f.))
               cta_Cte->(nrLock())
               replace cta_Cte->recibo with 'B3-'+AllTrim(Str(numrec,10))
               cta_Cte->(ndbunlock())
               cta_Cte->(dbCommit())
            endDo
            cta_Cte->(dbSetOrder(1))
            morapag->(dbSetOrder(3))
            while morapag->(dbSeek(Dtos(Date())+'B3-'+AllTrim(Str(nroRecibo(caj_cred->abogado),10)),.f.))
               morapag->(nrLock())
               replace morapag->recibo with 'B3-'+AllTrim(Str(numrec,10))
               morapag->(ndbunlock())
               morapag->(dbCommit())
            endDo
            morapag->(dbSetOrder(1))
            moracpag->(dbSetOrder(3))
            while moracpag->(dbSeek(Dtos(Date())+'B3-'+AllTrim(Str(nroRecibo(caj_cred->abogado),10)),.f.))
               moracpag->(nrLock())
               replace moracpag->recibo with 'B3-'+AllTrim(Str(numrec,10))
               moracpag->(ndbunlock())
               moracpag->(dbCommit())
            endDo
            moracpag->(dbSetOrder(1))
            rec_fac->(dbSetOrder(1))
            while rec_fac->(dbSeek(Dtos(Date())+'B3-'+AllTrim(Str(nroRecibo(caj_cred->abogado),10)),.f.))
               rec_fac->(nrLock())
               replace rec_fac->recibo with 'B3-'+AllTrim(Str(numrec,10))
               rec_fac->(ndbunlock())
               rec_fac->(dbCommit())
            endDo
            rec_fac->(dbSetOrder(1))
            promesas->(dbSetOrder(2))
            while promesas->(dbSeek(Dtos(Date())+'B3-'+AllTrim(Str(nroRecibo(caj_cred->abogado),10)),.f.))
               promesas->(nrLock())
               replace promesas->recibo with 'B3-'+AllTrim(Str(numrec,10))
               promesas->(ndbunlock())
               promesas->(dbCommit())
            endDo
            promesas->(dbSetOrder(1))
         else
            numRec:= NroRecibo(caj_cred->abogado)
         endif
      endif
      For i:= nPrimCuotAdeu() to len(aDatos)
          aAdd(aAux,{0,0,0})
          totalAux:= Round(aDatos[i,6],2)
          aAux[len(aAux),2]:= Round(gastoAux,2)
          totalAux+=Round(gastoAux,2)
          gastoAux:= 0
          if Round(totalAux,2)>Round(descuAux,2)
             aAux[len(aAux),3]:= Round(descuAux,2)
             totalAux-= Round(descuAux,2)
             descuAux:= 0
             if Round(totalAux,2)>=Round(abonaAux,2)
                aAux[len(aAux),1]:= Round(abonaAux,2)
                totalAux-= Round(abonaAux,2)
                abonaAux:= 0
                exit
             else
                aAux[len(aAux),1]:= Round(totalAux,2)
                abonaAux-= Round(totalAux,2)
             endif
          else
             aAux[len(aAux),3]:= Round(totalAux,2)
             descuAux-= Round(totalAux,2)
          endif
      EndFor
      For i:= 1 to len(aAux)
          if empty(round(aAux[i,1],2)) .and. empty(round(aAux[i,2],2)) .and. empty(round(aAux[i,3],2))
             exit
          endif
          reg:= 0
          xLetra:= "B"
          do case
             case xmodo==1
                xletra:= "B"
             case xmodo==2
                xletra:= "P"
             case xmodo==3
                xletra:= "M"
          endCase
          nu:= n_UserId()
          if !empty(round(aDatos[nPrimCuotAdeu()+I-1,5],2))
             // puni. cuota devengado
             cta_cte->(ndbAppend())
             reg:= cta_cte->(Recno())
             replace cta_cte->USERID  with nu
             replace cta_cte->CODIGO  with mae_cred->codsolic
             replace cta_cte->DEBE    with aDatos[nPrimCuotAdeu()+I-1,5]
             replace cta_cte->HABER   with 0
             replace cta_cte->CODOP   with mae_Cred->codop
             replace cta_cte->NROCRED with mae_cred->nrocred
             replace cta_cte->CUOTA   with nPrimCuotAdeu()+I-1
             replace cta_cte->FECALT  with date()
             replace cta_cte->FECMOV  with date()
             replace cta_cte->CODINT  with 3
             replace cta_cte->RECIBO  with xLetra+AllTrim(GSUC)+'-'+AllTrim(Str(numrec))
             cta_cte->(ndbunlock())
          endif
          if !empty(round(aAux[i,2],2))
             //gastos cta. devengado
             cta_cte->(ndbAppend())
             reg:= cta_cte->(Recno())
             replace cta_cte->USERID  with nu
             replace cta_cte->CODIGO  with mae_cred->codsolic
             replace cta_cte->DEBE    with aAux[i,2]
             replace cta_cte->HABER   with 0
             replace cta_cte->CODOP   with mae_Cred->codop
             replace cta_cte->NROCRED with mae_cred->nrocred
             replace cta_cte->CUOTA   with nPrimCuotAdeu()+I-1
             replace cta_cte->FECALT  with date()
             replace cta_cte->FECMOV  with date()
             replace cta_cte->CODINT  with 5
             replace cta_cte->RECIBO  with xLetra+AllTrim(GSUC)+'-'+AllTrim(Str(numrec))
             cta_cte->(ndbunlock())
          endif
          if !empty(round(aAux[i,1],2))
             //pago de cuota
             cta_cte->(ndbAppend())
             reg:= cta_cte->(Recno())
             replace cta_cte->USERID  with nu
             replace cta_cte->CODIGO  with mae_cred->codsolic
             replace cta_cte->DEBE    with 0
             replace cta_cte->HABER   with aAux[i,1]
             replace cta_cte->CODOP   with mae_Cred->codop
             replace cta_cte->NROCRED with mae_cred->nrocred
             replace cta_cte->CUOTA   with nPrimCuotAdeu()+I-1
             replace cta_cte->FECALT  with date()
             replace cta_cte->FECMOV  with date()
             replace cta_cte->CODINT  with 2
             replace cta_cte->RECIBO  with xLetra+AllTrim(GSUC)+'-'+AllTrim(Str(numrec))
             totalGeneral+= aAux[i,1]
             cta_cte->(ndbunlock())
          endif
          if !empty(round(aAux[i,3],2))
             //descuento de cuota
             cta_cte->(ndbAppend())
             reg:= cta_cte->(Recno())
             replace cta_cte->USERID  with nu
             replace cta_cte->CODIGO  with mae_cred->codsolic
             replace cta_cte->DEBE    with 0
             replace cta_cte->HABER   with aAux[i,3]
             replace cta_cte->CODOP   with mae_Cred->codop
             replace cta_cte->NROCRED with mae_cred->nrocred
             replace cta_cte->CUOTA   with nPrimCuotAdeu()+I-1
             replace cta_cte->FECALT  with date()
             replace cta_cte->FECMOV  with date()
             replace cta_cte->CODINT  with 4
             replace cta_cte->RECIBO  with xLetra+AllTrim(GSUC)+'-'+AllTrim(Str(numrec))
             cta_cte->(ndbunlock())
          endif
          if !en_ajc(cod,cre)
             ImputaPagos(xLetra+AllTrim(GSUC)+'-'+AllTrim(Str(numrec)),.f.,nPrimCuotAdeu()+I-1)
          EndIf
          cta_cte->(ndbunlock())
      EndFor
      if en_ajc(cod,cre)
         ImputaPagos(xLetra+AllTrim(GSUC)+'-'+AllTrim(Str(numrec)),.t.,0)
      EndIf
      cuotasAdeuCtrl:= 0
      if en_ajc(cod,cre) .and. !Empty(caj_cred->fec2) .and. empty(caj_cred->fec3)
         For I:= 1 To Mae_Cred->Cuotas
             saldcuot:= Round(SaldoCuota(I),2)
             if abs(saldCuot)>=0.01
                cuotasAdeuCtrl++
             endif
         EndFor
      else
         For I:= 1 To Mae_Cred->Cuotas
             saldcuot:= Round(SaldoCuota(I)*(1+Punitorios(I,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,round(0.09/30,10)))),2)
             if abs(saldCuot)>=0.01
                cuotasAdeuCtrl++
             endif
         EndFor
      endif
      mae_cred->(nRLock())
      Replace mae_cred->cuotAdeu  with cuotasAdeuCtrl
      if mae_oper->mutual .and. mae_cred->mutual!="N"
         Replace mae_cred->Gastos with 0
      else
         if !sMora
            Replace mae_cred->Gastos with mae_cred->Gastos-Gasto+Gastosjudi
         else
            if mae_cred->cuotAdeu==0
               Replace mae_cred->Gastos with 0
            endif
         endif
      endif
      if gastosjudi>0
         gastoscr->(ndbAppend())
         gastoscr->CODOP   := mae_cred->codop
         gastoscr->NROCRED := mae_cred->nrocred
         gastoscr->MONTO   := gastosjudi
         gastoscr->FECHA   := date()
         gastoscr->CODIGO  := 10
         gastoscr->GXIJ    := .f.
      endif
      mae_cred->(ndbunlock())
      // grabo tarjeta
      nu:= n_UserId()
      if !empty(Round(tarje+gastoTarj,2))
         cta_Tarj->(ndbAppend())
         replace cta_Tarj->USERID  with nu
         replace cta_Tarj->TITULAR with tarjetas->titular
         replace cta_Tarj->DNI     with tarjetas->titular
         replace cta_Tarj->NTARJ   with tarjetas->nTarj
         replace cta_Tarj->FECALT  with date()
         replace cta_Tarj->FECMOV  with date()
         replace cta_Tarj->CODINT  with 2
         replace cta_Tarj->DEBE    with 0
         replace cta_Tarj->HABER   with tarje
         replace cta_Tarj->NROLIQ  with xnroliq
         replace cta_Tarj->NROREC  with xLetra+AllTrim(GSUC)+"-"+AllTrim(Str(numrec))
         totalGeneral+= tarje
         cta_Tarj->(ndbunlock())
         if Round(gastoTarj,2)<>0
            cta_Tarj->(ndbAppend())
            replace cta_Tarj->USERID  with nu
            replace cta_Tarj->TITULAR with tarjetas->titular
            replace cta_Tarj->DNI     with tarjetas->titular
            replace cta_Tarj->NTARJ   with tarjetas->nTarj
            replace cta_Tarj->FECALT  with date()
            replace cta_Tarj->FECMOV  with date()
            replace cta_Tarj->CODINT  with 10
            replace cta_Tarj->DEBE    with 0
            replace cta_Tarj->HABER   with gastoTarj
            replace cta_Tarj->NROLIQ  with xnroliq
            replace cta_Tarj->NROREC  with xLetra+AllTrim(GSUC)+"-"+AllTrim(Str(numrec))
            totalGeneral+=gastoTarj
            cta_Tarj->(ndbunlock())
         endif
         if Round(descuTarj,2)<>0
            cta_Tarj->(ndbAppend())
            replace cta_Tarj->USERID  with nu
            replace cta_Tarj->TITULAR with tarjetas->titular
            replace cta_Tarj->DNI     with tarjetas->titular
            replace cta_Tarj->NTARJ   with tarjetas->nTarj
            replace cta_Tarj->FECALT  with date()
            replace cta_Tarj->FECMOV  with date()
            replace cta_Tarj->CODINT  with 12
            replace cta_Tarj->DEBE    with 0
            replace cta_Tarj->HABER   with descuTarj
            replace cta_Tarj->NROLIQ  with xnroliq
            replace cta_Tarj->NROREC  with xLetra+AllTrim(GSUC)+"-"+AllTrim(Str(numrec))
            cta_Tarj->(ndbunlock())
         endif
         // descargo la carta de tarjetas
         Liquida->(nRLock())
         Replace Liquida->CarCancel with Liquida->Cartas
         Liquida->(ndbunlock())
         // fin
         if !empty(round(xInteres-xIntCob,2))
            cta_Tarj->(ndbAppend())
            replace cta_Tarj->USERID  with nu
            replace cta_Tarj->TITULAR with tarjetas->titular
            replace cta_Tarj->DNI     with tarjetas->titular
            replace cta_Tarj->NTARJ   with tarjetas->nTarj
            replace cta_Tarj->FECALT  with date()
            replace cta_Tarj->FECMOV  with date()
            replace cta_Tarj->CODINT  with 6
            replace cta_Tarj->DEBE    with xInteres-xIntCob
            replace cta_Tarj->HABER   with 0
            replace cta_Tarj->NROLIQ  with xnroliq
            replace cta_Tarj->NROREC  with xLetra+AllTrim(GSUC)+"-"+AllTrim(Str(numrec))
            cta_Tarj->(ndbunlock())
         endif
         if (xInteres-xIntCob)<>0
            imputarj->(ndbappend())
            imputarj->titular := tarjetas->titular
            imputarj->ntarj := tarjetas->ntarj
            imputarj->codint:= 5
            imputarj->fecha:= date()
            imputarj->recibo:= xLetra+AllTrim(GSUC)+"-"+AllTrim(Str(numrec))
            imputarj->venc:= date()
            imputarj->punitorios:= (xInteres-xIntCob)
         endif
         ImputaMov(tarjetas->titular,tarjetas->ntarj,tarje+gastoTarj,xLetra+AllTrim(GSUC)+"-"+AllTrim(Str(numrec)),"",0)
      endif
      if emiteanti
         moracpag->(ndbAppend())
         replace moracpag->codop   with cod
         replace moracpag->nrocred with cre
         replace moracpag->fecPago with date()
         replace moracpag->Recibo  with xLetra+AllTrim(GSUC)+'-'+AllTrim(Str(numrec))
         replace moracpag->Monto   with abona
         replace moracpag->Descu   with 0
         replace moracpag->userid  with nu
         moracpag->(ndbunlock())
      else
         if smora
            if rtamorato[1]
               //actualizar el plan si esta en plan A y a pagado con cecor
               moracpag->(ndbAppend())
               replace moracpag->codop   with cod
               replace moracpag->nrocred with cre
               replace moracpag->fecPago with date()
               replace moracpag->Recibo  with xLetra+AllTrim(GSUC)+'-'+AllTrim(Str(numrec))
               replace moracpag->Monto   with abona+gasto
               replace moracpag->Descu   with descu-gasto
               replace moracpag->userid  with nu
               moracpag->(ndbunlock())
            endif
         endif
      endif
      rec_fac->(ndbAppend())
      replace rec_fac->titular with tarjetas->titular
      replace rec_fac->codop   with mae_cred->codop
      replace rec_fac->nrocred with mae_cred->nrocred
      replace rec_fac->factura with mae_cred->factura
      replace rec_fac->recibo  with xLetra+AllTrim(GSUC)+'-'+AllTrim(Str(numrec))
      replace rec_fac->fecha   with date()
      replace rec_fac->cecor   with aFP[1]
      replace rec_fac->cecorb  with aFP[5]
      replace rec_fac->pesos   with totalgeneral-(aFP[1]+aFP[5])
      replace rec_fac->total   with totalgeneral //abona+gasto+tarje+gastotarj
      replace rec_Fac->difmoneda  with aFP[3]
      replace rec_Fac->tipocambio with aFP[4]
      replace rec_Fac->difmonedab  with aFP[6]
      replace rec_Fac->tipocambib with aFP[7]
      replace rec_fac->benef with beneficio
      replace rec_fac->userid  with nu
      rec_Fac->(ndbunlock())
      rec_Fac->(dbcommit())
      promesas->(dbSetOrder(1))
      promesas->(dbSeek(str(mae_cred->codsolic),.f.))
      while promesas->(!Eof() .and. codigo==mae_cred->codsolic)
         if promesas->fecha <= date() .and. empty(promesas->recibo)
            promesas->(nrlock())
            promesas->recibo:= rec_fac->recibo
            promesas->fecrecibo:= date()
         endif
         promesas->(dbSkip())
      enddo
      rechono:= 0
      if phono>0
         //grabo el cobro de honorarios
         //y emito el recibo corresp.
         rechono:= ActRecurso(54)
         honocred->(ndbAppend())
         replace honocred->reciboh with rechono
         replace honocred->codop   with cod
         replace honocred->nrocred with cre
         replace honocred->fecPago with date()
         replace honocred->Recibo  with xLetra+AllTrim(GSUC)+'-'+AllTrim(Str(numrec))
         replace honocred->Monto   with phono
         replace honocred->userid  with nu
      endif
      puntosacum:= 0
      if alltrim(gsuc)<>"3" .and. date()<=FinPuntos
         //grabar puntos
         puntosacum:= SavePuntos(1,mae_cred->codsolic,totalgeneral,xLetra+AllTrim(GSUC)+'-'+AllTrim(Str(numrec)))
      endif
      //AsientoRec(rec_fac->recibo,date())
      if auditar
         auditor(n_UserID(),"CAMBIO DE BONOS: "+alltrim(str(aFP[1]+aFP[5],10,2))+" $"+alltrim(str(totalgeneral-(aFP[1]+aFP[5]),10,2)),xLetra+AllTrim(GSUC)+'-'+AllTrim(Str(numrec)),mae_cred->codop,mae_cred->nrocred,nil)
      endif
      if auddescu .and. descu<>0
         auditor(n_UserID(),"DESC.CRED. "+alltrim(str(descu,10,2)),xLetra+AllTrim(GSUC)+'-'+AllTrim(Str(numrec)),mae_cred->codop,mae_cred->nrocred,nil)
      endif
      if descutarj<>0
         auditor(n_UserID(),"DESC.TARJ. "+alltrim(str(descutarj,10,2)),xLetra+AllTrim(GSUC)+'-'+AllTrim(Str(numrec)),mae_cred->codop,mae_cred->nrocred,tarjetas->titular)
      endif
      dbCommitAll()
      End_TTS()
      if phono>0
         prnHono(rechono,phono,thono)
      endif
      if en_ajc(cod,cre)
         if ImpreJu=="S"
            PrintRecJud(xLetra+AllTrim(GSUC)+"-"+AllTrim(Str(numrec)),xMarti,rechono)
         else
            Error("Recibo",xLetra+AllTrim(GSUC)+"-"+AllTrim(Str(numrec)))
         endif
      else
         if xModo==1
            PrintRecibo("B"+AllTrim(GSUC)+"-"+AllTrim(Str(numrec)),puntosacum)
         endif
      endif
   endif
EndDo
SetColor(OldColor)
Restore Screen From Scr
Return

Procedure kesc()
keyboard chr(27)
return

Procedure prnHono(rechono,phono,thono)
local r1:= r2:= r3:= ""
GetNumLet(phono,2,75,75,75,'*',@r1,@r2,@r3,'La suma de Pesos: ')
StartPrint(pLaser,1)
For copia:= 1 to 2
   ? nExpande("Dr. Elcar Jesus Godoy")
   ? nNegrita("Abogado - MP 1-31435")
   ? nNegrita("Av Olmos 20 SubSuelo - Cba - Te: 4218991")
   ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
   if copia==1
      ? nNegrita("                                              Original")
   else
      ? nNegrita("                                                Copia")
   endif
   ?
   ? "                                             Recibo N§:",StrZero(rechono,8)
   ? "                                                 Fecha:",date()
   ?
   ? "Recibi de:",mae_cli->(cmpReturn(mae_cred->codsolic,{|| nombre+' -'+Str(codigo) },1,.f.))
   ? r1
   ? r2
   ? r3
   if thono - phono >= 0.01
      ? "que ser  aplicado al pago a cuenta en concepto de honorarios profesionales,"
      ? "por gestiones judiciales del credito n§:",alltrim(mae_cred->codop)+"/"+alltrim(str(mae_cred->nrocred))
   else
      ? "que ser  aplicado al pago total en concepto de honorarios profesionales,"
      ? "por gestiones judiciales del credito n§:",alltrim(mae_cred->codop)+"/"+alltrim(str(mae_cred->nrocred))
   endif
   ? "cuyo acreedor es FACIL S.A."
   ?
   ? "Saldo anterior de Honorarios:",Str(thono,10,2)
   ? "                        Pago:",Str(phono,10,2)
   ? "  Saldo actual de Honorarios:",Str(thono-phono,10,2)
   ?
   ?
   ?
   ? "               ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
   ? "               Por Cuenta y Orden de Dr. "+Abogado->(cmpReturn(caj_cred->abogado,{|| Nombre},1,.f.))
   ? "                                       (Sello de Caja)"
   Eject
endfor
EndPrint()
Return

Function valiAbo(abona,gasto,smora,stmora)
Local rta:= rangos(abona,-gasto,if(smora,stmora,nil))
if !rta
   if smora
      Error("El monto supera al saldo de la moratoria","ingrese clave de supervisor para continuar")
      if n_Login()
         if !Autorizado("EXTRASUP")
            Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
         else
            rta:= .t.
         endif
      endif
   endif
endif
return rta


Function vermsgcred(aMsg)
local i,j
if len(aMsg)>0
   BEEP_ERROR()
   BEEP_ERROR()
   BEEP_ERROR()
   BEEP_ERROR()
   StartPrn(.t.)
   ? rm("^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^",5,1,.t.)
   For i:= 1 to len(amsg)
      For j:= 1 to len(amsg[i])
         ? amsg[i,j]
      endfor
      ? rm("^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^",5,1,.t.)
   endfor
   EndPrn()
endif
Return

Function CtrlPuntual(abona,descu,tsaldo,beneficio)
if beneficio>0
   if abs(abona-tsaldo)<=0.01
      descu:= beneficio
      abona-=descu
   else
      beneficio:= 0
   endif
endif
return .t.


Function SalvaReg()
local areg:= "",i
For i:= 1 to 255
    IF !EMPTY(ALIAS(I))
       areg+= left(ALIAS(I)+space(10),10)+Str((I)->(INDEXORD()),2)+Str((I)->(Recno()),8)
    ENDIF
ENDFOR
Return aReg

Function RestoreReg(areg)
local i,t:= len(areg)/20,a,r,o
for i:= 1 to t
   a:= substr(areg,(i*20)-20+ 1,10)
   o:= val(substr(areg,(i*20)-20+11, 2))
   r:= val(substr(areg,(i*20)-20+13, 8))
   &(a)->(dbSetOrder(o))
   &(a)->(dbGoto(r))
endfor
return

Function verCredito(xDni,Cre,Cod)
local lcred,crta,crta1,crta2,aStr:= {},cc:= {},scr:= saveScreen()
if xDni>0
   //ver creditos
   lcred:= ""
   crta:= .f.
   crta1:= mae_Cred->(cmpReturn(xDni,,1,.f.))
   // me fijo por garante
   crta2:= mae_Cred->(cmpReturn(xDni,,2,.f.))
   if crta1 .or. crta2
      //existen credito personales
      aAdd(aStr,PadR(mae_cli->(str(codigo)+'Ä'+left(nombre,30)+' >> CREDITOS <<'),75))
      if crta1
         mae_Cred->(cmpReturn(xDni,,1,.f.))
         mae_cred->(ordSetFocus(1))
         While mae_cred->(!Eof()) .and. mae_Cred->codSolic==xDni
            if en_ajc(mae_cred->codop,mae_cred->nrocred)
               if empty(caj_cred->cancela)
                  if !caj_cred->propio$nopropio
                     aAdd(aStr,PadR("Leg.S->"+mae_cred->codop+'-'+AllTrim(str(mae_cred->nrocred))+'- Cuotas:'+Str(mae_cred->cuotadeu)+'/'+Str(mae_cred->cuotas)+' $'+Str(mae_cred->impcuota)+' Mora:'+Str(GetMora(),3)+' 1er.Venc:'+dtoc(VencimCuot(PrimCuotAdeu())),75))
                     aAdd(cc,{mae_cred->codop,mae_Cred->nrocred})
                     crta:= .t.
                  endif
               endif
            else
               if mae_cred->cuotAdeu>0
                  if !mae_cred->propio$nopropio
                     aAdd(aStr,PadR("Sol. ->"+mae_cred->codop+'-'+AllTrim(str(mae_cred->nrocred))+'- Cuotas:'+Str(mae_cred->cuotadeu)+'/'+Str(mae_cred->cuotas)+' $'+Str(mae_cred->impcuota)+' Mora:'+Str(GetMora(),3)+' 1er.Venc:'+dtoc(VencimCuot(PrimCuotAdeu())),75))
                     aAdd(cc,{mae_cred->codop,mae_Cred->nrocred})
                     crta:= .t.
                  endif
               endif
            endif
            mae_Cred->(dbSkip())
         EndDo
      endif
      if crta2
         mae_Cred->(cmpReturn(xDni,,2,.f.))
         mae_cred->(ordSetFocus(2))
         While mae_cred->(!Eof()) .and. mae_Cred->codGara==xDni
            if en_ajc(mae_cred->codop,mae_cred->nrocred)
               if empty(caj_cred->cancela)
                  if !caj_cred->propio$nopropio
                     aAdd(aStr,PadR("Leg.G->"+mae_cred->codop+'-'+AllTrim(str(mae_cred->nrocred))+'- Cuotas:'+Str(mae_cred->cuotadeu)+'/'+Str(mae_cred->cuotas)+' $'+Str(mae_cred->impcuota)+' Mora:'+Str(GetMora(),3)+' 1er.Venc:'+dtoc(VencimCuot(PrimCuotAdeu())),75))
                     aAdd(cc,{mae_cred->codop,mae_Cred->nrocred})
                     crta:= .t.
                  endif
               endif
            else
               if mae_cred->cuotAdeu>0
                  if !mae_cred->propio$nopropio
                     aAdd(aStr,PadR("Gar. ->"+mae_cred->codop+'-'+AllTrim(str(mae_cred->nrocred))+'- Cuotas:'+Str(mae_cred->cuotadeu)+'/'+Str(mae_cred->cuotas)+' $'+Str(mae_cred->impcuota)+' Mora:'+Str(GetMora(),3)+' 1er.Venc:'+dtoc(VencimCuot(PrimCuotAdeu())),75))
                     aAdd(cc,{mae_cred->codop,mae_Cred->nrocred})
                     crta:= .t.
                  endif
               endif
            endif
            mae_Cred->(dbSkip())
         EndDo
      endif
      if crta
         nRecu(  5,2,min(6+len(aStr),maxrow()-1),3+Len(aStr[1]),aStr)
         Say("CREDITOS .....",5,7)
         if len(aStr)>2
            op:= aChoice(6,3,min(5+len(aStr),maxrow()-2),2+Len(aStr[1]),aStr,,,2)
         else
            op:= 2
         endif
         if op>1
            Cod:= cc[op-1,1]
            Cre:= cc[op-1,2]
         endif
      else
         if tarjetas->(cmpreturn(xdni,,1,.f.))
            Error("Cliente con tarjeta","Ver Tarjetas (F9)")
         else
            Error("Verificar cliente con F2")
         endif
      endif
   else
      if tarjetas->(cmpreturn(xdni,,1,.f.))
         Error("Cliente con tarjeta","Ver Tarjetas (F9)")
      else
         Error("Verificar cliente con F2")
      endif
   endif
endif
restore Screen From Scr
Return

Function FormaPago(abona,gasto,tarje,gastotarj,mora,codop,abog,smora,descuc,descut,legales,infmorato,xcodint)
Local aRta:= {},scr:= saveScreen(),redondea:= .t.,porccred:= 0
bmontobono:= cmontobono:= 0
btipocambio:= ctipocambio:= 0
if xcodint==nil
   xcodint:= 1
endif
descuc:= 0
descut:= 0
if infmorato==nil
   infmorato:= {.f.,.f.}
endif
if !infmorato[1] .and. !infmorato[2]
   //no esta en moratoria
   if smora==nil
      smora:= .f.
   endif

   ifnil(@legales,.t.)

   if empty(codop)
      ctipocambio:= param->cambiotarj
      btipocambio:= param->cambiotarb
   else
      mae_oper->(cmpreturn(codop,,1,.f.))
      ctipocambio:= mae_oper->cambiocec
      btipocambio:= mae_oper->cambioceb
   endif
   if ctipocambio==0
      ctipocambio:= 1
   endif
   if btipocambio==0
      btipocambio:= 1
   endif
   ccambio:= 0
   bcambio:= 0
   redondea := .t.
   if mae_oper->mutual .and. mae_cred->mutual!="N"
      redondea:=.f.
   endif

   montoBruto:= (abona+gasto+tarje+gastoTarj)-(descuc+descut)
   montoEfect:= montoBruto
   montoBono:= 0
   montoaux:= 0

   if mae_oper->mutual .and. mae_cred->mutual!="N"
      montoBono:= montoEfect
      montoEfect:= 0
   endif
   if abog<>nil
      if !Str(abog,2)$"^ 0^ 4^ 5^"
         ctipocambio:=1
         btipocambio:=1
      endif
   endif

   cmontobono:= 0 //montobono
   bmontobono:= 0
   sok:= "S"
   auditar:= .f.
   ValidaBonos(@cmontobono,@montoEfect,ctipocambio,@ccambio,redondea,montoBruto)
   ValidaBonos(@bmontobono,@montoEfect,btipocambio,@bcambio,redondea,montoBruto-(cmontobono-ccambio))
   sok:= 'S'
   aRta:= {cmontoBono,montoEfect,ccambio,ctipocambio,bmontobono,bcambio,btipocambio}
   //endif
else
   //la parte de moratoria hay que verificar
    mae_oper->(cmpreturn(codop,,1,.f.))
   if xcodint==1
      do case
      case infmorato[7]=="A"
         redondea:= .t.
         montoEfect:= (abona+gasto+tarje+gastoTarj)-(descuc+descut)
         montoBono:= 0
         montoaux:= 0
         maxbono:= 0
         if mae_oper->moneda==3
            maxBono:= montoEfect
            maxbono-= round(if(redondea,maxBono%5,0),2)
         endif
      case infmorato[7]$"BC"
         redondea:= .t.
         montoEfect:= (abona+gasto+tarje+gastoTarj)-(descuc+descut)
         montoBono:= 0
         montoaux:= 0
         maxBono:= montoEfect
         maxbono-= round(if(redondea,maxBono%5,0),2)
      endcase
   else
      do case
      case infmorato[8]=="A"
         redondea:= .t.
         montoEfect:= (abona+gasto+tarje+gastoTarj)-(descuc+descut)
         montoBono:= 0
         montoaux:= 0
         maxbono:= 0
         if mae_oper->moneda==3
            maxBono:= montoEfect
            maxbono-= round(if(redondea,maxBono%5,0),2)
         endif
      case infmorato[8]$"BC"
         redondea:= .t.
         montoEfect:= (abona+gasto+tarje+gastoTarj)-(descuc+descut)
         montoBono:= 0
         montoaux:= 0
         maxBono:= montoEfect
         maxbono-= round(if(redondea,maxBono%5,0),2)
      endcase
   endif
   auditar:= .f.
   montobono:= 0
   montoEfect:= ((abona+gasto+tarje+gastoTarj)-(descuc+descut))-montoBono
   aRta:= {montoBono,montoEfect,0,1,0,0,1}
endif
restore Screen From Scr
Return aRta

Function ValidaBonos(montobono,montoEfect,tipocambio,cambio,redondea,montoBruto)
local rta:= .t.
//montoBono-=if(redondea,montoBono%5,0)
cambio:= round(montobono-(montobono*tipocambio),2)
montoEfect:= round(montoBruto-(montoBono-cambio),2)
rta := montobono>=0
if cambio>0
   //Error("Diferencia por tipo de cambio",Str(cambio,10,2))
endif
Return rta

Function cambiobono(maxbono,tope)
local okb:= setKey(K_ALT_B)
if !n_Login()
   setKey(K_ALT_B,okb)
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   setKey(K_ALT_B,okb)
   Return
endif
auditar:= .t.
maxbono:= tope
setKey(K_ALT_B,okb)
Return

Function PrintRecMut()
if !n_Login()
   Return
endif
if !Autorizado("SUPER")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
if Confirm("Confirma recibo de mutuales?",{"Si","No"})==1
   impupago->(dbSetOrder(2))
   if impupago->(dbSeek(Dtos(Date())+'M'+GetEnv("SUC")+'-0',.f.))
      numrec:= ActRecurso(if(val(GetEnv("SUC"))==1,6,8)) // tomo numerador de recibos 6-SUC1  8-SUC2
      //cambiar
      impupago->(dbSetOrder(2))
      while impupago->(dbSeek(Dtos(Date())+'M'+GetEnv("SUC")+'-0',.f.))
         impupago->(nrLock())
         replace impupago->recibo with 'B'+GetEnv("SUC")+'-'+AllTrim(Str(numrec,10))
         impupago->(ndbunlock())
         impupago->(dbCommit())
      endDo
      impupago->(dbSetOrder(1))
      cta_Cte->(dbSetOrder(3))
      while cta_Cte->(dbSeek('M'+GetEnv("SUC")+'-0',.f.))
         cta_Cte->(nrLock())
         replace cta_Cte->recibo with 'B'+GetEnv("SUC")+'-'+AllTrim(Str(numrec,10))
         cta_Cte->(ndbunlock())
         cta_Cte->(dbCommit())
      endDo
      cta_Cte->(dbSetOrder(1))
      rec_fac->(dbSetOrder(1))
      while rec_fac->(dbSeek(Dtos(Date())+'M'+GetEnv("SUC")+'-0',.f.))
         rec_fac->(nrLock())
         replace rec_fac->recibo with 'B'+GetEnv("SUC")+'-'+AllTrim(Str(numrec,10))
         rec_fac->(ndbunlock())
         rec_fac->(dbCommit())
      endDo
      rec_fac->(dbSetOrder(1))
      promesas->(dbSetOrder(2))
      while promesas->(dbSeek(Dtos(Date())+'M'+GetEnv("SUC")+'-0',.f.))
         promesas->(nrLock())
         replace promesas->recibo with 'B'+GetEnv("SUC")+'-'+AllTrim(Str(numrec,10))
         promesas->(ndbunlock())
         promesas->(dbCommit())
      endDo
      promesas->(dbSetOrder(1))
      PrintMRecibo("B"+AllTrim(GetEnv("SUC"))+"-"+AllTrim(Str(numrec)))
   else
      impupago->(dbSetOrder(1))
      error("no hay nada para imprimir")
   endif
Endif
Return

Function NroRecibo(xabo)
Return Int(Val('9999999'+AllTrim(Str(xAbo,3))))


Function JPunitorios(t,xPagos,xGastos,xDeudaIni)
local rta:= 0,xCuotas:= 0,xSaldo:= 0,xCuotaImp:= 0
cta_cte->(dbSetOrder(1))
cta_Cte->(dbSeek(mae_cred->(codop+str(nroCred)),.f.))
while cta_cte->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)) .and. fecAlt<caj_cred->fec2)
   if cta_Cte->Cuota>xCuotas
      xCuotas:= cta_Cte->Cuota
   endif
   cta_cte->(dbSkip())
enddo
xPagos:= 0
xGastos:= 0
while cta_cte->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)))
   if cta_cte->codint==2
      xPagos+= cta_cte->(haber-debe)
   endif
   if cta_cte->codint==5
      xGastos+= cta_cte->(debe-haber)
   endif
   cta_cte->(dbSkip())
enddo
if xCuotas>0
   xSaldo:= mae_Cred->ImpCuota
   cta_Cte->(dbSeek(mae_cred->(codop+str(nroCred))+Str(xCuotas,2),.f.))
   while cta_cte->(!Eof() .and. codop+str(nrocred)==mae_cred->(codop+str(nroCred)) .and. fecAlt<caj_cred->fec2)
      xSaldo+= cta_cte->(Debe-Haber)
      cta_cte->(dbSkip())
   enddo
   if Round(xSaldo,2)<=0
      xCuotas++
   endif
   xCuotaImp:= mae_Cred->Cuotas-xCuotas+1
else
   xCuotaImp:= mae_Cred->Cuotas
   xCuotas:= 1
endif
if xCuotaImp<=0
   xDeudaIni:= 0
   Rta:= 0
else
   xMeses:= LMesesPunit(VencimCuot(xCuotas))
   rta:= (mae_Cred->ImpCuota*xCuotaImp)*t*xMeses
   xDeudaIni:= mae_Cred->ImpCuota*xCuotaImp
endif
Return rta

Function PrintRecibo(num_rec,pa)
local aDatos:= {},x,dpagosTarj:= 0,pagosTarj:= 0,rr,sc
local dDni:= 0,xcred:= 0,xcod:= '   ',fecRec:= ctod('')
local r1:= r2:= r3:= '',xTarj:= '',tAbona,gastosTarj:= 0,xmoneda:= 'Pesos '
local d1:= d2:= d3:= ''
local xp:= .f.
local xd:= .f.
if cta_cte->(cmpReturn(Num_Rec,,3,.f.))
   // recibo de credito
   fecRec:= cta_cte->FecMov
   dDni:= cta_Cte->codigo
   xcred:= cta_cte->nrocred
   xcod:= cta_cte->codop
   xMoneda:= mae_oper->(cmpReturn(xcod,{|| if(moneda!=2,'Pesos ','Dolares ')},1,.f.))
   if !mae_cred->(cmpReturn(xCod+Str(xCred,10),,3,.f.))
      error("Error en indices (mae_cred)")
      Return nil
   endif
   cta_cte->(ordSetFocus(3))
   While cta_cte->(!Eof() .and. AllTrim(Recibo)==AllTrim(Num_Rec))
      x:= aScan(aDatos,{|x| x[1]==cta_cte->cuota})
      if x==0
         aAdd(aDatos,Array(9))
         rr:= cta_cte->(recno())
         sc:= Round(SaldoCuota(cta_cte->cuota,fecrec,Num_Rec),2)
         cta_cte->(ordSetFocus(3))
         cta_Cte->(dbGoto(rr))
         x:= len(aDatos)
         aDatos[x,1]:=cta_cte->cuota
         aDatos[x,2]:=VencimCuot(cta_cte->cuota) //vencimiento de cuota
         aDatos[x,3]:=mae_cred->impcuota //Importe de cuota
         aDatos[x,4]:=0 //Punitorios
         aDatos[x,5]:=0 //gastos
         aDatos[x,6]:=0 //Descuento
         aDatos[x,7]:=sc //Saldo
         aDatos[x,8]:=0 //Abonado
         aDatos[x,9]:=sc //Saldo Cuota
      endif
      do case
      case cta_cte->codint==2
         aDatos[x,8]+= cta_cte->Haber  //Pagos
         aDatos[x,7]+= cta_cte->Haber  //resto del saldo de cuota
      EndCase
      cta_cte->(dbSkip())
   EndDo
   cta_cte->(ordSetFocus(1))
   impuPago->(ordSetFocus(2))
   ImpuPago->(cmpReturn(DtoS(Date())+AllTrim(Num_Rec),,2,.f.))
   While ImpuPago->(!Eof() .and. AllTrim(Recibo)==AllTrim(Num_Rec).and. Fecha==Date())
      x:= aScan(aDatos,{|x| x[1]==ImpuPago->cuota})
      aDatos[x,4]+= ImpuPago->Punitorios  //Punitorios
      aDatos[x,6]+= ImpuPago->Descuentos  //Descuentos
      aDatos[x,5]+= ImpuPago->GastosRec   //Gastos
      ImpuPago->(dbSkip())
   EndDo
   impuPago->(ordSetFocus(1))
   For x:= 9 to len(aDatos)
      aDatos[8,1]:= aDatos[x,1]
      aDatos[8,3]+= aDatos[x,3]
      aDatos[8,4]+= aDatos[x,4]
      aDatos[8,5]+= aDatos[x,5]
      aDatos[8,6]+= aDatos[x,6]
      aDatos[8,7]+= aDatos[x,7]
      aDatos[8,8]+= aDatos[x,8]
      aDatos[8,9]+= aDatos[x,9]

      aDatos[x,1]:=0
      aDatos[x,2]:=ctod('')
      aDatos[x,3]:=0
      aDatos[x,4]:=0
      aDatos[x,5]:=0
      aDatos[x,6]:=0
      aDatos[x,7]:=0
      aDatos[x,8]:=0
      aDatos[x,9]:=0
   EndFor
EndIf

if cta_tarj->(cmpReturn(Num_Rec,,3,.f.))
   dDni:= cta_tarj->titular
   fecRec:= cta_tarj->FecMov
   xTarj:= cta_tarj->ntarj
   //recibo de tarjetas
   cta_tarj->(ordSetFocus(3))
   dpagosTarj:= 0
   pagosTarj:= 0
   descuTarj:= 0
   While cta_tarj->(!Eof() .and. AllTrim(NroRec)==AllTrim(Num_Rec))
      do case
      case cta_tarj->codint==2
         if cta_Tarj->moneda=="D"
            dpagosTarj+= cta_tarj->haber
         else
            pagosTarj+= cta_tarj->haber
         endif
      case cta_tarj->codint==10
         if cta_Tarj->moneda=="D"
            dpagosTarj+= cta_tarj->haber
         else
            pagosTarj+= cta_tarj->haber
         endif
         gastosTarj+= cta_tarj->haber
      case cta_tarj->codint==12
         descuTarj+= cta_tarj->haber
      endcase
      cta_tarj->(dbSkip())
   EndDo
   cta_tarj->(ordSetFocus(1))
endif

if dDni==0
   Error("Error en numero de documento","o recibo no existe!","verifique")
   Return
endif

// calculo el total abonado
tAbona:= 0
For x:= 1 to len(aDatos)
   tAbona+= aDatos[x,8]
EndFor
tAbona+= PagosTarj+dPagosTarj
tAbona:= Round(tAbona,2)

if val(subStr(num_rec,2,at('-',num_rec)-2))==1
   xrec:= getRecurso(6)
else
   xrec:= getRecurso(8)
endif

//GetNumLet(tabona,2,65,72,72,'*',@r1,@r2,@r3,xMoneda)

if xmoneda=='Pesos '
   xP:= tabona-dPagosTarj <> 0
   xD:= dPagosTarj <> 0
   GetNumLet(tabona-dPagosTarj,2,65,72,72,'*',@r1,@r2,@r3,'Pesos ')
   GetNumLet(dPagosTarj,2,65,72,72,'*',@d1,@d2,@d3,'Dolares ')
else
   xP:= PagosTarj <> 0
   xD:= tabona-PagosTarj <> 0
   GetNumLet(PagosTarj,2,65,72,72,'*',@r1,@r2,@r3,'Pesos ')
   GetNumLet(tabona-PagosTarj,2,65,72,72,'*',@d1,@d2,@d3,'Dolares ')
endif

if val(getenv("SUC"))==1
   //PrnSemaforo("RECB1","ROJO")
   StartPrint(pRecibos,0)
else
   //PrnSemaforo("RECB2","ROJO")
   StartPrint(pRecibos,0)
endif
SetPageLength(51)
copi:= 1
For III:= 1 to copi
   ?
   ? Space(50),fecRec,'N§:'+num_rec
   ?
   ?
   ?
   ? Space(12),mae_cli->(cmpReturn(dDni,{|| nombre+' -'+Str(codigo) },1,.f.))
   do case
   case xP .and. xD
      ? Space(9),r1
      ? "     mas",d1
   case xP
      ? Space(9),r1
      ? Space(2),r2
   case xD
      ? Space(9),d1
      ? Space(2),d2
   endcase
   if !Empty(pagosTarj) .or. !Empty(dpagosTarj)
      ? Space(30),xtarj
   else
      ?
   EndIf
   if !Empty(aDatos)
      ? Space(21),AllTrim(xCod)+'-'+AllTrim(Str(xCred))
   else
      ?
   endif
   ?
   ?
   ?
   For x:= 1 to min(len(aDatos),8)
      if Round(aDatos[x,9],2)<=0
         ? Space(3),Str(aDatos[x,1],2),' ',;
           aDatos[x,2],;
           Str(aDatos[x,3], 8,2),;
           Str(aDatos[x,4], 6,2),;
           Str(aDatos[x,5], 6,2),;
           Str(aDatos[x,6], 6,2),;
           Str(aDatos[x,7], 8,2),;
           Str(aDatos[x,8], 7,2),;
           Str(aDatos[x,9],10,2)
      else
         ? Space(3),Str(aDatos[x,1],2),' ',;
           aDatos[x,2],;
           "A CUENTA",;
           Str(aDatos[x,4], 6,2),;
           Str(aDatos[x,5], 6,2),;
           Str(aDatos[x,6], 6,2),;
           Str(aDatos[x,7], 8,2),;
           Str(aDatos[x,8], 7,2),;
           Str(aDatos[x,9],10,2)
      endif
      ?
   EndFor
   For x:= x to 8 // salto hasta el final de las cuotas
      ?
      ?
   EndFor
   ?
   if !Empty(pagosTarj) .or. !Empty(dpagosTarj)
      if !Empty(dpagosTarj)
         ? Space(61),"USD",Str(dpagosTarj,10,2)
      else
         ?
      endif
      ? Space(65),Str(pagosTarj-gastosTarj,10,2)
      ? Space(65),Str(gastosTarj,10,2)
      ? Space(65),Str(descuTarj,10,2)
      ? Space(65),Str(dpagosTarj+pagosTarj,10,2)
   else
      ?
      ?
      ?
      ?
      ?
   EndIf
   ?
   bcecor:= 0
   bdifcambio:= 0
   xdifcambio:= 0
   benpun:=0
   xcecor:= GetCecor(num_rec,fecrec,@xdifcambio,@bdifcambio,@bcecor,@benpun)
   if round(xdifcambio+bdifcambio,2)<>0
      ? Space(5),"Dif. por Cotizaci¢n: "
      if round(xdifcambio,2)<>0
         ?? "(Serie C "+AllTrim(Str(xdifcambio,10,2))+") "
      endif
      if round(bdifcambio,2)<>0
         ?? "(Serie B "+AllTrim(Str(bdifcambio,10,2))+") "
      endif
   else
      ?
   endif
   ?? Space(66-pcol())
   ?? Str(tAbona+xDifCambio+bDifCambio,10,2)
   if round(xdifcambio+bdifcambio,2)<>0
      ? Space(5),"Cotizaci¢n Cecor: "
      if round(xdifcambio,2)<>0
         ?? "(Serie C "+AllTrim(Str((xcecor - xDifCambio) / xcecor,10,4))+") "
      endif
      if round(bdifcambio,2)<>0
         ?? "(Serie B "+AllTrim(Str((bcecor - bDifCambio) / bcecor,10,4))+") "
      endif
   else
      ?
   endif
   if mae_cred->PROPIO=='S' .and. !Empty(aDatos)
      setComp(.t.)
      ? '    EL IMPORTE PAGADO EN ESTE RECIBO, CORRESPONDE AL CREDITO DE REFE-'
      ? '    RENCIA, QUE FUERA CEDIDO A FAVOR DE FACIL S.A. POR FAMA S.R.L.'
      setComp(.f.)
   else
      ?
      ?
   endif
   if pa<>nil .and. pa<>0
      ? "      PUNTAJE ACUMULADO: "+Str(pa,10,2)
   else
      ? "                                   "
   endif
   if Round(tAbona+(xDifCambio+bDifCambio)-(xCecor+bCecor),2)<0
      ?? Space(24),"VTO  ",Str(tAbona+(xDifCambio+bDifCambio)-(xCecor+bCecor),10,2)
   else
      ?? Space(24),"     ",Str(tAbona+(xDifCambio+bDifCambio)-(xCecor+bCecor),10,2)
   endif
   if benpun<>0
      ? "              Devoluci¢n por BENEFICIO PUNTUALIDAD  $",Str(benpun,10,2)
   endif
   Eject
endFor
EndPrint()
if val(getenv("SUC"))==1
   //PrnSemaforo("RECB1","VERDE")
Else
   //PrnSemaforo("RECB2","VERDE")
endif
Return nil

Function GetCecor(nr,fr,dc,bdc,bce,benpun)
local rta:= 0
benpun:= 0
bdc:= 0
bce:= 0
dc:= 0
rec_Fac->(dbSeek(dtos(fr)+nr))
While rec_fac->(!Eof() .and. fecha==fr .and. alltrim(recibo)==alltrim(nr))
   bce+= rec_fac->cecorb
   rta+= rec_fac->cecor
   dc+= rec_fac->difmoneda
   bdc+= rec_fac->difmonedab
   benpun+= rec_fac->benef
   rec_fac->(dbSkip())
EndDo
Return rta

***********************************
Function PrintMRecibo(num_rec)
local x,rr,sc
local xcred:= 0,xcod:= '   ',fecRec:= ctod('')
local r1:= r2:= r3:= '',tAbona:= 0,xmoneda:= 'Pesos ',tDescu:= 0
local xCredMin:= 0,xvtocta
if cta_cte->(cmpReturn(Num_Rec,,3,.f.))
   // recibo de credito
   xCredMin:= 0
   tAbona:= 0
   tDescu:= 0
   fecRec:= cta_cte->FecMov
   xcred:= cta_cte->nrocred
   xcod:= cta_cte->codop
   xMoneda:= mae_oper->(cmpReturn(xcod,{|| if(moneda!=2,'Pesos ','Dolares ')},1,.f.))
   if !mae_cred->(cmpReturn(xCod+Str(xCred,10),,3,.f.))
      error("Error en indices (mae_cred)")
      Return nil
   endif
   xvtocta:=VencimCuot(cta_cte->cuota) //vencimiento de cuota
   aCrediCob:= {}
   cta_cte->(ordSetFocus(3))
   While cta_cte->(!Eof() .and. AllTrim(Recibo)==AllTrim(Num_Rec))
      xCred:= cta_Cte->nrocred
      aposi:= aScan(aCrediCob,xCred)
      if aposi==0
         aAdd(aCrediCob,xCred)
      endif
      do case
      case cta_cte->codint==2
         tAbona+= cta_cte->haber
      EndCase
      cta_cte->(dbSkip())
   EndDo
   cta_cte->(ordSetFocus(1))
   impuPago->(ordSetFocus(2))
   ImpuPago->(cmpReturn(DtoS(Date())+AllTrim(Num_Rec),,2,.f.))
   While ImpuPago->(!Eof() .and. AllTrim(Recibo)==AllTrim(Num_Rec).and. Fecha==Date())
      tDescu+= ImpuPago->Descuentos  //Descuentos
      ImpuPago->(dbSkip())
   EndDo
   impuPago->(ordSetFocus(1))
Else
   Return
EndIf

aCrediCob:= aSort(aCrediCob,{|x,y| x>y})

strcredi1:= ""
strcredi2:= ""
xcredMin:= aCrediCob[1]
for aposi:= 2 to len(aCredicob)
   if aCrediCob[aposi-1]!=aCrediCob[aposi]-1
      if len(strcredi1)<50
         strcredi1+= "("+AllTrim(Str(xCredMin))+'/'+AllTrim(Str(aCrediCob[aposi-1]))+") "
      else
         strcredi2+= "("+AllTrim(Str(xCredMin))+'/'+AllTrim(Str(aCrediCob[aposi-1]))+") "
      endif
      xcredmin:= aCrediCob[aposi]
   endif
endFor
if len(strcredi1)<50
   strcredi1+= "("+AllTrim(Str(xCredMin))+'/'+AllTrim(Str(aCrediCob[len(aCrediCob)]))+") "
else
   strcredi2+= "("+AllTrim(Str(xCredMin))+'/'+AllTrim(Str(aCrediCob[aposi-1]))+") "
endif

tAbona:= Round(tAbona,2)

GetNumLet(tabona,2,65,72,72,'*',@r1,@r2,@r3,xMoneda)

if val(getenv("SUC"))==1
   //Captura("RECB1","2")
   //StartPrint("LPT2",0)
   StartPrint(pRecibos,0)
else
   //Captura("RECB2","2")
   //StartPrint("LPT2",0) //CAMBIADO POR LPT1
   StartPrint(pRecibos,0)
endif
SetPageLength(51)
copi:= 1
/*
do case
case left(num_rec,2)=="B1"
   if val(substr(num_rec,4))>=14751
      copi:= 1
   endif
case left(num_rec,2)=="B2"
   if val(substr(num_rec,4))>=13001
      copi:= 1
   endif
endcase
*/
For III:= 1 to copi
   ?
   ? Space(50),fecRec,'N§:'+num_rec
   ?
   ?
   ?
   ? Space(12),mae_oper->descrip
   ? Space(9),r1
   ? Space(2),r2
   ?
   ? Space(21),AllTrim(xCod)+'-'+PadR(strCredi1,max(50,len(strCredi1)),"*")
   ? Space(21),Space(len(AllTrim(xCod))+1)+PadR(strCredi2,max(50,len(strCredi2)),"*")
   ? Space(21),"     SEGUN DETALLE ADJUNTO"
   ?
   ? Space(3),'  ',' ',;
     xVtoCta,;
     Str(tAbona-tDescu,8,2),;
     Space(6),;
     Space(6),;
     Str(tDescu,6,2),;
     Space(8),;
     Str(tAbona,7,2),;
     Str(0,10,2)
   ?
   For x:= 2 to 8 // salto hasta el final de las cuotas
      ?
      ?
   EndFor
   ?
   ?
   ?
   ?
   ?
   ?
   ?
   bcecor:= 0
   bdifcambio:= 0
   xdifcambio:= 0
   xcecor:= GetCecor(num_rec,fecrec,@xdifcambio,@bdifcambio,@bcecor)
   if round(xdifcambio+bdifcambio,2)<>0
      ? Space(5),"Dif. por Cotizaci¢n: "
      if round(xdifcambio,2)<>0
         ?? "(Serie C "+AllTrim(Str(xdifcambio,10,2))+") "
      endif
      if round(bdifcambio,2)<>0
         ?? "(Serie B "+AllTrim(Str(bdifcambio,10,2))+") "
      endif
   else
      ?
   endif
   ?? Space(66-pcol())
   ?? Str(tAbona+xDifCambio+bDifCambio,10,2)
   if round(xdifcambio+bdifcambio,2)<>0
      ? Space(5),"Cotizaci¢n Cecor: "
      if round(xdifcambio,2)<>0
         ?? "(Serie C "+AllTrim(Str((xcecor - xDifCambio) / xcecor,10,4))+") "
      endif
      if round(bdifcambio,2)<>0
         ?? "(Serie B "+AllTrim(Str((bcecor - bDifCambio) / bcecor,10,4))+") "
      endif
   else
      ?
   endif
   /*
   ? Space(55),"CECOR (C)",Str(xCecor,10,2)
   ? Space(55),"CECOR (B)",Str(bCecor,10,2)
   */
   ?
   ?
   if Round(tAbona+(xDifCambio+bDifCambio)-(xCecor+bCecor),2)<0
      ? Space(59),"VTO $",Str(tAbona+(xDifCambio+bDifCambio)-(xCecor+bCecor),10,2)
   else
      ? Space(59),"    $",Str(tAbona+(xDifCambio+bDifCambio)-(xCecor+bCecor),10,2)
   endif
   Eject
endFor
EndPrint()
//EndCap("2")
Return nil

Function ImpAbog()
   local xAbo:= 0,scr:= saveScreen()
   if !n_Login()
      Return
   endif
   if !Autorizado("SUPER")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
   nRecu(5,5,10,70,"REIMPRIMIR RECIBO DE ABOGADOS")
   @ 8,6 Say "Abogado:" color ngetcolor(6) Get xAbo  Picture "999" Valid AyuAbogado(@xAbo)
   Read
   if lastkey()!=27
      numrec:= actRecurso(34)
      //cambiar
      impupago->(dbSetOrder(2))
      while impupago->(dbSeek(Dtos(Date())+'B3-'+AllTrim(Str(nroRecibo(xabo),10)),.f.))
         impupago->(nrLock())
         replace impupago->recibo with 'B3-'+AllTrim(Str(numrec,10))
         impupago->(ndbunlock())
         impupago->(dbCommit())
      endDo
      impupago->(dbSetOrder(1))
      cta_Cte->(dbSetOrder(3))
      while cta_Cte->(dbSeek('B3-'+AllTrim(Str(nroRecibo(xabo),10)),.f.))
         cta_Cte->(nrLock())
         replace cta_Cte->recibo with 'B3-'+AllTrim(Str(numrec,10))
         cta_Cte->(ndbunlock())
         cta_Cte->(dbCommit())
      endDo
      cta_Cte->(dbSetOrder(1))
      morapag->(dbSetOrder(3))
      while morapag->(dbSeek(Dtos(Date())+'B3-'+AllTrim(Str(nroRecibo(xabo),10)),.f.))
         morapag->(nrLock())
         replace morapag->recibo with 'B3-'+AllTrim(Str(numrec,10))
         morapag->(ndbunlock())
         morapag->(dbCommit())
      endDo
      morapag->(dbSetOrder(1))
      moracpag->(dbSetOrder(3))
      while moracpag->(dbSeek(Dtos(Date())+'B3-'+AllTrim(Str(nroRecibo(xabo),10)),.f.))
         moracpag->(nrLock())
         replace moracpag->recibo with 'B3-'+AllTrim(Str(numrec,10))
         moracpag->(ndbunlock())
         moracpag->(dbCommit())
      endDo
      moracpag->(dbSetOrder(1))
      rec_fac->(dbSetOrder(1))
      while rec_fac->(dbSeek(Dtos(Date())+'B3-'+AllTrim(Str(nroRecibo(xabo),10)),.f.))
         rec_fac->(nrLock())
         replace rec_fac->recibo with 'B3-'+AllTrim(Str(numrec,10))
         rec_fac->(ndbunlock())
         rec_fac->(dbCommit())
      endDo
      rec_fac->(dbSetOrder(1))
      promesas->(dbSetOrder(2))
      while promesas->(dbSeek(Dtos(Date())+'B3-'+AllTrim(Str(nroRecibo(xabo),10)),.f.))
         promesas->(nrLock())
         replace promesas->recibo with 'B3-'+AllTrim(Str(numrec,10))
         promesas->(ndbunlock())
         promesas->(dbCommit())
      endDo
      promesas->(dbSetOrder(1))

      PrintRecJud("B3-"+AllTrim(Str(numrec)))

   endif


   Restore Screen From Scr

   Return


********************************************************************

Function PrintRecJud(num_rec,xMarti,rechono)
local x,rr,sc,aDatos:= {},xAbo:= 0,aDatos2:= {}
local dDni:= 0,xcred:= 0,xcod:= '   ',fecRec:= ctod(''),tPunit:= tGastos:= tDescu:= tInteres:= 0
local r1:= r2:= r3:= '',xTarj:= '',tAbona:= 0,gastosTarj:= 0,xmoneda:= 'Pesos '
ifNil(@xMarti,"N")
ifNil(@rechono,0)
if ImpuPago->(cmpReturn(DtoS(Date())+AllTrim(Num_Rec),,2,.f.))
   // recibo de credito
   fecRec:= Date()
   ImpuPago->(dbSetOrder(2))
   While ImpuPago->(!Eof() .and. Fecha==Date() .and. AllTrim(Recibo)==AllTrim(num_Rec))
      ImpuPago->(aAdd(aDatos,{CodOp,NroCred,Capital,Interes,Punitorios,GastosRec,Descuentos}))
      pos:= len(aDatos)
      CAJ_Cred->(cmpReturn(aDatos[pos,1]+STR(aDatos[pos,2],10),,1,.f.))
      mae_cred->(cmpReturn(impupago->(codop+str(nrocred)),,3,.f.))
      aFec:= {Caj_Cred->Fecha,Caj_Cred->Fec1,Caj_Cred->Fec2,Caj_Cred->Fec3,Caj_Cred->Fec4,Caj_Cred->Cancela}
      aFec:= aSort(aFec)
      xFec:= ctod('')
      For ii:= 1 to len(aFec)
         xFec:= aFec[ii]
         if !empty(aFec[ii])
            exit
         endif
      endFor
      tAbona+=   ImpuPago->(Capital+Interes+Punitorios+GastosRec-Descuentos)
      tPunit+=   ImpuPago->Punitorios
      tGastos+=  ImpuPago->GastosRec
      tDescu+=   ImpuPago->Descuentos
      // falta ver si no entro en libro iva normal
      if fstDay(VencimCuot(ImpuPago->Cuota))+13 > xFec
         tInteres+= ImpuPago->Interes
      endif
      ImpuPago->(dbSkip())
   EndDo
   ImpuPago->(dbSetOrder(1))
   aDatos:= aSort(aDatos,,,{|x,y| x[1]+str(x[2],10) < y[1]+str(y[2],10)})
   aDatos2:= {}
   For I:= 1 To Len(aDatos)
      pos:= aScan(aDatos2,{|x| x[1]+str(x[2],10) == aDatos[i,1]+Str(aDatos[i,2],10)})
      if pos==0
         aAdd(aDatos2,{aDatos[i,1],aDatos[i,2],aDatos[i,3],aDatos[i,4],aDatos[i,5],aDatos[i,6],aDatos[i,7]})
      else
         aDatos2[Pos,3]+= aDatos[i,3]
         aDatos2[Pos,4]+= aDatos[i,4]
         aDatos2[Pos,5]+= aDatos[i,5]
         aDatos2[Pos,6]+= aDatos[i,6]
         aDatos2[Pos,7]+= aDatos[i,7]
      endif
   EndFor
   CAJ_Cred->(cmpReturn(aDatos2[1,1]+STR(aDatos2[1,2],10),,1,.f.))

   xmorator:= (morapag->(cmpreturn(dtos(fecRec)+num_rec,,3,.f.)) .or. ;
              moracpag->(cmpreturn(dtos(fecRec)+num_rec,,3,.f.)) .or. ;
              moratpag->(cmpreturn(dtos(fecRec)+num_rec,,3,.f.)));
              .and. str(Caj_Cred->Abogado,1)$"045"

   if Caj_cred->Abogado>0 .and. Caj_Cred->Abogado!=4
      //recibo de varios creditos
      //abogado validar contra el primer credito
      xAbo:= Caj_Cred->Abogado
   else
      Mae_Cred->(cmpReturn(aDatos2[1,1]+STR(aDatos2[1,2],10),,3,.f.))
      dDni:= Mae_Cred->CodSolic
      if !xmorator
         xMoneda:= mae_oper->(cmpReturn(aDatos2[1,1],{|| if(moneda!=2,'Pesos ','Dolares ')},1,.f.))
      endif
   endif

   GetNumLet(tabona,2,65,72,72,'*',@r1,@r2,@r3,xMoneda)


   //Captura("RECLEG","2")
   //StartPrint("LPT2",0)
   StartPrint(pRecLeg,0)
   SetPageLength(51)
   ?
   ?
   ? Space(50),fecRec,'N§:'+num_rec
   ?
   ?
   ?
   ?
   if xAbo==0
      ? Space(12),mae_cli->(cmpReturn(dDni,{|| nombre+' -'+Str(codigo) },1,.f.))
   else
      ? Space(12),abogado->(cmpReturn(xAbo,{|| Str(codigo)+' - '+nombre },1,.f.))
   endif
   if xmorator
      ?? " *M*"
   endif
   ? Space(9),r1
   ? Space(2),r2
   ?
   ? space(30),if(!empty(caj_cred->cancela),"³CANCELACION. ","³PAGO A CUENTA. ")
   ?
   ?
   SetComp(.t.)
   ? '    ³'
   //
   For I:= 1 To Len(aDatos2)
      ?? aDatos2[I,1],Str(aDatos2[I,2],10),'->',Str(aDatos2[I,3]+aDatos2[I,4]+aDatos2[I,5]+aDatos2[I,6]-aDatos2[I,7],10,2)+'³'
      Mae_Cred->(cmpReturn(aDatos2[I,1]+STR(aDatos2[I,2],10),,3,.f.))
      CAJ_Cred->(cmpReturn(aDatos2[I,1]+STR(aDatos2[I,2],10),,1,.f.))
      dDni:= Mae_Cred->CodSolic
      ?? mae_cli->(cmpReturn(dDni,{|| left(nombre,10) },1,.f.)),if(!empty(caj_cred->cancela),"³CANC. ","³A.CTA ")
      if i%2==0
         ? '    ³'
      endif
   EndFor
   SetComp(.f.)
   //
   if xMarti=="S"
      ? "ESTE IMPORTE ABONADO NO INCLUYE GASTOS NI HONORARIOS"
      ? "DEL ABOGADO NI DEL MARTILLERO"
   endif
   While prow()<36
      ?
   EndDo
   bcecor:= 0
   bdifcambio:= 0
   xdifcambio:= 0
   xcecor:= GetCecor(num_rec,fecrec,@xdifcambio,@bdifcambio,@bcecor)
   ?
   ? Space(32),space(10),Space(18),Str(tAbona+xdifcambio+bdifcambio,10,2)
   ?
   if rechono>0
      ?
      ? "RECIBO DE HONORARIOS N§",Str(rechono,10)
   else
      ?
      ?
   endif
   ? Space(48)
   if Round(tAbona+(xDifCambio+bDifCambio)-(xCecor+bCecor),2)<0
      ?? "     VUELTO $",Str(tAbona+(xDifCambio+bDifCambio)-(xCecor+bCecor),10,2)
   else
      ?? "            $",Str(tAbona+(xDifCambio+bDifCambio)-(xCecor+bCecor),10,2)
   endif
   ? Space(32),space(10)
   ?? Space(48-pcol())
   if round(xdifcambio,2)<>0
      ?? "Dif.Ct(C)"+AllTrim(Str(xdifcambio,10,2))
   endif
   if round(bdifcambio,2)<>0
      ?? "Dif.Ct(B)"+AllTrim(Str(bifcambio,10,2))
   endif
   ? Space(48)
   if round(xdifcambio,2)<>0
      ?? "Cot.›:"+AllTrim(Str((xcecor - xDifCambio) / xcecor,10,4))
   endif
   if round(bdifcambio,2)<>0
      ?? "Cot.›:"+AllTrim(Str((bcecor - bDifCambio) / bcecor,10,4))
   endif
   Eject
   EndPrint()
   //EndCap("2")
EndIf
Return nil


Function ImputaPagos(xRecibo,xJud,xCuotaDesde)
if xJud
   //Legales
   capiant:= inteant:= puniant:= gastosant:= descuAnt:= 0
   pagosDev:= gastosDev:= punitDev:= descuDev:= 0
   aCapi:= {}
   aInte:= {}
   aPagos:= {}
   aGastos:= {}
   aPunit:= {}
   aDescu:= {}
   For i:= 1 to mae_cred->cuotas
      aAdd(aCapi,{0,0,0})
      aAdd(aInte,{0,0,0})
      aAdd(aPagos,{0,0,0})
      aAdd(aGastos,{0,0,0})
      aAdd(aPunit,{0,0,0})
      aAdd(aDescu,{0,0,0})
   EndFor
   cta_cte->(cmpReturn(mae_Cred->codop+str(mae_Cred->nrocred)+Str(1,2),,1,.t.))
   cta_cte->(ordSetFocus(1))
   While cta_cte->(!eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nroCred)
      if cta_cte->codint==2
         pagosDev+= cta_cte->(Haber-Debe)
         aPagos[cta_cte->Cuota,1]+= Round(cta_cte->(Haber-Debe),2)
      endif
      if cta_cte->codint==5
         gastosDev+= cta_cte->(Debe-Haber)
         aGastos[cta_cte->Cuota,1]+= Round(cta_cte->(Debe-Haber),2)
      endif
      if cta_cte->codint==3 .or. (cta_cte->codint==6 .and. cta_cte->Debe>0)
         punitDev+= cta_cte->(Debe-Haber)
         aPunit[cta_cte->Cuota,1]+= Round(cta_cte->(Debe-Haber),2)
      endif
      if cta_cte->codint==4 .or. (cta_cte->codint==6 .and. cta_cte->Haber>0)
         DescuDev+= cta_cte->(Haber-Debe)
         aDescu[cta_cte->Cuota,1]+= Round(cta_cte->(Haber-Debe),2)
      endif
      cta_cte->(dbSkip())
   EndDo
   if mae_cred->coddev>0
      do case
      case mae_cred->coddev==1
         xctatope:= 2
      case mae_cred->coddev==2
         xctatope:= 3
      case mae_cred->coddev==3
         xctatope:= 4
      case mae_cred->coddev==4
         xctatope:= 7
      endcase
      For pos:= 1 to xctatope
          aCapi[pos,1]:= round(mae_cred->impCuota,2)
          aInte[pos,1]:= 0
      endFor
      xcapiaux:= mae_cred->((capital-(impcuota*xctatope))/(cuotas-xctatope))
      For pos:= xctatope+1 to mae_cred->cuotas
          aCapi[pos,1]:= round(xcapiaux,2)
          aInte[pos,1]:= round(mae_cred->(impCuota-xcapiaux),2)
      endFor
   else
      For pos:= 1 to mae_cred->cuotas
          aCapi[pos,1]:= round(mae_cred->(capital/cuotas),2)
          aInte[pos,1]:= round(mae_cred->(impCuota-(capital/cuotas)),2)
      endFor
   endif
   ImpuPago->(cmpReturn(mae_Cred->codop+str(mae_Cred->nrocred)+Str(1,2),,1,.t.))
   ImpuPago->(ordSetFocus(1))
   while ImpuPago->(!eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nroCred)
      capiant+=   ImpuPago->capital
      inteant+=   ImpuPago->interes
      puniAnt+=   ImpuPago->punitorios
      gastosAnt+= ImpuPago->gastosRec
      descuAnt+=  ImpuPago->descuentos
      aCapi[ImpuPago->Cuota,2]+= Round(ImpuPago->Capital,2)
      aInte[ImpuPago->Cuota,2]+= Round(ImpuPago->Interes,2)
      aGastos[ImpuPago->Cuota,2]+= Round(ImpuPago->GastosRec,2)
      aPunit[ImpuPago->Cuota,2]+= Round(ImpuPago->Punitorios,2)
      aDescu[ImpuPago->Cuota,2]+= Round(ImpuPago->Descuentos,2)
      ImpuPago->(dbSkip())
   EndDo
   pagoCta:= round(pagosDev-(capiAnt+InteAnt+puniAnt+gastosAnt-descuAnt),2)
   capiCta:= round(mae_cred->capital-CapiAnt,2)
   inteCta:= round(mae_cred->((impCuota*cuotas)-capital)-InteAnt,2)
   GastosCta:= Round(GastosDev-GastosAnt,2)
   DescuCta:= Round(DescuDev-DescuAnt,2)
   PunitCta:= Round(PunitDev-PuniAnt,2)
   xPunit:= 0
   xDescu:= 0
   xGastos:= 0
   xInte:= 0
   xCapi:= 0
   //////////
   if DescuCta>0
      While .t.
         //tengo que imputar los descuentos a ...
         if PunitCta>0
            // ... punitorios
            For I:= 1 to mae_cred->cuotas
               If Abs(Round(aPunit[I,1]-aPunit[I,2],2))>=0.01
                  if DescuCta>Round(aPunit[I,1]-aPunit[I,2],2)
                     aPunit[I,3]+= Round(aPunit[I,1]-aPunit[I,2],2)
                     aDescu[I,3]+= Round(aPunit[I,1]-aPunit[I,2],2)
                     DescuCta-= Round(aPunit[I,1]-aPunit[I,2],2)
                     PunitCta-= Round(aPunit[I,1]-aPunit[I,2],2)
                  else
                     aPunit[I,3]+= DescuCta
                     aDescu[I,3]+= DescuCta
                     PunitCta-= DescuCta
                     DescuCta:= 0
                     exit
                  endif
               EndIf
            EndFor
         endif
         If DescuCta<=0
            Exit
         EndIf
         if GastosCta>0
            // ... gastos
            For I:= 1 to mae_cred->cuotas
               If Abs(Round(aGastos[I,1]-aGastos[I,2],2))>=0.01
                  if DescuCta>Round(aGastos[I,1]-aGastos[I,2],2)
                     aGastos[I,3]+= Round(aGastos[I,1]-aGastos[I,2],2)
                     aDescu[I,3]+= Round(aGastos[I,1]-aGastos[I,2],2)
                     DescuCta-= Round(aGastos[I,1]-aGastos[I,2],2)
                     GastosCta-= Round(aGastos[I,1]-aGastos[I,2],2)
                  else
                     aGastos[I,3]+= DescuCta
                     aDescu[I,3]+= DescuCta
                     GastosCta-= DescuCta
                     DescuCta:= 0
                     exit
                  endif
               EndIf
            EndFor
         endif
         If DescuCta<=0
            Exit
         EndIf
         if InteCta>0
            // ... interes
            For I:= 1 to mae_cred->cuotas
               If Abs(Round(aInte[I,1]-aInte[I,2],2))>=0.01
                  if DescuCta>Round(aInte[I,1]-aInte[I,2],2)
                     aInte[I,3]+= Round(aInte[I,1]-aInte[I,2],2)
                     aDescu[I,3]+= Round(aInte[I,1]-aInte[I,2],2)
                     DescuCta-= Round(aInte[I,1]-aInte[I,2],2)
                     InteCta-= Round(aInte[I,1]-aInte[I,2],2)
                  else
                     aInte[I,3]+= DescuCta
                     aDescu[I,3]+= DescuCta
                     InteCta-= DescuCta
                     DescuCta:= 0
                     exit
                  endif
               EndIf
            EndFor
         endif
         If DescuCta<=0
            Exit
         EndIf
         if CapiCta>0
            // ... capital
            For I:= 1 to mae_cred->cuotas
               If Abs(Round(aCapi[I,1]-aCapi[I,2],2))>=0.01
                  if DescuCta>Round(aCapi[I,1]-aCapi[I,2],2)
                     aCapi[I,3]+= Round(aCapi[I,1]-aCapi[I,2],2)
                     aDescu[I,3]+= Round(aCapi[I,1]-aCapi[I,2],2)
                     DescuCta-= Round(aCapi[I,1]-aCapi[I,2],2)
                     CapiCta-= Round(aCapi[I,1]-aCapi[I,2],2)
                  else
                     aCapi[I,3]+= DescuCta
                     aDescu[I,3]+= DescuCta
                     CapiCta-= DescuCta
                     DescuCta:= 0
                     exit
                  endif
               EndIf
            EndFor
         endif
         exit
      enddo
   endif
   /////////
   if PagoCta>0
      While .t.
         //tengo que imputar los pagos a ...
         //if !Empty(caj_cred->Fec2) .and. Date()>caj_cred->Fec2 .and. empty(caj_cred->fec3)
         if !Empty(caj_cred->Fec2) .and. caj_cred->Fec2>caj_cred->fec3
            if GastosCta>0
               // ... gastos
               For I:= 1 to mae_cred->cuotas
                  If Abs(Round(aGastos[I,1]-aGastos[I,2],2))>=0.01
                     if PagoCta>Round(aGastos[I,1]-aGastos[I,2],2)
                        aGastos[I,3]+= Round(aGastos[I,1]-aGastos[I,2],2)
                        PagoCta-= Round(aGastos[I,1]-aGastos[I,2],2)
                        GastosCta-= Round(aGastos[I,1]-aGastos[I,2],2)
                     else
                        aGastos[I,3]+= PagoCta
                        GastosCta-= PagoCta
                        PagoCta:= 0
                        exit
                     endif
                  EndIf
               EndFor
            endif
            If PagoCta<=0
               Exit
            EndIf
         endif
         if CapiCta>0
            // ... capital
            For I:= 1 to mae_cred->cuotas
               If Abs(Round(aCapi[I,1]-aCapi[I,2],2))>=0.01
                  if PagoCta>Round(aCapi[I,1]-aCapi[I,2],2)
                     aCapi[I,3]+= Round(aCapi[I,1]-aCapi[I,2],2)
                     PagoCta-= Round(aCapi[I,1]-aCapi[I,2],2)
                     CapiCta-= Round(aCapi[I,1]-aCapi[I,2],2)
                  else
                     aCapi[I,3]+= PagoCta
                     CapiCta-= PagoCta
                     PagoCta:= 0
                     exit
                  endif
               EndIf
            EndFor
         endif
         If PagoCta<=0
            Exit
         EndIf
         if InteCta>0
            // ... interes
            For I:= 1 to mae_cred->cuotas
               If Abs(Round(aInte[I,1]-aInte[I,2],2))>=0.01
                  if PagoCta>Round(aInte[I,1]-aInte[I,2],2)
                     aInte[I,3]+= Round(aInte[I,1]-aInte[I,2],2)
                     PagoCta-= Round(aInte[I,1]-aInte[I,2],2)
                     InteCta-= Round(aInte[I,1]-aInte[I,2],2)
                  else
                     aInte[I,3]+= PagoCta
                     InteCta-= PagoCta
                     PagoCta:= 0
                     exit
                  endif
               EndIf
            EndFor
         endif
         If PagoCta<=0
            Exit
         EndIf
         //if Empty(caj_cred->Fec2) .or. (!Empty(caj_cred->Fec2) .and. Date()<caj_cred->Fec2 .and. empty(caj_cred->fec3))
            if GastosCta>0
               // ... gastos
               For I:= 1 to mae_cred->cuotas
                  If Abs(Round(aGastos[I,1]-aGastos[I,2],2))>=0.01
                     if PagoCta>Round(aGastos[I,1]-aGastos[I,2],2)
                        aGastos[I,3]+= Round(aGastos[I,1]-aGastos[I,2],2)
                        PagoCta-= Round(aGastos[I,1]-aGastos[I,2],2)
                        GastosCta-= Round(aGastos[I,1]-aGastos[I,2],2)
                     else
                        aGastos[I,3]+= PagoCta
                        GastosCta-= PagoCta
                        PagoCta:= 0
                        exit
                     endif
                  EndIf
               EndFor
            endif
            If PagoCta<=0
               Exit
            EndIf
         //endif
         if PunitCta>0
            // ... punitorios
            For I:= 1 to mae_cred->cuotas
               If Abs(Round(aPunit[I,1]-aPunit[I,2],2))>=0.01
                  if PagoCta>Round(aPunit[I,1]-aPunit[I,2],2)
                     aPunit[I,3]+= Round(aPunit[I,1]-aPunit[I,2],2)
                     PagoCta-= Round(aPunit[I,1]-aPunit[I,2],2)
                     PunitCta-= Round(aPunit[I,1]-aPunit[I,2],2)
                  else
                     aPunit[I,3]+= PagoCta
                     PunitCta-= PagoCta
                     PagoCta:= 0
                     exit
                  endif
               EndIf
            EndFor
         endif
         exit
      enddo
   endif
   For I:= 1 to mae_cred->cuotas
      If Abs(Round(aPunit[I,3],2))>=0.01 .or. Abs(Round(aGastos[I,3],2))>=0.01;
         .or. Abs(Round(aInte[I,3],2))>=0.01 .or. Abs(Round(aCapi[I,3],2))>=0.01;
         .or. Abs(Round(aDescu[I,3],2))>=0.01
         ImpuPago->(ndbAppend())
         Replace ImpuPago->CODOP      with mae_cred->codOp
         Replace ImpuPago->NROCRED    with mae_cred->nroCred
         Replace ImpuPago->FECHA      with date()
         Replace ImpuPago->RECIBO     with xRecibo
         Replace ImpuPago->CUOTA      with I
         Replace ImpuPago->CAPITAL    with aCapi[I,3]
         Replace ImpuPago->INTERES    with aInte[I,3]
         Replace ImpuPago->PUNITORIOS with aPunit[I,3]
         Replace ImpuPago->GASTOSREC  with aGastos[I,3]
         Replace ImpuPago->DESCUENTOS with aDescu[I,3]
         ImpuPago->(ndbunlock())
      EndIf
   EndFor
   /////////////////////////
else
   capiant:= inteant:= puniant:= gastosant:= descuAnt:= 0
   pagosDev:= gastosDev:= punitDev:= descuDev:= 0
   cta_cte->(cmpReturn(mae_Cred->codop+str(mae_Cred->nrocred)+Str(xCuotaDesde,2),,1,.f.))
   cta_cte->(ordSetFocus(1))
   While cta_cte->(!eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nroCred .and. Round(cuota,2)==Round(xCuotaDesde,2))
      if cta_cte->codint==2
         pagosDev+= cta_cte->(Haber-Debe)
      endif
      if cta_cte->codint==5
         gastosDev+= cta_cte->(Debe-Haber)
      endif
      if cta_cte->codint==3
         punitDev+= cta_cte->(Debe-Haber)
      endif
      if cta_cte->codint==4
         DescuDev+= cta_cte->(Haber-Debe)
      endif
      cta_cte->(dbSkip())
   EndDo
   ImpuPago->(cmpReturn(mae_Cred->codop+str(mae_Cred->nrocred)+Str(xCuotaDesde,2),,1,.f.))
   ImpuPago->(ordSetFocus(1))
   while ImpuPago->(!eof() .and. codop==mae_Cred->codop .and. nrocred==mae_Cred->nroCred .and. Round(cuota,2)==Round(xCuotaDesde,2))
      capiant+=   ImpuPago->capital
      inteant+=   ImpuPago->interes
      puniAnt+=   ImpuPago->punitorios
      gastosAnt+= ImpuPago->gastosRec
      descuAnt+=  ImpuPago->descuentos
      ImpuPago->(dbSkip())
   EndDo
   if mae_cred->coddev>0
      do case
      case mae_cred->coddev==1
         xctatope:= 2
      case mae_cred->coddev==2
         xctatope:= 3
      case mae_cred->coddev==3
         xctatope:= 4
      case mae_cred->coddev==4
         xctatope:= 7
      endcase
      pagoCta:= round(pagosDev-(capiAnt+InteAnt+puniAnt+gastosAnt-descuAnt),2)
      if xcuotadesde<=xctatope
         capiCta:= round(mae_cred->impCuota-CapiAnt,2)
         inteCta:= round(-InteAnt,2)
      else
         xcapiaux:= mae_cred->((capital-(impcuota*xctatope))/(cuotas-xctatope))
         capiCta:= round(xcapiaux-CapiAnt,2)
         inteCta:= round(mae_cred->(impCuota-xcapiaux)-InteAnt,2)
      endif
   else
      pagoCta:= round(pagosDev-(capiAnt+InteAnt+puniAnt+gastosAnt-descuAnt),2)
      capiCta:= round(mae_cred->(capital/cuotas)-CapiAnt,2)
      inteCta:= round(mae_cred->(impCuota-(capital/cuotas))-InteAnt,2)
   endif
   GastosCta:= Round(GastosDev-GastosAnt,2)
   DescuCta:= Round(DescuDev-DescuAnt,2)
   PunitCta:= Round(PunitDev-PuniAnt,2)
   ImpuPago->(ndbAppend())
   Replace ImpuPago->CODOP   with mae_cred->codOp
   Replace ImpuPago->NROCRED with mae_cred->nroCred
   Replace ImpuPago->FECHA   with date()
   Replace ImpuPago->RECIBO  with xRecibo
   Replace ImpuPago->CUOTA   with xCuotaDesde
   While .t.
      if DescuCta>0
         if PunitCta>0
            if DescuCta>PunitCta
               replace ImpuPago->Descuentos with ImpuPago->Descuentos+PunitCta
               replace ImpuPago->Punitorios with ImpuPago->Punitorios+PunitCta
               DescuCta-= PunitCta
               PunitCta:=0
            else
               replace ImpuPago->Descuentos with ImpuPago->Descuentos+DescuCta
               replace ImpuPago->Punitorios with ImpuPago->Punitorios+DescuCta
               PunitCta-= DescuCta
               DescuCta:= 0
               Exit
            endif
         endif
         if GastosCta>0
            if DescuCta>GastosCta
               replace ImpuPago->Descuentos with ImpuPago->Descuentos+GastosCta
               replace ImpuPago->GastosRec  with ImpuPago->GastosRec+GastosCta
               DescuCta-= GastosCta
               GastosCta:=0
            else
               replace ImpuPago->Descuentos with ImpuPago->Descuentos+DescuCta
               replace ImpuPago->GastosRec  with ImpuPago->GastosRec+DescuCta
               GastosCta-= DescuCta
               DescuCta:= 0
               Exit
            endif
         endif
         if InteCta>0
            if DescuCta>InteCta
               replace ImpuPago->Descuentos with ImpuPago->Descuentos+InteCta
               replace ImpuPago->Interes    with ImpuPago->Interes+InteCta
               DescuCta-= InteCta
               InteCta:=0
            else
               replace ImpuPago->Descuentos with ImpuPago->Descuentos+DescuCta
               replace ImpuPago->Interes    with ImpuPago->Interes+DescuCta
               InteCta-= DescuCta
               DescuCta:= 0
               Exit
            endif
         endif
         if CapiCta>0
            if DescuCta>CapiCta
               replace ImpuPago->Descuentos with ImpuPago->Descuentos+CapiCta
               replace ImpuPago->Capital    with ImpuPago->Capital+CapiCta
               DescuCta-= CapiCta
               CapiCta:=0
            else
               replace ImpuPago->Descuentos with ImpuPago->Descuentos+DescuCta
               replace ImpuPago->Capital    with ImpuPago->Capital+DescuCta
               CapiCta-= DescuCta
               DescuCta:= 0
               Exit
            endif
         endif
      EndIf
      Exit
   EndDo
   /////////////////////////
   While .t.
      if PagoCta>0
         if CapiCta>0
            if PagoCta>CapiCta
               replace ImpuPago->Capital    with CapiCta+ImpuPago->Capital
               PagoCta-= CapiCta
               CapiCta:=0
            else
               replace ImpuPago->Capital    with PagoCta+ImpuPago->Capital
               CapiCta-= PagoCta
               PagoCta:= 0
               Exit
            endif
         endif
         if InteCta>0
            if PagoCta>InteCta
               replace ImpuPago->Interes    with InteCta+ImpuPago->Interes
               PagoCta-= InteCta
               InteCta:=0
            else
               replace ImpuPago->Interes    with PagoCta+ImpuPago->Interes
               InteCta-= PagoCta
               PagoCta:= 0
               Exit
            endif
         endif
         if GastosCta>0
            if PagoCta>GastosCta
               replace ImpuPago->GastosRec  with GastosCta+ImpuPago->GastosRec
               PagoCta-= GastosCta
               GastosCta:=0
            else
               replace ImpuPago->GastosRec  with PagoCta+ImpuPago->GastosRec
               GastosCta-= PagoCta
               PagoCta:= 0
               Exit
            endif
         endif
         if PunitCta>0
            if PagoCta>PunitCta
               replace ImpuPago->Punitorios with PunitCta+ImpuPago->Punitorios
               PagoCta-= PunitCta
               PunitCta:=0
            else
               replace ImpuPago->Punitorios with PagoCta+ImpuPago->Punitorios
               PunitCta-= PagoCta
               PagoCta:= 0
               Exit
            endif
         endif
      EndIf
      Exit
   EndDo
   /////////////////////////
   ImpuPago->(ndbunlock())
endif
Return

Function AyudaCred(cred,cod,modo)
local rta:= .f.,xdni:=0,li,ntxaux,po
if (empty(cred) .and. modo==2) .or. (empty(cod) .and. modo==1)
   if Ayuda2("DNI    APELIDO Y NOMBRE(S)","STR(CODIGO)+'³'+NOMBRE",,"MAE_CLI",{{"NOMBRE:",2},{"DNI...:",1}})
      xdni:= MAE_CLI->CODIGO
      ca:= select()
      select mae_cred
      po:= indexOrd()
      li:= indexlst()
      ordSetFocus(1)
      cmpReturn(xdni,,1,.f.)
      ntxAux:= left(GetNomDbfAux("tmp",".ntx"),8)
      Index On nroCred To (ntxaux) while codSolic==xdni
      close index
      dbSetIndex(ntxaux)
      ordSetFocus(1)
      if Ayuda2("COD   CREDITO    FECHA   IMP.CUOTA",;
             "CODOP+'³'+STR(NROCRED)+'³'+DTOC(FECALTA)+'³'+STR(IMPCUOTA)",,"MAE_CRED",{{"CREDITO:",1}})
         cred:= NROCRED
         cod:= codOp
      endif
      close index
      fErase(ntxaux+OrdBagExt())
      For n:=1 to len(li)
          dbSetIndex(li[n])
      endFor
      ordSetFocus(po)
      select (ca)
   endif
else
   if modo==1
      rta:= mae_oper->(cmpreturn(cod,,1,.f.))
   else
      rta:= mae_cred->(cmpreturn(cod+Str(Cred,10),,3,.f.))
   endif
endif
Return rta

Function infLegales(cod,cre)
local scr:= saveScreen(),op,getList:= {},xAbo,xFec,tmonto:= 0,ok:= .t.
if en_ajc(cod,cre)
   while .t.
      nRecu(10,10,20,70)
      @ 11,11 Say "Proceso     "+dtoc(caj_cred->fecha  ) color nGetColor(6)
      @ 12,11 Say "Ex.Judicial "+dtoc(caj_cred->fec1   ) color nGetColor(6)
      @ 13,11 Say "Judicial    "+dtoc(caj_cred->fec2   ) color nGetColor(6)
      @ 14,11 Say "Incobrable  "+dtoc(caj_cred->fec3   ) color nGetColor(6)
      @ 15,11 Say "Cedido      "+dtoc(caj_cred->fec4   ) color nGetColor(6)
      @ 16,11 Say "Cancelado   "+dtoc(caj_cred->cancela) color nGetColor(6)
      @ 17,11 Say "Abogado     "+abogado->(cmpReturn(caj_Cred->abogado,{|| nombre},1,.f.)) color nGetColor(6)
      op:= Confirm("Selec:",{"Abog","Juicio","Incob","Cedido","Canc","ExtraJ","Cta.Ban."})
      if op==0
         exit
      endif
      if !n_Login()
         exit
      endif
      do case
         case op==1
            if !Autorizado("ACJUD")
               Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
               Return
            endif
            // abogado
            xAbo:= caj_cred->abogado
            @ 18,11 Say "Codigo de Abogado:" color ngetcolor(6) Get xAbo  Picture "999" Valid AyuAbogado(@xAbo)
            Read
            if lastKey()!=27
               if xAbo==2 .and. xAbo!=caj_cred->abogado
                  tmonto:= 3
                  //cambio abogado a nudelman
                  //agregar gasto de 3 $
                  //control
                  ok:= .t.
                  Gastoscr->(dbSetOrder(2))
                  Gastoscr->(dbSeek(cod+Str(Cre,10),.f.))
                  While Gastoscr->(!Eof() .and. codop==cod .and. nrocred==cre)
                     if Gastoscr->codigo==5 //GASTO INFORME NUDELMAN
                        Error("Existen $"+Str(gastoscr->monto),"Cargados el "+dtoc(gastoscr->fecha))
                        if !n_Login()
                           ok:= .f.
                           exit
                        endif
                        if !Autorizado("SUPER")
                           Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
                           ok:= .f.
                           exit
                        endif
                        exit
                     endif
                     Gastoscr->(dbSkip())
                  EndDo
                  if ok
                     Start_TTS()
                     gastoscr->(ndbAppend())
                     Replace gastoscr->userid with n_UserId()
                     Replace gastoscr->codop with cod
                     Replace gastoscr->nrocred with cre
                     Replace gastoscr->monto with tmonto
                     Replace gastoscr->fecha with date()
                     Replace gastoscr->codigo with 5
                     gastoscr->(ndbunlock())
                     gastoscr->(dbCommit())
                     mae_cred->(nRLock())
                     Replace mae_cred->Gastos with mae_cred->Gastos+tMonto
                     mae_cred->(ndbunlock())
                     mae_cred->(dbCommit())
                     End_TTS()
                  endif
               endif
               caj_cred->(nrLock())
               PaseAbog(,caj_cred->codop,caj_Cred->nrocred,Caj_cred->Abogado,xAbo,date())
               replace caj_cred->abogado with xabo
               if empty(caj_cred->FecAbog)
                  replace caj_cred->fecabog with date()
               endif
               caj_cred->(ndbunlock())
               caj_cred->(dbCommit())
            EndIf
         case op==2
            if !Autorizado("ACJUD")
               Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
               Return
            endif
            // juicio
            xFec:= caj_cred->fec2
            @ 18,11 Say "Acci¢n Judicial:" color ngetcolor(6) Get xFec
            Read
            if lastKey()!=27
               caj_cred->(nrLock())
               replace caj_cred->fec2 with xFec
               caj_cred->(ndbunlock())
               caj_cred->(dbCommit())
            EndIf
         case op==3
            if !Autorizado("ACJUD")
               Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
               Return
            endif
            // incobrable
            xFec:= caj_cred->fec3
            @ 18,11 Say "Incobrable:" color ngetcolor(6) Get xFec
            Read
            if lastKey()!=27
               caj_cred->(nrLock())
               replace caj_cred->fec3 with xFec
               caj_cred->(ndbunlock())
               caj_cred->(dbCommit())
            EndIf
         case op==4
            if !Autorizado("SUPER")
               Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
               Return
            endif
            // cedido
            xFec:= caj_cred->fec4
            @ 18,11 Say "Cedido:" color ngetcolor(6) Get xFec
            Read
            if lastKey()!=27
               caj_cred->(nrLock())
               replace caj_cred->fec4 with xFec
               caj_cred->(ndbunlock())
               caj_cred->(dbCommit())
            EndIf
         case op==5
            if !Autorizado("SUPER")
               Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
               Return
            endif
            // cancela
            xFec:= caj_cred->cancela
            @ 18,11 Say "Cancelaci¢n:" color ngetcolor(6) Get xFec
            Read
            if lastKey()!=27
               caj_cred->(nrLock())
               replace caj_cred->cancela with xFec
               caj_cred->(ndbunlock())
               caj_cred->(dbCommit())
            EndIf
         case op==6
            if !Autorizado("ACJUD")  //30/12/96
               Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
               Return
            endif
            // extra judicial
            xFec:= caj_cred->fec1
            @ 18,11 Say "Acci¢n Judicial:" color ngetcolor(6) Get xFec
            Read
            if lastKey()!=27
               caj_cred->(nrLock())
               replace caj_cred->fec1 with xFec
               caj_cred->(ndbunlock())
               caj_cred->(dbCommit())
            EndIf
         case op==7
            if !Autorizado("ACJUD")
               Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
               Return
            endif
            xCtaBan:= caj_cred->CtaBan
            @ 18,11 Say "Cta.Banc.:" color ngetcolor(6) Get xCtaBan Picture "@!"
            Read
            if lastKey()!=27 .and. !Empty(xCtaBan)
               caj_cred->(nrLock())
               replace caj_cred->CtaBan with xCtaBan
               if empty(caj_cred->FecBan)
                  replace caj_cred->FecBan with date()
               endif
               caj_cred->(ndbunlock())
               caj_cred->(dbCommit())
            EndIf
      endCase
   endDo
endif
Restore Screen From Scr
Return

******************
Function SaldoCuota(x,f,r,inc)
local xdebe:= xhaber:= 0,xsen:= .f.
if !empty(mae_cred->cancelado)
   return 0
endif
if r==nil
   r:= replicate("z",14) // para que tome todos los recibos
   inc:= .t.
endif
if inc==nil
   inc:= .f.
endif
cta_cte->(ordSetFocus(1))
cta_cte->(dbSeek(mae_cred->(codop+str(nrocred))+Str(x,2),.f.))
While cta_cte->(!eof()) .and. cta_cte->(codop+str(nrocred))==mae_cred->(codop+str(nrocred)) .and. cta_cte->cuota==x
   if f==nil .or. cta_cte->fecmov<=f
      if cta_cte->recibo==r
         if !inc
            exit
         endif
         xsen:= .t.
      else
         if xsen
            exit
         endif
      endif
      xdebe+=  cta_cte->debe
      xhaber+= cta_cte->haber
   endif
   cta_cte->(dbSkip())
EndDo
Return Round(Mae_cred->impCuota+(xDebe-xHaber),2)

******************
Function Punitorios(x,t,fj)
if !Empty(mae_Cred->cancelado)
   return 0
endif
Return diasPunit(x)*t

******************
Function DiasPunit(x,_codop)
// nota esta forma de calcular los dias de atrazo es una politica de la empresa
local fecUlt,fecven
local f
if mae_cred->propio$NOPROPIO
   f:= feciniact
else
   f:= date()
endif
if _codop==nil
   _codop:= mae_oper->CODOP
endif
if CuotaAdeu(x) .and. VencimCuot(x)<f
   fecult:=UltPago(x)
   fecven:= VencimCuot(x)
   if fecult<fecven
      mae_oper->(cmpreturn(_codop,,1,.f.))
      fecult:= fstDay(fecven)
      if fecult==fstDay(f) .or. alltrim(_codop)$'^J^K^' .or. mae_oper->diavenc2==17
         fecult:= fecult+mae_oper->diavenc2 // el dia 7 del mes en curso
      endif
      Return f-fecult+1
   else
      Return f-fecult
   endif
else
   Return 0
endif

******************
Function LMesesPunit(x)
local xMeses:= 0
local f:= date()
if mae_cred->propio$NOPROPIO
   f:= feciniact
endif
x:= fstDay(x)
While x<fstDay(f)
   xMeses++
   x:= IncMonth(x,1)
endDo
Return xMeses

Function CUltPago(x)
local fecult:=ctod('')
histpago->(ordSetFocus(1))
if histpago->(dbSeek(mae_cred->(codop+str(nrocred))+Str(x,2),.t.))
   While histpago->(!eof()) .and. histpago->(codop+str(nrocred))==mae_cred->(codop+str(nrocred)) .and. histpago->cuota==x
      if fecult<histpago->fecha
         fecult:= histpago->fecha
      endif
      histpago->(dbSkip())
   EndDo
else
   While histpago->(!eof()) .and. histpago->(codop+str(nrocred))==mae_cred->(codop+str(nrocred)) // .and. histpago->cuota==x
      if fecult<histpago->fecha
         fecult:= histpago->fecha
      endif
      histpago->(dbSkip())
   EndDo
endif
Return fecult


******************
Function UltPago(x)
local fecult:=ctod('')
cta_cte->(ordSetFocus(1))
cta_cte->(dbSeek(mae_cred->(codop+str(nrocred))+Str(x,2),.f.))
While cta_cte->(!eof()) .and. cta_cte->(codop+str(nrocred))==mae_cred->(codop+str(nrocred)) .and. cta_cte->cuota==x
   if fecult<cta_cte->fecmov
      fecult:= cta_Cte->fecmov
   endif
   cta_cte->(dbSkip())
EndDo
Return fecult


******************
Function GetMora(f)
local rta:= 0
if mae_cred->propio$NOPROPIO
   ifnil(@f,FecIniAct)
else
   ifnil(@f,date())
endif
if CuotaAdeu(mae_Cred->Cuotas) .and. VencimCuot(PrimCuotAdeu())<f
   rta:= (year(f)-year(VencimCuot(PrimCuotAdeu())))*12+(month(f)-month(VencimCuot(PrimCuotAdeu())))
   if day(VencimCuot(1))<day(f)
      rta++
   endif
endif
Return int(rta)

****************
/*Function VencimCuot(x)
Return incmonth(Mae_Cred->fecvto,x-1)*/

****************
Function VencimCuot(x)
//local rta:= incmonth(fstday(Mae_Cred->fecvto)+9,x-1) //siempre se saca sobre el dia 10
local rta:= incmonth(Mae_Cred->fecvto,x-1)
if vtocred->(cmpreturn(date(),,2,.f.))
   if rta==vtocred->vtocred
      rta:= vtocred->nuevto
   endif
endif
Return rta


****************
Function PrimCuotAdeu()
Return int(Mae_Cred->(cuotas-cuotAdeu+1))

****************
Function nPrimCuotAdeu()
Rta:= PrimCuotAdeu()
if Rta>Mae_Cred->Cuotas
   Return Mae_Cred->Cuotas
endif
Return Rta


****************
Function CuotaAdeu(x)
Return PrimCuotAdeu()<=x

****************
Function CalculosCred(x,f)
* calcula el saldo de las cuotas a la fecha del dia
* con recargos a la fecha del dia f, si f es empty calcula saldo total
local rta:= {0,0,0,0}
local btarj:= {|| !PROPIO$NOPROPIO }
ifnil(@f,date())
if Mae_cred->(cmpReturn(x,,1,.f.,,btarj))
   mae_cred->(ordSetFocus(1))
   while mae_cred->(!eof() .and. codsolic==x)
      if mae_cred->(Eval(btarj))
         mae_oper->(cmpReturn(mae_cred->codop,,1,.f.))
         if Empty(mae_cred->cancelado)
            for i:= 1 to mae_Cred->cuotas
               if empty(f) .or. fstDay(vencimCuot(i))<=f
                  punitAux:= Punitorios(I,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,round(0.09/30,10)))
                  saldoCuot:= SaldoCuota(I)
                  rta[1]+= Round(SaldoCuot*(1+punitAux),2)
                  rta[3]+= Round(SaldoCuot*(1+punitAux),2)
               else
                  rta[3]+= SaldoCuota(I)
               endif
            endFor
         endif
      endif
      mae_cred->(dbskip())
   enddo
endif
if Mae_cred->(cmpReturn(x,,2,.f.,,btarj))
   mae_cred->(ordSetFocus(2))
   while mae_cred->(!eof() .and. codgara==x)
      if mae_cred->(Eval(btarj))
         if Empty(mae_cred->cancelado)
            if mae_Cred->codsolic!=x //para los casos en que el garante es el solic.
               mae_oper->(cmpReturn(mae_cred->codop,,1,.f.))
               for i:= 1 to mae_Cred->cuotas
                  if empty(f) .or. fstDay(vencimCuot(i))<=f
                     punitAux:= Punitorios(I,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,round(0.09/30,10)))
                     saldoCuot:= SaldoCuota(I)
                     rta[2]+= Round(SaldoCuot*(1+punitAux),2)
                     rta[4]+= Round(SaldoCuot*(1+punitAux),2)
                  else
                     rta[4]+= SaldoCuota(I)
                  endif
               endFor
            endif
         endif
      endif
      mae_cred->(dbskip())
   enddo
   mae_cred->(ordSetFocus(1))
endif
return rta

****************
Function Cal_Cred(cod,cre)
* calcula el saldo de las cuotas a la fecha del dia
* con recargos a la fecha del dia f, si f es empty calcula saldo total
/*           ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ saldo del credito
             ³ ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ punitorios
             ³ ³                                           */
local rta:= {0,0}
f:= date()
if Mae_cred->(cmpReturn(cod+str(cre,10),,3,.f.))
   if mae_cred->propio$NOPROPIO
      f:= feciniact
   endif
   mae_oper->(cmpReturn(mae_cred->codop,,1,.f.))
   if empty(mae_Cred->cancelado)
      for i:= 1 to mae_Cred->cuotas
          punitAux:= Punitorios(I,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,round(0.09/30,10)))
          saldoCuot:= SaldoCuota(I)
          rta[1]+= Round(SaldoCuot*(1+punitAux),2)
          rta[2]+= Round(SaldoCuot*(1+punitAux),2)-saldoCuot
      endFor
   endif
endif
return rta

***************************
Function SaldoCre()
local xdebe:= xhaber:= 0,xsen:= .f.
if !empty(mae_cred->cancelado)
   return 0
endif
cta_cte->(ordSetFocus(1))
cta_cte->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
While cta_cte->(!eof()) .and. cta_cte->(codop+str(nrocred))==mae_cred->(codop+str(nrocred))
   xdebe+=  cta_cte->debe
   xhaber+= cta_cte->haber
   cta_cte->(dbSkip())
EndDo
Return Round(xdebe-xhaber,2)



*************************************
*
* Anulaci¢n de comprobantes
*
Function Anula_Rec()
local dRec:= Space(14),scr:= saveScreen(),rtarj,rcred,fecrec
local pagostarj:= gastostarj:= pagoscred:= gastoscred:= 0
local descucred:= punicred:= 0
if !n_Login()
   Return
endif
if !Autorizado("SUPER")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   return
endif
while .t.
   Cre:= 0
   Cod:= Space(3)
   nRecu(10,10,22,70)
   @ 10,11 Say "RECIBO 999 -> PARA CARGA DE RECIBO ANULADO"
   @ 11,11 Say "NRO.RECIBO INTERNO:" Color nGetColor(6) Get dRec Picture "@!" valid !empty(dRec)
   @ 12,10 Get Cod Picture "@!" Valid Cod=="   " .or. ayudaCred(@Cre,@Cod,1)  when left(dRec,5)=="B1-999" .or. allTrim(dRec)=="M1-0"
   @ 12,22 Get Cre Picture "9999999999" Valid ayudaCred(@Cre,@Cod,2) when cod!="   "
   Read
   if lastkey()==27
      exit
   endif
   if ALLTRIM(DREC)=="999"
      If Confirm("Carga Anulado?",{"No","Si"})==2
         Start_TTS()
         numrec:= ActRecurso(if(val(GetEnv("SUC"))==1,6,8)) // tomo numerador de recibos 6-SUC1  8-SUC2
         reci_anu->(ndbAppend())
         replace reci_anu->RECIBO  with "B"+AllTrim(GetEnv("SUC"))+"-"+AllTrim(Str(numrec))
         replace reci_anu->USERID  with n_UserID()
         replace reci_anu->FECMOV  with date()
         replace reci_anu->FECHA   with date()
         reci_anu->(ndbunlock())
         reci_anu->(dbCommit())
         End_TTS()
      endif
      loop
   endif
   if reci_anu->(cmpreturn(dRec,,1,.f.)) .and. allTrim(dRec)!="M1-0"
      Error("RECIBO YA ANULADO")
      LOOP
   endif
   rtarj:= cta_tarj->(cmpreturn(dRec,,3,.f.))
   rcred:= cta_cte->(cmpreturn(dRec,,3,.f.))
   nnRec:= SubStr(dRec,4)
   if Left(dRec,2)=="B3" .and. Val(nnRec)>0
      rjtar:= aj_tarj->(cmpReturn(dtos(date())+Str(Val(nnRec),10),,3,.f.))
      aj_tarj->(dbSetOrder(3))
   else
      rjtar:= .f.
   endif
   if !(rtarj .or. rcred .or. rjtar)
      if Confirm("Recibo no registrado",{"Cancela","Carga anulado"})==2
         Start_TTS()
         reci_anu->(ndbAppend())
         replace reci_anu->RECIBO  with DREC
         replace reci_anu->USERID  with n_UserID()
         replace reci_anu->FECMOV  with date()
         replace reci_anu->FECHA   with date()
         reci_anu->(ndbunlock())
         reci_anu->(dbCommit())
         End_TTS()
      endif
      Loop
   endif
   pagostarj:= gastostarj:= pagoscred:= gastoscred:= descuTarj:= 0
   descucred:= punicred:= 0
   titu:= 0
   xcod:= '   '
   credi:= 0
   fecrec:= date()
   if rtarj
      //veo datos de tarjeta
      cta_tarj->(ordSetFocus(3))
      titu:= cta_tarj->titular
      while cta_tarj->(!eof() .and. nrorec==drec)
         if cta_Tarj->fecalt==fecrec
            do case
               case cta_tarj->codint==2
                  pagostarj+= cta_tarj->(haber-debe)
               case cta_tarj->codint==8
                  pagostarj+= cta_tarj->(haber-debe)
                  gastostarj+= cta_tarj->(haber-debe)
               case cta_tarj->codint==12
                  descuTarj+= cta_tarj->(haber-debe)
            endcase
         endif
         cta_tarj->(dbSkip())
      enddo
      cta_tarj->(ordSetFocus(1))
   endif
   if rcred
      //veo datos de credito
      cta_cte->(ordSetFocus(3))
      if cod!="   "
         xcod:= cod
         credi:= cre
      else
         xcod:= cta_cte->codop
         credi:= cta_cte->nrocred
      endif
      while cta_cte->(!eof() .and. recibo==drec)
         if cta_cte->fecalt==fecrec .and. (cod=="   " .or. (cta_cte->codop==cod .and. cta_cte->nrocred==cre))
            do case
               case cta_cte->codint==2
                  pagoscred+= cta_cte->(haber-debe)
               case cta_cte->codint==3
                  punicred+= cta_cte->(debe-haber)
               case cta_cte->codint==4
                  descucred+= cta_cte->(haber-debe)
               case cta_cte->codint==5
                  gastoscred+= cta_cte->(debe-haber)
            endcase
         endif
         cta_cte->(dbSkip())
      enddo
      cta_cte->(ordSetFocus(1))
   endif
   if rjtar
      xpagos:= 0
      xrr:= aj_tarj->(RecNo())
      While aj_tarj->(!Eof() .and. recibo==val(nnRec))
         if aj_tarj->fecmov==date()
            xpagos+= aj_tarj->haber
         endif
         aj_tarj->(dbSkip())
      endDo
      aj_tarj->(dbGoto(xrr))
      @ 13,11 Say "PAGO    -> "+Str(xpagos,10,2)
   else
      @ 12,11 Say "CREDITO -> "+xcod+'-'+allTrim(str(credi,10))
      @ 13,11 Say "         PAGO ->"+Str(pagosCred,10,2)
      @ 14,11 Say "   PUNITORIOS ->"+Str(puniCred,10,2)
      @ 15,11 Say "   DESCUENTOS ->"+Str(descuCred,10,2)
      @ 16,11 Say "       GASTOS ->"+Str(gastosCred,10,2)
      @ 17,11 Say "TARJETA -> " +str(titu,8)
      @ 18,11 Say "         PAGO ->"+Str(pagosTarj,10,2)
      @ 19,11 Say "       GASTOS ->"+Str(gastosTarj,10,2)
      @ 20,11 Say "   DESCUENTOS ->"+Str(descuTarj,10,2)
      @ 21,11 Say "TOTAL RECIBIDO ------->"+Str(pagosTarj+pagosCred,10,2)
   endif
   if Confirm("ANULA?",{"SI","NO"})==1
      Start_TTS()
      if rjtar
         While aj_tarj->(!Eof() .and. recibo==Val(nnRec))
            if aj_tarj->fecmov==date()
               reci_anu->(ndbAppend())
               replace reci_anu->RECIBO  with DREC
               replace reci_anu->USERID  with n_UserID()
               replace reci_anu->TPAGOS  with aj_tarj->haber
               replace reci_anu->FECMOV  with aj_tarj->fecmov
               replace reci_anu->FECHA   with date()
               replace reci_anu->titular with aj_tarj->titular
               reci_anu->(ndbunlock())
               reci_anu->(dbCommit())
               caj_tarj->(dbSeek(aj_tarj->titular))
               caj_tarj->(nRLock())
               replace caj_tarj->cancela with ctod('')
               caj_tarj->(ndbunlock())
               caj_tarj->(dbCommit())
               aj_tarj->(nRLock())
               aj_tarj->(dbDelete())
               aj_tarj->(ndbunlock())
               aj_tarj->(dbCommit())
            endif
            aj_tarj->(dbSkip())
         endDo
         morapag->(dbSetOrder(3))
         morapag->(dbSeek(dtos(fecrec)+dRec,.f.))
         while morapag->(!Eof() .and. Recibo==dRec .and. FecPago==fecrec)
            morapag->(nRLock())
            morapag->(dbDelete())
            morapag->(ndbunlock())
            morapag->(dbCommit())
            morapag->(dbSkip())
         enddo
         moratpag->(dbSetOrder(3))
         moratpag->(dbSeek(dtos(fecrec)+dRec,.f.))
         while moratpag->(!Eof() .and. Recibo==dRec .and. FecPago==fecrec)
            moratpag->(nRLock())
            moratpag->(dbDelete())
            moratpag->(ndbunlock())
            moratpag->(dbCommit())
            moratpag->(dbSkip())
         enddo
         moratpag->(dbSetOrder(1))
      else
         reci_anu->(ndbAppend())
         replace reci_anu->RECIBO  with DREC
         replace reci_anu->USERID  with n_UserID()
         replace reci_anu->TPAGOS  with pagostarj
         replace reci_anu->CPAGOS  with pagoscred
         replace reci_anu->TGASTOS with gastosTarj
         replace reci_anu->CGASTOS with gastosCred
         replace reci_anu->CDESCUE with descuCred
         replace reci_anu->CPUNITO with punicred
         replace reci_anu->TDESCUE with descuTarj
         replace reci_anu->FECMOV  with fecrec
         replace reci_anu->FECHA   with date()
         replace reci_anu->titular with titu
         replace reci_anu->codop   with xcod
         replace reci_anu->nrocred with credi
         reci_anu->(ndbunlock())
         reci_anu->(dbCommit())
         cta_tarj->(cmpreturn(dRec,,3,.f.))
         cta_cte->(cmpreturn(dRec,,3,.f.))
         impupago->(cmpreturn(dtos(fecrec)+dRec,,2,.f.))
         if rtarj
            //borro datos de tarjeta
            caj_tarj->(dbSeek(titu))
            caj_tarj->(nRLock())
            replace caj_tarj->cancela with ctod('')
            caj_tarj->(ndbunlock())
            caj_tarj->(dbCommit())
            cta_tarj->(ordSetFocus(3))
            while cta_tarj->(!eof() .and. nrorec==drec)
               if cta_tarj->fecalt==fecrec
                  cta_tarj->(nRLock())
                  cta_tarj->(dbDelete())
                  cta_tarj->(ndbunlock())
                  cta_tarj->(dbCommit())
               endif
               cta_tarj->(dbSkip())
            enddo
            cta_tarj->(ordSetFocus(1))
            imputarj->(dbSetOrder(1))
            imputarj->(dbSeek(str(titu,8),.f.))
            while imputarj->(!Eof() .and. titular==titu)
               if imputarj->RECIBO==dRec
                  impuTarj->(nRLock())
                  impuTarj->(dbDelete())
                  impuTarj->(ndbunlock())
                  impuTarj->(dbCommit())
               EndIf
               imputarj->(dbSkip())
            EndDo
            moratpag->(dbSetOrder(3))
            moratpag->(dbSeek(dtos(fecrec)+dRec,.f.))
            while moratpag->(!Eof() .and. Recibo==dRec .and. FecPago==fecrec)
               moratpag->(nRLock())
               moratpag->(dbDelete())
               moratpag->(ndbunlock())
               moratpag->(dbCommit())
               moratpag->(dbSkip())
            enddo
            moratpag->(dbSetOrder(1))

            //reconstruyo cartas en liquidacion
            Liquida->(ordSetFocus(2))
            liquida->(cmpReturn(str(titu+1,8),,2,.t.))
            liquida->(dbSkip(-1))
            xCartas:= 0
            if liquida->Titular==titu
               Liquida->(nRLock())
               Replace Liquida->CarCancel with Liquida->CarCancel-Round(gastosTarj/Param->CartaTarj,0)
               Liquida->(ndbunlock())
               Liquida->(dbCommit())
            endif
         endif
         if rcred
            //borro datos de creditos
            aCredi:={}
            cta_cte->(ordSetFocus(3))
            while cta_cte->(!eof() .and. recibo==drec)
               if cta_Cte->fecalt==fecrec .and. (cod=="   " .or. (cta_cte->codop==cod .and. cta_cte->nrocred==cre))
                  xposi:=aScan(aCredi,{|x| x[1]==cta_cte->codop .and. x[2]==cta_cte->nrocred})
                  if xposi==0
                     aAdd(aCredi,{cta_Cte->codop,cta_cte->nrocred,0})
                     xposi:= len(aCredi)
                  endif
                  if cta_cte->codint==5
                     aCredi[xposi,3]+= cta_cte->(debe-haber)
                  endif
                  cta_cte->(nRLock())
                  cta_cte->(dbDelete())
                  cta_cte->(ndbunlock())
                  cta_cte->(dbCommit())
               endif
               cta_cte->(dbSkip())
            enddo
            cta_cte->(ordSetFocus(1))
            impupago->(ordSetFocus(2))
            while impupago->(!eof() .and. recibo==drec .and. fecha==fecrec)
               if cod=="   " .or. (impupago->codop==cod .and. impupago->nrocred==cre)
                  impupago->(nRLock())
                  impupago->(dbDelete())
                  impupago->(ndbunlock())
                  impupago->(dbCommit())
               endif
               impupago->(dbSkip())
            enddo
            impupago->(ordSetFocus(1))
            //reconstruyo cuotas adeudadas y
            //reconstruyo cartas en credito
            for xposi:= 1 to len(aCredi)
               xcodaux:= aCredi[xposi,1]
               crediaux:= aCredi[xposi,2]
               if mae_cred->(cmpReturn(xcodaux+Str(CrediAux,10),,3,.f.))
                  Mae_Oper->(cmpReturn(xcodaux,,1,.f.))
                  mae_cred->(nRLock())
                  Replace mae_cred->Gastos with mae_Cred->Gastos+aCredi[xposi,3]
                  mae_cred->(ndbunlock())
                  mae_Cred->(dbCommit())
                  cuotasAdeuCtrl:= 0
                  For I:= 1 To Mae_Cred->Cuotas
                      saldcuot:= Round(SaldoCuota(I)*(1+Punitorios(I,if((mae_oper->mutual .and. mae_cred->mutual!="N"),mae_oper->TasaInt/30,round(0.09/30,10)))),2)
                      if abs(saldCuot)>=0.01
                         cuotasAdeuCtrl++
                      endif
                  EndFor
                  mae_cred->(nRLock())
                  Replace mae_cred->cuotAdeu  with cuotasAdeuCtrl
                  mae_cred->(ndbunlock())
                  mae_cred->(dbCommit())
               endif
               if en_ajc(xcodaux,CrediAux)
                  caj_cred->(nRLock())
                  replace caj_cred->cancela with ctod('')
                  caj_cred->(ndbunlock())
                  caj_cred->(dbCommit())
               endif
            endfor
            morapag->(dbSetOrder(3))
            morapag->(dbSeek(dtos(fecrec)+dRec,.f.))
            while morapag->(!Eof() .and. Recibo==dRec .and. FecPago==fecrec)
               if cod=="   " .or. (morapag->codop==cod .and. morapag->nrocred==cre)
                  morapag->(nRLock())
                  morapag->(dbDelete())
                  morapag->(ndbunlock())
                  morapag->(dbCommit())
               endif
               morapag->(dbSkip())
            enddo
            moracpag->(dbSetOrder(3))
            moracpag->(dbSeek(dtos(fecrec)+dRec,.f.))
            while moracpag->(!Eof() .and. Recibo==dRec .and. FecPago==fecrec)
               if cod=="   " .or. (moracpag->codop==cod .and. moracpag->nrocred==cre)
                  moracpag->(nRLock())
                  moracpag->(dbDelete())
                  moracpag->(ndbunlock())
                  moracpag->(dbCommit())
               endif
               moracpag->(dbSkip())
            enddo
            moracpag->(dbSetOrder(1))
         endif
      endif
      puntos->(dbSetOrder(2))
      puntos->(dbSeek(dtos(fecrec)+drec,.f.))
      while puntos->(!Eof() .and. fecha==fecrec .and. recibo==drec)
         puntos->(nrLock())
         puntos->(dbDelete())
         puntos->(ndbunlock())
         puntos->(dbCommit())
         puntos->(dbSkip())
         work()
      enddo
      puntos->(dbSetOrder(1))
      //
      rec_Fac->(dbSeek(dtos(fecrec)+drec,.f.))
      while rec_fac->(!Eof() .and. fecha==fecrec .and. recibo==drec)
         if cod=="   " .or. (rec_Fac->codop==cod .and. rec_fac->nrocred==cre)
            rec_fac->(nrLock())
            rec_fac->(dbDelete())
            rec_fac->(ndbunlock())
            rec_fac->(dbCommit())
         endif
         rec_fac->(dbSkip())
      EndDo
      //promesas
      promesas->(dbSetOrder(2))
      while promesas->(dbSeek(dtos(fecrec)+drec,.f.))
         promesas->(nrLock())
         replace promesas->recibo with ""
         replace promesas->fecrecibo with ctod("")
         promesas->(ndbunlock())
         promesas->(dbCommit())
      endDo
      promesas->(dbSetOrder(1))
      End_TTS()
   endif
enddo
restore screen from scr
Return nil

Function modiCecor()
local Scr:= SaveScreen(),dRec:= Space(14),dFecha:= date()
Local aDatos:= {}, aIndices:= {},jcec:=xcec:= 0
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   return
endif
while .t.
   aDatos:= {}
   aIndices:= {}
   nRecu(5,2,23,77,"MODIFICACION DE FORMAS DE PAGO")
   @ 8,3 Say "Recibo:" Color nGetColor(6) Get dRec   Picture "@!" valid !empty(dRec)
   Read
   if LastKey()==27
      exit
   endif
   if !rec_Fac->(dbSeek(dtos(dfecha)+drec,.f.))
      Error("Recibo no es del dia","o no existe")
      Loop
   endif
   tmp:= getnomdbfaux("cec",".ntx")
   select rec_Fac
   index on codop+str(nrocred)+str(titular) to (tmp) while fecha==dFecha .and. recibo==drec

   aAdd(aDatos,{"DNI"                 ,"V","TITULAR"        ,"99999999"  ,".T.",".T."  ,Nil   })
   aAdd(aDatos,{"CODIGO;OPERACION"    ,"V","CODOP"          ,"@!"        ,".T.",".T."  ,Nil   })
   aAdd(aDatos,{"CREDITO"             ,"V","NROCRED"        ,"9999999999",".T.",".T."  ,Nil   })
   aAdd(aDatos,{"CECOR"               ,"M","CECOR"          ,"9999999.99"  ,".T.","if(FIELD->CECOR<=FIELD->TOTAL,FIELD->PESOS:=FIELD->TOTAL-FIELD->CECOR,0),bTotal(.f.),FIELD->CECOR<=FIELD->TOTAL"  ,Nil   })
   aAdd(aDatos,{"EFECTIVO"            ,"V","PESOS"          ,"9999999.99"  ,".T.",".T."  ,Nil   })
   aAdd(aDatos,{"TOTAL"               ,"V","TOTAL"          ,"9999999.99"  ,".T.",".T."  ,Nil   })

   aAdd(aIndices,{"CREDITO:",1,'',.t.,.t.})

   xcec:= rec_fac->(nTotal())
   go top

   rec_Fac->(bTotal(.t.))
   rec_Fac->(abmTabla(10,3,21,76,aDatos,3,{|| .F.},aIndices,{|| .F.}))

   jcec:= rec_fac->(nTotal())
   if xcec <> jcec
      auditor(n_UserID(),"MODIF.BONOS "+alltrim(str(xcec,10,2))+" .. "+alltrim(str(jcec,10,2)),drec,nil,nil,nil)
   endif

   rec_Fac->(nUse())
   fErase(tmp)
EndDo
restore Screen From Scr
Return nil

Function bTotal(s)
local rn,tcec:= 0
if FIELD->CECOR<=FIELD->TOTAL .or. s
   rn:= recno()
   sum all cecor to tcec
   @ 23,40 Say "TOTAL CECOR:"+str(tcec,10,2)
   goto rn
endif
Return nil

Function nTotal()
local tcec:= 0
sum all cecor to tcec
Return tcec

Function kbdagregar()
Keyboard chr(K_ALT_A)
Return .t.

///
Procedure arqbono()
Local Op:=0
Local aDatos:= {}, aIndices:= {}, tmp, tmpntx, scr:= saveScreen(),opc

if !n_Login()
   Return
endif
if !Autorizado("FACTURACION")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
aAdd(aDatos,{"SERIE"               ,"M","SERIE"          ,"!"         ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"NUMERO"              ,"M","NUMERO"         ,"9999999"   ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"IMPORTE"             ,"M","IMPORTE"        ,"999"       ,".T.",".T."               ,Nil   })

aAdd(aIndices,{"SERIE+NUMERO:",1,'',.t.,.t.})
select mae_bon

tmp:= getnomdbfaux("CECOR")
copy stru to (tmp)
nuse(tmp,{},.t.,.t.)
nArea:= Select()

tmpntx:= getnomdbfaux("CECOR",".NTX")
index on serie+str(numero) to (tmpntx)
while .t.

   (nArea)->(abmTabla(,,,,aDatos,1,,aIndices))
   ok:= .t.

   xini   := 0
   xing   := 0
   xingmat:= 0
   xegr   := 0
   xSaldo := 0

   i5:= 0
   i10:= 0
   i20:= 0
   i50:= 0
   i100:= 0
   c5:= 0
   c10:= 0
   c20:= 0
   c50:= 0
   c100:= 0
   (nArea)->(dbGoTop())
   while (nArea)->(!Eof())
      if (nArea)->(empty(serie) .and. empty(importe) .and. empty(numero))
         (nArea)->(nRlock())
         (nArea)->(dbDelete())
         (nArea)->(ndbunlock())
         (nArea)->(dbCommit())
         (nArea)->(dbSkip())
         Loop
      endif
      if !(nArea)->serie$"ABC"
         ok:= .f.
         Error("Error en Serie","Verifique")
         exit
      endif
      if (nArea)->numero==0
         ok:= .f.
         Error("Error en Numero","Verifique")
         exit
      endif
      do case
         case (nArea)->importe == 5
            i5+= 5
            c5++
         case (nArea)->importe == 10
            i10+= 10
            c10++
         case (nArea)->importe == 20
            i20+= 20
            c20++
         case (nArea)->importe == 50
            i50+= 50
            c50++
         case (nArea)->importe == 100
            i100+= 100
            c100++
         otherwise
            Error("Error en importe","Verifique")
            (nArea)->(dbGoTop())
            ok:= .f.
            exit
      endcase
      (nArea)->(dbSkip())
   endDo
   if !ok
      Loop
   endif

   nRecu(5,5,20,70)
   @ 6,6 Say "Cajero: "+n_WhoAmi()
   @ 7,6 Say Str(c5  ,5)+" x   5 = "+Str(i5  ,10)
   @ 8,6 Say Str(c10 ,5)+" x  10 = "+Str(i10 ,10)
   @ 9,6 Say Str(c20 ,5)+" x  20 = "+Str(i20 ,10)
   @10,6 Say Str(c50 ,5)+" x  50 = "+Str(i50 ,10)
   @11,6 Say Str(c100,5)+" x 100 = "+Str(i100,10)
   @12,6 Say Str(c5+c10+c20+c50+c100,5)+" ------- "+Str(i5+i10+i20+i50+i100,10)
   @13,6 Say "Saldo Inicial...:" Get xini    Picture "999999.99"
   @14,6 Say "Ingresos .......:" Get xing    Picture "999999.99"
   @15,6 Say "Ingresos Superv.:" Get xingmat Picture "999999.99"
   @16,6 Say "Egresos ........:" Get xegr    Picture "999999.99"
   @17,6 Say "Saldo ..........:" Get xSaldo  Picture "999999.99" valid lastkey()==K_UP .or. (abs((xini+xing+xingmat-xegr)-xSaldo)<0.005 .and. (abs((i5+i10+i20+i50+i100)-xSaldo)<0.005))
   Read
   ok:= .t.
   while .t.
      fin:= .f.
      opc:= confirm("Seleccione:",{"Planilla en Provisoria","Carga Nuevamente","Confirma","Cancela"})
      do case
         case opc==1
            select (narea)
            index on str(importe)+serie+str(numero) to (tmpntx)
            h:= 1
            StartPrn(,1)
            @ 1,1 Say empresa+" PLANILLA PROVISORIA"
            @ 2,1 Say "Cajero: "+n_WhoAmi()+"            FECHA: "+dtoc(date())
            @ 3,1 Say Str(c5  ,5)+" x   5 = "+Str(i5  ,10)
            @ 4,1 Say Str(c10 ,5)+" x  10 = "+Str(i10 ,10)
            @ 5,1 Say Str(c20 ,5)+" x  20 = "+Str(i20 ,10)
            @ 6,1 Say Str(c50 ,5)+" x  50 = "+Str(i50 ,10)
            @ 7,1 Say Str(c100,5)+" x 100 = "+Str(i100,10)
            @ 8,1 Say Str(c5+c10+c20+c50+c100,5)+" ------- "+Str(i5+i10+i20+i50+i100,10)
            ?
            ? "Saldo Inicial...:",Str(xIni,10,2)
            ? "Ingresos........:",Str(xIng,10,2)
            ? "Ingresos Superv.:",Str(xIngMat,10,2)
            ? "Egresos.........:",Str(xEgr,10,2)
            ? "Saldo...........:",Str(xSaldo,10,2)
            ?
            ? nNegrita("SERIE NUMERO    IMPORTE       HOJA N§:"+Str(h,3))
            ?
            (nArea)->(dbGoTop())
            While (nArea)->(!Eof())
               if prow()>50
                  h++
                  eject
                  ?
                  ? nNegrita("SERIE NUMERO    IMPORTE       HOJA N§:"+Str(h,3))
                  ?
               endif
               ? nNegrita((nArea)->(serie+" "+Str(numero)+" "+Str(Importe)))
               (nArea)->(dbSkip())
            EndDo
            eject
            EndPrn()
            ok:= .f.
            index on serie+str(numero) to (tmpntx)
            Loop
         case opc==2
            ok:= .f.
         case opc==3
            ok:= .t.
         case opc==4
            ok:= .f.
            fin:= .t.
         otherwise
            ok:= .f.
      endcase
      exit
   endDo
   if ok .or. fin
      exit
   else
      loop
   endif
EndDo
if ok
   Select (nArea)
   index on Str(Importe)+serie+str(numero) to (tmpntx)
   h:= 1
   StartPrn(.f.,1)
   @ 1,1 Say "PLANILLA DESCRIPTIVA BONO CECOR     FECHA: "+dtoc(date())
   @ 2,1 Say "Cajero: "+n_WhoAmi()
   @ 3,1 Say "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
   @ 4,1 Say "CANTIDAD VALOR UNITARIO      TOTAL"
   @ 5,1 Say "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
   @ 6,1 Say Str(c100,8)+"    x $ 100.00  "+Str(i100,10)
   @ 7,1 Say Str(c50 ,8)+"    x $  50.00  "+Str(i50 ,10)
   @ 8,1 Say Str(c20 ,8)+"    x $  20.00  "+Str(i20 ,10)
   @ 9,1 Say Str(c10 ,8)+"    x $  10.00  "+Str(i10 ,10)
   @10,1 Say Str(c5  ,8)+"    x $   5.00  "+Str(i5  ,10)
   @11,1 Say Str(c5+c10+c20+c50+c100,8)+"  <-- TOTAL --> "+Str(i5+i10+i20+i50+i100,10)
   ?
   ? "Saldo Inicial...:",Str(xIni,10,2)
   ? "Ingresos........:",Str(xIng,10,2)
   ? "Ingresos Superv.:",Str(xIngMat,10,2)
   ? "Egresos.........:",Str(xEgr,10,2)
   ? "Saldo...........:",Str(xSaldo,10,2)
   ?
   ?
   ? nNegrita("SERIE NUMERO    IMPORTE       HOJA N§:"+Str(h,3))
   ?
   (nArea)->(dbGoTop())
   While (nArea)->(!Eof())
      if prow()>50
         h++
         ? "contin£a en hoja:",Str(h,3)
         ?
         ?
         ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
         ? "SELLO Y FIRMA DEL CAJERO"
         eject
         @ 1,1 Say "PLANILLA DESCRIPTIVA BONO CECOR     FECHA: "+dtoc(date())
         @ 2,1 Say "Cajero: "+n_WhoAmi()
         ?
         ? nNegrita("SERIE NUMERO    IMPORTE       HOJA N§:"+Str(h,3))
         ?
      endif
      ? nNegrita((nArea)->(serie+" "+Str(numero)+" "+Str(Importe)))
      (nArea)->(dbSkip())
   EndDo
   ?
   ?
   ?
   ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
   ? "SELLO Y FIRMA DEL CAJERO"
   eject
   EndPrn()
   //GRABAR EN BASE DE ARQUEO Y MOVIMIENTOS
   xnint:= ActRecurso(35)
   select arqbono
   ndbAppend()
   arqbono->nint := xnint
   arqbono->fecha:= date()
   arqbono->caja := val(AllTrim(GetEnv("SUC")))
   arqbono->userid:= n_userid()
   arqbono->A_100:= c100
   arqbono->A_50:=  c50
   arqbono->A_20:=  c20
   arqbono->A_10:=  c10
   arqbono->A_5:=   c5
   arqbono->salini:= xini
   arqbono->ingre := xing
   arqbono->ingmat:= xingmat
   arqbono->egre  := xegr
   arqbono->saldo := xsaldo
   select (nArea)
   dbgotop()
   while !Eof()
      mae_bon->(ndbAppend())
      mae_bon->nint := xnint
      mae_bon->serie := (narea)->serie
      mae_bon->numero := (narea)->numero
      mae_bon->importe := (narea)->importe
      mae_bon->(ndbunlock())
      mae_bon->(dbcommit())
      skip
   endDo
endif
Select (nArea)
nUse()
fErase(tmp)
fErase(tmpntx)
Restore Screen From Scr
Return

///
Function BusBono()
Local scr:= saveScreen(),cSerie:= " ",nNumero:= 0

if !n_Login()
   Return
endif
if !Autorizado("SUPER")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
while .t.
   nRecu(5,5,20,70)
   @ 6,6 Say "Serie:" get cSerie Picture "!"
   @ 7,6 Say "N£mero:" get nNumero Picture "9999999999"
   Read
   if lastkey()!=K_ENTER
      exit
   endif
   StartPrn(,1)
   h:= 1
   mae_bon->(dbSetOrder(2))
   mae_bon->(dbSeek(cSerie+Str(nNumero,10),.f.))
   while mae_bon->(!Eof() .and. Serie==cSerie .and. Numero==nNumero)
      if h==1 .or. prow()>60
         ? nNegrita(Empresa)
         ? "Informe de ingreso de bonos              Hoja N§",str(h,3)
         ? "   N£mero      Importe   Fecha  Caja N§ Usr.  Cajero"
         h++
      endif
      ? mae_bon->serie,mae_bon->numero,mae_bon->importe
      arqbono->(cmpreturn(str(mae_bon->nint),,2,.f.))
      ?? "",arqbono->fecha,arqbono->caja,arqbono->userid,n_whoami(arqbono->userid)
      mae_bon->(dbskip())
   endDo
   Eject
   EndPrn()
enddo
Restore Screen From Scr
Return

/*
Function AsientoRec(xRec,xfec)
Local nSuc
Local dFecha
Local cNota
Local nEfec
Local nDola or
Local nCecor
Local aCheq
Local nBanco
Local nImpCuota
Local nPunit
Local nGastos
Local nDescu
Local lExen
Local nIvaProv
Local nIntGanado
Local vIntCta
OpenCaja()
nSuc:= val(substr(xRec,2,1))
dFecha:= xfec
aCheq:= {}
nDolar:= 0
nCecor:= 0
nBanco:= 0
nEfec:= 0
nImpCuota:= 0
nPunit:= 0
nGastos:= 0
nDescu:= 0
lExen:= .f.
nIvaProv:= 0
nIntGanado:= 0
vIntCta:= 0
impupago->(dbSetOrder(2))
impupago->(dbSeek(dtos(xfec)+xRec,.f.)) //ordenado por fecha+recibo

while impupago->(!eof() .and. FECHA==xfec  .and. RECIBO==xRec)
   cNota:= "REC:"+AllTrim(xrec)+" CRED:"+impupago->(codop+'-'+allTrim(str(nrocred)))
   xCodOp:= impupago->codop
   xNroCred:= impupago->nrocred
   While impupago->(!Eof() .and. FECHA==xfec  .and. RECIBO==xRec .and. CODOP==xCodOp .and. NROCRED==xNroCred)
      xCuota:= impupago->cuota
      mae_Cred->(cmpreturn(impupago->(codop+str(nrocred)),,3,.f.))
      xVtoCuota:= VencimCuot(impupago->cuota)
      While impupago->(!Eof() .and. FECHA==xfec  .and. RECIBO==xRec .and. CODOP==xCodOp .and. NROCRED==xNroCred .and. CUOTA==xCuota)
         nEfec+=       impupago->(capital+interes+punitorios+gastosrec-descuentos)
         nImpCuota+=   impupago->(capital+interes)
         nPunit+=      impupago->punitorios
         nGastos+=     impupago->gastosrec
         nDescu+=      impupago->descuentos
         vIntCta+=     impupago->interes
         if xRec="B3"            //es de legales ver si la cuota fue devengada o no en el sistema
            //activo. es decir si la cuota vencio antes o despues del pase
            //a legales.
            //si vencio antes se supone que ya se devengo por asiento de
            //devengamiento del sistema activo
            //si vencio despues del pase tengo que devengarla
            caj_cred->(cmpreturn(impupago->(codop+str(nrocred)),,1,.f.))
            if caj_cred->fecha <= xVtoCuota
               nIntGanado+=  impupago->interes/1.21
               nIvaProv+=    impupago->interes/1.21*.21
            endif
         else
            if xFec <= xVtoCuota
               //si es una cuota a vencer
               //
               nIntGanado+=  impupago->interes/1.21
               nIvaProv+=    impupago->interes/1.21*.21
            endif
         endif
         impupago->(dbSkip())
      EndDo
   EndDo
   AsientoCobranza(nSuc,dFecha,cNota,nEfec,nDolar,nCecor,aCheq,nImpCuota,nPunit,nGastos,nDescu,lExen,nIvaProv,nIntGanado,vIntCta)
EndDo
CloseCaja()
Return
*/
