#include "print.ch"
carred(.f.)
listsald()
Return

Function Info(dmes,dano,xfec1,xfec2,dCierreAct,dCierreAnt,dVencAnt,dmes2,dano2)
local rta:= {}
xsaldant:= 0
xcompmens:= 0
xintereses:= 0
xpagos:= 0
xdescu:= 0
xcomppry:= 0
xotros:= 0
liquida->(dbSeek(str(tarjetas->titular)+Str(dano,4)+Str(dmes,2),.f.))
//esta es la base
   rta:= {liquida->SALD_ANT,;
          liquida->COMPRAS,;
          liquida->SELLADOS,;
          liquida->(INTERESES+INTERESCOB),;
          liquida->EXCESO,;
          liquida->GASTOS,;
          liquida->AJUSTE,;
          liquida->PAGOS,;
          liquida->DESCUENTOS,;
          liquida->SALD_ACT}
//agrego lo que viene ocurriendo con las compras
   xcompentr:= 0
   xcompfut := 0
   xpcompentr:= 0
   xpcompfut := 0
   Cupones->(dbSetOrder(2))
   Cup_Item->(ordSetFocus(3))
   if Cup_Item->(dbSeek(Str(tarjetas->titular)+Str(dano2,4)+Str(dmes2,2),.t.))
      while Cup_Item->(!Eof() .and. titular==tarjetas->titular)
          xMes:= Cup_Item->mes
          xAno:= Cup_Item->Ano
          contCup:= totImp:= 0
          while Cup_Item->(!Eof() .and. titular==tarjetas->titular .and. mes==xMes .and. ano==xAno)
              cupones->(dbSeek(cup_Item->nrocupon,.f.))
              if cupones->fecalt <= xfec2
                 if rangos(cupones->fecalt,xfec1,xfec2)
                    if xmes==dmes2 .and. xano==dano2
                       xpcompentr+= cupones->ImpCuota
                    else
                       xpcompfut+= cupones->ImpCuota
                    endif
                 else
                    if xmes==dmes2 .and. xano==dano2
                       xcompentr+= cupones->ImpCuota
                    else
                       xcompfut+= cupones->ImpCuota
                    endif
                 endif
              endif
              cup_Item->(dbSkip())
          endDo
      endDo
   endif
   Cup_Item->(ordSetFocus(1))
   aAdd(rta,xcompentr)
   aAdd(rta,xcompfut)
   aAdd(rta,xpcompentr)
   aAdd(rta,xpcompfut)
//agrego lo que viene ocurriendo con la cuenta corriente
   apCta:= afill(Array(15),0)
   axCta:= afill(Array(15),0)
   cta_tarj->(dbSetOrder(1))
   cta_tarj->(dbseek(str(tarjetas->titular)+dtos(dcierreant),.t.))
   while cta_tarj->(!Eof() .and. titular==tarjetas->titular .and. fecmov<=xfec2)
      if cta_tarj->fecmov<xfec1
         apCta[cta_tarj->codint]+= cta_Tarj->(debe-haber)
      else
         axCta[cta_tarj->codint]+= cta_Tarj->(debe-haber)
      endif
      cta_tarj->(dbSkip())
   enddo
   aAdd(rta,apCta)
   aAdd(rta,axCta)
Return rta

********************************
* Listado de Saldos de Tarjetas
********************************
Procedure listsald()
local pan1
local xfec2
local xfec1
local pmodo
save screen to pan1
if dow(date())==2 //esto es para que el lunes aparezca el sabado y no el domingo
   xfec2:= date()-2
else
   xfec2:= date()-1
endif
xfec1:= xfec2
pmodo:= " "
nrecu(4,10,11,70)
@ 5,12 say " LISTADO DE SALDOS DE TARJETAS"
@ 7,12 Say "Fecha desde.:" Get xfec1 Valid !Empty(xfec1)
@ 8,12 Say "Fecha tope..:" Get xfec2  Valid xfec2>=xfec1
@ 9,12 Say "[I]mpresora/[P]antalla:" Get pmodo Valid pmodo$"IP" Picture "!"
Read
if lastkey()<>27
   tSald_Ant:= 0
   tCOMPRAS:= 0
   tSELLADOS:= 0
   tINTERESES:= 0
   tEXCESO:= 0
   tGASTOS:= 0
   tAJUSTE:= 0
   tPAGOS:= 0
   tDESCUENTOS:= 0
   tSALD_ACT:= 0
   tCOMPENTR:= 0
   tCOMPFUTU:= 0
   pCOMPENTR:= 0
   pCOMPFUTU:= 0

   mPAGO:= 0
   mSELLADO:= 0
   mEXCESO:= 0
   mINTLIQ:= 0
   mINTCOB:= 0
   mDEBAUT:= 0
   mGASTOS:= 0
   mGASREC:= 0
   mPASEEF:= 0
   mDESCUE:= 0
   mAJUSTE:= 0

   pPAGO:= 0
   pSELLADO:= 0
   pEXCESO:= 0
   pINTLIQ:= 0
   pINTCOB:= 0
   pDEBAUT:= 0
   pGASTOS:= 0
   pGASREC:= 0
   pPASEEF:= 0
   pDESCUE:= 0
   pAJUSTE:= 0

   cierres->(dbSetOrder(2))
   cierres->(dbSeek(xfec1,.t.))

   dmes:= cierres->mes
   dano:= cierres->ano

   cierres->(dbSkip(1))

   dmes2:= cierres->mes
   dano2:= cierres->ano

   cierres->(cmpReturn(str(dano,4)+str(dmes,2),,1,.f.))
   dCierreAct:= cierres->fecCierre+1
   cierres->(dbSkip(-1))
   if !cierres->(bof())
      dCierreAnt:= cierres->fecCierre+1
      dVencAnt:= cierres->fecVenc
      cierres->(dbSkip())
   else
      dCierreAnt:= ctod('')
      dVencAnt:= ctod('')
   endif

   liquida->(dbsetorder(2))

   select tarjetas
   set order to 1
   go top
   conhoj=0
   sss:= second()
   xajt:= .f.
   totrec:= lastrec()
   conrec:= 0
   do while !eof()
      @ 22,30 Say "Restan "+Str(((second()-sss)*(totrec-conrec))/60,10,0)+" Minutos."
      sss:= second()
      conrec++
      @ 20,05 Say PadR(Replicate('°',70/totrec*conrec),70,'²') Color "W+"
      if titular==dni
         xxtit:= titular
         xajt:= En_ajt(titular,nil,ntarj)
         if xajt
            if caj_tarj->fecha >= dCierreAnt
               xajt:= .f.
            endif
         endif

         if !xajt
            //activa

            ainfo:= Info(dmes,dano,xfec1,xfec2,dCierreAct,dCierreAnt,dVencAnt,dmes2,dano2)

            tSald_Ant+=  aInfo[1]
            tCOMPRAS+=   aInfo[2]
            tSELLADOS+=  aInfo[3]
            tINTERESES+= aInfo[4]
            tEXCESO+=    aInfo[5]
            tGASTOS+=    aInfo[6]
            tAJUSTE+=    aInfo[7]
            tPAGOS+=     aInfo[8]
            tDESCUENTOS+=aInfo[9]
            tSALD_ACT+=  aInfo[10]
            tCOMPENTR+=  aInfo[11]
            tCOMPFUTU+=  aInfo[12]
            pCOMPENTR+=  aInfo[13]
            pCOMPFUTU+=  aInfo[14]

            mPAGO+=      aInfo[15,2]
            mSELLADO+=   aInfo[15,3]
            mEXCESO+=    aInfo[15,4]
            mINTLIQ+=    aInfo[15,5]
            mINTCOB+=    aInfo[15,6]
            mDEBAUT+=    aInfo[15,7]
            mGASTOS+=    aInfo[15,8]
            mGASREC+=    aInfo[15,10]
            mPASEEF+=    aInfo[15,11]
            mDESCUE+=    aInfo[15,12]
            mAJUSTE+=    aInfo[15,13]

            pPAGO+=      aInfo[16,2]
            pSELLADO+=   aInfo[16,3]
            pEXCESO+=    aInfo[16,4]
            pINTLIQ+=    aInfo[16,5]
            pINTCOB+=    aInfo[16,6]
            pDEBAUT+=    aInfo[16,7]
            pGASTOS+=    aInfo[16,8]
            pGASREC+=    aInfo[16,10]
            pPASEEF+=    aInfo[16,11]
            pDESCUE+=    aInfo[16,12]
            pAJUSTE+=    aInfo[16,13]

         endif
      endif
      work()
      skip
   enddo


   startprn(pmodo=="P",1)

   tit_saltarj(xfec1,xfec2)

   ? "RESUMENES ANTERIORES"
   ?
   ? "SALDO ANTERIOR:",Str(tSald_Ant,12,2)
   ? "COMPRAS ......:",Str(tCOMPRAS,12,2)
   ? "SELLADOS .....:",Str(tSELLADOS,12,2)
   ? "INTERESES ....:",Str(tINTERESES,12,2)
   ? "EXCESO .......:",Str(tEXCESO,12,2)
   ? "GASTOS .......:",Str(tGASTOS,12,2)
   ? "AJUSTES ......:",Str(tAJUSTE,12,2)
   ? "PAGOS ........:",Str(-tPAGOS,12,2)
   ? "DESCUENTOS ...:",Str(-tDESCUENTOS,12,2)
   ? "SALDO ........:",Str(tSALD_ACT,12,2)
   ?
   ? "RESUMEN ACTUAL"
   ?
   ? "                ","ACUM.MENSUAL","    DIA(S)  ","   TOTAL    "
   ? "COMPRAS DEL MES:",Str(tCOMPENTR,12,2),Str(pCOMPENTR,12,2),Str(tCOMPENTR+pCOMPENTR,12,2)
   ? "COMPRAS FUTURAS:",Str(tCOMPFUTU,12,2),Str(pCOMPFUTU,12,2),Str(tCOMPFUTU+pCOMPFUTU,12,2)
   ? "PAGOS .........:",Str(mPAGO,12,2)   ,Str(pPAGO,12,2)     ,Str(mPAGO+pPAGO,12,2)
   ? "SELLADOS ......:",Str(mSELLADO,12,2),Str(pSELLADO,12,2)  ,Str(mSELLADO+pSELLADO,12,2)
   ? "EXCESOS .......:",Str(mEXCESO,12,2) ,Str(pEXCESO,12,2)   ,Str(mEXCESO+pEXCESO,12,2)
   ? "INTERES.LIQUIDA:",Str(mINTLIQ,12,2) ,Str(pINTLIQ,12,2)   ,Str(mINTLIQ+pINTLIQ,12,2)
   ? "INTERES.COBRAD.:",Str(mINTCOB,12,2) ,Str(pINTCOB,12,2)   ,Str(mINTCOB+pINTCOB,12,2)
   ? "DEBITOS AUTOMAT:",Str(mDEBAUT,12,2) ,Str(pDEBAUT,12,2)   ,Str(mDEBAUT+pDEBAUT,12,2)
   ? "GASTOS ........:",Str(mGASTOS,12,2) ,Str(pGASTOS,12,2)   ,Str(mGASTOS+pGASTOS,12,2)
   ? "GASTOS RECUPERA:",Str(mGASREC,12,2) ,Str(pGASREC,12,2)   ,Str(mGASREC+pGASREC,12,2)
   ? "PASES A LEGALES:",Str(mPASEEF,12,2) ,Str(pPASEEF,12,2)   ,Str(mPASEEF+pPASEEF,12,2)
   ? "DESCUENTOS ....:",Str(mDESCUE,12,2) ,Str(pDESCUE,12,2)   ,Str(mDESCUE+pDESCUE,12,2)
   ? "AJUSTES .......:",Str(mAJUSTE,12,2) ,Str(pAJUSTE,12,2)   ,Str(mAJUSTE+pAJUSTE,12,2)
   ?
   ? "SALDO ..........",Str(tSALD_ACT+(tCOMPENTR+pCOMPENTR)+(tCOMPFUTU+pCOMPFUTU)-(mPAGO+pPAGO)+(mSELLADO+pSELLADO);
                          +(mEXCESO+pEXCESO)+(mINTLIQ+pINTLIQ)+(mINTCOB+pINTCOB)+(mDEBAUT+pDEBAUT)+(mGASTOS+pGASTOS);
                          -(mGASREC+pGASREC)-(mPASEEF+pPASEEF)-(mDESCUE+pDESCUE)+(mAJUSTE+pAJUSTE),12,2)
   Eject
   endprn()
endif
restore screen from pan1
Return

procedure tit_saltarj(xfec1,xfec2)
conhoj=conhoj+1
? nexpande(" SALDOS DE TARJETAS "+DTOC(xfec1)+" "+DTOC(xfec2))
? nnegrita(empresa)+"                                                     HOJA: "+str(conhoj,3)
? nNegrita("Fecha de emisi¢n: "+dtoc(date()))
? Replicate('Ä',80)
return
