#include "inkey.ch"
#include "print.ch"
//#include "dbfntxax.ch"
Procedure main()
__ultdni:= 0
cls
//ax_setrdd("DBFNTXAX")

_sourcedbf:= '/datos'
if !empty(getenv('SDBF'))
    _sourcedbf:= alltrim(getenv('SDBF'))
endif

carred(.f.)
nUse("demanda",{},.t.,.t.,"DBFNTX")
pLaser:= "\\NRG\LASER\"+upper(alltrim(netname()))+".PRN" //"LPT7"
prnDef(pLaser)
carga()
close data
return

Procedure carga()
Local scr:= SaveScreen()
Local xdni:= 0
Local aRegistro:= {}
SetKey(K_F5,{|| abm_tasas()})
SetKey(K_F6,{|| abm_info()})
SetKey(K_F7,{|| consu_info()})
SetKey(K_F8,{|| transfer()})
SetKey(K_F9,{|| ntransfer()})
While .t.
   SetPos(0,0)
Text
 ÚÄÄÄÄÄÄÄÄ´ F5 Tasas  F6 Carga Informe  F7 Consulta Informe  F8 Transferir ÃÄ¿
 ³DOC:          SOLIC.:                                                      ³
 ³DOM:                                                                       ³
 ³LOC:                                          COD.POST:                    ³
 ³EMP:                                                                       ³
 ³DOM:                                                                       ³
 ³DOC:          GARAN.:                                                      ³
 ³DOM:                                                                       ³
 ÃÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ´
 ³   CREDITO:                                   DILIG.EMB.:                  ³
 ³     DEUDA:                              EMBARGO HABERES:                  ³
 ³    PAGARE:                                 FS.COMPARECE:                  ³
 ³VTO.PAGARE:                                 FS.CERTIFICA:                  ³
 ³   EMBARGO:                                    SENTENCIA:                  ³
 ³   JUZGADO:                                     1§ CORTE:                  ³
 ³1§ DECRETO:                                     2§ CORTE:                  ³
 ³      JUEZ:                                   HONORARIOS:                  ³
 ³SECRETARIA:                                   CAJA ABOG.:                  ³
 ³DOM.TRIBU.:                                   TASA JUST.:                  ³
 ³INT.COSTAS:                                      UJIERES:                  ³
 ³FS.FIANZA.:                                       ART.99:                  ³
 ³FECHA EXP.:                                CALCULOS BCRA:                  ³
 ³ N§ EXPED.:                                                                ³
 ÀÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÙ
EndText
   @ 2,7 get xdni Picture "99999999" Valid AyuCli(@xdni) .and. demanda->(cmpreturn(xdni,,2,.f.))
   Read
   if lastkey()==27
      exit
   endif
   __ultdni:= xdni
   aRec:= {}
   aStr:= {}
   select demanda
   dbSetOrder(2)
   dbSeek(xdni,.f.)
   while !Eof() .and. documento==xdni
      aAdd(aRec,Recno())
      aAdd(aStr,CODOP+STR(NROCRED))
      dbSkip()
   enddo
   if len(aRec)==1
      dbGoTo(aRec[1])
   else
      xop:= confirm("Credito:",aStr,5,5,"M")
      if xop==0
         Loop
      endif
      dbGoTo(aRec[xop])
   endif

   vDEUDOR     := DEUDOR
   vDOMICILIO  := DOMICILIO
   vLOCALIDAD  := LOCALIDAD
   vCODPOST    := CODPOST
   vEMPRESA    := EMPRESA
   vDOMIEMP    := DOMIEMP
   vGARANTE    := GARANTE
   vGAR_DOMIC  := GAR_DOMIC
   vDVTOPAGARE := DVTOPAGARE
   vMEMBARGO   := MEMBARGO
   vJUZGADO    := JUZGADO
   vDFPD       := DFPD
   vJUEZ       := JUEZ
   vSECRETARIA := SECRETARIA
   vDOMITRIBU  := DOMITRIBU
   vINTCOSTAS  := INTCOSTAS
   vFOJAFIANZA := FOJAFIANZA
   vDILI_EMB   := DILI_EMB
   vDESH       := DESH
   vFOJACOMP   := FOJACOMP
   vFOJACERTEX := FOJACERTEX
   vTASAINTER  := TASAINTER
   vTASAINT2   := TASAINT2
   vFECHAT2    := FECHAT2
   vTASAINT3   := TASAINT3
   vFECHAT3    := FECHAT3
   vHONORARIOS := HONORARIOS
   vFEC_SENT   := FEC_SENT
   vCAJA_ABO   := CAJA_ABO
   vTASA_JUST  := TASA_JUST
   vUJIERES    := UJIERES
   vART99      := ART99
   vSUBTOT1    := SUBTOT1
   vTASABCRA1  := TASABCRA1
   vTASABCRA2  := TASABCRA2
   vPORCBCRA   := PORCBCRA
   vMESESINT   := MESESINT
   v2MESESINT  := MESESINT2
   v3MESESINT  := MESESINT3
   vPORCINT    := PORCINT
   vSUBTOT2    := SUBTOT2
   vTOTGEN     := TOTGEN
   vLTOTGEN    := LTOTGEN
   vTOTGEND    := TOTGEND
   vLTOTGEND   := LTOTGEND
   vCALCULA    := "N"
   vFEC_EXP    := FEC_EXP
   vNRO_EXP    := NRO_EXP

   @ 02,24 GET vDEUDOR      Picture "@!"
   @ 03,07 GET vDOMICILIO   Picture "@!"
   @ 04,07 GET vLOCALIDAD   Picture "@!"
   @ 04,58 GET vCODPOST
   @ 05,07 GET vEMPRESA     Picture "@!"
   @ 06,07 GET vDOMIEMP     Picture "@!"
   @ 07,07 Say GAR_DOCUM
   @ 07,24 GET vGARANTE when GAR_DOCUM > 0 Picture "@!"
   @ 08,07 GET vGAR_DOMIC when GAR_DOCUM > 0 Picture "@!"
   @ 10,14 Say CODOP+"/"+str(NROCRED)
   @ 11,14 Say DEUDAINI
   @ 12,14 Say MPAGARE
   @ 13,14 Get vDVTOPAGARE
   @ 14,14 Get vMEMBARGO
   @ 15,14 Get vJUZGADO Picture "@!"
   @ 16,14 Get vDFPD
   @ 17,14 Get vJUEZ       Picture "@!@S25"
   @ 18,14 Get vSECRETARIA Picture "@!@S25"
   @ 19,14 Get vDOMITRIBU  Picture "@!@S25"
   @ 20,14 Get vINTCOSTAS
   @ 21,14 Get vFOJAFIANZA
   @ 22,14 Get vFEC_EXP
   @ 23,14 Get vNRO_EXP
   @ 10,60 Get vDILI_EMB
   @ 11,60 Get vDESH
   @ 12,60 Get vFOJACOMP
   @ 13,60 Get vFOJACERTEX
   @ 14,60 Get vFEC_SENT
   @ 14,70 Get vTASAINTER Picture "99999.99" when !empty(vFec_Sent)
   @ 15,60 Get vFECHAT2
   @ 15,70 Get vTASAINT2  Picture "99999.99" when !empty(vFechaT2)
   @ 16,60 Get vFECHAT3
   @ 16,70 Get vTASAINT3  Picture "99999.99" when !empty(vFechaT3)
   @ 17,60 Get vHONORARIOS
   @ 18,60 Get vCAJA_ABO
   @ 19,60 Get vTASA_JUST
   @ 20,60 Get vUJIERES
   @ 21,60 Get vART99
   @ 22,60 Get vCALCULA Picture "!" valid vCALCULA$"SN"
   Read
   if lastkey()==27
      Loop
   endif
   if confirm("Confirma Datos",{"Si","No"})==1
      if aScan(aRegistro,demanda->(recno())) == 0
         aAdd(aRegistro,demanda->(recno()))
      endif
      demanda->(nrlock())
      demanda->DEUDOR     := vDEUDOR
      demanda->DOMICILIO  := vDOMICILIO
      demanda->LOCALIDAD  := vLOCALIDAD
      demanda->CODPOST    := vCODPOST
      demanda->EMPRESA    := vEMPRESA
      demanda->DOMIEMP    := vDOMIEMP
      demanda->GARANTE    := vGARANTE
      demanda->GAR_DOMIC  := vGAR_DOMIC
      demanda->DVTOPAGARE  := vDVTOPAGARE
      demanda->VTOPAGARE  := Str(Day(vDVTOPAGARE),2)+' de '+AllTrim(tMes(Month(vDVTOPAGARE)))+' de '+Str(year(vDVTOPAGARE),4)+'.'
      demanda->MEMBARGO   := vMEMBARGO
      sEmbargo:= ""
      GetNumLet(vMEmbargo,2,110,0,0,"",@sEmbargo,"","","PESOS ")
      sEmbargo:= upper(AllTrim(sEmbargo)+" ($"+AllTrim(Str(vMEmbargo,10,2))+")")
      demanda->EMBARGO   := sEMBARGO
      demanda->JUZGADO   := vJUZGADO
      demanda->FEC_EXP   := vFEC_EXP
      demanda->NRO_EXP   := vNRO_EXP
      demanda->DFPD  := vDFPD
      demanda->FPD   := Str(Day(vDFPD),2)+' de '+AllTrim(tMes(Month(vDFPD)))+' de '+Str(year(vDFPD),4)+'.'
      demanda->JUEZ  := vJuez
      demanda->SECRETARIA:= vSecretaria
      demanda->DOMITRIBU:= vDOMITRIBU
      demanda->INTCOSTAS  := vINTCOSTAS
      demanda->FOJAFIANZA := vFOJAFIANZA
      demanda->DILI_EMB   := vDILI_EMB
      demanda->DESH  := vDESH
      demanda->ESH   := Str(Day(vDESH),2)+' de '+AllTrim(tMes(Month(vDESH)))+' de '+Str(year(vDESH),4)+'.'
      demanda->FOJACOMP   := vFOJACOMP
      demanda->FOJACERTEX := vFOJACERTEX
      demanda->TASAINTER  := vTASAINTER
      demanda->TASAINT2   := vTASAINT2
      demanda->FECHAT2    := vFECHAT2
      demanda->TASAINT3   := vTASAINT3
      demanda->FECHAT3    := vFECHAT3
      demanda->HONORARIOS := vHONORARIOS
      sHonorarios:= ""
      GetNumLet(vHonorarios,2,110,0,0,"",@sHonorarios,"","","PESOS ")
      demanda->LHONORARIO := sHonorarios
      demanda->FEC_SENT   := vFEC_SENT
      demanda->CAJA_ABO   := vCAJA_ABO
      demanda->TASA_JUST  := vTASA_JUST
      demanda->UJIERES    := vUJIERES
      demanda->ART99      := vART99
      demanda->SUBTOT1    := vCAJA_ABO+vTASA_JUST+vUJIERES
      demanda->SUBTOT3    := vHONORARIOS
      if val(vjuzgado)<>47
         demanda->SUBTOT3    := demanda->SUBTOT3 + vART99
      endif
      if vCalcula$"S"
         lDolar:= Confirm("En Dolares",{"Si","No"})==1
         lConTP:= Confirm("Con Tasa Pasiva",{"Si","No"})==1
         lConCer:= Confirm("Con CER",{"Si","No"})==1
         lConCVS:= Confirm("Con CVS",{"Si","No"})==1
         lConIVA:= Confirm("Con IVA",{"Si","No"})==1
         if lConIVA
            demanda->IVACOSTAS:= (vCAJA_ABO+vTASA_JUST+vUJIERES)*nII()
            demanda->SUBTOT1  := demanda->SUBTOT1+demanda->IVACOSTAS
         else
            demanda->IVACOSTAS:= 0
         endif
         cargatasa:= .f.
         scraux:= saveScreen()
         if lConTP
            if tasabcra->(dbSeek( vDVTOPAGARE-1 , .f. ))
               xtasa1 := tasabcra->importe
            else
               nRecu(4,4,7,70)
               xtasa1:= 0
               @ 5,5 Say "Tasa BCRA del dia "+dtoc(vDVTOPAGARE-1)+":" Get xtasa1 Picture "99999.9999" valid xtasa1 > 0
               cargatasa:= .t.
            endif
            if tasabcra->(dbSeek( date() , .f. ))
               xtasa2 := tasabcra->importe
            else
               if !cargatasa
                  nRecu(5,4,7,70)
               endif
               xtasa2:= 0
               @ 6,5 Say "Tasa BCRA del dia "+dtoc(date())+":" Get xtasa2 Picture "99999.9999" valid xtasa2 > 0
               cargatasa:= .t.
            endif
            if cargatasa
               read
               restore Screen From scrAux
               if lastkey()<>27
                  if !tasabcra->(dbSeek( vDVTOPAGARE-1 , .f. ))
                     tasabcra->(ndbAppend())
                     tasabcra->fecha  := vDVTOPAGARE-1
                     tasabcra->importe:= xtasa1
                     tasabcra->(dbunlock())
                     tasabcra->(dbCommit())
                  endif
                  if !tasabcra->(dbSeek( date() , .f. ))
                     tasabcra->(ndbAppend())
                     tasabcra->fecha  := date()
                     tasabcra->importe:= xtasa2
                     tasabcra->(dbunlock())
                     tasabcra->(dbCommit())
                  endif
               endif
            endif
         else
            xtasa1:= xtasa2:= 0
         endif
         if lConCer
            //calcular con cer

            auxcer:= 1+getcer(date())
            demanda->CER     := (demanda->DEUDAINI * auxcer) - (demanda->DEUDAINI)
            demanda->COEFCER := auxcer

         else
            demanda->CER := 0
            demanda->COEFCER := 0

         endif
         if lConCvs
            //calcular con cer

            auxcer:= 1+getcvs(date())
            demanda->CVS     := (demanda->DEUDAINI * auxcer) - (demanda->DEUDAINI)
            demanda->COEFCVS := auxcer
         else
            demanda->CVS     := 0
            demanda->COEFCVS := 0

         endif

         demanda->TASABCRA1  := xtasa1
         demanda->TASABCRA2  := xtasa2
         demanda->PORCBCRA   := (((demanda->tasabcra2+100)/(demanda->tasabcra1+100))-1)*100
         demanda->FECCALC    := date()
         demanda->INTTPBCRA  := demanda->DEUDAINI * (demanda->PORCBCRA/100)


         if !empty(vFechaT3)

            vMESESINT:= 0
            fauxi:= fstDay(vDVTOPAGARE)
            While fauxi<fstDay(vFechaT2)
               vMESESINT++
               fauxi:= IncMonth(fauxi,1)
            endDo
            v2MESESINT:= 0
            While fauxi<fstDay(vFechaT3)
               v2MESESINT++
               fauxi:= IncMonth(fauxi,1)
            endDo
            v3MESESINT:= 0
            While fauxi<fstDay(date())
               v3MESESINT++
               fauxi:= IncMonth(fauxi,1)
            endDo
         else
            if !empty(vFechaT2)

               vMESESINT:= 0
               fauxi:= fstDay(vDVTOPAGARE)
               While fauxi<fstDay(vFechaT2)
                  vMESESINT++
                  fauxi:= IncMonth(fauxi,1)
               endDo
               v2MESESINT:= 0
               While fauxi<fstDay(date())
                  v2MESESINT++
                  fauxi:= IncMonth(fauxi,1)
               endDo

            else
               v3MESESINT:= 0
               v2MESESINT:= 0
               vMESESINT:= 0
               fauxi:= fstDay(vDVTOPAGARE)
               While fauxi<fstDay(date())
                  vMESESINT++
                  fauxi:= IncMonth(fauxi,1)
               endDo
            endif
         endif

         demanda->MESESINT   := vMESESINT
         demanda->MESESINT2  := v2MESESINT
         demanda->MESESINT3  := v3MESESINT
         demanda->PORCINT    := vTASAINTER*vMESESINT
         demanda->PORCINT2   := vTASAINT2*v2MESESINT
         demanda->PORCINT3   := vTASAINT3*v3MESESINT
         demanda->INTPUNIT   := demanda->DEUDAINI * (demanda->PORCINT/100)
         demanda->INTPUNIT2  := demanda->DEUDAINI * (demanda->PORCINT2/100)
         demanda->INTPUNIT3  := demanda->DEUDAINI * (demanda->PORCINT3/100)

         if lConIVA
            demanda->IVAPUNIT:= (demanda->INTPUNIT + demanda->INTPUNIT2 + demanda->INTPUNIT3) * nII()
         else
            demanda->IVAPUNIT:= 0
         endif

         demanda->SUBTOT2    := demanda->(DEUDAINI + INTPUNIT + INTPUNIT2 + INTPUNIT3 + IVAPUNIT + INTTPBCRA + CER + CVS)
         if val(vjuzgado)==47
            demanda->SUBTOT2    := demanda->SUBTOT2 + vart99
         endif

         if ldolar
            demanda->TOTGEND    := demanda->(SUBTOT2)

            sTOTGEND:= ""
            GetNumLet(demanda->TOTGEND,2,110,0,0,"",@sTOTGEND,"","","DOLARES ESTADOUNIDENES ")
            sTOTGEND:= upper(AllTrim(sTOTGEND)+" (U$S"+AllTrim(Str(demanda->TOTGEND,10,2))+")")
            demanda->LTOTGEND    := sTOTGEND

            demanda->TOTGEN     := demanda->(SUBTOT1+SUBTOT3)

            sTOTGEN:= ""
            GetNumLet(demanda->TOTGEN,2,110,0,0,"",@sTOTGEN,"","","PESOS ")
            sTOTGEN:= upper(AllTrim(sTOTGEN)+" ($"+AllTrim(Str(demanda->TOTGEN,10,2))+")")
            demanda->LTOTGEN    := sTOTGEN
         else
            demanda->TOTGEN     := demanda->(SUBTOT1+SUBTOT2+SUBTOT3)

            sTOTGEN:= ""
            GetNumLet(demanda->TOTGEN,2,110,0,0,"",@sTOTGEN,"","","PESOS ")
            sTOTGEN:= upper(AllTrim(sTOTGEN)+" ($"+AllTrim(Str(demanda->TOTGEN,10,2))+")")
            demanda->LTOTGEN    := sTOTGEN
         endif
      endif
      demanda->(dbunlock())
      demanda->(dbCommit())
   endif
EndDo
if len(aRegistro)>0
   Select Demanda
   dbGoTop()
   Copy To f:\sistema\abogado\demanda.dbf For aScan(aRegistro,demanda->(recno())) > 0
   Error("Archivo Copiado")
endif
Restore Screen From Scr
Return

Procedure ABM_Tasas()
Local aDatos:= {}, aIndices:= {}
Local GetList:= {}

aAdd(aDatos,{"FECHA"       ,"M","FECHA"  ,""             ,".T.",".T.",Nil   })
aAdd(aDatos,{"IMPORTE"     ,"M","IMPORTE","99999999.9999",".T.",".T.",Nil   })

aAdd(aIndices,{"FECHA:",1,'',.t.,.t.})

tasabcra->(abmTabla(,,,,aDatos,2,,aIndices))

Return

Procedure ABM_Info()
local getlist:= {}
local scr:= saveScreen()
local xdni:= 0
local xcodint:= Space(5)
local xobs1:= space(50)
local xobs2:= space(50)
local xobs3:= space(50)
local xobs4:= space(50)
local xobs5:= space(50)
local xobs6:= space(50)
local xobs7:= space(50)
local xobs8:= space(50)
local xmonto:= 0
local xfecha:= date()
local xhora:= "     "
xdni:= __ultdni
While .t.
   nRecu(3,5,20,70)
   @ 4,6 say "FECHA:" get xfecha
   @ 5,6 say "HORA:" get xhora Picture "99:99" valid empty(xhora) .or. rangos(val(left(xhora,2)),0,23) .and. rangos(val(right(xhora,2)),0,59)
   @ 6,6 say "DNI:" get xdni Picture "99999999" Valid AyuCli(@xdni) .and. demanda->(cmpreturn(xdni,,2,.f.))
   @ 7,6 say "COD.TEMA:" get xcodint Picture "@!" Valid AyuCA(xCodInt)
   @ 8,6 say "OBS.:" get xobs1 Picture "@!"
   @ 9,12 get xobs2 Picture "@!"
   @10,12 get xobs3 Picture "@!"
   @11,12 get xobs4 Picture "@!"
   @12,12 get xobs5 Picture "@!"
   @13,12 get xobs6 Picture "@!"
   @14,12 get xobs7 Picture "@!"
   @15,12 get xobs8 Picture "@!"
   @16,6 say "IMPORTE:" get xMonto Picture "9999999.99"
   read
   if lastkey()==27
      exit
   endif
   __ultdni:= xdni
   if confirm("grabar datos:",{"Si","No"})==1
      if !empty(xhora)
         xhora:= strzero(val(left(xhora,2)),2)+":"+strzero(val(right(xhora,2)),2)
      endif
      infodem->(ndbappend())
      infodem->dni:= xdni
      infodem->fecha:= xfecha
      infodem->hora := xhora
      infodem->codop:= demanda->codop
      infodem->nrocred:= demanda->nrocred
      infodem->codint:= xcodint
      infodem->obs:= xobs1+xobs2+xobs3+xobs4+xobs5+xobs6+xobs7+xobs8
      infodem->monto:= xmonto
      infodem->(dbunlock())
      infodem->(dbCommitAll())
   endif
enddo
restore Screen From scr

Return

Procedure Consu_Info()
local getlist:= {}
local scr:= saveScreen()
local xdni:= 0
local xobs:= {}
local xlen:= 1
local xi
local infonum:= 0
local aInfo:= {}
local ok3
local xfec1:= xfec2:= date()
xdni:= __ultdni
While .t.
   nRecu(3,5,20,70)
   if confirm("Consulta:",{"Individual","Total"})==1
      @ 6,6 say "DNI:" get xdni Picture "99999999" Valid AyuCli(@xdni) .and. demanda->(cmpreturn(xdni,,2,.f.))
      read
      if lastkey()==27
         exit
      endif
      __ultdni:= xdni
      infodem->(dbSetOrder(1))
      if infodem->(dbSeek(str(xdni,8),.f.))
         startprn(,1)
         infonum:= 0
         ainfo:= {}
         ? "Cliente: "+str(xdni,8)+" - "+mae_cli->nombre
         ? "Credito: "+demanda->(codop+str(nrocred)),"    F3 - Borrar Mensaje"
         while infodem->(!Eof() .and. dni==xdni)
            infonum++
            ? replicate("Ä",80)
            ? str(infonum,3),infodem->fecha,infodem->hora,infodem->codint,cod_act->(cmpReturn(infodem->codint,{|| DESCRIP},1,.f.))
            aAdd(aInfo,infodem->(recno()))
            xobs:= {"","","","","","","",""}
            xobs[1]:= alltrim(substr(infodem->obs,001,50))
            xobs[2]:= alltrim(substr(infodem->obs,051,50))
            xobs[3]:= alltrim(substr(infodem->obs,101,50))
            xobs[4]:= alltrim(substr(infodem->obs,151,50))
            xobs[5]:= alltrim(substr(infodem->obs,201,50))
            xobs[6]:= alltrim(substr(infodem->obs,251,50))
            xobs[7]:= alltrim(substr(infodem->obs,301,50))
            xobs[8]:= alltrim(substr(infodem->obs,351,50))
            xlen:= 0
            for xi:= 1 to 8
               if !empty(xobs[xi])
                  xlen:= xi
               endif
            endfor
            for xi:= 1 to xlen
               ? space(17),xobs[xi]
            endfor
            if infodem->monto<>0
               ? space(17),"Importe: ",infodem->monto
            endif
            infodem->(dbSkip())
         enddo
         eject
         ok3:= setkey(K_F3,{|| bajainfo(aInfo)})
         endprn()
         setkey(K_F3,ok3)
      else
         error("Sin Informes Cargados")
      endif
   else
      @ 6,6 say "Fecha desde:" get xFec1
      @ 7,6 say "      hasta:" get xFec2 valid xFec2>=xFec1
      read
      if lastkey()==27
         exit
      endif
      h:= 1
      infodem->(dbSetOrder(2)) //DTOS(FECHA)+CODINT+CODOP+STR(NROCRED)
      infodem->(dbSeek(dtos(xFec1),.t.))
      startprn(,1)
      while infodem->(!Eof() .and. Fecha<=xFec2)
         tituInfo(xfec1,xfec2,@h)
         xfec:= infodem->fecha
         ? "Fecha:",xFec
         ? replicate("Ä",80)
         while infodem->(!Eof() .and. Fecha==xFec)
            xcodint:= infodem->codint
            tituInfo(xfec1,xfec2,@h)
            ? "Codigo de Informe:",infodem->codint,cod_act->(cmpReturn(infodem->codint,{|| DESCRIP},1,.f.))
            ? replicate("Ä",80)
            while infodem->(!Eof() .and. Fecha==xFec .and. codint==xcodint)
               tituInfo(xfec1,xfec2,@h)
               mae_cli->(cmpreturn(infodem->dni,,1,.f.))
               demanda->(cmpreturn(infodem->dni,,2,.f.))
               ? "Cliente: "+str(infodem->dni,8)+" - "+mae_cli->nombre,demanda->codop,demanda->nrocred
               xobs:= {"","","","","","","",""}
               xobs[1]:= alltrim(substr(infodem->obs,001,50))
               xobs[2]:= alltrim(substr(infodem->obs,051,50))
               xobs[3]:= alltrim(substr(infodem->obs,101,50))
               xobs[4]:= alltrim(substr(infodem->obs,151,50))
               xobs[5]:= alltrim(substr(infodem->obs,201,50))
               xobs[6]:= alltrim(substr(infodem->obs,251,50))
               xobs[7]:= alltrim(substr(infodem->obs,301,50))
               xobs[8]:= alltrim(substr(infodem->obs,351,50))
               xlen:= 0
               for xi:= 1 to 8
                  if !empty(xobs[xi])
                     xlen:= xi
                  endif
               endfor
               for xi:= 1 to xlen
                  ? space(8),xobs[xi]
               endfor
               if infodem->monto<>0
                  ? space(8),"Importe: ",infodem->monto
               endif
               infodem->(dbSkip())
            enddo
            ? replicate("Ä",80)
         enddo
         ? replicate("Ä",80)
      enddo
      eject
      endprn()
   endif
enddo
restore Screen From scr

Return

Procedure tituInfo(xfec1,xfec2,h)
if h==1 .or. prow()>60
   if h>1
      eject
   endif
   ? "Informes de Abogado   Periodo",xfec1,xfec2,"      Hoja:",Str(h++,3)
   ? replicate("Ä",80)
   ? "DNI      CLIENTE                                            CREDITO"
   ? "    /    DETALLE"
   ? replicate("Ä",80)
endif
Return

Procedure bajainfo(aInfo)
local scr:= saveScreen()
local getlist:= {}
local xi:= 0
nRecu(1,1,3,40)
@ 2,2 Say "Borrar Informe:" get xi Picture "999" valid xi>0 .and. xi<=len(aInfo)
read
if lastkey()<>27
   infodem->(dbGoto(aInfo[xi]))
   if !infodem->(deleted())
      if confirm("Confirma baja de informe",{"Si","No"})==1
         infodem->(nrlock())
         infodem->(dbDelete())
         infodem->(dbunlock())
         infodem->(dbCommit())
      endif
   else
      if confirm("Confirma recuperacion del informe",{"Si","No"})==1
         infodem->(nrlock())
         infodem->(dbRecall())
         infodem->(dbunlock())
         infodem->(dbCommit())
      endif
   endif
endif
restore Screen From Scr
return

Function AyuCli(x)
local rta
if Empty(x)
   if Ayuda2("DNI    APELIDO Y NOMBRE(S)","STR(CODIGO)+'³'+NOMBRE",,"MAE_CLI",{{"NOMBRE:",2},{"DNI...:",1}})
      x:= MAE_CLI->CODIGO
      return .t.
   else
      return .f.
   endif
endif
rta:= mae_cli->(cmpReturn(x,,1,.f.))
return rta

Function AyuCA(X)

Local Campos:={'{"CODIGO    ","C¢digo                  ","L",".T.         ","@!"}',;
               '{"DESCRIP   ","Descripcion             ","L",".T.         ","@!"}'}

Local Indices:={'{"C¢digo","COD_ACT1"}',;
                '{"Descr.","COD_ACT2"}'}

Return(!Empty(Ver(Campos,'COD_ACT',Indices,'CODIGO','DESCRIP',X,0,40,10,78,,.T.,.T.)))

Procedure Transfer()
local getlist:= {}
local scr:= saveScreen()
local xcodint:= Space(5)
local xfecha:= date()
Local aRegistro:= {}
local ordant:= demanda->(indexord())
While .t.
   nRecu(3,5,20,70)
   @ 4,6 say "FECHA:" get xfecha
   @ 5,6 say "COD.TEMA:" get xcodint Picture "@!" Valid AyuCA(xCodInt)
   read
   if lastkey()==27
      exit
   endif
   if confirm("transferir datos:",{"Si","No"})==1
      aRegistro:= {}
      demanda->(dbSetOrder(3))
      infodem->(dbsetOrder(2))
      infodem->(dbSeek(dtos(xFecha)+xcodint,.f.))
      while infodem->(!Eof() .and. fecha==xfecha .and. codint==xcodint)
         //buscar demanda
         if demanda->(dbSeek(infodem->(codop+str(nrocred)),.f.))
            if aScan(aRegistro,demanda->(recno())) == 0
               aAdd(aRegistro,demanda->(recno()))
            endif
         endif
         infodem->(dbSkip())
      enddo
      infodem->(dbsetOrder(1))
      if len(aRegistro)>0
         Copy To f:\sistema\abogado\demanda.dbf For aScan(aRegistro,demanda->(recno())) > 0
         Error("Archivo transferido")
      else
         Error("No hay datos para transferir")
      endif
   endif
   exit
enddo
restore Screen From scr
Return

Procedure nTransfer()
local getlist:= {}
local scr:= saveScreen()
local xcodint:= Space(5)
local xfecha:= date()
Local aRegistro:= {}
local ordant:= demanda->(indexord())
While .t.
   if confirm("transferir datos:",{"Si","No"})==1
      aRegistro:= {}
      demanda->(dbSetOrder(3))
      demanda->(dbGoTop())
      while demanda->(!Eof())
         if val(demanda->juzgado)<>47
            if caj_cred->(dbSeek(demanda->(codop+str(nrocred)),.f.))
               if caj_cred->abogado==20 .and. empty(caj_cred->cancela) .and. empty(caj_cred->fec3)
                  if aScan(aRegistro,demanda->(recno())) == 0
                     aAdd(aRegistro,demanda->(recno()))
                  endif
               endif
            endif
         endif
         demanda->(dbSkip())
      enddo
      if len(aRegistro)>0
         Copy To f:\sistema\abogado\demanda.dbf For aScan(aRegistro,demanda->(recno())) > 0
         Error("Archivo transferido")
      else
         Error("No hay datos para transferir")
      endif
   endif
   exit
enddo
restore Screen From scr
Return



Function GetCer(xfecha)
if xfecha==nil
   return 0.0223
else
   if CER->(DBSeek(xFecha,.f.))
      return CER->CER
   else
      if xFecha>=ctod("07/01/2002") .and. xFecha<=ctod("05/03/2002")
         return 0.0223
      else
         if xFecha>=ctod("01/01/2003")
           CER->(DBGoBottom())
           return CER->CER
         else
            return 0
         endif
      endif
   endif
endif
/*
Function GetCER(f)
coe_cer->(dbSeek(f,.t.))
if coe_cer->(Eof())
   coe_cer->(dbgobottom())
endif
return coe_cer->importe
*/
Function GetCVS(xFecha)
//OJO VER CONSULTA.PRG
local rta:= 1
local ca:= select()
cvs->(dbgotop())
while cvs->(!eof())
   rta:= rta*cvs->coef
   cvs->(dbSkip())
enddo
rta:= rta - 1
select (ca)
return rta
