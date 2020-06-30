#include "inkey.ch"
#include "print.ch"

Procedure pes()
cls
carred(.f.)
carga()
close data
return

Procedure carga()
Local scr:= SaveScreen()
While .t.
   capital
   feccap
   interes1
   interes2
   corte
   meses1
   meses2

   @ 02,24 GET vDEUDOR      Picture "@!"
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
   @ 14,60 Get vTASAINTER Picture "99999.99"
   @ 14,70 Get vTASAINT2  Picture "99999.99"
   @ 15,70 Get vFECHAT2   when vTASAINT2<>0
   @ 15,60 Get vFEC_SENT
   @ 16,60 Get vHONORARIOS
   @ 17,60 Get vCAJA_ABO
   @ 18,60 Get vTASA_JUST
   @ 19,60 Get vUJIERES
   @ 20,60 Get vART99
   @ 21,60 Get vCALCULA Picture "!" valid vCALCULA$"SN"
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
      demanda->SUBTOT3    := vHONORARIOS+vART99
      if vCalcula$"S"
         lConTP:= Confirm("Con Tasa Pasiva",{"Si","No"})==1
         lConCer:= Confirm("Con CER",{"Si","No"})==1
         lConIVA:= Confirm("Con IVA",{"Si","No"})==1
         if lConIVA
            demanda->IVACOSTAS:= (vCAJA_ABO+vTASA_JUST+vUJIERES)*0.21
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

            auxcer:= getcer(date())
            demanda->CER     := (demanda->DEUDAINI * auxcer) - (demanda->DEUDAINI)
            demanda->COEFCER := auxcer

         endif

         demanda->TASABCRA1  := xtasa1
         demanda->TASABCRA2  := xtasa2
         demanda->PORCBCRA   := (((demanda->tasabcra2+100)/(demanda->tasabcra1+100))-1)*100
         demanda->FECCALC    := date()
         demanda->INTTPBCRA  := demanda->DEUDAINI * (demanda->PORCBCRA/100)

         if vTasaInt2>0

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
            v2MESESINT:= 0
            vMESESINT:= 0
            fauxi:= fstDay(vDVTOPAGARE)
            While fauxi<fstDay(date())
               vMESESINT++
               fauxi:= IncMonth(fauxi,1)
            endDo
         endif

         demanda->MESESINT   := vMESESINT
         demanda->MESESINT2  := v2MESESINT
         demanda->PORCINT    := vTASAINTER*vMESESINT
         demanda->PORCINT2   := vTASAINT2*v2MESESINT
         demanda->INTPUNIT   := demanda->DEUDAINI * (demanda->PORCINT/100)
         demanda->INTPUNIT2  := demanda->DEUDAINI * (demanda->PORCINT2/100)

         if lConIVA
            demanda->IVAPUNIT:= (demanda->INTPUNIT + demanda->INTPUNIT2) * 0.21
         else
            demanda->IVAPUNIT:= 0
         endif

         demanda->SUBTOT2    := demanda->(DEUDAINI + INTPUNIT + INTPUNIT2 + IVAPUNIT + INTTPBCRA + CER)

         demanda->TOTGEN     := demanda->(SUBTOT1+SUBTOT2+SUBTOT3)

         sTOTGEN:= ""
         GetNumLet(demanda->TOTGEN,2,110,0,0,"",@sTOTGEN,"","","PESOS ")
         sTOTGEN:= upper(AllTrim(sTOTGEN)+" ($"+AllTrim(Str(demanda->TOTGEN,10,2))+")")
         demanda->LTOTGEN    := sTOTGEN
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
xdni:= __ultdni
While .t.
   nRecu(3,5,20,70)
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
enddo
restore Screen From scr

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



Function GetCER(f)
coe_cer->(dbSeek(f,.t.))
if coe_cer->(Eof())
   coe_cer->(dbgobottom())
endif
return coe_cer->importe
