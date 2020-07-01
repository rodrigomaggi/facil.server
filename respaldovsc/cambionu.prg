#include "print.ch"

carred(.f.)
cambnu()
return

Function cambnu()
Local Scr:= SaveScreen(),xFec1:= date()
local num1:= num2:= 0,incr:= 0,xxsuc:= 0
aux=left(GetNomDbfAux("reci"),8)
auxu:={;
    {"NRORECI","N", 8,0},;
    {"ALIAS  ","C",10,0},;
    {"CAMPO  ","C",10,0},;
    {"TIPOCAM","C", 1,0},;
    {"REGISTR","N",10,0}}
dbcreate(aux,auxu)
nuse(aux,,.f.,.t.,,"auxrec")
While .t.
   auxRec->(ndbZap())
   nRecu(10,10,20,70)
   @ 11,11 Say "Fecha desde.:" Get xFec1 valid !Empty(xFec1)
   @ 12,11 Say "Recibo desde:" Get num1  Picture "99999999" valid num1>0
   @ 13,11 Say "       hasta:" Get num2  Picture "99999999" valid num2>=num1
   @ 14,11 Say "Sucursal....:" Get xxsuc Picture "9"
   @ 15,11 Say "Incremento..:" Get Incr  Picture "999" valid incr<>0
   Read
   if lastkey()==27
      exit
   endif
   /*
   impupago
   cta_tarj
   aj_tarj
   morapag
   moratpag
   moracpag
   rec_fac
   cta_cte
   */
   Select ImpuPago
   dbSetOrder(2)
   dbSeek(dtos(xFec1),.t.)
   While !eof() .and. Fecha==xFec1
      if val(substr(impupago->Recibo,2,1))==xxsuc .and. rangos(val(substr(impupago->recibo,4)),num1,num2)
         auxRec->(ndbAppend())
         auxrec->nroreci := val(substr(impupago->recibo,4))
         auxrec->Alias   := "impupago"
         auxrec->Campo   := "recibo"
         auxrec->TipoCam := "C"
         auxrec->Registr := impupago->(recno())
      endif
      skip
   endDo
   dbSetOrder(1)

   Select Cta_Cte
   dbSetOrder(2)
   dbSeek(dtos(xFec1),.t.)
   While !eof() .and. FecAlt==xFec1
      if val(substr(Cta_Cte->Recibo,2,1))==xxsuc .and. rangos(val(substr(Cta_Cte->recibo,4)),num1,num2)
         auxRec->(ndbAppend())
         auxrec->nroreci := val(substr(Cta_Cte->recibo,4))
         auxrec->Alias   := "Cta_Cte"
         auxrec->Campo   := "recibo"
         auxrec->TipoCam := "C"
         auxrec->Registr := Cta_Cte->(recno())
      endif
      skip
   endDo
   dbSetOrder(1)

   Select Cta_Tarj
   dbSetOrder(4)
   dbSeek(dtos(xFec1),.t.)
   While !eof() .and. FecAlt==xFec1
      if !Empty(cta_tarj->nroRec)
         if val(substr(cta_tarj->nrorec,2,1))==xxsuc .and. rangos(val(substr(cta_Tarj->nrorec,4)),num1,num2)
            auxRec->(ndbAppend())
            auxrec->nroreci := val(substr(cta_tarj->nrorec,4))
            auxrec->Alias   := "cta_tarj"
            auxrec->Campo   := "nrorec"
            auxrec->TipoCam := "C"
            auxrec->Registr := cta_Tarj->(recno())
         endif
      endif
      skip
   endDo
   dbSetOrder(1)
   if xxsuc==3
      Select Aj_Tarj
      dbSetOrder(2)
      dbSeek(dtos(xFec1),.t.)
      While !eof() .and. FecMov<=xFec2
         if !Empty(aj_tarj->Recibo)
            if rangos(aj_Tarj->Recibo,num1,num2)
               auxRec->(ndbAppend())
               auxrec->nroreci := aj_tarj->recibo
               auxrec->Alias   := "aj_tarj"
               auxrec->Campo   := "recibo"
               auxrec->TipoCam := "N"
               auxrec->Registr := aj_Tarj->(recno())
            endif
         endif
         skip
      endDo
      dbSetOrder(1)
   endif
   morapag->(dbSetOrder(2)) //DTOS(FECPAGO)+CODOP+STR(NROCRED)
   morapag->(dbSeek(xfec1,.f.))
   While morapag->(!Eof() .and. fecpago==xfec1)
      if val(substr(morapag->recibo,2,1))==xxsuc .and. rangos(val(substr(morapag->recibo,4)),num1,num2)
         auxRec->(ndbAppend())
         auxrec->nroreci := val(substr(morapag->recibo,4))
         auxrec->Alias   := "morapag"
         auxrec->Campo   := "recibo"
         auxrec->TipoCam := "C"
         auxrec->Registr := morapag->(recno())
      endif
      morapag->(dbSkip())
   EndDo
   morapag->(dbSetOrder(1))

   moratpag->(dbSetOrder(3)) //DTOS(FECPAGO)+RECIBO
   moratpag->(dbSeek(xfec1,.f.))
   While moratpag->(!Eof() .and. fecpago==xfec1)
      if val(substr(moratpag->recibo,2,1))==xxsuc .and. rangos(val(substr(moratpag->recibo,4)),num1,num2)
         auxRec->(ndbAppend())
         auxrec->nroreci := val(substr(moratpag->recibo,4))
         auxrec->Alias   := "moratpag"
         auxrec->Campo   := "recibo"
         auxrec->TipoCam := "C"
         auxrec->Registr := moratpag->(recno())
      endif
      moratpag->(dbSkip())
   EndDo
   moratpag->(dbSetOrder(1))

   moracpag->(dbSetOrder(3)) //DTOS(FECPAGO)+RECIBO
   moracpag->(dbSeek(xfec1,.f.))
   While moracpag->(!Eof() .and. fecpago==xfec1)
      if val(substr(moracpag->recibo,2,1))==xxsuc .and. rangos(val(substr(moracpag->recibo,4)),num1,num2)
         auxRec->(ndbAppend())
         auxrec->nroreci := val(substr(moracpag->recibo,4))
         auxrec->Alias   := "moracpag"
         auxrec->Campo   := "recibo"
         auxrec->TipoCam := "C"
         auxrec->Registr := moracpag->(recno())
      endif
      moracpag->(dbSkip())
   EndDo
   moracpag->(dbSetOrder(1))

   rec_fac->(dbSetOrder(1)) //DTOS(FECPAGO)+RECIBO
   rec_fac->(dbSeek(xfec1,.f.))
   While rec_fac->(!Eof() .and. fecha==xfec1)
      if val(substr(rec_fac->recibo,2,1))==xxsuc .and. rangos(val(substr(rec_fac->recibo,4)),num1,num2)
         auxRec->(ndbAppend())
         auxrec->nroreci := val(substr(rec_fac->recibo,4))
         auxrec->Alias   := "rec_fac"
         auxrec->Campo   := "recibo"
         auxrec->TipoCam := "C"
         auxrec->Registr := rec_fac->(recno())
      endif
      rec_fac->(dbSkip())
   EndDo
   rec_fac->(dbSetOrder(1))
   Select auxrec
   dbgotop()
   While !Eof()
      xbase:= Alias
      xCamp:= Campo
      &(xbase)->(dbGoto(auxrec->registr))
      &(xbase)->(nrLock())
      if tipocam=="C"
         xval:= "B"+AllTrim(Str(xxSuc))+"-"+AllTrim(Str(nroreci+incr))
         &(xbase)->(fieldput(fieldpos(xcamp),xval))
      else
         xval:= nroreci+incr
         &(xbase)->(fieldput(fieldpos(xcamp),xval))
      endif
      &(xbase)->(dbunLock())

      Select auxrec
      dbSkip()
   EndDo

EndDo
Restore Screen From Scr
Return
