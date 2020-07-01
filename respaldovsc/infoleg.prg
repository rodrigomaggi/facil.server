#include "print.ch"
local scr:= saveScreen()
REQUEST DBFNTXAX
AX_SetRdd("DBFNTXAX")
Carred(.f.)
While .t.
   xfec1:= xfec2:= date()
   nRecu(5,5,10,70)
   @ 6,6 Say "Fecha desde:" get xfec1 valid !empty(xfec1)
   @ 7,6 Say "      hasta:" get xfec2 valid xfec2>=xfec1
   read
   if lastkey()==27
      exit
   endif
   StartPrn(,1)
   aStru:= {}
   aAdd(aStru,{"codigo ","N", 2,0})
   aAdd(aStru,{"fecha  ","D", 8,0})
   aAdd(aStru,{"codop"  ,"C", 3,0})
   aAdd(aStru,{"nrocred","N",10,0})
   aAdd(aStru,{"titular","N", 8,0})
   aAdd(aStru,{"abogado","N", 3,0})
   aAdd(aStru,{"importe","N",12,2})
   aAdd(aStru,{"recibo ","C",15,0})
   tmp:= getnomdbfaux("ltmp",".dbf")
   ntmp:= getnomdbfaux("ltmp",".ntx")
   dbCreate(tmp,aStru)
   nUse(tmp,{},.f.,.t.)
   index on str(abogado)+str(codigo)+dtos(fecha)+recibo+str(titular)+codop+str(nrocred) to (ntmp)
   nArea:= select()
   Select caj_cred
   go top
   //fec1 ej  fec2 ju  fec3 inc  fec4 cedido
   while !Eof()
      pv:= .t.
      if rangos(fec1,xfec1,xfec2)
         //pase a extrajudicial
         (nArea)->(ndbAppend())
         (narea)->fecha := caj_Cred->fec1
         (narea)->codigo:= 1
         (narea)->abogado:= caj_cred->abogado
         (narea)->codop:= caj_cred->codop
         (narea)->nrocred:= caj_cred->nrocred
         pv:= .f.
      endif
      if rangos(fecha,xfec1,xfec2) .and. pv
         //pase a extrajudicial
         (nArea)->(ndbAppend())
         (narea)->fecha := caj_Cred->fecha
         (narea)->codigo:= 1
         (narea)->abogado:= caj_cred->abogado
         (narea)->codop:= caj_cred->codop
         (narea)->nrocred:= caj_cred->nrocred
      endif
      if rangos(fec2,xfec1,xfec2)
         //pase a judicial
         (nArea)->(ndbAppend())
         (narea)->fecha := caj_Cred->fec2
         (narea)->codigo:= 2
         (narea)->abogado:= caj_cred->abogado
         (narea)->codop:= caj_cred->codop
         (narea)->nrocred:= caj_cred->nrocred
      endif
      if rangos(fec3,xfec1,xfec2)
         //pase a incobrable
         (nArea)->(ndbAppend())
         (narea)->fecha := caj_Cred->fec3
         (narea)->codigo:= 3
         (narea)->abogado:= caj_cred->abogado
         (narea)->codop:= caj_cred->codop
         (narea)->nrocred:= caj_cred->nrocred
      endif
      if rangos(cancela,xfec1,xfec2)
         //cancelaciones
         (nArea)->(ndbAppend())
         (narea)->fecha := caj_Cred->cancela
         (narea)->codigo:= 4
         (narea)->abogado:= caj_cred->abogado
         (narea)->codop:= caj_cred->codop
         (narea)->nrocred:= caj_cred->nrocred
      endif
      work()
      dbSkip()
   endDo
   select caj_tarj
   go top
   //fec1 ej  fec2 ju  fec3 inc  fec4 cedido
   while !Eof()
      pv:= .t.
      if rangos(fec1,xfec1,xfec2)
         //pase a extrajudicial
         (nArea)->(ndbAppend())
         (narea)->fecha := caj_tarj->fec1
         (narea)->codigo:= 1
         (narea)->abogado:= caj_tarj->abogado
         (narea)->titular:= caj_tarj->titular
         pv:= .f.
      endif
      if rangos(fecha,xfec1,xfec2) .and. pv
         //pase a extrajudicial
         (nArea)->(ndbAppend())
         (narea)->fecha := caj_tarj->fecha
         (narea)->codigo:= 1
         (narea)->abogado:= caj_tarj->abogado
         (narea)->titular:= caj_tarj->titular
      endif
      if rangos(fec2,xfec1,xfec2)
         //pase a judicial
         (nArea)->(ndbAppend())
         (narea)->fecha := caj_tarj->fec2
         (narea)->codigo:= 2
         (narea)->abogado:= caj_tarj->abogado
         (narea)->titular:= caj_tarj->titular
      endif
      if rangos(fec3,xfec1,xfec2)
         //pase a incobrable
         (nArea)->(ndbAppend())
         (narea)->fecha := caj_tarj->fec3
         (narea)->codigo:= 3
         (narea)->abogado:= caj_tarj->abogado
         (narea)->titular:= caj_tarj->titular
      endif
      if rangos(cancela,xfec1,xfec2)
         //cancelaciones
         (nArea)->(ndbAppend())
         (narea)->fecha := caj_tarj->cancela
         (narea)->codigo:= 4
         (narea)->abogado:= caj_tarj->abogado
         (narea)->titular:= caj_tarj->titular
      endif
      work()
      dbSkip()
   endDo
   select cta_cte
   set order to 2
   dbSeek(dtos(xfec1),.t.)
   While !Eof() .and. fecalt<=xfec2
      if left(recibo,2)$"^B3^B5^" .and. codint==2
         caj_cred->(dbSeek(cta_cte->(codop+str(nrocred)),.f.))
         (nArea)->(ndbAppend())
         (narea)->fecha := cta_cte->fecalt
         (narea)->codigo:= 5
         (narea)->abogado:= caj_cred->abogado
         (narea)->codop:= cta_cte->codop
         (narea)->nrocred:= cta_cte->nrocred
         (narea)->importe:= cta_cte->haber-debe
         (narea)->recibo:= cta_Cte->recibo
      endif
      work()
      dbskip()
   EndDo
   select aj_Tarj
   set order to 2
   dbSeek(dtos(xfec1),.t.)
   While !Eof() .and. fecmov<=xfec2
      if !empty(recibo) .and. codint==2
         (nArea)->(ndbAppend())
         (narea)->fecha := aj_Tarj->fecmov
         (narea)->codigo:= 5
         (narea)->abogado:= aj_tarj->abogado
         (narea)->titular:= aj_tarj->titular
         (narea)->importe:= aj_tarj->haber-debe
         (narea)->recibo:=  "B3-"+allTrim(Str(aj_tarj->recibo))
      endif
      work()
      dbskip()
   EndDo
   select (narea)
   set order to 0
   Replace all abogado with 4 for abogado==0
   set order to 1
   go top
   h:= 1
   xtotcob:= 0
   While !Eof()
      totcob:= 0
      abog:= abogado
      ? nNegrita("Abogado:"+abogado->(cmpreturn(abog,{|| nombre},1,.f.))+"         Hoja:"+Str(h,3))
      ? replicate("Ä",80)
      h++
      While !Eof() .and. abogado==abog
         if prow()>55
            eject
            ? nNegrita("Abogado:"+abogado->(cmpreturn(abog,{|| nombre},1,.f.))+"         Hoja:"+Str(h,3))
            ? replicate("Ä",80)
            h++
         endif
         ? fecha,codop,nrocred,titular
         do case
            case codigo==1
               ?? " PASE A EXTRAFAMA  "
            case codigo==2
               ?? " PASE A JUDICIAL   "
            case codigo==3
               ?? " PASE A INCOBRABLE "
            case codigo==4
               ?? " CANCELACIONES     "
            case codigo==5
               ?? " COBRANZA          ",importe,recibo
               totcob+= importe
               xtotcob+= importe
         endcase
         dbskip()
      endDo
      ? "Total de Cobranzas abogado ",str(abog,3)," -> ",str(totcob,10,2)
      Eject
   EndDo
   EndPrn()
   (nArea)->(nuse())
   fErase(tmp)
   fErase(ntmp)
EndDo
Restore Screen From Scr
Return


