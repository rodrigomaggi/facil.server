#include "print.ch"
#include "inkey.ch"

Procedure SalDepLeg()
while .t.
   if dow(myDate())==2 //esto es para que el lunes aparezca el sabado y no el domingo
      xfecha:= myDate()-2
   else
      xfecha:= myDate()-1
   endif
   xdeta:= "N"
   nrecu(5,5,10,70)
   @ 6,6 Say "Saldo Al:" get xfecha
   @ 7,6 Say "Detallado:" get xdeta Picture "!" valid xdeta$"SN"
   read
   if lastkey()==27
      exit
   endif
   aSaldos:= {}
   startprn(,1)
   ? "Listado de Saldos del Dep.Leg. y Moratorias. Al",xfecha
   ? "Fecha de Emision:",myDate(),time()
   aAbog:= {}
   tdeudaini:= 0
   tdebe:= 0
   thaber:= 0
   taju:= 0
   cdeudaini:= 0
   aCA:= {}
   cdebe:= 0
   chaber:= 0
   caju:= 0
   aDatos:= {}
   select aj_Tarj
   dbSetOrder(1)
   dbGoTop()
   while !Eof()
      if fecmov<=xfecha
         xtitu:= aj_tarj->titular
         mae_cli->(dbSeek(xtitu,.f.))
         caj_tarj->(dbSeek(aj_tarj->titular,.f.))
         if xdeta=="S"
            setcomp(.t.)
            ? xtitu,mae_cli->nombre,""
         endif
         xabog:= caj_tarj->abogado
         if xabog==0
            xabog:= 4
         endif
         xabogant:= 0
         cambioabo:= 0
         cam_abo->(dbSeek(str(xtitu,8)+dtos(xfecha),.t.))
         while cam_abo->(!eof() .and. titular==xtitu)
            if cam_abo->fecha > xfecha
               if xabog<>cam_abo->abogant .and. xabogant==0
                  //hay un cambio de abogado
                  xabogant:= cam_abo->abogant
               endif
            else
               if cambioabo==0
                  cambioabo:= cam_abo->abogant
               endif
            endif
            cam_abo->(dbSkip())
         enddo
         if xabogant<>0
            xabog:= xabogant
         endif
         xposa:= aScan(aAbog,{|x| x[1]==xabog})
         if xposa==0
            aAdd(aAbog,{xabog,0,0,0,0,0,0,0})
            xposa:= len(aAbog)
         endif
         xdeudaini:= 0
         if caj_tarj->deudajudi<>0 .and. !empty(caj_tarj->fecjudi)
            xdeudaini:= caj_tarj->deudajudi
         else
            if cuentas->(cmpreturn(caj_tarj->ntarj,,2,.f.))//veo si fue a nudelman
               xdeudaini:= cuentas->saldo
            endif
         endif
         ddeudaini:= 0
         dpase:= 0
         xpase:= 0
         xajuste:= 0
         yapaso:= .f.
         xdebe:= 0
         xhaber:= 0
         xajuant:= 0
         xaju:= 0
         if fecmov<xfecha
            while !eof() .and. titular==xtitu .and. fecmov<xfecha
               if codint==1
                  if yapaso
                     Error("ojo",str(xtitu))
                  endif
                  if xdeudaini==0
                     xdeudaini:= debe-haber
                  endif
                  xpase:= debe-haber
                  xajuste:= xpase-xdeudaini
                  if xdeta=="S"
                     ?? str(xpase,10,2),str(xdeudaini,10,2),""
                  endif
                  yapaso:= .t.
               else
                  xdebe+= debe
                  xhaber+= haber
               endif
               dbskip()
               work()
            enddo
            if round(xdeudaini+xdebe-xhaber,2)<0
               xajuant:= -(xdeudaini+xdebe-xhaber)
            else
               if !empty(caj_tarj->cancela) .and. caj_tarj->cancela<xfecha
                  if round(xdeudaini+xdebe-xhaber,2)>0
                     xajuant:= -(xdeudaini+xdebe-xhaber)
                  endif
               endif
            endif
         endif
         if !str(cambioabo,1)$"045"
            pca:= aScan(aCA,{|x| x[1]==xabog .and. x[2]==cambioabo})
            if pca==0
               aAdd(aCA,{xabog,cambioabo,xdeudaini+xdebe-xhaber+xajuant})
            else
               aCA[pca,3]+= xdeudaini+xdebe-xhaber+xajuant
            endif
         endif
         while !eof() .and. titular==xtitu .and. fecmov==xfecha
            if codint==1
               if yapaso
                  Error("ojo",str(xtitu))
               endif
               if xdeudaini==0
                  xdeudaini:= debe-haber
               endif
               xpase:= debe-haber
               xajuste:= xpase-xdeudaini
               if xdeta=="S"
                  ?? str(xpase,10,2),str(xdeudaini,10,2),""
               endif
               yapaso:= .t.
               xpos:= aScan(aDatos,{|x| x[1]==codint .and. x[2]==xabog})
               if xpos==0
                  aAdd(aDatos,{codint,xabog,0,0,0,0})
                  xpos:= len(aDatos)
               endif
               aDatos[xpos,4]+= xdeudaini
               aDatos[xpos,6]+= xpase
            else
               xdebe+= debe
               xhaber+= haber
               xpos:= aScan(aDatos,{|x| x[1]==codint .and. x[2]==xabog})
               if xpos==0
                  aAdd(aDatos,{codint,xabog,0,0,0,0})
                  xpos:= len(aDatos)
               endif
               aDatos[xpos,4]+= debe
               aDatos[xpos,5]+= haber
            endif
            dbskip()
            work()
         enddo
         if xdeta=="S"
            ?? str(xdebe,10,2),str(xhaber,10,2),""
         endif
         if round(xdeudaini+xdebe-xhaber,2)<0
            xaju:= -(xdeudaini+xdebe-xhaber)
         else
            if !empty(caj_tarj->cancela) .and. caj_tarj->cancela<=xfecha
               if round(xdeudaini+xdebe-xhaber,2)>0
                  xaju:= -(xdeudaini+xdebe-xhaber)
               endif
            endif
         endif	 
         xajuhoy:= xajuant-xaju
         if xdeta=="S"
            ?? str(xaju,10,2),str(xdeudaini+xdebe-xhaber+xaju,10,2),caj_tarj->cancela,str(xajuhoy,10,2)
            setcomp(.f.)
	 else
	    if xajuhoy<>0
               ? xtitu,mae_cli->nombre,str(xAjuHoy,10,2)	        
	    endif
         endif
         if !empty(caj_tarj->cancela) .and. caj_tarj->cancela<xfecha //el signo < esta aproposito
            cdeudaini+= xdeudaini
            cdebe+= xdebe
            chaber+= xhaber
            caju+= xaju
         else
            tdeudaini+= xdeudaini
            tdebe+= xdebe
            thaber+= xhaber
            taju+= xaju
            aAbog[xposa,2]+= xdeudaini
            aAbog[xposa,3]+= xdebe
            aAbog[xposa,4]+= xhaber
            aAbog[xposa,5]+= xaju
            if xajuhoy>0
               aAbog[xposa,6]+= xajuhoy
            else
               aAbog[xposa,7]+= xajuhoy
            endif
         endif
      else
         xtitu:= titular
      endif
      if titular==xtitu
         dbSeek(str(xtitu+1,8),.t.)
      endif
      work()
   enddo
   if xdeta=="S"
      setcomp(.t.)
      ? "TOTAL GENERAL                                               ",str(tdeudaini,10,2),str(tdebe,10,2),str(thaber,10,2),str(taju,10,2),str(tdeudaini+tdebe-thaber+taju,10,2)
      ? "TOTAL CANCELACIONES                                         ",str(cdeudaini,10,2),str(cdebe,10,2),str(chaber,10,2),str(caju,10,2),str(cdeudaini+cdebe-chaber+caju,10,2)
   endif
   ? "ABOGADO                              SALDO"
   saltotal:= 0
   salant:= 0
   For xposa:= 1 to len(aAbog)
      xabog:= aAbog[xposa,1]
      auxsaldo:= aAbog[xposa,2]+aAbog[xposa,3]-aAbog[xposa,4]+aAbog[xposa,5]
      For jj:= 1 to len(aDatos)
         if aDatos[jj,2]==aAbog[xposa,1]
            auxsaldo -= aDatos[jj,4]-aDatos[jj,5]
         endif
      EndFor
      if round(aAbog[xposa,6],2)<>0
         auxsaldo+= aAbog[xposa,6]
      endif
      if round(aAbog[xposa,7],2)<>0
         auxsaldo+= aAbog[xposa,7]
      endif
      aAbog[xposa,8]:= auxsaldo
   Endfor
   xcol:= 0
   For xposa:= 1 to len(aAbog)
      xabog:= aAbog[xposa,1]
      xtc:= 0
      xtc2:= 0
      /// veo los cambios de abogado
      for j:= 1 to len(aCA)
         if aCA[j,1]==xabog
            xtc+= aCA[j,3]
         endif
         if aCA[j,2]==xabog
            xtc2+= aCA[j,3]
         endif
      endfor
      ?
      ? abogado->(cmpreturn(xabog,{|| nombre},1,.f.))
      xcol:= pcol()
      ?? "",Str(aAbog[xposa,8]+xtc2-xtc,10,2)
      for j:= 1 to len(aCA)
         if aCA[j,1]==xabog
            ? padl("PASE DE "+alltrim(abogado->(cmpreturn(aCA[j,2],{|| nombre},1,.f.))),xcol)
            ?? "",str(aCA[j,3],10,2)
         endif
         if aCA[j,2]==xabog
            ? padl("PASE A "+alltrim(abogado->(cmpreturn(aCA[j,1],{|| nombre},1,.f.))),xcol)
            ?? "",str(-aCA[j,3],10,2)
         endif
      endfor
      auxsaldo:= aAbog[xposa,2]+aAbog[xposa,3]-aAbog[xposa,4]+aAbog[xposa,5]
      saltotal+= auxsaldo
      For jj:= 1 to len(aDatos)
         if aDatos[jj,2]==aAbog[xposa,1]
            ? padl(ajt_con->(cmpreturn(aDatos[jj,1], {|| nombre},1,.f.)),xcol)
            ?? "",str(aDatos[jj,4]-aDatos[jj,5],10,2)
            if aDatos[jj,1]==1
               ?? "",str(aDatos[jj,6],10,2)
            endif
            auxsaldo -= aDatos[jj,4]-aDatos[jj,5]
         endif
      EndFor
      if round(aAbog[xposa,6],2)<>0
         ? padl("Ajustes de cuenta:",xcol)
         ?? "",str(-aAbog[xposa,6],10,2)
         auxsaldo+= aAbog[xposa,6]
      endif
      if round(aAbog[xposa,7],2)<>0
         ? padl("Intereses Punito.:",xcol)
         ?? "",str(-aAbog[xposa,7],10,2)
         auxsaldo+= aAbog[xposa,7]
      endif
      ? padl("Saldo Actual:",xcol)
      ?? "",Str(aAbog[xposa,2]+aAbog[xposa,3]-aAbog[xposa,4]+aAbog[xposa,5],10,2)
      salant+= auxsaldo
   Endfor
   ?
   ? padl("Total Saldo Anterior:",xcol)
   ?? "",str(salant,10,2)
   ? padl("Total Saldo Actual:",xcol)
   ?? "",str(saltotal,10,2)
   eject
   endprn()
enddo


Return

Procedure xSalDepLeg()
while .t.
   if dow(myDate())==2 //esto es para que el lunes aparezca el sabado y no el domingo
      xfecha:= myDate()-2
   else
      xfecha:= myDate()-1
   endif
   nrecu(5,5,10,70)
   @ 6,6 Say "Saldo Al:" get xfecha
   read
   if lastkey()==27
      exit
   endif
   aSaldos:= {}
   startprn(,1)
   ? "Listado de Saldos del Dep.Leg. y Moratorias. Al",xfecha
   ? "Fecha de Emision:",myDate(),time()
   aDatos:= {}
   select aj_Tarj
   dbSetOrder(2)
   dbGoTop()
   while !Eof() .and. fecmov<=xfecha
      xabog:= 0
      caj_tarj->(dbSeek(aj_tarj->titular,.f.))
      xabog:= caj_tarj->abogado
      if xabog==0
         xabog:= 4
      endif
      if codint==1
         xdeudaini:= debe-haber
         if caj_tarj->deudajudi<>0 .and. !empty(caj_tarj->fecjudi)
            xdeudaini:= caj_tarj->deudajudi
         else
            if cuentas->(cmpreturn(caj_tarj->ntarj,,2,.f.))//veo si fue a nudelman
               xdeudaini:= cuentas->saldo
            endif
         endif
      endif
      xpos:= aScan(aDatos,{|x| x[1]==codint .and. x[2]==xabog})
      if xpos==0
         aAdd(aDatos,{codint,xabog,0,0,0,0})
         xpos:= len(aDatos)
      endif
      xpos2:= aScan(aSaldos,{|x| x[1]==aj_tarj->titular})
      if xpos2==0
         aAdd(aSaldos,{aj_tarj->titular,0,0,0})
         xpos2:= len(aSaldos)
      endif
      if codint==1
         if FecMov==xFecha
            aDatos[xpos,5]+= xdeudaini
         else
            aDatos[xpos,3]+= xdeudaini
         endif
         aSaldos[xpos2,2]+= xdeudaini
      else
         if FecMov==xFecha
            aDatos[xpos,5]+= debe
            aDatos[xpos,6]+= haber
         else
            aDatos[xpos,3]+= debe
            aDatos[xpos,4]+= haber
         endif
         aSaldos[xpos2,3]+= debe
         aSaldos[xpos2,4]+= haber
      endif
      dbskip()
      work()
   enddo
   aDatos:= aSort(aDatos,,,{|x,y| str(x[2],5)+str(x[1],5) < str(y[2],5)+str(y[1],5)})
   aSaldos:= aSort(aSaldos,,,{|x,y| x[1] < y[1]})
   xpos:= 1
   while xpos<=len(aDatos)
      xabog:= aDatos[xpos,2]
      xtot1:= xtot2:= 0
      xposant:= xpos
      while xpos<=len(aDatos) .and. xabog == aDatos[xpos,2]
          xtot1+= aDatos[xpos,3]-aDatos[xpos,4]
          xtot2+= aDatos[xpos,5]-aDatos[xpos,6]
          xpos++
      enddo
      xpos:= xposant
      ? "----------------------------------------------------------------------"
      ? "Abogado:",xabog,abogado->(cmpreturn(xabog,{|| nombre},1,.f.))
      ? "SALDO ANTERIOR ",str(xtot1,12,2)
      while xpos<=len(aDatos) .and. xabog == aDatos[xpos,2]
          if aDatos[xpos,5]<>0 .or. aDatos[xpos,6]<>0
             ? ajt_con->(cmpreturn(aDatos[xpos,1], {|| nombre},1,.f.)),"  ",str(aDatos[xpos,5]-aDatos[xpos,6],12,2)
          endif
          xpos++
      enddo
      ? "SALDO ACTUAL   ",str(xtot1+xtot2,12,2)
      ?
   enddo
   setcomp(.t.)
   xtot1:= 0
   xtot2:= 0
   xtot3:= 0
   xajustes:= 0
   ctot1:= 0
   ctot2:= 0
   ctot3:= 0
   mae_cli->(dbSetOrder(1))
   For xpos2:= 1 to len(aSaldos)
      mae_cli->(dbSeek(aSaldos[xpos2,1],.f.))
      caj_tarj->(dbSeek(aSaldos[xpos2,1],.f.))
      ? str(aSaldos[xpos2,1],8),Mae_cli->nombre,str(aSaldos[xpos2,2],10,2),str(aSaldos[xpos2,3],10,2),str(aSaldos[xpos2,4],10,2),str(aSaldos[xpos2,2]+aSaldos[xpos2,3]-aSaldos[xpos2,4],10,2),caj_tarj->cancela
      if !empty(caj_tarj->cancela)
         ctot1+= aSaldos[xpos2,2]
         ctot2+= aSaldos[xpos2,3]
         ctot3+= aSaldos[xpos2,4]
      else
         xtot1+= aSaldos[xpos2,2]
         xtot2+= aSaldos[xpos2,3]
         xtot3+= aSaldos[xpos2,4]
         if aSaldos[xpos2,2]+aSaldos[xpos2,3]-aSaldos[xpos2,4] < 0
            xajustes+= abs(aSaldos[xpos2,2]+aSaldos[xpos2,3]-aSaldos[xpos2,4])
         endif
      endif
   EndFor
   ? "Deudas ini",xtot1
   ? "      Debe",xtot2
   ? "     Haber",xtot3
   ? "   Ajustes",xajustes
   ? "     Saldo",xtot1+xtot2-xtot3+xAjustes
   ?
   ? "Deudas ini",ctot1
   ? "      Debe",ctot2
   ? "     Haber",ctot3
   ? "     Saldo",ctot1+ctot2-ctot3
   eject
   endprn()
enddo


Return
