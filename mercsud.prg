#include "print.ch"

/*
no esten en seven
no estar en legales ni en fama ni en facil (ni como solic ni garante).
no tener creditos activos
*/
carred(.f.)
H:= 1
nuse("f:\temp\datos.dbf",{"f:\temp\datos1","f:\temp\datos2"},.f.,.t.)
/*
if confirm("Procesar Listado de Mercado Sud",{"No","Si"})==2
   startprn(,1)
   mae_cli->(dbSetOrder(1))
   select datos
   dbSetOrder(1)
   dbGoTop()
   While !Eof()
      xdni:= docum
      //ver si tiene credito solic
      xcres:= mae_Cred->(cmpreturn(xdni,,1,.f.))
      //ver si tiene credito garante
      xcreg:= mae_Cred->(cmpreturn(xdni,,2,.f.))
      ok:= .t.
      While .t.
         //ver seven
         xseven := moroso->(cmpreturn(rdni(xdni),,1,.f.))
         if xseven
            //esta en seven
            ok:= .f.
            exit
         endif
         xtarjleg:= caj_tarj->(cmpreturn(xdni,,1,.f.))
         if xtarjleg
            ok:= .f.
            exit
         endif
         xbtarjleg:= bcaj_tar->(cmpreturn(xdni,,1,.f.))
         if xbtarjleg
            ok:= .f.
            exit
         endif
         if xcres
            mae_cred->(dbSetOrder(1))
            mae_Cred->(cmpreturn(xdni,,1,.f.))
            while mae_Cred->(!eof() .and. CODSOLIC==xdni)
               if caj_cred->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
                  ok:= .f.
                  exit
                  // si esta o estuvo en legales no sale
               endif
               if mae_cred->cuotadeu>0 .and. mae_Cred->propio$"S "
                  ok:= .f.
                  exit
                  //tiene credito vigente
               endif
               mae_cred->(dbSkip())
            enddo
            if !ok
               exit
            endif
         endif
         if xcreg
            mae_cred->(dbSetOrder(2))
            mae_Cred->(cmpreturn(xdni,,2,.f.))
            while mae_Cred->(!eof() .and. CODGARA==xdni)
               if caj_cred->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
                  ok:= .f.
                  exit
                  // si esta o estuvo en legales no sale
               endif
               mae_cred->(dbSkip())
            enddo
            if !ok
               exit
            endif
         endif
         exit
      enddo
      datos->xok2:= ok
      if ok
         if h==1 .or. prow()>60
            if h>1
               eject
            endif
            ? "Listado de Base de Datos MERCADO SUD   FECHA",date(),"  N�",STR(H++,3)
            ? "컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴"
         endif
         setComp(.t.)
         ? datos->docum,datos->nombre,padr(datos->(alltrim(calle)+" "+alltrim(altura)+" "+alltrim(piso)+" "+alltrim(dpto)),43),datos->barrio,datos->ciudad
         setComp(.f.)
      endif
      datos->(dbSkip())
   Enddo
   EJECT
   ENDPRN()
endif
*/
nRecu(5,5,10,70)
xdesde:= 1
xcant:= 1000
@ 7,6 Say "Cant.:" get xcant Picture "9999" valid xcant>0
read
if lastkey()==27
   return
endif
startprn(.f.,1)
xcol:= 1
xFila:= 1
aHoja:= {}
select datos
dbSetOrder(1)
dbGoTop()
xcontador:= 0
While !Eof() .and. xcontador<=xcant
   ok:= .t.
   //modificacion de criteros dia 8/2/2001 luego de haber enviado casi 2000 etiquetas
   xseven := moroso->(cmpreturn(rdni(datos->docum),,1,.f.))
   if xseven
      //esta en seven
      ok:= .f.
   else
      if mae_cli->(dbSeek(datos->docum,.f.))
         ok:= .f.
      endif
   endif
   if ok
      if !sobres->(dbSeek(str(datos->docum,8)+str(88,3),.f.))
         xcontador++
         sobres->(ndbAppend())
         sobres->dni:= datos->docum
         sobres->fecha:= date()
         sobres->hora:= time()
         sobres->tiposobre:= 1
         sobres->codsob:= 88
         if xcol>3
            xcol:= 1
            xFila++
         endif
         if xFila>8
            xFila:= 1
            For j:= 1 to min(len(aHoja),63)
               if right(str((j+5)/8,10,2),2)=="00"
                  setComp(.t.)
                  SetNegrita(.t.)
               endif
               ?
               for co:= 1 to 3
                  ?? aHoja[j,co]," "
               endfor
               if right(str((j+5)/8,10,2),2)=="00"
                  SetNegrita(.f.)
                  setComp(.f.)
               endif
            EndFor
            Eject
            aHoja:= {}
         endif
         if xCol==1
            aAdd(aHoja,{"","",""})
            xPos:= len(aHoja)
            aAdd(aHoja,{"","",""})
            aAdd(aHoja,{"","",""})
            aAdd(aHoja,{"","",""})
            aAdd(aHoja,{"","",""})
            aAdd(aHoja,{"","",""})
            aAdd(aHoja,{"","",""})
            aAdd(aHoja,{"","",""})
         endif
         xStr:= padr(datos->nombre,25)
         aHoja[xpos,xCol]:= xstr
         xdomi:= datos->(alltrim(calle)+" "+alltrim(altura)+" "+alltrim(piso)+" "+alltrim(dpto))
         xStr:= padr(xdomi,43)
         aHoja[xpos+2,xCol]:= xstr
         xStr:= padr(datos->barrio,25)
         aHoja[xpos+3,xCol]:= xstr
         xStr:= padr(datos->ciudad,25)
         aHoja[xpos+4,xcol]:= xstr
         xCol++
      endif
   endif
   dbSkip()
enddo
For j:= 1 to min(len(aHoja),63)
   if right(str((j+5)/8,10,2),2)=="00"
      setComp(.t.)
      SetNegrita(.t.)
   endif
   ?
   for co:= 1 to 3
      ?? aHoja[j,co]," "
   endfor
   if right(str((j+5)/8,10,2),2)=="00"
      SetNegrita(.f.)
      setComp(.f.)
   endif
EndFor
Eject
endprn()
return

Function rdni(x)
return strzero(x,8)
