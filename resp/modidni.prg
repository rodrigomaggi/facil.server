carred(.f.)
nRecu(5,5,20,70)
xdni1:= xdni2:= 0
@ 6,6 Say "DNI VIEJO:" GET xdni1 Picture "99999999" valid !empty(xdni1)
@ 7,6 Say "DNI NUEVO:" GET xdni2 Picture "99999999" valid !empty(xdni2) .and. xdni2<>xdni1
Read
if lastkey()==13 .and. confirm("Confirma operaci¢n:",{"No","Si"})==2
   Select AudiDni
   ndbAppend()
   field->dnivie:= xdni1
   field->dninue:= xdni2
   field->fecha:= date()
   field->hora:= time()
   creg:= ""
   Select dnidic
   go top
   while !Eof()
      ctabla:= allTrim(dnidic->tabla)
      cbusca:= &(allTrim(dnidic->busca))
      cfield:= alltrim(dnidic->campo)
      crepla:= &(dnidic->expre)
      select (ctabla)
      dbsetorder(dnidic->order)
      dbgotop()
      while buscar(cbusca,dnidic->order)
         nrlock()
         replace &cfield with crepla
         creg+= AllTrim(Alias())+"-"+AllTrim(Str(Recno()))+"-"+AllTrim(cField)+"/"
         say(Alias()+"->"+Str(Recno()),24,00)
         work()
         if !empty(dnidic->tablarel)
            rtabla:= allTrim(dnidic->tablarel)
            rbusca:= &(allTrim(dnidic->buscarela))
            rfield:= alltrim(dnidic->camporela)
            rrepla:= &(dnidic->exprerela)
            select (rtabla)
            dbsetorder(dnidic->orderrela)
            dbgotop()
            buscar(rbusca,dnidic->orderrela)
            While !Eof() .and. left(&(indexkey()),len(rbusca))==rbusca
               nrlock()
               replace &rfield with rrepla
               creg+= AllTrim(Alias())+"-"+AllTrim(Str(Recno()))+"-"+AllTrim(cField)+"/"
               say(Alias()+"->"+Str(Recno()),24,00)
               dbskip()
               work()
            EndDo
         endif
         select (ctabla)
      enddo
      Select dnidic
      skip
   endDo
   Select AudiDni
   field->registros:= creg
   dbunlockAll()
   dbCommitAll()
endif
close data
Return

function buscar(cBusca,Ord)
if ord==0
   Locate Rest For &(cBusca)
   Rta:= Found()
else
   rta:= dbSeek(cbusca,.f.)
endif
return rta
