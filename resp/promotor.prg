#include "print.ch"

Local campos:={},descris:={},indices:={}
local control:={".F.",".F.",".F.   ",".F.  "}

carred(.f.)

nuse("divcred",{"div"},.t.,.t.)

Cls
aAdd(campos,'{"CODIGO"         ,"M"  ,".f.",".f."}')
aAdd(campos,'{"NOMBRE"         ,"M"  ,".f.",".F."}')

aAdd(descris,'{"DNI"            ,""    ,"99999999"}')
aAdd(descris,'{"NOMBRE"         ,""    ,"@!"      }')

While .t.
   cls
   xxop:= Confirm("consulta por...",{"GRILLA","NOMBRE","DOCUMENTO"},5,5,"M")
   do case
   case xxop==0
      exit
   case xxop==1
      //GRILLA
      select mae_cli
      set order to 1
      indices:= {}
      aAdd(Indices,'{"DOCUM."      ,  "MAE_CLI1"     ,.F.,.F.}')
      aAdd(Indices,'{"NOMBRE"      ,  "MAE_CLI2"     ,.F.,.F.}')
      AbmInSitu(Campos,Descris,Indices,Control,6,1,22,MaxCol()-1)
   case xxop==2
      //por nombre
      xnombre:= space(40)
      xapellido:= space(40)
      @ 10,10 SAY "NOMBRE..:" Get xnombre Picture "@!"
      @ 11,10 SAY "APELLIDO:" Get xapellido Picture "@!" valid !empty(xapellido)
      read
      if lastkey()==27
         loop
      endif
      select mae_cli
      xnombre:= alltrim(xnombre)
      xapellido:= alltrim(xapellido)
      mae_cli->(dbSetOrder(2))
      mae_cli->(dbSeek(xapellido,.t.))
      jj:= len(xapellido)
      tmp1:= getnomdbfaux("tmpp",".NTX")
      index on nombre to (tmp1) while left(nombre,jj)==xapellido for empty(xnombre) .or. xnombre$nombre

      indices:= {}
      aAdd(Indices,'{"NOMBRE"      ,  "TEMPO"     ,.F.,.F.}')
      AbmInSitu(Campos,Descris,Indices,Control,6,1,22,MaxCol()-1)
      rrr:= recno()
      close index
      ferase(tmp1)
      set index to mae_cli1,mae_cli2
      dbgoto(rrr)
   case xxop==3
      //por documento
      xdni:= 0
      @ 10,10 SAY "DNI:" Get xdni Picture "99999999"
      read
      if lastkey()==27
         loop
      endif
      select mae_cli
      mae_cli->(dbSetOrder(1))
      if !mae_cli->(dbSeek(xdni,.f.))
         Error("DNI NO REGISTRADO")
         Loop
      endif
   endcase
   xxdni:= mae_cli->CODIGO
   //busco creditos activos
   startprn(.t.)
   ?
   ? 'Nombre:',mae_cli->nombre
   ? 'Domicilio:',mae_cli->domicilio
   ? 'ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ'
   ? 'Detalle de Creditos como solicitante:'
   mae_cred->(dbSetOrder(1))
   mae_cred->(dbSeek(xxdni,.f.))
   while mae_cred->(!Eof() .and. codsolic==xxdni)
      xcred:= mae_cred->(codop+str(nrocred))
      if divcred->(dbSeek(xcred,.f.))
         if divcred->empresa==1
            ? "Credito ",xcred,"  Facil"
         else
            ? "Credito ",xcred,"  Credit Rapid"
         endif
      else
         if mae_cred->cuotadeu > 0
            if caj_cred->(dbSeek(xcred,.f.))
               if empty(caj_cred->cancela)
                  if caj_cred->abogado==0
                     ? "Credito ",xcred,"   Fama"
                  else
                     abogado->(dbSeek(caj_cred->abogado,.f.))
                     ? "Credito ",xcred,"   Abogado:",alltrim(abogado->nombre),abogado->domicilio
                  endif
               endif
            else
               ? "Credito ",xcred,"   Fama"
            endif
         endif
      endif
      mae_cred->(dbskip())
   enddo
   ? 'ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ'
   ? 'Detalle de Creditos como garante:'
   mae_cred->(dbSetOrder(2))
   mae_cred->(dbSeek(xxdni,.f.))
   while mae_cred->(!Eof() .and. codgara==xxdni)
      xcred:= mae_cred->(codop+str(nrocred))
      if divcred->(dbSeek(xcred,.f.))
         if divcred->empresa==1
            ? "Gar.Credito ",xcred,"  Facil"
         else
            ? "Gar.Credito ",xcred,"  Credit Rapid"
         endif
      else
         if mae_cred->cuotadeu > 0
            if caj_cred->(dbSeek(xcred,.f.))
               if empty(caj_cred->cancela)
                  if caj_cred->abogado==0
                     ? "Gar.Credito ",xcred,"   Fama"
                  else
                     abogado->(dbSeek(caj_cred->abogado,.f.))
                     ? "Gar.Credito ",xcred,"   Abogado:",alltrim(abogado->nombre),abogado->domicilio
                  endif
               endif
            else
               ? "Gar.Credito ",xcred,"   Fama"
            endif
         endif
      endif
      mae_cred->(dbskip())
   enddo
   ? 'ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ'
   ? 'Detalle de Tarjetas:'
   select tarjetas
   set order to 1
   dbSeek(xxdni,.f.)
   while tarjetas->(!eof() .and. dni==xxdni)
      if caj_tarj->(dbSeek(tarjetas->titular,.f.))
         if empty(caj_tarj->cancela)
            if caj_tarj->Abogado==0
               ? "Tarj.",tarjetas->ntarj,"    Fama"
            else
               abogado->(dbSeek(caj_tarj->abogado,.f.))
               ? "Tarj.",tarjetas->ntarj,"   Abogado:",alltrim(abogado->nombre),abogado->domicilio
            endif
         endif
      else
         if tarjetas->ntarj = "10"
            ? "Tarj.",tarjetas->ntarj,"    Facil"
         else
            ? "Tarj.",tarjetas->ntarj,"    Credit Rapid"
         endif
      endif
      tarjetas->(dbSkip())
   enddo
   eject
   endprn()
enddo

