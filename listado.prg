
carred(.f.)

nuse("cartas\clientes.dbf",{},.t.,.t.)
nuse("cartas\clicar.dbf",{},.f.,.t.)
//clicar->(ndbzap())

select mae_cli
dbsetorder(1)
dbgotop()
dbseek(18573550,.f.)
dbskip()
while !eof()
   xdni := codigo
   xsen:= .t.
   while .t.
      if bcaj_tar->(cmpreturn(xdni,,1,.f.))
         xsen:= .f.
         exit
      endif
      if caj_tarj->(cmpreturn(xdni,,1,.f.))
         xsen:= .f.
         exit
      endif
      xcantcred:= 0
      xtarjs:= tarjetas->(cmpreturn(xdni,,1,.f.))
      btarjs:= btarjeta->(cmpreturn(xdni,,1,.f.))
      xcres:= mae_Cred->(cmpreturn(xdni,,1,.f.))
      xcreg:= mae_Cred->(cmpreturn(xdni,,2,.f.))
      if !(xtarjs .or. btarjs .or. xcres .or. xcreg)
         xsen:= .f.
         exit
      endif
      if xcres
         mae_cred->(dbSetOrder(1))
         mae_Cred->(cmpreturn(xdni,,1,.f.))
         while mae_Cred->(!eof() .and. CODSOLIC==xdni)
            if year(mae_cred->fecalta)>=2002
               xsen:= .f.
               exit
            endif
            if caj_cred->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
               xsen:= .f.
               exit
            endif
            mae_cred->(dbskip())
         enddo
         if !xsen
            exit
         endif
      endif
      if xcreg
         mae_cred->(dbSetOrder(2))
         mae_Cred->(cmpreturn(xdni,,2,.f.))
         while mae_Cred->(!eof() .and. CODGARA==xdni)
            if year(mae_cred->fecalta)>=2002
               xsen:= .f.
               exit
            endif
            if caj_cred->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
               xsen:= .f.
               exit
            endif
            mae_cred->(dbskip())
         enddo
         mae_cred->(dbSetOrder(1))
         if !xsen
            exit
         endif
      endif
      exit
   enddo
   if xsen
      //veo el seven de 30 dias
      if verseven(xdni)
         xsen:= .f.
      endif
   endif
   if xsen
      clientes->(ndbAppend())
      clientes->fecha     := myDate()
      clientes->nombre    := mae_cli->nombre
      clientes->codigo    := mae_cli->codigo
      clientes->apecas    := mae_cli->apecas
      clientes->estciv    := mae_cli->estciv
      clientes->sexo      := mae_cli->sexo
      clientes->fecnac    := mae_cli->fecnac
      clientes->tipodoc   := mae_cli->tipodoc
      clientes->domicilio := mae_cli->domicilio
      clientes->barrio    := mae_cli->barrio
      barrios->(cmpreturn(mae_cli->barrio,,1,.f.))
      clientes->nombarrio := barrios->descrip
      clientes->codpost   := alltrim(str(mae_cli->codpost))
      clientes->telefono  := mae_cli->telefono
      clientes->localidad := mae_cli->localidad
      clientes->email     := mae_cli->email
      clientes->motivo    := "PROMOCION"
      clicar->(ndbAppend())
      clicar->nombre    := mae_cli->nombre
      clicar->codigo    := mae_cli->codigo
      clicar->apecas    := mae_cli->apecas
      clicar->estciv    := mae_cli->estciv
      clicar->sexo      := mae_cli->sexo
      clicar->fecnac    := mae_cli->fecnac
      clicar->tipodoc   := mae_cli->tipodoc
      clicar->domicilio := mae_cli->domicilio
      clicar->barrio    := mae_cli->barrio
      barrios->(cmpreturn(mae_cli->barrio,,1,.f.))
      clicar->nombarrio := barrios->descrip
      clicar->codpost   := alltrim(str(mae_cli->codpost))
      clicar->telefono  := mae_cli->telefono
      clicar->localidad := mae_cli->localidad
      clicar->email     := mae_cli->email
      clicar->motivo    := "PROMOCION"
   endif
   skip
enddo
dbunlockall()
dbcommitall()
return

Function verseven(xDni)
local mdni,xsexo,rta:= .f.,xx:= 0
mDni:= rdni(xDni,@xsexo)

cantseven:= iSeven(val(mdni),xsexo,date()-30,.t.,5)
if cantseven[1]<0
   //si hay error entonces considero lo peor,
   //que esta en el seven
   rta:= .t.
else
   if cantseven[1]+cantseven[2]>0
      rta:= .t.
   endif
endif
Return rta


Function rdni(x,xsexo)
local rdni
rdni := val(mae_cli->(cmpreturn(x,{||xsexo:=sexo, DNI},1,.f.,.t.)))
if empty(rdni)
   rdni:= x
endif
if !xsexo$"MF"
   xsexo:= nil
endif
return strzero(rdni,8)
