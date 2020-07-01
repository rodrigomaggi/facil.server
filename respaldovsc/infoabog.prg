#include "print.ch"
#include "inkey.ch"

Procedure AbmInfoAbog()
local ok8
if !n_Login()
   Return
endif
if !Autorizado("ACJUD")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
While .t.
   nRecu(3,5,24,78)
   xct:= " "
   xdni:= 0
   xcodop:= "   "
   xnumero:= 0
   xtarjeta:= space(19)
   @ 4,6 Say "[C]redito/[T]arjeta:" get xCT Picture "!" valid xCT$"CT"
   @ 5,6 Say "DNI....:" get xdni Picture "99999999" valid {|| AyuCli(@xdni), if(xCT=="C",verCredito(xDni,@xnumero,@xCodop),nil), .t. }
   @ 6,6 Say "CREDITO:" get xcodop picture "@!"          when xCT=="C" Valid ayudaCred(@xnumero,@xCodop,1)
   @ 7,6 Say "NUMERO.:" get xnumero picture "9999999999" when !empty(xcodop) Valid ayudaCred(@xnumero,@xCodop,2)
   read
   if lastkey()==K_ESC
      exit
   endif
   xbuscar:= ""
   xAj:= .f.
   if empty(xcodop)
      //busco tarjeta
      xnumero:= 0
      if tarjetas->(cmpreturn(xdni,,1,.f.))
         xtarjeta:= tarjetas->ntarj
         xAJ:= en_ajt(xdni) .and. (!empty(caj_tarj->fec2) .or. !empty(caj_tarj->fec3))
         xbuscar:= xtarjeta+xcodop+str(xnumero,10)
      endif
   else
      //busco credito
      xtarjeta:= space(19)
      if mae_cred->(cmpreturn(xcodop+str(xnumero,10),,3,.f.))
         xdni:= mae_cred->codsolic
         xAj:= en_ajc(xcodop,xnumero) .and. (!empty(caj_cred->fec2) .or. !empty(caj_cred->fec3))
         xbuscar:= xtarjeta+xcodop+str(xnumero,10)
      endif
   endif
   if !xAj
      Error("Credito o Tarjeta","No esta en accion judicial","verifique!!!")
      Loop
   endif
   mae_cli->(cmpreturn(xdni,,1,.f.))
   @ 5,30 Say mae_cli->nombre
   @ 4,30 Say " F8 - Informes "
   //busco informes anteriores del credito o tarjeta
   xfecinfo:= ctod('')
   axjuzgado:= 0
   fxjuzgado:= ctod('')
   xexpediente:= space(12)
   axfecha:= ctod('')
   xdato01:= " "
   axdato01:= " "
   fdato01:= ctod('')
   xdato02:= " "
   axdato02:= " "
   fdato02:= ctod('')
   xdato03:= " "
   axdato03:= " "
   fdato03:= ctod('')
   xdato04:= " "
   axdato04:= " "
   fdato04:= ctod('')
   xdato05:= " "
   axdato05:= " "
   fdato05:= ctod('')
   xdato06:= " "
   axdato06:= " "
   fdato06:= ctod('')
   xdato07:= " "
   axdato07:= " "
   fdato07:= ctod('')
   xdato08:= " "
   axdato08:= " "
   fdato08:= ctod('')
   xdato09:= " "
   axdato09:= " "
   fdato09:= ctod('')
   xdato10:= " "
   axdato10:= " "
   fdato10:= ctod('')
   xdato11:= " "
   axdato11:= " "
   fdato11:= ctod('')
   xdato12:= " "
   axdato12:= " "
   fdato12:= ctod('')
   xdato13:= " "
   axdato13:= " "
   fdato13:= ctod('')
   xdato14:= " "
   axdato14:= " "
   fdato14:= ctod('')
   xdato15:= " "
   axdato15:= " "
   fdato15:= ctod('')
   axMonto:= 0
   fxMonto:= ctod('')
   infabog->(dbSetOrder(1))
   if infabog->(dbSeek(xbuscar,.f.))
      while infabog->(!Eof() .and. xbuscar == tarjeta+codop+str(nrocredito))
         if infabog->fecha > axfecha
            axfecha:= infabog->fecha
         endif
         if !empty(infabog->dato01)
            axdato01:= infabog->dato01
            fdato01:= infabog->fecha
         endif
         if !empty(infabog->dato02)
            axdato02:= infabog->dato02
            fdato02:= infabog->fecha
         endif
         if !empty(infabog->dato03)
            axdato03:= infabog->dato03
            fdato03:= infabog->fecha
         endif
         if !empty(infabog->dato04)
            axdato04:= infabog->dato04
            fdato04:= infabog->fecha
         endif
         if !empty(infabog->dato05)
            axdato05:= infabog->dato05
            fdato05:= infabog->fecha
         endif
         if !empty(infabog->dato06)
            axdato06:= infabog->dato06
            fdato06:= infabog->fecha
         endif
         if !empty(infabog->dato07)
            axdato07:= infabog->dato07
            fdato07:= infabog->fecha
         endif
         if !empty(infabog->dato08)
            axdato08:= infabog->dato08
            fdato08:= infabog->fecha
         endif
         if !empty(infabog->dato09)
            axdato09:= infabog->dato09
            fdato09:= infabog->fecha
         endif
         if !empty(infabog->dato10)
            axdato10:= infabog->dato10
            fdato10:= infabog->fecha
         endif
         if !empty(infabog->dato11)
            axdato11:= infabog->dato11
            fdato11:= infabog->fecha
         endif
         if !empty(infabog->dato12)
            axdato12:= infabog->dato12
            fdato12:= infabog->fecha
         endif
         if !empty(infabog->dato13)
            axdato13:= infabog->dato13
            fdato13:= infabog->fecha
         endif
         if !empty(infabog->dato14)
            axdato14:= infabog->dato14
            fdato14:= infabog->fecha
         endif
         if !empty(infabog->dato15)
            axdato15:= infabog->dato15
            fdato15:= infabog->fecha
         endif
         if !empty(infabog->nrosecreta)
            axjuzgado:= infabog->nrosecreta
            fxjuzgado:= infabog->fecha
	    xexpediente:= infabog->expediente
         endif
         if !empty(infabog->montodeman)
            axMonto:= infabog->montodeman
            fxMonto:= infabog->fecha
         endif
         if !empty(infabog->fechainfo)
            xfecinfo := infabog->fechainfo
         endif
         infabog->(dbSkip())
      enddo
   endif
   //fin busco datos
   xjuzgado:= 0
   //xjuzgado:= axjuzgado
   xfecha:= myDate()
   xfecha01:= ctod('')
   xfecha02:= ctod('')
   xfecha03:= ctod('')
   xfecha04:= ctod('')
   xfecha05:= ctod('')
   xfecha06:= ctod('')
   xfecha07:= ctod('')
   xfecha08:= ctod('')
   xfecha09:= ctod('')
   xfecha10:= ctod('')
   xfecha11:= ctod('')
   xfecha12:= ctod('')
   xfecha13:= ctod('')
   xfecha14:= ctod('')
   xfecha15:= ctod('')
   xobs1:= xobs2:= xobs3:= space(60)
   xmonto:= 0
   SECRETAR->(cmpReturn(axjuzgado,,1,.f.))
   say(secretar->(STR(JUZGADO)+'-'+SECRETARIA),09,50)
   @ 08,6 Say "Fecha Informe.........:("+dtoc(axfecha)+")" get xfecha
   @ 09,6 Say "Juzgado / Secretaria..:("+str(axjuzgado,4)+"- "+dtoc(fxjuzgado)+")" get xjuzgado picture "9999" valid {|| rta:= (xjuzgado==0 .and. axjuzgado<>0) .or. ayuJuzgado(xjuzgado),say(secretar->(STR(JUZGADO)+'-'+SECRETARIA),09,50),rta}
   @ 10,60 Say "Exp:" Get xExpediente valid !empty(xexpediente) when xjuzgado<>0
   @ 10,6 Say "Fec. pedido de Informe:" get xfecinfo valid empty(xfecinfo) .or. xfecinfo>=myDate()
   nrow:= 11
   ncol:= 6
   ncol2:= 63
   codvali->(dbgotop())
   while !codvali->(Eof())
      do case
      case codvali->cod==01
         @ nrow,ncol Say codvali->descrip+":("+axdato01+"   - "+dtoc(fdato01)+")" get xdato01  picture "!" valid xdato01$" SN"
         @ nrow,ncol2 Get xFecha01 valid !empty(xFecha01) when !empty(xdato01)
         nrow++
      case codvali->cod==02
         @ nrow,ncol Say codvali->descrip+":("+axdato02+"   - "+dtoc(fdato02)+")" get xdato02 picture "!" valid xdato02$" SN"
         @ nrow,ncol2 Get xFecha02 valid !empty(xFecha02) when !empty(xdato02)
         nrow++
      case codvali->cod==03
         @ nrow,ncol Say codvali->descrip+":("+axdato03+"   - "+dtoc(fdato03)+")" get xdato03 picture "!" valid xdato03$" SN"
         @ nrow,ncol2 Get xFecha03 valid !empty(xFecha03) when !empty(xdato03)
         nrow++
      case codvali->cod==04
         @ nrow,ncol Say codvali->descrip+":("+axdato04+"   - "+dtoc(fdato04)+")" get xdato04 picture "!" valid xdato04$" SN"
         @ nrow,ncol2 Get xFecha04 valid !empty(xFecha04) when !empty(xdato04)
         nrow++
      case codvali->cod==05
         @ nrow,ncol Say codvali->descrip+":("+axdato05+"   - "+dtoc(fdato05)+")" get xdato05 picture "!" valid xdato05$" SN"
         @ nrow,ncol2 Get xFecha05 valid !empty(xFecha05) when !empty(xdato05)
         nrow++
      case codvali->cod==06
         @ nrow,ncol Say codvali->descrip+":("+axdato06+"   - "+dtoc(fdato06)+")" get xdato06 picture "!" valid xdato06$" SN"
         @ nrow,ncol2 Get xFecha06 valid !empty(xFecha06) when !empty(xdato06)
         nrow++
      case codvali->cod==07
         @ nrow,ncol Say codvali->descrip+":("+axdato07+"   - "+dtoc(fdato07)+")" get xdato07 picture "!" valid xdato07$" SN"
         @ nrow,ncol2 Get xFecha07 valid !empty(xFecha07) when !empty(xdato07)
         nrow++
      case codvali->cod==08
         @ nrow,ncol Say codvali->descrip+":("+axdato08+"   - "+dtoc(fdato08)+")" get xdato08 picture "!" valid xdato08$" SN"
         @ nrow,ncol2 Get xFecha08 valid !empty(xFecha08) when !empty(xdato08)
         nrow++
      case codvali->cod==09
         @ nrow,ncol Say codvali->descrip+":("+axdato09+"   - "+dtoc(fdato09)+")" get xdato09 picture "!" valid xdato09$" SN"
         @ nrow,ncol2 Get xFecha09 valid !empty(xFecha09) when !empty(xdato09)
         nrow++
      case codvali->cod==10
         @ nrow,ncol Say codvali->descrip+":("+axdato10+"   - "+dtoc(fdato10)+")" get xdato10 picture "!" valid xdato10$" SN"
         @ nrow,ncol2 Get xFecha10 valid !empty(xFecha10) when !empty(xdato10)
         nrow++
      case codvali->cod==11
         @ nrow,ncol Say codvali->descrip+":("+axdato11+"   - "+dtoc(fdato11)+")" get xdato11 picture "!" valid xdato11$" SN"
         @ nrow,ncol2 Get xFecha11 valid !empty(xFecha11) when !empty(xdato11)
         nrow++
      case codvali->cod==12
         @ nrow,ncol Say codvali->descrip+":("+axdato12+"   - "+dtoc(fdato12)+")" get xdato12 picture "!" valid xdato12$" SN"
         @ nrow,ncol2 Get xFecha12 valid !empty(xFecha12) when !empty(xdato12)
         nrow++
      case codvali->cod==13
         @ nrow,ncol Say codvali->descrip+":("+axdato13+"   - "+dtoc(fdato13)+")" get xdato13 picture "!" valid xdato13$" SN"
         @ nrow,ncol2 Get xFecha13 valid !empty(xFecha13) when !empty(xdato13)
         nrow++
      case codvali->cod==14
         @ nrow,ncol Say codvali->descrip+":("+axdato14+"   - "+dtoc(fdato14)+")" get xdato14 picture "!" valid xdato14$" SN"
         @ nrow,ncol2 Get xFecha14 valid !empty(xFecha14) when !empty(xdato14)
         nrow++
      case codvali->cod==15
         @ nrow,ncol Say codvali->descrip+":("+axdato15+"   - "+dtoc(fdato15)+")" get xdato15 picture "!" valid xdato15$" SN"
         @ nrow,ncol2 Get xFecha15 valid !empty(xFecha15) when !empty(xdato15)
         nrow++
      endcase
      codvali->(dbskip())
   EndDo
   @ nrow,6 Say "Obs:" Get xObs1
   nrow++
   @ nrow,6 Say "    " Get xObs2
   nrow++
   @ nrow,6 Say "    " Get xObs3
   nrow++
   ok8:= setkey(K_F8,{|| lstInformeAbo(xbuscar,xdni)})
   read
   setkey(K_F8,ok8)
   if lastkey()==K_ESC
      Loop
   endif
   //controlo los datos
   xxok:= .t.
   xxobs:= ""
   aCod:= Array(15)
   for x:= 1 to 15
      xmacro:= 'xdato'+strtran(str(x,2),' ','0')
      axmacro:= 'axdato'+strtran(str(x,2),' ','0')
      resu:= &xmacro
      if empty(resu)
         resu:= &axmacro
      endif
      aCod[x]:= resu
   endfor
   xxok:= valicod(aCod)
   if !xxok
      xxobs:= "Error de datos"
      error(xxobs,"VERIFIQUE!!!")
      Loop
   endif
   //fin control de datos
   if confirm("Confirma datos:",{"Si","No"})==1
      //grabo informe
      infabog->(ndbappend())
      infabog->fecha     := xfecha
      infabog->dni       := xdni
      infabog->tarjeta   := xtarjeta
      infabog->codop     := xcodop
      infabog->nrocredito:= xnumero
      infabog->nrosecreta:= xjuzgado
      infabog->expediente:= xexpediente
      infabog->montodeman:= xmonto
      infabog->fechainfo := xfecinfo
      infabog->obs1      := xobs1
      infabog->obs2      := xobs2
      infabog->obs3      := xobs3
      aFechas:= {}
      for x:= 1 to 15
         xmacro:= 'xfecha'+strtran(str(x,2),' ','0')
         xxxFecha:= &xmacro
         if !empty(xxxFecha)
            aAdd(aFechas,{xxxFecha,x})
         endif
      endfor
      aFechas:= aSort(aFechas,,,{|x,y| x[1]<y[1]})
      xxx:= 1
      while xxx<=len(aFechas)
         xxxFecha:= afechas[xxx,1]
         //grabo informe
         infabog->(ndbappend())
         infabog->fecha     := xxxfecha
         infabog->dni       := xdni
         infabog->tarjeta   := xtarjeta
         infabog->codop     := xcodop
         infabog->nrocredito:= xnumero
         infabog->nrosecreta:= xjuzgado
         infabog->fechainfo := xfecinfo
         while xxx<=len(aFechas) .and. xxxFecha==afechas[xxx,1]
            x:= aFechas[xxx,2]
            if x==1
               infabog->dato01    := xdato01
            endif
            if x==2
               infabog->dato02    := xdato02
            endif
            if x==3
               infabog->dato03    := xdato03
            endif
            if x==4
               infabog->dato04    := xdato04
            endif
            if x==5
               infabog->dato05    := xdato05
            endif
            if x==6
               infabog->dato06    := xdato06
            endif
            if x==7
               infabog->dato07    := xdato07
            endif
            if x==8
               infabog->dato08    := xdato08
            endif
            if x==9
               infabog->dato09    := xdato09
            endif
            if x==10
               infabog->dato10    := xdato10
            endif
            if x==11
               infabog->dato11    := xdato11
            endif
            if x==12
               infabog->dato12    := xdato12
            endif
            if x==13
               infabog->dato13    := xdato13
            endif
            if x==14
               infabog->dato14    := xdato14
            endif
            if x==15
               infabog->dato15    := xdato15
            endif
            xxx++
         enddo
      enddo
   endif
enddo
Return

Function ayuJuzgado(x)

local rta:=  SECRETAR->(cmpReturn(x,,1,.f.))
if !rta
   ayuda2("NRO JUZGADO SECRETARIA","STR(NRO)+'¦'+STR(JUZGADO)+'¦'+SECRETARIA","STR(NRO)","SECRETAR",{{"Código:",1}})
endif
return rta


Function valiCod(aCod)
local rta:= .t.
local x
local y
/*
valor  S puede estar o no
       O obligatorio
       N no puede estar
rta    .t. codigos validos
       .f. codigos invalidos
si x esta en con 'SN ' no puede estar con y
*/
for x:= 1 to len(aCod)
   for y:= 1 to len(aCod)
      if x<>y
         if cuadrval->(dbSeek(str(x,5)+str(y,5),.f.))
            do case
            case aCod[x]=='S'
               do case
               case cuadrval->valor=='O'
                  //rta:= aCod[y]$'S'
                  rta:= .t.
                  aCod[y]:= .t.
                  xmacro:= 'xdato'+strtran(str(y,2),' ','0')+' := "S"'
                  jjj:= &xmacro
               case cuadrval->valor=='S'
                  rta:= .t.
               case cuadrval->valor=='N'
                  rta:= aCod[y]$'N '
               endcase
            case aCod[x]=='N'
               do case
               case cuadrval->valor=='O'
                  rta:= .t.
               case cuadrval->valor=='S'
                  rta:= .t.
               case cuadrval->valor=='N'
                  rta:= .t.
               endcase
            case aCod[x]==' '
               do case
               case cuadrval->valor=='O'
                  rta:= .t.
               case cuadrval->valor=='S'
                  rta:= .t.
               case cuadrval->valor=='N'
                  rta:= .t.
               endcase
            endcase
         endif
         if !rta
            exit
         endif
      endif
   endfor
   if !rta
      exit
   endif
endfor
return rta

Function CuadroValida()
local scr:= saveScreen()
local aStru:= {}
Local aDatos:= {}
Local aIndices:= {}
Local cantValor:= 0
local ok8
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
aAdd(aStru,{'CValor','C',7,0})
aAdd(aStru,{'Alias','C',3,0})
aAdd(aDatos,{"Codigo" ,"V","Alias" ,"@!"  ,".T.",".T." ,Nil   })
codvali->(dbGotop())
while codvali->(!Eof())
   codvali->(aAdd(aStru,{'Valor'+StrTran(Str(cod,2),' ','0'),'C',1,0}))
   codvali->(aAdd(aDatos,{Alias ,"M","Valor"+StrTran(Str(cod,2)," ","0"),"!"  ,"Valor"+StrTran(Str(cod,2)," ","0")+"<>'-'","Valor"+StrTran(Str(cod,2)," ","0")+"$'SNO'" ,Nil   }))
   cantValor++
   codvali->(dbSkip())
EndDo
tdbf:= getnomdbfaux("CV")
dbCreate(tdbf,aStru)
nuse(tdbf,{},.f.,.t.,,"CV")
codvali->(dbGotop())
while codvali->(!Eof())
   cv->(ndbappend())
   cv->cvalor:= codvali->('Valor'+StrTran(Str(cod,2),' ','0'))
   cv->alias:= codvali->alias
   codvali->(dbSkip())
EndDo
cv->(dbGotop())
While cv->(!Eof())
   xcodx:= val(right(cv->cvalor,2))
   For jj:= 3 to cantvalor+3
      xcody:= val(right(cv->(FieldName(jj)),2))
      if cuadrval->(dbSeek(str(xcodx,5)+str(xcody,5),.f.))
         xvalAct:= cuadrval->valor
      else
         xvalAct:= '-'
      endif
      cv->(FieldPut(jj,xvalact))
   EndFor
   cv->(FieldPut(FieldPos(cv->cvalor),'-'))
   cv->(dbSkip())
enddo
cv->(dbGotop())
ok8:= setkey(K_F8,{|| ayucodigo()})
cv->(abmTabla(5,,,,aDatos,0,{|| .f.},nil,{|| .f.}))
setkey(K_F8,ok8)
cv->(dbGotop())
While cv->(!Eof())
   xcodx:= val(right(cv->cvalor,2))
   For jj:= 3 to cantvalor+3
      xcody:= val(right(cv->(FieldName(jj)),2))
      if cuadrval->(dbSeek(str(xcodx,5)+str(xcody,5),.f.))
         cuadrval->(nrlock())
         cuadrval->valor:= cv->(FieldGet(jj))
         cuadrval->(dbunlock())
         cuadrval->(dbCommit())
      endif
   EndFor
   cv->(dbSkip())
enddo
restore screen from scr
Return

Function ayucodigo()
local ok8:= setkey(K_F8,{|| .t. })
ayuda2("CODIGO DESCRIPCION","ALIAS+'¦'+DESCRIP",,"CODVALI",1)
setkey(K_F8,ok8)
Return

Function lstInformeAbo(xbuscar,xdni,modo,impre)
   local xfec
   local marg:= space(5)
   ifnil(@modo,0)
   if modo==1
      marg:= ""
   endif
   infabog->(dbSetOrder(1))
   if infabog->(dbSeek(xbuscar,.f.))
      if modo==0
         startprn(impre,1)
         mae_cli->(cmpreturn(xdni,,1,.f.))
         ? marg,"Cliente:",mae_cli->nombre
         ? marg,"Cuenta.:",AllTrim(xbuscar)
      endif
      while infabog->(!Eof() .and. xbuscar == tarjeta+codop+str(nrocredito))
         ? marg,Replicate("-",60)
         ? marg,"Fecha del informe:",infabog->fecha
         if !empty(infabog->nrosecreta)
            SECRETAR->(cmpReturn(infabog->nrosecreta,,1,.f.))
            ? marg,"Juzgado:",secretar->(STR(JUZGADO)+'-'+SECRETARIA)
         endif
	 if !empty(infabog->expediente)
	    ?? " Exp:",infabog->expediente
	 endif
         if !Empty(infabog->(obs1+obs2+obs3))
            ? marg,"Observaciones:"
         endif
         if !empty(infabog->obs1)
            ? marg,infabog->obs1
         endif
         if !empty(infabog->obs2)
            ? marg,infabog->obs2
         endif
         if !empty(infabog->obs3)
            ? marg,infabog->obs3
         endif
         if !empty(infabog->dato01)
            codvali->(cmpreturn(01,,1,.f.))
            ? marg,padr(codvali->(alltrim(descrip)),40,".")+":",infabog->dato01
         endif
         if !empty(infabog->dato02)
            codvali->(cmpreturn(02,,1,.f.))
            ? marg,padr(codvali->(alltrim(descrip)),40,".")+":",infabog->dato02
         endif
         if !empty(infabog->dato03)
            codvali->(cmpreturn(03,,1,.f.))
            ? marg,padr(codvali->(alltrim(descrip)),40,".")+":",infabog->dato03
         endif
         if !empty(infabog->dato04)
            codvali->(cmpreturn(04,,1,.f.))
            ? marg,padr(codvali->(alltrim(descrip)),40,".")+":",infabog->dato04
         endif
         if !empty(infabog->dato05)
            codvali->(cmpreturn(05,,1,.f.))
            ? marg,padr(codvali->(alltrim(descrip)),40,".")+":",infabog->dato05
         endif
         if !empty(infabog->dato06)
            codvali->(cmpreturn(06,,1,.f.))
            ? marg,padr(codvali->(alltrim(descrip)),40,".")+":",infabog->dato06
         endif
         if !empty(infabog->dato07)
            codvali->(cmpreturn(07,,1,.f.))
            ? marg,padr(codvali->(alltrim(descrip)),40,".")+":",infabog->dato07
         endif
         if !empty(infabog->dato08)
            codvali->(cmpreturn(08,,1,.f.))
            ? marg,padr(codvali->(alltrim(descrip)),40,".")+":",infabog->dato08
         endif
         if !empty(infabog->dato09)
            codvali->(cmpreturn(09,,1,.f.))
            ? marg,padr(codvali->(alltrim(descrip)),40,".")+":",infabog->dato09
         endif
         if !empty(infabog->dato10)
            codvali->(cmpreturn(10,,1,.f.))
            ? marg,padr(codvali->(alltrim(descrip)),40,".")+":",infabog->dato10
         endif
         if !empty(infabog->dato11)
            codvali->(cmpreturn(11,,1,.f.))
            ? marg,padr(codvali->(alltrim(descrip)),40,".")+":",infabog->dato11
         endif
         if !empty(infabog->dato12)
            codvali->(cmpreturn(12,,1,.f.))
            ? marg,padr(codvali->(alltrim(descrip)),40,".")+":",infabog->dato12
         endif
         if !empty(infabog->dato13)
            codvali->(cmpreturn(13,,1,.f.))
            ? marg,padr(codvali->(alltrim(descrip)),40,".")+":",infabog->dato13
         endif
         if !empty(infabog->dato14)
            codvali->(cmpreturn(14,,1,.f.))
            ? marg,padr(codvali->(alltrim(descrip)),40,".")+":",infabog->dato14
         endif
         if !empty(infabog->dato15)
            codvali->(cmpreturn(15,,1,.f.))
            ? marg,padr(codvali->(alltrim(descrip)),40,".")+":",infabog->dato15
         endif
         infabog->(dbSkip())
      enddo
      ? marg,Replicate("-",60)
      if modo==0
         eject
         endprn()
      endif
   endif
Return

Function NotaParaAbogado()
xAbogado:= 0
while .t.
   xfec1:= xfec2:= myDate()
   nRecu(5,5,10,70)
   @ 6,6 Say "ABOGADO....:" color ngetcolor(6) Get xAbogado  Picture "999" Valid AyuAbogado(@xAbogado)
   Read
   if lastkey()==27
      exit
   endif
   h:= 1
   startprn(,1)
   caj_cred->(dbGoTop())
   While caj_cred->(!Eof())
      if !caj_cred->propio$NOPROPIO .and. caj_cred->(abogado==xabogado .and. empty(cancela) .and. empty(fec3) .and. !empty(fec2))
         titNotaParaAbogado(@h)
         mae_cred->(cmpReturn(caj_cred->(codop+Str(nroCred)),,3,.f.))
         setcomp(.t.)
         ? "         ",mae_cli->(cmpreturn(mae_cred->codsolic,{|| nombre},1,.f.)),str(mae_cred->codsolic),padr(alltrim(caj_cred->codop)+"/"+alltrim(str(caj_cred->nrocred)),19)
	 ?? "",caj_cred->fec2
         //buscar ultimo pago luego de fec2
         xup:= ctod('')
         cta_cte->(dbSetOrder(1))
         cta_cte->(dbSeek(caj_cred->(codop+str(nrocred,10)),.t.))
         while cta_cte->(!Eof() .and. codop==caj_cred->codop .and. nrocred==caj_cred->nrocred)
            if cta_cte->codint==2 .and. cta_cte->fecalt>=caj_cred->fec2
               if cta_cte->fecalt>xup
                  xup:= cta_cte->fecalt
               endif
            endif
            cta_cte->(dbSkip())
         enddo
	 ?? "",xup
         setcomp(.f.)
         nromen:= actrecurso(61)
         mensajes->(ndbAppend())
         mensajes->id:= nromen
         mensajes->FECHA:= myDate()
         mensajes->CODIGO:= mae_cred->codsolic
         mensajes->MENSAJE:= "SOLICITUD DE EXPEDIENTE PARA AUDITORIA - "+alltrim(caj_cred->codop)+"/"+alltrim(str(caj_cred->nrocred))
         mensajes->abogado:= xabogado
      endif
      caj_cred->(dbSkip())
   endDo
   caj_tarj->(dbGoTop())
   While caj_tarj->(!Eof())
      if !caj_tarj->propio$NOPROPIO .and. caj_tarj->(abogado==xabogado .and. empty(cancela) .and. empty(fec3) .and. !empty(fec2))
         titNotaParaAbogado(@h)
         setcomp(.t.)
         ? "         ",mae_cli->(cmpreturn(caj_tarj->titular,{|| nombre},1,.f.)),str(caj_tarj->titular),caj_tarj->ntarj
	 ?? "",caj_tarj->fec2
	 //buscar ultimo pago luego de fec2
	 xup:= ctod("")
         aj_Tarj->(ordSetFocus(1))
         aj_Tarj->(cmpReturn(Str(caj_tarj->titular,8)+DToS(caj_tarj->fec2),,1,.t.))
         While aj_Tarj->(!Eof() .and. Titular==caj_tarj->titular)
            if aj_tarj->codint==2
               xup:= aj_Tarj->fecMov
            Endif
            aj_Tarj->(dbSkip())
         EndDo
	 ?? "",xup
         setcomp(.f.)
         nromen:= actrecurso(61)
         mensajes->(ndbAppend())
         mensajes->id:= nromen
         mensajes->FECHA:= myDate()
         mensajes->CODIGO:= caj_tarj->titular
         mensajes->MENSAJE:= "SOLICITUD DE EXPEDIENTE PARA AUDITORIA - TARJETA"
         mensajes->abogado:= xabogado
      endif
      caj_tarj->(dbSkip())
   endDo
   eject
   endprn()
enddo
Return

Function titNotaParaAbogado(h)
if h==1 .or. prow()>60
   if h>1
      eject
   endif
   ? Empresa,"      Fecha:",myDate()," Hoja:",Str(h++,4)
   ?
   if h==2
      ? "Dr/a:",nNegrita(abogado->nombre)
      ? "   Por favor solicitamos una autorizacion o el metodo para retirar los"
      ? "expedientes de tribunales (todos) para hacer una auditoria."
      ? "   Ojo, cada expediente que entreguen debe tener firmado al costado de"
      ? "este listado para saber que no falta ninguno. Desde ya muchas gracias."
      ? "   Recordar que en Enero no puede faltar ninguno ya que esta la feria"
      ? "de tribunales."
   endif
   setcomp(.t.)
   ? "         ","--------------------------------------------------------------------------------------"
   ? "         ","CLIENTE                                     DNI   CUENTA            PASE JUIC. UL.PAGO"
   ? "         ","--------------------------------------------------------------------------------------"
   setcomp(.f.)
endif
Return



Function LstInfxCred()
xAbogado:= 0
while .t.
   xfec1:= xfec2:= myDate()
   nRecu(5,5,10,70)
   @ 6,6 Say "ABOGADO....:" color ngetcolor(6) Get xAbogado  Picture "999" Valid AyuAbogado(@xAbogado)
   @ 7,6 Say "Fecha desde:" color ngetcolor(6) Get xfec1
   @ 8,6 Say "      hasta:" color ngetcolor(6) Get xfec2 valid xfec2>=xfec1
   Read
   if lastkey()==27
      exit
   endif
   h:= 1
   startprn(,1)
   infabog->(dbSetOrder(1))
   caj_cred->(dbGoTop())
   While caj_cred->(!Eof())
      if caj_cred->(abogado==xabogado .and. empty(cancela) .and. empty(fec3) .and. rangos(fec2,xfec1,xfec2))
         //busco si tiene informe
         xbuscar:= caj_cred->(space(19)+codop+str(nrocred))
         if !infabog->(dbSeek(xbuscar,.f.))
            //credito sin informe
            titInfoAb(@h,xfec1,xfec2)
            mae_cred->(cmpReturn(caj_cred->(codop+Str(nroCred)),,3,.f.))
            ? mae_cli->(cmpreturn(mae_cred->codsolic,{|| nombre},1,.f.)),caj_cred->codop,caj_cred->nrocred
         endif
      endif
      caj_cred->(dbSkip())
   endDo
   infabog->(dbSetOrder(1))
   caj_tarj->(dbGoTop())
   While caj_tarj->(!Eof())
      if caj_tarj->(abogado==xabogado .and. empty(cancela) .and. empty(fec3) .and. rangos(fec2,xfec1,xfec2))
         //busco si tiene informe
         xbuscar:= caj_tarj->(ntarj+space(3)+str(0,10))
         if !infabog->(dbSeek(xbuscar,.f.))
            //credito sin informe
            titInfoAb(@h,xfec1,xfec2)
            ? mae_cli->(cmpreturn(caj_tarj->titular,{|| nombre},1,.f.)),caj_tarj->titular,caj_tarj->ntarj
         endif
      endif
      caj_tarj->(dbSkip())
   endDo
   eject
   endprn()
enddo

Return

Function titInfoAb(h,xfec1,xfec2)
if h==1 .or. prow()>60
   if h>1
      eject
   endif
   ? Empresa,"      Fecha:",myDate()," Hoja:",Str(h++,4)
   ?
   ? "Listado de creditos/tarjetas en abogado sin informes."
   ? "Juicios entre:",xfec1,xfec2,"  Abogado:",abogado->nombre
   ? "---------------------------------------------------------------"
endif
Return

Function LstInfAbog()
xAbogado:= 0
while .t.
   xfec1:= xfec2:= myDate()
   nRecu(5,5,10,70)
   @ 6,6 Say "ABOGADO....:" color ngetcolor(6) Get xAbogado  Picture "999" Valid AyuAbogado(@xAbogado)
   @ 7,6 Say "Fecha desde:" color ngetcolor(6) Get xfec1
   @ 8,6 Say "      hasta:" color ngetcolor(6) Get xfec2 valid xfec2>=xfec1
   Read
   if lastkey()==27
      exit
   endif
   h:= 1
   startprn(,1)
   infabog->(dbSetOrder(1))
   caj_cred->(dbGoTop())
   While caj_cred->(!Eof())
      if caj_cred->(abogado==xabogado .and. empty(cancela) .and. empty(fec3) .and. rangos(fecabog,xfec1,xfec2))
         //busco si tiene informe
         xbuscar:= caj_cred->(space(19)+codop+str(nrocred))
         titInfoAbog(@h,xfec1,xfec2)
         mae_cred->(cmpReturn(caj_cred->(codop+Str(nroCred)),,3,.f.))
         ? mae_cli->(cmpreturn(mae_cred->codsolic,{|| nombre},1,.f.)),caj_cred->codop,caj_cred->nrocred
         if infabog->(dbSeek(xbuscar,.f.))
            lstInformeAbo(xbuscar,Mae_cred->codsolic,1,.t.)
         else
            ?? " Sin Informe"
         endif
      endif
      caj_cred->(dbSkip())
   endDo
   infabog->(dbSetOrder(1))
   caj_tarj->(dbGoTop())
   While caj_tarj->(!Eof())
      if caj_tarj->(abogado==xabogado .and. empty(cancela) .and. empty(fec3) .and. rangos(fecabog,xfec1,xfec2))
         //busco si tiene informe
         xbuscar:= caj_tarj->(ntarj+space(3)+str(0,10))
         titInfoAbog(@h,xfec1,xfec2)
         ? mae_cli->(cmpreturn(caj_tarj->titular,{|| nombre},1,.f.)),caj_tarj->titular,caj_tarj->ntarj
         if infabog->(dbSeek(xbuscar,.f.))
            lstInformeAbo(xbuscar,caj_tarj->codsolic,1,.t.)
         else
            ?? " Sin Informe"
         endif
      endif
      caj_tarj->(dbSkip())
   endDo
   eject
   endprn()
enddo

Return

Function titInfoAbog(h,xfec1,xfec2)
if h==1 .or. prow()>60
   if h>1
      eject
   endif
   ? Empresa,"      Fecha:",myDate()," Hoja:",Str(h++,4)
   ?
   ? "Listado de creditos/tarjetas en abogado"
   ? "Pases a Abogado entre:",xfec1,xfec2,"  Abogado:",abogado->nombre
   ? "---------------------------------------------------------------"
endif
Return


Function LstxFecInfo()
local marg:= space(5)
local xfec1:= myDate()
local xfec2:= myDate()
local xAbogado:= 0
While .t.
   nRecu(5,5,11,70)
   xfec1:= xfec2:= myDate()
   xAbogado:= 0
   @ 6,6 Say "Fecha de informe desde:" color ngetcolor(6) Get xfec1
   @ 7,6 Say "                 hasta:" color ngetcolor(6) Get xfec2
   @10,6 Say "Abogado...............:" color ngetcolor(6) Get xAbogado  Picture "999" Valid AyuAbogado(@xAbogado)
   read
   if lastkey()==27
      exit
   endif
   ij:= " "
   aCondi:= GetCondi(@ij)
   xselec:= space(20)
   stuff(xselec,01,1,aCondi[01])
   stuff(xselec,02,1,aCondi[02])
   stuff(xselec,03,1,aCondi[03])
   stuff(xselec,04,1,aCondi[04])
   stuff(xselec,05,1,aCondi[05])
   stuff(xselec,06,1,aCondi[06])
   stuff(xselec,07,1,aCondi[07])
   stuff(xselec,08,1,aCondi[08])
   stuff(xselec,09,1,aCondi[09])
   stuff(xselec,10,1,aCondi[10])
   stuff(xselec,11,1,aCondi[11])
   stuff(xselec,12,1,aCondi[12])
   stuff(xselec,13,1,aCondi[13])
   stuff(xselec,14,1,aCondi[14])
   stuff(xselec,15,1,aCondi[15])
   h:= 1
   startprn(,1)
   infabog->(dbSetOrder(2))
   infabog->(dbSeek(dtos(xfec1),.t.))
   While infabog->(!Eof() .and. fecha<=xfec2)
      xdni:= infabog->dni
      xok:= .f.
      if empty(infabog->codop)
         xok := caj_tarj->(cmpReturn(xdni,,1,.f.)) .and. caj_tarj->abogado==xAbogado
      else
         xok := caj_cred->(cmpReturn(infabog->(codop+str(nrocredito)),,1,.f.)) .and. caj_cred->abogado==xAbogado
      endif
      if xok
         pv:= .t.
         titLstInfoAb(@h,xfec1,xfec2,xselec)
         mae_cli->(cmpreturn(xdni,,1,.f.))
         xsubindice:= space(20)
         stuff(xsubindice,01,1,infabog->dato01)
         stuff(xsubindice,02,1,infabog->dato02)
         stuff(xsubindice,03,1,infabog->dato03)
         stuff(xsubindice,04,1,infabog->dato04)
         stuff(xsubindice,05,1,infabog->dato05)
         stuff(xsubindice,06,1,infabog->dato06)
         stuff(xsubindice,07,1,infabog->dato07)
         stuff(xsubindice,08,1,infabog->dato08)
         stuff(xsubindice,09,1,infabog->dato09)
         stuff(xsubindice,10,1,infabog->dato10)
         stuff(xsubindice,11,1,infabog->dato11)
         stuff(xsubindice,12,1,infabog->dato12)
         stuff(xsubindice,13,1,infabog->dato13)
         stuff(xsubindice,14,1,infabog->dato14)
         stuff(xsubindice,15,1,infabog->dato15)
         xxok:= .t.
         For i:= 1 to 15
            do case
            case substr(xselec,i,1)=="S"
               xxok:= substr(xsubindice,i,1)=="S"
            case substr(xselec,i,1)=="N"
               xxok:= substr(xsubindice,i,1)=="N"
            case substr(xselec,i,1)==" "
               xxok:= .t.
            endcase
            if !xxok
               exit
            endif
         EndFor
         if xxok
            PrnCli(pv,xsubindice)
         endif
      endif
      infabog->(dbSkip())
   Enddo
   ? marg,Replicate("-",60)
   eject
   endprn()
enddo
Return

Function PrnCli(pv,xsub)
local marg:= space(5)
if pv
   ? marg,Replicate("-",60)
   SetComp(.t.)
   ? marg,infabog->fecha,mae_cli->nombre
   if empty(infabog->codop)
      ?? "",infabog->tarjeta
   else
      ?? "",infabog->codop,infabog->nrocredito,"     "
   endif
   if !empty(infabog->nrosecreta)
      SECRETAR->(cmpReturn(infabog->nrosecreta,,1,.f.))
      ?? " Juz.",secretar->(STR(JUZGADO)+'-'+SECRETARIA)
   else
      ?? Space(34)
   endif
   ?? "",strtran(xsub," ",".")
   SetComp(.f.)
   if !Empty(infabog->(obs1+obs2+obs3))
      ? marg,"Observaciones:"
   endif
   if !empty(infabog->obs1)
      ? marg,infabog->obs1
   endif
   if !empty(infabog->obs2)
      ? marg,infabog->obs2
   endif
   if !empty(infabog->obs3)
      ? marg,infabog->obs3
   endif
   pv:= .f.
endif
Return


Function titLstInfoAb(h,xfec1,xfec2,xsel)
if h==1 .or. prow()>60
   if h>1
      eject
   endif
   ? Empresa,"                    Fecha:",myDate()," Hoja:",Str(h++,4)
   ?
   ? "      Listado de Informes de Abogado:",abogado->nombre
   ? "      Periodo:",xfec1,xfec2
   ?
   SetComp(.t.)
   ? "        Fecha  Cliente                                  Cuenta              Juzgado",strtran(xsel," ",".")
   SetComp(.f.)
endif
Return

Function GetCondi(ij)
Local aCondi:= {}
Local Scr:= SaveScreen()
Local rr
Local ii
Local GetList:= {}
aCondi:= aFill(Array(20)," ")
rr:= 5
ii:= 1
codvali->(dbGotop())
@ 4,05 Say Space(56)
@ 4,05 Say "Juzgados:" Get ij Picture "!" Valid ij$"S "
while codvali->(!Eof())
   @ rr,05 Say Space(56)
   Do Case
   Case ii==1
      @ rr,05 Say codvali->descrip get aCondi[1] Picture "!" Valid aCondi[1]$"SN "
   Case ii==2
      @ rr,05 Say codvali->descrip get aCondi[2] Picture "!" Valid aCondi[2]$"SN "
   Case ii==3
      @ rr,05 Say codvali->descrip get aCondi[3] Picture "!" Valid aCondi[3]$"SN "
   Case ii==4
      @ rr,05 Say codvali->descrip get aCondi[4] Picture "!" Valid aCondi[4]$"SN "
   Case ii==5
      @ rr,05 Say codvali->descrip get aCondi[5] Picture "!" Valid aCondi[5]$"SN "
   Case ii==6
      @ rr,05 Say codvali->descrip get aCondi[6] Picture "!" Valid aCondi[6]$"SN "
   Case ii==7
      @ rr,05 Say codvali->descrip get aCondi[7] Picture "!" Valid aCondi[7]$"SN "
   Case ii==8
      @ rr,05 Say codvali->descrip get aCondi[8] Picture "!" Valid aCondi[8]$"SN "
   Case ii==9
      @ rr,05 Say codvali->descrip get aCondi[9] Picture "!" Valid aCondi[9]$"SN "
   Case ii==10
      @ rr,05 Say codvali->descrip get aCondi[10] Picture "!" Valid aCondi[10]$"SN "
   Case ii==11
      @ rr,05 Say codvali->descrip get aCondi[11] Picture "!" Valid aCondi[11]$"SN "
   Case ii==12
      @ rr,05 Say codvali->descrip get aCondi[12] Picture "!" Valid aCondi[12]$"SN "
   Case ii==13
      @ rr,05 Say codvali->descrip get aCondi[13] Picture "!" Valid aCondi[13]$"SN "
   Case ii==14
      @ rr,05 Say codvali->descrip get aCondi[14] Picture "!" Valid aCondi[14]$"SN "
   Case ii==15
      @ rr,05 Say codvali->descrip get aCondi[15] Picture "!" Valid aCondi[15]$"SN "
   Case ii==16
      @ rr,05 Say codvali->descrip get aCondi[16] Picture "!" Valid aCondi[16]$"SN "
   Case ii==17
      @ rr,05 Say codvali->descrip get aCondi[17] Picture "!" Valid aCondi[17]$"SN "
   Case ii==18
      @ rr,05 Say codvali->descrip get aCondi[18] Picture "!" Valid aCondi[18]$"SN "
   Case ii==19
      @ rr,05 Say codvali->descrip get aCondi[19] Picture "!" Valid aCondi[19]$"SN "
   endCase
   rr++
   ii++
   codvali->(dbSkip())
EndDo
@ 3,4 to rr,60 double
Read
Restore Screen From Scr
Return aCondi
