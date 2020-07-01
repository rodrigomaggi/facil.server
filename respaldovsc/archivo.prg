#include "print.ch"
#include "inkey.ch"


Procedure abm_archivos()
Return

Procedure xabm_cajas()
Return

Procedure abm_tipouni()
Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"CODIGO","M","ID" ,"9999999999",".T.",".T.",Nil   })
aAdd(aDatos,{"NOMBRE","M","NOMBRE","@!" ,".T.",".T.",Nil   })
aAdd(aDatos,{"EN BLOQUE","M","ENBLOQUE","!" ,".T.","SN",Nil   })
aAdd(aDatos,{"X FECHA","M","XFEC","!" ,".T.","xfec$sn",Nil   })
aAdd(aDatos,{"X NUMERO","M","XNUM","!" ,".T.","xnum$sn",Nil   })
aAdd(aDatos,{"X ABOGADO","M","XABO","!" ,".T.","xabo$sn",Nil   })

aAdd(aIndices,{"NOMBRE:",2,'',.t.,.t.})
aAdd(aIndices,{"CODIGO:",1,'',.t.,.t.})

sn:= "SN "
tipo_uni->(abmTabla(,,,,aDatos,,,aIndices))

Return

Function RengUni()
local rta:= ""
local _tid:= 0
if tipo_uni->(dbseek(unidades->tipo_id,.f.))
   do case
   case tipo_uni->xfec=="S" .and. tipo_uni->xabo=="S" 
      _tid:= 19
   case tipo_uni->xfec=="S" 
      _tid:= 8
   case tipo_uni->xabo=="S" 
      _tid:= 19
   case tipo_uni->xnum=="S" 
      _tid:= 18
   otherwise
      _tid:= tipo_uni->id
   endcase
   if tu_form->(dbseek(_tid,.f.))
      while tu_form->(!eof() .and. tipo_id==_tid)
         rta+= sget_field(unidades->id,tu_form->id,tu_form->field,tu_form->type,tu_form->len,tu_form->dec)+"|"
         if len(rta)>60
            exit
         endif
         tu_form->(dbskip())
      enddo
   endif
endif
Return padr(rta,60)

Function BuscarCaja(n)
local scr:= savescreen()
local getlist:= {}
local xbuscar:= space(50)
local rn
local or
local li
local auxntx
local ca:= select()
local aDatos:= {}
local aIndices:= {}
local rta:= .f.
local xxop
lasttu:= 0
lastceb:= 0

//aAdd(aDatos,{"FECHA"              ,"V","FECHA"           ,""          ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"TIPO UNIDAD"        ,"V","LEFT(TIPOUNI(TIPO_ID),10)","@!"        ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"CONTENIDO"          ,"V","RENGUNI()"       ,"@!"        ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"MODIFICAR"          ,"F","'ENTER'"         ,"@!"        ,"FORMUNIT('MOD')",".T."   ,Nil   })

aAdd(aIndices,{"ID:"   ,3,'',.f.,.f.})

if n<0
   rta:= .f.
else
   if n>0
      if cajas->(cmpreturn(n,,1,.f.))
         rta:= .t.
      else
         rta:= .f.
      endif
   else
      xxop:= Confirm("Seleccione:",{"Buscar","Nueva Caja"})
      if xxop==1
         While .t.
            nRecu(2,24,8,70)
	    tidgen:= 0
            tid:= -1
            @ 3,25 Say "Contenido: (-1 Todos)" Get tid Picture "9999999999" Valid tid==-1 .or.AyuTipoUni(tid)
            read
            if lastkey()<>27
               do case
	          case tid>0 .and. tipo_uni->xfec=="S"
		     tidgen:= 8
                     xD:= ctod("")
                     xH:= ctod("")
                     @ 4,25 Say "Fecha desde:" Get xD valid !empty(xD)
                     @ 5,25 Say "      hasta:" Get xH valid xH >= xD
                     Read
	          case tid>0 .and. tipo_uni->xabo=="S"
		     tidgen:= 19
                     xD:= ctod("")
                     xH:= ctod("")
		     xA:= 0
                     @ 4,25 Say "Fecha desde:" Get xD valid !empty(xD)
                     @ 5,25 Say "      hasta:" Get xH valid xH >= xD
                     @ 6,25 Say "    Abogado:" Get xA valid ayuabogado(@xA) Picture "999"
                     Read
	          case tid>0 .and. tipo_uni->xnum=="S"
		     tidgen:= 18
		     xNC:= 0
                     @ 4,25 Say "     Numero:" Get xNC Picture "9999999999" valid !empty(xNC)
                     Read		  
                  case tid==3 //creditos
                     xC:= "   "
                     xN:= 0
                     @ 4,25 Say "Codigo:" Get xC Picture "@!" valid ayudacred(@xN,@xC,1)
                     @ 5,25 Say "Credito:" Get xN Picture "9999999999" valid ayudacred(@xN,@xC,2)
                     Read
                  case tid==6 //recibos
                     xP:= 0
                     xR:= 0
                     @ 4,25 Say "Prefijo:" Get xP Picture "9999"
                     @ 5,25 Say "Recibo:" Get xR Picture "99999999"
                     Read
                  case str(tid,2)$" 8^ 9^10^11^12^"
                     xD:= ctod("")
                     xH:= ctod("")
                     @ 4,25 Say "Fecha desde:" Get xD
                     @ 5,25 Say "      hasta:" Get xH
                     Read
                  case str(tid,2)$" 7^" //cartas
                     xD:= ctod("")
                     xH:= ctod("")
		     xNC:= 0
                     @ 4,25 Say "Fecha desde:" Get xD
                     @ 5,25 Say "      hasta:" Get xH
                     @ 6,25 Say "      Carta:" Get xNC Picture "9999999999" when empty(xD) .and. empty(xH)
                     Read
                  case tid==13 //facturas amarillas
                     xL:= " "
                     xP:= 0
                     xN:= 0
                     @ 4,25 Say "Letra:" Get xL Picture "!"
                     @ 5,25 Say "Prefijo:" Get xP Picture "9999"
                     @ 6,25 Say "Numero:" Get xN Picture "99999999"
                     Read
                  case tid==14
                     xC:= space(40)
                     xD:= ctod("")
                     xH:= ctod("")
		     xObs:= Space(80)
                     @ 4,25 Say "Carpeta:" Get xC Picture "@!" valid ayucarpeta(xC,.f.)
                     @ 5,25 Say "Fecha desde:" Get xD
                     @ 6,25 Say "      hasta:" Get xH
                     @ 7,25 Say "Obs:" Get xObs Picture "@!S40" 
                     Read
                  otherwise
                     xBuscar:= space(50)
                     @ 4,25 Say "Buscar:" Get xBuscar Picture "@!S35" valid !empty(xBuscar)
                     Read
               endcase
            endif

            /*el archivo uni_item
            contiene los rangos tuf_id
            con esos datos si quiero buscar un tipo de unidad que contiene rangos
            sobre un prefijo
            primero) indentificar si es una busqueda de un tipo de unidad
            especifico
            segundo) pedir el recibo que estoy buscando o buscar todos
            tercero) hacer la busqueda
            los uni uni_id
            */
            if lastkey()<>27
               aunid:= {}
               if tid>0
                  xBuscar:= alltrim(xBuscar)
                  select uni_item
                  dbsetorder(2)
                  select unidades
                  dbsetorder(1)
                  dbgotop()
                  while !eof()
                     if tipo_id==tid
		        _tid:= tid
			if tidgen<>0
			   _tid:= tidgen
			endif 
                        select uni_item
                        dbseek(str(unidades->id))
                        xuniok:= str(_tid,2)$" 3^ 6^ 7^ 8^ 9^10^11^12^13^14^18^19^"
                        while !eof() .and. uni_id==unidades->id
                           do case

                              case str(_tid,2)$"^ 8^ 9^10^11^12^"
                                 //solo los desde y hasta
                                 do case
                                    case _tid==8
                                       nD:=24
                                       nH:=25
                                    case _tid==9
                                       nD:=26
                                       nH:=27
                                    case _tid==10
                                       nD:=28
                                       nH:=29
                                    case _tid==11
                                       nD:=30
                                       nH:=31
                                    case _tid==12
                                       nD:=32
                                       nH:=33
                                 endcase
                                 if TUF_ID==nD
                                    // es desde
                                    if !empty(xH)
                                       if xH<ctod(value)
                                          xuniok:= .f.
                                          exit
                                       endif
                                    endif
                                 endif
                                 if TUF_ID==nH
                                    // es hasta
                                    if !empty(xD)
                                       if xD>ctod(value)
                                          xuniok:= .f.
                                          exit
                                       endif
                                    endif
                                 endif

                              case _tid==18 //por numero generico
			      
			         if !empty(xNC)
                                    if TUF_ID==47
                                       if xNC>0
                                          if xNC<val(value)
                                             xuniok:= .f.
                                             exit
                                          endif
                                       endif
                                    endif
                                    if TUF_ID==48
                                       // es hasta
                                       if xNC>0
                                          if xNC>val(value)
                                             xuniok:= .f.
                                             exit
                                          endif
                                       endif
                                    endif    				    
				 endif

                              case _tid==19 //por abogado y fecha

                                 if TUF_ID==49
                                    // es desde
                                    if !empty(xH)
                                       if xH<ctod(value)
                                          xuniok:= .f.
                                          exit
                                       endif
                                    endif
                                 endif
                                 if TUF_ID==50
                                    // es hasta
                                    if !empty(xD)
                                       if xD>ctod(value)
                                          xuniok:= .f.
                                          exit
                                       endif
                                    endif
                                 endif
			      
                                 if TUF_ID==51
                                    if xA<>val(value)
                                        xuniok:= .f.
                                         exit
                                     endif
                                 endif

                              case _tid==7 //cartas
			         if !empty(xNC)
                                    if TUF_ID==45
                                       // es desde
                                       if xNC>0
                                          if xNC<val(value)
                                             xuniok:= .f.
                                             exit
                                          endif
                                       endif
                                    endif
                                    if TUF_ID==46
                                       // es hasta
                                       if xNC>0
                                          if xNC>val(value)
                                             xuniok:= .f.
                                             exit
                                          endif
                                       endif
                                    endif    
				 else
				    nD:= 22
				    nH:= 23
				    if TUF_ID==nD
                                       // es desde
                                       if !empty(xH)
                                          if xH<ctod(value)
                                             xuniok:= .f.
                                             exit
                                          endif
                                       endif
                                    endif
                                    if TUF_ID==nH
                                       // es hasta
                                       if !empty(xD)
                                          if xD>ctod(value)
                                             xuniok:= .f.
                                             exit
                                          endif
                                       endif
                                    endif
				 endif

                              case _tid==3 //creditos
                                 if TUF_ID==5 //CODOP
                                    if alltrim(xC)<>alltrim(value)
                                       xuniok:= .f.
                                    endif
                                 endif
                                 if TUF_ID==6 //CREDITO
                                    if xN<>val(value)
                                       xuniok:= .f.
                                    endif
                                 endif

                              case _tid==6 //recibos
                                 if TUF_ID==19
                                    // es el prefijo
                                    if xP>0
                                       if xP<>val(value)
                                          xuniok:= .f.
                                          exit
                                        endif
                                    endif
                                 endif
                                 if TUF_ID==20
                                    // es desde
                                    if xR>0
                                       if xR<val(value)
                                          xuniok:= .f.
                                          exit
                                       endif
                                    endif
                                 endif
                                 if TUF_ID==21
                                    // es hasta
                                    if xR>0
                                       if xR>val(value)
                                          xuniok:= .f.
                                          exit
                                       endif
                                    endif
                                 endif

                              case _tid==13 //facturas amarillas
                                 if TUF_ID==34
                                    // es el letra
                                    if !empty(xL)
                                       if alltrim(xL)<>alltrim(value)
                                          xuniok:= .f.
                                          exit
                                        endif
                                    endif
                                 endif
                                 if TUF_ID==35
                                    // es el prefijo
                                    if xP>0
                                       if xP<>val(value)
                                          xuniok:= .f.
                                          exit
                                        endif
                                    endif
                                 endif
                                 if TUF_ID==36
                                    // es desde
                                    if xN>0
                                       if xN<val(value)
                                          xuniok:= .f.
                                          exit
                                       endif
                                    endif
                                 endif
                                 if TUF_ID==37
                                    // es hasta
                                    if xN>0
                                       if xN>val(value)
                                          xuniok:= .f.
                                          exit
                                       endif
                                    endif
                                 endif
                              case _tid==14 //carpetas
                                 if TUF_ID==38
                                    // es la carpeta
                                    if alltrim(xC)<>alltrim(value)
                                       xuniok:= .f.
                                       exit
                                     endif
                                 endif
                                 if TUF_ID==39
                                    // es desde
                                    if !empty(xH)
                                       if xH<ctod(value)
                                          xuniok:= .f.
                                          exit
                                       endif
                                    endif
                                 endif
                                 if TUF_ID==40
                                    // es hasta
                                    if !empty(xD)
                                       if xD>ctod(value)
                                          xuniok:= .f.
                                          exit
                                       endif
                                    endif
                                 endif
                                 if TUF_ID==53
                                    // es la observ
				    if !empty(xObs)
                                       if !alltrim(xObs)$alltrim(value)
                                          xuniok:= .f.
                                          exit
                                       endif
				    endif
                                 endif			 

                              otherwise
                                 if xBuscar$value
                                    xuniok:= .t.
                                    exit
                                 endif
                           endcase
                           dbskip()
                           work()
                        enddo
                        select unidades
                        if xuniok
                           aAdd(aunid,unidades->id)
                        endif
                     endif
                     dbskip()
                     work()
                  enddo
                  select uni_item
                  dbsetorder(1)
               else
                  select uni_item
                  dbsetorder(1)
                  dbgotop()
                  xBuscar:= alltrim(xBuscar)
                  While !eof()
                     if xBuscar$value
                        if aScan(aunid,uni_item->uni_id)==0
                           aAdd(aunid,uni_item->uni_id)
                        endif
                     endif
                     dbskip()
                     work()
                  enddo
               endif
               if len(aunid)>0
                  select unidades

                  auxntx:= getnomdbfaux("UNI",".NTX")
                  or:= indexord()
                  rn:= recno()
                  li:= indexlst()

                  index on id to (auxntx) for aScan(aunid,id)>0

                  close index
                  For nn:=1 to len(li)
                     ldbSetIndex(li[nn])
                  endFor
                  ldbSetIndex(auxntx)
                  ORDSETFOCUS(len(li)+1)


                  bb:= {|ob| formunit("SHOW")}

                  unidades->(abmTabla(,,10,,aDatos,2,{|ob| bajauni(ob)},aIndices,{|| .f.},,bb))

                  close index
                  For nn:= 1 to len(li)
                     ldbSetIndex(li[nn])
                  EndFor
                  ORDSETFOCUS(or)
                  fErase(auxntx)
                  go rn
               else
                  Error("Dato no encontrado")
                  Loop
               endif
            endif
            rta:= .f.
            exit
         enddo
      else
         if xxop==2
            //nueva caja
            cajas->(dbsetorder(1))
            cajas->(dbgobottom())
            n:= cajas->id+1
            rta:= .t.
         else
            rta:= .f.
         endif
      endif
   endif
endif
select (ca)
restore screen from scr
return rta


Function BajaUni(oB)
     // delete key..toggle deleted() flag
     if Confirm("Confirma baja:",{"Si","No"})==1
        cajas->(nrlock())
        cajas->lstmod := mydate()
        unidades->(nrlock())
        nid:= unidades->id
        uni_item->(dbSetOrder(2))
        if uni_item->(dbseek(str(nid,10),.f.))
           while uni_item->(!eof() .and. uni_id==nid)
               uni_item->(nrlock())
               uni_item->(dbdelete())
               uni_item->(dbskip())
           enddo
        endif
        uni_item->(dbSetorder(1))
        unidades->(dbdelete())
        dbunlockall()
        dbcommitall()

        oB:RefreshAll()
        oB:ForceStable()
        oB:RefreshAll()
     endif
Return .f.


Procedure CargoCajas()
local aDatos:= {}
local aIndices:= {}
lasttu:= 0
lastceb:= 0

if !n_Login()
   Return
endif

//aAdd(aDatos,{"FECHA"              ,"V","FECHA"           ,""          ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"TIPO UNIDAD"        ,"V","LEFT(TIPOUNI(TIPO_ID),10)","@!"        ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"CONTENIDO"          ,"V","RENGUNI()"       ,"@!"        ,".T.",".T."               ,Nil   })
aAdd(aDatos,{"MODIFICAR"          ,"F","'ENTER'"         ,"@!"        ,"FORMUNIT('MOD')",".T."   ,Nil   })

aAdd(aIndices,{"ID:"   ,3,'',.f.,.f.})

nCaja:= 0
tid:= 0
While .t.
   nRecu(1,1,24,78)
   @ 2,2 Say "Caja:" Get nCaja Picture "9999999999" valid buscarcaja(@nCaja)
   Read
   if lastkey()==27
      exit
   endif

   if !cajas->(cmpreturn(ncaja,,1,.f.))
      //caja nueva
      if confirm("Confirma Caja Nueva?",{"No","Si"})==2
         cajas->(ndbappend())
         cajas->id := ncaja
         cajas->fecha:= mydate()
         cajas->lstview := mydate()
         cajas->userid := n_userid()
      else
         Loop
      endif
   else
      cajas->(nrlock())
      cajas->lstview := mydate()
   endif
   cajas->(dbunlock())
   cajas->(dbcommit())

   //un browse ordenado de todas las unidades de la caja
   //que muestro..
   //id,fecha,tipo,renglon (funcion parametrizada)

   bb:= {|ob| formunit("SHOW")}
   filtro:= {2,str(ncaja,10),"caja_id=="+alltrim(str(ncaja)),".t.","id"}

   unidades->(abmTabla(,,10,,aDatos,2,{|ob| bajauni(ob)},aIndices,{|ob| AltaRepetida(ob),.f.},filtro,bb))


   //esto hasta la fila 10
   //y dejo un recuadro de la fila 11 hasta la 24
   //para el abm de esa unidad
   //donde lo que muestro en el recuadro de abajo es el formulario de carga
   //y con una simple tecla de funcion lo activo
   //con otra tecla de funcion tambien doy una alta y activo el formulario
   //y la baja es simplemente borrar
   unidades->(dbsetorder(2))
   if unidades->(dbseek(str(ncaja,10),.f.))
      if confirm("Imprime Rotulo",{"No","Si"})==2
         startprn(,1)
         ?
         ? nExpande("CAJA N: "+strzero(ncaja,8))
         ?
         ? Replicate("-",80)
         while unidades->(!eof() .and. caja_id==ncaja)
            ? tipouni(unidades->tipo_id),renguni()
            unidades->(dbskip())
         enddo
         ? Replicate("-",80)
         eject
         endprn()
      endif
   endif
   unidades->(dbsetorder(1))

Enddo

Return

Function TipoUni(x)
return tipo_uni->(cmpreturn(x,{|| nombre},1,.f.))

function abmcarpeta()
Local aDatos:= {}, aIndices:= {}

aAdd(aDatos,{"CARPETA","M","CARPETA" ,"@!",".T.",".T.",Nil   })

aAdd(aIndices,{"CARPETA:",1,'',.t.,.t.})

carpetas->(abmTabla(,,,,aDatos,,,aIndices))

Return

function ayucarpeta(x,m)
if empty(x)
   ayuda2("CARPETA","CARPETA","CARPETA","CARPETAS",{{"Nombre:",1}})
   return .f.
else
   if m
      //permite altas
      if CARPETAS->(cmpReturn(x,,1,.f.))
         return .t.
      else
         if Autorizado("EXTRASUP")
            if Confirm("Carpeta no encontrada. Dar de Alta:",{"No","Si"})==2
   	       carpetas->(ndbappend())
	       carpetas->carpeta:= upper(x)
	       carpetas->(ndbunlock())
	       carpetas->(dbcommit())
	       return .t.
	    else
	       return .f.
	    endif
	 else
	    Error("Solicitar a un supervisor para crear carpeta nueva")
	    return .f.
	 endif   
      endif	
   else
      return CARPETAS->(cmpReturn(x,,1,.f.))
   endif     
endif

function ayutipouni(x)
if empty(x)
   ayuda2("CODIGO DESCRIPCION","STR(ID)+'¦'+NOMBRE","STR(ID)","TIPO_UNI",{{"Nombre:",2},{"Código:",1}})
   return .f.
else
   return Tipo_UNI->(cmpReturn(x,,1,.f.))
endif

Function vf(_f)
local rta:= .f.
local f
local c:= ""
local n:= 0
ifnil(@_f,ALLTRIM(READVAR()))
f:= _f
do case
case f=="FRM->DNI"
   if FRM->DNI==-1
      frm->nombre := ""
      rta:= .t.
   else
      rta:= ayucli(FRM->DNI)
      if rta
         frm->dni := mae_cli->codigo
         frm->nombre := mae_cli->nombre
      endif
   endif
case f=="FRM->CARPETA"
   rta:= ayucarpeta(FRM->CARPETA,.t.)
case f=="FRM->ABOGADO"
   N:= FRM->ABOGADO
   rta:= ayuabogado(@N)
   if rta
      frm->abogado:= N
      frm->nomabo:= abogado->nombre
   endif
case f=="FRM->CODOP"
   N:= FRM->NROCRED
   C:= FRM->CODOP
   rta:= ayudacred(@N,@C,1)
   if rta
      if mae_cred->(cmpreturn(c+str(n,10),,3,.f.))
         frm->codop := mae_cred->codop
         frm->nrocred:= mae_cred->nrocred
         if frm->(fieldpos("DNI"))>0
            frm->dni:= mae_cred->codsolic
         endif
         if frm->(fieldpos("NOMBRE"))>0
            frm->nombre:= mae_cli->(cmpreturn(mae_cred->codsolic,{|| nombre},1,.f.))
         endif
      endif
   endif
case f=="FRM->NROCRED"
   N:= FRM->NROCRED
   C:= FRM->CODOP
   rta:= ayudacred(@N,@C,2)
   if rta
      if mae_cred->(cmpreturn(c+str(n,10),,3,.f.))
         frm->codop := mae_cred->codop
         frm->nrocred:= mae_cred->nrocred
         if frm->(fieldpos("DNI"))>0
            frm->dni:= mae_cred->codsolic
         endif
         if frm->(fieldpos("NOMBRE"))>0
            frm->nombre:= mae_cli->(cmpreturn(mae_cred->codsolic,{|| nombre},1,.f.))
         endif
      endif
   endif
case f=="FRM->NROSOL"
   n:= FRM->NROSOL
   if sol_anu->(cmpreturn(n,,1,.f.))
      Error("Solicitud ya anulada",sol_anu->obs)
      frm->obs:= "SOLICITUD ANULADA. "+sol_anu->obs
      frm->dni:= -1
      frm->nombre:= ""
      rta:= .t.
   else
      if n>0 .and. sol_tarj->(dbSeek(str(n,10),.f.))
         if mae_cli->(cmpreturn(sol_tarj->titular,,1,.f.))
            if frm->(fieldpos("TARJETA"))>0
               frm->tarjeta:= sol_tarj->ntarj
            endif
            if frm->(fieldpos("DNI"))>0
               frm->dni:= sol_tarj->titular
            endif
            if frm->(fieldpos("NOMBRE"))>0
               frm->nombre:= mae_cli->nombre
            endif
	    rta:= .t.
         else
	    Error("No existe el cliente")
	    rta:= .f.
	 endif
      else
         select tarjetas
	 locate for nrosol == n
	 if found()
            if mae_cli->(cmpreturn(tarjetas->titular,,1,.f.))
               if frm->(fieldpos("TARJETA"))>0
                  frm->tarjeta:= tarjetas->ntarj
               endif
               if frm->(fieldpos("DNI"))>0
                  frm->dni:= tarjetas->titular
               endif
               if frm->(fieldpos("NOMBRE"))>0
                  frm->nombre:= mae_cli->nombre
               endif
   	       rta:= .t.
	    else
               Error("No existe la solicitud "+alltrim(str(n)))
               rta:= .f.
            endif	    
         else
            Error("No existe la solicitud "+alltrim(str(n)))
            rta:= .f.
	 endif    
      endif
   endif
case f=="FRM->TARJETA"
   T:= FRM->TARJETA
   rta:= tarjetas->(cmpreturn(t,,3,.f.))
   if rta
      if frm->(fieldpos("DNI"))>0
         frm->dni:= tarjetas->dni
      endif
      if frm->(fieldpos("NOMBRE"))>0
         frm->nombre:= mae_cli->(cmpreturn(tarjetas->dni,{|| nombre},1,.f.))
      endif
   endif
otherwise
   rta:= .t.
endcase
Return rta

Function AltaRepetida(ob)
local fin:= .f.

While !fin
   Formunit("NEW",@fin)
   ob:GoBottom()
   ob:ForceStable()
endDo
Return


Function FormUnit(status,fin)
local __fila:= 12
local aStru:= {}
local auxdbf
local tid:= 0//cajas->tipo_id
local tidgen:= 0
local ca:= select()
local cargaenbloq:= .f.
local xxok
local getlist:= {}
fin:= .f.
nRecu(__fila-1,1,24,78)
do case
case status=="NEW"
    tid:= lastTU //cajas->tipo_id //solicitar tipo unidad y tomar por defecto el anterior
    tipo_uni->(dbseek(tid,.f.))
    @ __fila,02 Say tipo_uni->NOMBRE
    @ __fila,50 Say "Contenido:" Get tid Picture "9999999999" Valid AyuTipoUni(tid)
    read
    tipo_uni->(dbseek(tid,.f.))
    @ __fila,02 Say tipo_uni->NOMBRE
    if lastceb==1
       cargaenbloq:= .f.
    else
       if tipo_uni->enbloque
          cargaenbloq:= confirm("Tipo de Carga:",{"Individual","Bloque"})==2
       else
          cargaenbloq:= .f.
       endif	
       lastceb:= if(cargaenbloq,2,1)
    endif
    if lastkey()==27
       lastceb:= 0
       //
       select (ca)
       fin:= .t.
       return .f.
    endif
    lastTU:= tid
    if tipo_uni->xfec=="S"
       tidgen:= 8
    endif
    if tipo_uni->xabo=="S"
       tidgen:= 19
    endif
    if tipo_uni->xnum=="S"
       tidgen:= 18
    endif
case status=="MOD"
    tid:= unidades->tipo_id
    lastTU:= tid
    tipo_uni->(dbseek(tid,.f.))
    if tipo_uni->xfec=="S"
       tidgen:= 8
    endif
    if tipo_uni->xabo=="S"
       tidgen:= 19
    endif
    if tipo_uni->xnum=="S"
       tidgen:= 18
    endif
case status=="DEL"
    tid:= unidades->tipo_id
    lastTU:= tid
    tipo_uni->(dbseek(tid,.f.))
    if tipo_uni->xfec=="S"
       tidgen:= 8
    endif
    if tipo_uni->xabo=="S"
       tidgen:= 19
    endif
    if tipo_uni->xnum=="S"
       tidgen:= 18
    endif
case status=="SHOW"
    tid:= unidades->tipo_id
    lastTU:= tid
    tipo_uni->(dbseek(tid,.f.))
    if tipo_uni->xfec=="S"
       tidgen:= 8
    endif
    if tipo_uni->xabo=="S"
       tidgen:= 19
    endif
    if tipo_uni->xnum=="S"
       tidgen:= 18
    endif
endcase
if tipo_uni->(dbseek(tid,.f.))
   @ __fila,02 Say tipo_uni->NOMBRE+if(status=="NEW","NUEVA UNIDAD. CAJA: "+alltrim(str(ncaja))," ID: "+alltrim(str(unidades->id))+" CAJA: "+alltrim(str(unidades->caja_id)))+Space(20)
   _tid:= tid
   if tidgen<>0
      _tid:= tidgen
   endif    
   if tu_form->(dbseek(_tid,.f.))
      while tu_form->(!eof() .and. tipo_id==_tid)
         if status=="SHOW" .or. status=="DEL"
            __fila++
            @ __fila,02 Say alltrim(tu_form->say)+" "+sget_field(unidades->id,tu_form->id,tu_form->field,tu_form->type,tu_form->len,tu_form->dec) //Picture alltrim(tu_form->pic)
         else
            aAdd(aStru,{tu_form->field,tu_form->type,tu_form->len,tu_form->dec})
            if status=="NEW" .and. cargaenbloq
               if !empty(tu_form->efield)
                  aAdd(aStru,{tu_form->efield,tu_form->type,tu_form->len,tu_form->dec})
               endif
            endif
         endif
         tu_form->(dbskip())
      enddo
      if !(status=="SHOW" .or. status=="DEL")
         auxdbf:= getnomdbfaux("FRM")
         dbcreate(auxdbf,aStru)
         nuse(auxdbf,{},.f.,.t.,,"FRM")

         frm->(ndbappend())
         tu_form->(dbseek(_tid,.f.))
         while tu_form->(!eof() .and. tipo_id==_tid)
	    if status=="MOD"
		frm->(fieldput(fieldpos(tu_form->field),get_field(unidades->id,tu_form->id,tu_form->field,tu_form->type,tu_form->len,tu_form->dec)))
	    endif
	    if status=="NEW" .and. cargaenbloq
		xxok := tu_form->enbloque
	    else
		xxok:= .t.
	    endif
	    if xxok
		__fila++
		__auxfield:= "frm->"+tu_form->field
		@ __fila,02 Say alltrim(tu_form->say) Get &__auxfield Picture alltrim(tu_form->pic) valid vf()
		if status=="NEW" .and. cargaenbloq
		    if !empty(tu_form->efield)
			__auxfield:= "frm->"+tu_form->efield
			@ __fila,col()+4 Say "Hasta:"  Get &__auxfield Picture alltrim(tu_form->pic) valid vf()
		    endif
		endif
	    endif
	    tu_form->(dbskip())
	enddo
	Read
         if lastkey()<>27
            if confirm("Confirma Datos:",{"Si","No"})==1
               //grabar en unidades
               if status == "NEW" .or. status == "MOD"
                  cajas->(nrlock())
                  cajas->lstmod := mydate()
                  cajas->(dbunlock())
                  cajas->(dbcommit())
                  if cargaenbloq
                     //cuando cargo en bloque tengo que ir generando todas las unidades
                     //desde el bloque desde y hasta
                     do case
                     case tid==2 //SOLICITUD
                        nSol1:= FRM->NROSOL
                        nSol2:= FRM->NROSOLH
                        for nsol:= nSol1 to nSol2
                            FRM->NROSOL := nsol
                            if vf("FRM->NROSOL")
                               or:= unidades->(indexord())
                               unidades->(dbsetorder(1))
                               unidades->(dbgobottom())
                               nid:= unidades->id + 1
                               unidades->(dbsetorder(or))
                               unidades->(ndbappend())
                               unidades->id := nid
                               unidades->fecha := mydate()
                               unidades->tipo_id := tid
                               unidades->caja_id := ncaja
                               unidades->userid:= n_userid()
                               tu_form->(dbseek(tipo_uni->id,.f.))
                               while tu_form->(!eof() .and. tipo_id==tid)
                                  uni_item->(dbsetorder(1))
                                  uni_item->(dbgobottom())
                                  uid:= uni_item->id + 1
                                  uni_item->(ndbappend())
                                  uni_item->id:= uid
                                  uni_item->uni_id := nid
                                  uni_item->tuf_id:= tu_form->id
                                  uni_item->field:= tu_form->field
                                  do case
                                  case tu_form->type=="N"
                                     uni_item->value:= str(frm->(fieldget(fieldpos(tu_form->field))),tu_form->len,tu_form->dec)
                                  case tu_form->type=="D"
                                     uni_item->value:= dtoc(frm->(fieldget(fieldpos(tu_form->field))))
                                  case tu_form->type=="C"
                                     uni_item->value:= frm->(fieldget(fieldpos(tu_form->field)))
                                  case tu_form->type=="L"
                                     uni_item->value:= if(frm->(fieldget(fieldpos(tu_form->field))),"S","N")
                                  endcase
                                  tu_form->(dbskip())
                               enddo
                            endif
                        endfor
                     case tid==3 //CREDITO
                        nCod:= FRM->CODOP
                        nCre1:= FRM->NROCRED
                        nCre2:= FRM->NROCREDH
                        for nCre:= nCre1 to nCre2
                            FRM->NROCRED := nCre
                            if vf("FRM->NROCRED")
                               or:= unidades->(indexord())
                               unidades->(dbsetorder(1))
                               unidades->(dbgobottom())
                               nid:= unidades->id + 1
                               unidades->(dbsetorder(or))
                               unidades->(ndbappend())
                               unidades->id := nid
                               unidades->fecha := mydate()
                               unidades->tipo_id := tid
                               unidades->caja_id := ncaja
                               unidades->userid:= n_userid()
                               tu_form->(dbseek(tipo_uni->id,.f.))
                               while tu_form->(!eof() .and. tipo_id==tid)
                                  uni_item->(dbsetorder(1))
                                  uni_item->(dbgobottom())
                                  uid:= uni_item->id + 1
                                  uni_item->(ndbappend())
                                  uni_item->id:= uid
                                  uni_item->uni_id := nid
                                  uni_item->tuf_id:= tu_form->id
                                  uni_item->field:= tu_form->field
                                  do case
                                  case tu_form->type=="N"
                                     uni_item->value:= str(frm->(fieldget(fieldpos(tu_form->field))),tu_form->len,tu_form->dec)
                                  case tu_form->type=="D"
                                     uni_item->value:= dtoc(frm->(fieldget(fieldpos(tu_form->field))))
                                  case tu_form->type=="C"
                                     uni_item->value:= frm->(fieldget(fieldpos(tu_form->field)))
                                  case tu_form->type=="L"
                                     uni_item->value:= if(frm->(fieldget(fieldpos(tu_form->field))),"S","N")
                                  endcase
                                  tu_form->(dbskip())
                               enddo
                            endif
                        endfor
                     endcase
                  else
                     //carga individual
                     do case
                     case status == "NEW"
                       or:= unidades->(indexord())
                       unidades->(dbsetorder(1))
                       unidades->(dbgobottom())
                       nid:= unidades->id + 1
                       unidades->(dbsetorder(or))
                       unidades->(ndbappend())
                       unidades->id := nid
                       unidades->fecha := mydate()
                       unidades->tipo_id := tid
                       unidades->caja_id := ncaja
                       unidades->userid:= n_userid()
                     case status == "MOD"
                       unidades->(nrlock())
                       nid:= unidades->id
                     endcase
                     tu_form->(dbseek(_tid,.f.))
                     while tu_form->(!eof() .and. tipo_id==_tid)
                       do case
                       case status=="NEW"
                          uni_item->(dbsetorder(1))
                          uni_item->(dbgobottom())
                          uid:= uni_item->id + 1
                          uni_item->(ndbappend())
                          uni_item->id:= uid
                          uni_item->uni_id := nid
                          uni_item->tuf_id:= tu_form->id
                          uni_item->field:= tu_form->field
                       case status=="MOD"
                          uni_item->(dbSetOrder(2))
                          if uni_item->(dbseek(str(nid,10)+str(tu_form->id,10),.f.))
                             uni_item->(nrlock())
                          else
                             uni_item->(dbsetorder(1))
                             uni_item->(dbgobottom())
                             uid:= uni_item->id + 1
                             uni_item->(ndbappend())
                             uni_item->id:= uid
                             uni_item->uni_id := nid
                             uni_item->tuf_id:= tu_form->id
                             uni_item->field:= tu_form->field
                          endif
                       endcase
                       do case
                       case tu_form->type=="N"
                          xvalue:= str(frm->(fieldget(fieldpos(tu_form->field))),tu_form->len,tu_form->dec)
                       case tu_form->type=="D"
                          xvalue:= dtoc(frm->(fieldget(fieldpos(tu_form->field))))
                       case tu_form->type=="C"
                          xvalue:= frm->(fieldget(fieldpos(tu_form->field)))
                       case tu_form->type=="L"
                          xvalue:= if(frm->(fieldget(fieldpos(tu_form->field))),"S","N")
                       endcase
                       if alltrim(uni_item->value) <> alltrim(xvalue)
                          uni_item->userid:= n_userid()
                       endif
                       uni_item->value := xValue
                       tu_form->(dbskip())
                     enddo
                  endif
               endif
	    else
	       fin:= .t.
            endif
	 else
	    fin:= .t.
         endif
         frm->(nuse())
         ferase(auxdbf)
      else
         if status=="DEL"
            if confirm("Borrar?",{"Si","No"})==1
               cajas->(nrlock())
               cajas->lstmod := mydate()
               unidades->(nrlock())
               nid:= unidades->id
               uni_item->(dbSetOrder(2))
               if uni_item->(dbseek(str(nid,10),.f.))
                  while uni_item->(!eof() .and. uni_id==nid)
                      uni_item->(nrlock())
                      uni_item->(dbdelete())
                      uni_item->(dbskip())
                  enddo
               endif
               uni_item->(dbSetorder(1))
               unidades->(dbdelete())
               dbunlockall()
               dbcommitall()
            endif
         endif
      endif
   endif
endif
select (ca)
Return .f.

Function Get_field(u,i,f,t,l,d)
local rta
uni_item->(dbSetOrder(2))
if uni_item->(dbseek(str(u,10)+str(i,10),.f.))
   rta:= uni_item->value
   do case
   case t=="N"
      rta:= val(uni_item->value)
   case t=="C"
      rta:= left(uni_item->value,l)
   case t=="D"
      rta:= ctod(uni_item->value)
   endcase
else
   do case
   case t=="N"
      rta:= 0
   case t=="C"
      rta:= space(l)
   case t=="D"
      rta:= ctod("")
   endcase
endif
Return rta

Function SGet_field(u,i,f,t,l,d)
local rta
uni_item->(dbSetOrder(2))
if uni_item->(dbseek(str(u,10)+str(i,10),.f.))
   rta:= uni_item->value
   do case
   case t=="N"
      rta:= str(val(uni_item->value),l,d)
   case t=="C"
      rta:= left(uni_item->value,l)
   case t=="D"
      rta:= dtoc(ctod(uni_item->value))
   endcase
else
   do case
   case t=="N"
      rta:= str(0,l,2)
   case t=="C"
      rta:= space(l)
   case t=="D"
      rta:= dtoc(ctod(""))
   endcase
endif
Return rta
