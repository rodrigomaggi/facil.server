function _verbcra(xtitular)
//solo el titular en situacion 04 05
local rta:= .f.
local xsexo:= " "
local mdni:= 0
local xcuit:= 0
mDni:= rdni(xtitular,@xsexo)
if cuil->(dbseek(str(val(mdni),8)+xsexo,.f.))
   xcuil:= cuil->cuil //en formato character de 11 sin guiones
else
   ncuil:= 0
   xnomb:= ""
   if xsexo$"MF"
      getcuil2(val(mdni),xsexo,@ncuil,@xnomb)
   else
      getcuil2(val(mdni),"M",@ncuil,@xnomb)
      xsexo:= "M"
      if ncuil==0
         xsexo:= "F"
         getcuil2(val(mdni),"F",@ncuil,@xnomb)
      endif
   endif 
   if !ctrlcuit(val(mDni),@ncuil,xsexo,mae_cli->nombre,val(mdni))
      ncuil:= 0
   endif
   xcuil:= str(ncuil,11)
endif
if val(xcuil)>0
   deudores->(dbseek(xcuil,.f.))
   while deudores->(!eof() .and. iden==xcuil) 
      if str(val(deudores->situacion),1)$"45"
         rta:= .t.
      endif
      deudores->(dbskip())
   enddo
endif
return rta

function  viectrlcuit(xxdni,xcuil,xsexo,pnombre,xtitu)
local rta:= .f.
local xnombre:= ""
local xcuitorig:= xcuil
local ctrlcuil:= {}
local masparecido:= {}
local strparecido:= {}
local nombrespare:= {}
local xxxnombre:= alltrim(pnombre)
local xops
local vcuilorig:= xcuil
local ini
local res:= .f.
local ca:= select()
pnombre:= sololetras(pnombre)
/*
00000000000 - 20-24852264-0 cuita
20-24852264-1 - 27-00000000-2 cuitb
27-0000000-3 - 27-2222222-2 cuitc
27-2222222-3 - 34-99925770-6 cuitd 

00-00000000-0   20-24000000-0 cuita
20-24000000-1   23-00000000-0 cuitb
23-00000000-1   27-11111111-1 cuitc
27-11111111-2   27-33333333-3 cuitd
27-33333333-4   34-99925770-6 cuite
*/

if !empty(xsexo)
   if cuil->(dbSeek(str(xxdni,8)+xsexo,.f.)) .and. cuil->validado=="S"
      xcuil:= val(cuil->cuil)
      rta:= .t.
      return rta
   endif      
endif      


ini:= left(str(xcuil,11),2)
xcuil:= val("20"+strzero(xxdni,8)+"0")
if xcuil>0
   for xl:= 1 to 4
      rta:= .f.
      rcuil->(dbgotop())
      rcuil->(dbseek(str(xcuil,11),.t.))
      if rcuil->(!eof())
         _alias:= alltrim(rcuil->base)
	 select (_alias)
         rta:= (_alias)->(dbseek(left(str(xcuil,11),10),.f.))
	 select (ca)
         if rta
            xcuil:= val((_alias)->cuit)
            xnombre:= sololetras((_alias)->nombre)
            aAdd(masparecido,xcuil)
            aAdd(nombrespare,xnombre)
            aAdd(strparecido,str(xcuil,11)+" "+alltrim((_alias)->nombre))
         endif
      endif	 
      if rta
         if xcuil==vcuilorig
	    //este esta ok
	    res:= .t.
	    exit	 
	 endif
      endif
      if left(str(xcuil,11),2)=="20"
         xcuil:= val("23"+substr(str(xcuil,11),3,8)+"0")
      else
         if left(str(xcuil,11),2)=="23"
  	    xcuil:= val("24"+substr(str(xcuil,11),3,8)+"0")
	 else
            if left(str(xcuil,11),2)=="24"
   	       xcuil:= val("27"+substr(str(xcuil,11),3,8)+"0")
	    endif    	  
	 endif
      endif
   endfor
endif
if !res
   rta:= .f.
   if len(strparecido)==0
      xcuil:= xcuitorig
      rta:= .t.
   else
      xops:= 0
      primops:= 0
      for i:= 1 to len(nombrespare)
          if nombrespare[i]==pnombre
	     xops:= i
	  endif
	  if left(nombrespare[i],3)==left(pnombre,3) .and. primops==0
	     primops:= i
	  endif
      endfor
      if xops=0
         xcuil:= xcuitorig
      else
         xcuil:= masparecido[xops]
      endif
      rta:= .t.
   endif
else
   rta:= .t.
endif
Return rta

/*
function sololetras(x)
local rta:= ""
local i
x:= strtran(alltrim(x)," ","")
for i:= 1 to len(x)
   if isalpha(substr(x,i,1))
      rta+= substr(x,i,1)
   endif
endfor      
return rta*/


function viegetcuil2(xdni,xsexo,xcuil,xnomb)
local rta:= .t.
local xrn:= 0
local or:= mae_cred->(indexord())
local rn:= mae_cred->(recno())
if cuil->(dbSeek(str(xdni,8)+xsexo,.f.))
   xcuil:= val(cuil->cuil)
   xnomb:= cuil->nombre
   rta:= .f.
else
   //busco en las bases de datos
   if mae_cli->(cmpReturn(xDni,,1,.f.))
      //busco en el archivo de creditos
      mae_cred->(ordSetFocus(1))
      mae_cred->(dbSeek(xdni,.f.))
      While mae_cred->(!Eof() .and. codsolic==xdni)
         if mae_cred->(recno())>xrn
            xrn:= mae_cred->(recno())
            auxcuit:= mae_cred->njub
            auxcuit:= alltrim(auxcuit)
            if len(auxcuit)==11 .and. val(substr(auxcuit,3,8))==xdni
               xcuil:= val(auxcuit)
               rta:= .f.
            endif
         endif
         mae_cred->(dbSkip())
      Enddo
      mae_cred->(ordSetFocus(2))
      mae_cred->(dbSeek(xdni,.f.))
      While mae_cred->(!Eof() .and. codgara==xdni)
         if mae_cred->(recno())>xrn
            xrn:= mae_cred->(recno())
            auxcuit:= mae_cred->gnjub
            auxcuit:= alltrim(auxcuit)
            if len(auxcuit)==11 .and. val(substr(auxcuit,3,8))==xdni
               xcuil:= val(auxcuit)
               rta:= .f.
            endif
         endif
         mae_cred->(dbSkip())
      Enddo
      mae_cred->(ordSetFocus(or))
      mae_cred->(dbGoto(rn))
   endif
endif
return rta


procedure impcuota()
return 
procedure addmovirm()
return
procedure prntiraabo()
return
procedure buscocarta()
return
procedure versoltarj()
return
procedure gethono()
return
procedure print_fact()
return
procedure print_sol()
return
procedure anexodatospers()
return
procedure formapago()
return
procedure topebonos()
return
procedure imputadescu()
return
procedure imputamov()
return
procedure savepuntos()
return
procedure chkboletin()
return

Function bajaAutom(ndni)
Local rn:= boletin->(recno())
Local or:= boletin->(indexord())

   boletin->(dbSetOrder(2))
   if boletin->(cmpreturn(ndni,,2,.f.))
      while boletin->(!Eof() .and. titular==ndni)
         if boletin->(((codigo>=1 .and. codigo<=3) .or. (codigo>=7 .and. codigo<=11) .or. codigo==13) .and. imprime$" S")
             boletin->(nrlock())
             modibole->(ndbappend())
             replace modibole->Fecmod with myDate(),modibole->horamod with left(time(),5),;
                     modibole->UserId with "autom",modibole->Operacion with "B",;
                     modibole->ntarj with boletin->ntarj,modibole->VieMotiv with boletin->motivo,;
                     modibole->VieFec with boletin->fecha,;
                     modibole->VieNMotiv with boletin->codigo
             modibole->(ndbunlock())
             modibole->(dbcommit())
             replace boletin->userid with n_UserID()
             boletin->(dbDelete())
             boletin->(ndbunlock())
             boletin->(dbcommit())
         endif
         boletin->(dbSkip())
      enddo
   endif
   boletin->(dbSetOrder(or))
   boletin->(dbgoto(rn))
   Return


procedure infcuecor()
return
procedure consu_tarj()
return
procedure cambio()
return
procedure pcartaincob()
return
procedure en_ajt()
return
procedure print_liq()
return
procedure ayutarj()
return
procedure addcarta()
return
procedure t_en_abo()
return
procedure carga_gasbc()
return
procedure anulapuntos()
return
procedure pcartaexjud()
return
Procedure pcartaprejud()
return
Procedure pcartajudi()
return
Procedure lstinformeabo()
return
Procedure en_ajt_blue()
return
Procedure ncierre()
return
Procedure getmoratarj()
return
Procedure prninfocob()
return
Procedure saldo_tarj()
return
Procedure ccm_ct()
return
Procedure ccm_ct_emp()
return
Procedure ayucli()
return
Procedure ctrldni()
return
Procedure carga_cli()
return
Procedure barrios()
return
Procedure swpruncmd()
return
Procedure swperrlev()
return
Procedure abmtabla()
return
Procedure ayucomercios()
return
Procedure ayuopercomercio()
return
Procedure whenopercomercio()
return
Procedure valicapi()
return
Procedure valicuot()
return
Procedure getcuota()
return
Procedure sellafut()
return

Function boleAutom(xmotivo,xdni,solodni,starj)
/*
1 atraso
2 exceso
3 seven
4 extravio/robo
5 baja/devuelta
6 no autorizado
7 cobrador
8 extrajudicial
9 abogado
10 incobrable
11 garantia
12 tarjeta sin activar
13 Credito
14 Fallecido
*/
local ldni:= {},i,xoper,rta:= .f.,trn:= tarjetas->(recno())
local tor:= tarjetas->(indexord())
if solodni==nil
   solodni:= .f.
endif
if !solodni //cambiado 21/10/2004
   ldni:= listagar(xdni)
else
   ldni:= {xdni}
endif
for i:= 1 to len(ldni)
   if solodni
      xxok:= tarjetas->(cmpreturn(starj,,3,.f.))
   else
      xxok:= tarjetas->(cmpreturn(ldni[i],,1,.f.))
   endif
   if xxok
      if boletin->(cmpreturn(tarjetas->ntarj,,1,.f.))
         // ya esta en boletin
         do case
         case boletin->codigo==6 .or. boletin->codigo==4 .or. boletin->codigo==5 .or. boletin->codigo==14
            //no toco esta tarjeta
            loop
         endcase
         boletin->(nrLock())
         xOper:= "M"
         do case
         case xmotivo==1
            xxmotivo:= "ATRASO"
         case xmotivo==2
            xxmotivo:= "EXCESO"
         case xmotivo==3
            xxmotivo:= "SEVEN"
            //si el nuevo motivo es seven
            //y ya figura en boletin
            //no toco esta tarjeta
            loop
         case xmotivo==4
            xxmotivo:= "EXT/R."
         case xmotivo==5
            xxmotivo:= "DEVUEL"
         case xmotivo==6
            xxmotivo:= "NO AUT"
         case xmotivo==7
            xxmotivo:= "COBRAD"
         case xmotivo==8
            xxmotivo:= "EXTRAF"
         case xmotivo==9
            xxmotivo:= "ABOGAD"
         case xmotivo==10
            xxmotivo:= "INCOBR"
         case xmotivo==11
            xxmotivo:= "GARANT"
         case xmotivo==12
            xxmotivo:= "S.ACT."
         case xmotivo==13
            xxmotivo:= "CREDI."
         case xmotivo==14
            xxmotivo:= "FALLE."
         endcase
      else
         // no esta en boletin
         boletin->(ndbAppend())
         xOper:= "A"
         do case
         case xmotivo==1
            xxmotivo:= "ATRASO"
         case xmotivo==2
            xxmotivo:= "EXCESO"
         case xmotivo==3
            xxmotivo:= "SEVEN"
         case xmotivo==4
            xxmotivo:= "EXT/R."
         case xmotivo==5
            xxmotivo:= "DEVUEL"
         case xmotivo==6
            xxmotivo:= "NO AUT"
         case xmotivo==7
            xxmotivo:= "COBRAD"
         case xmotivo==8
            xxmotivo:= "EXTRAF"
         case xmotivo==9
            xxmotivo:= "ABOGAD"
         case xmotivo==10
            xxmotivo:= "INCOBR"
         case xmotivo==11
            xxmotivo:= "GARANT"
         case xmotivo==12
            xxmotivo:= "S.ACT."
         case xmotivo==13
            xxmotivo:= "CREDI."
         case xmotivo==14
            xxmotivo:= "FALLE."
         endcase
      endif
      rta:= .t.
      nuemot:= xmotivo
      oldmot:= boletin->codigo
      replace boletin->ntarj   with tarjetas->ntarj
      replace boletin->titular with tarjetas->titular
      replace boletin->codigo  with xmotivo
      replace boletin->motivo  with xxmotivo
      if nuemot!=oldmot
         modibole->(ndbappend())
         replace modibole->Fecmod     with date(),;
                 modibole->horamod    with left(time(),5),;
                 modibole->UserId     with n_UserId(),;
                 modibole->Operacion  with xOper,;
                 modibole->ntarj      with tarjetas->ntarj,;
                 modibole->VieNMotiv  with oldmot,;
                 modibole->NueNMotiv  with nuemot,;
                 modibole->viefec     with boletin->fecha
         modibole->(ndbunlock())
         modibole->(dbcommit())
      endif
      replace boletin->userid with n_UserID()
      if empty(boletin->fecha) .or. oldMot<>0
         replace boletin->fecha with date()
      endif
      boletin->(ndbunlock())
      boletin->(dbcommit())
   endif
endfor
tarjetas->(dbgoto(trn))
tarjetas->(dbSetOrder(tor))
return rta

procedure tb(_p,msg)
if _p<>nil
   @ _rr,_cc Say msg
   _rr++
   if _rr>24
      _rr:= 10
      _cc+= 25
   endif
endif
return

Function _tem(a,m)
if a==nil
   return param->tem
else
   //buscar en archivo de cierres
   cierres->(dbsetorder(1))
   if cierres->(dbseek(str(a,4)+str(m,2),.f.)) .and. cierres->tem<>0
      return cierres->tem/1.21
   else      
      return param->tem
   endif
endif
