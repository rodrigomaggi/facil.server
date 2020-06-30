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
