#include "print.ch"
#include "inkey.ch"
#define ctx color ngetcolor(6)


Procedure creditosgv()
/*
sgv1->(dbgotop())
while sgv1->(!eof())
    xddescu:= sgv1->debe
    xtej:= .f.
    if en_ajt(sgv1->titular,,sgv1->ntarj)
        if T_en_Abo()
	    xddescu:= 0
        else
    	    xtej:= .t.
	endif
    endif
    if Round(xddescu,2)<>0
	xrec:= "CR.SGV"
	cta_Tarj->(ndbAppend())
        replace cta_Tarj->USERID  with "CSGV"
        replace cta_Tarj->TITULAR with sgv1->titular
        replace cta_Tarj->DNI     with sgv1->titular
        replace cta_Tarj->NTARJ   with sgv1->nTarj
        replace cta_Tarj->FECALT  with myDate()
        replace cta_Tarj->FECMOV  with myDate()
        replace cta_Tarj->CODINT  with 12
        replace cta_Tarj->DEBE    with 0
        replace cta_Tarj->HABER   with xddescu
        replace cta_Tarj->NROLIQ  with '' //poner ultima liquidacion
        replace cta_Tarj->NROREC  with xrec
        replace cta_tarj->moneda with "P"
        ImputaDescu(sgv1->titular,sgv1->ntarj,xddescu,xrec,"",0,,if(xtej,"E"," "),,"P")
	dbunlockall()
	dbcommitall()
    endif
    sgv1->(dbskip())
enddo
error("fin")
*/
return


Procedure AjuSellados()
local aLiq:= {}
   if !n_Login()
      Return
   endif

select li4
dbgotop()
while li4->(!eof())
    xpos:= ascan(aLiq,{|x| x[1]==li4->titular})
    if xpos==0
	aAdd(aLiq,{li4->titular,li4->ajusellado})
    else
	aLiq[xpos,2]+= li4->ajusellado
    endif
    li4->(dbskip())
enddo
for xpos:= 1 to len(aLiq)
    xdni:= aLiq[xpos,1]
    xajusellado:= aLiq[xpos,2]
    if xajusellado>0
	xsellaFut:= SellaFut(xdni)
	cta_tarj->(dbSetOrder(1))
	cta_tarj->(dbSeek(str(xdni,8),.f.))
        xSaldo:= 0
	xAju:= 0
	while cta_tarj->(!Eof() .and. titular==xdni)
	    if cta_tarj->moneda<>"D"
    		xSaldo+= cta_tarj->(debe-haber)
	    endif
	    if cta_tarj->fecmov==date()-1 .and. cta_tarj->codint==13
		xAju+= cta_tarj->(debe-haber)
	    endif
	    cta_tarj->(dbSkip())
	endDo
	xSaldo+= xSellaFut
	if round(xSaldo,2)>0 .and. xAju==0
	    Error(str(xdni),str(xAjuSellado))
    	    tarjetas->(cmpreturn(xdni,,1,.f.))
	    dnTarj:= tarjetas->ntarj
    	    cta_tarj->(ndbAppend())
    	    replace cta_Tarj->USERID  with "AJUSELLO"
    	    replace cta_Tarj->TITULAR with xdni
    	    replace cta_Tarj->DNI     with xdni
    	    replace cta_Tarj->NTARJ   with dNTarj
    	    replace cta_Tarj->FECALT  with myDate()
    	    replace cta_Tarj->FECMOV  with myDate()
    	    replace cta_Tarj->CODINT  with 13
            replace cta_Tarj->DEBE    with xAjuSellado

    	    imputarj->(ndbappend())
    	    imputarj->titular := xdni
    	    imputarj->ntarj := dntarj
    	    imputarj->codint:= 7
    	    imputarj->fecha:= myDate()
    	    imputarj->venc:= myDate()
    	    imputarj->ajustes:= xAjuSellado
    	    ImputaMov(xdni,dnTarj,0,"","",0)
	endif
    endif
endfor
Return



procedure getmail(x)
if !empty(x)
   if "@"$x .and. "."$x
      x:= alltrim(x)
   else
      x:= ""
   endif
endif
return alltrim(x)

procedure mailliq(dia9,auto)
local fin:= .f.
local ca:= select()
ifnil(@auto,.f.)
ifnil(@dia9,.f.)
if !(auto .or. dia9)
   if !n_Login()
      Return
   endif
   if !Autorizado({"SUPER","SUPLENTE"})
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      return
   endif
endif
if !auto
    GetCAnt()
    xfc:= cierres->feccierre
    cierres->(dbskip(-1))
    xfca:= cierres->feccierre
    cierres->(dbskip())
endif

if !auto
    if !dia9
	mendesde("Enviar Mails de resumenes",time())
	addproceso("ENVIO DE RESUMENES POR MAIL","ENVIO DE RESUMENES POR MAIL")
    else
	addproceso("RECORDATORIO DE VENCIMIENTO POR MAIL","RECORDATORIO DE VENCIMIENTO POR MAIL")
    endif
    _xp:= procesos->(recno())
endif
mailsenviados:= 0

if !auto
    select liquida
    dbsetorder(1)
    set filter to feccierre==xfc
    dbgotop()
    bbb:= {|| !eof() }
else
    bbb:= {|| !fin }
    fin:= .f.
    select liquida
endif
while eval(bbb)
   fin:= .t.
   if !en_ajt(liquida->titular) 
      if mae_cli->(cmpreturn(liquida->titular,,1,.f.))
         xmail:= getmail(mae_cli->email)
         if !empty(xmail) .and. file('/srv/pdfs/'+left(dtos(liquida->fecvenc),6)+'/'+strzero(liquida->titular,8)+'.pdf')
            if liquida->sald_act>0
	       //ver si no han tenido pagos desde la liquidacion
		nopago:= .t.
		if !auto
            	    Cta_Tarj->(ordSetFocus(1))
            	    Cta_Tarj->(cmpReturn(Str(liquida->titular,8)+DToS(xfc+1),,1,.t.))
            	    While Cta_Tarj->(!Eof() .and. Titular==liquida->titular)
                	if cta_tarj->codint==2 .or. cta_tarj->codint==10
  			    if Round(Cta_Tarj->(Haber-Debe),2)<>0
		    		nopago:= .f.
		    		exit
		    	    endif
	        	endif
			cta_tarj->(dbskip())
	    	    enddo
		endif
	        if nopago .or. auto
   	          //enviar mail
	          lf:= chr(10)
	          datos:= "<?php"+lf
	          datos+= "$nombre = '"+alltrim(mae_cli->nombre)+"';"+lf
                  datos+= "$email  = '"+xmail+"';"+lf
		  if !dia9
	             datos+= "$tema   = 'Tarjeta Facil Card - Aviso de Vencimiento "+dtoc(liquida->fecvenc)+"';"+lf
		  else
	             datos+= "$tema   = 'Tarjeta Facil Card - Recordatorio de Aviso de Vencimiento "+dtoc(liquida->fecvenc)+"';"+lf
		  endif

		//  if file('/srv/pdfs/'+left(dtos(liquida->fecvenc),6)+'/'+strzero(liquida->titular,8)+'.pdf')
		//     datos+= "$pdf = '/srv/pdfs/"+left(dtos(liquida->fecvenc),6)+"/"+strzero(liquida->titular,8)+".pdf';"+lf
		//  else
		       datos+= "$pdf = '';"+lf
		//  endif

		  datos+= "$pdfs = '"+left(dtos(liquida->fecvenc),6)+"/"+strzero(liquida->titular,8)+".pdf';"+lf

                  datos+= "$vencimiento = '"+dtoc(liquida->fecvenc)+"';"+lf
                  datos+= "$strfecha = '"+strfec+"';"+lf
                  datos+= "$monto = '$"+alltrim(str(liquida->sald_act,10,2))+"';"+lf
                  datos+= "$pagomin = '$"+alltrim(str(max(liquida->(Sald_act*(pagomin/100)),0),10,2))+"';"+lf

                  datos+= "$body = file_get_contents('/var/www/phpmailer/vencim.htm', dirname(__FILE__));"+lf
                  //datos+= "$body = eregi_replace('[\]','',$body);"+lf

                  datos+= "$body = str_replace('%pdfs%',$pdfs,$body);"+lf
                  datos+= "$body = str_replace('%nombre%',$nombre,$body);"+lf
                  datos+= "$body = str_replace('%email%',$email,$body);"+lf
                  datos+= "$body = str_replace('%vencimiento%',$vencimiento,$body);"+lf
                  datos+= "$body = str_replace('%strfecha%',$strfecha,$body);"+lf
                  datos+= "$body = str_replace('%monto%',$monto,$body);"+lf
                  datos+= "$body = str_replace('%pagomin%',$pagomin,$body);"+lf
	          datos+= "?>"
	          memowrit('/datos/sistema/datos.php',datos)
	    
	          __run('php -f /var/www/phpmailer/enviar.php')

                  ctrlcart->(ndbappend())
                  ctrlcart->fecha:= mydate()
                  ctrlcart->hora:= time()
                  ctrlcart->dni:= mae_cli->codigo
		  if !dia9
                     ctrlcart->tipocart:= "RES.TARJ.X MAIL"
		  else
                     ctrlcart->tipocart:= "AVISO VTOX MAIL"
		  endif
                  ctrlcart->titular:= liquida->titular
                  ctrlcart->email:= xmail
                  ctrlcart->adj:= 'vencim.html'
                  ctrlcart->(dbunlock())
                  ctrlcart->(dbcommit())
		  mailsenviados++
	       endif
   	    endif
         endif
      endif
   endif
   if !auto
      dbskip()
   else
      exit
   endif
enddo
if !auto
    if mailsenviados==0
	endproceso("No se envio ningun mail",_xp)    
	if !dia9
	    Error("no se envio ningun mail","verifique si se hicieron los pdfs")
        endif
    else
	endproceso("mails enviados "+str(mailsenviados),_xp)    
        endproceso(,_xp)    
	if !dia9
	    Error("mails enviados "+str(mailsenviados))
        endif
    endif
    if !dia9
	menhasta()
    endif
endif
select (ca)
return

procedure arreglaeq()
error("arreglo")
xcierreant:= ctod("21/04/2010")
select liquida
set filter to feccierre==ctod("21/05/2010")
dbgotop()
while liquida->(!eof())
   if !en_ajt(liquida->titular)
  	      tcup:= 0
              Cta_Tarj->(ordSetFocus(1))
              if Cta_Tarj->(cmpReturn(Str(liquida->titular,8)+dtos(xCierreAnt+1),,1,.t.))
                  While Cta_Tarj->(!Eof() .and. Titular==liquida->titular)
                     if Cta_Tarj->CodInt==1
                        tcup+= Cta_tarj->(Debe-Haber)
                     endif
                     Cta_Tarj->(dbSkip())
                  EndDo
	          getteams(liquida->titular,tcup,"",liquida->nroliq)
	      endif
    endif
    liquida->(dbskip())
enddo
return

Procedure cuponesafip()
xfec2:= fstday(date())-1
xfec1:= fstday(xfec2)
montomin:= 3000
while .t.
   nRecu(5,5,10,70)
   @ 6,6 Say " Fecha desde:" get xfec1
   @ 7,6 Say "       hasta:" get xfec2
   @ 8,6 Say "Monto minimo:" get montomin Picture "9999999.99"
   read
   if lastkey()==27
      exit
   endif
   select cta_tarj
   dbsetorder(4)
   dbseek(dtos(xfec1),.t.)
   aTitulares:= {}
   while !eof() .and. fecalt<=xfec2
      if codint==1
         xpos:= aScan(aTitulares,{|x| x[1] == titular})
         if xpos==0
            aAdd(aTitulares,{titular,debe})
	 else    
  	    aTitulares[xpos,2]+= debe
         endif 
      endif	 
      dbskip()
   enddo
   xcant:= 0
   for j:= 1 to len(aTitulares)
      if aTitulares[j,2]>=montomin
	 xcant++
      endif
   endfor      
   if xcant==0
      Error("SIN DATOS")
   endif      
   if xcant>0
      aTitu:= {}
      aAdi:= {}
      Error("Hay "+str(xcant,2)+" cuentas para informarse")
      aComercios:= {}
      select cupones
      dbsetorder(2)
      select comercio
      dbsetorder(1)
      select cta_tarj
      dbsetorder(1)
      for j:= 1 to len(aTitulares)
         if aTitulares[j,2]>=montomin
	    montotitu:= 0 
	    montoadi:= 0
            dbseek(str(aTitulares[j,1],8)+dtos(xfec1),.t.)
	    while cta_tarj->(!eof() .and. titular==aTitulares[j,1] .and. fecalt<=xfec2)
               if codint==1
		  if cupones->(dbseek(cta_tarj->cupon,.f.))
		     if comercio->(dbseek(cupones->comercio,.f.))
		        auxpos:= aScan(aComercios,{|x| x[1]==cupones->comercio})
			if auxpos==0
  		           aAdd(aComercios,{cupones->comercio,comercio->(recno()),round(debe,0)})
			else
			   aComercios[auxpos,3]+= round(debe,0)
			endif   
  	                if titular==dni
  	                   montotitu+= round(debe,0)
  		        else
			   apos:= aScan(aAdi,{|x| x[2]==dni})
			   if apos==0
   			      aAdd(aAdi,{titular,dni,round(debe,0),0})
			   else
			      aAdi[apos,3]+= round(debe,0)
			   endif
  	                   montoadi+= round(debe,0)
 	                endif
		     endif
		  endif     
	       endif
	       cta_tarj->(dbskip())
	    enddo
            if montotitu+montoadi>=montomin
   	       tarjetas->(dbsetorder(2))
	       tarjetas->(dbseek(aTitulares[j,1],.f.))
	       xcanttarj:= 0
	       while tarjetas->(!eof() .and. titular==aTitulares[j,1])
	          apos:= ascan(aAdi,{|x| x[2]==tarjetas->dni})
		  if apos>0
		     aAdi[apos,4]:= tarjetas->(recno())
		  endif
	          xcanttarj++
	          tarjetas->(dbskip())
	       enddo
   	       tarjetas->(dbsetorder(1))
	       tarjetas->(dbseek(aTitulares[j,1],.f.))
	       mae_cli->(cmpreturn(aTitulares[j,1],,1,.f.))
	       nRecu(1,1,20,70)
	       xnombre:= left(mae_cli->nombre,25)
               xCalle:= left(mae_cli->domicilio,30)
	       xNumero:= space(6)
	       xOfiDepto:= space(5)
	       xSector:= space(5)
	       xTorre:= space(5)
	       xManzana:= space(5)
	       xPiso:= space(5)
	       xCP:= str(mae_cli->codpost,10)
	       xLocalidad:= padr(mae_cli->localidad,60)
	       
	       nrecu(1,1,13,90)
	       @ 2,2 Say "Nombre:" Get xnombre Picture "@!"
	       /*
	       @ 3,2 Say "Domicilio: "+mae_cli->domicilio 
	       @ 4,2 Say "Calle:" Get xcalle Picture "@!"
	       @ 5,2 Say "Numero:" Get xNumero Picture "@!"
	       @ 6,2 Say "Ofi/Depto:" Get xOfiDepto Picture "@!"
	       @ 7,2 Say "Sector:" Get xSector Picture "@!"
	       @ 8,2 Say "Torre:" Get xTorre Picture "@!"
	       @ 9,2 Say "Manzana:" Get xManzana Picture "@!"
	       @10,2 Say "Piso:" Get xPiso Picture "@!"
	       @11,2 Say "C.Postal:" Get xCP Picture "@!"
	       @12,2 Say "Localidad:" Get xLocalidad Picture "@!"
	       */
	       Read
	       
	       aAdd(aTitu,{tarjetas->(recno()),tarjetas->titular,xnombre,;
	                   xcalle,xnumero,xOfiDepto,xsector,xtorre,xmanzana,xpiso,xCP,xLocalidad,;
			   xcanttarj-1,montotitu,montotitu+montoadi})
	       
	       
	    endif
	 endif
      endfor      
      
      
      aComer:= {}

      for c:= 1 to len(aComercios)
	  if aScan(aComer,{|x| x[1]==aComercios[c,2]})==0
             comercio->(dbgoto(aComercios[c,2]))

             nRecu(1,1,20,70)
             xnombre:= padr(comercio->nombre,50)
             xCalle:= left(comercio->domicilio,30)
             xNumero:= space(6)
             xOfiDepto:= space(5)
             xSector:= space(5)
             xTorre:= space(5)
             xManzana:= space(5)
             xPiso:= space(5)
             xCP:= str(comercio->codpost,10)
             xLocalidad:= padr(comercio->localidad,60)
	     xCuit:= val(strtran(alltrim(comercio->cuit),"-",""))
	       
	     nrecu(1,1,14,90)
	     @ 2,2 Say "Nombre:" Get xnombre Picture "@!" when .f.
	     @ 3,2 Say "CUIT:"   Get xcuit Picture "99999999999"
	     @ 4,2 Say "Domicilio: "+comercio->domicilio 
	     /*
	     @ 5,2 Say "Calle:" Get xcalle Picture "@!" when .f.
	     @ 6,2 Say "Numero:" Get xNumero Picture "@!" when .f.
	     @ 7,2 Say "Ofi/Depto:" Get xOfiDepto Picture "@!"
	     @ 8,2 Say "Sector:" Get xSector Picture "@!"
	     @ 9,2 Say "Torre:" Get xTorre Picture "@!"
	     @10,2 Say "Manzana:" Get xManzana Picture "@!"
	     @11,2 Say "Piso:" Get xPiso Picture "@!"
	     @12,2 Say "C.Postal:" Get xCP Picture "@!"
	     @13,2 Say "Localidad:" Get xLocalidad Picture "@!"
	     */
	     Read
	     
	     aAdd(aComer,{comercio->(recno()),comercio->comercio,xnombre,;
	                  xcalle,xnumero,xOfiDepto,xsector,xtorre,xmanzana,xpiso,xCP,xLocalidad,aComercios[c,3],xcuit})

         endif
      endfor
      
      buff1:= ""
      buff2:= ""
      buff3:= ""
      for j:= 1 to len(aTitu)
         tarjetas->(dbgoto(aTitu[j,1]))
         buff1+= strzero(val(strtran(tarjetas->ntarj,"-","")),16)+;
         "96"+;
	 strzero(tarjetas->dni,11)+;
	 aTitu[j,3]+;
	 strzero(aTitu[j,13],2)+;
	 "30694291674"+;
	 "0"+;
	 strzero(aTitu[j,14],12)+;
	 "0"+;
	 strzero(aTitu[j,15],12)+;
	 "0"+;
	 strzero(aTitu[j,15],12)+;
	 "0"+;
	 strzero(0,12)+;
	 "0"+chr(13)+chr(10)
      endfor
      //aca finalizo el archivo de tarjetas
      //aca comienzo el archivo de adicionales
      for a:= 1 to len(aAdi)
   	 tarjetas->(dbsetorder(2))
	 tarjetas->(dbseek(aAdi[a,1],.f.))
	 xntarj:= tarjetas->ntarj
         tarjetas->(dbgoto(aAdi[a,4]))
	 xntarjadi:= tarjetas->ntarj
	 mae_cli->(cmpreturn(tarjetas->dni,,1,.f.))
         buff2+= strzero(val(strtran(xntarj,"-","")),16)+;
         strzero(val(strtran(xntarjadi,"-","")),16)+;
         "96"+;
	 strzero(tarjetas->dni,11)+;
         left(mae_cli->nombre,25)+;
	 '0'+;
	 strzero(aAdi[a,3],12)+;
	 '0'+;
	 strzero(0,12)+chr(13)+chr(10)
      endfor
      //aca finalizo los adicionales
      //aca comienzo el de comercios
      for c:= 1 to len(aComer)
          comercio->(dbgoto(aComer[c,1]))
	  buff3+= str(aComer[c,14],11)+;
          "00"+; //tipo cuenta
          "0000000000000000000000"+; //n de identificacion
          "30694291674"+;
	  "01"+; //tipo de produto
	  "07"+; //codigo rubro
	  "0"+;
     	  strzero(aComer[c,13],12)+;
	  "04"+chr(13)+chr(10) //cheque
      endfor
      memowrit('/datos/sistema/afip_tit.txt',buff1)
      memowrit('/datos/sistema/afip_adi.txt',buff2)
      memowrit('/datos/sistema/afip_com.txt',buff3)
      memowrit('/var/www/phpmailer/periodo.php','<?php $periodo="'+substr(dtoc(xfec1),4)+'"; ?>')
      __run('php -f /var/www/phpmailer/mailafip.php')
   endif
   xfec1:= xfec2+1
   xfec2:= lstday(xfec1)
   exit
enddo
return

Procedure LstCelu()
Local xFec1:= xFec2:= mydate()
while .t.
   nRecu(5,5,20,70)
   @ 6,6 Say "Fecha desde:" Get xFec1 valid !empty(xFec1)
   @ 7,6 Say "      hasta:" Get xFec2 valid xFec2 >= xFec1
   Read
   if lastkey()==27
      exit
   endif
   startprn(,1)
   ? "Listado de Control de Ventas de Celulares    ",mydate(),time()
   ? "Periodo:",xfec1,xfec2
   ? " Nro. Fecha    Cupon          DNI          TARJETA SUC PLAN"
   // 12345 12345678 123456789 12345678 12-12-12345678-01 12 123
   xcant:= 0
   cupones->(dbsetorder(4))
   cupones->(dbseek(dtos(xFec1),.t.))
   while cupones->(!eof() .and. fecpres<=xFec2)
      if cupones->plan$"^ZC ^AC ^"
	 xcant++
         ? str(xcant,5),cupones->fecpres,cupones->nrocupon,cupones->dni,cupones->ntarj,cupones->sucursal,cupones->plan
      endif
      cupones->(dbskip())
   enddo
   ? "Total de Cupones:",str(xCant,5)
   cupones->(dbsetorder(1))
   eject()
   endprn()   
enddo
Return

Procedure oper_tarj()
Local xFec
Local xIni
/* armar un listado de operaciones con los cupones cargados en el mes
   e ir discriminando por
   Adelantos (ver distintos planes Z J PRO etc)
   Impuestos y Servicios
   Comercios
   ir tomando lo cargado diario y el acumulado mensual
   y tambien discriminar por sucursal....
*/
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
xIni= fstday(mydate())
xFec:= mydate()
nRecu(5,5,10,70)
@ 6,6 Say "Fecha Desde:" Get xIni 
@ 7,6 Say "      Hasta:" Get xFec valid xIni<=xFec
Read
if lastkey()==27
   return
endif
aResult:= {}
startprn(,1)
Select Cupones
set order to 4 //dtos(fecpres)+str(comercio)
dbSeek(dtos(xIni),.t.)
While !Eof() .and. fecpres<=xFec
   msubtot:= 0
   mtotal:= 0
   manticli:= 0
   mcomision:= 0
   manticipo:= 0
   minteres:= 0
   do case
   case comercio==3000
      xplan:= "ADEL."+plan
      manticli:= 0
      if plan=="MAR"
         msubtot:= total
         mtotal:= 0
      else
         if cupones->fecalt>ctod("21/01/2005") .and. cupones->fecalt<=ctod("31/01/2012")
            msubtot:= total
            mtotal:= msubtot/(1+comision)
            mcomision:= round((msubtot-mtotal),2)
            manticli:= mcomision
            if cupones->fecalt>ctod("12/11/2007")
               mtotal:= int(total-(mcomision*0.70))
	    else   
               mtotal:= int(total-(mcomision/2))
	    endif   
            if cupones->fecalt>=ctod("26/09/2006")
               //redondear el capital de 5 en 5
               auxi:= val(substr(str(mtotal,10,2),7,1))
               do case
               case auxi==0
                  xsuma:= 0
               case auxi==1
                  xsuma:= -1
               case auxi==2
                  xsuma:= -2
               case auxi==3
                  xsuma:= 2
               case auxi==4
                  xsuma:= 1
               case auxi==5
                  xsuma:= 0
               case auxi==6
                  xsuma:= -1
               case auxi==7
                  xsuma:= -2
               case auxi==8
                  xsuma:= 2
               case auxi==9
                  xsuma:= 1
               endcase
            else
               xsuma:= 0
            endif
            mtotal+= xsuma
            mcomision:= round(msubtot-mtotal,2)
            manticli:= round(manticli-mcomision,2)
         else
            msubtot:= total
            mtotal:= msubtot/(1+comision)
         endif
      endif
      mcomision:= msubtot-mtotal
      /*
      ntcomis+=round(mcomision,2)
      ntsubtot+=round(msubtot,2)
      ntanticli+= manticli
      */
   case comercio==3001
      xplan:= "CELULAR"
      manticli:= 0
      msubtot:= total
      mtotal:= msubtot/(1+comision)
      mcomision:= round((msubtot-mtotal),2)
      manticli:= mcomision
      mtotal:= int(total-(mcomision/2))
      //redondear el capital de 5 en 5
      auxi:= val(substr(str(mtotal,10,2),7,1))
      do case
       case auxi==0
          xsuma:= 0
       case auxi==1
          xsuma:= -1
       case auxi==2
          xsuma:= -2
       case auxi==3
          xsuma:= 2
       case auxi==4
          xsuma:= 1
       case auxi==5
          xsuma:= 0
       case auxi==6
          xsuma:= -1
       case auxi==7
          xsuma:= -2
       case auxi==8
          xsuma:= 2
       case auxi==9
          xsuma:= 1
      endcase
      mtotal+= xsuma
      mcomision:= round(msubtot-mtotal,2)
      manticli:= round(manticli-mcomision,2)
      mcomision:= msubtot-mtotal
   case comercio==99
      xplan:= "PROM."

      msubtot:= total
      mtotal:= msubtot/(1+(comision/100))
      mcomision:= msubtot-mtotal
      /*
      ntcomis+=round(mcomision,2)
      ntsubtot+=round(msubtot,2)
      */

   case str(comercio,3)$"^ 98^100^101^106^"
      xplan:= "IMP SERV."

      msubtot:= total
      mtotal:= msubtot/(1+(comision/100))
      mcomision:= msubtot-mtotal
      manticipo:= anticipo
      /*
      ntcomis+=round(mcomision,2)
      ntsubtot+=round(msubtot,2)
      totanti+= anticipo
      */

   case comercio==103
      xplan:= "IMP S/INT."

      msubtot:= total
      mtotal:= msubtot/(1+(comision/100))
      mcomision:= msubtot-mtotal
      manticipo:= anticipo
      /*
      ntcomis+=round(mcomision,2)
      ntsubtot+=round(msubtot,2)
      totanti+= anticipo
      */

   otherwise
      xplan:= "COM."
      minteres:= total-montobase
      msubtot:= montobase
      mtotal:= msubtot-minteres
      mcomision:= minteres


      if empty(cupones->Plan)
         //dTotal+=Cupones->MontoBase
         mcomision+= Cupones->(MontoBase*(Comision/100))
         mtotal-= Cupones->(MontoBase*(Comision/100))
      else
         //dTotal+=Round(Cupones->(Total/(1+comision)),2)
         //dTotComi+= 0
         Error(str(Cupones->(Total/(1+comision)),10,2),str(cupones->nrocupon),cupones->plan)
      endif


      /*
      ntinteres+= total-montobase
      ntsubtot+= montobase
      */
   endcase
   xpos:= aScan(aResult,{|x| x[1]==xplan})
   if xpos==0
      aAdd(aResult,{xplan,0,0,0,0,0,0,0,0})
      xpos:= len(aResult)
   endif
   xinc:= 0
   aResult[xpos,2+xinc]+= msubtot
   aResult[xpos,3+xinc]+= mtotal-manticli
   aResult[xpos,4+xinc]+= mcomision+manticli
   aResult[xpos,5+xinc]+= manticipo

   dbskip()
EndDo
aResult:= aSort(aResult,,,{|x,y| x[1]<y[1]})
? "PERIODO:",xini,xfec
? "RUBRO         TOT.CUPON    CAPITAL    INTERES  ANTICIPOS"
// 123456789012 1234567890 1234567890 1234567890 1234567890
tot1:= tot2:= tot3:= tot4:= 0
For i:= 1 to len(aResult)
   ? padr(aResult[i,1],12),;
     str(aResult[i, 2],10,2),;
     str(aResult[i, 3],10,2),;
     str(aResult[i, 4],10,2),;
     str(aResult[i, 5],10,2)
   tot1+= aResult[i, 2]
   tot2+= aResult[i, 3]
   tot3+= aResult[i, 4]
   tot4+= aResult[i, 5]
EndFor
? "TOTAL:      ",;
   str(tot1,10,2),;
   str(tot2,10,2),;
   str(tot3,10,2),;
   str(tot4,10,2)
//cobranzas
   aCob:= {}
   Select Cta_Tarj
   dbSetOrder(4)
   dbSeek(dtos(xIni),.t.)
   While !eof() .and. FecAlt<=xFec
      if !Empty(cta_tarj->nroRec)
         ttotal:= 0
         tpunit:= 0
         tgastos:= 0
         tdescuen:= 0
         xsuc:=val(subStr(cta_tarj->nroRec,2,1))
         do case
            case cta_tarj->codint==2
                 ttotal := cta_tarj->haber
            case cta_Tarj->codint==6
                 tpunit := cta_tarj->debe
            case cta_tarj->codint==10
                 tgastos:= cta_tarj->haber
                 ttotal := cta_tarj->haber
            case cta_tarj->codint==12
                 tdescuen:=cta_tarj->haber
         endCase
         xpos:= aScan(aCob,{|x| x[1]==xsuc})
         if xpos==0
            aAdd(aCob,{xsuc,0,0,0,0})
            xpos:= len(aCob)
         endif
         aCob[xpos,2]+= ttotal
         aCob[xpos,3]+= tpunit
         aCob[xpos,4]+= tgastos
         aCob[xpos,5]+= tdescuen
      endif
      skip
   endDo
   dbSetOrder(1)
   Select Aj_Tarj
   dbSetOrder(2)
   dbSeek(dtos(fstday(xFec)),.t.)
   While !eof() .and. FecMov<=xFec
      if !Empty(aj_tarj->Recibo)
         ttotal:= 0
         tpunit:= 0
         tgastos:= 0
         tdescuen:= 0
         xsuc:= aj_tarj->sucursal
         do case
            case aj_Tarj->codint==2
                 ttotal   := aj_tarj->haber
            case aj_Tarj->codint==7
                 tpunit   := aj_tarj->debe
            case aj_Tarj->codint==4
                 tdescuen := aj_tarj->haber
         endCase
         xpos:= aScan(aCob,{|x| x[1]==xsuc })
         if xpos==0
            aAdd(aCob,{xsuc,0,0,0,0})
            xpos:= len(aCob)
         endif
         aCob[xpos,2]+= ttotal
         aCob[xpos,3]+= tpunit
         aCob[xpos,4]+= tgastos
         aCob[xpos,5]+= tdescuen
      endif
      skip
   endDo

   aCob:= aSort(aCob,,,{|x,y| x[1] < y[1]})

   ?
   ? "RECIBO       CAPITAL   PUNITORIOS       GASTOS   DESCUENTOS        TOTAL"
   //"rec.b2: 123456789012 123456789012 123456789012 123456879012 123456789012
   tot1:= tot2:= tot3:= tot4:= tot5:= 0
   for x:= 1 to len(aCob)
      ? "REC.B"+str(aCob[x,1],1)+":",;
        str(aCob[x,2]-(aCob[x,3]+aCob[x,4]+aCob[x,5]),12,2),;
        str(aCob[x,3],12,2),;
        str(aCob[x,4],12,2),;
        str(aCob[x,5],12,2),;
        str(aCob[x,2],12,2)
        tot1+= aCob[x,2]-(aCob[x,3]+aCob[x,4]+aCob[x,5])
        tot2+= aCob[x,3]
        tot3+= aCob[x,4]
        tot4+= aCob[x,5]
        tot5+= aCob[x,2]
   endfor
   ? "TOTAL.:",;
        str(tot1,12,2),;
        str(tot2,12,2),;
        str(tot3,12,2),;
        str(tot4,12,2),;
        str(tot5,12,2)

//fin de cobranzas


eject
endprn()
Return

Function impcuota(n)
local rta
if n==1
   rta:= cupones->(impcuota+redondeo)
else
   rta:= cupones->impcuota
endif
Return rta

Function TopeBonos(xtitu,topefut)
topefut:= {}
/*
local porcbonos:= 0
local saldobonos:= 0
local saldopesos:= 0
local saldop100:= 0
local auxper
local totbonos:= totpesos100:= 0
local recliquida
local auxpagos
local porc
local porcp100
local fsp:= 0
local fsb:= 0
local rl:= liquida->(recno())

   topefut:= {}
   liquida->(cmpReturn(str(xtitu+1,8),,2,.t.))
   liquida->(ordSetFocus(2))
   liquida->(dbSkip(-1))
   liquida->(ordSetFocus(1))

   if liquida->Titular==xtitu .and. liquida->feccierre<myDate()
      ////////////
      //tengo que ver como esta compuesto el saldo actual de pesos
      //es decir cuantos pesos y cuantos bonos
      //y como hago eso
      //veo desde la primer liquidacion para adelante
      //si hay un cupon en bonos sumo al saldo de bonos
      //y si el saldo de bonos es mayor que el saldo de pesos el saldo
      //de bonos es = al saldo de pesos
      //sino el saldo de bonos es el calculado
      saldobonos:= 0
      saldopesos:= 0
      saldop100:= 0
      if Cup_Item->(cmpReturn(Str(liquida->titular),,3,.f.))
         Cup_Item->(ordSetFocus(3))
         while Cup_Item->(!Eof() .and. titular==liquida->titular)
            if Cup_Item->(str(ano)+str(mes)<=str(liquida->ano)+str(liquida->mes))
               auxper:= str(Cup_Item->ano)+str(cup_Item->mes)
               totbonos:= 0
               totpesos100:= 0
               while Cup_Item->(!Eof() .and. titular==liquida->titular .and. str(ano)+str(mes)==auxper)
                  cupones->(cmpReturn(cup_Item->nrocupon,,2,.f.))
                  if cupones->moneda<>"D"
                     if alltrim(cupones->cheque)=="BONOS"
                        totbonos+= impCuota(cup_item->cuota)
                     else
                        if !empty(cupones->cheque)
                           totpesos100+= impCuota(cup_item->cuota)
                        endif
                     endif
                  endif
                  cup_Item->(dbSkip())
               enddo
               //veo si la liquidacion de ese mes
               //el saldo en pesos es menor que el saldo en bonos
               //y entonces el saldo en bonos es el saldo en pesos
               recliquida:= liquida->(recno())
               liquida->(cmpReturn(Str(Tarjetas->titular)+auxper,,2,.f.))
               saldopesos:= liquida->sald_ant-(saldobonos+saldop100)
               auxpagos:= liquida->pagos
               if saldopesos>auxpagos
                  saldopesos-=auxpagos
                  auxpagos:= 0
               else
                  auxpagos-= saldopesos
                  saldopesos:= 0
               endif
               if saldobonos>auxpagos
                  saldobonos-=auxpagos
                  auxpagos:= 0
               else
                  auxpagos-= saldobonos
                  saldobonos:= 0
               endif
               if saldop100>auxpagos
                  saldop100-=auxpagos
                  auxpagos:= 0
               else
                  auxpagos-= saldop100
                  saldop100:= 0
               endif
               saldopesos+= liquida->compras-(totbonos+totpesos100)
               saldobonos+= totbonos
               saldop100+= totpesos100

               porc:= (saldobonos/(saldopesos+saldobonos+saldop100))
               porcp100:= (saldop100/(saldopesos+saldobonos+saldop100))

               saldobonos:= liquida->sald_act*porc
               saldop100:= liquida->sald_act*porcp100
               saldopesos:= liquida->sald_act-(saldobonos+saldop100)
               liquida->(dbGoto(recliquida))
            else
               fsp:= 0
               fsb:= 0
               ftotbonos:= 0
               ftotpesos:= 0
               while Cup_Item->(!Eof() .and. titular==liquida->titular)
                  auxper:= str(Cup_Item->ano)+str(cup_Item->mes)
                  aAdd(topefut,{auxper,0,0})
                  while Cup_Item->(!Eof() .and. titular==liquida->titular .and. str(ano)+str(mes)==auxper)
                     cupones->(cmpReturn(cup_Item->nrocupon,,2,.f.))
                     if cupones->moneda<>"D"
                        if alltrim(cupones->cheque)=="BONOS"
                           ftotbonos+= impCuota(cup_item->cuota)
                           topefut[len(topefut),2]+= impCuota(cup_item->cuota)
                        else
                           if !empty(cupones->cheque)
                              ftotpesos+= impCuota(cup_item->cuota)
                              topefut[len(topefut),3]+= impCuota(cup_item->cuota)
                           else
                              ftotpesos+= impCuota(cup_item->cuota)/2
                              ftotbonos+= impCuota(cup_item->cuota)/2
                              topefut[len(topefut),2]+= impCuota(cup_item->cuota)/2
                              topefut[len(topefut),3]+= impCuota(cup_item->cuota)/2
                           endif
                        endif
                     endif
                     cup_Item->(dbSkip())
                  enddo
               enddo
               fsp+= ftotpesos
               fsb+= ftotbonos
            endif
         endDo
         Cup_Item->(ordSetFocus(1))
      endif
      ////////////
      porcbonos:= round(100*(saldobonos+(saldopesos/2))/(saldopesos+saldobonos+saldop100),2)

   endif
   liquida->(dbgoto(rl))
return porcbonos/100
*/
return 0


Function Consu_Tarj(xtarj,pCobInt) //pCobInt es true cuando viene de la consulta de cobranza integrada
local Scr:= SaveScreen()
local Tarj:= Space(19),xAjuste:= xDAjuste:= 0
local dCierreAnt,ok4,ok3,ok2
local dVencAnt,xmodo:= 0
local xx
local aStr1
local aStr
local ss
local xUltPago
local xDias
local dPagosAcu
local aStr2
local xCobroGast:= 0
local xOtrosGastos:= 0
local xasv:= 0
local xDOtrosGastos:= 0
local dDni:= 0
local xCartas:= 0
local xdDescu:= 0
local xdDescuDol:= 0
local xreg:= salvaReg()
local btarj:= {|| !PROPIO$NOPROPIO }
local nsolic:= 0
local jsaldo:= 0
local totanti:= 0
local descauto:= 0
local cancelacon:= 0
local aNaipes:= {}
local ateams:= {}
ifnil(@pcobint,.f.)
while .t.
   aNaipes:= {}
   ateams:= {}
   tanticipo:= 0
   dbunLockAll()
   dbCommitAll()
   aFP:= {}
   Restore Screen From Scr
   if xTarj!=nil
      Tarj:= xTarj
      if !tarjetas->(cmpReturn(Tarj,,3,.f.))
         Error("tarjeta invalida","verifique!!!")
         RestoreReg(xreg)
         Return
      endif
      if !tarjetas->(cmpReturn(tarjetas->titular,,1,.f.))
         Error("tarjeta sin titular","verifique!!!")
         RestoreReg(xreg)
         Return
      endif
   else
      dDni:= _UltDni
      nRecu(10,10,20,75)
      @ 11,11 Say "DNI:" Color nGetColor(6) Get dDNI      Picture "99999999" valid {|| xx:= ayuTarj(@dDNI,@Tarj), If(xx,Say(mae_cli->nombre,11,38),Say(space(50),11,38)),If(xx,Say(tarjetas->ntarj,12,38),Say(space(50),12,38)),xx}
      Read
      if lastkey()==27
         exit
      endif
   endif
   if !tarjetas->(cmpReturn(tarjetas->titular,,1,.f.))
      Error("tarjeta sin titular","verifique!!!")
      restoreReg(xreg)
      Return
   endif
   if mae_cli->(cmpreturn(tarjetas->titular,,1,.f.)) .and. xTarj==nil

      xcarta := buscoCarta(tarjetas->titular,"GASTOS D","   ",0,tarjetas->titular,,.t.)
      if xcarta > 0
         Error("Carta de Gastos de Resumen N§"+str(xcarta,8))
      endif
      xreg:= salvaReg()
      verSolTarj(tarjetas->titular)
      VerCheques(tarjetas->titular)
      actualizamail()
      restoreReg(xreg)
      //VerMensajes(tarjetas->titular)
   endif
   nsolic:= tarjetas->nrosol
   if tarjetas->propio$NOPROPIO
      BEEP_ERROR()
      BEEP_ERROR()
      BEEP_ERROR()
      BEEP_ERROR()
      do case
      case tarjetas->propio=="F"
         Error("ATENCION","TARJETA DE FAMA RESIDUAL")
      case tarjetas->propio=="N"
         Error("ATENCION","TARJETA OTORGADA A "+Competencia)
      otherwise
         Error("ATENCION","TARJETA NO PERTENECE A LA FIRMA")
      endcase
   endif
   //ver creditos
   lcred:= ""
   crta:= .f.
   crta1:= mae_Cred->(cmpReturn(tarjetas->Dni,,1,.f.))
   // me fijo por garante
   crta2:= mae_Cred->(cmpReturn(tarjetas->Dni,,2,.f.))
   if crta1 .or. crta2
      //existen credito personales
      if crta1
         mae_Cred->(cmpReturn(tarjetas->Dni,,1,.f.))
         mae_cred->(ordSetFocus(1))
         While mae_cred->(!Eof()) .and. mae_Cred->codSolic==tarjetas->Dni
            if mae_cred->cuotAdeu>0 .or. en_ajc(mae_cred->codop,mae_cred->nrocred)
               lcred+= mae_cred->propio+"-Sol."+alltrim(mae_cred->codop)+"/"+AllTrim(Str(mae_cred->nrocred))+"-"
               crta:= .t.
            endif
            mae_Cred->(dbSkip())
         EndDo
      endif
      if crta2
         mae_Cred->(cmpReturn(tarjetas->Dni,,2,.f.))
         mae_cred->(ordSetFocus(2))
         While mae_cred->(!Eof()) .and. mae_Cred->codGara==tarjetas->Dni
            if mae_cred->cuotAdeu>0 .or. en_ajc(mae_cred->codop,mae_cred->nrocred)
               crta:= .t.
               lcred+= mae_cred->propio+"-Gar."+alltrim(mae_cred->codop)+"/"+AllTrim(Str(mae_cred->nrocred))+"-"
            endif
            mae_Cred->(dbSkip())
         EndDo
      endif
   endif
   if crta
		if !pCobInt
			BEEP_ERROR()
			BEEP_ERROR()
			BEEP_ERROR()
			BEEP_ERROR()
			Error("Atencion Tarjeta con Creditos Pers.",lcred,"Verifique")
		endif
   endif
   aCobrador:= {}
   aAdd(aCobrador,str(tarjetas->titular))
   //fin de ver creditos
   if infocob->(cmpReturn(tarjetas->titular,,1,.f.))
      BEEP_ERROR()
      BEEP_ERROR()
      BEEP_ERROR()
      BEEP_ERROR()
      //aAdd(aCobrador,str(tarjetas->titular))
      pv:= .t.
      While infoCob->(!Eof() .and. titular==tarjetas->titular)
          if !pv
             BEEP_ERROR()
             BEEP_ERROR()
             Error("El cliente fue pasado a otro cobrador")
          endif
          Error(Mae_Cli->(cmpreturn(tarjetas->titular,{|| alltrim(nombre)},1,.f.,.t.))+" esta en cobrador desde "+dtoc(infoCob->FecCob),str(infoCob->codcob),cobrador->(cmpReturn(infoCob->codcob,{|| nombre},1,.f.)))
          pv:= .f.
          infoCob->(dbSkip())
      EndDo
   endif
   errorsellado:= .f.
   if tarjetas->garante<>0 .and. infocob->(cmpReturn(tarjetas->garante,,1,.f.))
      BEEP_ERROR()
      BEEP_ERROR()
      BEEP_ERROR()
      BEEP_ERROR()
      aAdd(aCobrador,str(tarjetas->garante))
      pv:= .t.
      While infoCob->(!Eof() .and. titular==tarjetas->garante)
          if !pv
             BEEP_ERROR()
             BEEP_ERROR()
             Error("El garante fue pasado a otro cobrador")
          endif
          Error(Mae_Cli->(cmpreturn(tarjetas->garante,{|| alltrim(nombre)},1,.f.,.t.))+" esta en cobrador desde "+dtoc(infoCob->FecCob),str(infoCob->codcob),cobrador->(cmpReturn(infoCob->codcob,{|| nombre},1,.f.)))
          pv:= .f.
          infoCob->(dbSkip())
      EndDo
   endif
   //ver cobrador de los adicionales
   trn:= tarjetas->(recno())
   tor:= tarjetas->(indexord())
   tarjetas->(dbSetOrder(2))
   tdni:= tarjetas->titular
   tarjetas->(dbSeek(tdni,.f.))
   while tarjetas->(!eof() .and. titular==tdni)
      if tarjetas->titular<>tarjetas->dni .and. infocob->(cmpReturn(tarjetas->dni,,1,.f.))
         BEEP_ERROR()
         BEEP_ERROR()
         BEEP_ERROR()
         BEEP_ERROR()
         aAdd(aCobrador,str(tarjetas->dni))
         pv:= .t.
         While infoCob->(!Eof() .and. titular==tarjetas->dni)
             if !pv
                BEEP_ERROR()
                BEEP_ERROR()
                Error("El garante fue pasado a otro cobrador")
             endif
             Error(Mae_Cli->(cmpreturn(tarjetas->dni,{|| alltrim(nombre)},1,.f.,.t.))+" esta en cobrador desde "+dtoc(infoCob->FecCob),str(infoCob->codcob),cobrador->(cmpReturn(infoCob->codcob,{|| nombre},1,.f.)))
             pv:= .f.
             infoCob->(dbSkip())
         EndDo
      endif
      tarjetas->(dbSkip())
   enddo
   tarjetas->(dbSetorder(tor))
   tarjetas->(dbgoto(trn))
   //fin ver cobrador de los adicionales
   abog:= 0
   xtej:= .f.
   if en_ajt(tarjetas->titular,,tarjetas->ntarj)
      BEEP_ERROR()
      BEEP_ERROR()
      BEEP_ERROR()
      BEEP_ERROR()
      xmmm:= if(!Empty(caj_tarj->Cancela),"Canc. "+dtoc(caj_tarj->Cancela),"")
      xmmm+= if(!Empty(caj_tarj->Fecha)," Ex.J. "+dtoc(caj_tarj->Fecha),"")
      xmmm+= if(!Empty(caj_tarj->Fec3)," Inc. "+dtoc(caj_tarj->Fec3),"")
      xmmm+= if(!Empty(caj_tarj->Fec2)," Jud. "+dtoc(caj_tarj->Fec2),"")
      Error("TARJETA EN LEGALES",;
            "ABOGADO:"+Abogado->(cmpReturn(caj_tarj->abogado,{|| Nombre},1,.f.)),;
            xmmm)
      if Empty(Caj_Tarj->Cancela) .and. T_en_Abo()
         TAccion_Jud(tarjetas->titular,.t.,xtarj!=nil,aCobrador)
      endif
      abog:= caj_tarj->abogado
      if abog==0
         abog:= 4
      endif
      if T_en_Abo()
         restorereg(xreg)
         Return
      else
         xtej:= .t.
      endif
   endif
   xmorato:= .f.
   if xtej
      xmorato:= .f.
      rtamorato:= enMoratoria(nil,nil,tarjetas->titular)
      if rtamorato[2]
         xmorato:= .t.
         xplanant:= rtamorato[8]
         if alltrim(moratarj->userid_a)<>"INCOB"
            if rtamorato[8]=="A" //.and. moratarj->plan_a>=300
               TPlanMora()
            endif
            ok4:= SetKey(K_F4,{|| pasePlanMora("T")})
            Error("TARJETA EN MORATORIA","F4 - Cambio Plan","PLAN ACT.:"+rtamorato[8]+if(rtamorato[8]=="A"," VENC:"+dtoc(rtamorato[10]),""))
            SetKey(K_F4,ok4)
            rtamorato:= enMoratoria(nil,nil,tarjetas->titular)
            if rtamorato[8]=="C"
               TPlanMora()
            endif
         else
            Error("TARJETA EN MORATORIA INCOBRABLES","VENC:"+dtoc(rtamorato[10]))
         endif
      else
         if rtamorato[22]=="A" .and. rangos(rtamorato[10],mydate()-5,mydate()-1)
            error("Tiene moratoria q vencio el: "+dtoc(rtamorato[10]))
	 endif
      EndIf
   endif
   liquida->(cmpReturn(str(tarjetas->titular+1,8),,2,.t.))
   liquida->(ordSetFocus(2))
   liquida->(dbSkip(-1))
   liquida->(ordSetFocus(1))
   if liquida->Titular==tarjetas->titular .and. liquida->feccierre<myDate()
      // mostrar liquidacion
      if pCobInt
		@ 00,00 Say 'ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄN§Solicitud:          ¿'
	  else
		@ 00,00 Say 'ÚF2-PROYECCION F3-CTA.CTE. F4-AJUSTE F8-COB. F9-MORAT. ÄÄN§Solicitud:          ¿'
	  endif
      @ 01,00 Say '³TARJETA:                                 LIMITES:                             ³'
      @ 02,00 Say '³TITULAR:                                          CIERRE:                     ³'
      @ 03,00 Say '³ULTIMO RESUMEN:                          VENCIMIENTO:           TASA:         ³'
      @ 04,00 Say 'ÃÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÂÄÄÄÄÄÂÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÂÄÄÄÄÄÄÄÄÄÄÒÄÄÄÄÄÄÄÄÂÄÄÄÂÄÄÄÄÄÄÄÄÄÄ´'
      @ 05,00 Say '³ FECHA  ³ CUPON  ³CUOTA³DETALLE            ³ IMPORTE  ºFEC.PAGO³AT.³  IMPORTE ³'
      @ 06,00 Say 'ÃÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÅÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÅÄÄÄÄÄÄÄÄÄÄ×ÄÄÄÄÄÄÄÄÅÄÄÄÅÄÄÄÄÄÄÄÄÄÄ´'
      @ 07,00 Say '³        ³        ³     ³                   ³          º        ³   ³          ³'
      @ 08,00 Say '³        ³        ³     ³                   ³          º        ³   ³          ³'
      @ 09,00 Say '³        ³        ³     ³                   ³          º        ³   ³          ³'
      @ 10,00 Say '³        ³        ³     ³                   ³          º        ³   ³          ³'
      @ 11,00 Say '³        ³        ³     ³                   ³          º        ³   ³          ³'
      @ 12,00 Say '³        ³        ³     ³                   ³          º        ³   ³          ³'
      @ 13,00 Say '³        ³        ³     ³                   ³          º        ³   ³          ³'
      @ 14,00 Say '³        ³        ³     ³                   ³          º        ³   ³          ³'
      @ 15,00 Say '³        ³        ³     ³                   ³       ºPAGO MINIMO ³             ³'
      @ 16,00 Say '³        ³        ³     ³                   ³       ³SELLADO FUT.³             ³'
      @ 17,00 Say '³        ³        ³     ³                   ³       ³ DESC. U$S  ³             ³'
      @ 18,00 Say '³SALDO ANTER.³            ÃÄÄÄÄÄÄÄÄÄÄÄÄÂÄÄÄÄÁÄÄÄÄÄÄÄ´ DESC. PESOS³             ³'
      @ 19,00 Say '³AJUSTES ANT.³            ³PAGOS ANTER.³            ³COMPRAS ACU.³             ³'
      @ 20,00 Say '³  SELLADOS  ³            ³GASTOS ANT. ³            ³ INTERESES  ³             ³'
      @ 21,00 Say '³EXCESO COMP.³            ³DESCU.ANTER.³            ³SALDO RESUM.³             ³'
      @ 22,00 Say '³PAGOS EFECT.³            ³INT.COBRADOS³            ³INTERES ACU.³             ³'
      @ 23,00 Say '³OTROS GASTOS³            ³SALDO ACTUAL³            ³   PESOS  $ ³             ³'
      @ 24,00 Say '³DESC.ACUM.  ³            ³AJUSTE ACUM.³            ³ DOLARES U$S³             ³'
      @ 00,69 Say nsolic Picture "9999999999"
      @ 01,10 Say Tarjetas->nTarj
      @ 02,10 Say mae_cli->(cmpReturn(Tarjetas->titular,{|| nombre},1,.f.))
      @ 03,17 Say liquida->nroliq
      @ 03,32 Say liquida->(str(mes)+'/'+str(ano))
      @ 01,50 Say alltrim(str(tarjetas->limcom,10,2))+"/"+alltrim(str(tarjetas->limcre,10,2))
      @ 02,60 Say liquida->feccierre
      @ 03,55 Say liquida->fecvenc
      @ 03,71 Say liquida->tasaint
      @ 18,15 Say liquida->(str(sald_ant+dsald_ant,10,2))
      @ 19,15 Say liquida->(str(ajuste+dajuste,10,2))
      @ 19,41 Say liquida->(str(pagos+dpagos,10,2))
      @ 19,67 Say liquida->(str(compras+dcompras,10,2))
      @ 20,15 Say liquida->(str(sellados+dsellados,10,2))
      @ 20,41 Say liquida->(str(gastos+dgastos,10,2))
      @ 20,67 Say Str(liquida->(intereses+interescob+dintereses+dinteresco),10,2)
      @ 21,15 Say liquida->exceso
      @ 21,41 Say liquida->(str(Descuentos+DDescuento,10,2))
      @ 21,67 Say liquida->(str(sald_act+dsald_act,10,2))
      // generar achoice para cupones del resumen
      ////////////
      descauto->(dbsetorder(2))
      if descauto->(dbseek(tarjetas->titular,.f.,.t.))
         if descauto->importe>0 .and. descauto->fecha>=mydate()
	    cancelacon:= descauto->importe
            Error("Descuento autorizado por "+n_whoami(descauto->userid),"Cobrar $"+str(descauto->importe)+" para cancelar","valido hasta el "+dtoc(descauto->fecha))
         endif
      endif
      descauto->(dbsetorder(1))

      ////////////
      aStr1:= {}
      if Cup_Item->(cmpReturn(Str(liquida->titular)+Str(liquida->ano)+Str(liquida->mes),,3,.f.))
         Cup_Item->(ordSetFocus(3))
         while Cup_Item->(!Eof() .and. titular==liquida->titular .and. mes==liquida->mes .and. ano==liquida->ano)
             cupones->(cmpReturn(cup_Item->nrocupon,,2,.f.))
             auxmoneda:= cupones->moneda+" "
             if cupones->moneda<>"D"
                auxmoneda:= "$ "
                /*
                if alltrim(cupones->cheque)=="BONOS"
                   auxmoneda:= "B "
                else
                   if empty(cupones->cheque)
                      auxmoneda:= "« "
                   else
                      auxmoneda:= "$ "
                   endif
                endif
                */
             endif
             aAdd(aStr1,dtoc(cupones->fecmov)+'³'+Str(cupones->nrocupon)+'³'+Str(cup_Item->cuota)+'/'+Str(cupones->cuotas)+'³'+comercio->(cmpReturn(cupones->comercio,{|| left(nombre,19) },1,.f.))+'³'+auxmoneda+str(impCuota(cup_item->cuota),8,2))
             cup_Item->(dbSkip())
         endDo
         Cup_Item->(ordSetFocus(1))
      endif
      if Debitos->(cmpReturn(Dtos(aTod({01,liquida->mes,liquida->ano}))+Str(liquida->titular),,1,.t.))
         Debitos->(ordSetFocus(1))
         while Debitos->(!Eof() .and. titular==liquida->titular .and. fecha==aTod({01,liquida->mes,liquida->ano}))
            aAdd(aStr1,dtoc(debitos->fechacarga)+'³'+Space(8)+'³'+Space(5)+'³'+servicio->(cmpReturn(debitos->codigo,{|| left(descrip,19) },1,.f.))+'³P '+str(debitos->importe,8,2))
            Debitos->(dbSkip())
         endDo
      endif
      dano:= liquida->ano
      dmes:= liquida->mes
      if !cierres->(cmpReturn(str(dano,4)+str(dmes,2),,1,.f.))
         Error("Error Archivo de cierres","probable problema de indices","verifique")
         exit
      endif
      acf:= {}
      porcbonos:= topeBonos(liquida->titular,@acf)*100
      dCierreAct:= cierres->fecCierre
      cierres->(dbSkip(-1))
      if !cierres->(bof())
         dCierreAnt:= cierres->fecCierre
         dVencAnt:= cierres->fecVenc
         cierres->(dbSkip())
      else
         dCierreAnt:= ctod('')
         dVencAnt:= ctod('')
      endif
      aStr2:= {}
      xAjuste:= 0
      xDAjuste:= 0
      if liquida->fecvenc>=ctod("10/11/2007")
         xUltPago:= dVencAnt //dCierreAnt  
         xDUltPago:= dVencAnt //dCierreAnt
      else
         xUltPago:= dCierreAnt  
         xDUltPago:= dCierreAnt
      endif
      xSaldo:=liquida->sald_act
      xDSaldo:=liquida->dsald_act
      xDescuAcu:= 0
      xDDescuAcu:= 0
      xInteres:= 0
      xIF:= 0
      xIP:= 0
      xIFD:= 0
      xIPD:= 0
      xIntCob:= 0
      xIntCobF:= 0
      xIntCobP:= 0
      xIntCobFD:= 0
      xIntCobPD:= 0
      xIntCob:= 0
      xDInteres:= 0
      xDIntCob:= 0
      xCobroGast:= 0
      xOtrosGastos:= 0
      xasv:= 0
      xDOtrosGastos:= 0
      dPagosAcu:= 0
      dDPagosAcu:= 0
      
      dTasa:= (_tem()*1.21)/30 //param->Tasa_Tar/30
      
      /* _pagomin es el saldo minimo que se puede dejar impago 
         si es mayor que ese monto entonces tenes punitorios por pago minimo
	 
      */
      
      _PagoMin:= max(liquida->(Sald_act*((100-pagomin)/100)),0)
      _PagoMinD:= max(liquida->(DSald_act*((100-pagomin)/100)),0)
      _pap:= liquida->punacup
      _pad:= liquida->punacud

      if liquida->fecvenc>=ctod("10/11/2007")
         xTIF:= (liquida->tasaint/100)/30 //tasa diaria  iva incluido
         xTIP:= xTIF / 2
         _pm:= .t.
         _cpm:= .f.
         _pmd:= .t.
         _cpmd:= .f.
         _puninue:= .t.
      else
         dTasa:= liquida->tasaint/100/30 //param->Tasa_Tar/30
         _puninue:= .f.	
      endif	 
      
      
      totAnti:= 0
      Cupones->(dbSetOrder(1))
      cupones->(dbSeek(str(liquida->titular,8),.f.))
      while cupones->(!eof() .and. titular==liquida->titular)
         if cupones->anticipo>0 .and. cupones->fecpres>=dCierreAnt+1 .and. cupones->fecpres<=myDate()
            totAnti+= cupones->anticipo
            aAdd(aStr1,dtoc(cupones->fecmov)+'³'+Str(cupones->nrocupon)+'³ANTI.³'+comercio->(cmpReturn(cupones->comercio,{|| left(nombre,19) },1,.f.))+'³'+cupones->moneda+str(cupones->anticipo,9,2))
            aAdd(aStr2,dtoc(cupones->fecmov)+'³'+Str(0,3)+'³ '+Str(cupones->anticipo,9,2))
         endif
         cupones->(dbSkip())
      enddo
      xdescds3:= 0
      Cta_Tarj->(ordSetFocus(1))
      Cta_Tarj->(cmpReturn(Str(liquida->titular,8)+DToS(dCierreAnt+1),,1,.t.))
      While Cta_Tarj->(!Eof() .and. Titular==liquida->Titular .and. fecmov<=myDate())
             do case
             Case cta_tarj->codint==2 .or. cta_tarj->codint==10
               if Cta_Tarj->Moneda=="D"
                  if Cta_Tarj->fecMov>dVencAnt .and. Round(xDSaldo,2)>0
                     if _puninue
                        if _pmd
                           if round(xDSaldo,2)>round(_PagoMinD,2)
                	      _cpmd:= .t.
                           endif
                      	   _pmd:= .f.
                      	endif
                        xdias:= Cta_Tarj->fecmov-xDUltPago

                      	if _cpmd
							//_ip:= Round(max(xDSaldo-_pad,0)*(xTIP*xdias),2)
							_ip:= Round(max((xDSaldo-_PagoMinD)-_pad,0)*(xTIP*xdias),2) //cambiado el 23/03/17
							_pad+= _ip
							_pad-= Round(Cta_Tarj->(Haber-Debe),2)
							if _pad<0
								_pad:= 0
							endif
							xIPD+= _ip
                      	else
							_ip:= 0
                      	endif

                        _if:= Round(xDSaldo*(xTIF*xdias),2)
                      	xIFD+= _if

                        xDSaldo+= Round(_if+_ip,2)

                        xDUltPago:= Cta_Tarj->FecMov
                     else
                        xdias:= Cta_Tarj->fecmov-xDUltPago

                        xIFD+= Round(xDSaldo*(dTasa*xdias),2)

                        xDSaldo+= Round(xDSaldo*(dTasa*xdias),2)

                        xDUltPago:= Cta_Tarj->FecMov

                     endif
                  else
                     xdias:= 0
                  endif

                else
                  if Cta_Tarj->fecMov>dVencAnt .and. Round(xSaldo,2)>0
					if _puninue
                        if _pm
                           if round(xSaldo,2)>round(_PagoMin,2)
                              _cpm:= .t.
                           endif
                           _pm:= .f.
                        endif
                        xdias:= Cta_Tarj->fecmov-xUltPago

                        if _cpm
							//articulo 21 ley tarjeta de credito
							//_ip:= Round(max(xSaldo-_pap,0)*(xTIP*xdias),2)
							_ip:= Round(max((xSaldo-_PagoMin)-_pap,0)*(xTIP*xdias),2) //cambiado el 23/03/17
							_pap+= _ip
							_pap-= Round(Cta_Tarj->(Haber-Debe),2)
							if _pap<0
								_pap:= 0
							endif
							xIp+= _ip
						else
							_ip:= 0
                        endif

                        _if:= Round(xSaldo*(xTIF*xdias),2)
                        xIF+= _if

                        xSaldo+= Round(_if+_ip,2)

                        xUltPago:= Cta_Tarj->FecMov

					else
                        xdias:= Cta_Tarj->fecmov-xUltPago

                        xIF+= Round(xSaldo*(dTasa*xdias),2)

                        xSaldo+= Round(xSaldo*(dTasa*xdias),2)

                        xUltPago:= Cta_Tarj->FecMov

					endif
                  else
                     xdias:= 0
                  endif
               endif
               aAdd(aStr2,dtoc(cta_tarj->fecmov)+'³'+Str(xdias,3)+'³'+cta_tarj->moneda+Str(Cta_Tarj->(Haber-Debe),9,2))
               if Cta_Tarj->Moneda=="D"
                  dDPagosAcu+=Round(Cta_Tarj->(Haber-Debe),2)
                  xDSaldo-=Round(Cta_Tarj->(Haber-Debe),2)
               else
                  dPagosAcu+=Round(Cta_Tarj->(Haber-Debe),2)
                  xSaldo-=Round(Cta_Tarj->(Haber-Debe),2)
               endif
               if Cta_Tarj->codint==10
                  xCobroGast+= Round(Cta_Tarj->(Haber-Debe),2)
               endif
             case Cta_Tarj->CodInt==6 // int cobrados
               if Cta_Tarj->Moneda=="D"
                  if alltrim(Cta_Tarj->USERID)=="PUNI"
                     xIntCobPD+=Round(Cta_Tarj->(Debe-Haber),2)
                  else
                     xIntCobFD+=Round(Cta_Tarj->(Debe-Haber),2)
                  endif
               else

                  if alltrim(Cta_Tarj->USERID)=="PUNI"
                     xIntCobP+=Round(Cta_Tarj->(Debe-Haber),2)
                  else
                     xIntCobF+=Round(Cta_Tarj->(Debe-Haber),2)
                  endif
               endif
             case Cta_Tarj->CodInt==8 // otros gastos
                if Cta_Tarj->Moneda=="D"
                   xDOtrosGastos+=Round(Cta_Tarj->(Debe-Haber),2)
                   xDSaldo+= Round(Cta_Tarj->(Debe-Haber),2)
                else
                   xOtrosGastos+=Round(Cta_Tarj->(Debe-Haber),2)
                   xSaldo+= Round(Cta_Tarj->(Debe-Haber),2)
                endif
             case Cta_Tarj->CodInt==12 // descuentos
                if Cta_Tarj->Moneda=="D"
                   xDSaldo-= Round(Cta_tarj->(Haber-Debe),2)
                   xDDescuAcu+= Round(Cta_tarj->(Haber-Debe),2)
                else
                   xSaldo-= Round(Cta_tarj->(Haber-Debe),2)
                   xDescuAcu+= Round(Cta_tarj->(Haber-Debe),2)
                endif
                if alltrim(cta_tarj->userid)=="DS3"
                   xdescds3+= Round(Cta_tarj->(Haber-Debe),2)
                endif
             case Cta_Tarj->CodInt==13 // ajuste
                if Cta_Tarj->Moneda=="D"
                   xDAjuste+= Round(Cta_tarj->(Debe-Haber),2)
                   xDSaldo+= Round(Cta_tarj->(Debe-Haber),2)
                else
                   xAjuste+= Round(Cta_tarj->(Debe-Haber),2)
                   xSaldo+= Round(Cta_tarj->(Debe-Haber),2)
                endif
             EndCase
          Cta_Tarj->(dbSkip())
      EndDo
      xDias:= 0
      if Round(xSaldo,2)>0 .and. myDate()>dVencAnt
         xdias:= myDate()-xUltPago
         if !_puninue
            xIF+= Round(xSaldo*(dTasa*xdias),2)
            xSaldo+= Round(xSaldo*(dTasa*xdias),2)
         else
            if _pm
               if round(xSaldo,2)>round(_PagoMin,2)
					_cpm:= .t.
               endif
               _pm:= .f.
            endif
            if _cpm
				//_ip:= Round(max(xSaldo-_pap,0)*(xTIP*xdias),2)
				_ip:= Round(max((xSaldo-_PagoMin)-_pap,0)*(xTIP*xdias),2) //cambiado el 23/03/17
				_pap+= _ip
				if _pap<0
					_pap:= 0
				endif
				xIp+= _ip
				//Error("TIP"+str(xtip,10,6),"PUN"+str(_ip,10,2),str(xsaldo,10,2)+" - "+str(_pagomin,10,2)+" - "+str(_pap,10,2))
			else
               _ip:= 0
            endif

            _if:= Round(xSaldo*(xTIF*xdias),2)
	            xIF+= _if

    	        xSaldo+= Round(_if+_ip,2)
        	    //Error("xxx",str(xSaldo))
         endif

      endif

      if xIF<xIntCobF
         xIF:= xIntCobF
      endif
      if xIP<xIntCobP
         xIP:= xIntCobP
      endif

      if Round(xDSaldo,2)>0 .and. myDate()>dVencAnt
         xdias:= myDate()-xDUltPago
         if !_puninue
            xIFD+= Round(xDSaldo*(dTasa*xdias),2)
            xDSaldo+= Round(xDSaldo*(dTasa*xdias),2)
         else

            if _pmd
               if round(xDSaldo,2)>round(_PagoMinD,2)
   	          _cpmd:= .t.
               endif
               _pmd:= .f.
            endif
            if _cpmd
				//_ip:= Round(max(xDSaldo-_pad,0)*(xTIP*xdias),2)
				_ip:= Round(max((xDSaldo-_PagoMinD)-_pad,0)*(xTIP*xdias),2) //cambiado el 23/03/17
				_pad+= _ip
				if _pad<0
					_pad:= 0
				endif
				xIPD+= _ip
            else
				_ip:= 0
            endif

            _if:= Round(xDSaldo*(xTIF*xdias),2)
            xIFD+= _if

            xDSaldo+= Round(_if+_ip,2)
         endif

      endif

      if xIFD<xIntCobFD
         xIFD:= xIntCobFD
      endif
      if xIPD<xIntCobPD
         xIPD:= xIntCobPD
      endif

      aStr:= {}
      xx:= 1
      While .T.
         if Len(aStr1)>0 .and. xx<=Len(aStr1)
            ss:= aStr1[xx]
         else
            ss:= '        ³        ³     ³                   ³          '
         endif
         ss+="º"
         if Len(aStr2)>0 .and. xx<=Len(aStr2)
            ss+= aStr2[xx]
         else
            ss+= '        ³   ³          '
         endif
         aAdd(aStr,ss)
         xx++
         if xx>len(aStr1) .and. xx>len(aStr2)
            exit
         endif
      EndDo
      if len(aStr)<=11
         keyboard chr(K_ENTER)
      else
         @ 17,79 Say "" color "W+*"
      endif
      aChoice(07,01,17,78,aStr)
      //calcular sellados
      sellafut:= SellaFut(tarjetas->titular)
      hSellados:= max(Round((xIF+xIP+xOtrosGastos)*param->sellado,2),0)
      hDSellados:= max(Round((xIFD+xIPD+xDOtrosGastos)*param->sellado,2),0)
      if xtej
         if !empty(caj_tarj->cancela)
            hsellados:= 0
            hdsellados:= 0
         else
            hsellados:= sellafut
         endif
      endif
      //
      dSaldoAlDia:= Round(liquida->sald_act-dPagosAcu+xIF+xIP+xOtrosGastos+hSellados-xDescuAcu+xAjuste,2)
      //Error("al dia"+str(dsaldoaldia),str(hSellados))
      dDSaldoAlDia:= Round(liquida->dsald_act-dDPagosAcu+xIFD+xIPD+xDOtrosGastos+hDSellados-xDDescuAcu+xDAjuste,2)
      auxipago:= 0
      pagoanti:= 0
      xdDescu:= 0
      xdDescuDol:= 0
      if dSaldoAlDia<0
         xdPagos:= 0
         pagoanti:= -dSaldoAlDia
      else
         xdPagos:= dSaldoAlDia
      endif
      if dDSaldoAlDia<0
         xdDPagos:= 0
      else
         xdDPagos:= dDSaldoAlDia
      endif
      @ 22,15 Say TransForm(dPagosAcu+dDPagosAcu,                   "9999999.99")
      @ 22,41 Say TransForm(xIntCobF+xIntCobP+xIntCobFD+xIntCobPD,  "9999999.99")
      @ 22,67 Say TransForm(((xIF+xIP)-(xIntCobF+xIntCobP))+((xIFD+xIPD)-(xIntCobFD+xIntCobPD)),"9999999.99")
      @ 23,15 Say Transform(xOtrosGastos+xDOtrosGastos,             "9999999.99")
      @ 23,41 Say TransForm(dSaldoAlDia+dDSaldoAlDia,               "9999999.99")
      @ 24,15 Say Transform(xDescuAcu+xDDescuAcu,                   "9999999.99")
      @ 24,41 Say TransForm(xAjuste+xDAjuste,                       "9999999.99")
      if xTarj!=Nil .or. tarjetas->propio$NOPROPIO
         nInKey(0)
         if pCobInt
			proye_deuda(tarjetas->ntarj)
			infcuetar(tarjetas->titular)
         endif
         exit
      endif
      xCartas:= Liquida->(Cartas-CarCancel)
      if xmorato
         vCartas:= 0 //no salen los gastos
      else
         vCartas:= xOtrosGastos-xCobroGast
      endif
      ConsRec(,,tarjetas->titular,.t.)
      //Error("Porcentaje en bonos: %"+str(porcbonos,10,2))
      carmtar->(dbSetOrder(1))
      if carmtar->(dbSeek(str(tarjetas->titular),.f.,.t.))
         if carmtar->fecven>=myDate()
            ok9:= setkey(K_F9,{|cproc,nlinea,cvar| if(cproc=="CONSU_TARJ",PlanMoraTr(carmtar->importe),nil)})
         endif
      else
         ok9:= setkey(K_F9,{|cproc,nlinea,cvar| if(cproc=="CONSU_TARJ",Moratoria("T"),nil)})
      endif
      ok8:= SetKey(K_F8,{|cproc,nlinea,cvar| if(cproc=="CONSU_TARJ",Cobrador(aCobrador),nil)})
      ok4:= SetKey(K_F4,{|cproc,nlinea,cvar| if(cproc=="CONSU_TARJ",AjusteCtaTarj(tarjetas->titular,tarjetas->ntarj),nil)})
      ok3:= SetKey(K_F3,{|cproc,nlinea,cvar| if(cproc=="CONSU_TARJ",infcuetar(tarjetas->titular),nil)})
      ok2:= SetKey(K_F2,{|cproc,nlinea,cvar| if(cproc=="CONSU_TARJ",proye_deuda(tarjetas->nTarj),nil)})
      ok10:= setkey(K_F10,{|cproc,nlinea,cvar| if(cproc=="CONSU_TARJ",CancelaCon(,,tarjetas->titular),nil)})
      if xmorato
         xdDescu   := 0
         xdDescuDol:= 0
         gasto     := 0
         _auxi:= rtamorato[13]
         if xdDPagos>0
            if xdDPagos>_auxi
               xdDPagos:= _auxi
               _auxi:= 0
            else
               _auxi-= xDPagos
            endif
         endif
         if xdPagos>0
            if xdPagos>_auxi
               xdPagos:= _auxi
               _auxi:= 0
            else
               _auxi-= xDPagos
            endif
         endif
         xdPagos+= _auxi
      endif
      nDS3:= 0
      if liquida->compds3>0 .and. myDate()<=liquida->fecvenc .and. xdescds3==0
         nDS3:= liquida->compds3
         xdDescu:= liquida->compds3
         xdPagos-= nDS3
      endif
      if cancelacon>0 .and. xdPagos>=cancelacon
         xdDescu:= xdPagos-cancelacon
         xdPagos:= cancelacon
	 da:= xdDescu
      endif
      auxipago:= xdPagos
      @ 15,67 Say str(liquida->(sald_act/(100/liquida->pagomin)),10,2)
      @ 16,67 Say Str(sellafut,10,2)
      @ 23,67 Get xdPagos       Picture "9999999.99" valid xdPagos>=vCartas
      //@ 24,67 Get xdDPagos      Picture "9999999.99" valid xdDPagos>=0 when xdPagos==0
      if !xmorato
         //@ 18,67 Get xdDescu       Picture "9999999.99" valid xdDescu==0 .or. xdDescu==nDS3 .or. Rangos(xdDescu,0,round((dSaldoAlDia)-(xdPagos),2)) when {|| xdDescu:= if(nDS3>0,if(dPagosAcu+dDPagosAcu+xdPagos>=liquida->(sald_act*((pagomin-5)/100)),nDS3,0),xdDescu), xdPagos<>0}
         @ 18,67 Get xdDescu       Picture "9999999.99" valid xdDescu>=0 when {|| xdDescu:= if(cancelacon>0,xdDescu,if(nDS3>0,if(dPagosAcu+dDPagosAcu+xdPagos>=liquida->(sald_act*((pagomin-5)/100)),nDS3,0),xdDescu)), xdPagos<>0}
         //@ 17,67 Get xdDescuDol    Picture "9999999.99" valid xdDescuDol==0 .or. Rangos(xdDescuDol,0,round((dDSaldoalDia)-(xdDPagos),2)) when xdPagos==0
         xdDescuDol:= 0
      endif
      Read
      if xdPagos<>0
         xdDPagos:= 0
         xdDescuDol:= 0
         if !xmorato
            if auxipago<xdPagos
               //por el exedente ver la proporcion de bonos en el futuro
               pbonos:= 0
               ppesos:= 0
               if auxipago>0
                  pbonos:= auxipago*(porcbonos/100)
                  ppesos:= auxipago-pbonos
               endif
               auxipago:= xdPagos-auxipago+pagoanti
               for xq:= 1 to len(acf)
                  apb:= acf[xq,2]/(acf[xq,2]+acf[xq,3])
                  if auxipago<acf[xq,2]+acf[xq,3]
                     pbonos+= auxipago*(apb)
                     ppesos+= auxipago-(auxipago*(apb))
                     auxipago:= 0
                     exit
                  else
                     pbonos+= acf[xq,2]
                     ppesos+= acf[xq,3]
                     auxipago-= acf[xq,2]+acf[xq,3]
                  endif
               endfor
               if auxipago>0
                  pbonos+= auxipago/2
                  ppesos+= auxipago/2
               endif
               //Error("Tope bonos: %"+str(pbonos/(ppesos+pbonos)*100,10,2))
               porcbonos:= (pbonos/(ppesos+pbonos))*100
            endif
         endif
      endif
      /*
      if xdDPagos<>0
         xpagocon:= confirm("PAGO EN DOLARES",{"A CUENTA (CER)","CON COTIZACION"})
         if xpagocon<>2
            aFP:= FormaPago(0,xdDPagos,.f.,.f.,.f.,0,.f.,0,.f.,0.50,.t.)
            if !empty(aFP) .and. confirm("Confirma Pago a Cuenta",{"Si","No"})==1
               ReciboACta("",0,tarjetas->titular,tarjetas->ntarj,tarjetas->titular,xdDPagos,aFP,!xtej)
            endif
            return
         endif
      endif
      */
      SetKey(K_F10,ok10)
      SetKey(K_F9,ok9)
      SetKey(K_F8,ok8)
      SetKey(K_F4,ok4)
      SetKey(K_F3,ok3)
      SetKey(K_F2,ok2)
      xfinmorato:= .f.
      if xmorato
         if Round(xdPagos+xdDPagos,2) >= Round(rtamorato[4],2)
            //es una cancelacion de moratoria
            xfinmorato:= .t.
         endif
         porcbonos:= 100
      endif
      descauto:= 0
      nu:= ""
      if (xdDescu+xdDescuDol<>0 .or. xdPagos+xdDPagos==0) .and. lastkey()!=27
         if cancelacon>0
	    xxxeee:= .f. 
	    if xdpagos==cancelacon
	       if da<>xdDescu
	          xxxeee:= .t.
	       endif
	    else
	       xxxeee:= .t.
	    endif	
	    if xxxeee
               if !n_Login()
                  Exit
               endif
               if !Autorizado({"SUPER","SUPLENTE"})
                  Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
                  Exit
               endif
               descauto:= xdDescu+xdDescuDol
               nu:= n_userid()
	    endif    
	 else
            if !(nDS3>0 .and. round(xdDescu+xdDescuDol,2)==round(nDS3,2))
               if !n_Login()
                  Exit
               endif
               if !Autorizado({"SUPER","SUPLENTE"})
                  Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
                  Exit
               endif
               descauto:= xdDescu+xdDescuDol
               nu:= n_userid()
            endif
	 endif
      endif
      abog:= 0
      auditar:= .f.
      xrecendolar:= .t.
                    //tPesos ,tDolar  ,exj ,cancela,noabort,xabog                       ,espago,tBonos,smora  ,porctope,lCER
      aFP:= FormaPago(xdPagos,xdDPagos,xtej,.f.    ,.f.    ,if(xtej,caj_tarj->abogado,0),      ,      ,xmorato,porcbonos/100,xdDPagos<>0)
      xmodo:= 1
      if lastkey()!=27 .and. !empty(aFP) .and. Confirm("Confirma Pago:",{"Si","No"})==1
         // grabar el pago
         if monopat->bolso>0
            xllevaBolso:= .f. //Confirm("Lleva Bolso de $1.50",{"No","Si"})==2
         else
            xllevaBolso:= .f.
         endif

         if "/S"$upper(_param1)
            _numrec:= 0
            @ 1,1 Say "Recibo N§" get _numrec Picture "99999999" valid _numrec>0
            Read
         else
            if !xtej
               if xModo==1
                  _numrec:= ActRecurso(if(val(GetEnv("SUC"))==4,6,8)) // tomo numerador de recibos 6-SUC1  8-SUC2
               else
                  _numrec:= ActRecurso(if(val(GetEnv("SUC"))==4,29,30)) // tomo numerador de pagos sin recibo
               endif
            else
               _numrec:= ActRecurso(if(val(GetEnv("SUC"))==4,65,34))
            endif
         endif
	 if !xtej
            //aNaipes:= SaveNaipe(liquida->titular,if(xModo==1,"B","P")+AllTrim(GetEnv("SUC"))+"-"+AllTrim(Str(_numrec)),0,xdPagos+xdDPagos,0)
	    aTeams:= getteams(liquida->titular,xdPagos+xdDPagos,if(xModo==1,"B","P")+AllTrim(GetEnv("SUC"))+"-"+AllTrim(Str(_numrec)),"")
         endif	
	
         // descargo la carta de tarjetas
         Liquida->(nRLock())
         xCartas:= Liquida->(Cartas-CarCancel)
         if xmorato
            vCartas:= 0 //no salen los gastos
         else
            vCartas:= xOtrosGastos-xCobroGast
         endif
         Replace Liquida->CarCancel with Liquida->Cartas
         Liquida->(ndbunlock())
         // fin
         if !Empty(Round(xIF-xIntCobF,2)) .and. xdPagos<>0
            cta_Tarj->(ndbAppend())
            replace cta_Tarj->TITULAR with liquida->titular
            replace cta_Tarj->DNI     with liquida->titular
            replace cta_Tarj->NTARJ   with tarjetas->nTarj
            replace cta_Tarj->FECALT  with myDate()
            replace cta_Tarj->FECMOV  with myDate()
            replace cta_Tarj->CODINT  with 6
            replace cta_Tarj->DEBE    with xIF-xIntCobF
            replace cta_Tarj->HABER   with 0
            replace cta_Tarj->NROLIQ  with liquida->nroliq
            if !xtej
               replace cta_Tarj->NROREC  with if(xModo==1,"B","P")+AllTrim(GetEnv("SUC"))+"-"+AllTrim(Str(_numrec))
            else
               replace cta_Tarj->NROREC  with __B3+AllTrim(Str(_numrec))
            endif
            replace cta_tarj->moneda with "P"
	    replace cta_tarj->userid with "FINAN"
            cta_Tarj->(ndbunlock())
            //sumar interes financiero
         endif
         if !Empty(Round(xIP-xIntCobP,2)) .and. xdPagos<>0
            cta_Tarj->(ndbAppend())
            replace cta_Tarj->TITULAR with liquida->titular
            replace cta_Tarj->DNI     with liquida->titular
            replace cta_Tarj->NTARJ   with tarjetas->nTarj
            replace cta_Tarj->FECALT  with myDate()
            replace cta_Tarj->FECMOV  with myDate()
            replace cta_Tarj->CODINT  with 6
            replace cta_Tarj->DEBE    with xIP-xIntCobP
            replace cta_Tarj->HABER   with 0
            replace cta_Tarj->NROLIQ  with liquida->nroliq
            if !xtej
               replace cta_Tarj->NROREC  with if(xModo==1,"B","P")+AllTrim(GetEnv("SUC"))+"-"+AllTrim(Str(_numrec))
            else
               replace cta_Tarj->NROREC  with __B3+AllTrim(Str(_numrec))
            endif
            replace cta_tarj->moneda with "P"
	    replace cta_tarj->userid with "PUNI"
            cta_Tarj->(ndbunlock())
            //sumar interes punitorio
         endif
        
	 if !Empty(Round(xIFD-xIntCobFD,2)) .and. xdDPagos<>0
            cta_Tarj->(ndbAppend())
            replace cta_Tarj->TITULAR with liquida->titular
            replace cta_Tarj->DNI     with liquida->titular
            replace cta_Tarj->NTARJ   with tarjetas->nTarj
            replace cta_Tarj->FECALT  with myDate()
            replace cta_Tarj->FECMOV  with myDate()
            replace cta_Tarj->CODINT  with 6
            replace cta_Tarj->DEBE    with xIFD-xIntCobFD
            replace cta_Tarj->HABER   with 0
            replace cta_Tarj->NROLIQ  with liquida->nroliq
            if !xtej
               replace cta_Tarj->NROREC  with if(xModo==1,"B","P")+AllTrim(GetEnv("SUC"))+"-"+AllTrim(Str(_numrec))
            else
               replace cta_Tarj->NROREC  with __B3+AllTrim(Str(_numrec))
            endif
            replace cta_tarj->moneda with "D"
	    replace cta_tarj->userid with "FINAN"
            cta_Tarj->(ndbunlock())
            //sumar interes punitorio
         endif
	 if !Empty(Round(xIPD-xIntCobPD,2)) .and. xdDPagos<>0
            cta_Tarj->(ndbAppend())
            replace cta_Tarj->TITULAR with liquida->titular
            replace cta_Tarj->DNI     with liquida->titular
            replace cta_Tarj->NTARJ   with tarjetas->nTarj
            replace cta_Tarj->FECALT  with myDate()
            replace cta_Tarj->FECMOV  with myDate()
            replace cta_Tarj->CODINT  with 6
            replace cta_Tarj->DEBE    with xIPD-xIntCobPD
            replace cta_Tarj->HABER   with 0
            replace cta_Tarj->NROLIQ  with liquida->nroliq
            if !xtej
               replace cta_Tarj->NROREC  with if(xModo==1,"B","P")+AllTrim(GetEnv("SUC"))+"-"+AllTrim(Str(_numrec))
            else
               replace cta_Tarj->NROREC  with __B3+AllTrim(Str(_numrec))
            endif
            replace cta_tarj->moneda with "D"
	    replace cta_tarj->userid with "FINAN"
            cta_Tarj->(ndbunlock())
            //sumar interes punitorio
         endif
         if xdPagos<>0
            cta_Tarj->(ndbAppend())
            replace cta_Tarj->USERID  with n_UserId()
            replace cta_Tarj->TITULAR with liquida->titular
            replace cta_Tarj->DNI     with liquida->titular
            replace cta_Tarj->NTARJ   with tarjetas->nTarj
            replace cta_Tarj->FECALT  with myDate()
            replace cta_Tarj->FECMOV  with myDate()
            replace cta_Tarj->CODINT  with 2
            replace cta_Tarj->DEBE    with 0
            replace cta_Tarj->HABER   with xdPagos-vCartas
            replace cta_Tarj->NROLIQ  with liquida->nroliq
            if !xtej
               replace cta_Tarj->NROREC  with if(xModo==1,"B","P")+AllTrim(GetEnv("SUC"))+"-"+AllTrim(Str(_numrec))
            else
               replace cta_Tarj->NROREC  with __B3+AllTrim(Str(_numrec))
            endif
            replace cta_tarj->moneda with "P"
            cta_Tarj->(ndbunlock())
         endif
         if xdDPagos<>0
            cta_Tarj->(ndbAppend())
            replace cta_Tarj->USERID  with n_UserId()
            replace cta_Tarj->TITULAR with liquida->titular
            replace cta_Tarj->DNI     with liquida->titular
            replace cta_Tarj->NTARJ   with tarjetas->nTarj
            replace cta_Tarj->FECALT  with myDate()
            replace cta_Tarj->FECMOV  with myDate()
            replace cta_Tarj->CODINT  with 2
            replace cta_Tarj->DEBE    with 0
            replace cta_Tarj->HABER   with xdDPagos
            replace cta_Tarj->NROLIQ  with liquida->nroliq
            if !xtej
               replace cta_Tarj->NROREC  with if(xModo==1,"B","P")+AllTrim(GetEnv("SUC"))+"-"+AllTrim(Str(_numrec))
            else
               replace cta_Tarj->NROREC  with __B3+AllTrim(Str(_numrec))
            endif
            replace cta_tarj->moneda with "D"
            cta_Tarj->(ndbunlock())
         endif
         if Round(vCartas,2)<>0
            cta_Tarj->(ndbAppend())
            replace cta_Tarj->USERID  with n_UserId()
            replace cta_Tarj->TITULAR with liquida->titular
            replace cta_Tarj->DNI     with liquida->titular
            replace cta_Tarj->NTARJ   with tarjetas->nTarj
            replace cta_Tarj->FECALT  with myDate()
            replace cta_Tarj->FECMOV  with myDate()
            replace cta_Tarj->CODINT  with 10
            replace cta_Tarj->DEBE    with 0
            replace cta_Tarj->HABER   with vCartas
            replace cta_Tarj->NROLIQ  with liquida->nroliq
            if !xtej
               replace cta_Tarj->NROREC  with if(xModo==1,"B","P")+AllTrim(GetEnv("SUC"))+"-"+AllTrim(Str(_numrec))
            else
               replace cta_Tarj->NROREC  with __B3+AllTrim(Str(_numrec))
            endif
            replace cta_tarj->moneda with "P"
            cta_Tarj->(ndbunlock())
         endif
         xintpormora:= 0
         xDintpormora:= 0
         if xfinmorato
            jsaldo:= 0
            jDsaldo:= 0
            jPsaldo:= 0
            Cta_Tarj->(ordSetFocus(1))
            Cta_Tarj->(cmpReturn(Str(tarjetas->titular,8),,1,.t.))
            While Cta_Tarj->(!Eof() .and. Titular==tarjetas->Titular)
               jsaldo+= cta_tarj->(debe-haber)
               if cta_tarj->moneda=="D"
                  jDsaldo+= cta_tarj->(debe-haber)
               else
                  jPsaldo+= cta_tarj->(debe-haber)
               endif
               cta_tarj->(dbSkip())
            endDo
            if round(jDsaldo,2)<>0
               if jDSaldo>0
                  //agregar un descuento
                  xdDescuDol:= Round(jDSaldo,2)
               else
                  //agregar un recargo
                  xIPD+= Round(-jDSaldo,2) //ajusto la variable interes para sumar el interes cobrado
                  xDintpormora:= Round(-jDSaldo,2)
               endif
            endif
            if round(jPsaldo,2)<>0
               if jPSaldo>0
                  //agregar un descuento
                  xdDescu:= Round(jPSaldo,2)
               else
                  //agregar un recargo
                  xIP+= Round(-jPSaldo,2) //ajusto la variable interes para sumar el interes cobrado
                  xintpormora:= Round(-jPSaldo,2)
               endif
            endif
         endif
         if !Empty(Round(xintpormora,2))
            cta_Tarj->(ndbAppend())
            replace cta_Tarj->TITULAR with liquida->titular
            replace cta_Tarj->DNI     with liquida->titular
            replace cta_Tarj->NTARJ   with tarjetas->nTarj
            replace cta_Tarj->FECALT  with myDate()
            replace cta_Tarj->FECMOV  with myDate()
            replace cta_Tarj->CODINT  with 6
            replace cta_Tarj->DEBE    with xintpormora
            replace cta_Tarj->HABER   with 0
            replace cta_Tarj->NROLIQ  with liquida->nroliq
            if !xtej
               replace cta_Tarj->NROREC  with if(xModo==1,"B","P")+AllTrim(GetEnv("SUC"))+"-"+AllTrim(Str(_numrec))
            else
               replace cta_Tarj->NROREC  with __B3+AllTrim(Str(_numrec))
            endif
            replace cta_tarj->moneda with "P"
	    replace cta_tarj->userid with "PUNI"
            cta_Tarj->(ndbunlock())
            //sumar interes punitorio
         endif
         if !Empty(Round(xDintpormora,2))
            cta_Tarj->(ndbAppend())
            replace cta_Tarj->TITULAR with liquida->titular
            replace cta_Tarj->DNI     with liquida->titular
            replace cta_Tarj->NTARJ   with tarjetas->nTarj
            replace cta_Tarj->FECALT  with myDate()
            replace cta_Tarj->FECMOV  with myDate()
            replace cta_Tarj->CODINT  with 6
            replace cta_Tarj->DEBE    with xDintpormora
            replace cta_Tarj->HABER   with 0
            replace cta_Tarj->NROLIQ  with liquida->nroliq
            if !xtej
               replace cta_Tarj->NROREC  with if(xModo==1,"B","P")+AllTrim(GetEnv("SUC"))+"-"+AllTrim(Str(_numrec))
            else
               replace cta_Tarj->NROREC  with __B3+AllTrim(Str(_numrec))
            endif
            replace cta_tarj->moneda with "D"
	    replace cta_tarj->userid with "PUNI"
            cta_Tarj->(ndbunlock())
            //sumar interes punitorio
         endif
         if Round(xddescu,2)<>0
            cta_Tarj->(ndbAppend())
            if abs(xddescu-nDS3)<=0.001 .and. nds3>0
               replace cta_Tarj->USERID  with "DS3"
            else
               replace cta_Tarj->USERID  with n_UserId()
            endif
            replace cta_Tarj->TITULAR with liquida->titular
            replace cta_Tarj->DNI     with liquida->titular
            replace cta_Tarj->NTARJ   with tarjetas->nTarj
            replace cta_Tarj->FECALT  with myDate()
            replace cta_Tarj->FECMOV  with myDate()
            replace cta_Tarj->CODINT  with 12
            replace cta_Tarj->DEBE    with 0
            replace cta_Tarj->HABER   with xddescu
            replace cta_Tarj->NROLIQ  with liquida->nroliq
            replace cta_Tarj->NROREC  with if(xModo==1,"B","P")+AllTrim(GetEnv("SUC"))+"-"+AllTrim(Str(_numrec))
            if !xtej
               replace cta_Tarj->NROREC  with if(xModo==1,"B","P")+AllTrim(GetEnv("SUC"))+"-"+AllTrim(Str(_numrec))
            else
               replace cta_Tarj->NROREC  with __B3+AllTrim(Str(_numrec))
            endif
            replace cta_tarj->moneda with "P"
            cta_Tarj->(ndbunlock())
         endif
         if Round(xddescudol,2)<>0
            cta_Tarj->(ndbAppend())
            replace cta_Tarj->USERID  with n_UserId()
            replace cta_Tarj->TITULAR with liquida->titular
            replace cta_Tarj->DNI     with liquida->titular
            replace cta_Tarj->NTARJ   with tarjetas->nTarj
            replace cta_Tarj->FECALT  with myDate()
            replace cta_Tarj->FECMOV  with myDate()
            replace cta_Tarj->CODINT  with 12
            replace cta_Tarj->DEBE    with 0
            replace cta_Tarj->HABER   with xddescudol
            replace cta_Tarj->NROLIQ  with liquida->nroliq
            replace cta_Tarj->NROREC  with if(xModo==1,"B","P")+AllTrim(GetEnv("SUC"))+"-"+AllTrim(Str(_numrec))
            if !xtej
               replace cta_Tarj->NROREC  with if(xModo==1,"B","P")+AllTrim(GetEnv("SUC"))+"-"+AllTrim(Str(_numrec))
            else
               replace cta_Tarj->NROREC  with __B3+AllTrim(Str(_numrec))
            endif
            replace cta_tarj->moneda with "D"
            cta_Tarj->(ndbunlock())
         endif
         if xmorato
            //grabar el pago de la moratoria
            moraTPag->(ndbAppend())
            replace moraTPag->Titular with tarjetas->titular
            replace moraTPag->FECPAGO with myDate()
            replace moraTPag->RECIBO with __B3+AllTrim(Str(_numrec))
            replace moraTPag->MONTO With xdPagos+xdDPagos
            replace moraTPag->DESCU With xdDescu+xdDescuDol
            moraTPag->(ndbunlock())
            moraTPag->(dbCommit())
         endif
         rec_fac->(ndbAppend())
         replace rec_fac->titular with tarjetas->titular
         if !xtej
            replace rec_fac->recibo  with if(xModo==1,"B","P")+AllTrim(GetEnv("SUC"))+"-"+AllTrim(Str(_numrec))
         else
            replace rec_fac->recibo   with __B3+AllTrim(Str(_numrec))
         endif
         replace rec_fac->fecha   with myDate()
         replace rec_fac->total   with xdPagos+xdDPagos
         replace rec_fac->totp    with aFP[1]
         replace rec_fac->totd    with aFP[2]
         replace rec_fac->totb    with aFP[13]
         replace rec_fac->pesos   with aFP[3]
         replace rec_fac->dolar   with aFP[4]
         replace rec_fac->bonos   with aFP[5]
         replace rec_fac->lecop   with aFP[14]
         replace rec_fac->difdxp  with aFP[10]
         replace rec_fac->difbxp  with aFP[11]
         replace rec_fac->ctrldesc with descauto
         replace rec_fac->userid  with n_UserId()
         replace rec_fac->numtira with prntira(aFP,rec_fac->recibo,rec_fac->fecha)
         num_de_tira:= rec_fac->numtira
         if xllevabolso
            replace rec_fac->bolso with 1.5
            monopat->(nrlock())
            monopat->bolso:= monopat->bolso - 1
            monopat->(ndbunlock())
            monopat->(dbcommit())
            ventas->(ndbappend())
            ventas->factura:= rec_fac->recibo
            ventas->fecha:= myDate()
            ventas->neto:= 1.24
            ventas->iva:= .26
            ventas->total:= 1.5
            ventas->bolso:= 1
         endif
         rec_Fac->(ndbunlock())
         rec_Fac->(dbcommit())
         promesas->(dbSetOrder(1))
         promesas->(dbSeek(str(tarjetas->titular),.f.))
         while promesas->(!Eof() .and. codigo==tarjetas->titular)
            if promesas->fecha <= myDate() .and. empty(promesas->recibo)
               promesas->(nrlock())
               promesas->recibo:= rec_fac->recibo
               promesas->fecrecibo:= myDate()
            endif
            promesas->(dbSkip())
         enddo

         puntosacum:= 0
         if !xtej .and. myDate()<=FinPuntos
            puntosacum:= SavePuntos(2,tarjetas->titular,xdPagos+xdDPagos,rec_fac->recibo)
         endif

         //sumar punitorios gastos
         if (xIP-xIntCobP)<>0 .and. xdPagos<>0
            imputarj->(ndbappend())
            imputarj->titular := tarjetas->titular
            imputarj->ntarj := tarjetas->ntarj
            imputarj->codint:= 5
            imputarj->fecha:= myDate()
            imputarj->recibo:= rec_fac->recibo
            imputarj->venc:= myDate()
            imputarj->punitorios:= (xIP-xIntCobP)
            imputarj->moneda:= "P"
            if xtej
               imputarj->leg := "E"
            Endif
         endif
         if (xIF-xIntCobF)<>0 .and. xdPagos<>0
            imputarj->(ndbappend())
            imputarj->titular := tarjetas->titular
            imputarj->ntarj := tarjetas->ntarj
            imputarj->codint:= 5
            imputarj->fecha:= myDate()
            imputarj->recibo:= rec_fac->recibo
            imputarj->venc:= myDate()
            imputarj->punitorios:= (xIF-xIntCobF)
            imputarj->moneda:= "P"
            if xtej
               imputarj->leg := "E"
            Endif
         endif
         if (xIPD-xIntCobPD)<>0 .and. xdPagos<>0
            imputarj->(ndbappend())
            imputarj->titular := tarjetas->titular
            imputarj->ntarj := tarjetas->ntarj
            imputarj->codint:= 5
            imputarj->fecha:= myDate()
            imputarj->recibo:= rec_fac->recibo
            imputarj->venc:= myDate()
            imputarj->punitorios:= (xIPD-xIntCobPD)
            imputarj->moneda:= "D"
            if xtej
               imputarj->leg := "E"
            Endif
         endif
         if (xIFD-xIntCobFD)<>0 .and. xdDPagos<>0
            imputarj->(ndbappend())
            imputarj->titular := tarjetas->titular
            imputarj->ntarj := tarjetas->ntarj
            imputarj->codint:= 5
            imputarj->fecha:= myDate()
            imputarj->recibo:= rec_fac->recibo
            imputarj->venc:= myDate()
            imputarj->punitorios:= (xIFD-xIntCobFD)
            imputarj->moneda:= "D"
            if xtej
               imputarj->leg := "E"
            Endif
         endif
         if xddescu<>0
            //imputar descuentos
            ImputaDescu(tarjetas->titular,tarjetas->ntarj,xddescu,rec_fac->recibo,"",0,,if(xtej,"E"," "),,"P")
         endif
         if xddescudol<>0
            //imputar descuentos
            ImputaDescu(tarjetas->titular,tarjetas->ntarj,xddescudol,rec_fac->recibo,"",0,,if(xtej,"E"," "),,"D")
         endif

         // imprimir el recibo
         // xOtrosGastos: es el valor de las cartas
         if xddescu<>0
            auditor(n_UserID(),"DESC.TARJ. "+alltrim(str(xddescu,10,2)),rec_fac->recibo,nil,nil,Tarjetas->titular)
         endif
         if xddescuDOL<>0
            auditor(n_UserID(),"DESC.TARJ. "+alltrim(str(xddescudol,10,2)),rec_fac->recibo,nil,nil,Tarjetas->titular)
         endif
         if xdpagos>0
            ImputaMov(tarjetas->titular,tarjetas->ntarj,xdpagos,rec_fac->recibo,"",0,,if(xtej,"E"," "),,"P")
         endif
         if xddPagos>0
            ImputaMov(tarjetas->titular,tarjetas->ntarj,xddpagos,rec_fac->recibo,"",0,,if(xtej,"E"," "),,"D")
         endif
         dbCommitAll()
         if xtej
            //imputar el pago a intereses no devengados por financiacion
            if Caj_tarj->IntNoDev>0
               tAImpu:= Caj_tarj->IntNoDev
               impuinte->(dbSetOrder(1))
               impuinte->(dbSeek(str(caj_tarj->Titular),.f.))
               while impuinte->(!eof() .and. titular==caj_tarj->Titular)
                  tAImpu-= impuinte->monto
                  impuinte->(dbSkip())
               Enddo
               if tAImpu>0
                  if xdPagos+xdDPagos>tAImpu
                     //imputo solo lo que queda
                     impuinte->(ndbAppend())
                     impuinte->fecha:= myDate()
                     impuinte->recibo:= __B3+AllTrim(Str(_numrec))
                     impuinte->titular:= Caj_tarj->titular
                     impuinte->monto:= tAImpu
                     tAImpu:= 0
                  else
                     //imputo el total del recibo
                     impuinte->(ndbAppend())
                     impuinte->fecha:= myDate()
                     impuinte->recibo:= __B3+AllTrim(Str(_numrec))
                     impuinte->titular:= caj_tarj->titular
                     impuinte->monto:= xdPagos+xdDPagos
                     tAImpu-= xdPagos+xdDPagos
                  endif
               endif
            endif
            //si es tarjeta en legales fijarse si cancela
            //es decir el saldo de cta_cte es cero
            jsaldo:= 0
            Cta_Tarj->(ordSetFocus(1))
            Cta_Tarj->(cmpReturn(Str(tarjetas->titular,8),,1,.t.))
            While Cta_Tarj->(!Eof() .and. Titular==tarjetas->Titular)
               jsaldo+= cta_tarj->(debe-haber)
               cta_tarj->(dbSkip())
            endDo
            if xmorato
               if xfinmorato
                  //entonces cancelo la tarjeta
                  caj_tarj->(nrlock())
                  caj_tarj->cancela:= myDate()
                  caj_tarj->(dbunlock())
               endif
            else
               if round(jsaldo+hSellados+hDSellados,2)<0.01
                  //entonces cancelo la tarjeta
                  caj_tarj->(nrlock())
                  caj_tarj->cancela:= myDate()
                  caj_tarj->(dbunlock())
               else
                  if round(jSaldo,2)<0.01 .and. round(hSellados+hDSellados,2)>0
                     errorsellado:= .t.
                  endif
               endif
            endif
         endif

         if !xtej
            If xmodo==1
               PrintRecibo("B"+AllTrim(GetEnv("SUC"))+"-"+AllTrim(Str(_numrec)),puntosacum,,,aTeams)

               xcod:= ""
               enbole:= .f.
               xerror:= chkboletin(tarjetas->titular,tarjetas->titular,tarjetas->ntarj,@xcod,@enbole)
               if enbole
                  if xerror==0
                     //dar de baja
                     bajaAutom(tarjetas->titular)
                  endif
               else
                  if xerror<>0
                     //dar de alta
                     /*
                     por ahora no implementado
                     boleAutom(xmotivo,mae_cred->codsolic)
                     */
                  endif
               endif
            endif
         else
            PrintRecEJ(__B3+AllTrim(Str(_numrec)),xddpagos<>0)
	    if if_conectada()
        	ReciboFiscal(__B3+AllTrim(Str(_numrec)),caj_tarj->abogado,!empty(caj_tarj->cancela))
	    endif
	    if fe_conectada()
        	ReciboFE(__B3+AllTrim(Str(_numrec)),caj_tarj->abogado,!empty(caj_tarj->cancela))
	    endif
         endif
         if errorsellado
            Error("Atencion, no se pasa cancelacion","por falta de pago del sellado")
         endif
      endif
   else
      if Confirm("Tarjeta sin liquidaciones. Carga una con importe 0?",{"No","Si"})==2
         xPer1:= GetCAct()
         if Empty(xPer1)
            Error("No esta cargado el archivo de cierres")
            restorereg(xreg)
            Return
         endif
         xPer2:= GetCAnt()
         if Empty(xPer2)
            Error("No esta cargado el archivo de cierres")
            restorereg(xreg)
            Return
         endif
         liquida->(ndbAppend())
         replace liquida->USERID       with n_userid()
         replace liquida->NROLIQ       with "LI"+Str(dDni,8)
         replace liquida->ANO          with xper1[1]
         replace liquida->MES          with xper1[2]
         replace liquida->FECCIERRE    with cierres->FecCierre
         replace liquida->FECVENC      with cierres->FecVenc
         replace liquida->TASAINT      with _tem()*1.21 //Param->tasa_Tar
         replace liquida->TITULAR      with tarjetas->titular
         replace liquida->USUARIO      with tarjetas->ntarj
         replace liquida->LIMCOM       with tarjetas->limcom
	 replace liquida->PAGOMIN      with cierres->pagomin
         liquida->(ndbunlock())
         liquida->(dbcommit())
      endif
   endif
   if xTarj!=Nil
      exit
   else
      loop
   endif
enddo
Restore Screen From Scr
restoreReg(xreg)
Return Nil


************************
Procedure PresComercio()
Local SCR:= SaveScreen()
Local DNAUTOR:= 0,DFECMOV:= myDate(),DNROCUPON:= 0,;
      DIMPORTE:= 0,DIMPCUOTA:= 0,DCUOTAS:= 0,DDNI:= DTITULAR:=0,DNTARJ:= SPACE(19),;
      DCOMERCIO:= 0,XX,DFECPRES:= myDate(),DFECPAGO:= myDate(),DCOMISION:= 0,I,;
      dFecCorte:= ctod(''),dFecCierre2:= ctod('')
Local xplanesp:= .f.
Local auxplan:= ""
Local autoplan:= ""
xPer:= GetCAct()
if Empty(xPer)
   Error("No esta cargado el archivo de cierres")
   Return
endif
dFecVto:= cierres->fecVenc
xPer:= GetCAnt()
if Empty(xPer)
   Error("No esta cargado el archivo de cierres")
   Return
endif
dFecCorte:= cierres->feccierre
if dFecPres<=dFecCorte
   error("PERIODO CERRADO",;
         "NO SE PUEDE CARGAR EL CUPON")
   Return
endif
auxFecCorte:= dFecCorte
auxFecVto:= dFecVto
While .t.
   dbunlockAll()
   dbCommitAll()
   xplanesp:= .f.
   auxplan:= ""
   autoplan:= ""
   dFecCorte:= auxFecCorte
   dFecVto:= auxFecVto
   Cvend:= space(20)
   csucur:= 0
   DNAUTOR:= 0
   DNROCUPON:= 0
   DIMPORTE:= 0
   DIMPCUOTA:= 0
   DCUOTAS:= 0
   DDNI:= DTITULAR:=0
   DNTARJ:= SPACE(19)
   DCOMERCIO:= 0
   DCOMISION:= 0
   DPLAN:= "   "
   DIMPOAPAGAR:= 0
   DMONEDA:= " "
   aOfertas:= {}
   xdni:= 0
   ximpbase:= 0
   clubpref:= .f.
   nRecu(4,5,20,75)
   Say(n_WhoAmi(),5,7)
   @ 6, 6 Say "COMERCIO.......:" Color nGetColor(6) Get DCOMERCIO Picture "99999" when {|| xxx:= empty(dNAutor),comercio->(dbSetOrder(1)),comercio->(dbSeek(dcomercio,.f.)),if(!xxx,Say(COMERCIO->NOMBRE,06,35),nil),xxx} valid {|| xx:= ayuComercios(@DCOMERCIO) .and. valiUser(dComercio),Say(COMERCIO->NOMBRE,06,35),Ofertas(dcomercio,@dImporte,@aOfertas,@xx),xx}
   @12, 6 Say "IMPORTE .......:" Color nGetColor(6) Get DIMPORTE  Picture "9999999.99" valid RANGOS(DIMPORTE,0.01) when dcomercio<>99
   @13, 6 Say "CUOTAS.........:" Color nGetColor(6) Get DCUOTAS   Picture "99" valid DCUOTAS>0 .AND. ptgral(DCOMERCIO,DCUOTAS,@xplanesp,@auxplan,autoplan)
   @14, 6 Say "[P]ESOS/[D]OLAR:" Color nGetColor(6) Get DMONEDA   Picture "!" valid DMONEDA$"PD"
   Read
   if lastkey()==27
      exit
   endif
   dcuotas:= 0
   while .t.
      dcuotas++
      if !ptgral(DCOMERCIO,DCUOTAS,@xplanesp,@auxplan,autoplan)
         exit
      endif
      do case
      case dcomercio == 106 .or. dcomercio == 103
         dImpAnt:= 0
         dfecpago:= myDate()
         xdias:= dFecVto-diahabil(myDate(),-1)+1
         DCOMISION:=planTarj->COMISION/30*xdias
         DIMPORTE := DIMPORTE*(1+(DCOMISION/100))
         Error("EL IMPORTE DEL CUPON ES DE:"+Str(dimporte,10,2))
      case dcomercio==101 .or. dcomercio==98
         dfecpago:= myDate()
         auxImp:= dImporte
         DCOMISION:=planTarj->COMISION
         DIMPORTE := DIMPORTE*(1+(DCOMISION/100))
         dImpAnt:= 0
         auxImp:= auxImp-dImpAnt
         dImporte:= dImporte-dImpAnt
         //CAMBIO COMISION
         dComision := Round(((dImporte/auxImp)-1)*100,2)
         Error("EL IMPORTE DEL CUPON ES DE:"+Str(dimporte,10,2),"ANTICIPO DE:"+Str(dImpAnt,10,2))
      case dcomercio == 100 .or. dcomercio==99
         dImpAnt:= 0
         dfecpago:= myDate()
         DCOMISION:=planTarj->COMISION
         DIMPORTE := DIMPORTE*(1+(DCOMISION/100))
         Error("EL IMPORTE DEL CUPON ES DE:"+Str(dimporte,10,2))
      otherwise
         if DMONEDA=="P"
            if xplanesp
               DCOMISION:= planTarj->COMISION
               DMONTOBASE:= round(dImporte/(1+plantarj->pcoef),2)
            else
               DCOMISION:= plangral->COMISION
               DMONTOBASE:= round(dImporte/(1+plangral->pcoef),2)
            endif
         else
            if xplanesp
               DCOMISION:= planTarj->COMISIOND
               DMONTOBASE:= round(dImporte/(1+plantarj->dcoef),2)
            else
               DCOMISION:= plangral->COMISIOND
               DMONTOBASE:= round(dImporte/(1+plangral->dcoef),2)
            endif
         endif
      endcase
      DIMPCUOTA:=Round(dImporte/dCuotas,2)
   enddo
enddo
dbunlockAll()
dbCommitAll()
Restore Screen From Scr
Return

*************************
Function Saldo_Tarj(xdni,xInteres,xIntCob,xNroLiq,wTarje,xCartas,xPagos,xGastos,xDescuTarj,xAjuste,xSalGast,exj,xDInteres,xDIntCob,DTarje,xDDescuTarj,xDGastos,xDAjuste,xsdia,xdsdia,xInteresF,xIntCobF,xInteresP,xIntCobP)
local dCierreAnt
local dVencAnt
local rta:= 0,drta:= 0
local xUltPago,xDias,dPagosAcu,xOtrosGastos,xDOtrosGastos,xDescuAcu:= 0,xdDescuAcu:= 0
local dAno,dMes,xSaldo,xDSaldo,dTasa,dSaldoAlDia
local xDUltPago,xIF,xIP
local calpuni:= .t.
local _pap:= 0
local _pad:= 0
ifnil(@exj,.f.)

xAjuste:= 0
xDAjuste:= 0
xPagos:= 0
xOtrosGastos:= 0
xDOtrosGastos:= 0
xGastos:= 0
xDGastos:= 0
xSalGast:= 0
xDSalGast:= 0
xCartas:= 0
xInteres:= 0
xInteresF:= 0
xInteresP:= 0
xIntCob:= 0
xIntCobF:= 0
xIntCobP:= 0
xNroLiq:= ''
xIF:= 0
xIP:= 0
xxIF:= 0
xxIP:= 0
xsdia:= 0
xdsdia:= 0
if !tarjetas->(cmpReturn(xdni,,1,.f.))
   wTarje:= .f.
   Return 0
endif
if !tarjetas->(cmpReturn(tarjetas->titular,,1,.f.))
   wTarje:= .f.
   Return 0
endif
if en_ajt(tarjetas->titular,,tarjetas->ntarj)
   if !exj
      wTarje:= .f.
      Return 0
   else
      if t_en_Abo()
         wTarje:= .f.
         Return 0
      endif
   endif
endif
liquida->(ordSetFocus(2))
liquida->(dbSeek(str(tarjetas->titular+1,8),.t.))
liquida->(dbSkip(-1))
liquida->(ordSetFocus(1))
if liquida->Titular==tarjetas->titular .and. liquida->feccierre<myDate()
   xNroLiq:= liquida->nroLiq
   dano:= liquida->ano
   dmes:= liquida->mes
   if !cierres->(cmpReturn(str(dano,4)+str(dmes,2),,1,.f.))
      // POSIBLE PROBLEMA DE INDICES
      wTarje:= .f.
      Return 0
   endif
   if cierres->cerrado
      calpuni:= .f.
   endif
   dCierreAct:= cierres->fecCierre
   cierres->(dbSkip(-1))
   if !cierres->(bof())
      dCierreAnt:= cierres->fecCierre
      dVencAnt:= cierres->fecVenc
      cierres->(dbSkip())
   else
      dCierreAnt:= ctod('')
      dVencAnt:= ctod('')
   endif
   if dCierreAnt<ctod("20/10/2007")
      xUltPago:= dCierreAnt
      xDUltPago:= dCierreAnt
      _puninue:= .f.
       dTasa:= liquida->tasaint/30 // param->Tasa_Tar/30
   else
      _puninue:= .t.
      xUltPago:= dVencAnt
      xDUltPago:= dVencAnt
      xTIF:= (liquida->tasaint/100)/30 //tasa diaria  iva incluido
      xTIP:= xTIF / 2
      _pm:= .t.
      _cpm:= .f.
   endif
   
	_PagoMin:= max(liquida->(Sald_act*((100-pagomin)/100)),0)
	_PagoMinD:= max(liquida->(DSald_act*((100-pagomin)/100)),0)
	_pap:= liquida->punacup
	_pad:= liquida->punacud

   /*
   if liquida->fecvenc>=ctod("10/12/2007")
      //ahora 100% del resumen
      _PagoMin:= 0 //max(liquida->Sald_act,0)
      _PagoMinD:= 0 //max(liquida->DSald_act,0)
   else
      //antes 50% del resumen
      _PagoMin:= max(liquida->Sald_act/2,0)
      _PagoMinD:= max(liquida->DSald_act/2,0)
   endif
   */
   
      
   xSaldo:=liquida->(sald_act)
   xDSaldo:=liquida->(Dsald_act)
   xInteres:= 0
   xIntCob:= 0
   xInteresF:= 0
   xIntCobF:= 0
   xInteresP:= 0
   xIntCobP:= 0
   xDInteres:= 0
   xDIntCob:= 0
   xCartas:= liquida->(Cartas-CarCancel)
   dPagosAcu:= 0
   dDPagosAcu:= 0
   Cta_Tarj->(ordSetFocus(1))
   Cta_Tarj->(cmpReturn(Str(liquida->titular,8)+DToS(dCierreAnt+1),,1,.t.))
   While Cta_Tarj->(!Eof() .and. Titular==liquida->Titular .and. fecmov<=myDate())
      do case
      Case cta_tarj->codint==2 .or. cta_tarj->codint==10
         if cta_tarj->moneda=="D"
            if calpuni .and. Cta_Tarj->fecMov>dVencAnt .and. Round(xDSaldo,2)>0
               xDdias:= Cta_Tarj->fecmov-xDUltPago
               xDInteres+= Round(xDSaldo*(dTasa*xDdias),2)
               xDSaldo+=Round(xDSaldo*(dTasa*xDDias),2)
               xDUltPago:= Cta_Tarj->FecMov
            else
               xDdias:= 0
            endif
            dDPagosAcu+=Round(Cta_Tarj->(Haber-Debe),2)
            xDSaldo-=Round(Cta_Tarj->(Haber-Debe),2)
            if cta_Tarj->codint==10
               xDSalGast-=Round(Cta_Tarj->(Haber-Debe),2)
            endif
         else
            if calpuni .and. Cta_Tarj->fecMov>dVencAnt .and. Round(xSaldo,2)>0
               if _puninue
                  if _pm
                     if round(xSaldo,2)>round(_PagoMin,2)
                        _cpm:= .t.
                     endif
                     _pm:= .f.
                  endif
                  xdias:= Cta_Tarj->fecmov-xUltPago
                  /*
                  if _cpm
                     //_ip:= Round(xSaldo*(xTIP*xdias),2)
                     _ip:= Round(max((xSaldo-_PagoMin),0)*(xTIP*xdias),2) //cambiado el 23/03/17
                     xIp+= _ip
                  else
                     _ip:= 0
                  endif
                  */

					if _cpm
						//articulo 21 ley tarjeta de credito
						//_ip:= Round(max(xSaldo-_pap,0)*(xTIP*xdias),2)
						_ip:= Round(max((xSaldo-_PagoMin)-_pap,0)*(xTIP*xdias),2) //cambiado el 28/03/2018
						_pap+= _ip
						_pap-= Round(Cta_Tarj->(Haber-Debe),2)
						if _pap<0
							_pap:= 0
						endif
						xIp+= _ip
					else
						_ip:= 0
					endif




                  _if:= Round(xSaldo*(xTIF*xdias),2)
                  xIF+= _if

                  xSaldo+= Round(_if+_ip,2)

                  xUltPago:= Cta_Tarj->FecMov
               else
                  xdias:= Cta_Tarj->fecmov-xUltPago
                  xIF+= Round(xSaldo*(dTasa*xdias),2)
                  xSaldo+=Round(xSaldo*(dTasa*xDias),2)
                  xUltPago:= Cta_Tarj->FecMov
               endif
            else
               xdias:= 0
            endif
            dPagosAcu+=Round(Cta_Tarj->(Haber-Debe),2)
            xSaldo-=Round(Cta_Tarj->(Haber-Debe),2)
            if cta_Tarj->codint==10
               xSalGast-=Round(Cta_Tarj->(Haber-Debe),2)
            endif
         endif
      case Cta_Tarj->CodInt==6 // pagos
         if cta_tarj->moneda=="D"
            xDIntCob+=Round(Cta_Tarj->(Debe-Haber),2)
         else
            if _puninue
               if alltrim(Cta_Tarj->USERID)=="PUNI"
                  xIntCobP+=Round(Cta_Tarj->(Debe-Haber),2)
               else
                  xIntCobF+=Round(Cta_Tarj->(Debe-Haber),2)
               endif
			else       
               xIntCob+=Round(Cta_Tarj->(Debe-Haber),2)
			endif
		endif
		if !calpuni
            if cta_tarj->moneda=="D"
               xDSaldo+=Round(Cta_Tarj->(Debe-Haber),2)
			else
               xSaldo+=Round(Cta_Tarj->(Debe-Haber),2)
			endif
		endif
      case Cta_Tarj->CodInt==8 // gastos
         if cta_tarj->moneda=="D"
           xDSaldo+=Round(Cta_Tarj->(Debe-Haber),2)
           xDOtrosGastos+=Round(Cta_Tarj->(Debe-Haber),2)
           xDSalGast+=Round(Cta_Tarj->(Debe-Haber),2)
         else
           xSaldo+=Round(Cta_Tarj->(Debe-Haber),2)
           xOtrosGastos+=Round(Cta_Tarj->(Debe-Haber),2)
           xSalGast+=Round(Cta_Tarj->(Debe-Haber),2)
         endif
      case Cta_Tarj->CodInt==12 // descuentos
         if cta_tarj->moneda=="D"
            xDDescuAcu+= Round(Cta_tarj->(Haber-Debe),2)
            xDSaldo-= Round(Cta_tarj->(Haber-Debe),2)
         else
            xDescuAcu+= Round(Cta_tarj->(Haber-Debe),2)
            xSaldo-= Round(Cta_tarj->(Haber-Debe),2)
         endif
      Case Cta_Tarj->CodInt==13 // ajuste
         if cta_tarj->moneda=="D"
            xDAjuste+=Round(Cta_Tarj->(Debe-Haber),2)
            xDSaldo+= Round(Cta_tarj->(Debe-Haber),2)
         else
            xAjuste+=Round(Cta_Tarj->(Debe-Haber),2)
            xSaldo+= Round(Cta_tarj->(Debe-Haber),2)
         endif
      EndCase
      Cta_Tarj->(dbSkip())
   EndDo
   xxif:= xif
   xxip:= xip
   xDDias:= 0
   if calpuni .and. Round(xDSaldo,2)>0 .and. myDate()>dVencAnt
      xDdias:= myDate()-xDUltPago
      xDInteres+= Round(xDSaldo*(dTasa*xDdias),2)
   endif
   xDias:= 0
   if calpuni
     if _puninue
      if Round(xSaldo,2)>0 .and. myDate()>dVencAnt
         xdias:= myDate()-xUltPago
         Error("dias",str(xdias))
         if _pm
            if round(xSaldo,2)>round(_PagoMin,2)
               _cpm:= .t.
            endif
            _pm:= .f.
         endif
         
         /*
         if _cpm
            //_ip:= Round(xSaldo*(xTIP*xdias),2)
            _ip:= Round(max((xSaldo-_PagoMin),0)*(xTIP*xdias),2) //cambiado el 23/03/17
            error(str(_ip),str(xsaldo),str(_pagomin)+" - "+str(xtip,10,6))
            xIp+= _ip
         else
            _ip:= 0		      
         endif
         */
         
            if _cpm
				//_ip:= Round(max(xSaldo-_pap,0)*(xTIP*xdias),2)
				_ip:= Round(max((xSaldo-_PagoMin)-_pap,0)*(xTIP*xdias),2) //cambiado el 23/03/17
				_pap+= _ip
				if _pap<0
					_pap:= 0
				endif
				xIp+= _ip
				Error("TIP"+str(xtip,10,6),"PUN"+str(_ip,10,2),str(xsaldo,10,2)+" - "+str(_pagomin,10,2)+" - "+str(_pap,10,2))
			else
               _ip:= 0
            endif



         _if:= Round(xSaldo*(xTIF*xdias),2)
         xIF+= _if
 		      
         xSaldo+= Round(_if+_ip,2)

      endif
      xxif:= xif
      xxip:= xip

      xIF-= xIntCobF
      if xIF<0
         xIF:= 0
      endif
      xIP-= xIntCobP
      if xIP<0
         xIP:= 0
      endif
   
     else
      if Round(xSaldo,2)>0 .and. myDate()>dVencAnt
         xdias:= myDate()-xUltPago

         _if:= Round(xSaldo*(dTasa*xdias),2)

         xIF+= _if
 		      
         xSaldo+= Round(_if,2)

      endif
      xxif:= xif
      xxip:= xip

      xIF-= xIntCobF
      if xIF<0
         xIF:= 0
      endif
      xIP-= xIntCobP
      if xIP<0
         xIP:= 0
      endif

     endif      
   endif     
   //xSaldo+= xAjuste
	hSellados:= max(Round((xIF+xIP+xOtrosGastos)*param->sellado,2),0) //agregado el 28/03/2018
	dSaldoAlDia:= Round(liquida->sald_act-dPagosAcu+xInteres+xIF+xIP+xOtrosGastos+hSellados-xDescuAcu+xAjuste,2)
	dDSaldoAlDia:= Round(liquida->dsald_act-dDPagosAcu+xDInteres+xDOtrosGastos-xDDescuAcu+xDAjuste,2)
	xsdia:= dSaldoAlDia
	xdsdia:= dDSaldoAlDia
	if dSaldoAlDia<0
		Rta:= 0
	else
		Rta:= dSaldoAlDia
	endif
	if dDSaldoAlDia<0
		DRta:= 0
	else
		DRta:= dDSaldoAlDia
	endif
	wTarje:= .t.
else
	wTarje:= .f.
endif
DTarje:= DRta
xInteresP:= xxIP
xInteresF:= xxIF
xDescuTarj:= xDescuAcu
xDDescuTarj:= xDDescuAcu
xPagos:= dPagosAcu
xGastos:= xOtrosGastos
xDGastos:= xDOtrosGastos
Return RTA


Procedure AjusteCtaTarj(xdni,dntarj,login)
Local scr:= saveScreen(),xAjuste:= 0,getlist:= {},po
Local xsellafut:= 0
local __ok
ifnil(@login,.t.)
if login
   if !n_Login()
      Return
   endif
   if !Autorizado("EXTRASUP")
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return
   endif
endif
po:= cta_Tarj->(indexord())
xsellaFut:= SellaFut(xdni)
cta_tarj->(dbSetOrder(1))
cta_tarj->(dbSeek(str(xdni,8),.f.))
xAjuste:= 0
xDAjuste:= 0
while cta_tarj->(!Eof() .and. titular==xdni)
   if cta_tarj->moneda=="D"
      xDAjuste+= cta_tarj->(debe-haber)
   else
      xAjuste+= cta_tarj->(debe-haber)
   endif
   cta_tarj->(dbSkip())
endDo
xAjuste:= -(xAjuste+xsellafut)
xDAjuste:= -xDAjuste
cta_tarj->(dbSetOrder(po))
if login
   nRecu(10,10,15,40,"AJUSTE DE CUENTA CORRIENTE")
   @ 13,12 Say "AJUSTE   $:" Get xAjuste Picture "99999.99"
   @ 14,12 Say "AJUSTE U$S:" Get xDAjuste Picture "99999.99" valid xAjuste<>0 .or. xDAjuste<>0
   Read
   __ok:= lastkey()==13
else
   __ok:= .t.
endif
if __ok
   if round(xAjuste,2)<>0
      cta_tarj->(ndbAppend())
      replace cta_Tarj->USERID  with n_UserId()
      replace cta_Tarj->TITULAR with xdni
      replace cta_Tarj->DNI     with xdni
      replace cta_Tarj->NTARJ   with dNTarj
      replace cta_Tarj->FECALT  with myDate()
      replace cta_Tarj->FECMOV  with myDate()
      replace cta_Tarj->CODINT  with 13
      if xAjuste>0
         replace cta_Tarj->DEBE    with xAjuste
      else
         replace cta_Tarj->HABER   with abs(xAjuste)
      endif
      imputarj->(ndbappend())
      imputarj->titular := xdni
      imputarj->ntarj := dntarj
      imputarj->codint:= 7
      imputarj->fecha:= myDate()
      imputarj->venc:= myDate()
      imputarj->ajustes:= -xAjuste
      ImputaMov(xdni,dnTarj,0,"","",0)
   endif
   if round(xDAjuste,2)<>0
      cta_tarj->(ndbAppend())
      replace cta_Tarj->USERID  with n_UserId()
      replace cta_Tarj->TITULAR with xdni
      replace cta_Tarj->DNI     with xdni
      replace cta_Tarj->NTARJ   with dNTarj
      replace cta_Tarj->FECALT  with myDate()
      replace cta_Tarj->FECMOV  with myDate()
      replace cta_Tarj->CODINT  with 13
      replace cta_Tarj->MONEDA  with "D"
      if xDAjuste>0
         replace cta_Tarj->DEBE    with xDAjuste
      else
         replace cta_Tarj->HABER   with abs(xDAjuste)
      endif
      imputarj->(ndbappend())
      imputarj->titular := xdni
      imputarj->ntarj := dntarj
      imputarj->codint:= 7
      imputarj->fecha:= myDate()
      imputarj->venc:= myDate()
      imputarj->ajustes:= -xDAjuste
      imputarj->moneda:= "D"
      ImputaMov(xdni,dnTarj,0,"","",0,," ",,"D")
   endif

   if en_ajt(tarjetas->titular)
      jsaldo:= 0
      Cta_Tarj->(ordSetFocus(1))
      Cta_Tarj->(cmpReturn(Str(tarjetas->titular,8),,1,.t.))
      While Cta_Tarj->(!Eof() .and. Titular==tarjetas->Titular)
         jsaldo+= cta_tarj->(debe-haber)
         cta_tarj->(dbSkip())
      endDo
      if round(jsaldo,2)<0.01
         //entonces cancelo la tarjeta
         caj_tarj->(nrlock())
         caj_tarj->cancela:= myDate()
         caj_tarj->(dbunlock())
      endif
   endif

   cta_Tarj->(ndbunlock())
   cta_Tarj->(dbCommit())
endif
Restore Screen From Scr
Return



**************************
Function ImputaMov(titu,xntarj,t_pago,xrec,xliq,xcup,xvenc,xleg,xabo,xmoneda,xfecha)

   if xleg == nil
      xleg:= " "
   endif
   if xabo == nil
      xabo:= 0
   endif
   if xfecha==nil
      xfecha:= myDate()
   endif
   if xmoneda == nil
      xmoneda := "P"
   endif
   if xmoneda=="P"
      bmoneda:= {|| moneda$"P "}
   else
      bmoneda:= {|| moneda=="D"}
   endif
   //controlar total a cuenta
   if xvenc = nil
      cierres->(dbSetOrder(2))
      cierres->(dbSeek(xfecha,.t.))
      xvenc:= cierres->(atod({01,mes,ano}))
      cierres->(dbSetOrder(1))
   endif
   t_capital:= 0
   t_interes:= 0
   t_gastos:= 0
   t_punitorios:= 0
   t_sellados:= 0
   t_excesos:= 0
   t_ajustes:= 0
   t_acuenta:= 0
   imputarj->(dbSeek(str(titu,8),.f.))
   while imputarj->(!Eof() .and. titular==titu)
      if imputarj->(eval(bmoneda))
         ok:= .t.
         if imputarj->codint==1 .and. imputarj->venc>xvenc
            ok:= .f.
         endif
         if ok
            t_capital+= imputarj->capital
            t_interes+= imputarj->interes
            t_gastos+= imputarj->gastos
            t_punitorios+= imputarj->punitorios
            t_sellados+= imputarj->sellados
            t_excesos+= imputarj->excesos
            t_ajustes+= imputarj->ajustes
            t_acuenta+= imputarj->acuenta
         endif
      endif
      imputarj->(dbSkip())
   enddo

   if round(t_pago,2) <> 0 .or. round(t_acuenta,2) <> 0 .or. round(t_ajustes,2) <> 0

      totacuenta:= t_acuenta
      totajustes:= t_ajustes

      //primero imputo el monto acuenta
      ia_capital:= 0
      ia_interes:= 0
      ia_gastos:= 0
      ia_punitorios:= 0
      ia_sellados:= 0
      ia_excesos:= 0
      ia_acuenta:= 0
      if t_acuenta > 0
         While .t.
            if t_capital > 0
               if t_capital > t_acuenta
                  ia_capital += t_acuenta
                  t_capital -= t_acuenta
                  t_acuenta:= 0
                  exit
               else
                  ia_capital += t_capital
                  t_acuenta-= t_capital
                  t_capital:= 0
                  if t_acuenta <= 0
                     exit
                  endif
               endif
            endif

            if t_sellados > 0
               if t_sellados > t_acuenta
                  ia_sellados += t_acuenta
                  t_sellados -= t_acuenta
                  t_acuenta:= 0
                  exit
               else
                  ia_sellados += t_sellados
                  t_acuenta-= t_sellados
                  t_sellados:= 0
                  if t_acuenta <= 0
                     exit
                  endif
               endif
            endif

            if t_excesos > 0
               if t_excesos > t_acuenta
                  ia_excesos += t_acuenta
                  t_excesos -= t_acuenta
                  t_acuenta:= 0
                  exit
               else
                  ia_excesos += t_excesos
                  t_acuenta-= t_excesos
                  t_excesos:= 0
                  if t_acuenta <= 0
                     exit
                  endif
               endif
            endif

            if t_gastos > 0
               if t_gastos > t_acuenta
                  ia_gastos += t_acuenta
                  t_gastos -= t_acuenta
                  t_acuenta:= 0
                  exit
               else
                  ia_gastos += t_gastos
                  t_acuenta-= t_gastos
                  t_gastos:= 0
                  if t_acuenta <= 0
                     exit
                  endif
               endif
            endif

            if t_interes > 0
               if t_interes > t_acuenta
                  ia_interes += t_acuenta
                  t_interes -= t_acuenta
                  t_acuenta:= 0
                  exit
               else
                  ia_interes += t_interes
                  t_acuenta-= t_interes
                  t_interes:= 0
                  if t_acuenta <= 0
                     exit
                  endif
               endif
            endif

            if t_punitorios > 0
               if t_punitorios > t_acuenta
                  ia_punitorios += t_acuenta
                  t_punitorios -= t_acuenta
                  t_acuenta:= 0
                  exit
               else
                  ia_punitorios += t_punitorios
                  t_acuenta-= t_punitorios
                  t_punitorios:= 0
                  if t_acuenta <= 0
                     exit
                  endif
               endif
            endif
            exit
         enddo
      endif
      //imputo los ajustes
      ij_capital:= 0
      ij_interes:= 0
      ij_gastos:= 0
      ij_punitorios:= 0
      ij_sellados:= 0
      ij_excesos:= 0
      ij_ajustes:= 0
      ij_acuenta:= 0
      if t_ajustes > 0
         While .t.
            if t_capital > 0
               if t_capital > t_ajustes
                  ij_capital += t_ajustes
                  t_capital -= t_ajustes
                  t_ajustes:= 0
                  exit
               else
                  ij_capital += t_capital
                  t_ajustes-= t_capital
                  t_capital:= 0
                  if t_ajustes <= 0
                     exit
                  endif
               endif
            endif

            if t_sellados > 0
               if t_sellados > t_ajustes
                  ij_sellados += t_ajustes
                  t_sellados -= t_ajustes
                  t_ajustes:= 0
                  exit
               else
                  ij_sellados += t_sellados
                  t_ajustes-= t_sellados
                  t_sellados:= 0
                  if t_ajustes <= 0
                     exit
                  endif
               endif
            endif

            if t_excesos > 0
               if t_excesos > t_ajustes
                  ij_excesos += t_ajustes
                  t_excesos -= t_ajustes
                  t_ajustes:= 0
                  exit
               else
                  ij_esxcesos += t_excesos
                  t_ajustes-= t_excesos
                  t_excesos:= 0
                  if t_ajustes <= 0
                     exit
                  endif
               endif
            endif

            if t_gastos > 0
               if t_gastos > t_ajustes
                  ij_gastos += t_ajustes
                  t_gastos -= t_ajustes
                  t_ajustes:= 0
                  exit
               else
                  ij_gastos += t_gastos
                  t_ajustes-= t_gastos
                  t_gastos:= 0
                  if t_ajustes <= 0
                     exit
                  endif
               endif
            endif

            if t_interes > 0
               if t_interes > t_ajustes
                  ij_interes += t_ajustes
                  t_interes -= t_ajustes
                  t_ajustes:= 0
                  exit
               else
                  ij_interes += t_interes
                  t_ajustes-= t_interes
                  t_interes:= 0
                  if t_ajustes <= 0
                     exit
                  endif
               endif
            endif

            if t_punitorios > 0
               if t_punitorios > t_ajustes
                  ij_punitorios += t_ajustes
                  t_punitorios -= t_ajustes
                  t_ajustes:= 0
                  exit
               else
                  ij_punitorios += t_punitorios
                  t_ajustes-= t_punitorios
                  t_punitorios:= 0
                  if t_ajustes <= 0
                     exit
                  endif
               endif
            endif
            exit
         enddo
      endif

      //ahora imputo el monto de pago
      ip_capital:= 0
      ip_interes:= 0
      ip_gastos:= 0
      ip_punitorios:= 0
      ip_sellados:= 0
      ip_excesos:= 0
      ip_acuenta:= 0
      if t_pago > 0
         While .t.
            if t_capital > 0
               if t_capital > t_pago
                  ip_capital += t_pago
                  t_capital -= t_pago
                  t_pago:= 0
                  exit
               else
                  ip_capital += t_capital
                  t_pago-= t_capital
                  t_capital:= 0
                  if t_pago <= 0
                     exit
                  endif
               endif
            endif

            if t_sellados > 0
               if t_sellados > t_pago
                  ip_sellados += t_pago
                  t_sellados -= t_pago
                  t_pago:= 0
                  exit
               else
                  ip_sellados += t_sellados
                  t_pago-= t_sellados
                  t_sellados:= 0
                  if t_pago <= 0
                     exit
                  endif
               endif
            endif

            if t_excesos > 0
               if t_excesos > t_pago
                  ip_excesos += t_pago
                  t_excesos -= t_pago
                  t_pago:= 0
                  exit
               else
                  ip_excesos += t_excesos
                  t_pago-= t_excesos
                  t_excesos:= 0
                  if t_pago <= 0
                     exit
                  endif
               endif
            endif

            if t_gastos > 0
               if t_gastos > t_pago
                  ip_gastos += t_pago
                  t_gastos -= t_pago
                  t_pago:= 0
                  exit
               else
                  ip_gastos += t_gastos
                  t_pago-= t_gastos
                  t_gastos:= 0
                  if t_pago <= 0
                     exit
                  endif
               endif
            endif

            if t_interes > 0
               if t_interes > t_pago
                  ip_interes += t_pago
                  t_interes -= t_pago
                  t_pago:= 0
                  exit
               else
                  ip_interes += t_interes
                  t_pago-= t_interes
                  t_interes:= 0
                  if t_pago <= 0
                     exit
                  endif
               endif
            endif

            if t_punitorios > 0
               if t_punitorios > t_pago
                  ip_punitorios += t_pago
                  t_punitorios -= t_pago
                  t_pago:= 0
                  exit
               else
                  ip_punitorios += t_punitorios
                  t_pago-= t_punitorios
                  t_punitorios:= 0
                  if t_pago <= 0
                     exit
                  endif
               endif
            endif
            exit
         enddo
      endif

      //correccion para imputacion de ajustes a favor del cliente
      if round(t_pago+t_acuenta,2) > 0 .and. round(t_ajustes,2) < 0
         xaju:= -round(t_ajustes,2)
         if xaju >= round(t_pago+t_acuenta,2)
            t_ajustes += t_pago+t_acuenta
            t_pago:= 0
            t_acuenta:= 0
         else
            if xaju >= round(t_acuenta,2)
               t_ajustes += t_acuenta
               xaju -= t_acuenta
               t_acuenta:= 0
            else
               t_acuenta -= xaju
               t_ajustes += xaju
               xaju:= 0
            endif
            if xaju >= round(t_pago,2)
               t_ajustes += t_pago
               xaju -= t_pago
               t_pago:= 0
            else
               t_pago -= xaju
               t_ajustes += xaju
               xaju:= 0
            endif
         endif
      endif
      //agrego la imputacion

      if !((ij_capital+ia_capital+ip_capital)==0 .and. (ij_interes+ia_interes+ip_interes)==0 .and. (ij_gastos+ia_gastos+ip_gastos)==0 .and. (ij_punitorios+ia_punitorios+ip_punitorios)==0 .and. (ij_sellados+ia_sellados+ip_sellados)==0 .and. (ij_excesos+ia_excesos+ip_excesos)==0 .and. (-totacuenta + (t_pago+t_acuenta))==0 .and. (-totajustes + (t_ajustes))==0)
         imputarj->(ndbappend())
         imputarj->titular := titu
         imputarj->ntarj := xntarj
         imputarj->codint:= 2
         imputarj->fecha:= xfecha
         imputarj->recibo:= xrec
         imputarj->liq:= xliq
         imputarj->cupon:= xcup
         imputarj->venc:= xfecha
         imputarj->capital:= -(ij_capital+ia_capital+ip_capital)
         imputarj->interes:= -(ij_interes+ia_interes+ip_interes)
         imputarj->gastos:= -(ij_gastos+ia_gastos+ip_gastos)
         imputarj->punitorios:= -(ij_punitorios+ia_punitorios+ip_punitorios)
         imputarj->sellados:= -(ij_sellados+ia_sellados+ip_sellados)
         imputarj->excesos:= -(ij_excesos+ia_excesos+ip_excesos)
         imputarj->acuenta:= -totacuenta + (t_pago+t_acuenta)
         imputarj->ajustes:= -totajustes + (t_ajustes)
         imputarj->Leg := xleg
         imputarj->abogado := xAbo
         imputarj->moneda  := xmoneda
         imputarj->(ndbunlock())
         imputarj->(dbcommit())
      endif
   endif

Return

Function valiuser(dComercio)
if Str(dComercio,5)$"^  100^  101^  103^  106^   99^   98^ 3000^ 3001^"
   if !Autorizado({"SUPER","SUPLENTE"})
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      return .f.
   endif
endif
return .t.

Function saylimites(lm,lt,retefe,retze)
nRecu(21,5,24,75)
@ 22,6 Say "Disponible Mensual: "+str(lm,15,2) Color nGetColor(6)
@ 23,6 Say "  Disponible Total: "+str(lt,15,2) Color nGetColor(6)
@ 22,46 Say "Ret.Efectivo: "+str(retefe,15,2) Color nGetColor(6)
@ 23,46 Say "      Ret.ZE: "+str(retze,15,2) Color nGetColor(6)
return

Procedure Cupones()
Local SCR:= SaveScreen()
Local DNAUTOR:= 0,DFECMOV:= myDate(),DNROCUPON:= 0,;
      DIMPORTE:= 0,DIMPCUOTA:= 0,DCUOTAS:= 0,DDNI:= DTITULAR:=0,DNTARJ:= SPACE(19),;
      DCOMERCIO:= 0,XX,DFECPRES:= myDate(),DFECPAGO:= myDate(),DCOMISION:= 0,I,;
      dFecCorte:= ctod(''),dFecCierre2:= ctod('')
Local xplanesp:= .f.
Local auxplan:= ""
Local autoplan:= ""
local lm
local lt
local retefe
local retze
if !n_Login()
   Return
endif
if !Autorizado("FACTURACION")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
lm:= lt:= retefe:= retze:= 0
xPer:= GetCAct()
if Empty(xPer)
   Error("No esta cargado el archivo de cierres")
   Return
endif
dFecVto:= cierres->fecVenc
xPer:= GetCAnt()
if Empty(xPer)
   Error("No esta cargado el archivo de cierres")
   Return
endif
dFecCorte:= cierres->feccierre
if dFecPres<=dFecCorte
   error("PERIODO CERRADO",;
         "NO SE PUEDE CARGAR EL CUPON")
   Return
endif
auxFecCorte:= dFecCorte
auxFecVto:= dFecVto
While .t.
   dbunlockAll()
   dbCommitAll()
   xplanesp:= .f.
   auxplan:= ""
   autoplan:= ""
   dFecCorte:= auxFecCorte
   dFecVto:= auxFecVto
   Cvend:= space(20)
   csucur:= 0
   DNAUTOR:= 0
   DNROCUPON:= 0
   DIMPORTE:= 0
   DIMPCUOTA:= 0
   DCUOTAS:= 0
   DDNI:= DTITULAR:=0
   DNTARJ:= SPACE(19)
   DCOMERCIO:= 0
   DCOMISION:= 0
   DPLAN:= "   "
   DIMPOAPAGAR:= 0
   DMONEDA:= "P"
   autoseven:= file('autoseven')
   _cuotamax:= 0

   aOfertas:= {}
   xdni:= 0
   ximpbase:= 0
   clubpref:= .f.
   x150:= 0
   nRecu(4,5,20,75)
   Say(n_WhoAmi(),5,7)
   @ 5, 6 Say "AUTORIZACION...:" Color nGetColor(6) Get DNAUTOR   Picture "9999999999" valid valiAutoCup(dNAutor,@DCOMERCIO,@DFECMOV,@DNTarj,@DImporte,@DCuotas,@dDni,@DPlan,@Dmoneda,@csucur,@cvend,@clubpref,@autoplan,@ximpbase,@x150)
   @ 6, 6 Say "COMERCIO.......:" Color nGetColor(6) Get DCOMERCIO Picture "99999" when {|| xxx:= empty(dNAutor),comercio->(dbSetOrder(1)),comercio->(dbSeek(dcomercio,.f.)),if(!xxx,Say(COMERCIO->NOMBRE,06,35),nil),xxx} valid {|| xx:= ayuComercios(@DCOMERCIO) .and. valiUser(dComercio),Say(COMERCIO->NOMBRE,06,35),Ofertas(dcomercio,@dImporte,@aOfertas,@xx),xx}
   @ 7, 6 Say "SUCURSAL.......:" Color nGetColor(6) Get CSUCUR  Picture "99999"      valid vercsuc(dcomercio,@csucur,7,35)
   @ 8, 6 Say "PLAN FINANC....:" Color nGetColor(6) Get DPLAN     Picture "@!" valid (Empty(DPLAN) .or. (ayuPlanTarj(DPLAN) .and. if(clubpref,.t.,!dplan$"^ZD ^"))) .and. dplan<>"PRO" when x150==0
   @ 9, 6 Say "CUPON..........:" Color nGetColor(6) Get DNROCUPON Picture "9999999" valid {|| xx:= DNROCUPON>0 .and. !cupones->(cmpreturn(dNroCupon,,2,.f.)), if(!xx,if(dnrocupon>0,Error("CUPON YA REGISTRADO","VERIFIQUE!!!"),Error("DEBE INGREAR NUMERO DE CUPON")),nil) ,xx }
   @10, 6 Say "FECHA COMPRA...:" Color nGetColor(6) Get DFECMOV   when empty(dnautor) valid DFECMOV>=myDate()-30 // no se pueden cargar cupones con mas de treinta dias
   @11, 6 Say "DNI............:" Color nGetColor(6) Get dDNI      Picture "99999999" valid {|| xx:= (if(empty(dnautor),.t.,auto_cup->codigo==dDni)) .and. ayuTarj(@dDNI,@DNTarj,,@lm,@lt,@retefe,@retze),saylimites(lm,lt,retefe,retze), If(xx,Say(mae_cli->nombre,10,35),Say(space(50),10,35)),If(xx,Say(tarjetas->ntarj,11,35),Say(space(50),11,35)) ,xx:= if(xx,ctrlbole(),xx) ,cupCP(tarjetas->titular,@clubpref,@dplan,dcomercio,.f.), rCtrlDNI(tarjetas->dni,,.f.) ,xx .and. verfirma(tarjetas->dni)}
//   @11, 6 Say "DNI............:" Color nGetColor(6) Get dDNI      Picture "99999999" valid {|| xx:= (if(empty(dnautor),.t.,auto_cup->codigo==dDni)) .and. ayuTarj(@dDNI,@DNTarj,,@lm,@lt,@retefe,@retze), If(xx,Say(mae_cli->nombre,10,35),Say(space(50),10,35)),If(xx,Say(tarjetas->ntarj,11,35),Say(space(50),11,35)) ,xx:= if(xx,ctrlbole(),xx) ,cupCP(tarjetas->titular,@clubpref,@dplan,dcomercio,.f.),xx .and. verfirma(tarjetas->dni)}
   @12, 6 Say "IMPORTE .......:" Color nGetColor(6) Get DIMPORTE  Picture "9999999.99" valid {|| dimporte:= round(dimporte,2), vl(dimporte,dnautor,dcomercio,lm,lt,retefe,dfeccorte,retze,dplan,@_cuotamax)} when !(dcomercio==99 .or. x150<>0)
   @12,45 Say "BASE:" Color nGetColor(6) Get ximpbase Picture "9999999.99" when .f.
   @13, 6 Say "CUOTAS.........:" Color nGetColor(6) Get DCUOTAS   Picture "99" valid DCUOTAS>0 .AND. if(empty(dplan),ptgral(DCOMERCIO,DCUOTAS,@xplanesp,@auxplan,autoplan),c_tarj->(cmpreturn(dplan+Str(dcuotas,2),,1,.f.))) .and. if(empty(dnautor),.t.,dcuotas==auto_cup->cuotas) .and. if(_cuotamax==0,.t.,dcuotas<=_cuotamax) when x150==0
   @14, 6 Say "[P]ESOS/[D]OLAR:" Color nGetColor(6) Get DMONEDA   Picture "!" valid DMONEDA$"PD" when empty(dplan)
   @15, 6 Say "CIERRE.........:" Color nGetColor(6) Get dFecCorte when .f.
   @16, 6 Say "VENDEDOR.......:" Color nGetColor(6) Get CVEND
   Read
   if lastkey()==27
      exit
   endif
   xdeta1:= space(50)
   xdeta2:= space(50)
   xdeta3:= space(50)
   if dplan=="MAR"
      @ 18,6 Say "DETALLE:" get xdeta1 valid !empty(xdeta1) Picture "@!"
      @ 19,6 Say "        " get xdeta2                      Picture "@!"
      @ 20,6 Say "        " get xdeta3                      Picture "@!"
      read
      if lastkey()==27
         loop
      endif
   endif
   if empty(dnautor)
      ximpbase:= dimporte
   endif
   ximpoaux:= ximpbase
   if empty(dplan)
      @17, 6 Say "CODIGO PLAN....: "+AUXPLAN
   else
      p_tarj->(cmpreturn(dplan,,1,.f.))
      dMoneda:= p_tarj->moneda
      if empty(dMoneda)
         dMoneda:= "P"
      endif
   endif
   xlegal:= .f.
   if en_ajt(tarjetas->titular,,tarjetas->ntarj)
      if !str(caj_tarj->abogado,1)$"045"
         Error("Tarjeta en legales","Imposible cargar")
         loop
      else
         Error("Tarjeta en extrajud","cargar con clave de supervisor")
      endif
      if !autorizado("EXTRASUP")
         Loop
      endif
      xlegal:= .t.
   endif
   xsen:= .f.
   if !Str(dComercio,5)$"^  101^  100^  103^  106^   99^   98^ 3000^ 3001^"
      if Rangos(dFecPres,Param->FCEsp1,Param->FCEsp2)
         dFecCorte:= Param->FCEsp3
         dFecVto:= Param->FCEsp4
         @13, 6 Say "CIERRE.........:" Color nGetColor(6) Get dFecCorte when .f.
         Clear Gets
         xsen:= .t.
      EndIf
   EndIf
   dPorAnt:= 0
   dImpAnt:= 0
   if dComercio==98 .or. dComercio==100 .or. dComercio==101 .or. dComercio==103 .or. dComercio==106
      if dComercio==103
         //que tenga gastos de resumen
         if gtores->(dbSeek(str(tarjetas->titular,8),.f.,.t.))
            Error("Esta cuenta no puede trabajar","con DEBITOS SIN INTERES")
            Loop
         endif
         cup103:= 0
         //que no sume mas de 130 en el mes sobre el monto total del cupon
         cupones->(dbSetOrder(1))
         cupones->(dbSeek(str(tarjetas->titular),.f.))
         while cupones->(!eof() .and. titular==tarjetas->titular)
            if cupones->comercio==dComercio
               if cupones->DIACORTE == dFecCorte
                  cup103+= cupones->total
               endif
            endif
            cupones->(dbSkip())
         enddo
	 
         if cup103+dImporte>comercio->topemens //antes 130
            Error("El monto maximo mensual para operar","con debitos sin interes","Es de $"+strtran(alltrim(str(comercio->topemens)),".00","")+". tiene disponible hasta: $"+str(comercio->topemens-cup103,10,2))
            Loop
         endif
         if cup103+dImporte>200 .and. dcuotas>3 //200
            Error("El monto maximo mensual para operar","con debitos sin interes mayor a 3 cuotas","Es de $"+strtran(alltrim(str(200)),".00","")+". tiene disponible hasta: $"+str(max(200-cup103,0),10,2))
            Loop
         endif
      endif
      //Es un debito de clientes
      //Cargar detalle
      aDetaDeb:= nil
      dPorAnt:= 0
      dImpAnt:= 0
      aDetaDeb:= DetalleDebito(dNroCupon,dImporte,dComercio,@dPorAnt)
      if aDetaDeb==nil
         Loop
      endif
      dImpAnt:= Round(dImporte*(dPorAnt/100),2)
   else
      aDetaDeb:= {}
   endif
   if (dcomercio==3000 .and. !empty(dplan))
      //control de descuentos de recibos
      sdni:= tarjetas->titular
      aRtaDescu:= {}
      aDescu:= {}
      aRDesc:= {}
      totadesc:= 0
      reccob:= "^"
      impupago->(dbSetOrder(1))
      Mae_Cred->(dbSetOrder(1))
      Mae_cred->(dbSeek(sdni,.f.))
      While Mae_cred->(!Eof() .and. codsolic==sdni)
         impupago->(dbSeek(mae_cred->(codop+str(nrocred)),.f.))
         while impupago->(!Eof() .and. codop==mae_cred->codop .and. nrocred==mae_cred->nrocred)
            if impupago->fecha==myDate() .and. !empty(impupago->Recibo)
               if !"^"+AllTrim(impupago->Recibo)+"^"$reccob
                  reccob+= AllTrim(impupago->Recibo)+"^"
               endif
               totadesc+= impupago->(capital+interes+gastosrec+punitorios-descuentos)
               xpos:= aScan(aDescu,{|x| x[1]==alltrim(impupago->Recibo)})
               if xpos==0
                  aAdd(aDescu,{alltrim(impupago->Recibo),0})
                  aAdd(aRDesc,alltrim(impupago->Recibo))
                  xpos:= len(aDescu)
               endif
               aDescu[xpos,2]+= impupago->(capital+interes+gastosrec+punitorios-descuentos)
            endif
            impupago->(dbSkip())
         enddo
         mae_cred->(dbSkip())
      enddo
      cta_tarj->(dbSetOrder(1))
      cta_Tarj->(dbSeek(str(sdni,8)+dtos(myDate()),.f.))
      while cta_Tarj->(!Eof() .and. titular==sdni .and. fecmov==myDate())
         if !Empty(cta_tarj->nroRec)
            if !"^"+AllTrim(cta_tarj->nroRec)+"^"$reccob
               reccob+= AllTrim(cta_tarj->nroRec)+"^"
            endif
            xpos:= aScan(aDescu,{|x| x[1]==alltrim(cta_tarj->nroRec)})
            if xpos==0
               aAdd(aDescu,{alltrim(cta_tarj->nroRec),0})
               aAdd(aRDesc,alltrim(cta_tarj->nroRec))
               xpos:= len(aDescu)
            endif
            do case
            case cta_tarj->codint==2
                 aDescu[xpos,2]+= cta_tarj->haber
                 totadesc+= cta_tarj->haber
            case cta_tarj->codint==10
                 aDescu[xpos,2]+= cta_tarj->haber
                 totadesc+= cta_tarj->haber
            endcase
         endif
         cta_tarj->(dbSkip())
      enddo
      aj_tarj->(dbSetOrder(1))
      aj_Tarj->(dbSeek(str(sdni,8)+dtos(myDate()),.f.))
      while aj_Tarj->(!Eof() .and. titular==sdni .and. fecmov==myDate())
         if !Empty(aj_tarj->Recibo)
            if !"^"+AllTrim(__B3+AllTrim(Str(aj_tarj->Recibo)))+"^"$reccob
               reccob+= AllTrim(__B3+AllTrim(Str(aj_tarj->Recibo)))+"^"
            endif
            xpos:= aScan(aDescu,{|x| x[1]==alltrim(__B3+AllTrim(Str(aj_tarj->Recibo)))})
            if xpos==0
               aAdd(aDescu,{alltrim(__B3+AllTrim(Str(aj_tarj->Recibo))),0})
               aAdd(aRDesc,alltrim(__B3+AllTrim(Str(aj_tarj->Recibo))))
               xpos:= len(aDescu)
            endif
            if aj_Tarj->codint==2
               aDescu[xpos,2]+= aj_tarj->haber
               totadesc+= aj_tarj->haber
            endif
         endif
         aj_tarj->(dbSkip())
      enddo
      reccob:= strTran(substr(reccob,2,len(reccob)-2),"^",", ")
      if len(aDescu)>0
         //ver si tomo los recibos como descuentos
         for xpos:= 1 to len(aRDesc)
            aRDesc[xpos]:= padr(aRDesc[xpos],15)
         endfor
         plscr:= SaveScreen()
         @ 1,48 Say "ÚÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ¿"
         @ 2,48 Say "³Recibos a Descontar ³"
         @ 3,48 Say "³ Tildar con enter   ³"
         @ 4,48 Say "³los que correspondan³"
         @ 5,48 Say "ÀÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÙ"
         aRtaDescu:= nPickLst(aRDesc,7,50)
         Restore Screen From plscr
      endif
      if len(aRtaDescu)==0
         reccob:= ""
         totadesc:= 0
         ptotadesc:= 0
         dtotadesc:= 0
         btotadesc:= 0
      else
         totadesc:= 0
         ptotadesc:= 0
         dtotadesc:= 0
         btotadesc:= 0
         reccob:= ""
         For xpos:= 1 to len(aRtaDescu)
            reccob+= aDescu[aRtaDescu[xpos],1]+", "
            aMon:= GetMoneda(padr(aDescu[aRtaDescu[xpos],1],14),myDate()) //{benpun,tp,td,fpp,fpd,fpb}
            totadesc+= aMon[4]+aMon[5]+aMon[6]+aMon[9] //aDescu[aRtaDescu[xpos],2]
            ptotadesc+= aMon[4]
            dtotadesc+= aMon[5]
            btotadesc+= aMon[6]+aMon[9]
         endfor
         reccob:= left(reccob,len(reccob)-2)
      endif
      //fin del control
      //poner en cheque el monto del pago o en bonos
      xpagado:= 0
      xpagadop:= 0
      xpagadob:= 0
      xbanco:= space(10)
      numcheq:= space(10)
      if round(ximpoaux-ptotadesc,2)>0 .or. round(ximpoaux-btotadesc,2)>0
         xpagado:= ximpoaux-ptotadesc
         //cargar cheque
         plscr:= SaveScreen()
         While .t.
            nRecu(5,5,9,50)
            if dplan=="MAR"
               numcheq:= "EFE       "
            else
               numcheq:= "EFE       "
               /*
               @ 6,6 Say "Cheque N§:" Get numcheq Picture "@!" valid empty(numcheq) .or. ("^"+alltrim(numcheq)+"^"$"^BONOS^EFE^") .or. !mae_bank->(dbSeek(numcheq,.f.))
               @ 7,6 Say "BANCO..:" get xbanco Picture "@!" valid ayuBancos(@xbanco) when !empty(numcheq) .and. !("^"+alltrim(numcheq)+"^"$"^BONOS^EFE^")
               @ 8,6 Say "Importe del cheque: "+str(ximpoaux-ptotadesc,10,2)+" En Bonos: "+str(ximpoaux-btotadesc,10,2)
               Read
               if lastkey()==27
                  Restore Screen From Scr
                  Return
               endif
               */
            endif
            IF AllTrim(numcheq)="BONOS"
               xpagado:= ximpoaux-btotadesc
            endif
            IF empty(numcheq)
               xpagadob:= -btotadesc
               xpagadop:= ximpoaux-ptotadesc
            endif
            /*if empty(numcheq)
               if !n_Login()
                  Loop
               endif
               if !(Autorizado("SUPER") .or. Autorizado("SUPLENTE"))
                  Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
                  Loop
               endif
            endif*/
            exit
         enddo
         Restore Screen From plscr
      endif
   endif
   lajustar:= .f.   
   if defunc->(dbseek(tarjetas->titular,.f.))
      Error("Titular fallecido","Fallecio el "+dtoc(defunc->fallecio),segvida->obs)
      lajustar:= defunc->pagado=="S"
   endif
   
   dmontobase:= 0
   if Confirm("CONFIRMA CUPON?",{"SI","NO"})==1
      ok:= .t.
      xformapago:= ""
      xctabanc:= ""
      DFECPAGO:= GetFecPago(DFECPRES,DCUOTAS,DCOMERCIO,DPLAN,AUXPLAN,@XFORMAPAGO,@XCTABANC)
      do case
      case !empty(dplan)
         if c_tarj->(cmpreturn(dplan+str(dcuotas,2),,1,.f.))
            //si dImporte es igual al monto que vino de la autorizacion
            //entonces hay que recalcular el coeficiente para que de un monto
            //base igual que la autorizacion
            if !empty(dnautor)
               if (Round(dImporte,2) == Round(auto_cup->Total,2))
                  dImpoAPagar:= ximpbase
                  dComision := (dImporte/dImpoAPagar)-1
               else
                  dComision:= c_tarj->coef
                  dImpoAPagar:= round(dImporte/(1+c_tarj->coef),2)
               endif
            else
               dComision:= c_tarj->coef
               dImpoAPagar:= dImporte
               dImporte:= round(dImporte*(1+c_tarj->coef),2)
               dImporte:= round(round(dImporte/dcuotas,2)*dCuotas,2)
               dComision := (dImporte/dImpoAPagar)-1
            endif
            Error("Importe de la venta es de:"+str(dImpoAPagar,10,2),"Informe estos datos al comercio")
         else
            ok:= .f.
         endif
      case dcomercio == 106 .or. dcomercio == 103
         dImpAnt:= 0
         dfecpago:= myDate()
         xdias:= dFecVto-diahabil(myDate(),-1)+1
         DCOMISION:=planTarj->COMISION/30*xdias
         DIMPORTE := DIMPORTE*(1+(DCOMISION/100))
         Error("EL IMPORTE DEL CUPON ES DE:"+Str(dimporte,10,2))
         if Confirm("Continuar",{"Si","No"})!=1
            Loop
         endif
      case dcomercio==101 .or. dcomercio==98
         dfecpago:= myDate()
         auxImp:= dImporte
         DCOMISION:=planTarj->COMISION
         DIMPORTE := DIMPORTE*(1+(DCOMISION/100))
         dImpAnt:= Round(dImporte*(dPorAnt/100),2)
         auxImp:= auxImp-dImpAnt
         dImporte:= dImporte-dImpAnt
         //CAMBIO COMISION
         dComision := Round(((dImporte/auxImp)-1)*100,2)
         Error("EL IMPORTE DEL CUPON ES DE:"+Str(dimporte,10,2),"ANTICIPO DE:"+Str(dImpAnt,10,2))
         if Confirm("Continuar",{"Si","No"})!=1
            Loop
         endif
         if dImpAnt>0
            xrecendolar:= .t.
            aFP:= FormaPago(dImpAnt,0,.f.,.f.,.f.,0,.f.,,,1)
            if empty(aFP)
               Loop
            endif
         endif
      case dcomercio == 100 .or. dcomercio==99
         dImpAnt:= 0
         dfecpago:= myDate()
         DCOMISION:=planTarj->COMISION
         DIMPORTE := DIMPORTE*(1+(DCOMISION/100))
         Error("EL IMPORTE DEL CUPON ES DE:"+Str(dimporte,10,2))
         if Confirm("Continuar",{"Si","No"})!=1
            Loop
         endif
      otherwise
         if DMONEDA=="P"
            if xplanesp
               DCOMISION:= planTarj->COMISION
               DMONTOBASE:= round(dImporte/(1+plantarj->pcoef),2)
            else
               DCOMISION:= plangral->COMISION
               DMONTOBASE:= round(dImporte/(1+plangral->pcoef),2)
            endif
         else
            if xplanesp
               DCOMISION:= planTarj->COMISIOND
               DMONTOBASE:= round(dImporte/(1+plantarj->dcoef),2)
            else
               DCOMISION:= plangral->COMISIOND
               DMONTOBASE:= round(dImporte/(1+plangral->dcoef),2)
            endif
         endif
      endcase
      DIMPCUOTA:=Round(dImporte/dCuotas,2)
      dMes:= month(dFecCorte)+1
      dAno:= year(dFecCorte)
      if dMes>12
         dMes:=dMes-12
         dAno++
      endif
      if myDate()>dFecCorte .or. xsen
         dMes++
         if dMes>12
            dMes:=1
            dAno++
         endif
      endif
      // Controlar el dia de pago
      if empty(dFecPago)
         ok:= .f.
      else
         if year(dFecPago)>year(myDate())+1
            ok:= .f.
         else
            if dFecPago<myDate()
               ok:= .f.
            endif
         endif
      endif
      if ok
         Start_TTS()
         if !empty(dplan)
            xCapital:= (dimporte/(1+dcomision))
            xInteres:= dImporte-xCapital
         else
            if "^"+alltrim(str(dcomercio))+"^"$"^98^99^100^101^103^106^"
               xCapital:= (dimporte/(1+(dcomision/100)))
               xInteres:= dImporte-xCapital
            else
               xCapital:= dmontobase
               xInteres:= dImporte-xCapital
            endif
         endif
         raux:= round(round(dImporte,2)-round(dimpcuota*dCuotas,2),2)
         xaux:= xCapital
         if dComercio<>98
            For I:= 1 To dCuotas
               cup_Item->(ndbAppend())
               replace cup_Item->USERID   with n_UserId()
               replace cup_Item->NROCUPON with dNroCupon
               replace cup_Item->MES      with dMes
               replace cup_Item->ANO      with dAno
               replace cup_Item->CUOTA    with I
               replace cup_Item->MONEDA   with dMoneda
               replace cup_Item->TITULAR  with tarjetas->titular
               //imputacion de cuotas de cupones
               imputarj->(ndbappend())
               imputarj->titular := tarjetas->titular
               imputarj->ntarj := tarjetas->ntarj
               imputarj->moneda := dmoneda
               imputarj->codint:= 1
               imputarj->fecha:= dfecpres
               imputarj->cupon:= dnrocupon
               imputarj->venc:= atod({01,dmes,dano})
               //ver el devengamiento
               auxcta:= dImpcuota
               if i==1
                  auxcta+= raux
               endif
               if (!empty(dplan) .or. "^"+alltrim(str(dcomercio))+"^"$"^98^99^100^101^103^106^") .or. (dmontobase>0 .and. dmontobase<dimporte)
                  //ver aca
                  if xaux>=auxcta
                     CapCuo:= auxcta
                  else
                     CapCuo:= xAux
                  endif
                  Int:= auxcta-CapCuo
                  xAux-= CapCuo
               else
                  CapCuo:=Round(xCapital/dcuotas,2)
                  Int:=(auxcta-CapCuo)
               endif
               imputarj->capital:= Capcuo
               imputarj->interes:= Int
               imputarj->(ndbunlock())
               imputarj->(dbCommit())
               cup_Item->(ndbunlock())
               cup_Item->(dbCommit())
               dMes++
               if dMes>12
                  dMes:=1
                  dAno++
               endif
            endFor
            cta_Tarj->(ndbAppend())
            replace cta_Tarj->USERID  with n_UserId()
            replace cta_Tarj->TITULAR with tarjetas->titular
            replace cta_Tarj->DNI     with tarjetas->dni
            replace cta_Tarj->NTARJ   with dNTarj
            replace cta_Tarj->FECALT  with myDate()
            replace cta_Tarj->FECMOV  with myDate()
            replace cta_Tarj->CODINT  with 1
            replace cta_Tarj->DEBE    with dImporte //(DIMPCUOTA*DCUOTAS)
            replace cta_Tarj->HABER   with 0
            replace cta_Tarj->CUPON   with dNroCupon
            replace cta_tarj->MONEDA  with DMONEDA
            cta_Tarj->(ndbunlock())
            cta_Tarj->(dbCommit())
         endif
         For i:= 1 to len(aDetaDeb)
            DetaDeb->(ndbAppend())
            DetaDeb->NroCupon := DNROCUPON
            DetaDeb->Detalle  := aDetaDeb[i,1]
            DetaDeb->Importe  := aDetaDeb[i,2]
            DetaDeb->(ndbunlock())
            DetaDeb->(dbCommit())
         EndFor
         cupones->(ndbAppend())
         replace cupones->USERID   with n_UserId()
         replace cupones->NAUTOR   with DNAUTOR
         replace cupones->FECMOV   with DFECMOV
         replace cupones->FECALT   with myDate()
         replace cupones->NROCUPON with DNROCUPON
         replace cupones->IMPCUOTA with DIMPCUOTA
         replace cupones->CUOTAS   with DCUOTAS
         replace cupones->TOTAL    with DIMPORTE
         replace cupones->REDONDEO with raux
         replace cupones->ANTICIPO with dImpAnt
         replace cupones->DNI      with TARJETAS->DNI
         replace cupones->TITULAR  with TARJETAS->TITULAR
         replace cupones->NTARJ    with DNTARJ
         replace cupones->COMERCIO with DCOMERCIO
         replace cupones->FECPRES  with DFECPRES
         replace cupones->FECPAGO  with DFECPAGO
         replace cupones->COMISION with DCOMISION
         replace cupones->DIACORTE with dFecCorte
         replace cupones->PLAN     with DPLAN
         replace cupones->MONEDA   with DMONEDA
         replace cupones->MONTOBASE with DMONTOBASE
         replace cupones->sucursal with csucur
         replace cupones->vendedor with cvend
         replace cupones->tipoplan with auxplan
         replace cupones->formapago with xformapago
         replace cupones->ctabanc with xctabanc
         replace cupones->obs1 with xdeta1
         replace cupones->obs2 with xdeta2
         replace cupones->obs3 with xdeta3
         if (!empty(cupones->plan) .or. "^"+alltrim(str(cupones->comercio))+"^"$"^98^99^100^101^103^106^") .or. (cupones->montobase>0 .and. cupones->montobase<cupones->total)
            cupones->coddev:= 1
         endif
         if (dcomercio==3000 .and. !empty(dplan))
            replace cupones->descontar  with totadesc
            replace cupones->pdescontar with ptotadesc
            replace cupones->ddescontar with dtotadesc
            replace cupones->bdescontar with btotadesc
            replace cupones->recibos    with reccob
            cupones->cheque:= numcheq
            cupones->bco:= xbanco
            if !empty(numcheq)
               if !("^"+alltrim(numcheq)+"^"$"^BONOS^EFE^")
                  mae_bank->(ndbAppend())
                  mae_bank->NROCTABAN       := xbanco
                  mae_bank->NROCHEQUE       := numcheq
                  mae_bank->VTOCHEQUE       := myDate()
                  mae_bank->FECEMISION      := myDate()
                  mae_bank->IMPORTECHE      := xpagado
                  mae_bank->FIRMA           := "CUP."+alltrim(str(cupones->nrocupon))
                  ctaban->(ndbAppend())
                  ctaban->detalle := "CUP."+alltrim(str(cupones->nrocupon))
                  ctaban->ctabanc := xbanco
                  ctaban->fecemis := myDate()
                  ctaban->fecacre := myDate()
                  ctaban->codmov  := "CHQ"
                  ctaban->compid  := numcheq
                  ctaban->haber   := xpagado
                  xnota:= "CH:"+mae_bank->nrocheque+" CUP."+alltrim(str(cupones->nrocupon))
                  nInterno:= asiMovBco(xnota,ctaban->ctabanc,myDate(),ctaban->debe,ctaban->haber,0,ctaban->fecacre,.f.)
                  CtaBan->NroInt := nInterno
               else
                  if alltrim(numcheq)=="BONOS"
                     auxbono:= xpagado
                     xterm:= val(right(str(auxbono,10,2),4))
                     if auxbono>0
                        do case
                        case xterm<1
                           auxbono:= val(left(str(auxbono,10,2),6)+"0.00")
                        case xterm>=1 .and. xterm<2
                           auxbono:= val(left(str(auxbono,10,2),6)+"0.00")+1
                        case xterm>=2 .and. xterm<3
                           auxbono:= val(left(str(auxbono,10,2),6)+"0.00")+2
                        case xterm>=3 .and. xterm<4
                           auxbono:= val(left(str(auxbono,10,2),6)+"0.00")+3
                        case xterm>=4 .and. xterm<5
                           auxbono:= val(left(str(auxbono,10,2),6)+"0.00")+4
                        case xterm>=5 .and. xterm<6
                           auxbono:= val(left(str(auxbono,10,2),6)+"0.00")+5
                        case xterm>=6 .and. xterm<7
                           auxbono:= val(left(str(auxbono,10,2),6)+"0.00")+6
                        case xterm>=7 .and. xterm<8
                           auxbono:= val(left(str(auxbono,10,2),6)+"0.00")+7
                        case xterm>=8 .and. xterm<9
                           auxbono:= val(left(str(auxbono,10,2),6)+"0.00")+8
                        case xterm>=9
                           auxbono:= val(left(str(auxbono,10,2),6)+"0.00")+9
                        endcase
                     else
                        do case
                        case xterm<1
                           auxbono:= val(left(str(auxbono,10,2),6)+"0.00")
                        case xterm>=1 .and. xterm<2
                           auxbono:= val(left(str(auxbono,10,2),6)+"0.00")-1
                        case xterm>=2 .and. xterm<3
                           auxbono:= val(left(str(auxbono,10,2),6)+"0.00")-2
                        case xterm>=3 .and. xterm<4
                           auxbono:= val(left(str(auxbono,10,2),6)+"0.00")-3
                        case xterm>=4 .and. xterm<5
                           auxbono:= val(left(str(auxbono,10,2),6)+"0.00")-4
                        case xterm>=5 .and. xterm<6
                           auxbono:= val(left(str(auxbono,10,2),6)+"0.00")-5
                        case xterm>=6 .and. xterm<7
                           auxbono:= val(left(str(auxbono,10,2),6)+"0.00")-6
                        case xterm>=7 .and. xterm<8
                           auxbono:= val(left(str(auxbono,10,2),6)+"0.00")-7
                        case xterm>=8 .and. xterm<9
                           auxbono:= val(left(str(auxbono,10,2),6)+"0.00")-8
                        case xterm>=9
                           auxbono:= val(left(str(auxbono,10,2),6)+"0.00")-9
                        endcase
                     endif
                  else
                     auxbono:= 0
                  endif
                  cupones->bonos:= auxbono
               endif
            else
               //aca seria el plan mitad y mitad
               auxbono:= xpagadob
               xterm:= val(right(str(auxbono,10,2),4))
               if auxbono>0
                  do case
                  case xterm<1
                     auxbono:= val(left(str(auxbono,10,2),6)+"0.00")
                  case xterm>=1 .and. xterm<2
                     auxbono:= val(left(str(auxbono,10,2),6)+"0.00")+1
                  case xterm>=2 .and. xterm<3
                     auxbono:= val(left(str(auxbono,10,2),6)+"0.00")+2
                  case xterm>=3 .and. xterm<4
                     auxbono:= val(left(str(auxbono,10,2),6)+"0.00")+3
                  case xterm>=4 .and. xterm<5
                     auxbono:= val(left(str(auxbono,10,2),6)+"0.00")+4
                  case xterm>=5 .and. xterm<6
                     auxbono:= val(left(str(auxbono,10,2),6)+"0.00")+5
                  case xterm>=6 .and. xterm<7
                     auxbono:= val(left(str(auxbono,10,2),6)+"0.00")+6
                  case xterm>=7 .and. xterm<8
                     auxbono:= val(left(str(auxbono,10,2),6)+"0.00")+7
                  case xterm>=8 .and. xterm<9
                     auxbono:= val(left(str(auxbono,10,2),6)+"0.00")+8
                  case xterm>=9
                     auxbono:= val(left(str(auxbono,10,2),6)+"0.00")+9
                  endcase
               else
                  do case
                  case xterm<1
                     auxbono:= val(left(str(auxbono,10,2),6)+"0.00")
                  case xterm>=1 .and. xterm<2
                     auxbono:= val(left(str(auxbono,10,2),6)+"0.00")-1
                  case xterm>=2 .and. xterm<3
                     auxbono:= val(left(str(auxbono,10,2),6)+"0.00")-2
                  case xterm>=3 .and. xterm<4
                     auxbono:= val(left(str(auxbono,10,2),6)+"0.00")-3
                  case xterm>=4 .and. xterm<5
                     auxbono:= val(left(str(auxbono,10,2),6)+"0.00")-4
                  case xterm>=5 .and. xterm<6
                     auxbono:= val(left(str(auxbono,10,2),6)+"0.00")-5
                  case xterm>=6 .and. xterm<7
                     auxbono:= val(left(str(auxbono,10,2),6)+"0.00")-6
                  case xterm>=7 .and. xterm<8
                     auxbono:= val(left(str(auxbono,10,2),6)+"0.00")-7
                  case xterm>=8 .and. xterm<9
                     auxbono:= val(left(str(auxbono,10,2),6)+"0.00")-8
                  case xterm>=9
                     auxbono:= val(left(str(auxbono,10,2),6)+"0.00")-9
                  endcase
               endif
               cupones->bonos:= auxbono
               //////////////////////////////////
            endif
         endif
         if dImpAnt>0
            GSUC:= GetEnv("SUC")
            _numrec:= ActRecurso(if(val(GetEnv("SUC"))==4,6,8)) // tomo numerador de recibos 6-SUC1  8-SUC2
            xletra:= "B"
            cupones->RECANTI:= "B"+AllTrim(GetEnv("SUC"))+"-"+AllTrim(Str(_numrec))
            rec_fac->(ndbAppend())
            replace rec_fac->titular with tarjetas->titular
            replace rec_fac->recibo  with "B"+AllTrim(GetEnv("SUC"))+"-"+AllTrim(Str(_numrec))
            replace rec_fac->fecha   with myDate()
            replace rec_fac->total   with dImpAnt
            replace rec_fac->totp    with aFP[1]
            replace rec_fac->totd    with aFP[2]
            replace rec_fac->totb    with aFP[13]
            replace rec_fac->pesos   with aFP[3]
            replace rec_fac->dolar   with aFP[4]
            replace rec_fac->bonos   with aFP[5]
            replace rec_fac->lecop   with aFP[14]
            replace rec_fac->difdxp  with aFP[10]
            replace rec_fac->difbxp  with aFP[11]
            replace rec_fac->userid  with n_UserId()
            replace rec_fac->numtira with prntira(aFP,rec_fac->recibo,rec_fac->fecha)
            num_de_tira:= rec_fac->numtira
            PrintRecIMP("B"+AllTrim(GetEnv("SUC"))+"-"+AllTrim(Str(_numrec)),myDate(),dntarj,tarjetas->titular,dImpAnt,dNroCupon,dPorAnt,DCUOTAS,DIMPCUOTA)
         endif
         if !empty(dnAutor)
            auto_cup->(nRlock())
            Replace auto_cup->nrocupon with dnroCupon
         endif
	 if x150<>0
            cupprom->(dbgoto(x150))
	    cupprom->(nrlock())
            cupprom->cupon:= dnrocupon
	 endif
         if dComercio<>98
            ImputaMov(tarjetas->titular,dntarj,0,"","",dnrocupon,,,,dmoneda)
         endif
///////////////////
         if lajustar
  	    xdsaldotarj:= 0
	    xpsaldotarj:= 0
            cta_tarj->(dbSetOrder(1))
            cta_tarj->(dbSeek(str(xxdni),.f.))
            while cta_tarj->(!Eof() .and. titular==xxdni)
               if cta_tarj->moneda=="D"
                  xDSaldoTarj+= cta_tarj->(debe-haber)
               else
                  xPSaldoTarj+= cta_tarj->(debe-haber)
               endif
               cta_tarj->(dbSkip())
            endDo

            xsellaFut:= SellaFut(xxdni)
            xAjuste:= -(xPSaldoTarj+xsellafut)
            xDAjuste:= -xDSaldoTarj
            if round(xAjuste,2)<>0
               cta_tarj->(ndbAppend())
               replace cta_Tarj->USERID  with "SEGURO"
               replace cta_Tarj->TITULAR with xxdni
               replace cta_Tarj->DNI     with xxdni
               replace cta_Tarj->NTARJ   with tarjetas->ntarj
               replace cta_Tarj->FECALT  with myDate()
               replace cta_Tarj->FECMOV  with myDate()
               replace cta_Tarj->CODINT  with 13
               if xAjuste>0
                  replace cta_Tarj->DEBE    with xAjuste
               else
                  replace cta_Tarj->HABER   with abs(xAjuste)
               endif
               replace cta_Tarj->MONEDA  with "P"
               imputarj->(ndbappend())
               imputarj->titular := xxdni
               imputarj->ntarj := tarjetas->ntarj
               imputarj->codint:= 7
               imputarj->fecha:= myDate()
               imputarj->venc:= myDate()
               imputarj->ajustes:= -xAjuste
               ImputaMov(xxdni,tarjetas->ntarj,0,"","",0)
            endif
            if round(xDAjuste,2)<>0
               cta_tarj->(ndbAppend())
               replace cta_Tarj->USERID  with "SEGURO"
               replace cta_Tarj->TITULAR with xxdni
               replace cta_Tarj->DNI     with xxdni
               replace cta_Tarj->NTARJ   with tarjetas->ntarj
               replace cta_Tarj->FECALT  with myDate()
               replace cta_Tarj->FECMOV  with myDate()
               replace cta_Tarj->CODINT  with 13
               replace cta_Tarj->MONEDA  with "D"
               if xDAjuste>0
                  replace cta_Tarj->DEBE    with xDAjuste
               else
                  replace cta_Tarj->HABER   with abs(xDAjuste)
               endif
               imputarj->(ndbappend())
               imputarj->titular := xxdni
               imputarj->ntarj := tarjetas->ntarj
               imputarj->codint:= 7
               imputarj->fecha:= myDate()
               imputarj->venc:= myDate()
               imputarj->ajustes:= -xDAjuste
               imputarj->moneda:= "D"
               ImputaMov(xxdni,tarjetas->ntarj,0,"","",0,," ",,"D")
            endif
            if defunc->(dbseek(tarjetas->titular,.f.))
	       defunc->(nrlock())
 	       defunc->AJUSTE:= defunc->AJUSTE+xAjuste
	       defunc->DAJUSTE:= defunc->DAJUSTE+xDAjuste
	    endif   
	 endif    
         dbunlockAll()
         dbCommitAll()
///////////////////	 
         if (dcomercio==3000 .and. !empty(dplan))
            PrnAdelanto(dNroCupon)
         endif
	 if dplan=="AC " .or. dplan=="ZC "
	    PrnOrdenCelu(dNroCupon)
	 endif 
         if dComercio==99
            PrnFactB(dnrocupon,aOfertas,tarjetas->titular,dntarj,dcuotas,dimpcuota,n_UserId(),dFecVto)
         endif
         if len(aDetaDeb)>0
            PrnDetaDeb(dNroCupon,aDetaDeb,dnTarj,tarjetas->titular,dImpAnt,dPorAnt,dComercio)
         endif
         End_TTS()
         dbunlockAll()
         dbCommitAll()
      else
         dbunlockAll()
         dbCommitAll()
         Error("Error en plan de tarjeta")
      endif
   endif
enddo
dbunlockAll()
dbCommitAll()
Restore Screen From Scr
Return

Function rCtrlDNI(x,pregunta,fseven,sinseven)
local rta
local db:= savedbfs()
rta:= CtrlDNI(x,pregunta,fseven,sinseven)
restdbfs(db)
return rta



Function vl(dimporte,dnautor,dcomercio,lm,lt,retefe,dfeccorte,retze,dplan,_cuotamax)
local rta:= .f.
auto_cup->(cmpReturn(DNAutor,,1,.f.))
if RANGOS(DIMPORTE,0.01)
   if empty(dnautor)
      rta:= vallimite(dcomercio,dimporte,lm,lt,retefe,dfeccorte,retze,dplan,@_cuotamax)
   else
      rta:= rangos(dimporte,0.01,auto_cup->Total*1.05)
   endif
endif
return rta


Function vallimite(dcomercio,dimporte,lm,lt,retefe,dfeccorte,retze,dplan,_cuotamax)
local rta:= .t.
local userant
local pc:= .t.
_cuotamax:= 0
if !empty(dplan)
   p_tarj->(cmpreturn(dplan,,1,.f.))
   xmaximo:= p_tarj->maximo
else
   xmaximo:= 0
endif

if dImporte>0

   if dImporte > lt .or. lm < 0
      rta:= .f.
      Error("Excedido",str(dimporte,10,2),"LT"+str(lt,10,2)+" LM"+str(lm,10,2))
   endif

   if dComercio==3000
      if dplan=="ZE "
         if dimporte>(xmaximo-retze) //antes 500 10/08/2010
            rta:= .f.
            Error("Excedido en Retiros ZE")
         endif
      else
         if dplan=="ZX "
	    if !Autorizado({"SUPER","SUPLENTE"})
               Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
               rta:= .f.
	    else   
               rta:= .t.
               Error("Los retiros en efectivos suman:"+str(retefe,10,2),"Total:"+str(retefe+dimporte,10,2))
            endif
	 else
            if dimporte>(xmaximo-retefe)
               rta:= .f.
               Error("Excedido en Retiros mensuales")
            endif
	 endif
      endif
   endif

   if dComercio==103
      //que tenga gastos de resumen
      if gtores->(dbSeek(str(tarjetas->titular,8),.f.,.t.))
         Error("Esta cuenta no puede trabajar","con DEBITOS SIN INTERES")
         rta:= .f.
         pc:= .f.
      endif
      cup103:= 0
      //que no sume mas de 130 en el mes sobre el monto total del cupon
      cupones->(dbSetOrder(1))
      cupones->(dbSeek(str(tarjetas->titular),.f.))
      while cupones->(!eof() .and. titular==tarjetas->titular)
         if cupones->comercio==dComercio
            if cupones->DIACORTE == dFecCorte
               cup103+= cupones->total
            endif
         endif
         cupones->(dbSkip())
      enddo
      if cup103+dImporte>comercio->topemens
         Error("El monto maximo mensual para operar","con debitos sin interes","Es de $"+strtran(alltrim(str(comercio->topemens)),".00","")+". tiene disponible hasta: $"+str(comercio->topemens-cup103,10,2))
         rta:= .f.
         pc:= .f.
      endif
      if cup103+dImporte>200
         //Error("El monto maximo mensual para operar","con debitos sin interes mas de 3 cuotas","Es de $"+strtran(alltrim(str(200)),".00","")+". tiene disponible hasta: $"+str(max(200-cup103,0),10,2))
         _cuotamax:= 3
      endif
   endif

   if !rta .and. pc
      if !Autorizado("SUPER")
         Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
         userant:= n_userid()
         if n_login()
            if Autorizado("SUPER")
               rta:= .t.
            endif
         endif
         n_relogin(userant)
      else
         rta:= .t.
      endif
   endif
else
   rta:= .f.
endif
Return rta

Procedure VtaContado()
Local scr:= saveScreen()
Local xMP:= 0, xBB:= 0, xCO:= 0, xPK:= 0
if !n_Login()
   Return
endif
if !Autorizado("FACTURACION")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
aOfertas:= {}
dImporte:= 0
xdni:= 0
monopat->(nrlock())
nRecu(5,5,11,30)
@ 6,6 Say "Cliente:" Get xDni  Valid AyuCli(@xdni) Picture "99999999"
@ 7,6 Say "MonoPatin:" Get xMP Picture "99" valid xMP<=monopat->MP
@ 8,6 Say "   Bebote:" Get xBB Picture "99" valid xBB<=monopat->BB
@ 9,6 Say "Cochecito:" Get xCO Picture "99" valid xCO<=monopat->CO
@10,6 Say "     Pack:" Get xPK Picture "99" valid xPK+xBB<=monopat->BB .and. xPK+xCO<=monopat->CO
Read
if lastkey()==13 .and. (30*xMP)+(18*xBB)+(36*xCO)+(48*xPK)>0
   aOfertas:= {xMP,xBB,xCO,xPK}
   dImporte:= (30*xMP)+(18*xBB)+(36*xCO)+(48*xPK)
   if confirm("Confirma venta $:"+alltrim(str(dimporte,10,2)),{"Si","No"})==1
      PrnFactB(nil,aOfertas,xdni,nil,1,dimporte,n_UserId(),nil)
   endif
endif
dbunlockAll()
dbcommitAll()
restore Screen From scr
Return

Procedure VerStockMP()
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
nRecu(5,5,10,70)
@ 6,6 Say "Monopatines: "+Str(monopat->mp)
@ 7,6 Say "    Bebotes: "+Str(monopat->bb)
@ 8,6 Say " Cochecitos: "+Str(monopat->co)
@ 9,6 Say "      Bolso: "+Str(monopat->bolso)
nInkey(0)
Return

Procedure AnulaVtaCdo()
Local scr:= saveScreen()
Local xFact
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
xFact:= space(14)
nRecu(5,5,8,30)
@ 6,6 Say "N§ Factura:" Get xFact Picture "@!" Valid ventas->(cmpreturn(dtos(myDate())+xFact,,1,.f.)) .and. empty(ventas->cupon)
Read
if lastkey()<>27 .and. confirm("Confirma Anulacion de Factura",{"Si","No"})==1
   if ventas->(cmpreturn(dtos(myDate())+xFact,,1,.f.)) .and. empty(ventas->cupon)
      ventas->(nrlock())
      monopat->(nrlock())
      monopat->mp := monopat->mp + ventas->mp
      monopat->bb := monopat->bb + (ventas->bb+ventas->pk)
      monopat->co := monopat->co + (ventas->co+ventas->pk)
      monopat->bolso := monopat->bolso + (ventas->bolso)
      ventas->(dbDelete())
      dbunlockall()
      dbCommitall()
   endif
endif
restore Screen From scr
return

Procedure PrnFactB(dnrocupon,aOfertas,xtitular,dntarj,dcuotas,dimpcuota,nUserId,xvto)
Local xfactura
local aComp:= {"ORIGINAL","DUPLICADO","TRIPLICADO","CUADRUPLICADO"}
local xivains:= xivanoins:= xtotal:= 0,copi:= 3
xfactura:= ActRecurso(37)      // tomo numerador factura y puerto de impresion SUC 2
dPrefijo:= "B-1-"
//grabo factura
ventas->(ndbappend())
ventas->factura:= dPrefijo+alltrim(str(xfactura))
ventas->fecha:= myDate()
if dnrocupon<>nil
   ventas->cupon:= dnrocupon
endif
ventas->titular:= xtitular
ventas->userid:= nuserid
ventas->neto:= (dimpcuota*dcuotas)/(1+nII())
ventas->iva:= ventas->neto*nII()
ventas->total:= ventas->(neto+iva)
ventas->mp:= aOfertas[1]
ventas->bb:= aOfertas[2]
ventas->co:= aOfertas[3]
ventas->pk:= aOfertas[4]
ventas->moneda:= "P"
monopat->(nrlock())
monopat->mp := monopat->mp - ventas->mp
monopat->bb := monopat->bb - (ventas->bb+ventas->pk)
monopat->co := monopat->co - (ventas->co+ventas->pk)
if monopat->bolso>0
   ventas->bolso:= 1
   monopat->bolso := monopat->bolso - 1
endif
Error("INSERTE FACTURA "+dPrefijo+AllTrim(Str(xfactura,8)),"EN LA HP 640 C")
StartPrint(pchorrotinta,1)
for i:= 1 to copi
   ?
   ?
   ? Space(57),nNegrita(dtoc(myDate()))
   ? Space(57),nNegrita(dPrefijo+AllTrim(Str(xfactura,8)))
   ?
   ?
   ?
   ? nNegrita("                   "+Str(xtitular,8))
   mae_cli->(cmpreturn(xtitular,,1,.f.))
   ? nNegrita("                   "+mae_cli->Nombre)
   ?
   ? nNegrita("                   "+mae_cli->Domicilio)
   ?
   ? nNegrita("                    CONSUMIDOR FINAL")
   ?
   ?
   ?
   ?
   ?
   ?
   ?
   if dnrocupon<>nil
      ? "     Forma de Pago: Cupon N§",dnrocupon,"Tarjeta N§",dntarj
      ? "     Cuotas:",str(dcuotas,3),"Importe: $"+alltrim(str(dimpcuota,10,2)),"Venc.:",xvto,"Total $",Alltrim(Str(dcuotas*dimpcuota,10,2))
   else
      ? "     Forma de Pago: CONTADO EFECTIVO"
      ? "     Importe: $"+alltrim(str(dimpcuota,10,2))
   endif
   ?
   ?
   if ventas->bolso==1
      ? "     Te regalamos un Bolso"
   else
      ?
   endif
   xtot:= 0
   if aOfertas[1]>0
      ? "     Monopatin 3 Ruedas $ 30.00 x",str(aOfertas[1],2),"= $ "+alltrim(str(30*aOfertas[1],10,2))
      xtot++
   endif
   if aOfertas[2]>0
      ? "                  Bebote $ 18.00 x",str(aOfertas[2],2),"= $ "+alltrim(str(18*aOfertas[2],10,2))
      xtot++
   endif
   if aOfertas[3]>0
      ? "              Cochecito $ 36.00 x",str(aOfertas[3],2),"= $ "+alltrim(str(36*aOfertas[3],10,2))
      xtot++
   endif
   if aOfertas[4]>0
      ? "Pack Cochecito y Bebote $ 48.00 x",str(aOfertas[4],2),"= $ "+alltrim(str(48*aOfertas[4],10,2))
      xtot++
   endif
   if xtot>1
      ? "                          Total:",str(aOfertas[1]+aOfertas[2]+aOfertas[3]+aOfertas[4],2),"  $"+alltrim(str((30*aOfertas[1])+(18*aOfertas[2])+(36*aOfertas[3])+(48*aOfertas[4]),10,2))
   endif
   ?
   ? "     Recibi Conforme la mercaderia detallada utsupra"
   while prow()<=35
      ?
   enddo
   ? nNegrita("                        ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ")
   ? nNegrita("                            Firma y Aclaraci¢n    ")
   ?
   ?
   ?
   ?
   ?
   ?
   ?
   ?
   ?
   ?
   ?
   ?
   ?
   ?
   ?
   ?
   ?
   ?
   ?
   ?
   ? nNegrita("                                                     "+Str(dcuotas*dimpcuota,11,2)+" "+Str(0,11,2))
   ?
   ? nNegrita("                                                                "+Str(dcuotas*dimpcuota,13,2))
   ?
   ? "               ",n_Whoami(nUserID)
   Eject
endfor
EndPrint()
dbunlockall()
dbcommitall()
Return

Procedure Ofertas(dcomercio,dImporte,aOfertas,xx)
Local scr:= saveScreen()
Local x2R:= 0, x3R:= 0, xMP:= 0, xBB:= 0, xCO:= 0, xPK:= 0
Local getList:= {}
if dComercio==99
   monopat->(nrlock())
   nRecu(5,5,10,30)
   @ 6,6 Say "MonoPatin:" Get xMP Picture "99" valid xMP<=monopat->MP
   @ 7,6 Say "   Bebote:" Get xBB Picture "99" valid xBB<=monopat->BB
   @ 8,6 Say "Cochecito:" Get xCO Picture "99" valid xCO<=monopat->CO
   @ 9,6 Say "     Pack:" Get xPK Picture "99" valid xPK+xBB<=monopat->BB .and. xPK+xCO<=monopat->CO
   Read
   if lastkey()==13 .and. (30*xMP)+(18*xBB)+(36*xCO)+(48*xPK)>0
      aOfertas:= {xMP,xBB,xCO,xPK}
      dImporte:= (30*xMP)+(18*xBB)+(36*xCO)+(48*xPK)
      xx:= .t.
   else
      aOfertas:= {}
      dImporte:= 0
      xx:= .f.
   endif
else
   aOfertas:= {}
   dImporte:= 0
endif
restore Screen From scr
Return

Procedure PrnOrdenCelu(dNroCupon)
StartPrint(pFacturas,1)
? nExpande(empresa)
? nNegrita("                                  Cupon N§ "+alltrim(str(dNroCupon)))
? nNegrita("                                      Fecha "+dtoc(myDate()))
?
?
? nNegrita("    Recibi de Facil S.A. Celular _________________ Serie _______________")
? nNegrita("por cuenta y orden de Compania Privada del Interior.")
?
? " Usuario N§",cupones->ntarj,mae_cli->(cmpreturn(cupones->dni ,{||nombre},1,.f.))
?
? " "+strFec
?
? "                                ---------------------"
? "                                  FIRMA Y ACLARACION"
Eject()
EndPrint()

Return

Procedure PrnAdelanto(dNroCupon)
local i,xTotal:= 0
if __rpv
   Startprn(.f.,2)
else
   StartPrint(pFacturas,1)
endif
? nExpande(empresa)
? nNegrita("                                  Cupon N§ "+alltrim(str(dNroCupon)))
? nNegrita("                                      Fecha "+dtoc(myDate()))
?
?
? nExpande("    Adelanto EFECTIVO FACIL CARD")
?
? " Usuario N§",cupones->ntarj,mae_cli->(cmpreturn(cupones->dni ,{||nombre},1,.f.))
? " Cupon N§",alltrim(str(dNroCupon)),"Total:",if(Cupones->moneda=="D","U$S","$")+alltrim(str(cupones->total,10,2))+".-"
? " En",Str(cupones->cuotas,2),"cuotas de",if(Cupones->moneda=="D","U$S","$")+alltrim(str(cupones->impcuota,10,2))+".-"
?
if cupones->Comercio==106 .or. cupones->Comercio==103
   xCapital:= round(cupones->(total/(1+(comision/100))),2)
   xInteres:= round(cupones->total-xCapital,2)
else
   xCapital:= round(cupones->(total/(1+comision)),2)
   xInteres:= round(cupones->total-xCapital,2)
   if cupones->fecalt<=ctod("31/01/2012")
      if cupones->fecalt>ctod("12/11/2007")
         xCapital:= int(cupones->total-(xinteres*0.70))
      else   
         xCapital:= int(cupones->total-(xinteres/2))
      endif   
      //redondear el capital de 5 en 5
      auxi:= val(substr(str(xCapital,10,2),7,1))
      do case
      case auxi==0
         xsuma:= 0
      case auxi==1
         xsuma:= -1
      case auxi==2
         xsuma:= -2
      case auxi==3
         xsuma:= 2
      case auxi==4
         xsuma:= 1
      case auxi==5
         xsuma:= 0
      case auxi==6
         xsuma:= -1
      case auxi==7
         xsuma:= -2
      case auxi==8
         xsuma:= 2
      case auxi==9
         xsuma:= 1
      endcase
      xcapital+= xsuma
   endif
   //
   xInteres:= round(cupones->total-xCapital,2)
endif
/*
? " Capital:",if(Cupones->moneda=="D","U$S","$")+alltrim(str(xcapital,10,2))+".-"
? " Interes:",if(Cupones->moneda=="D","U$S","$")+alltrim(str(xinteres,10,2))+".-"
?
*/
cup_item->(dbSetOrder(2))
cup_item->(dbSeek(str(dnrocupon,8),.f.))
? " Importe de la cuota:",if(Cupones->moneda=="D","U$S","$")+alltrim(str(cupones->impcuota,10,2))+".- 1er Vto.:",cup_item->(atod({10,mes,ano}))
cup_item->(dbSeek(str(dnrocupon+1,8),.t.))
cup_item->(dbSkip(-1))
cup_item->(dbSetOrder(1))
?? " Ultimo Vto.:",cup_item->(atod({10,mes,ano}))
xcta1:= round(xCapital/cupones->impcuota,2)
xcta2:= cupones->cuotas-xcta1
if xcta1 <> int(xcta1)
   xcta1:= int(xcta1)+1
endif
if xcta2 <> int(xcta2)
   xcta2:= cupones->cuotas-int(xcta2)
else
   xcta2:= cupones->cuotas-(xcta2+1)
endif
?
/*
? " Amortizacion: Capital: Cuotas 01 a "+strzero(xcta1,2)
? "               Interes: Cuotas "+strzero(xcta2,2)+" a "+strzero(cupones->cuotas,2)
?
*/
if cupones->plan=="J  "
  ? " Beneficio por pago PUNTUAL: abonando en termino y como minimo un 50%"
  ? " del saldo de cada resumen afectado por este cupon, obtendr  un  des-"
  ? " cuento de $"+alltrim(str(xinteres/cupones->cuotas,10,2))+" en la ultima cuota.-"
  ?
endif
? " Recibi de "+empresa+" la suma de",if(Cupones->moneda=="D","U$S","$")+alltrim(str(cupones->total,10,2)),"como adelanto de FACIL CARD,"
? " mediante cupon de referencia en sistema de amortizaci¢n detallado."
? " La mora en el pago dar  derecho a "+empresa+" a cobrarla como si fuera"
? " vencida e iniciar las acciones judiciales.-"
? " Manifiesto que en caso de incurrir en la falta de pago de una  o  mas"
? " cuotas autorizo a "+empresa+" a remitir mis datos al Registro de Deu-"
? " dores Morosos de SEVEN S.R.L. sito en la Av Colon 119 - 2§P. Of 1"
? " C¢rdoba.-"
? nNegrita("      *** el presente prestamo va a ser destinado para uso personal ***")

_tasa:= (((xcapital+xinteres)/xcapital)-1)*100
/*
_tem:= _tasa/cupones->cuotas
_tna:= _tem/30*365
*/
aCierre:= GetCAct()
_tem:= round(aCierre[6]/1.21,2)
_tna:= aCierre[7]
if _tna==0
    _tna:= _tem*12
endif
_CFT:= _tna*1.222

? " Capital:",if(Cupones->moneda=="D","U$S","$")+alltrim(str(xcapital,10,2))+".-"
? " Interes:",if(Cupones->moneda=="D","U$S","$")+alltrim(str(xinteres,10,2))+".-    TNA: %"+alltrim(str(_tna,10,2))+"  TEM: %"+alltrim(str(_tem,10,2))+"  CFT: %"+alltrim(str(_cft,10,2))
? " Amortizacion: Capital: Cuotas 01 a "+strzero(xcta1,2)
? "               Interes: Cuotas "+strzero(xcta2,2)+" a "+strzero(cupones->cuotas,2)
?
if empty(cupones->cheque) //Mae_Cred->Pagado>1000
   /*
   ? nNegrita("Los montos de las cuotas deber n ser abonados hasta un 50% en BONOS y  el")
   ? nNegrita("resto en efectivo (PESOS).")
   ? nNegrita("En caso de abonar en BONOS se aplicara la cotizacion vigente.")
   */
else
   if AllTrim(cupones->cheque)<>"BONOS"
      /*
      ? nNegrita("Los montos de las cuotas deber n ser abonados el 100% en efectivo (PESOS)")
      ? nNegrita("En caso de abonar en BONOS se aplicara la cotizacion vigente.")
      */
   endif
endif

?
? " "+strFec
?
?
?
? "                                ---------------------"
? "                                  FIRMA Y ACLARACION"
?
?
? "-------------------------------------------------------------------------------"
? " Cupon N§",alltrim(str(dNroCupon))
if alltrim(cupones->PLAN) == "MAR"
   ?
   ? "        COMPRA MARTILLERO"
   ?
   ? cupones->obs1
   ? cupones->obs2
   ? cupones->obs3
   ?
else
   ?
   if !empty(cupones->cheque) //Mae_Cred->Pagado>1000
      IF AllTrim(cupones->cheque)=="BONOS"
         ? nComprime("     Pagado con LETRAS DE CANCELACION DE OBLICACIONES PROVINCIALES: "+AllTrim(Str(Cupones->Bonos,10,2))+".-")
         if Cupones->(xPagado-Bonos)<>0
            ? nComprime("     Monto en Efectivo: "+AllTrim(Str(Cupones->(xPagado-Bonos),10,2))+".-")
         endif
      else
         IF AllTrim(cupones->cheque)=="EFE"
            ? nNegrita("     Monto en Efectivo: "+AllTrim(Str(xPagado,10,2))+".-")
         else
            ? nNegrita("     Monto en Cheque: "+AllTrim(Str(xPagado,10,2))+". Ch. N§: "+cupones->cheque+".-")
         endif
      endif
   else
      ? nComprime("     Pagado con LETRAS DE CANCELACION DE OBLICACIONES PROVINCIALES: "+AllTrim(Str(Cupones->Bonos,10,2))+".-")
      if round(Cupones->((xImpoAux-(Bonos+bDescontar))-pDescontar),2)<>0
         ? nComprime("     Monto en Efectivo: "+AllTrim(Str(Cupones->((xImpoAux-(Bonos+bDescontar))-pDescontar),10,2))+".-")
      endif
   endif
   if cupones->Descontar>0.001
      IF "^"+AllTrim(cupones->cheque)+"^"$"^BONOS^EFE^"
         if btotadesc<>0
            ? nNegrita("     Importe descontado en recibo(s) n§"+reccob)
            ?? " BONOS "+AllTrim(Str(btotadesc,10,2))
         endif
         if ptotadesc<>0
            ? nNegrita("     Cobrar en recibo(s) n§"+reccob)
            ?? " $"+AllTrim(Str(ptotadesc,10,2))
         endif
         if dtotadesc<>0
            ? nNegrita("     Cobrar en recibo(s) n§"+reccob)
            ?? " U$S"+AllTrim(Str(dtotadesc,10,2))
         endif
      else
         ? nNegrita("     Importe descontado en recibo(s) n§"+reccob)
         if ptotadesc<>0
            ?? " $"+AllTrim(Str(ptotadesc,10,2))
         endif
         if dtotadesc<>0
            ?? " U$S"+AllTrim(Str(dtotadesc,10,2))
         endif
         if btotadesc<>0
            ?? " BONOS "+AllTrim(Str(btotadesc,10,2))
         endif
      endif
   endif
endif
Eject()
if __rpv
   endprn(1,.f.,,,,'/datos/sistema/splaser/adelanto')
else
   EndPrint()
endif
Return


Procedure PrnDetaDeb(dNroCupon,aDetaDeb,dNTarj,xTitu,dImpAnt,dPorAnt,dComercio)
local i,xTotal:= 0
if __rpv
   Startprn(.f.,2)
else
   StartPrint(pFacturas,1)
endif
? nExpande(empresa)
? nNegrita("                                  Cupon N§ "+AllTrim(str(dComercio))+"/"+alltrim(str(dNroCupon)))
? nNegrita("                                      Fecha "+dtoc(myDate()))
?
? "Pago de Servicios con Debitos en Cuenta FACIL CARD:",dNTarj
?
? "Titular:",Str(xTitu,8),nombcli(xTitu)
?
if dImpAnt>0
   ? "ANTICIPO",AllTrim(Str(dPorAnt,10,2))+"%:",Str(dImpAnt,10,2)
   ?
endif
? "      -----------------------------------------"
? "      SERVICIO                          IMPORTE"
? "      -----------------------------------------"
For i:= 1 to len(aDetaDeb)
   ? space(5),aDetaDeb[i,1],Str(aDetaDeb[i,2],10,2)
   xTotal+= aDetaDeb[i,2]
EndFor
? "                                     ----------"
? space(5),Space(30),Str(xTotal,10,2)
?
? "                             +--+        +-----------+"
? "     Forma de Pago: Efectivo |  | Banco: |           |"
? "                             +--+        +-----------+"
?
?
? " Cargado por:",n_Whoami()
? "                                ---------------------"
? "                                    Autorizado por   "
? "-------------------------------------------------------------------------"
? " Usuario N§",cupones->ntarj,mae_cli->(cmpreturn(cupones->dni ,{||nombre},1,.f.))
? " Cupon N§",alltrim(str(dNroCupon)),"Total:",if(Cupones->moneda=="D","U$S","$")+alltrim(str(cupones->total,10,2))+".-"
if cupones->total>0
   ? " En",Str(cupones->cuotas,2),"cuotas de",if(Cupones->moneda=="D","U$S","$")+alltrim(str(cupones->impcuota,10,2))+".-"
endif
if dImpAnt>0
   ? "ANTICIPO",AllTrim(Str(dPorAnt,10,2))+"%:",Str(dImpAnt,10,2)+".-"
endif
?
if cupones->total>0
   xCapital:= round(cupones->(total/(1+(comision/100))),2)
   xInteres:= round(cupones->total-xCapital,2)
   ? " Capital:",if(Cupones->moneda=="D","U$S","$")+alltrim(str(xcapital,10,2))+".-"
   ? " Interes:",if(Cupones->moneda=="D","U$S","$")+alltrim(str(xinteres,10,2))+".-"
   ?
   cup_item->(dbSetOrder(2))
   cup_item->(dbSeek(str(dnrocupon,8),.f.))
   ? " Importe de la cuota:",if(Cupones->moneda=="D","U$S","$")+alltrim(str(cupones->impcuota,10,2))+".- 1er Vto.:",cup_item->(atod({10,mes,ano}))
   cup_item->(dbSeek(str(dnrocupon+1,8),.t.))
   cup_item->(dbSkip(-1))
   cup_item->(dbSetOrder(1))
   ?? " Ultimo Vto.:",cup_item->(atod({10,mes,ano}))
   xcta1:= xCapital/cupones->impcuota
   xcta2:= cupones->cuotas-xcta1
   if xcta1 <> int(xcta1)
      xcta1:= int(xcta1)+1
   endif
   if xcta2 <> int(xcta2)
      xcta2:= cupones->cuotas-int(xcta2)
   else
      xcta2:= cupones->cuotas-(xcta2+1)
   endif
   ?
   if xinteres>0
      ? " Amortizacion: Capital: Cuotas 01 a "+strzero(xcta1,2)
      ? "               Interes: Cuotas "+strzero(xcta2,2)+" a "+strzero(cupones->cuotas,2)
      ?
   endif
   ? " Recibi de "+empresa+" la suma de",if(Cupones->moneda=="D","U$S","$")+alltrim(str(xcapital,10,2)),"para ser aplicados a pago de"
   ? " Impuestos y servicios detallados utsupra, mediante cupon de referencia"
   ? " en sistema de amortizaci¢n detallado."
   ? " La mora en el pago dar  derecho a "+empresa+" a cobrarla como si fuera"
   ? " vencida, iniciar las acciones judiciales e informar al sistema de  mo-"
   ? " rosos de SEVEN.-"
endif
?
? " "+strFec
?
?
? "                                ---------------------"
? "                                  FIRMA Y ACLARACION"
Eject()
if __rpv
   endprn(1,.f.,,,,'/datos/sistema/splaser/debito')
else
   EndPrint()
endif
Return

Function DetalleDebito(dNroCupon,dImporte,dComercio,dPorAnt)
Local Scr:= SaveScreen(),GetList:= {}
Local i
Local rta:= nil
Local xImpo1:=xImpo2:=xImpo3:=xImpo4:=xImpo5:=xImpo6:=xImpo7:=xImpo8:=xImpo9:=xImpo10:= 0
Local xConc1:=xConc2:=xConc3:=xConc4:=xConc5:=xConc6:=xConc7:=xConc8:=xConc9:=xConc10:= Space(30)
if aDetaDeb<>nil
   For i:= 1 to Len(aDetaDeb)
      do case
      case i==1
         xConc1:= aDetaDeb[i,1]
         xImpo1:= aDetaDeb[i,2]
      case i==2
         xConc2:= aDetaDeb[i,1]
         xImpo2:= aDetaDeb[i,2]
      case i==3
         xConc3:= aDetaDeb[i,1]
         xImpo3:= aDetaDeb[i,2]
      case i==4
         xConc4:= aDetaDeb[i,1]
         xImpo4:= aDetaDeb[i,2]
      case i==5
         xConc5:= aDetaDeb[i,1]
         xImpo5:= aDetaDeb[i,2]
      case i==6
         xConc6:= aDetaDeb[i,1]
         xImpo6:= aDetaDeb[i,2]
      case i==7
         xConc7:= aDetaDeb[i,1]
         xImpo7:= aDetaDeb[i,2]
      case i==8
         xConc8:= aDetaDeb[i,1]
         xImpo8:= aDetaDeb[i,2]
      case i==9
         xConc9:= aDetaDeb[i,1]
         xImpo9:= aDetaDeb[i,2]
      case i==10
         xConc10:= aDetaDeb[i,1]
         xImpo10:= aDetaDeb[i,2]
      endcase
   endFor
endif
While .t.
   rta:= nil
   nRecu(4,5,20,70,"DETALLE DE DEBITOS")
   do case
   case dComercio==98
      dPorAnt:= 100
      @ 7,06 Say "PORCENTAJE ANTICIPO: 100%"
   case dComercio==100
      dPorAnt:= 0
      @ 7,06 Say "PORCENTAJE ANTICIPO: 0%"
   case dComercio==101
      dPorAnt:= 20
      @ 7,06 Say "PORCENTAJE ANTICIPO:" Get dPorAnt Picture "99.99" Valid dPorAnt>=20
   case dComercio==103
      dPorAnt:= 0
      @ 7,06 Say "PORCENTAJE ANTICIPO: 0%"
   case dComercio==106
      dPorAnt:= 0
      @ 7,06 Say "PORCENTAJE ANTICIPO: 0%"
   endcase
   @ 8,06 Say "CONCEPTO                          IMPORTE"
   @ 9,06 Get xConc1 Picture "@!"
   @ 9,37 Get xImpo1 Picture "9999999.99" When !Empty(xConc1)
   @10,06 Get xConc2 Picture "@!"
   @10,37 Get xImpo2 Picture "9999999.99" When !Empty(xConc2)
   @11,06 Get xConc3 Picture "@!"
   @11,37 Get xImpo3 Picture "9999999.99" When !Empty(xConc3)
   @12,06 Get xConc4 Picture "@!"
   @12,37 Get xImpo4 Picture "9999999.99" When !Empty(xConc4)
   @13,06 Get xConc5 Picture "@!"
   @13,37 Get xImpo5 Picture "9999999.99" When !Empty(xConc5)
   @14,06 Get xConc6 Picture "@!"
   @14,37 Get xImpo6 Picture "9999999.99" When !Empty(xConc6)
   @15,06 Get xConc7 Picture "@!"
   @15,37 Get xImpo7 Picture "9999999.99" When !Empty(xConc7)
   @16,06 Get xConc8 Picture "@!"
   @16,37 Get xImpo8 Picture "9999999.99" When !Empty(xConc8)
   @17,06 Get xConc9 Picture "@!"
   @17,37 Get xImpo9 Picture "9999999.99" When !Empty(xConc9)
   @18,06 Get xConc10 Picture "@!"
   @18,37 Get xImpo10 Picture "9999999.99" When !Empty(xConc10)
   Read
   if LastKey()==27
      Exit
   EndIf
   rta:= {}
   if !Empty(xConc1)
      aAdd(rta,{xConc1,xImpo1})
   else
      xImpo1:= 0
   endif
   if !Empty(xConc2)
      aAdd(rta,{xConc2,xImpo2})
   else
      xImpo2:= 0
   endif
   if !Empty(xConc3)
      aAdd(rta,{xConc3,xImpo3})
   else
      xImpo3:= 0
   endif
   if !Empty(xConc4)
      aAdd(rta,{xConc4,xImpo4})
   else
      xImpo4:= 0
   endif
   if !Empty(xConc5)
      aAdd(rta,{xConc5,xImpo5})
   else
      xImpo5:= 0
   endif
   if !Empty(xConc6)
      aAdd(rta,{xConc6,xImpo6})
   else
      xImpo6:= 0
   endif
   if !Empty(xConc7)
      aAdd(rta,{xConc7,xImpo7})
   else
      xImpo7:= 0
   endif
   if !Empty(xConc8)
      aAdd(rta,{xConc8,xImpo8})
   else
      xImpo8:= 0
   endif
   if !Empty(xConc9)
      aAdd(rta,{xConc9,xImpo9})
   else
      xImpo9:= 0
   endif
   if !Empty(xConc10)
      aAdd(rta,{xConc10,xImpo10})
   else
      xImpo10:= 0
   endif
    if dImporte>0
	if Abs(Round(xImpo1+xImpo2+xImpo3+xImpo4+xImpo5+xImpo6+xImpo7+xImpo8+xImpo9+xImpo10,2)-Round(dImporte,2))<0.001
    	    If Confirm("Confirma datos",{"Si","No"})==1
        	exit
    	    endif
	Else
    	    Error("Error en montos","Verifique")
	endif
    else
	if Round(xImpo1+xImpo2+xImpo3+xImpo4+xImpo5+xImpo6+xImpo7+xImpo8+xImpo9+xImpo10,2)>0
    	    If Confirm("Confirma datos",{"Si","No"})==1
		exit
	    endif
	else
    	    Error("Error en montos","Verifique")
	endif
    endif
enddo
Restore Screen From Scr
Return rta

Function ptgral(dcomercio,dcuotas,xplanesp,auxplan,autoplan,esautoriza)
local rta:= .f.
local aStr:= {}
local xop:= 0
local aPlan:= {}
local xok:= .f.
ifnil(@autoplan,"")
ifnil(@esautoriza,.f.)
auxplan:= ""
xplanesp:= .f.
if empty(autoplan) .and. !esautoriza
   xok:= .f.
   if planTarj->(cmpReturn(Str(DCOMERCIO,5)+Str(DCUOTAS,2),,1,.f.))
      while plantarj->(!eof() .and. comercio==dcomercio .and. cuotas==dcuotas)
         if plantarj->Habilitado
            aAdd(aPlan,{planTarj->plan,plantarj->(recno())})
            aAdd(aStr,planTarj->(plan+"³"+str(comision,5,2)+"³"+str(comisiond,5,2)+"³"+str(pcoef*100,5,2)+"³"+str(dcoef*100,5,2)))
            xok:= .t.
         endif
         plantarj->(dbSkip())
      enddo
      if xok
         rta:= .t.
         xplanesp:= .t.
      endif
   endif
   if !xok
      if !str(dcomercio,5)$"^   98^   99^  100^  101^  103^  106^ 3000^ 3001^"
         if planGral->(cmpReturn(Str(DCUOTAS,2),,1,.f.))
            while planGral->(!eof() .and. cuotas==dcuotas)
               if planGral->Habilitado
                  aAdd(aPlan,{planGral->plan,plangral->(recno())})
                  aAdd(aStr,planGral->(plan+"³"+str(comision,5,2)+"³"+str(comisiond,5,2)+"³"+str(pcoef*100,5,2)+"³"+str(dcoef*100,5,2)))
                  rta:= .t.
               endif
               plangral->(dbSkip())
            enddo
         endif
      endif
   endif
   if rta
      do case
      case len(aStr)==0
         rta:= .f.
      case len(aStr)==1
         if xplanesp
            plantarj->(dbGoto(aPlan[1,2]))
         else
            plangral->(dbGoto(aPlan[1,2]))
         endif
         auxplan:= aPlan[1,1]
      otherwise
         xop:= confirm("Plan      ³%Com.³% U$S³%Int.³% U$S",aStr,3,40,"M")
         if xop==0
            rta:= .f.
         else
            if xplanesp
               plantarj->(dbGoto(aPlan[xop,2]))
            else
               plangral->(dbGoto(aPlan[xop,2]))
            endif
            auxplan:= aPlan[xop,1]
         endif
      endcase
   endif
else
   if planTarj->(cmpReturn(Str(DCOMERCIO,5)+Str(DCUOTAS,2)+AUTOPLAN,,1,.f.)) 
      while plantarj->(!eof() .and. comercio==dcomercio .and. cuotas==dcuotas)
         if plantarj->Habilitado
            rta:= .t.
            xplanesp:= .t.
	    exit
	 endif
	 plantarj->(dbskip())
      enddo
   else
      if !str(dcomercio,5)$"^   98^   99^  100^  101^  103^  106^ 3000^ 3001^" 
         if planGral->(cmpReturn(Str(DCUOTAS,2)+AUTOPLAN,,1,.f.)) 
            while planGral->(!eof() .and. cuotas==dcuotas)
               if planGral->Habilitado
                  rta:= .t.
		  exit
	       endif
	       plangral->(dbskip())
	    enddo  
         endif
      endif
   endif
   if rta
      auxplan:= AUTOPLAN
   endif
endif
return rta

Function cupCP(x,clubpref,dplan,dcomercio,show)
ifnil(@show,.t.)
if clubpref:= clubpref(x)
   if show
      Error("Cliente en club preferencial")
   endif
   if clubpref->numcarta<0
      if dcomercio==3000
         //if !dplan$"^ZD ^"
            //dplan:= "   "
         //endif
         redrawget(getlist)
      endif
   else
      clubpref:= .f.
   endif
endif
return clubpref

************************************
Function CtrlBole()
local rta:= .t.
if boletin->(cmpreturn(Tarjetas->ntarj,,1,.f.))
   rta:= .f.
endif
if !rta
   //persona figura en boletin
   //pedir autorizaci¢n
   boletin->(ordSetFocus(1))
   while boletin->(!eof() .and. ntarj==tarjetas->ntarj)
      boletin->(dbSkip())
   enddo
   boletin->(dbSkip(-1))
   error("TARJETA FIGURA EN BOLETIN POR",boletin->motivo,dtoc(boletin->fecha))
   if !n_Login()
      Return rta
   endif
   if !Autorizado({"SUPER","SUPLENTE"})
      Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
      Return rta
   endif
   rta:= .t.
endif
return rta

************************************
Function valiAutoCup(dNAutor,DCOMERCIO,DFECMOV,DNTarj,DImporte,DCuotas,dDni,dPlan,dmoneda,csucur,cvend,clubpref,auxplan,ximpbase,x150)
local rta:= .f.
auxplan:= ""
x150:= 0
if empty(DNAUTOR)
   rta:= .t.
else
   if auto_cup->(cmpReturn(DNAutor,,1,.f.))
      if auto_cup->anulado
         error("Autorizaci¢n anulada","Verifique")
      else
         if !empty(auto_cup->nrocupon)
            error("Autorizaci¢n ya confirmada en cupon",str(auto_cup->nrocupon),"Verifique")
         else
            if auto_cup->fecha>=myDate()-30
               rta:= .t.
               DCOMERCIO:= auto_cup->Comercio
               DFECMOV:= auto_cup->Fecha
               DNTarj:= auto_cup->NTarj
               ximpbase:= auto_cup->montobase
               DImporte:= auto_cup->Total
               DCuotas:= auto_cup->Cuotas
               dDni:= auto_cup->codigo
               dplan:= auto_cup->plan
               Dmoneda:= auto_cup->moneda
               csucur:= auto_cup->sucursal
               cvend:= auto_cup->vendedor
               //auxplan:= auto_cup->tipoplan
               tarjetas->(cmpreturn(ddni,,1,.f.))
               clubpref:= clubpref(tarjetas->titular)
	       clubpref:= .f.
	       if clubpref
	          if clubpref->numcarta>=0
		     clubpref:= .f.
	          endif
	       endif
	       //ver tambien si es un cliente de una promocion.
	       //y si esa es la autorizacion que se utilizo para otorgar la promo
	       /*
               cupprom->(dbsetorder(1))
               if cupprom->(dbseek(ddni,.f.)) .and. !en_ajt(tarjetas->titular)
                  if empty(cupprom->cupon)
		     if cupprom->autoriza == dnautor
		        x150:= cupprom->(recno())
		     endif
		  endif
	       endif	
	       */
               // redibujo los gets
               ReDrawGet(getList)
            else
               error("Autorizaci¢n vencida",dtoc(auto_cup->fecha),"Verifique")
            endif
         endif
      endif
   else
      Error("N§ DE AUTORIZACION NO REGISTRADO")
   endif
endif
Return rta


************************************
Function GetCAct()
Local rta:= {}
Cierres->(dbsetorder(1))
Cierres->(dBGoBottom())
While cierres->(!Bof() .and. !cierres->cerrado)
   Cierres->(dBSkip(-1))
EndDo
if cierres->(!Bof())
   Cierres->(dBSkip())
Else
   Cierres->(DBGoTop())
endif
rta:= {cierres->ano,cierres->mes,cierres->feccierre,cierres->fecvenc,cierres->(recno()),cierres->tem,cierres->tna}
Return rta

************************************
Function GetCAnt()
Local rta:= {}
Cierres->(dbsetorder(1))
Cierres->(dBGoBottom())
While cierres->(!Bof() .and. !cierres->cerrado)
   Cierres->(dBSkip(-1))
EndDo
if cierres->(!Bof())
   rta:= {cierres->ano,cierres->mes,cierres->feccierre,cierres->fecvenc,cierres->(recno())}
Else
   Cierres->(DBGoTop())
endif
Return rta

**************************
Function GetFecPago(FEC,CUOT,COM,DPLAN,AUXPLAN,XFORMAPAGO,XCTABANC)
local rta:= fec,rta1
local diap:= 0
Comercio->(cmpReturn(com,,1,.f.))
xFormaPago:= Comercio->formapago
if Empty(xFormaPago)
   xFormaPago:= "EF"
endif
xCtaBanc:= Comercio->ctabanc
if !empty(dplan)
   if c_tarj->(cmpreturn(dplan+str(cuot,2),,1,.f.))
      if xFormaPago=="CH" .or. Comercio->pagoadel <> 0
         rta:= Fec+c_tarj->diaspago
      else
         rta:= Fec+c_tarj->diaspagoE
      endif
   else
      Error("Error en plan de tarjetas","ver planes especiales")
      rta:= ctod('')
   endif
else
   if planTarj->(cmpReturn(Str(com,5)+Str(cuot,2)+AUXPLAN,,1,.f.))
      if planTarj->diaCierre>0
         if plantarj->diacierre > plantarj->diapago
            if Day(FEC)<=planTarj->diaCierre //hasta el dia de cierre
               Rta:= incmonth(aToD({planTarj->diaPago,month(FEC),year(FEC)}),1) //fecha pago el diaPago del mes siguiente
            else
               Rta:= incmonth(aToD({planTarj->diaPago,month(FEC),year(FEC)}),2) //fecha pago el diaPago del mes subsiguiente
            endif
         else
            if Day(FEC)<=planTarj->diaCierre //hasta el dia de cierre
               Rta:= aToD({planTarj->diaPago,month(FEC),year(FEC)}) //fecha pago el diaPago del mes actual
            else
               Rta:= incmonth(aToD({planTarj->diaPago,month(FEC),year(FEC)}),1) //fecha pago el diaPago del mes siguiente
            endif
         endif
      else
         if plantarj->diapago2>0
            While dow(rta)!=planTarj->diaPago2
               rta++
            EndDo
            if xFormaPago=="CH" .or. Comercio->pagoadel <> 0
               rta+=planTarj->diaPago
            else
               rta+=planTarj->diaPagoE
            endif
         else
            if xFormaPago=="CH" .or. Comercio->pagoadel <> 0
               rta+=planTarj->diaPago
            else
               rta+=planTarj->diaPagoE
            endif
         endif
      endif
   else
      if planGral->(cmpReturn(Str(cuot,2)+AUXPLAN,,1,.f.))
         if planGral->diaCierre>0
            if plangral->diaCierre > plangral->diapago
               if Day(FEC)<=planGral->diaCierre //hasta el dia de cierre
                  Rta:= incmonth(aToD({planGral->diaPago,month(FEC),year(FEC)}),1) //fecha pago el diaPago del mes siguiente
               else
                  Rta:= incmonth(aToD({planGral->diaPago,month(FEC),year(FEC)}),2) //fecha pago el diaPago del mes subsiguiente
               endif
            else
               if Day(FEC)<=planGral->diaCierre //hasta el dia de cierre
                  Rta:= aToD({planGral->diaPago,month(FEC),year(FEC)}) //fecha pago el diaPago del mes actual
               else
                  Rta:= incmonth(aToD({planGral->diaPago,month(FEC),year(FEC)}),1) //fecha pago el diaPago del mes siguiente
               endif
            endif
         else
            if planGral->diapago2>0
               While dow(rta)!=planGral->diaPago2
                  rta++
               EndDo
               if xFormaPago=="CH" .or. Comercio->pagoadel <> 0
                  rta+=planGral->diaPago
               else
                  rta+=planGral->diaPagoE
               endif
            else
               if xFormaPago=="CH" .or. Comercio->pagoadel <> 0
                  rta+=planGral->diaPago
               else
                  rta+=planGral->diaPagoE
               endif
            endif
         endif
      else
         Error("Error en plan de tarjetas de Credito","Verifique!!!")
         rta:= ctod('')
      endif
   endif
endif
Return Rta

*******************************
Function diaHabil(f,desp)
Local Rta:=f
if DOW(f)==1 .or. DOW(f)==7
   Rta:= diaHabil(f+desp,desp)
else
   If feriado->(cmpreturn(f,,1,.f.,.t.))
      Rta:= DiaHabil(f+desp,desp)
   Else
      Rta:= f
   Endif
endIf
Return rta

***********************
Function GetUltBoletin()
return param->fBoletin

**************************
Function nombcli(x)
return mae_cli->(cmpReturn(x,{|| nombre },1,.f.))

****************************************************
* INFORME DE CUENTAS CORRIENTES EN TARJ DE CREDITO *
****************************************************

procedure lcuetarj(xdni)
local rx:=28,ry:=14
local pa
private ncodop,nrocrr
private hoja:=1
save screen to pa
fec1=fec2:=myDate()
do while .t.
  dDni:= 0
  cajas(ry-1,rx-2,ry+1,rx+48)
  @ry,rx say "DNI:" color ngetcolor(6) Get dDni Picture "99999999" valid {|| xx:= ayuCli(@dDni) .and. tarjetas->(cmpReturn(dDni,,1,.f.)), Say(mae_cli->nombre) ,xx}
  Read
  if (lastkey()==27)
    exit
  endif
  infCueTar(tarjetas->titular)
  rest scree from pa
enddo
rest scree from pa
return

Procedure InfCueTar(titu)
local pa,abimpr,osel,iord,oreg,dfound,barg
Local hSellados:= 0
Local aAnticipos:= {}
LOCAL H:=1
local btarj:= {|| !PROPIO$NOPROPIO}
save screen to pa
private subtit
osel:=select()
select con_tarj
private t:={},l:={}
go top
do while !eof()
   aadd(l,alltrim(descrip))
   aadd(t,0)
   skip
enddo
aadd(l,"DESC.AUTOM.")
aadd(t,0)
aadd(l,"INT.NO COB.")
aadd(t,0)
auxds3:= 0
sends3:= .f.
////////
aAnticipos:= {}
Cupones->(dbSetOrder(1))
cupones->(dbSeek(str(titu,8),.f.))
while cupones->(!eof() .and. titular==titu)
   if cupones->anticipo>0 
      aAdd(aAnticipos,{cupones->fecpres,cupones->(recno())})
   endif
   cupones->(dbSkip())
enddo

///////
select cta_tarj
iord=indexord()
oreg=recno()
set order to 1
barg:= Str(titu,8)
dfound=cmpreturn(barg,,1,.f.)
if !dfound
    error("Cliente sin datos de","cuenta corriente de tarjeta","en Cart.Act. verifique...")
    rest scree from pa
    select cta_tarj
    set order to iord
    go (oreg)
    select (osel)
    return
endif
StartPrn(,1)
imtittarj(@h,,titu)
dSald:=0
pSald:=0
mSald:=0
mDebe:= 0
mHaber:=0
abimpr:=.f.
fanti:= 1

__pm:= nil
__pagos:= 0

while !EOF() .and. !Abimpr .and. titular==titu

    xxfm:= fecmov
    xxnroliq:= ""
    //buscar si hay anticipos antes de esa fecha....
    for aa:= fanti to len(aAnticipos)
       if aAnticipos[aa,1]<=xxfm
          cupones->(dbgoto(aAnticipos[aa,2]))
          ? cupones->fecpres+" "
	  des:= "C->"+str(cupones->nrocupon,8)
	  des+= " SERVICIOS - REC.ANT."+cupones->recanti
          ?? PadR(AllTrim(des),36)
          ??Transform(cupones->anticipo,"9999999.99")+" "+Transform(cupones->anticipo,"9999999.99")
	  ??Transform(psald,"9999999.99")+"  "
	  fanti:= aa
       else
          exit	  
       endif
    endfor
    fanti++    
    
    while !eof() .and. !AbImpr .and. titular==titu .and. xxfm==fecmov
       ?dtoc(fecmov)+" "
       des=con_tarj->(cmpreturn(cta_tarj->codint,{||alltrim(descrip)},1))
       do case
       case codint==1 //cupon
	 des:= "C->"+str(cupon,8)
	 if cupones->(cmpReturn(cta_tarj->cupon,,2,.f.))
            if cupones->comercio==3000 .and. cupones->plan=="MAR"
               des+= ' PLAN MARTILLERO     P.'+Str(Cupones->Cuotas)
            else
               if Comercio->(cmpReturn(cupones->comercio,,1,.f.))
        	  des+= ' '+Left(Comercio->Nombre,19)+' P.'+Str(Cupones->Cuotas)
               endif
            endif
	 endif
       case codint==2 //pagos
	 des:= alltrim(des)+"->"+allTrim(nrorec)
	 __pagos+= haber-debe

       case codint==3 //sellados
	 des:= alltrim(des)+"->"+allTrim(nroliq)
	 xxnroliq:= nroliq
       case codint==4 //exceso
	 des:= alltrim(des)+"->"+allTrim(nroliq)
       case codint==5 //int,liq
	 des:= alltrim(des)+"->"+allTrim(nroliq)
       case codint==6 //int,cob
         xx:= ""
         if alltrim(userid)=="PUNI"
	    xx:= "PUN."
	 endif
         if alltrim(userid)=="FINAN"
	    xx:= "FIN."
	 endif
	 des:= alltrim(des)+xx+"->"+allTrim(nrorec)
       case codint==7 //debitos
	 des:= alltrim(des)+"->"+allTrim(nroliq)
       case codint==8 //gastos
         if alltrim(userid)=="SGV"
	    des:= "SEGURO ->"+allTrim(nroliq)
	 endif
         if alltrim(userid)=="RES"
	    des:= "RESUMEN ->"+allTrim(nroliq)
	 endif
       case codint==9 //s.ini
       case codint==10 //gastos.rec
	 des:= alltrim(des)+"->"+allTrim(nrorec)
	 __pagos+= haber-debe
       case codint==11 //PASE A ABOGADO
	 if debe<>0
            des:= "REGRESO A EX.JUD."
	 endif
       case codint==12 //descuentos
	 des:= alltrim(des)+"->"+allTrim(nrorec)
         if alltrim(cta_tarj->userid)=="DS3"
	 
   	    if sends3
   	       auxds3-= haber
            endif	    
	 endif    
	 __pagos+= haber-debe
       case codint==13 //ajuste
         if alltrim(cta_tarj->userid)=="SEGURO"
	    des:= "SEGURO DE VIDA PAGADO"
	 endif
	 __pagos+= haber-debe
       endCase
       ?? PadR(AllTrim(des),36)
       if moneda=="D"
	  if round(debe,3)<>0.000
             ??rm(Transform(debe,"9999999.99")+space(11),10)
             msald=msald+debe
             dsald=dsald+debe
             t[codint]+=debe
	  else
             ??rm(space(11)+Transform(haber,"9999999.99"),10)
             msald=msald-haber
             dsald=dsald-haber
             t[codint]-=haber
	  endif
	  ??rm("  "+Transform(dsald,"9999999.99"),10)
       else
	  if round(debe,3)<>0.000
             ??Transform(debe,"9999999.99")+space(11)
             msald=msald+debe
             psald=psald+debe
             t[codint]+=debe
	  else
             ??space(11)+Transform(haber,"9999999.99")
             msald=msald-haber
             psald=psald-haber
             t[codint]-=haber
	  endif
	  ??Transform(psald,"9999999.99")+"  "
       endif
       mDebe+=debe
       mhaber+=haber
       ??" "+Transform(msald,"9999999.99")
     skip
     imtittarj(@h,ObtUltLin()-2,titu)
     if(lastkey()=27,abimpr:=.t.,0)
  enddo
  //buscar si hay algun resumen para esa fecha
  if !empty(xxnroliq)
     if liquida->(cmpreturn(xxnroliq,,1,.f.))
        if __pm<>nil
	   if __pagos<__pm-5 .and. __pm>5
	      ? rm("     ***** NO COMPLETO EL MINIMO **** Falto: $"+str(__pm-__pagos,10,2),5,1)
	   endif
	endif
        ? rm(dtoc(xxfm)+" RESUMEN VTO "+dtoc(liquida->fecvenc)+" $"+alltrim(str(liquida->sald_act,10,2)),12,1)
	if liquida->dsald_act<>0
	   ?? "U$S",alltrim(str(liquida->dsald_act,10,2))
	endif
	?? rm(" PM:%"+alltrim(str(liquida->pagomin,10,2)),12,1)
	?? rm(" $"+alltrim(str(liquida->(sald_act*(pagomin/100)),10,2)),12,1)
        if liquida->compds3>0 .and. myDate()<=liquida->fecvenc 
	  auxds3:= liquida->compds3
	  sends3:= .t.
        endif	
	__pm:= liquida->((sald_act+dsald_act)*(pagomin/100))
	__pagos:= 0
     endif
  endif
enddo
If abimpr
   ClosePrn()
   op:=0
else
     if sends3 .and. round(auxds3,2)<>0
        ? mydate(),padr("PROMO (NO HAY 2 SIN 3)",36)
        ??space(11)+Transform(auxds3,"9999999.99")
        msald=msald-auxds3
        psald=psald-auxds3
        t[len(t)-1]-= auxds3
        ??Transform(psald,"9999999.99")+"  "
        mhaber+= auxds3
        ??" "+Transform(msald,"9999999.99")
     endif
  // sumar punitorios no cobrados
     xxaj:= en_ajt(tarjetas->titular,,tarjetas->ntarj)
     if xxaj .and. t_en_abo()
        ? "----------------- TARJETA EN LEGALES ----------------"
     else
        calc:= CalculosTarj(tarjetas->titular,,,,,,.t.)
        if !empty(calc) .and. !Empty(calc[1])
           ?dtoc(myDate())+" "
           ?? PadR("Intereses a Cobrar $",36)
           ??Transform(calc[1],"9999999.99")+space(11)
           msald=msald+calc[1]
           psald=psald+calc[1]
           t[len(t)]+=calc[1]
           mdebe+=calc[1]
           ??Transform(psald,"9999999.99")+"  "
           ??" "+Transform(msald,"9999999.99")
        endif
        if !empty(calc) .and. !Empty(calc[10])
           ?dtoc(myDate())+" "
           ?? PadR("Intereses a Cobrar u$s",36)
           ??rm(Transform(calc[10],"9999999.99")+space(11),10)
           msald=msald+calc[10]
           dsald=dsald+calc[10]
           t[len(t)]+=calc[10]
           mdebe+=calc[10]
           ??rm("  "+Transform(dsald,"9999999.99"),10)
           ??" "+Transform(msald,"9999999.99")
        endif

        if !empty(calc)

           xPer:= GetCAct()
           xPer[2]++
           if xPer[2]>12
              xPer[2]:= 1
              xPer[1]++
           endif
  	   if defunc->(dbseek(tarjetas->titular,.f.)) .and. defunc->pagado=="S"
	      xCompras:= 0
	      hSellados:= 0
	   else
              xCompras:= fcomprastar(tarjetas->Titular,xPer[2],xPer[1])
              hSellados:= max(Round((xCompras+calc[1]+calc[2]+calc[7])*param->sellado,2),0)
	   endif 
           if hSellados > 0
              ?dtoc(myDate())+" "
              ?? PadR("Sellados Futuros    ",36)
              ??Transform(hsellados,"9999999.99")+space(11)
              msald=msald+hsellados
              psald=psald+hsellados
              t[len(t)]+=hsellados
              mdebe+=hsellados
              ??Transform(psald,"9999999.99")+"  "
              ??" "+Transform(msald,"9999999.99")
            endif
        else
           hSellados:= 0
        endif


        if xxaj
           ? "----------------- TARJETA EN EXTRAJUDICIAL ----------"
        endif
     endif
     ?
     ConsRec(,,tarjetas->titular,.f.)
     GetCAnt()
     if cierres->(!bof())
        mdCierreAct:= cierres->feccierre
        mdCierreNext:= nCierre(mdCierreAct,1)
        xmorat:= GetMoraTarj(tarjetas->titular,mdCierreNext,mdCierreAct)
	if xmorat>0
	   ? "Tarjeta en Mora:",str(xmorat,5)
	endif
     endif
  Eject
  EndPrn()
endif
rest scree from pa
select cta_tarj
set order to iord
go (oreg)
select (osel)
return

Procedure BCInfCueTar(titu)
local pa,abimpr,osel,iord,oreg,dfound,barg
LOCAL H:=1
local btarj:= {|| !PROPIO$NOPROPIO}
save screen to pa
private subtit
osel:=select()
select con_tarj
private t:={},l:={}
go top
do while !eof()
   aadd(l,alltrim(descrip))
   aadd(t,0)
   skip
enddo
aadd(l,"INT.NO COB.")
aadd(t,0)
select bcta_tar
iord=indexord()
oreg=recno()
set order to 1
barg:= Str(titu,8)
dfound=cmpreturn(barg,,1,.f.)
if !dfound
    error("Cliente sin datos de","cuenta corriente de tarjeta","en Cart.Act. verifique...")
    rest scree from pa
    select bcta_tar
    set order to iord
    go (oreg)
    select (osel)
    return
endif
StartPrn(,1)
imtittarj(@h,,titu)
mSald:=0
mDebe:= 0
mHaber:=0
abimpr:=.f.
while !EOF() .and. !Abimpr .and. titular==titu
  ?dtoc(fecmov)+" "
  des=con_tarj->(cmpreturn(bcta_tar->codint,{||alltrim(descrip)},1))
  do case
  case codint==1 //cupon
    des:= "C->"+str(cupon,8)
    if bcupones->(cmpReturn(bcta_tar->cupon,,2,.f.))
       if Comercio->(cmpReturn(bcupones->comercio,,1,.f.))
          des+= ' '+Left(Comercio->Nombre,19)+' P.'+Str(bCupones->Cuotas)
       endif
    endif
  case codint==2 //pagos
    des:= alltrim(des)+"->"+allTrim(nrorec)
  case codint==3 //sellados
    des:= alltrim(des)+"->"+allTrim(nroliq)
  case codint==4 //exceso
    des:= alltrim(des)+"->"+allTrim(nroliq)
  case codint==5 //int,liq
    des:= alltrim(des)+"->"+allTrim(nroliq)
  case codint==6 //int,cob
    des:= alltrim(des)+"->"+allTrim(nrorec)
  case codint==7 //debitos
    des:= alltrim(des)+"->"+allTrim(nroliq)
  case codint==8 //gastos
  case codint==9 //s.ini
  case codint==10 //gastos.rec
    des:= alltrim(des)+"->"+allTrim(nrorec)
  case codint==12 //descuentos
    des:= alltrim(des)+"->"+allTrim(nrorec)
  case codint==13 //ajuste
  endCase
  ?? PadR(AllTrim(des),36)
  if round(debe,3)<>0.000
     ??Transform(debe,"9999999.99")+space(11)
     msald=msald+debe
     t[codint]+=debe
  else
     ??space(11)+Transform(haber,"9999999.99")
     msald=msald-haber
     t[codint]-=haber
  endif
  mDebe+=debe
  mhaber+=haber
  ??Transform(msald,"9999999.99")
  skip
  imtittarj(@h,ObtUltLin()-2,titu)
  if(lastkey()=27,abimpr:=.t.,0)
enddo
If abimpr
   ClosePrn()
   op:=0
else
  // sumar punitorios no cobrados
     if en_ajt_blue(btarjeta->titular,,btarjeta->ntarj)
        ? "----------------- TARJETA EN LEGALES ----------------"
     endif
  Eject
  EndPrn()
endif
rest scree from pa
select bcta_tar
set order to iord
go (oreg)
select (osel)
return



static Procedure imtittarj(hoja,lph,titu)
if lph==nil
      xz4imptit(@hoja,titu)
      return
endif
if !prdev()
   if prow()>lph
      xz4imptit(@hoja,titu)
   endif
endif
return

static procedure xz4imptit(h,titu)
local s
   if h>1
      eject
   endif
   ? nExpande("CUENTA CORRIENTE TARJETA DE CREDITO")
   s="Titular: "+Str(titu)
   subtit="Titular: "+Str(titu)+" - "
   s+=mae_cli->(cmpreturn(titu,{||nombre},1,,.t.))
   s+="     Hoja:"+Transform(h,"999")
   ? s
   ?
   ?empresa
   ? direcc+" "+telef
   ?replicate("-",80)
   ?"  FECHA DESCRIPCION DEL MOVIMIENTO             DEBE      HABER SALDO $/DOL.      SALDO"
   ?REPLICATE("-",80)
   h++
return

procedure testliq()
tarjetas->(dbseek(21901695,.f.))
cierres->(dbgoto(294)) //vto 11/04 cierre 21/03 mesano 03 2014 4.1647
xcierreant:= cierres->feccierre
xvencant:= cierres->fecvenc
dtasaint:= cierres->tem

error(str(dtasaint,10,6))
liquida->(cmpreturn(str(Tarjetas->titular)+str(2014,4)+str(04,2),,2,.f.))
xPagosAnt:= 0
xDPagosAnt:= 0
            if liquida->Titular==tarjetas->titular
               xSald_Ant:= liquida->SALD_ACT
               xDSald_Ant:= liquida->DSALD_ACT
				pap:= liquida->punacup
				pad:= liquida->punacud
				_tasaant:= nil
            else
               xSald_Ant:= 0
               xDSald_Ant:= 0
	       pap:= 0
	       pad:= 0
            endif
error(str(xsald_ant))

cierres->(dbgoto(295))
dfeccierre:= cierres->feccierre
dfecvencim:= cierres->fecvenc
xPagosAnt:= 0
xintCobF:= 0
xintCobP:= 0
xOtrosGastos:= 0
xDescuTarj:= 0
xAjuste:= 0
xDPagosAnt:= 0
xDSald_Ant:= 0
xintCobFD:= 0
xIntCobPD:= 0
xDDescuTarj:= 0
xDAjuste:= 0
_pm:= nil

error(str(xsald_ant))

rInt:= InteresTar(Tarjetas->Titular,xCierreAnt,dFecCierre,xVencAnt,dfecvencim,dtasaint,@xPagosAnt,xSald_Ant,@xintCobF,@xintCobP,@xOtrosGastos,@xDescuTarj,@xAjuste,@xDPagosAnt,xDSald_Ant,@xintCobFD,@xIntCobPD,,@xDDescuTarj,,@xDAjuste,@pap,@pad,_pm,_tasaant)

error("qqq",str(rint[1,1],10,2),str(rint[1,2],10,2))	    
return	    


********************
Function Emite_liq()
local ca:= select()
local xok
local dfeccierre
local dfecvencim
local dtasaint:= (_tem()*1.21)/30 //param->tasa_tar/30
local dmes,dano,dMesAnt,dAnoAnt,xmes,xano,xPer
local scr:= saveScreen()
local xIntCob:=0,xOtrosGastos:= 0,xAjuste:= xDAjuste:= 0
local xtarjcanc
local xfeccanc:= ctod("")
loca ll:= 0
if !n_Login()
   Return
endif
if !Autorizado({"SUPER","SUPLENTE"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
xPer:= GetCAct()
if Empty(xPer)
   Error("No esta cargado el archivo de cierres")
   Return
endif
dmes:= xPer[2]
dano:= xPer[1]
_temact:= cierres->tem //incluye iva
if _temact<=0
   Error("La tasa efectiva mensual esta en cero","no se puede liquidar","llamar al contador")
   Error("La tasa efectiva mensual anterior es de",str(param->tem*1.21,10,4)+" iva incluido","informar al contador")
   if confirm("utilizar tasa anterior ("+str(param->tem*1.21,10,4)+" iva inc.)?",{"No","Si"})==2
      cierres->(nrlock())
      cierres->tem:= param->tem*1.21
      cierres->(ndbunlock())
      cierres->(dbcommit())   
      _temact:= cierres->tem //incluye iva
   else
      Return
   endif
endif
xmes:= dmes
xano:= dano
if cierres->feccierre!=myDate()
   Error("El cierre debe ser realizado el dia",dtoc(cierres->feccierre),"verifique!!!")
   Restore Screen From Scr
   Return
endif
if cierres->cerrado
   Error("El cierre ya fue realizado","verifique!!!")
   Restore Screen From Scr
   Return
endif
Error("Periodo a liquidar: "+dtoc(cierres->feccierre),"Vto: "+dtoc(cierres->fecvenc))
if Confirm("Confirma Operaci¢n:",{"No","Si"})==2
   dfeccierre:= cierres->feccierre
   dfecvencim:= cierres->fecvenc
   dpagomin:= cierres->pagomin
   dmes++
   if dmes>12
      dmes:=1
      dano++
   endif
   cierres->(ordSetFocus(1))
   cierres->(dbSkip(-1))
   if cierres->(!bof())
      xCierreAnt:= cierres->FECCIERRE
      xVencAnt:=   cierres->FECVENC
      _pm:= cierres->pagomin
      _tasaant:= cierres->tem
      cierres->(dbSkip())
   else
      xCierreAnt:= ctod('')
      xVencAnt:=   ctod('')
      _pm:= 100
      error("error en archivo de cierres")
      return
   endif
   // generacion de resumenes
   Tarjetas->(ordSetFocus(2))
   Tarjetas->(dbGoTop())
   lr:= Tarjetas->(LastRec())
   ll:= maxcol()-10
   cr:= 0
   While Tarjetas->(!Eof())
      cr++
      @ 10,05 Say "["+PadR(Replicate('°',ll/lr*cr),ll,' ')+"]" Color "W+"
      @ 11,06 Say Padc(str(tarjetas->titular),ll)
      xleg:= " "
      xAbo:= 0
      xajustarseguro:= .f.
      xnocobrarresumen:= .f.
      xnocobrarseguro:= .f.
      xliquidar:= .f.
      if Tarjetas->DNI==Tarjetas->TITULAR 
         xliquidar:= .t. 
         //ver si no es un fallecido
	 if defunc->(dbseek(tarjetas->titular,.f.))
            xnocobrarseguro:= .t.
	    if defunc->pagado=="S"
	       xnocobrarresumen:= .t.
               xajustarseguro:= .t.
	    endif   
	 endif
      endif
      if xliquidar
         xtarjcanc:= .f.
         xfeccanc:= ctod("")
         xok:= .t.
         if en_Ajt(Tarjetas->Titular,,Tarjetas->nTarj)
            if t_en_abo()
               xleg:= "J"
               xok:= .f.
            else
               xleg:= "E"
            endif
            xAbo:= caj_Tarj->abogado
            xtarjcanc:= !empty(caj_Tarj->cancela)
            xfeccanc:= caj_Tarj->cancela
         endif
         if xok
            if liquida->(cmpreturn(str(Tarjetas->titular)+str(dano,4)+str(dmes,2),,2,.f.))
               // liquidacion ya realizada
               Error("Liquidaci¢n ya realizada",Tarjetas->nTarj,"Verifique!!!")
               tarjetas->(dbSkip())
               Loop 
            endif
            liquida->(cmpreturn(str(Tarjetas->titular)+str(xano,4)+str(xmes,2),,2,.f.))
            xPagosAnt:= 0
            xDPagosAnt:= 0
            if liquida->Titular==tarjetas->titular
               xSald_Ant:= liquida->SALD_ACT
               xDSald_Ant:= liquida->DSALD_ACT
   	       pap:= liquida->punacup
	       pad:= liquida->punacud
            else
               xSald_Ant:= 0
               xDSald_Ant:= 0
	       pap:= 0
	       pad:= 0
            endif
            aCER:= {0,0,0,0} //CERTar(Tarjetas->Titular,dFecVencim) //3 es el monto del cer
            xDCompras:= 0
            xCompDS3:= {}
            xCompras:= ComprasTar(Tarjetas->Titular,dmes,dano,@xDCompras,@xCompDS3,xajustarseguro)
            xCompras-= xDCompras
            xIntCob:= 0
            xIntCobF:= 0
            xIntCobP:= 0
            xDIntCob:= 0
            xIntCobFD:= 0
            xIntCobPd:= 0
            xOtrosGastos:= 0
            xDOtrosGastos:= aCER[3]
            xDescuTarj:= 0
            xDDescuTarj:= 0
            xAjuste:= 0
            xDAjuste:= 0
            rInt:= InteresTar(Tarjetas->Titular,xCierreAnt,dFecCierre,xVencAnt,dfecvencim,dtasaint,@xPagosAnt,xSald_Ant,@xintCobF,@xintCobP,@xOtrosGastos,@xDescuTarj,@xAjuste,@xDPagosAnt,xDSald_Ant,@xintCobFD,@xIntCobPD,,@xDDescuTarj,,@xDAjuste,@pap,@pad,_pm,_tasaant)
            if xtarjcanc
               xInteresesF:= 0
               xDInteresesF:= 0
               xInteresesP:= 0
               xDInteresesP:= 0
            else
               xInteresesF:= rInt[1,1]
               xDInteresesF:= rInt[2,1]
               xInteresesP:= max(rInt[1,2],0)
               xDInteresesP:= max(rInt[2,2],0)
            endif
	    ggc:= 0
            senggc:= .f.
            tDebitos:= 0
            if xleg=="E"
               if debitos->( cmpReturn( dtos(atod({01,dmes,dano}))+Str(tarjetas->titular),,1,.t. ) )
                  While debitos->(!Eof() .and. fecha==atod({01,dmes,dano}) .and. titular==tarjetas->titular)
                     if debitos->codigo==2000
                        tDebitos+= debitos->importe
                     else
                        debitos->(nrlock())
                        arec:= debitos->(getAField2())
                        bajadeb->(PUTAFIELD2(arec,1))
                        bajadeb->(nrlock())
                        bajadeb->fechabaja:= myDate()
                        bajadeb->(dbunlock())
                        bajadeb->(dbcommit())
                        debitos->(nrlock())
                        debitos->(dbDelete())
                        debitos->(dbunlock())
                     endif
                     debitos->(dbSkip())
                  EndDo
               endif
            else
               if debitos->( cmpReturn( dtos(atod({01,dmes,dano}))+Str(tarjetas->titular),,1,.t. ) )
                  While debitos->(!Eof() .and. fecha==atod({01,dmes,dano}) .and. titular==tarjetas->titular)
                     tDebitos+= debitos->importe
                     debitos->(dbSkip())
                  EndDo
               endif
	       if !xnocobrarresumen //son los que tienen seguro pagado
                 if round(xSald_Ant+xDSald_Ant,2)>param->ggc1+5 //antes 20
                  if round(xPagosAnt+xDPagosAnt,2)==0
                     //ver si alguna ves se le cargo el gasto de gestion de cobranza
                     senggc:= .f.
                     cta_tarj->(dbSetOrder(1))
                     cta_tarj->(dbSeek(str(tarjetas->titular),.f.,.t.))
                     while cta_tarj->(!bof() .and. titular==tarjetas->titular)
		        if cta_tarj->codint==2
			   //si hay un pago... tengo que cobrar 15 (param->ggc1)
			   senggc:= .f.
			   exit
			endif
                        if alltrim(cta_Tarj->USERID)=="GGC" .or. alltrim(cta_Tarj->USERID)=="GGA"
			   //si hay un gasto tengo que cobrar 3 (param->ggc)
                           senggc:= .t.
			   exit
                        endif
                        cta_tarj->(dbSkip(-1))
                     enddo
                     if senggc
                        ggc:= param->ggc
                        xOtrosGastos+= param->ggc //3
                     else
                        ggc:= param->ggc1
                        xOtrosGastos+= param->ggc1 //15
                     endif
                  endif
                 endif
	       endif
            endif
            xCompras:= Round(xCompras+tDebitos,2)
	    xmontopremio:= 0
	    /*
	    //ver si hay premios 
	    if !xajustarseguro .and. empty(xleg)
               //me fijo si hay premios...
	       //tengo que ver si hay cupones del mes pasado que 
	       //por cantidad y calidad entran para la promocion
	       //a pagar en proximas liquidaciones si se dan las 
	       //condiciones como por ejemplo una nueva compra
	       //x comercio
  	       xmontopremio:= GetPremioCupon(tarjetas->titular,xCierreAnt)
	    endif
	    */

            hExceso:=0
            if xtarjcanc .or. xajustarseguro
               hExceso:= 0
            else
               if (xCompras+xDCompras)-tarjetas->limcom>0
                  hExceso:= round(((xCompras+xDCompras)-tarjetas->limcom)*param->Exceso,2)
               endif
            endif
	    if xajustarseguro
               hSellados:= 0
               hDSellados:= 0
	    else
               if xtarjcanc
                  if xfeccanc>=ctod("04/07/2002")
		     //si es cancelacion con moratoria no poner sellados
                     hSellados:= max(Round((xCompras+xInteresesF+xInteresesP+xIntCobF+xIntCobP+hExceso+xOtrosGastos)*param->sellado,2),0)
                     hDSellados:= max(Round((xDCompras+xDInteresesF+xDInteresesP+xIntCobFD+xIntCobPD+xDOtrosGastos)*param->sellado,2),0)
                  else
                     hSellados:= 0
                     hDSellados:= 0
                  endif
               else
                  hSellados:= max(Round((xCompras+xInteresesF+xInteresesP+xIntCobF+xIntCobP+hExceso+xOtrosGastos)*param->sellado,2),0)
                  hDSellados:= max(Round((xDCompras+xDInteresesF+xDInteresesP+xIntCobFD+xIntCobPD+xDOtrosGastos)*param->sellado,2),0)
               endif
	    endif
            xmontores:= 0
            hSaldoActual:= Round(xSald_ant-xPagosAnt+xCompras+hSellados+xInteresesF+xInteresesP+xIntCobF+xIntCobP+hExceso+xOtrosGastos+xAjuste-xDescuTarj-xmontopremio,2)
            hDSaldoActual:= Round(xDSald_ant-xDPagosAnt+xDCompras+hDSellados+xDInteresesF+xDInteresesP+xIntCobFD+xIntCobPD+xDOtrosGastos+xDAjuste-xDDescuTarj,2)
            ////

            ///ver si hay que generar descuento
            for jj:= 1 to len(xCompDS3)
               //ver si las 2 liquidaciones anteriores se abono el 50%
               lrec:= liquida->(recno())
               liquida->(dbSetOrder(2))
               liquida->(dbSeek(str(tarjetas->titular+1,8),.t.))
               liquida->(dbSkip(-1))
               xpagook:= .t.
               for xaux:= 1 to xCompDS3[jj,1]-1
                  if liquida->titular==tarjetas->titular
                     if liquida->(sald_act+dsald_act) > 0
                        //ver pagos
                        pagores:= 0
                        Cta_Tarj->(ordSetFocus(1))
                        Cta_Tarj->(cmpReturn(Str(tarjetas->titular,8)+dtos(liquida->feccierre+1),,1,.t.))
                        While Cta_Tarj->(!Eof() .and. Titular==tarjetas->titular .and. fecmov<=liquida->fecvenc)
                           if Cta_Tarj->CodInt==2 .or. Cta_Tarj->CodInt==10 .or. Cta_Tarj->CodInt==13
                              Pagores+= Cta_tarj->(Haber-Debe)
                           endif
                           Cta_Tarj->(dbSkip())
                        EndDo
                        if pagores < liquida->((sald_act+dsald_act)*((pagomin-5)/100)) //para dar margen
                           xpagook:= .f.
                           exit
                        endif
                     endif
                     liquida->(dbSkip(-1))
                  else
                     exit
                  endif
               endfor
               liquida->(dbgoto(lrec))
               if !xpagook
                  //poner a cero todo los planes sig
                  for hh:= jj to len(xCompDS3)
                     xcompds3[hh,2]:= 0
                  endfor
               endif
               // fin
            endfor
            tcompds3:= 0
            for jj:= 1 to len(xCompDS3)
               tcompds3+= xcompds3[jj,2]
            endfor

            gds3:= 0
            if tCompds3>0
               if hSaldoActual <= tCompds3+1
                  //generar un descuento por valor de tCompds3
                  hSaldoActual-= round(tCompds3,2)
                  gds3:= round(tCompds3,2)
               endif
            endif
            ////
	    if xnocobrarresumen
	       xgtores:= 0
	    else
               if gtores->(dbSeek(str(tarjetas->titular,8),.f.,.t.))
                  xgtores:= gtores->importe
               else
                  xgtores:= param->montores
               endif
	    endif   
            if xgtores>0 .and. xleg==" " .and. round(hSaldoActual+hDSaldoActual,2)>=1
               xOtrosGastos += xgtores
               xmontores:= xgtores
               if xtarjcanc
                  if xfeccanc>=ctod("04/07/2002")
                     hSellados:= max(Round((xCompras+xInteresesF+xInteresesP+xIntCobF+xIntCobP+hExceso+xOtrosGastos)*param->sellado,2),0)
                  else
                     hSellados:= 0
                  endif
               else
                  hSellados:= max(Round((xCompras+xInteresesF+xInteresesP+xIntCobF+xIntCobP+hExceso+xOtrosGastos)*param->sellado,2),0)
               endif
               hSaldoActual:= Round(xSald_ant-xPagosAnt+xCompras+hSellados+xInteresesF+xInteresesP+xIntCobF+xIntCobP+hExceso+xOtrosGastos+xAjuste-xmontopremio,2)
            endif
	    if xLeg==" "
	       if xnocobrarseguro
	          xsvok:= .f.
	       else
  	          xsvok:= .t.
                  segvida->(dbsetorder(2))
                  if segvida->(dbseek(tarjetas->titular,.f.)) 
                     if !empty(segvida->fh)
                        xsvok:= .f.
			//solo si tiene seguro rechazado
                     endif
	          else
		     //si no esta en el archivo de seguros de vida
		     //le cobro el seguro igual
		     xsvok:= .t.
                  endif
                  segvida->(dbsetorder(1))
	       endif
               if xsvok
  	          //calcular el seguro de vida....
	          //se calcula sobre el saldo actual del resumen (hSaldoActual + hdSaldoActual) 
	          //sin el sellado (hSellados + hDSellados)
	          //mas las compras futuras
	          //y a ese monto le calculo el 4 por mil si es positivo
	          //y eso es el Seguro de Vida
	          //luego recalculo el sellado y el saldo
		  //a partir de 21/06/2009 es del 4.5 por mil
	          xxMes:= dMes+1
	          xxAno:= dAno
                  if xxMes>12
                     xxMes:= 1
                     xxAno++
                  endif
 	          xCF:= fcomprastar(tarjetas->Titular,xxMes,xxAno)
		    //quitado el 20/09/2016 por resolucion del bcra
	          xSEGVIDA:= 0 //round(max(((hSaldoActual+hDSaldoActual)-(hSellados+hDSellados)+xCF)*0.0045,0),2)
                  if xSegVida>0
		     hSellados+= round(xSEGVIDA*param->sellado,2)
	             hSaldoActual+= xSEGVIDA+round((xSEGVIDA*param->sellado),2)         
                     xOtrosGastos += xSEGVIDA		  
	          endif	        
	       else
	          xSegvida:= 0
	       endif	  
	    else
	       xSegVida:= 0  
	    endif   

            if Round(xCompras+xDCompras,2)!=0 .or. Round(xInteresesF+xInteresesP+xDInteresesF+xDInteresesP,2)!=0 .or. Round((xIntCobF+xIntCobP)+(xIntCobFD+xIntCobPD),2)!=0 .or. Round(xOtrosGastos+xDOtrosGastos,2)!=0 .or. Round(hSaldoActual,2)!=0 .or. Round(hDSaldoActual,2)!=0 .or. Round(xmontopremio,2)!=0
               dNroLiq:= 'B'+AllTrim(GetEnv('SUC'))+'-'+AllTrim(Str(ActRecurso(7)))
               if debitos->( cmpReturn( dtos(atod({01,dmes,dano}))+Str(tarjetas->titular),,1,.t. ) )
                  While debitos->(!Eof() .and. fecha==atod({01,dmes,dano}) .and. titular==tarjetas->titular)
                     debitos->(nRLock())
                     Replace debitos->nroLiq with dNroLiq
                     debitos->(dbSkip())
                  EndDo
               endif
               Start_TTS()
	       if xleg==" "
  	          tcup:= 0
                  Cta_Tarj->(ordSetFocus(1))
                  Cta_Tarj->(cmpReturn(Str(tarjetas->titular,8)+dtos(xCierreAnt+1),,1,.t.))
                  While Cta_Tarj->(!Eof() .and. Titular==tarjetas->titular)
                     if Cta_Tarj->CodInt==1
                        tcup+= Cta_tarj->(Debe-Haber)
                     endif
                     Cta_Tarj->(dbSkip())
                  EndDo
	          getteams(tarjetas->titular,tcup,"",dnroliq)
	       endif
   	       liquida->(nDBAppend())
               replace liquida->USERID       with n_UserId()
               replace liquida->NROLIQ       with dNroLiq
               replace liquida->MES          with dMes
               replace liquida->ANO          with dAno
               replace liquida->FECCIERRE    with dFecCierre
               replace liquida->FECVENC      with dFecVencim
               replace liquida->TASAINT      with _temact  //Param->tasa_Tar
               replace liquida->TITULAR      with tarjetas->titular
               replace liquida->USUARIO      with tarjetas->ntarj
               replace liquida->LIMCOM       with tarjetas->limcom
               replace liquida->SALD_ANT     with xSald_Ant
               replace liquida->DSALD_ANT    with xDSald_Ant
               replace liquida->PAGOS        with xPagosAnt
               replace liquida->DPAGOS       with xDPagosAnt
               replace liquida->COMPRAS      with xCompras
               replace liquida->DCOMPRAS     with xDCompras
  	       replace liquida->PAGOMIN      with dpagomin
               if !xtarjcanc
                  if liquida->((COMPRAS+DCOMPRAS)-LIMCOM)>0
                     replace liquida->EXCESO    with liquida->((COMPRAS+DCOMPRAS)-LIMCOM)*param->Exceso
                  endif
               endif
               replace liquida->INTERESES    with xInteresesF+xInteresesP
               replace liquida->DINTERESES   with xDInteresesF+xDInteresesP
               replace liquida->INTERESCOB   with xIntCobF+xIntCobP
               replace liquida->DINTERESCO   with xIntCobFD+xIntCobPD
               replace liquida->INTF         with xInteresesF
               replace liquida->INTP         with xInteresesP
               replace liquida->INTFD        with xDInteresesF
               replace liquida->INTPD        with xDInteresesP
	       replace liquida->PUNACUP      with pap
	       replace liquida->PUNACUD      with pad
               replace liquida->GASTOS       with xOtrosGastos
               replace liquida->DGASTOS      with xDOtrosGastos
               replace liquida->DESCUENTOS   with xDescuTarj+gds3+xmontopremio
               replace liquida->DDESCUENTO   with xDDescuTarj
               replace liquida->AJUSTE       with xAjuste
               replace liquida->DAJUSTE      with xDAjuste
               replace liquida->COMPDS3      with tCompDS3-gds3
               replace liquida->DESCDS3      with gds3
	       if !xajustarseguro
                  if xtarjcanc
                     if xfeccanc>=ctod("04/07/2002")
                        replace liquida->SELLADOS     with max(liquida->(COMPRAS+INTERESES+INTERESCOB+EXCESO+GASTOS-DESCUENTOS)*param->sellado,0)
                        replace liquida->DSELLADOS    with max(liquida->(DCOMPRAS+DINTERESES+DINTERESCO-DDESCUENTO)*param->sellado,0)
                     endif
                  else
                     replace liquida->SELLADOS     with max(liquida->(COMPRAS+INTERESES+INTERESCOB+EXCESO+GASTOS-DESCUENTOS)*param->sellado,0)
                     replace liquida->DSELLADOS    with max(liquida->(DCOMPRAS+DINTERESES+DINTERESCO-DDESCUENTO)*param->sellado,0)
                  endif
	       endif
               replace liquida->SALD_ACT     with liquida->(SALD_ANT-PAGOS+COMPRAS+SELLADOS+INTERESES+INTERESCOB+EXCESO+GASTOS-DESCUENTOS+AJUSTE)
               replace liquida->DSALD_ACT    with liquida->(DSALD_ANT-DPAGOS+DCOMPRAS+DSELLADOS+DINTERESES+DINTERESCO+DGASTOS-DDESCUENTO+DAJUSTE)
               if liquida->sald_act>0 .or. liquida->dsald_act>0
                  if en_Ajt(Tarjetas->Titular,,Tarjetas->nTarj)
                     caj_tarj->(nrlock())
                     caj_Tarj->cancela:= ctod("")
                  endif
               endif
               // grabar en cta_tarj
               if !Empty(liquida->DGASTOS)  //es el cer
                  cta_Tarj->(ndbAppend())
                  replace cta_Tarj->USERID  with "CER"
                  replace cta_Tarj->TITULAR with tarjetas->titular
                  replace cta_Tarj->DNI     with tarjetas->titular
                  replace cta_Tarj->NTARJ   with tarjetas->nTarj
                  replace cta_Tarj->FECALT  with myDate()
                  replace cta_Tarj->FECMOV  with myDate()
                  replace cta_Tarj->CODINT  with 8
                  replace cta_Tarj->DEBE    with liquida->DGASTOS
                  replace cta_Tarj->HABER   with 0
                  replace cta_Tarj->NROLIQ  with Liquida->nroLiq
                  replace cta_tarj->MONEDA  With "D"
                  imputarj->(ndbappend())
                  imputarj->titular := tarjetas->titular
                  imputarj->ntarj := tarjetas->ntarj
                  imputarj->codint:= 8
                  imputarj->fecha:= myDate()
                  imputarj->Liq:= liquida->nroliq
                  imputarj->venc:= myDate()
                  imputarj->gastos:= liquida->DGASTOS
                  imputarj->moneda:= "D"
               endif
               if ggc>0  //gasto de gestion de cobranza
                  cta_Tarj->(ndbAppend())
                  if senggc
                     replace cta_Tarj->USERID  with "GGC"
                  else
                     replace cta_Tarj->USERID  with "GGA"
                  endif
                  replace cta_Tarj->TITULAR with tarjetas->titular
                  replace cta_Tarj->DNI     with tarjetas->titular
                  replace cta_Tarj->NTARJ   with tarjetas->nTarj
                  replace cta_Tarj->FECALT  with myDate()
                  replace cta_Tarj->FECMOV  with myDate()
                  replace cta_Tarj->CODINT  with 8
                  replace cta_Tarj->DEBE    with ggc
                  replace cta_Tarj->HABER   with 0
                  replace cta_Tarj->NROLIQ  with Liquida->nroLiq
                  replace cta_tarj->MONEDA  With "P"
                  imputarj->(ndbappend())
                  imputarj->titular := tarjetas->titular
                  imputarj->ntarj := tarjetas->ntarj
                  imputarj->codint:= 8
                  imputarj->fecha:= myDate()
                  imputarj->Liq:= liquida->nroliq
                  imputarj->venc:= myDate()
                  imputarj->gastos:= ggc
                  imputarj->moneda:= "P"
               endif
               if xmontores>0
                  cta_Tarj->(ndbAppend())
                  replace cta_Tarj->USERID  with "RES"
                  replace cta_Tarj->TITULAR with tarjetas->titular
                  replace cta_Tarj->DNI     with tarjetas->titular
                  replace cta_Tarj->NTARJ   with tarjetas->nTarj
                  replace cta_Tarj->FECALT  with myDate()
                  replace cta_Tarj->FECMOV  with myDate()
                  replace cta_Tarj->CODINT  with 8
                  replace cta_Tarj->DEBE    with xmontores
                  replace cta_Tarj->HABER   with 0
                  replace cta_Tarj->NROLIQ  with Liquida->nroLiq
                  replace cta_tarj->MONEDA  With "P"
                  imputarj->(ndbappend())
                  imputarj->titular := tarjetas->titular
                  imputarj->ntarj := tarjetas->ntarj
                  imputarj->codint:= 8
                  imputarj->fecha:= myDate()
                  imputarj->Liq:= liquida->nroliq
                  imputarj->venc:= myDate()
                  imputarj->gastos:= xmontores
                  imputarj->moneda:= "P"
               endif
               if xsegvida>0
                  cta_Tarj->(ndbAppend())
                  replace cta_Tarj->USERID  with "SGV"
                  replace cta_Tarj->TITULAR with tarjetas->titular
                  replace cta_Tarj->DNI     with tarjetas->titular
                  replace cta_Tarj->NTARJ   with tarjetas->nTarj
                  replace cta_Tarj->FECALT  with myDate()
                  replace cta_Tarj->FECMOV  with myDate()
                  replace cta_Tarj->CODINT  with 8
                  replace cta_Tarj->DEBE    with xsegvida
                  replace cta_Tarj->HABER   with 0
                  replace cta_Tarj->NROLIQ  with Liquida->nroLiq
                  replace cta_tarj->MONEDA  With "P"
                  imputarj->(ndbappend())
                  imputarj->titular := tarjetas->titular
                  imputarj->ntarj := tarjetas->ntarj
                  imputarj->codint:= 8
                  imputarj->fecha:= myDate()
                  imputarj->Liq:= liquida->nroliq
                  imputarj->venc:= myDate()
                  imputarj->gastos:= xsegvida
                  imputarj->moneda:= "P"
               endif
               if !Empty(liquida->SELLADOS)
                  cta_tarj->(ndbappend())
                  replace cta_tarj->USERID   with n_UserId()
                  Replace cta_tarj->TITULAR  with tarjetas->titular
                  Replace cta_tarj->DNI      with tarjetas->dni
                  Replace cta_tarj->NTARJ    with tarjetas->nTarj
                  Replace cta_tarj->FECMOV   with dfeccierre
                  Replace cta_tarj->FECALT   with dfeccierre
                  Replace cta_tarj->CODINT   with 3
                  Replace cta_tarj->DEBE     with liquida->SELLADOS
                  Replace cta_tarj->NROLIQ   with dNroLiq
                  Replace cta_tarj->MONEDA   with "P"
                  imputarj->(ndbappend())
                  imputarj->titular := tarjetas->titular
                  imputarj->ntarj := tarjetas->ntarj
                  imputarj->codint:= 3
                  imputarj->fecha:= myDate()
                  imputarj->liq:= dNroLiq
                  imputarj->venc:= myDate()
                  imputarj->sellados:= liquida->sellados
                  imputarj->Leg := xleg
                  imputarj->abogado := xAbo
                  imputarj->moneda  := "P"
               endif
               if !Empty(liquida->DSELLADOS)
                  cta_tarj->(ndbappend())
                  replace cta_tarj->USERID   with n_UserId()
                  Replace cta_tarj->TITULAR  with tarjetas->titular
                  Replace cta_tarj->DNI      with tarjetas->dni
                  Replace cta_tarj->NTARJ    with tarjetas->nTarj
                  Replace cta_tarj->FECMOV   with dfeccierre
                  Replace cta_tarj->FECALT   with dfeccierre
                  Replace cta_tarj->CODINT   with 3
                  Replace cta_tarj->DEBE     with liquida->DSELLADOS
                  Replace cta_tarj->NROLIQ   with dNroLiq
                  Replace cta_tarj->MONEDA   with "D"
                  imputarj->(ndbappend())
                  imputarj->titular := tarjetas->titular
                  imputarj->ntarj := tarjetas->ntarj
                  imputarj->codint:= 3
                  imputarj->fecha:= myDate()
                  imputarj->liq:= dNroLiq
                  imputarj->venc:= myDate()
                  imputarj->sellados:= liquida->dsellados
                  imputarj->Leg := xleg
                  imputarj->abogado := xAbo
                  imputarj->moneda  := "D"
               endif
               if !Empty(liquida->EXCESO)
                  cta_tarj->(ndbappend())
                  replace cta_tarj->USERID   with n_UserId()
                  Replace cta_tarj->TITULAR  with tarjetas->titular
                  Replace cta_tarj->DNI      with tarjetas->dni
                  Replace cta_tarj->NTARJ    with tarjetas->nTarj
                  Replace cta_tarj->FECMOV   with dfeccierre
                  Replace cta_tarj->FECALT   with dfeccierre
                  Replace cta_tarj->CODINT   with 4
                  Replace cta_tarj->DEBE     with liquida->EXCESO
                  Replace cta_tarj->NROLIQ   with dNroLiq
                  Replace cta_tarj->MONEDA   with "P"
                  imputarj->(ndbappend())
                  imputarj->titular := tarjetas->titular
                  imputarj->ntarj := tarjetas->ntarj
                  imputarj->codint:= 9
                  imputarj->fecha:= myDate()
                  imputarj->liq:= dnroLiq
                  imputarj->venc:= myDate()
                  imputarj->excesos:= liquida->exceso
                  imputarj->Leg := xleg
                  imputarj->abogado := xAbo
                  imputarj->moneda  := "P"
               endif
               if !Empty(XINTERESESF)
                  cta_tarj->(ndbappend())
                  Replace cta_tarj->TITULAR  with tarjetas->titular
                  Replace cta_tarj->DNI      with tarjetas->dni
                  Replace cta_tarj->NTARJ    with tarjetas->nTarj
                  Replace cta_tarj->FECMOV   with dfeccierre
                  Replace cta_tarj->FECALT   with dfeccierre
                  Replace cta_tarj->CODINT   with 5
                  Replace cta_tarj->DEBE     with XINTERESESF
                  Replace cta_tarj->NROLIQ   with dNroLiq
                  Replace cta_tarj->MONEDA   with "P"
                  replace cta_tarj->USERID   with "FINAN"
                  imputarj->(ndbappend())
                  imputarj->titular := tarjetas->titular
                  imputarj->ntarj := tarjetas->ntarj
                  imputarj->codint:= 5
                  imputarj->fecha:= myDate()
                  imputarj->liq:= dnroLiq
                  imputarj->venc:= myDate()
                  imputarj->punitorios:= XINTERESESF
                  imputarj->Leg := xleg
                  imputarj->abogado := xAbo
                  imputarj->moneda  := "P"
               endif
               if !Empty(XINTERESESP)
                  cta_tarj->(ndbappend())
                  Replace cta_tarj->TITULAR  with tarjetas->titular
                  Replace cta_tarj->DNI      with tarjetas->dni
                  Replace cta_tarj->NTARJ    with tarjetas->nTarj
                  Replace cta_tarj->FECMOV   with dfeccierre
                  Replace cta_tarj->FECALT   with dfeccierre
                  Replace cta_tarj->CODINT   with 5
                  Replace cta_tarj->DEBE     with XINTERESESP
                  Replace cta_tarj->NROLIQ   with dNroLiq
                  Replace cta_tarj->MONEDA   with "P"
                  replace cta_tarj->USERID   with "PUNI"
                  imputarj->(ndbappend())
                  imputarj->titular := tarjetas->titular
                  imputarj->ntarj := tarjetas->ntarj
                  imputarj->codint:= 5
                  imputarj->fecha:= myDate()
                  imputarj->liq:= dnroLiq
                  imputarj->venc:= myDate()
                  imputarj->punitorios:= XINTERESESP
                  imputarj->Leg := xleg
                  imputarj->abogado := xAbo
                  imputarj->moneda  := "P"
               endif
               if !Empty(XDINTERESESF)
                  cta_tarj->(ndbappend())
                  Replace cta_tarj->TITULAR  with tarjetas->titular
                  Replace cta_tarj->DNI      with tarjetas->dni
                  Replace cta_tarj->NTARJ    with tarjetas->nTarj
                  Replace cta_tarj->FECMOV   with dfeccierre
                  Replace cta_tarj->FECALT   with dfeccierre
                  Replace cta_tarj->CODINT   with 5
                  Replace cta_tarj->DEBE     with XDINTERESESF
                  Replace cta_tarj->NROLIQ   with dNroLiq
                  Replace cta_tarj->MONEDA   with "D"
                  replace cta_tarj->USERID   with "FINAN"
                  imputarj->(ndbappend())
                  imputarj->titular := tarjetas->titular
                  imputarj->ntarj := tarjetas->ntarj
                  imputarj->codint:= 5
                  imputarj->fecha:= myDate()
                  imputarj->liq:= dnroLiq
                  imputarj->venc:= myDate()
                  imputarj->punitorios:= XDINTERESESF
                  imputarj->Leg := xleg
                  imputarj->abogado := xAbo
                  imputarj->moneda  := "D"
               endif
               if !Empty(XDINTERESESP)
                  cta_tarj->(ndbappend())
                  Replace cta_tarj->TITULAR  with tarjetas->titular
                  Replace cta_tarj->DNI      with tarjetas->dni
                  Replace cta_tarj->NTARJ    with tarjetas->nTarj
                  Replace cta_tarj->FECMOV   with dfeccierre
                  Replace cta_tarj->FECALT   with dfeccierre
                  Replace cta_tarj->CODINT   with 5
                  Replace cta_tarj->DEBE     with XDINTERESESP
                  Replace cta_tarj->NROLIQ   with dNroLiq
                  Replace cta_tarj->MONEDA   with "D"
                  replace cta_tarj->USERID   with "PUNI"
                  imputarj->(ndbappend())
                  imputarj->titular := tarjetas->titular
                  imputarj->ntarj := tarjetas->ntarj
                  imputarj->codint:= 5
                  imputarj->fecha:= myDate()
                  imputarj->liq:= dnroLiq
                  imputarj->venc:= myDate()
                  imputarj->punitorios:= XDINTERESESP
                  imputarj->Leg := xleg
                  imputarj->abogado := xAbo
                  imputarj->moneda  := "D"
               endif
               if !Empty(Round(tDebitos,2))
                  cta_tarj->(ndbappend())
                  replace cta_tarj->USERID   with n_UserId()
                  Replace cta_tarj->TITULAR  with tarjetas->titular
                  Replace cta_tarj->DNI      with tarjetas->dni
                  Replace cta_tarj->NTARJ    with tarjetas->nTarj
                  Replace cta_tarj->FECMOV   with dfeccierre
                  Replace cta_tarj->FECALT   with dfeccierre
                  Replace cta_tarj->CODINT   with 7
                  Replace cta_tarj->DEBE     with tDebitos
                  Replace cta_tarj->NROLIQ   with dNroLiq
                  Replace cta_tarj->MONEDA   with "P"
                  imputarj->(ndbappend())
                  imputarj->titular := tarjetas->titular
                  imputarj->ntarj := tarjetas->ntarj
                  imputarj->codint:= 4
                  imputarj->fecha:= myDate()
                  imputarj->liq:= dnroLiq
                  imputarj->venc:= myDate()
                  imputarj->capital:= tDebitos
                  imputarj->Leg := xleg
                  imputarj->abogado := xAbo
                  imputarj->moneda  := "P"
               endif
               if gds3>0
                  cta_Tarj->(ndbAppend())
                  replace cta_Tarj->USERID  with "DS3"
                  Replace cta_tarj->TITULAR  with tarjetas->titular
                  Replace cta_tarj->DNI      with tarjetas->dni
                  Replace cta_tarj->NTARJ    with tarjetas->nTarj
                  Replace cta_tarj->FECMOV   with dfeccierre
                  Replace cta_tarj->FECALT   with dfeccierre
                  replace cta_Tarj->CODINT  with 12
                  replace cta_Tarj->DEBE    with 0
                  replace cta_Tarj->HABER   with gds3
                  replace cta_Tarj->NROLIQ  with dnroliq
                  replace cta_tarj->moneda with "P"
               endif
	       if round(xmontopremio,2)<>0
                  cta_Tarj->(ndbAppend())
                  replace cta_Tarj->USERID  with "PREMIO"
                  Replace cta_tarj->TITULAR  with tarjetas->titular
                  Replace cta_tarj->DNI      with tarjetas->dni
                  Replace cta_tarj->NTARJ    with tarjetas->nTarj
                  Replace cta_tarj->FECMOV   with dfeccierre
                  Replace cta_tarj->FECALT   with dfeccierre
                  replace cta_Tarj->CODINT  with 12
                  replace cta_Tarj->DEBE    with 0
                  replace cta_Tarj->HABER   with xmontopremio
                  replace cta_Tarj->NROLIQ  with dnroliq
                  replace cta_tarj->moneda with "P"
	       endif
               if Cup_Item->(cmpReturn(Str(liquida->titular)+Str(liquida->ano)+Str(liquida->mes),,3,.f.))
                  Cup_Item->(ordSetFocus(3))
                  if xajustarseguro
                     bbloque:= {|| Cup_Item->(!Eof() .and. titular==liquida->titular)}
                  else
                     bbloque:= {|| Cup_Item->(!Eof() .and. ano==liquida->ano .and. mes==liquida->mes .and. titular==liquida->titular)}
                  endif
                  While eval(bbloque)
                     cup_Item->(nRLock())
                     if xajustarseguro .and. empty(cup_item->mesliq)
                        Replace cup_Item->nroliq with liquida->nroliq
			Replace cup_item->mesliq with liquida->mes
			Replace cup_item->anoliq with liquida->ano
		     else
                        Replace cup_Item->nroliq with liquida->nroliq
		     endif
                     cup_Item->(dbSkip())
                  endDo
                  Cup_Item->(ordSetFocus(1))
               endif
               ImputaMov(tarjetas->titular,tarjetas->ntarj,0,"",dnroliq,0,,xLeg,xAbo,"P")
               ImputaMov(tarjetas->titular,tarjetas->ntarj,0,"",dnroliq,0,,xLeg,xAbo,"D")
               if gds3<>0
                  //imputar descuentos
                  ImputaDescu(tarjetas->titular,tarjetas->ntarj,gds3,"",dnroliq,0,,xLeg,xAbo,"P")
               endif
               if round(xmontopremio,2)<>0
                  //imputar descuentos
                  ImputaDescu(tarjetas->titular,tarjetas->ntarj,xmontopremio,"",dnroliq,0,,xLeg,xAbo,"P")
               endif
	       if xleg==" "
	          /// cumpleaÃ±os
	          //barrer tarjetas para todos los adicionales
	          c_rn:= tarjetas->(recno())
	          c_or:= tarjetas->(indexord())
	          c_tit:= tarjetas->titular
	          tarjetas->(dbsetorder(2)) //titular
	          tarjetas->(dbseek(c_tit,.f.))
	          _day2:= day(lstday(mydate()))
	          while tarjetas->(!eof() .and. titular==c_tit)
	             mae_cli->(cmpreturn(tarjetas->dni,,1,.f.))
                     if month(mae_cli->fecnac)==month(mydate()) .and.  day(mae_cli->fecnac)>=23 .and. day(mae_cli->fecnac)<=_day2
		        //ver si no se mando antes
			__mandar:= .t.
			ctrlcart->(dbsetorder(3)) //por dni + tipo
			ctrlcart->(dbseek(str(mae_cli->codigo,8)+"CUMPLE  ",.f.))
			while ctrlcart->(!eof() .and. dni==mae_cli->codigo .and. tipocart=="CUMPLE  ")
			   if empty(ctrlcart->email)
			      if ctrlcart->fecha>mydate()-60
			         __mandar:= .f.
			      endif
			   endif
			   ctrlcart->(dbskip())
			enddo
			if __mandar
                           param->(nrlock())
                           c_car:= param->numcarta+1
                           param->numcarta:= c_car
                           param->(dbunlock())
                           param->(dbcommit())
     	                   //agregar a las cartas
                           if tarjetas->endomi
                              Barrios->(CmpReturn(mae_cli->Barrio,{||Descrip}))
                              AddCarta(c_car,mae_cli->codigo,"CUMPLE","",0,tarjetas->titular,mae_cli->domicilio,mae_cli->barrio,mae_cli->codpost,mae_cli->localidad,,,"CUMPLE","CUMPLE",dnroliq)
                           else
                              Barrios->(CmpReturn(tarjetas->Barrio,{||Descrip}))
                              AddCarta(c_car,mae_cli->codigo,"CUMPLE","",0,tarjetas->titular,tarjetas->domicilio,tarjetas->barrio,tarjetas->codpost,tarjetas->localidad,,,"CUMPLE","CUMPLE",dnroliq)
                           endif
			endif
	   	     endif
   	             tarjetas->(dbskip())
                  enddo
	          c_or:= tarjetas->(dbsetorder(c_or))
	          c_rn:= tarjetas->(dbgoto(c_rn))
	          /// fin cumplaÃ±os
	       endif
               end_TTS()
            EndIf
         Endif
      EndIf
      
      tarjetas->(dbSkip())
   EndDo
   Tarjetas->(ordSetFocus(1))
   Liquida->(ordSetFocus(1))
   if cierres->(cmpReturn(Str(xAno,4)+Str(xMes,2),,1,.f.))
      cierres->(nRLock())
      replace cierres->cerrado with .t.
   endif
   dbCommitAll() //nota este proceso fue modificado para no commit y no unlock
   ndbunlockAll() //para que sea mas rapido
endif
restore Screen From Scr
Return nil

Function BorraLiq()
fl:= ctod("21/07/2009")
select liquida
set filter to MES==8 .and. ANO==2009
dbgotop()
while liquida->(!eof())
   dnroliq:= liquida->nroliq
   xtitu:= liquida->titular
   liquida->(nrlock())
   liquida->(dbdelete())
   cta_tarj->(dbseek(str(xtitu,8)+dtos(fl),.f.))
   while cta_tarj->(!eof() .and. titular==xtitu .and. fecmov==fl)
      if cta_tarj->nroliq==dnroliq
         cta_tarj->(nrlock())
	 cta_tarj->(dbdelete())
      endif
      cta_tarj->(dbskip())
   enddo
   imputarj->(dbseek(str(xtitu,8)+dtos(fl),.f.))
   while imputarj->(!eof() .and. titular==xtitu .and. fecha==fl)
      if imputarj->liq==dnroliq
         imputarj->(nrlock())
	 imputarj->(dbdelete())
      endif
      imputarj->(dbskip())
   enddo
   cup_item->(dbsetorder(3))
   cup_item->(dbseek(str(xtitu,8),.f.))
   while cup_item->(!eof() .and. titular==xtitu)
      if cup_item->nroliq==dnroliq
         cup_item->(nrlock())
	 cup_item->nroliq:= ""
      endif
      cup_item->(dbskip())
   enddo
   //falta quitar nroliq en debitos


   liquida->(dbskip())
enddo

Return

********************
Function Imprime_Liq(lPDF)
local ca:= select(),PrintOk
local dmes,dano,rn,dCierreAnt,dVencAnt,dCierreAct
local scr:= saveScreen(),fin
local lpt,xPer,xRecursos,dniDesde:=dniHasta:=0
local cEnviar:= " "
local dVencProx
local _dVencAnt
local dCierreProx
if !n_Login()
   Return
endif
if !Autorizado({"SUPER","SUPLENTE"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
ifnil(@lPDF,.f.)
xPer:= GetCAct()
if Empty(xPer)
   Error("No esta cargado el archivo de cierres")
   Return
endif
dmes:= xPer[2]
dano:= xPer[1]
dano1:= xPer[1]
dmes1:= xPer[2]-1
if dmes1==0
   dmes1:=12
   dano1--
endif
xRecursos:= GetRecurso(7)
if Empty(xRecursos)
   Error("Posible error de Indices","en archivo de recursos.")
   Return
endif
xuci:= 0
lpt:= pLaser //xRecursos[2]
cDonde:= " "
ErrorZ("*** PERIODO ***",Str(dMes,2)+'/'+Str(dAno,4))
if !lPDF
   nRecu(3,10,8,50)
   @ 04,11 Say "DNI.Desde:" Color nGetColor(6) Get DNIDesde Picture "99999999" valid Empty(DNIDesde) .or. mae_cli->(cmpReturn(dnidesde,,1,.f.))
   @ 05,11 Say "DNI.Hasta:" Color nGetColor(6) Get DNIHasta Picture "99999999" valid Empty(DNIHasta) .or. (mae_cli->(cmpReturn(dnidesde,,1,.f.)) .and. dnihasta>=dnidesde)
   @ 06,11 Say "Para Enviar (S/N):" Color nGetColor(6) Get cEnviar Picture "!" valid cEnviar$"SN"
   @ 07,11 Say "[C]entro/[O]tros:" Color nGetColor(6) Get cDonde Picture "!" valid cDonde$"CO"
   Read
else
   nRecu(3,10,8,50)
   @ 04,11 Say "DNI.Desde:" Color nGetColor(6) Get DNIDesde Picture "99999999" valid Empty(DNIDesde) .or. mae_cli->(cmpReturn(dnidesde,,1,.f.))
   @ 05,11 Say "DNI.Hasta:" Color nGetColor(6) Get DNIHasta Picture "99999999" valid Empty(DNIHasta) .or. (mae_cli->(cmpReturn(dnidesde,,1,.f.)) .and. dnihasta>=dnidesde)
   Read
endif
if (lPDF .or. LastKey()!=27) .and. Confirm("Confirma Operaci¢n:",{"Si","No"})==1
   mendesde("IMPRIMIENDO RESUMENES"+if(lpdf," A PDF",""),time())
   xcantcart:= 1
   rn:= cierres->(recno())
   cierres->(ordSetFocus(1))
   cierres->(cmpReturn(str(dano1,4)+str(dmes1,2),,1,.f.))
   cierres->(dbSkip(-1))
   if cierres->(!bof())
      dCierreAnt:= cierres->FECCIERRE
      dVencAnt:=   cierres->FECVENC
      cierres->(dbSkip())
   else
      dCierreAnt:= ctod('')
      dVencAnt:=   ctod('')
   endif
   cierres->(cmpReturn(str(dano,4)+str(dmes,2),,1,.f.))
   dVencProx:= cierres->FECVENC
   dCierreProx:= cierres->FECCIERRE
   cierres->(dbSkip(-1))
   if cierres->(!bof())
      dCierreAct:= cierres->FECCIERRE
      cierres->(dbSkip(-1))
      _dVencAnt:= cierres->FECVENC
      cierres->(dbSkip(2))
   else
      dCierreAct:= ctod('')
      _dVencAnt:= ctod('')
   endif
   cierres->(dbGoto(rn))
   aNoMandar:= {}
   // impresi¢n de resumenes
   Tarjetas->(ordSetFocus(2))
   Tarjetas->(dbGoTop())
   if !empty(dnidesde)
      Tarjetas->(dbseek(dnidesde,.t.))
   endif
   While Tarjetas->(!Eof()) .and. if(empty(dnihasta),.t.,Tarjetas->titular<=dnihasta)
      if Tarjetas->DNI==Tarjetas->TITULAR .and. if(lPDF,.t.,if(cEnviar=="S",tarjetas->resumen,!tarjetas->resumen))
         if liquida->(cmpreturn(str(Tarjetas->titular)+str(dano,4)+str(dmes,2),,2,.f.)) .and. liquida->(sald_Act+dsald_Act)>=1 //3/3/03 antes 0.50
            if !en_AJT(tarjetas->titular,,tarjetas->ntarj)
               mae_cli->(cmpreturn(tarjetas->titular,,1,.f.))
	       if tarjetas->endomi
                  auxibarrio:= mae_cli->barrio
	       else	
                  auxibarrio:= tarjetas->barrio
	       endif
	       if lPDF
                  Print_Liq(,dCierreAnt,dCierreAct,,,"M",dVencProx,dCierreProx,,,,_dVencAnt)
                  __run("pcl2pdf "+getlstport()+" /datos/pdfs/"+strzero(dano,4)+strzero(dmes,2)+"/"+strzero(Tarjetas->titular,8)+".pdf")
    	          ferase(getlstport())
		  mailliq(.f.,.t.)	       
		else
	          if if(cDonde=="C",auxibarrio==1,auxibarrio<>1)
                     if !mae_cli->nomandardo .or. cEnviar=="N"
                        Print_Liq(,dCierreAnt,dCierreAct,,,,dVencProx,dCierreProx,,,,_dVencAnt)
   	                say(" Ultima carta impresa "+str(liquida->cartanum),24,1)
                        xuci:= liquida->cartanum		     
                        xcantcart++
                        if xcantcart==30
                           Error("Inserte 30 cartas mas")
                           xcantcart:= 1
                        endif
                     else
                        aAdd(aNoMandar,tarjetas->titular)
                     endif
	          endif	
	       endif
            endif
         endif
      EndIf
      tarjetas->(dbSkip())
   EndDo
   Tarjetas->(ordSetFocus(1))
   Liquida->(ordSetFocus(1))
   if len(aNoMandar)>0
      Error("Hay "+str(len(aNoMandar),5)+" resumenes","sin imprimir por problemas","con el domicilio")
      H:= 1
      startprn(.f.,1)
      for i:= 1 to len(aNoMandar)
         if h==1 .or. prow()>60
            if h>1
               eject
            endif
            ? "LISTADO DE RESUMENES NO IMPRESOS POR PROBLEMAS CON EL DOMICILIO"
            ? "Fecha de emision:",myDate(),"                   Hoja N§",str(h++,3)
            ?
            ? "DNI      CLIENTE"
         endif
         ? aNoMandar[i],mae_cli->(cmpreturn(aNoMandar[i],{|| nombre},1,.f.))
      endfor
      eject
      endprn(1,.f.)
   endif
   menhasta()
   Error("Ultima Carta Impresa",str(xuci,10))
endif
restore Screen From Scr
Return nil



********************
Function Sobres_NoLiq()
local ca:= select(),PrintOk
local dmes,dano,rn,dCierreAnt,dVencAnt,dCierreAct
local scr:= saveScreen(),fin
local lpt,xPer,xRecursos,dniDesde:=dniHasta:=0
xPer:= GetCAct()
if Empty(xPer)
   Error("No esta cargado el archivo de cierres")
   Return
endif
dmes:= xPer[2]
dano:= xPer[1]
dano1:= xPer[1]
dmes1:= xPer[2]-1
if dmes1==0
   dmes1:=12
   dano1--
endif
xRecursos:= GetRecurso(7)
if Empty(xRecursos)
   Error("Posible error de Indices","en archivo de recursos.")
   Return
endif
lpt:= pLaser //xRecursos[2]
ErrorZ("*** PERIODO ***",Str(dMes,2)+'/'+Str(dAno,4))
nRecu(3,10,6,50)
@ 04,11 Say "DNI.Desde:" Color nGetColor(6) Get DNIDesde Picture "99999999" valid Empty(DNIDesde) .or. mae_cli->(cmpReturn(dnidesde,,1,.f.))
@ 05,11 Say "DNI.Hasta:" Color nGetColor(6) Get DNIHasta Picture "99999999" valid Empty(DNIHasta) .or. (mae_cli->(cmpReturn(dnidesde,,1,.f.)) .and. dnihasta>=dnidesde)
Read
if LastKey()!=27 .and. Confirm("Confirma Operaci¢n:",{"Si","No"})==1
   rn:= cierres->(recno())
   cierres->(ordSetFocus(1))
   cierres->(cmpReturn(str(dano1,4)+str(dmes1,2),,1,.f.))
   cierres->(dbSkip(-1))
   if cierres->(!bof())
      dCierreAnt:= cierres->FECCIERRE
      dVencAnt:=   cierres->FECVENC
      cierres->(dbSkip())
   else
      dCierreAnt:= ctod('')
      dVencAnt:=   ctod('')
   endif
   cierres->(cmpReturn(str(dano,4)+str(dmes,2),,1,.f.))
   cierres->(dbSkip(-1))
   if cierres->(!bof())
      dCierreAct:= cierres->FECCIERRE
      cierres->(dbSkip())
   else
      dCierreAct:= ctod('')
   endif
   cierres->(dbGoto(rn))
   aNoMandar:= {}
   pausa:= 15
   sobresimp:= 0
   // impresi¢n de resumenes
   Tarjetas->(ordSetFocus(2))
   Tarjetas->(dbGoTop())
   if !empty(dnidesde)
      Tarjetas->(dbseek(dnidesde,.t.))
   endif
   While Tarjetas->(!Eof()) .and. if(empty(dnihasta),.t.,Tarjetas->titular<=dnihasta)
      if Tarjetas->DNI==Tarjetas->TITULAR
         if !(liquida->(cmpreturn(str(Tarjetas->titular)+str(dano,4)+str(dmes,2),,2,.f.)) .and. liquida->(sald_Act+dsald_Act)>=1)
            //no liquidado
            xok:= .t.
            if en_AJT(tarjetas->titular,,tarjetas->ntarj)
               xok:= .f.
            else
               //ver seven
               xsexo:= ""
               sevdni:= val(rdni(tarjetas->titular,@xsexo))
               cantseven:= iSeven(sevdni,xsexo,,.t.)
               If cantseven[1]<0 .or. (cantseven[1]+cantseven[2]>0)
                  xok:= .f.
               else
                  mae_cred->(dbSetOrder(1))
                  mae_Cred->(cmpreturn(tarjetas->titular,,1,.f.))
                  operocrs:= .t.
                  while mae_Cred->(!eof() .and. CODSOLIC==tarjetas->titular)
                     if caj_cred->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
                        xok:= .f.
                        exit
                        // si esta o estuvo en legales no sale
                     endif
                     mae_cred->(dbSkip())
                  enddo
                  mae_cred->(dbSetOrder(2))
                  mae_Cred->(cmpreturn(tarjetas->titular,,2,.f.))
                  operocrs:= .t.
                  while mae_Cred->(!eof() .and. CODGARA==tarjetas->titular)
                     if caj_cred->(cmpreturn(mae_cred->(codop+str(nrocred)),,1,.f.))
                        xok:= .f.
                        exit
                        // si esta o estuvo en legales no sale
                     endif
                     mae_cred->(dbSkip())
                  enddo
               EndIf
            endif
            if xok
               mae_cli->(cmpreturn(tarjetas->titular,,1,.f.))
               if !mae_cli->nomandardo
                  if sobresimp >= pausa
                     Error("Inserte "+str(pausa,3)+" sobres mas.")
                     sobresimp:= 0
                  endif
                  //impresion sobre
                  startprint(pChorroTinta,1)
                  SetOrientation(1)
                  marg:= space(50)
                  ?
                  ?
                  ? marg+nNegrita("Se¤ores:")
                  ? marg+nNegrita(mae_cli->nombre)
                  ?
                  ? marg+mae_cli->domicilio
                  if barrios->(cmpreturn(mae_cli->barrio,,1,.f.))
                  ? marg+"Barrio",barrios->descrip
                  endif
                  ? marg+"("+alltrim(str(mae_cli->codpost))+")",mae_cli->localidad
                  SetOrientation(0)
                  endprint()
                  sobresimp++
                  //fin impresion sobre
                  //grabo sobre
                  sobres->(ndbAppend())
                  sobres->dni:= mae_cli->codigo
                  sobres->fecha:= myDate()
                  sobres->hora:= time()
                  sobres->tiposobre:= 1
                  sobres->codsob:= 40
                  sobres->(dbunlock())
                  sobres->(dbCommit())
                  //fin grabo
               endif
            endif
         endif
      EndIf
      tarjetas->(dbSkip())
   EndDo
   Tarjetas->(ordSetFocus(1))
   Liquida->(ordSetFocus(1))
endif
restore Screen From Scr
Return nil

********************
Function Sobres_Liq()
local ca:= select(),PrintOk
local dmes,dano,rn,dCierreAnt,dVencAnt,dCierreAct
local scr:= saveScreen(),fin
local lpt,xPer,xRecursos,dniDesde:=dniHasta:=0
xPer:= GetCAct()
if Empty(xPer)
   Error("No esta cargado el archivo de cierres")
   Return
endif
dmes:= xPer[2]
dano:= xPer[1]
dano1:= xPer[1]
dmes1:= xPer[2]-1
if dmes1==0
   dmes1:=12
   dano1--
endif
xRecursos:= GetRecurso(7)
if Empty(xRecursos)
   Error("Posible error de Indices","en archivo de recursos.")
   Return
endif
lpt:= pLaser //xRecursos[2]
tSobre:= " "
ErrorZ("*** PERIODO ***",Str(dMes,2)+'/'+Str(dAno,4))
nRecu(3,10,7,50)
@ 04,11 Say "DNI.Desde:" Color nGetColor(6) Get DNIDesde Picture "99999999" valid Empty(DNIDesde) .or. mae_cli->(cmpReturn(dnidesde,,1,.f.))
@ 05,11 Say "DNI.Hasta:" Color nGetColor(6) Get DNIHasta Picture "99999999" valid Empty(DNIHasta) .or. (mae_cli->(cmpReturn(dnidesde,,1,.f.)) .and. dnihasta>=dnidesde)
@ 06,11 Say "[S]OBRE/[E]TIQUETAS:" Color nGetColor(6) Get tSobre Picture "!" valid tSobre$"SE"
Read
aCli:= {}
if LastKey()!=27 .and. Confirm("Confirma Operaci¢n:",{"Si","No"})==1
   rn:= cierres->(recno())
   cierres->(ordSetFocus(1))
   cierres->(cmpReturn(str(dano1,4)+str(dmes1,2),,1,.f.))
   cierres->(dbSkip(-1))
   if cierres->(!bof())
      dCierreAnt:= cierres->FECCIERRE
      dVencAnt:=   cierres->FECVENC
      cierres->(dbSkip())
   else
      dCierreAnt:= ctod('')
      dVencAnt:=   ctod('')
   endif
   cierres->(cmpReturn(str(dano,4)+str(dmes,2),,1,.f.))
   cierres->(dbSkip(-1))
   if cierres->(!bof())
      dCierreAct:= cierres->FECCIERRE
      cierres->(dbSkip())
   else
      dCierreAct:= ctod('')
   endif
   cierres->(dbGoto(rn))
   aNoMandar:= {}
   pausa:= 15
   sobresimp:= 0
   // impresi¢n de resumenes
   Tarjetas->(ordSetFocus(2))
   Tarjetas->(dbGoTop())
   if !empty(dnidesde)
      Tarjetas->(dbseek(dnidesde,.t.))
   endif
   While Tarjetas->(!Eof()) .and. if(empty(dnihasta),.t.,Tarjetas->titular<=dnihasta)
      if Tarjetas->DNI==Tarjetas->TITULAR .and. tarjetas->resumen
         if liquida->(cmpreturn(str(Tarjetas->titular)+str(dano,4)+str(dmes,2),,2,.f.)) .and. liquida->(sald_Act+dsald_Act)>=1
            if !en_AJT(tarjetas->titular,,tarjetas->ntarj)
               xpago:= .f.
               cta_Tarj->(dbSetOrder(1))
               cta_tarj->(dbSeek(str(tarjetas->titular)+dtos(liquida->feccierre+1),.t.))  // STR(TITULAR)+DTOS(FECMOV)
               while cta_tarj->(!Eof() .and. titular==tarjetas->titular)
                  if cta_Tarj->codint==2 .or. cta_Tarj->codint==10
                     xpago:= .t.
                     exit
                  endif
                  cta_Tarj->(dbSkip())
               enddo
               mae_cli->(cmpreturn(tarjetas->titular,,1,.f.))
               if !mae_cli->nomandardo .and. !xpago
                  if tSobre=="S"
                     if sobresimp >= pausa
                        Error("Inserte "+str(pausa,3)+" sobres mas.")
                        sobresimp:= 0
                     endif
                     //impresion sobre
                     startprint(pChorroTinta,1)
                     SetOrientation(1)
                     marg:= space(50)
                     ?
                     ?
                     ? marg+nNegrita("Se¤ores:")
                     ? marg+nNegrita(mae_cli->nombre)
                     ?
                     if tarjetas->endomi
                        ? marg+mae_cli->domicilio
                        if barrios->(cmpreturn(mae_cli->barrio,,1,.f.))
                        ? marg+"Barrio",barrios->descrip
                        endif
                        ? marg+"("+alltrim(str(mae_cli->codpost))+")",mae_cli->localidad
                     else
                        ? marg+tarjetas->domicilio
                        if barrios->(cmpreturn(tarjetas->barrio,,1,.f.))
                        ? marg+"Barrio",barrios->descrip
                        endif
                        ? marg+"("+alltrim(str(tarjetas->codpost))+")",tarjetas->localidad
                     endif
                     ? marg+"N§ Int:"+SubStr(Liquida->nroLiq,4)
                     SetOrientation(0)
                     endprint()
                     sobresimp++
                     //fin impresion sobre
                     //grabo sobre
                     sobres->(ndbAppend())
                     sobres->dni:= mae_cli->codigo
                     sobres->fecha:= myDate()
                     sobres->hora:= time()
                     sobres->tiposobre:= 1
                     sobres->codsob:= 35
                     sobres->(dbunlock())
                     sobres->(dbCommit())
                     //fin grabo
                  else
                     aAdd(aCli,{mae_cli->(recno()),SubStr(Liquida->nroLiq,4),tarjetas->(recno())})
                  endif
               endif
            endif
         endif
      EndIf
      tarjetas->(dbSkip())
   EndDo
   Tarjetas->(ordSetFocus(1))
   Liquida->(ordSetFocus(1))
   if tSobre=="E"
      //imprimo etiquetas
      xcol:= 1
      xFila:= 1
      aHoja:= {}
      For i:= 1 to len(acli)
         mae_cli->(dbGoto(aCli[i,1]))
         tarjetas->(dbGoto(aCli[i,3]))
         sobres->(ndbAppend())
         sobres->dni:= mae_cli->codigo
         sobres->fecha:= myDate()
         sobres->hora:= time()
         sobres->tiposobre:= 1
         sobres->codsob:= 36
         if xcol>3
            xcol:= 1
            xFila++
         endif
         if xFila>8
            Error("INSERTE ETIQUETAS EN HP 640")
            startprint(pchorrotinta,1)
            xFila:= 1
            For j:= 1 to min(len(aHoja),63)
               if right(str((j+5)/8,10,2),2)=="00"
                  setComp(.t.)
                  SetNegrita(.t.)
               endif
               for co:= 1 to 3
                  ?? aHoja[j,co]," "
               endfor
               ?
               if j==40
                  ?
               endif
               if right(str((j+5)/8,10,2),2)=="00"
                  SetNegrita(.f.)
                  setComp(.f.)
               endif
            EndFor
            endPrint()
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
         xStr:= padr(mae_cli->nombre,25)
         aHoja[xpos,xCol]:= xstr
         if tarjetas->endomi
            xStr:= padr(mae_cli->domicilio+" /N§ Int:"+SubStr(aCli[i,2],4),53)
            aHoja[xpos+2,xCol]:= xstr
            if barrios->(cmpreturn(mae_cli->barrio,,1,.f.))
               xStr:= padr(barrios->descrip,25)
               aHoja[xpos+3,xCol]:= xstr
               xStr:= padr("("+alltrim(str(mae_cli->codpost))+") "+mae_cli->localidad,25)
               aHoja[xpos+4,xcol]:= xstr
            else
               xStr:= padr("("+alltrim(str(mae_cli->codpost))+") "+mae_cli->localidad,25)
               aHoja[xpos+3,xcol]:= xstr
            endif
         else
            xStr:= padr(tarjetas->domicilio+" /N§ Int:"+SubStr(aCli[i,2],4),53)
            aHoja[xpos+2,xCol]:= xstr
            if barrios->(cmpreturn(tarjetas->barrio,,1,.f.))
               xStr:= padr(barrios->descrip,25)
               aHoja[xpos+3,xCol]:= xstr
               xStr:= padr("("+alltrim(str(tarjetas->codpost))+") "+tarjetas->localidad,25)
               aHoja[xpos+4,xcol]:= xstr
            else
               xStr:= padr("("+alltrim(str(tarjetas->codpost))+") "+tarjetas->localidad,25)
               aHoja[xpos+3,xcol]:= xstr
            endif
         endif
         xCol++
      endFor
      if len(aHoja)>=1
         Error("INSERTE ETIQUETAS EN HP 640")
         startprint(pchorrotinta,1)
         For j:= 1 to min(len(aHoja),63)
            if right(str((j+5)/8,10,2),2)=="00"
               setComp(.t.)
               SetNegrita(.t.)
            endif
            for co:= 1 to 3
               ?? aHoja[j,co]," "
            endfor
            ?
            if j==40
               ?
            endif
            if right(str((j+5)/8,10,2),2)=="00"
               SetNegrita(.f.)
               setComp(.f.)
            endif
         EndFor
         EndPrint()
      endif
   endif
endif
restore Screen From Scr
Return nil



********************
Function CtrlResEnv()
local ca:= select(),PrintOk
local dmes,dano,rn,dCierreAnt,dVencAnt,dCierreAct
local scr:= saveScreen(),fin
local lpt,xPer,xRecursos,dniDesde:=dniHasta:=0
xPer:= GetCAct()
if Empty(xPer)
   Error("No esta cargado el archivo de cierres")
   Return
endif
dmes:= xPer[2]
dano:= xPer[1]
dano1:= xPer[1]
dmes1:= xPer[2]-1
if dmes1==0
   dmes1:=12
   dano1--
endif
xRecursos:= GetRecurso(7)
if Empty(xRecursos)
   Error("Posible error de Indices","en archivo de recursos.")
   Return
endif
lpt:= pLaser //xRecursos[2]
ErrorZ("*** PERIODO ***",Str(dMes,2)+'/'+Str(dAno,4))
if Confirm("Confirma Operaci¢n:",{"Si","No"})==1
   aLiq:= {}
   StartPrn(,1)
   rn:= cierres->(recno())
   cierres->(ordSetFocus(1))
   cierres->(cmpReturn(str(dano1,4)+str(dmes1,2),,1,.f.))
   cierres->(dbSkip(-1))
   if cierres->(!bof())
      dCierreAnt:= cierres->FECCIERRE
      dVencAnt:=   cierres->FECVENC
      cierres->(dbSkip())
   else
      dCierreAnt:= ctod('')
      dVencAnt:=   ctod('')
   endif
   cierres->(cmpReturn(str(dano,4)+str(dmes,2),,1,.f.))
   cierres->(dbSkip(-1))
   if cierres->(!bof())
      dCierreAct:= cierres->FECCIERRE
      cierres->(dbSkip())
   else
      dCierreAct:= ctod('')
   endif
   cierres->(dbGoto(rn))
   aNoMandar:= {}
   // impresi¢n de resumenes
   Tarjetas->(ordSetFocus(2))
   Tarjetas->(dbGoTop())
   While Tarjetas->(!Eof())
      if Tarjetas->DNI==Tarjetas->TITULAR
         if liquida->(cmpreturn(str(Tarjetas->titular)+str(dano,4)+str(dmes,2),,2,.f.)) .and. liquida->(sald_Act+dsald_Act)>=1
            if !en_AJT(tarjetas->titular,,tarjetas->ntarj)
               xpago:= .f.
               cta_tarj->(dbSeek(str(tarjetas->titular)+dtos(liquida->feccierre+1),.t.))  // STR(TITULAR)+DTOS(FECMOV)
               while cta_tarj->(!Eof() .and. titular==tarjetas->titular)
                  if cta_Tarj->codint==2 .or. cta_Tarj->codint==10
                     xpago:= .t.
                     exit
                  endif
                  cta_Tarj->(dbSkip())
               enddo
               aAdd(aLiq,{val(substr(liquida->nroliq,4)),liquida->(recno()),xpago,mae_cli->(cmpreturn(tarjetas->titular,{|| nombre},1,.f.))})
            endif
         endif
      EndIf
      tarjetas->(dbSkip())
   EndDo
   h:= 1
   Tarjetas->(ordSetFocus(1))
   Liquida->(ordSetFocus(1))
   aLiq:= aSort(aLiq,,,{|x,y| x[1] < y[1]}) //por numero
   //aLiq:= aSort(aLiq,,,{|x,y| x[4] < y[4]}) //por nombre
   i:= 1
   While i <= len(aLiq)
      if h==1 .or. prow()>60
         if h>1
            eject
         endif
         ? nNegrita(Empresa)
         ? "Control de Envios de Resumenes de Tarjeta",myDate(),"  N§",str(h++,3)
         SetComp(.t.)
         ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
         ? "  N§ Int. Pag DNI     NOMBRE                                        N§ Int. Pag DNI     NOMBRE                                    "
         ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
          //1234567890 1 12345678 1234567890123456789012345678901234567890 12 1234567890 1 12345678 1234567890123456789012345678901234567890 1
         SetComp(.f.)
      endif
      Liquida->(dbGoto(aLiq[i,2]))
      mae_cli->(cmpreturn(liquida->titular,,1,.f.))
      SetComp(.t.)
      ? Str(aLiq[i,1],10),if(aLiq[i,3],"P"," "),liquida->titular,mae_cli->nombre
      if mae_cli->nomandardo
         ?? " * "
      else
         ?? "   "
      endif
      i++
      if i<=len(aLiq)
         Liquida->(dbGoto(aLiq[i,2]))
         mae_cli->(cmpreturn(liquida->titular,,1,.f.))
         ?? Str(aLiq[i,1],10),if(aLiq[i,3],"P"," "),liquida->titular,mae_cli->nombre
         if mae_cli->nomandardo
            ?? " *"
         else
            ?? "  "
         endif
         i++
      endif
      SetComp(.f.)
   EndDo
   Eject
   EndPrn()
endif
restore Screen From Scr
Return nil

********************
Function Imprime_1Liq(especial)
local ca:= select(),PrintOk
local dmes,dano,rn,dCierreAnt,dVencAnt,dCierreAct
local scr:= saveScreen(),fin
local lpt,xPer,xRecursos,dniDesde:=dniHasta:=0
local btarj:= {|| !PROPIO$NOPROPIO}
local dVencProx,dCierreProx,_dvencant
if !n_Login()
   Return
endif
if !Autorizado({"SUPER","SUPLENTE"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
ifnil(@especial,.f.)
impres:= " "
While .t.
   xPer:= GetCAct()
   if Empty(xPer)
      Error("No esta cargado el archivo de cierres")
      Return
   endif
   dmes:= xPer[2]
   dano:= xPer[1]
   xRecursos:= GetRecurso(7)
   if Empty(xRecursos)
      Error("Posible error de Indices","en archivo de recursos.")
      Return
   endif
   lpt:= pLaser //xRecursos[2]
   nRecu(3,10,8,50)
   @ 04,11 Say "DNI:" Color nGetColor(6) Get DNIDesde Picture "99999999" valid mae_cli->(cmpReturn(dnidesde,,1,.f.))
   @ 05,11 Say "MES:" Color nGetColor(6) Get dMes Picture "99" valid rangos(dMes,1,12)
   @ 06,11 Say "A¥O:" Color nGetColor(6) Get dAno Picture "9999"
   @ 07,11 Say "[P]ANTALLA/[I]MPRESORA:" Color nGetColor(6) Get impres Picture "!" valid impres$"PIM"
   Read
   if lastkey()==27
      exit
   endif
   If mae_Cli->nomandardo
      Error("No mandar resumen al domicilio","Verifique domicilios")
   endif
   if Confirm("Confirma Operaci¢n:",{"Si","No"})==1
      dano1:= dano
      dmes1:= dmes-1
      if dmes1==0
         dmes1:=12
         dano1--
      endif
      rn:= cierres->(recno())
      cierres->(ordSetFocus(1))
      cierres->(cmpReturn(str(dano1,4)+str(dmes1,2),,1,.f.))
      rn1:= cierres->(recno())
      cierres->(dbSkip(-1))
      if cierres->(!bof())
         dCierreAnt:= cierres->FECCIERRE
         dVencAnt:=   cierres->FECVENC
         cierres->(dbSkip())
      else
         dCierreAnt:= ctod('')
         dVencAnt:=   ctod('')
      endif
      cierres->(cmpReturn(str(dano,4)+str(dmes,2),,1,.f.))
      dVencProx:= cierres->FECVENC
      dCierreProx:= cierres->FECCIERRE
      cierres->(dbSkip(-1))
      if cierres->(!bof())
         dCierreAct:= cierres->FECCIERRE
         cierres->(dbSkip(-1))
         _dVencAnt:= cierres->FECVENC
         cierres->(dbSkip(2))
      else
         dCierreAct:= ctod('')
         _dVencAnt:= ctod('')
      endif
      cierres->(dbGoto(rn))
      // impresi¢n de resumenes
      Tarjetas->(ordSetFocus(2))
      Tarjetas->(dbseek(dnidesde,.t.))
      While Tarjetas->(!Eof()) .and. Tarjetas->titular==dnidesde
         if Tarjetas->DNI==Tarjetas->TITULAR .and. tarjetas->(eval(btarj))
            if liquida->(cmpreturn(str(Tarjetas->titular)+str(dano,4)+str(dmes,2),,2,.f.))
               Print_Liq(,dCierreAnt,dCierreAct,,,impres,dVencProx,dCierreProx,,,,_dVencAnt,especial)
               if impres=="M"
	          __run("pcl2pdf "+getlstport()+" /datos/pdfs/"+strzero(Tarjetas->titular,8)+strzero(dano,4)+strzero(dmes,2)+".pdf")
		  ferase(getlstport())
	       endif
	    else
		if especial
		    cierres->(dbgoto(rn1))
		    sinliq:= {dmes,dano,tarjetas->titular,cierres->feccierre,dtos(cierres->fecvenc),cierres->pagomin,cierres->fecvenc,tarjetas->limcom,cierres->tem}
		    cierres->(dbgoto(rn))
            	    Print_Liq(,dCierreAnt,dCierreAct,,,impres,dVencProx,dCierreProx,,,,_dVencAnt,especial,sinliq)
		endif
	    endif
         EndIf
         tarjetas->(dbSkip())
      EndDo
      Tarjetas->(ordSetFocus(1))
      Liquida->(ordSetFocus(1))
   endif
enddo
restore Screen From Scr
Return nil

Function en_AJT(titu,fec,xtarj)
local rta:= .f.
local btarj
btarj:= {|| !PROPIO$NOPROPIO}
ifnil(@fec,myDate())
CAJ_Tarj->(ordSetFocus(1))
CAJ_Tarj->(cmpReturn(titu+1,,1,.t.))
CAJ_Tarj->(dbSkip(-1))
if CAJ_Tarj->titular==titu
   rta:= .t.
   if !empty(caj_Tarj->cancela)
      if xtarj<>nil
         if val(substr(caj_tarj->ntarj,4,2))<50
	    //si la que fue a legales es 00 o 01 etc
	    if val(substr(xtarj,4,2))>=50
	       //y la que estoy controlando es 50 0 51 etc
	       //entonces no esta en legales
	       rta:= .f.
	    endif	
	 else
            if val(substr(caj_tarj->ntarj,4,2))<val(substr(xtarj,4,2))
	       rta:= .f.
	    endif	
	 endif
      endif	
   endif
else
   //mando al eof()
   caj_tarj->(dbGoto(lastrec()+1))
endif
Return rta

function T_en_Abo()
return !str(caj_tarj->abogado,1)$"045"

Function en_AJT_Blue(titu,fec,xtarj)
local rta:= .f.
ifnil(@fec,myDate())
bCAJ_Tar->(ordSetFocus(1))
bCAJ_Tar->(cmpReturn(titu+1,,1,.t.))
bCAJ_Tar->(dbSkip(-1))
if bCAJ_Tar->titular==titu
   ifnil(@xTarj,bcaj_tar->ntarj)
   rta:= .t.
   if !empty(bcaj_Tar->cancela)
      rta:= .f.
      if bcaj_tar->ntarj==xTarj
         rta:=.t.
      endif
   endif
else
   //mando al eof()
   bcaj_tar->(dbGoto(lastrec()+1))
endif
Return rta


Function Ctrl_tarjeta(titu,fec)
local rta1:= {ctod(''),ctod(''),ctod(''),ctod(''),ctod('')}
local rta2:= {.f.,.f.,.f.,.f.,.f.}
if Ctrl_tar->(cmpReturn(str(titu,8),,1,.f.))
   While Ctrl_Tar->(!Eof() .and. Titular==Titu)
      do case
         case ctrl_Tar->estado==1 //seven
            if ctrl_tar->fecing>rta1[1] .and. ctrl_tar->fecing<=fec
               rta1[1]:= ctrl_tar->fecing
               rta2[1]:= .t.
            endif
            if ctrl_tar->fecegr>rta1[1] .and. ctrl_tar->fecegr<=fec
               rta1[1]:= ctrl_tar->fecegr
               rta2[1]:= .f.
            endif
         case ctrl_Tar->estado==2 //extrajudi
            if ctrl_tar->fecing>rta1[2] .and. ctrl_tar->fecing<=fec
               rta1[2]:= ctrl_tar->fecing
               rta2[2]:= .t.
            endif
            if ctrl_tar->fecegr>rta1[2] .and. ctrl_tar->fecegr<=fec
               rta1[2]:= ctrl_tar->fecegr
               rta2[2]:= .f.
            endif
         case ctrl_Tar->estado==3 //jucio
            if ctrl_tar->fecing>rta1[3] .and. ctrl_tar->fecing<=fec
               rta1[3]:= ctrl_tar->fecing
               rta2[3]:= .t.
            endif
            if ctrl_tar->fecegr>rta1[3] .and. ctrl_tar->fecegr<=fec
               rta1[3]:= ctrl_tar->fecegr
               rta2[3]:= .f.
            endif
         case ctrl_Tar->estado==4 //incobrable
            if ctrl_tar->fecing>rta1[4] .and. ctrl_tar->fecing<=fec
               rta1[4]:= ctrl_tar->fecing
               rta2[4]:= .t.
            endif
            if ctrl_tar->fecegr>rta1[4] .and. ctrl_tar->fecegr<=fec
               rta1[4]:= ctrl_tar->fecegr
               rta2[4]:= .f.
            endif
         case ctrl_Tar->estado==5 //cancela
            if ctrl_tar->fecing>rta1[5] .and. ctrl_tar->fecing<=fec
               rta1[5]:= ctrl_tar->fecing
               rta2[5]:= .t.
            endif
            if ctrl_tar->fecegr>rta1[4] .and. ctrl_tar->fecegr<=fec
               rta1[5]:= ctrl_tar->fecegr
               rta2[5]:= .f.
            endif
      endcase
      Ctrl_tar->(dbSkip())
   EndDo
endif
Return rta2


Procedure GrabaCarta()
CartaRen->(ndbAppend())
CartaRen->codop   := mae_cred->codop
CartaRen->nrocred := mae_cred->nrocred
CartaRen->fecha   := myDate()
Return

Procedure PrnCarta()
StartPrint(pLaser,1)
Mae_Cli->(cmpreturn(mae_cred->codsolic,,1,.f.))
?
?
? nExpande("Facil S.A."),nComprime("                                       Av. Olmos 20 2§ Subsuelo Local A,B y C - Cordoba - Argentina")
? Space(30),                                                nComprime("          Tel.: 351-5551330 - Email: facil@arnet.com.ar")
? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
? nNegrita("Pr‚stamos personales")
?
?
?
? "                                           CORDOBA, NOVIEMBRE DE 2001"
?
? "  ESTIMADO:",mae_cli->nombre
?
? "  DOMICILIO:",mae_cli->Domicilio
? "  BARRIO...:",barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))
? "  LOCALIDAD:",mae_cli->localidad
? "  COD.POST.:",mae_cli->codpost
?
? "  ASUNTO CREDITO:",mae_cred->(alltrim(codop)+"-"+alltrim(str(nrocred)))
setlpi(4)
setTimes(.t.,18)
? chr(27)+"(s1S"
?
?
? "    De nuestra consideraci¢n:"
?
?
? "                                Nos dirigimos a Usted a los efectos de informar-"
? "    le que su cr‚dito de referencia le queda  unicamente "+str(mae_cred->cuotadeu,2)+" cuotas  para"
? "    ser cancelado."
?
? "                                El motivo  de  la presente  es  manifestarle  que"
? "    para nosotros ha sido un verdadero placer poder contar  con  Usted"
? "    como cliente."
?
? "                                Por ello le ofrecemos YA, un cr‚dito a su medi-"
? "    da y hasta el monto de su sueldo neto, descontando  las  cuotas que"
? "    tengan pendientes de su credito actual con un importante  bonifica-"
? "    ci¢n por PRONTO PAGO"
?
? "                                Acerquese por nuestras oficinas  con  su £ltimo"
? "    recibo de sueldo y DNI, y obtendr  su pr‚stamo en el acto  ASI DE"
? "    FACIL!!!"
?
? "                                Reclame sin costo alguno su tarjeta FACIL CARD"
?
?
? "                                                  MATILDE BEJAR"
? "                                                    DIRECTORA"
? chr(27)+"(s0S"
setlpi(6)
setTimes(.f.)
Eject
EndPrint()
Return

********************
Function Res_Liq()
local ca:= select(),PrintOk
local dmes,dano
local scr:= saveScreen()
local lpt,xPer,liqDesde:=liqHasta:=Space(14),xDeta:= " ",h
local dtasaint:= (_tem()*1.21)/30 //param->tasa_tar/30
local xVencAnt
local xCierreAnt
local dfeccierre
local dfecvencim



local   xCANT_TARJ:= 0
local   xSALD_ANT:= 0
local   xEXCESO:= 0
local   xPAGOS:= 0
local   xCOMPRAS:= 0
local   xSELLADOS:= 0
local   xINTERESCOB:= 0
local   xINTERESES:= 0
local   xDESCUENTOS:= 0
local   xDDESCUENTOS:= 0
local   xSALD_ACT:= 0
local   xGASTOS:= 0
local   xAJUSTE:= 0
local   xDAJUSTE:= 0
local   xDSALD_ANT:= 0
local   xDPAGOS:= 0
local   xDCOMPRAS:= 0
local   xDSELLADOS:= 0
local   xDINTERESCOB:= 0
local   xDINTER:= 0
local   xDSALD_ACT:= 0
local   xDGASTOS:= 0

local   xnCANT_TARJ:= 0
local   xnSALD_ANT:= 0
local   xnEXCESO:= 0
local   xnPAGOS:= 0
local   xnCOMPRAS:= 0
local   xnSELLADOS:= 0
local   xnINTERESCOB:= 0
local   xnINTERESES:= 0
local   xnDESCUENTOS:= 0
local   xnDDESCUENTOS:= 0
local   xnSALD_ACT:= 0
local   xnGASTOS:= 0
local   xnAJUSTE:= 0
local   xnDAJUSTE:= 0
local   xnDSALD_ANT:= 0
local   xnDPAGOS:= 0
local   xnDCOMPRAS:= 0
local   xnDSELLADOS:= 0
local   xnDINTERESCOB:= 0
local   xnDINTER:= 0
local   xnDSALD_ACT:= 0
local   xnDGASTOS:= 0

local   xfCANT_TARJ:= 0
local   xfSALD_ANT:= 0
local   xfEXCESO:= 0
local   xfPAGOS:= 0
local   xfCOMPRAS:= 0
local   xfSELLADOS:= 0
local   xfINTERESCOB:= 0
local   xfINTERESES:= 0
local   xfDESCUENTOS:= 0
local   xfDDESCUENTOS:= 0
local   xfSALD_ACT:= 0
local   xfGASTOS:= 0
local   xfAJUSTE:= 0
local   xfDAJUSTE:= 0
local   xfDSALD_ANT := 0
local   xfDPAGOS:= 0
local   xfDCOMPRAS:= 0
local   xfDSELLADOS:= 0
local   xfDINTERESCOB:= 0
local   xfDINTER:= 0
local   xfDSALD_ACT:= 0
local   xfDGASTOS:= 0

if !n_Login()
   Return
endif
if !Autorizado({"SUPER","SUPLENTE"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif

xPer:= GetCAnt()

dfeccierre:= cierres->feccierre
dfecvencim:= cierres->fecvenc
cierres->(ordSetFocus(1))
cierres->(dbSkip(-1))
if cierres->(!bof())
   xCierreAnt:= cierres->FECCIERRE
   xVencAnt:=   cierres->FECVENC
   cierres->(dbSkip())
else
   xCierreAnt:= ctod('')
   xVencAnt:=   ctod('')
endif

error(dtoc(dfeccierre),dtoc(xCierreAnt))

xPer:= GetCAct()
if Empty(xPer)
   Error("No esta cargado el archivo de cierres")
   Return
endif
dmes:= xPer[2]
dano:= xPer[1]
ErrorZ("*** PERIODO ***",Str(dMes,2)+'/'+Str(dAno,4))
nRecu(3,10,6,50)
xDeta:= "N"
xAct:= "A"
if Confirm("Confirma Operaci¢n:",{"Si","No"})==1
   ddMes:= dMes
   ddAno:= dAno
   ddMes--
   if ddMes==0
      ddMes:= 12
      ddAno--
   endif
   h:= 1
   xReactiva:= .f.
   xRetorno:= 0
   xDRetorno:= 0
   xCANT_TARJ:= 0
   xSALD_ANT:= 0
   xS2PASE:= 0
   xS2DPASE:= 0
   xS3PASE:= 0
   xS3DPASE:= 0
   xxS2PASE:= 0
   xxS2DPASE:= 0
   xxS3PASE:= 0
   xxS3DPASE:= 0
   xxS4PASE:= 0
   xxS4DPASE:= 0
   xEXCESO:= 0
   xPAGOS:= 0
   xCOMPRAS:= 0
   xSELLADOS:= 0
   xINTERESCOB:= 0
   xINTERESES:= 0
   xDESCUENTOS:= 0
   xDDESCUENTOS:= 0
   xSALD_ACT:= 0
   xGASTOS:= 0
   xAJUSTE:= 0
   xDAJUSTE:= 0
   xDSALD_ANT:= 0
   xDPAGOS:= 0
   xDCOMPRAS:= 0
   xDSELLADOS:= 0
   xDINTERESCOB:= 0
   xDINTER:= 0
   xDSALD_ACT:= 0
   xDGASTOS:= 0
   x2CANT_TARJ:= 0
   x2SALD_ANT:= 0
   x2EXCESO:= 0
   x2PAGOS:= 0
   x2COMPRAS:= 0
   x2SELLADOS:= 0
   x2INTERESCOB:= 0
   x2INTERESES:= 0
   x2DESCUENTOS:= 0
   x2DDESCUENTOS:= 0
   x2SALD_ACT:= 0
   x2GASTOS:= 0
   x2DGASTOS:= 0
   x2AJUSTE:= 0
   x2DAJUSTE:= 0
   x2DSALD_ANT:= 0
   x2DPAGOS:= 0
   x2DCOMPRAS:= 0
   x2DSELLADOS:= 0
   x2DINTERESCOB:= 0
   x2DINTER:= 0
   x2DSALD_ACT:= 0
   xn1CANT_TARJ:= 0
   xn1SALD_ANT:= 0
   xn1EXCESO:= 0
   xn1PAGOS:= 0
   xn1COMPRAS:= 0
   xn1SELLADOS:= 0
   xn1INTERESCOB:= 0
   xn1INTERESES:= 0
   xn1DESCUENTOS:= 0
   xn1DDESCUENTOS:= 0
   xn1SALD_ACT:= 0
   xn1GASTOS:= 0
   xn1DGASTOS:= 0
   xn1AJUSTE:= 0
   xn1DAJUSTE:= 0
   xn1DSALD_ANT:= 0
   xn1DPAGOS:= 0
   xn1DCOMPRAS:= 0
   xn1DSELLADOS:= 0
   xn1DINTERESCOB:= 0
   xn1DINTER:= 0
   xn1DSALD_ACT:= 0

   xn2CANT_TARJ:= 0
   xn2SALD_ANT:= 0
   xn2EXCESO:= 0
   xn2PAGOS:= 0
   xn2COMPRAS:= 0
   xn2SELLADOS:= 0
   xn2INTERESCOB:= 0
   xn2INTERESES:= 0
   xn2DESCUENTOS:= 0
   xn2DDESCUENTOS:= 0
   xn2SALD_ACT:= 0
   xn2GASTOS:= 0
   xn2DGASTOS:= 0
   xn2AJUSTE:= 0
   xn2DAJUSTE:= 0
   xn2DSALD_ANT:= 0
   xn2DPAGOS:= 0
   xn2DCOMPRAS:= 0
   xn2DSELLADOS:= 0
   xn2DINTERESCOB:= 0
   xn2DINTER:= 0
   xn2DSALD_ACT:= 0

   xn3CANT_TARJ:= 0
   xn3SALD_ANT:= 0
   xn3EXCESO:= 0
   xn3PAGOS:= 0
   xn3COMPRAS:= 0
   xn3SELLADOS:= 0
   xn3INTERESCOB:= 0
   xn3INTERESES:= 0
   xn3DESCUENTOS:= 0
   xn3DDESCUENTOS:= 0
   xn3SALD_ACT:= 0
   xn3GASTOS:= 0
   xn3DGASTOS:= 0
   xn3AJUSTE:= 0
   xn3DAJUSTE:= 0
   xn3DSALD_ANT:= 0
   xn3DPAGOS:= 0
   xn3DCOMPRAS:= 0
   xn3DSELLADOS:= 0
   xn3DINTERESCOB:= 0
   xn3DINTER:= 0
   xn3DSALD_ACT:= 0
   xfCANT_TARJ:= 0
   xfSALD_ANT:= 0
   xfEXCESO:= 0
   xfPAGOS:= 0
   xfCOMPRAS:= 0
   xfSELLADOS:= 0
   xfINTERESCOB:= 0
   xfINTERESES:= 0
   xfDESCUENTOS:= 0
   xfDDESCUENTOS:= 0
   xfSALD_ACT:= 0
   xfGASTOS:= 0
   xfDGASTOS:= 0
   xfAJUSTE:= 0
   xfDAJUSTE:= 0
   xfDSALD_ANT:= 0
   xfDPAGOS:= 0
   xfDCOMPRAS:= 0
   xfDSELLADOS:= 0
   xfDINTERESCOB:= 0
   xfDINTER:= 0
   xfDSALD_ACT:= 0
   xn1Descu:= 0
   xn2Descu:= 0
   xn3Descu:= 0


   //detallo los ajustes mayores a 100 pesos de descuento
   aAju100:= {}
   StartPrn(,1)
   mendesde("PROCESANDO RESUMEN",time())
   Tarjetas->(ordSetFocus(2))
   Tarjetas->(dbGoTop())
   While Tarjetas->(!Eof())
      if Tarjetas->DNI==Tarjetas->TITULAR
         lstatus:= 1
         xpase:= .f.
         xpase2:= .f.
         xpase3:= .f.
         xReactiva:= .f.
         if en_AJT(tarjetas->titular,,tarjetas->ntarj)
            if caj_tarj->fecha<dfeccierre
               if t_en_abo() .and. caj_Tarj->FecAbog<dfeccierre
                  //esta en abogado
                  lstatus:= 3
                  if caj_tarj->fecha<=xcierreant
                     if caj_Tarj->FecAbog>xcierreant
                        xpase2:= .t.
                     endif
                  else
                     xpase:= .t.
                     if caj_Tarj->FecAbog>xcierreant
                        xpase2:= .t.
                     endif
                  endif
               else
                  //esta en ej
                  lstatus:= 2
                  if caj_tarj->fecha<=xcierreant
                     xpase:= .f.
                  else
                     xpase:= .t.
                  endif
               endif
            else
               //esta en activos
               lstatus:= 1
            endif
         else
            //esta en activos
            lstatus:= 1
	    //ver si no es un retorno
            if haj_tarj->(dbseek(tarjetas->titular,.f.,.t.))
               if haj_tarj->fecpase>xcierreant
	          //es un pase de extrajudicial a activo
   	          xreactiva:= .t.
		  //error(str(tarjetas->titular),dtoc(xcierreant),dtoc(haj_tarj->fecpase))	
   	       endif
            endif	
         endif
         liq:= .f.
         liqant:= .f.
         if liquida->(cmpreturn(str(Tarjetas->titular)+str(dano,4)+str(dmes,2),,2,.f.))
            liq:= .t.
	    if xreactiva
               //error(str(tarjetas->titular),str(liquida->sald_ant),"1")
  	       xRetorno+= liquida->sald_ant
	       xDRetorno+= liquida->dsald_ant
	    endif
         else
            if liquida->(cmpreturn(str(Tarjetas->titular)+str(ddano,4)+str(ddmes,2),,2,.f.))
               liqant:= .t.
  	       if xreactiva
	          //error(str(tarjetas->titular),str(liquida->sald_act),"2")
  	          xRetorno+= liquida->sald_act
	          xDRetorno+= liquida->dsald_act
	       endif
            endif
         endif
         if liq
            if lstatus==1
               xSALD_ANT+=liquida->SALD_ANT
               xEXCESO+=liquida->EXCESO
               xPAGOS+=liquida->PAGOS
               xCOMPRAS+=liquida->COMPRAS
               xSELLADOS+=liquida->SELLADOS
               xINTERESCOB+=liquida->INTERESCOB
               xINTERESES+=liquida->INTERESES
               xDESCUENTOS+=liquida->DESCUENTOS
               xDDESCUENTOS+=liquida->DDESCUENTO
               xSALD_ACT+=liquida->SALD_ACT
               xGASTOS+=liquida->GASTOS
               xAJUSTE+=liquida->AJUSTE
               xDAJUSTE+=liquida->DAJUSTE
               xDSALD_ANT+= liquida->DSALD_ANT
               xDPAGOS+= liquida->DPAGOS
               xDCOMPRAS+= liquida->DCOMPRAS
               xDSELLADOS+= liquida->DSELLADOS
               xDINTERESCOB+= liquida->DINTERESCO
               xDINTER+= liquida->DINTERESES
               xDSALD_ACT+=liquida->DSALD_ACT
               xDGASTOS+=liquida->DGASTOS
	       if liquida->ajuste<-100
  	          aAdd(aAju100,{liquida->titular,liquida->ajuste})
	       endif
            else
               if lstatus==2
                  //esta en extrajudi
                  if xPase
                     //estaba en activos
                     xS2PASE+= liquida->SALD_ANT
                     xS2DPASE+= liquida->DSALD_ANT
                  else
                     //estaba en extrajudi
                     //puede que estuviera en abogado
                     //verificar con cam_Abo.dbf
                     cam_abo->(dbSetOrder(1))
                     cam_Abo->(dbSeek(str(tarjetas->titular+1,8),.t.))
                     cam_Abo->(dbSkip(-1))
                     if cam_Abo->titular==tarjetas->titular
                        if !str(cam_Abo->abogant,1)$"045" .and. str(cam_Abo->abognue,1)$"045"
                           if cam_abo->fecha>xcierreant
                              //el saldo de extrajudiciales va a crecer
                              //con el saldo de el saldo anterior
                              xxS4PASE+= liquida->SALD_ANT
                              xxS4DPASE+= liquida->DSALD_ANT
                              xpase3:= .t.
                           endif
                        endif
                     endif
                  endif
               else
                  //esta en legales
                  if xPase
                     //estaba en activos
                     xS3PASE+= liquida->SALD_ANT
                     xS3DPASE+= liquida->DSALD_ANT
                  else
                     if xpase2
                        //estaba en extrajudi
                        xxS3PASE+= liquida->SALD_ANT
                        xxS3DPASE+= liquida->DSALD_ANT
                     else
                        //estaba en legales
                     endif
                  endif
               endif
               x2SALD_ANT+=liquida->SALD_ANT
               x2EXCESO+=liquida->EXCESO
               x2PAGOS+=liquida->PAGOS
               x2COMPRAS+=liquida->COMPRAS
               x2SELLADOS+=liquida->SELLADOS
               x2INTERESCOB+=liquida->INTERESCOB
               x2INTERESES+=liquida->INTERESES
               x2DESCUENTOS+=liquida->DESCUENTOS
               x2DDESCUENTOS+=liquida->DDESCUENTO
               x2SALD_ACT+=liquida->SALD_ACT
               x2GASTOS+=liquida->GASTOS
               x2DGASTOS+=liquida->DGASTOS
               x2AJUSTE+=liquida->AJUSTE
               x2DAJUSTE+=liquida->DAJUSTE
               x2DSALD_ANT+= liquida->DSALD_ANT
               x2DPAGOS+= liquida->DPAGOS
               x2DCOMPRAS+= liquida->DCOMPRAS
               x2DSELLADOS+= liquida->DSELLADOS
               x2DINTERESCOB+= liquida->DINTERESCO
               x2DINTER+= liquida->DINTERESES
               x2DSALD_ACT+=liquida->DSALD_ACT
	       if liquida->ajuste<-100
  	          aAdd(aAju100,{liquida->titular,liquida->ajuste})
	       endif
            endif
         else
            //calculo la liquidacion
            fPagosAnt:= 0
            fSALD_ANT:= liquida->SALD_ACT
            fDSALD_ANT:= liquida->DSALD_ACT
            fIntCob:= 0
            fIntCobF:= 0
            fIntCobP:= 0
            fOtrosGastos:= 0
            fDOtrosGastos:= 0
            fDescuTarj:= 0
            fDDescuTarj:= 0
            fAjuste:= 0
            fDAjuste:= 0
            fDPagosAnt:= 0
            fDintCob:= 0
            fIntCobFD:= 0
            fIntCobPD:= 0
            totb3:= 0
 	    pap:= liquida->punacup
	    pad:= liquida->punacud
            rInt:= InteresTar(Tarjetas->Titular,xCierreAnt,dFecCierre,xVencAnt,liquida->FECVENC,dtasaint,@fPagosAnt,fSald_Ant,@fintCobF,@fintCobP,@fOtrosGastos,@fDescuTarj,@fAjuste,@fDPagosAnt,fDSald_Ant,@fintCobFD,@fintCobPD,@totb3,@fDDescuTarj,@fDOtrosGastos,@fDAjuste,@pap,@pad,liquida->pagomin,liquida->tasaint)
            
	    if fajuste<-100
	       aAdd(aAju100,{tarjetas->titular,fajuste})
	    endif
	    
            fIntereses:= 0
            fDIntereses:= 0
            fDebitos:= 0
            fCompras:= 0
            fDCompras:= 0
            fExceso:= 0
            fSellados:= 0
            fDSellados:= 0
            fSaldoActual:= Round(fSald_ant-fPagosAnt+fCompras+fSellados+fIntereses+fIntCobF+fIntCobP+fExceso+fOtrosGastos+fAjuste,2)
            fDSaldoActual:= Round(fDSald_ant-fDPagosAnt+fDCompras+fDSellados+fDIntereses+fIntCobFD+fIntCobPD+fDOtrosGastos+fDAjuste,2)
            if totb3<>0 .and. round(fPagosAnt+fDpagosant,2)<>round(totb3,2)
               ? "error",tarjetas->titular,totb3
            endif
            do case
            case lstatus==1
               //no se liquido pero sigue en activos
               xn1SALD_ANT+= fSALD_ANT
               xn1DSALD_ANT+= fDSALD_ANT
               xn1PAGOS+= fPagosAnt
               xn1DPAGOS+= fDpagosAnt
               xn1SALD_ACT+= fSaldoActual
               xn1DSALD_ACT+= fDSaldoActual
               xn1AJUSTE+= fAjuste
               xn1DAJUSTE+= fDAjuste
	       xn1Descu+= fDescuTarj
            case lstatus==2
               //no se liquido pero esta en extrajudiciales
               xn2SALD_ANT+= fSALD_ANT
               xn2DSALD_ANT+= fDSALD_ANT
               xn2PAGOS+= fPagosAnt
               xn2DPAGOS+= fDpagosAnt
               xn2SALD_ACT+= fSaldoActual
               xn2DSALD_ACT+= fDSaldoActual
               xn2AJUSTE+= fAjuste
               xn2DAJUSTE+= fDAjuste
	       xn2Descu+= fDescuTarj
            case lstatus==3
               //no se liquido pero esta en legales
               xn3SALD_ANT+= fSALD_ANT
               xn3DSALD_ANT+= fDSALD_ANT
               xn3PAGOS+= fPagosAnt
               xn3DPAGOS+= fDpagosAnt
               xn3SALD_ACT+= fSaldoActual
               xn3DSALD_ACT+= fDSaldoActual
               xn3AJUSTE+= fAjuste
               xn3DAJUSTE+= fDAjuste
	       xn3Descu+= fDescuTarj
            endcase
            if lstatus>1
               if lstatus==2
                  //esta en extrajudi
                  if xPase
                     //estaba en activos
                     xS2PASE+= fSALD_ANT
                     xS2DPASE+= fDSALD_ANT
                  else
                     //estaba en extrajudi
                  endif
               else
                  //esta en legales
                  if xPase
                     //estaba en activos
                     xS3PASE+= fSALD_ANT
                     xS3DPASE+= fDSALD_ANT
                  else
                     if xpase2
                        //estaba en extrajudi
                        xxS3PASE+= fSALD_ANT
                        xxS3DPASE+= fDSALD_ANT
                     else
                        //estaba en legales
                     endif
                  endif
               endif
            endif
         endif
      EndIf
      tarjetas->(dbSkip())
      Work()
   EndDo
   ?
   ?
   ? nExpande("RESUMEN DE LIQUIDACION")
   ?
   ?
   ? nNegrita("FECHA DE EMISION:"+DTOC(myDate()))
   ?
   ? nNegrita("PERIODO:"+STR(dmes,2)+"/"+STR(dano,4))
   ?
   ?
   ? "                   ACTIVO   EXT.JUD."
   ? //              1234567890 1234567890 1234567890 1234567890 1234567890 1234567890
   ? "SAL.ANT.N.L.:",Str(xn1SALD_ANT,10,2)           ,Str(xn2SALD_ANT,10,2)
   ?
   ? "SALDO ANTER.:",Str(xSALD_ANT+xS3PASE+xS2PASE+xn1SALD_ANT-xRETORNO,10,2)             ,Str(x2SALD_ANT+xxS3PASE+xn2SALD_ANT-xS2PASE-xxS4PASE+xRETORNO,10,2)
   ? "PASES A E.J.:",Str(-xS2PASE,10,2)              ,Str(xS2PASE,10,2)
   ? "PASES A LEG.:",Str(-xS3PASE,10,2)               ,Str(-xxS3PASE,10,2)
   ? "RETORNO A EJ:",Str(0,10,2)                     ,Str(xxS4PASE,10,2)
   ? "RETORNO ACT.:",Str(xRETORNO,10,2)              ,Str(-xRETORNO,10,2)
   ? "PAGOS.......:",Str(xPAGOS,10,2)                ,Str(x2PAGOS,10,2)
   ? "   PAGOS N.L...:",Str(xn1PAGOS,10,2)              ,Str(xn2PAGOS+xn3PAGOS,10,2)
   ? "SubT. Pagos.:  ST.",Str(xPagos+xn1PAGOS,10,2)     ,Str(x2PAGOS+xn2PAGOS+xn3PAGOS,10,2)
   ? "COMPRAS.....:",Str(xCOMPRAS,10,2)              ,Str(x2COMPRAS,10,2)   ,Str(xCOMPRAS+x2COMPRAS+xn1COMPRAS+xn2COMPRAS,10,2)
   ? "   COMPRAS N.L.:",Str(xn1COMPRAS,10,2)            ,Str(xn2COMPRAS,10,2)
   ? "SELLADOS....:",Str(xSELLADOS,10,2)             ,Str(x2SELLADOS,10,2)
   ? "INTERESES...:",Str(xINTERESCOB+xINTERESES,10,2),Str(x2INTERESCOB+x2INTERESES,10,2)
   ? "GASTOS......:",Str(xGASTOS,10,2)               ,Str(x2GASTOS,10,2)
   ? "EXCESO......:",Str(xEXCESO,10,2)               ,Str(x2EXCESO,10,2)
   ? "DESCUENTOS..:",Str(xDESCUENTOS,10,2)           ,Str(x2DESCUENTOS,10,2)
   ? "   DESCU. N.L..:",Str(xn1Descu,10,2)              ,Str(xn2Descu,10,2)
   ? "AJUSTES.....:",Str(xAJUSTE,10,2)               ,Str(x2AJUSTE,10,2)
   ? "   AJUSTES N.L.:",Str(xn1AJUSTE,10,2)             ,Str(xn2AJUSTE,10,2)
   ? "SALDO ACTUAL:",Str(xSALD_ACT,10,2)             ,Str(x2SALD_ACT,10,2)
   ?
   /*
   ? "U$S"
   ? "SAL.ANT.N.L.:",Str(xn1DSALD_ANT,10,2)          ,Str(xn2DSALD_ANT,10,2)
   ?
   ? "SALDO ANTER.:",Str(xDSALD_ANT+xS3DPASE+xS2DPASE+xn1DSALD_ANT-xDRETORNO,10,2)             ,Str(x2DSALD_ANT+xxS3DPASE+xn2DSALD_ANT-xxS4DPASE-xS2DPASE+xDRETORNO,10,2)
   ? "PASES A E.J.:",Str(xS2DPASE,10,2)              ,Str(-xS2DPASE,10,2)
   ? "PASES A LEG.:",Str(-xS3DPASE,10,2)              ,Str(-xxS3DPASE,10,2)
   ? "RETORNO A EJ:",Str(0,10,2)                     ,Str(xxS4DPASE,10,2)
   ? "RETORNO ACT.:",Str(xDRETORNO,10,2)             ,Str(-xDRETORNO,10,2)
   ? "PAGOS.......:",Str(xDPAGOS,10,2)               ,Str(x2DPAGOS,10,2)
   ? "PAGOS N.L...:",Str(xn1DPAGOS,10,2)             ,Str(xn2DPAGOS+xn3DPAGOS,10,2)
   ? "SubT. Pagos.:  ST.",Str(xDPagos+xn1DPAGOS,10,2)     ,Str(x2DPAGOS+xn2DPAGOS+xn3DPAGOS,10,2)
   ? "COMPRAS.....:",Str(xDCOMPRAS,10,2)             ,Str(x2DCOMPRAS,10,2)                  ,Str(xDCOMPRAS+x2DCOMPRAS+xn1DCOMPRAS+xn2DCOMPRAS,10,2)
   ? "COMPRAS N.L.:",Str(xn1DCOMPRAS,10,2)           ,Str(xn2DCOMPRAS,10,2)
   ? "SELLADOS....:",Str(xDSELLADOS,10,2)            ,Str(x2DSELLADOS,10,2)
   ? "INTERESES...:",Str(xDINTERESCOB+xDINTER,10,2)  ,Str(x2DINTERESCOB+x2DINTER,10,2)
   ? "GASTOS......:",Str(xDGASTOS,10,2)              ,Str(x2DGASTOS,10,2)
   ? "DESCUENTOS..:",Str(xDDESCUENTOS,10,2)          ,Str(x2DDESCUENTOS,10,2)
   ? "AJUSTES.....:",Str(xDAJUSTE,10,2)              ,Str(x2DAJUSTE,10,2)
   ? "AJUSTES N.L.:",Str(xn1DAJUSTE,10,2)            ,Str(xn2DAJUSTE,10,2)
   ? "SALDO ACTUAL:",Str(xDSALD_ACT,10,2)            ,Str(x2DSALD_ACT,10,2)
   */
   ?
   ?
   ? "TARJETAS....:",Str(xCANT_TARJ,10)
   ?
   ?
   //control de compras y debitos
   xtotdeb:= 0
   xtotdebEJ:= 0
   debitos->(dbSetOrder(1))
   debitos->(dbSeek(dtos(lstday(dFecCierre)+1),.t.))
   while debitos->(!Eof() .and. fecha==lstday(dFecCierre)+1)
      if en_ajt(debitos->titular) .and. caj_tarj->fecha < dFecCierre
         xtotdebEJ+= debitos->importe
      else
         xtotdeb+= debitos->importe
      endif
      debitos->(dbSkip())
   enddo
   totimp1:= totimp2:= totimp3:= totimp4:= 0
   dtotimp1:= dtotimp2:= dtotimp3:= dtotimp4:= 0
   tarjetas->(dbSetOrder(1))
   cupones->(dbSetOrder(2))
   cup_item->(dbSetOrder(1))
   cup_item->(dbSeek(str(dano,4)+str(dmes,2),.f.))
   while cup_item->(!Eof())
   
      if empty(cup_item->anoliq)
         xcok := cup_item->(ano==dano .and. mes==dmes)
      else
	 xcok := cup_item->(anoliq==dano .and. mesliq==dmes)
      endif
      if xcok
         if !tarjetas->(dbSeek(cup_item->titular,.f.))
            ? "Error en tarjeta",cup_item->titular
         endif
         if !cupones->(dbSeek(cup_Item->nrocupon,.f.))
            ? "Error en cupon",cup_Item->nrocupon
         endif
	 xsl:= .f.
         liquida->(dbsetorder(2))
         if !liquida->(dbseek(str(cupones->titular)+str(dano,4)+str(dmes,2),.f.))
	    xsl:= .t.
         endif
         liquida->(dbsetorder(1))
         if cupones->moneda=="D"
            if en_AJT(tarjetas->titular,,tarjetas->ntarj)
               if t_en_abo()
                  dtotImp3+= ImpCuota(cup_item->cuota)
		  if !xsl
                     ? "Error en cupon liquidacion:",cup_Item->nrocupon,cupones->titular
		     error(str(cupones->titular))
		  endif
               else
                  if caj_tarj->abogado==5
                     dtotImp4+= ImpCuota(cup_item->cuota)
                  else
                     dtotImp2+= ImpCuota(cup_item->cuota)
                  endif
		  if xsl
                     ? "Error en cupon liquidacion:",cup_Item->nrocupon,cupones->titular
		     error(str(cupones->titular))
		  endif
               endif
            else
               dtotImp1+= ImpCuota(cup_item->cuota)
  	       if xsl
                  ? "Error en cupon liquidacion:",cup_Item->nrocupon,cupones->titular
	          error(str(cupones->titular))
	       endif
            endif
         else
            if en_AJT(tarjetas->titular,,tarjetas->ntarj)
               if t_en_abo()
                  totImp3+= ImpCuota(cup_item->cuota)
		  if !xsl
                     ? "Error en cupon liquidacion:",cup_Item->nrocupon,cupones->titular
		     error(str(cupones->titular))
		  endif
               else
                  if caj_tarj->abogado==5
                     totImp4+= ImpCuota(cup_item->cuota)
                  else
                     totImp2+= ImpCuota(cup_item->cuota)
                  endif
		  if xsl
                     ? "Error en cupon liquidacion:",cup_Item->nrocupon,cupones->titular
		     error(str(cupones->titular))
		  endif
               endif
            else
               totImp1+= ImpCuota(cup_item->cuota)
  	       if xsl
                  ? "Error en cupon liquidacion:",cup_Item->nrocupon,cupones->titular
	          error(str(cupones->titular))
	       endif
            endif
         endif
      endif
      cup_item->(dbSkip())
   enddo
   ? "Total de Compras en Activos:",str(totimp1,10,2)                          //       ,str(dtotimp1,10,2)
   ? "Total de Compras en Ex.Jud.:",str(totimp2,10,2)                          //       ,str(dtotimp2,10,2)
   ? "Total de Compras en Legales:",str(totimp3,10,2)                          //       ,str(dtotimp3,10,2)
   ? "Total de Compras en Morato.:",str(totimp4,10,2)                          //       ,str(dtotimp4,10,2)
   ? "Total de Compras...........:",str(totimp1+totimp2+totimp3+totimp4,10,2)  //       ,str(dtotimp1+dtotimp2+dtotimp3+dtotimp4,10,2)
   ? "Total de Debitos en Activos:",str(xtotdeb,10,2)
   ? "Total de Debitos en Ex.Jud.:",str(xtotdebEJ,10,2)
   ? "Total de Debitos ..........:",str(xTotDeb+xtotdebEJ,10,2)
   ? "Total de Compras + Debitos.:",str(totimp1+totimp2+totimp3+totimp4+xtotdeb+xtotdebEJ,10,2)
   ?
   ? "Total Liq. Act.:",str(totimp1+xtotdeb,10,2)//,str(dtotimp1,10,2)
   ? "Total Liq. E.J.:",str(totimp2+xtotdebEJ,10,2)//,str(dtotimp2,10,2)
   ? "Total Liq......:",str(totimp1+xtotdeb+totimp2+xtotdebEJ,10,2)//,str(dtotimp1+dtotimp2,10,2)
   ?
   //
   if len(aAju100)>0
	? "Detalle de los ajustes (restando) mayores a 100 pesos"
	for xx:= 1 to len(aAju100)
	    ? aAju100[xx,1],aAju100[xx,2]
	endfor
   endif
   Eject
   EndPrn()
   menhasta()
   Tarjetas->(ordSetFocus(1))
   Liquida->(ordSetFocus(1))
endif
restore Screen From Scr
Return nil

Function tRes_Liq(h,dmes,dano,venc,xAct)
if h==1 .or. (prow()>40 .and. !PrDev())
   if h>1
      eject
   endif
   ? nExpande("DETALLE DE LIQUIDACION   VENCIMIENTO:"+DTOC(venc))
   ?
   if xAct=="A"
      ? "     TARJETAS ACTIVAS"
   else
      ? "     TARJETAS EN EXTRAJUDICIAL"
   endif
   ? nNegrita("FECHA DE EMISION:"+DTOC(myDate()))
   ? nNegrita("PERIODO:"+STR(dmes,2)+"/"+STR(dano,4)),Space(30),nNegrita("HOJA N§"+Str(h,4))
   SetComp(.t.)
   ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
   ? "     TARJETA        APELLIDO Y NOMBRE                        SALDO ANT.   PAGOS      COMPRAS   SELLADOS  INTERESES   GASTOS   RESU.   SEG.V.     EXCESO  DESCUENTOS  SALDO ACT."
   ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
   SetComp(.f.)
   h++
endif
return

********************
Function DetaRes_Liq()
local ca:= select(),PrintOk
local dmes,dano
local scr:= saveScreen()
local lpt,xPer,liqDesde:=liqHasta:=Space(14),xDeta:= " ",h
local dtasaint:= (_tem()*1.21)/30 //param->tasa_tar/30
local xVencAnt
local xCierreAnt
local dfeccierre
local dfecvencim
local xmodo:= "C"



local   xCANT_TARJ:= 0
local   xSALD_ANT:= 0
local   xEXCESO:= 0
local   xPAGOS:= 0
local   xCOMPRAS:= 0
local   xSELLADOS:= 0
local   xINTERESCOB:= 0
local   xINTERESES:= 0
local   xDESCUENTOS:= 0
local   xDDESCUENTOS:= 0
local   xSALD_ACT:= 0
local   xGASTOS:= 0
local   xGASTOSR:= 0
local   xGASTOSS:= 0
local   xDGASTOS:= 0
local   xAJUSTE:= 0
local   xDAJUSTE:= 0
local   xDSALD_ANT:= 0
local   xDPAGOS:= 0
local   xDCOMPRAS:= 0
local   xDSELLADOS:= 0
local   xDINTERESCOB:= 0
local   xDINTER:= 0
local   xDSALD_ACT:= 0

local   xnCANT_TARJ:= 0
local   xnSALD_ANT:= 0
local   xnEXCESO:= 0
local   xnPAGOS:= 0
local   xnCOMPRAS:= 0
local   xnSELLADOS:= 0
local   xnINTERESCOB:= 0
local   xnINTERESES:= 0
local   xnDESCUENTOS:= 0
local   xnDDESCUENTOS:= 0
local   xnSALD_ACT:= 0
local   xnGASTOS:= 0
local   xnGASTOSR:= 0
local   xnGASTOSS:= 0
local   xnDGASTOS:= 0
local   xnAJUSTE:= 0
local   xnDAJUSTE:= 0
local   xnDSALD_ANT:= 0
local   xnDPAGOS:= 0
local   xnDCOMPRAS:= 0
local   xnDSELLADOS:= 0
local   xnDINTERESCOB:= 0
local   xnDINTER:= 0
local   xnDSALD_ACT:= 0

local   xfCANT_TARJ:= 0
local   xfSALD_ANT:= 0
local   xfEXCESO:= 0
local   xfPAGOS:= 0
local   xfCOMPRAS:= 0
local   xfSELLADOS:= 0
local   xfINTERESCOB:= 0
local   xfINTERESES:= 0
local   xfDESCUENTOS:= 0
local   xfDDESCUENTOS:= 0
local   xfSALD_ACT:= 0
local   xfGASTOS:= 0
local   xfGASTOSR:= 0
local   xfGASTOSS:= 0
local   xfDGASTOS:= 0
local   xfAJUSTE:= 0
local   xfDAJUSTE:= 0
local   xfDSALD_ANT := 0
local   xfDPAGOS:= 0
local   xfDCOMPRAS:= 0
local   xfDSELLADOS:= 0
local   xfDINTERESCOB:= 0
local   xfDINTER:= 0
local   xfDSALD_ACT:= 0
local dcierreprox:= date()

if !n_Login()
   Return
endif
if !Autorizado({"SUPER","SUPLENTE"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif

xPer:= GetCAnt()
/*
xcierre:= cierres->feccierre

@ 1,1 Say "Cierre:" Get xcierre valid cierres->(cmpreturn(xcierre,,2,.f.))
Read

dcierreprox:= cierres->feccierre
cierres->(dbskip())
xper:= {cierres->ano,cierres->mes,cierres->feccierre,cierres->fecvenc,cierres->(recno())}
cierres->(dbskip(-1))
*/

apnl:= {}


dfeccierre:= cierres->feccierre
dfecvencim:= cierres->fecvenc
cierres->(ordSetFocus(1))
cierres->(dbSkip(-1))
if cierres->(!bof())
   xCierreAnt:= cierres->FECCIERRE
   xVencAnt:=   cierres->FECVENC
   cierres->(dbSkip())
else
   xCierreAnt:= ctod('')
   xVencAnt:=   ctod('')
endif

error(dtoc(dfeccierre),dtoc(xCierreAnt))

xPer:= GetCAct()
if Empty(xPer)
   Error("No esta cargado el archivo de cierres")
   Return
endif
dmes:= xPer[2]
dano:= xPer[1]
ErrorZ("*** PERIODO ***",Str(dMes,2)+'/'+Str(dAno,4))
nRecu(3,10,8,50)
xDeta:= "S"
xAct:= "A"
xbarrio:= -1
@ 05,11 Say "[A]ctivos/[E]xtraJud.:" get xAct Picture "!" valid xAct$"AE"
@ 06,11 Say "Barrio...:" Color nGetColor(6) Get xbarrio Picture "9999" valid xbarrio==-1 .or. ayubarrios(xbarrio)
@ 07,11 Say "[C]ompleto/[S]in carta:" get xModo Picture "!" valid xModo$"CS"
Read
if LastKey()!=27 .and. Confirm("Confirma Operaci¢n:",{"Si","No"})==1
   ddMes:= dMes
   ddAno:= dAno
   ddMes--
   if ddMes==0
      ddMes:= 12
      ddAno--
   endif
   h:= 1
   xCANT_TARJ:= 0
   xSALD_ANT:= 0
   xEXCESO:= 0
   xPAGOS:= 0
   xCOMPRAS:= 0
   xSELLADOS:= 0
   xINTERESCOB:= 0
   xINTERESES:= 0
   xDESCUENTOS:= 0
   xDDESCUENTOS:= 0
   xSALD_ACT:= 0
   xGASTOS:= 0
   xGASTOSR:= 0
   xGASTOSS:= 0
   xDGASTOS:= 0
   xAJUSTE:= 0
   xDAJUSTE:= 0
   xDSALD_ANT:= 0
   xDPAGOS:= 0
   xDCOMPRAS:= 0
   xDSELLADOS:= 0
   xDINTERESCOB:= 0
   xDINTER:= 0
   xDSALD_ACT:= 0

   xnCANT_TARJ:= 0
   xnSALD_ANT:= 0
   xnEXCESO:= 0
   xnPAGOS:= 0
   xnCOMPRAS:= 0
   xnSELLADOS:= 0
   xnINTERESCOB:= 0
   xnINTERESES:= 0
   xnDESCUENTOS:= 0
   xnDDESCUENTOS:= 0
   xnSALD_ACT:= 0
   xnGASTOS:= 0
   xnGASTOSR:= 0
   xnGASTOSS:= 0
   xnDGASTOS:= 0
   xnAJUSTE:= 0
   xnDAJUSTE:= 0
   xnDSALD_ANT:= 0
   xnDPAGOS:= 0
   xnDCOMPRAS:= 0
   xnDSELLADOS:= 0
   xnDINTERESCOB:= 0
   xnDINTER:= 0
   xnDSALD_ACT:= 0

   xfCANT_TARJ:= 0
   xfSALD_ANT:= 0
   xfEXCESO:= 0
   xfPAGOS:= 0
   xfCOMPRAS:= 0
   xfSELLADOS:= 0
   xfINTERESCOB:= 0
   xfINTERESES:= 0
   xfDESCUENTOS:= 0
   xfDDESCUENTOS:= 0
   xfSALD_ACT:= 0
   xfGASTOS:= 0
   xfGASTOSR:= 0
   xfGASTOSS:= 0
   xfDGASTOS:= 0
   xfAJUSTE:= 0
   xfDAJUSTE:= 0
   xfDSALD_ANT:= 0
   xfDPAGOS:= 0
   xfDCOMPRAS:= 0
   xfDSELLADOS:= 0
   xfDINTERESCOB:= 0
   xfDINTER:= 0
   xfDSALD_ACT:= 0
   

   StartPrn(,1)
   mendesde("PROCESANDO RESUMEN DETALLADO",time())
   if xbarrio>0
      ?
      ? "BARRIO:",xbarrio,barrios->descrip
      ?
   endif
   if xDeta=="S"
      SetOrientation(1)
   endif
   Tarjetas->(ordSetFocus(2))
   Tarjetas->(dbGoTop())
   While Tarjetas->(!Eof())
      if Tarjetas->DNI==Tarjetas->TITULAR
         if liquida->(cmpreturn(str(Tarjetas->titular)+str(dano,4)+str(dmes,2),,2,.f.))
            Mae_Cli->(CmpReturn(Tarjetas->titular,,1,.f.))
            if xbarrio==-1 .or. mae_cli->barrio==xbarrio
               xxpase:= .f.
               xxok:= .f.
               if en_AJT(tarjetas->titular,,tarjetas->ntarj)
                  if xAct=="E"
                     xxok:= caj_tarj->fecha<=liquida->feccierre
                     if xxok
                        xxpase:= caj_tarj->fecha>xcierreant
                     endif
                  else
                     xxok:= caj_tarj->fecha>liquida->feccierre
                     if !xxok
                        xxpase:= caj_tarj->fecha>xcierreant
                     endif
                  endif
               else
                  xxok:= xAct=="A"
               endif
               if xDeta=="S"
                  xxpase:= .f.
               endif
               if xxok
                  //sumo
   	          //desglosar el gasto...
		  xgr:= 0
		  xsv:= 0
		  cta_tarj->(dbsetorder(1))
		  cta_tarj->(dbseek(str(liquida->titular)+dtos(xCierreAnt+1),.t.))
		  while cta_tarj->(!eof() .and. titular==liquida->titular .and. fecmov<=dfeccierre)
                     if alltrim(Cta_tarj->userid)=="RES" .and. cta_tarj->codint==8
                        xgr+= cta_tarj->(debe-haber)
                     endif
                     if alltrim(Cta_tarj->userid)=="SGV" .and. cta_tarj->codint==8
                        xsv+= cta_tarj->(debe-haber)
                     endif
		     cta_tarj->(dbskip())
		     work()
		  enddo
		     
		  //fin de desglosar el gasto...
		  
                  if xdeta=="S"
		     xcartas:= ""
		     //imprimir numero de carta
		     ctrlcart->(dbsetorder(3))
		     ctrlcart->(dbseek(str(tarjetas->titular)+"RESUTARJ",.f.))
		     while ctrlcart->(!eof() .and. dni==tarjetas->titular .and. tipocart=="RESUTARJ")
		        if ctrlcart->fecha>dfeccierre
			   xcartas+= alltrim(str(ctrlcart->cartanum))+"-"
			endif
		        ctrlcart->(dbskip())
		     enddo
		  
		     if xmodo=="C" .or. (xmodo=="S" .and. empty(xcartas))
                        tRes_Liq(@h,dmes,dano,liquida->fecvenc,xAct)
                        SetComp(.t.)
                        ? Tarjetas->nTarj,Mae_Cli->(CmpReturn(Tarjetas->titular,{|| nombre},1,.f.)),;
                          Str(liquida->SALD_ANT,10,2),;
                          Str(liquida->PAGOS,10,2),;
                          Str(liquida->COMPRAS,10,2),;
                          Str(liquida->SELLADOS,10,2),;
                          Str(liquida->(INTERESCOB+INTERESES),10,2),;
                          Str(liquida->GASTOS-(xgr+xsv),10,2),;
                          Str(xgr,7,2),; 
                          Str(xsv,7,2),; 
                          Str(liquida->EXCESO,10,2),;
                          Str(liquida->DESCUENTOS,10,2),;
                          Str(liquida->SALD_ACT,10,2)
                        /*
                        ? Space(56),"U$S",;
                          Str(liquida->DSALD_ANT,10,2),;
                          Str(liquida->DPAGOS,10,2),;
                          Str(liquida->DCOMPRAS,10,2),;
                          Str(liquida->DSELLADOS,10,2),;
                          Str(liquida->(DINTERESCO+DINTERESES),10,2),;
                          Str(liquida->DGASTOS,10,2),;
                          Str(0,10,2),;
                          Str(liquida->DDESCUENTO,10,2),;
                          Str(liquida->DSALD_ACT,10,2)
                        */
    		        ?? " "
			if alltrim(mae_cli->email)=="SIN MAIL"
			    ?? "SM "
			endif
			if empty(mae_cli->email)
			    ?? "FM "
			endif
  		        if !tarjetas->resumen
		           ?? "SIN RES. "
		        endif
                        if mae_cli->nomandardo 
		           ?? "ERROR DOM. "
		        endif
                        if liquida->SALD_ACT<=1
			   ?? "SALDO < 1 "
			endif
		     
   		        ?? xcartas
		     
                        SetComp(.f.)
		     endif	
                  endif
                  xCANT_TARJ++
                  if xxpase
                     xfSALD_ANT+=liquida->SALD_ANT
                     xfEXCESO+=liquida->EXCESO
                     xfPAGOS+=liquida->PAGOS
                     xfCOMPRAS+=liquida->COMPRAS
                     xfSELLADOS+=liquida->SELLADOS
                     xfINTERESCOB+=liquida->INTERESCOB
                     xfINTERESES+=liquida->INTERESES
                     xfDESCUENTOS+=liquida->DESCUENTOS
                     xfDDESCUENTOS+=liquida->DDESCUENTO
                     xfSALD_ACT+=liquida->SALD_ACT
                     xfGASTOS+=liquida->GASTOS-(xgr+xsv)
                     xfGASTOSR+= xgr
                     xfGASTOSS+= xsv
                     xfDGASTOS+=liquida->DGASTOS
                     xfAJUSTE+=liquida->AJUSTE
                     xfDAJUSTE+=liquida->DAJUSTE
                     xfDSALD_ANT+= liquida->DSALD_ANT
                     xfDPAGOS+= liquida->DPAGOS
                     xfDCOMPRAS+= liquida->DCOMPRAS
                     xfDSELLADOS+= liquida->DSELLADOS
                     xfDINTERESCOB+= liquida->DINTERESCO
                     xfDINTER+= liquida->DINTERESES
                     xfDSALD_ACT+=liquida->DSALD_ACT
                  else
                     xSALD_ANT+=liquida->SALD_ANT
                     xEXCESO+=liquida->EXCESO
                     xPAGOS+=liquida->PAGOS
                     xCOMPRAS+=liquida->COMPRAS
                     xSELLADOS+=liquida->SELLADOS
                     xINTERESCOB+=liquida->INTERESCOB
                     xINTERESES+=liquida->INTERESES
                     xDESCUENTOS+=liquida->DESCUENTOS
                     xDDESCUENTOS+=liquida->DDESCUENTO
                     xSALD_ACT+=liquida->SALD_ACT
                     xGASTOS+=liquida->GASTOS-(xgr+xsv)
                     xGASTOSR+= xgr
                     xGASTOSS+= xsv
                     xDGASTOS+=liquida->DGASTOS
                     xAJUSTE+=liquida->AJUSTE
                     xDAJUSTE+=liquida->DAJUSTE
                     xDSALD_ANT+= liquida->DSALD_ANT
                     xDPAGOS+= liquida->DPAGOS
                     xDCOMPRAS+= liquida->DCOMPRAS
                     xDSELLADOS+= liquida->DSELLADOS
                     xDINTERESCOB+= liquida->DINTERESCO
                     xDINTER+= liquida->DINTERESES
                     xDSALD_ACT+=liquida->DSALD_ACT
                  endif
               else
                  if xxpase
                     xfSALD_ANT+=liquida->SALD_ANT
                     xfEXCESO+=liquida->EXCESO
                     xfPAGOS+=liquida->PAGOS
                     xfCOMPRAS+=liquida->COMPRAS
                     xfSELLADOS+=liquida->SELLADOS
                     xfINTERESCOB+=liquida->INTERESCOB
                     xfINTERESES+=liquida->INTERESES
                     xfDESCUENTOS+=liquida->DESCUENTOS
                     xfDDESCUENTOS+=liquida->DDESCUENTO
                     xfSALD_ACT+=liquida->SALD_ACT
                     xfGASTOS+=liquida->GASTOS-(xgr+xsv)
                     xfGASTOSR+= xgr
                     xfGASTOSS+= xsv
                     xfDGASTOS+=liquida->DGASTOS
                     xfAJUSTE+=liquida->AJUSTE
                     xfDAJUSTE+=liquida->DAJUSTE
                     xfDSALD_ANT+= liquida->DSALD_ANT
                     xfDPAGOS+= liquida->DPAGOS
                     xfDCOMPRAS+= liquida->DCOMPRAS
                     xfDSELLADOS+= liquida->DSELLADOS
                     xfDINTERESCOB+= liquida->DINTERESCO
                     xfDINTER+= liquida->DINTERESES
                     xfDSALD_ACT+=liquida->DSALD_ACT
                  endif
               endif
            endif
	 else
	    //ver si tiene pagos en el mes.
	    pnll:= 0
	    pnl:= 0
	    cta_tarj->(dbseek(str(tarjetas->titular)+dtos(xCierreAnt+1),.t.))
	    while cta_tarj->(!eof() .and. titular==tarjetas->titular .and. fecmov<=dcierreprox)
	       if cta_tarj->codint==2
	          if left(cta_tarj->nrorec,2)$"^B3^B5^"
	             pnll+= cta_tarj->(haber-debe)
		  else
	             pnl+= cta_tarj->(haber-debe)
		  endif
	       endif
	       cta_tarj->(dbskip())
	    enddo
	    if pnl+pnll<>0
	       aAdd(apnl,{tarjetas->(recno()),pnl,pnll})
	    endif	 
         endif
      EndIf
      tarjetas->(dbSkip())
      Work()
   EndDo
   if xdeta=="S"
      SetComp(.t.)
      ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
      ? Space(60),;
        Str(xSALD_ANT,10,2),;
        Str(xPAGOS,10,2),;
        Str(xCOMPRAS,10,2),;
        Str(xSELLADOS,10,2),;
        Str(xINTERESCOB+xINTERESES,10,2),;
        Str(xGASTOS,10,2),;
        Str(xGASTOSR,7,2),;
        Str(xGASTOSS,7,2),;
        Str(xEXCESO,10,2),;
        Str(xDESCUENTOS,10,2),;
        Str(xSALD_ACT,10,2)
      /*
      ? Space(56),"U$S",;
        Str(xDSALD_ANT,10,2),;
        Str(xDPAGOS,10,2),;
        Str(xDCOMPRAS,10,2),;
        Str(xDSELLADOS,10,2),;
        Str(xDINTERESCOB+xDINTER,10,2),;
        Str(xDGASTOS,10,2),;
        Str(0,10,2),;
        Str(xDDESCUENTOS,10,2),;
        Str(xDSALD_ACT,10,2)
      */
      ?
      ? "CANTIDAD DE TARJETAS:",Str(xCANT_TARJ,10)
      SetComp(.f.)
   else
      ?
      ?
      ? nExpande("RESUMEN DE LIQUIDACION")
      ?
      ?
      ? nNegrita("FECHA DE EMISION:"+DTOC(myDate()))
      ?
      ? nNegrita("PERIODO:"+STR(dmes,2)+"/"+STR(dano,4))
      ?
      ?
      if xAct=="A"
         ? "                   ACTIVO    NO LIQ.  A EXT.JUD      TOTAL"
      else
         ? "                   EXT.JUD.  NO LIQ.  DE ACTIVOS     TOTAL"
      endif
      ?
      ? "SALDO ANTER.:",Str(xSALD_ANT,10,2)               ,Str(xnSALD_ANT,10,2)                ,Str(xfSALD_ANT,10,2)                   ,Str(xSALD_ANT+xnSALD_ANT+xfSALD_ANT,10,2)
      ? "PAGOS.......:",Str(xPAGOS,10,2)                  ,Str(xnPAGOS,10,2)                   ,Str(xfPAGOS,10,2)                      ,Str(xPAGOS+xnPAGOS+xfPAGOS,10,2)
      ? "COMPRAS.....:",Str(xCOMPRAS,10,2)                ,Str(xnCOMPRAS,10,2)                 ,Str(xfCOMPRAS,10,2)                    ,Str(xCOMPRAS+xnCOMPRAS+xfCOMPRAS,10,2)
      ? "SELLADOS....:",Str(xSELLADOS,10,2)               ,Str(xnSELLADOS,10,2)                ,Str(xfSELLADOS,10,2)                   ,Str(xSELLADOS+xnSELLADOS+xfSELLADOS,10,2)
      ? "INTERESES...:",Str(xINTERESCOB+xINTERESES,10,2)  ,Str(xnINTERESCOB+xnINTERESES,10,2)  ,Str(xfINTERESCOB+xfINTERESES,10,2)     ,Str(xINTERESCOB+xINTERESES+xnINTERESCOB+xnINTERESES+xfINTERESCOB+xfINTERESES,10,2)
      ? "GASTOS......:",Str(xGASTOS,10,2)                 ,Str(xnGASTOS,10,2)                  ,Str(xfGASTOS,10,2)                     ,Str(xGASTOS+xnGASTOS+xfGASTOS,10,2)
      ? "GASTOS RESUM:",Str(xGASTOSR,10,2)                ,Str(xnGASTOSR,10,2)                 ,Str(xfGASTOS,10,2)                     ,Str(xGASTOSR+xnGASTOSR+xfGASTOSR,10,2)
      ? "GASTOS SEG.V:",Str(xGASTOSS,10,2)                ,Str(xnGASTOSS,10,2)                 ,Str(xfGASTOS,10,2)                     ,Str(xGASTOSS+xnGASTOSS+xfGASTOSS,10,2)
      ? "EXCESO......:",Str(xEXCESO,10,2)                 ,Str(xnEXCESO,10,2)                  ,Str(xfEXCESO,10,2)                     ,Str(xEXCESO+xnEXCESO+xfEXCESO,10,2)
      ? "DESCUENTOS..:",Str(xDESCUENTOS,10,2)             ,Str(xnDESCUENTOS,10,2)              ,Str(xfDESCUENTOS,10,2)                 ,Str(xDESCUENTOS+xnDESCUENTOS+xfDESCUENTOS,10,2)
      ? "AJUSTES.....:",Str(xAJUSTE,10,2)                 ,Str(xnAJUSTE,10,2)                  ,Str(xfAjuste,10,2)                     ,Str(xAJUSTE+xnAJUSTE+xfAJUSTE,10,2)
      ? "SALDO ACTUAL:",Str(xSALD_ACT,10,2)               ,Str(xnSALD_ACT,10,2)                ,Str(xfSALD_ACT,10,2)                   ,Str(xSALD_ACT+xnSALD_ACT+xfSALD_ACT,10,2)
      ?
      /*
      ? "U$S"
      ? "SALDO ANTER.:",Str(xDSALD_ANT,10,2)               ,Str(xnDSALD_ANT,10,2)                ,Str(xfDSALD_ANT,10,2)                   ,Str(xDSALD_ANT+xnDSALD_ANT+xfDSALD_ANT,10,2)
      ? "PAGOS.......:",Str(xDPAGOS,10,2)                  ,Str(xnDPAGOS,10,2)                   ,Str(xfDPAGOS,10,2)                      ,Str(xDPAGOS+xnDPAGOS+xfDPAGOS,10,2)
      ? "COMPRAS.....:",Str(xDCOMPRAS,10,2)                ,Str(xnDCOMPRAS,10,2)                 ,Str(xfDCOMPRAS,10,2)                    ,Str(xDCOMPRAS+xnDCOMPRAS+xfDCOMPRAS,10,2)
      ? "SELLADOS....:",Str(xDSELLADOS,10,2)               ,Str(xnDSELLADOS,10,2)                ,Str(xfDSELLADOS,10,2)                   ,Str(xDSELLADOS+xnDSELLADOS+xfDSELLADOS,10,2)
      ? "INTERESES...:",Str(xDINTERESCOB+xDINTER,10,2)     ,Str(xnDINTERESCOB+xnDINTER,10,2)     ,Str(xfDINTERESCOB+xfDINTER,10,2)        ,Str(xDINTERESCOB+xDINTER+xnDINTERESCOB+xnDINTER+xfDINTERESCOB+xfDINTER,10,2)
      ? "GASTOS......:",Str(xDGASTOS,10,2)                 ,Str(xnDGASTOS,10,2)                  ,Str(xfGASTOS,10,2)                      ,Str(xGASTOS+xnGASTOS+xfGASTOS,10,2)
      ? "DESCUENTOS..:",Str(xDDESCUENTOS,10,2)             ,Str(xnDDESCUENTOS,10,2)              ,Str(xfDDESCUENTOS,10,2)                 ,Str(xDDESCUENTOS+xnDDESCUENTOS+xfDDESCUENTOS,10,2)
      ? "AJUSTES.....:",Str(xDAJUSTE,10,2)                 ,Str(xnDAJUSTE,10,2)                  ,Str(xfDAjuste,10,2)                     ,Str(xDAJUSTE+xnDAJUSTE+xfDAJUSTE,10,2)
      ? "SALDO ACTUAL:",Str(xDSALD_ACT,10,2)               ,Str(xnDSALD_ACT,10,2)                ,Str(xfDSALD_ACT,10,2)                   ,Str(xDSALD_ACT+xnDSALD_ACT+xfDSALD_ACT,10,2)
      */
      ?
      ? "TARJETAS....:",Str(xCANT_TARJ,10)
   endif
   ?
   ? "DETALLES DE PAGOS NO LIQUIDADOS"
   tpnl:= 0
   tpnll:= 0
   for i:= 1 to len(apnl)
      tarjetas->(dbgoto(apnl[i,1]))
      ? tarjetas->titular,str(apnl[i,2],10,2),str(apnl[i,3],10,2)
      tpnl+= apnl[i,2]
      tpnll+= apnl[i,3]
   endfor
   setcomp(.t.)
   ? "Pagos no liquidados: B2:",str(tpnl,12,2),"  B3:",str(tpnll,12,2),"  TOTAL:",str(tpnl+tpnll,12,2)
   setcomp(.f.)
   Eject
   EndPrn()
   menhasta()
   Tarjetas->(ordSetFocus(1))
   Liquida->(ordSetFocus(1))
endif
restore Screen From Scr
Return nil

********************
Function bcra_ajuLiq()
local ca:= select(),PrintOk
local dmes,dano
local scr:= saveScreen()
local lpt,xPer,liqDesde:=liqHasta:=Space(14),xDeta:= " ",h
local dtasaint:= (_tem()*1.21)/30 //param->tasa_tar/30
local xVencAnt
local xCierreAnt
local dfeccierre
local dfecvencim
local xmodo:= "C"



local   xCANT_TARJ:= 0
local   xSALD_ANT:= 0
local   xEXCESO:= 0
local   xPAGOS:= 0
local   xCOMPRAS:= 0
local   xSELLADOS:= 0
local   xINTERESCOB:= 0
local   xINTERESES:= 0
local   xDESCUENTOS:= 0
local   xDDESCUENTOS:= 0
local   xSALD_ACT:= 0
local   xGASTOS:= 0
local   xGASTOSR:= 0
local   xGASTOSS:= 0
local   xDGASTOS:= 0
local   xAJUSTE:= 0
local   xDAJUSTE:= 0
local   xDSALD_ANT:= 0
local   xDPAGOS:= 0
local   xDCOMPRAS:= 0
local   xDSELLADOS:= 0
local   xDINTERESCOB:= 0
local   xDINTER:= 0
local   xDSALD_ACT:= 0

local   xnCANT_TARJ:= 0
local   xnSALD_ANT:= 0
local   xnEXCESO:= 0
local   xnPAGOS:= 0
local   xnCOMPRAS:= 0
local   xnSELLADOS:= 0
local   xnINTERESCOB:= 0
local   xnINTERESES:= 0
local   xnDESCUENTOS:= 0
local   xnDDESCUENTOS:= 0
local   xnSALD_ACT:= 0
local   xnGASTOS:= 0
local   xnGASTOSR:= 0
local   xnGASTOSS:= 0
local   xnDGASTOS:= 0
local   xnAJUSTE:= 0
local   xnDAJUSTE:= 0
local   xnDSALD_ANT:= 0
local   xnDPAGOS:= 0
local   xnDCOMPRAS:= 0
local   xnDSELLADOS:= 0
local   xnDINTERESCOB:= 0
local   xnDINTER:= 0
local   xnDSALD_ACT:= 0

local   xfCANT_TARJ:= 0
local   xfSALD_ANT:= 0
local   xfEXCESO:= 0
local   xfPAGOS:= 0
local   xfCOMPRAS:= 0
local   xfSELLADOS:= 0
local   xfINTERESCOB:= 0
local   xfINTERESES:= 0
local   xfDESCUENTOS:= 0
local   xfDDESCUENTOS:= 0
local   xfSALD_ACT:= 0
local   xfGASTOS:= 0
local   xfGASTOSR:= 0
local   xfGASTOSS:= 0
local   xfDGASTOS:= 0
local   xfAJUSTE:= 0
local   xfDAJUSTE:= 0
local   xfDSALD_ANT := 0
local   xfDPAGOS:= 0
local   xfDCOMPRAS:= 0
local   xfDSELLADOS:= 0
local   xfDINTERESCOB:= 0
local   xfDINTER:= 0
local   xfDSALD_ACT:= 0
local dcierreprox:= date()

if !n_Login()
   Return
endif
if !Autorizado({"SUPER","SUPLENTE"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif

xPer:= GetCAnt()

xcierre:= cierres->feccierre

@ 1,1 Say "Cierre:" Get xcierre valid cierres->(cmpreturn(xcierre,,2,.f.))
Read

dcierreprox:= cierres->feccierre
dtasaint:= (cierres->tem)/30 //param->tasa_tar/30
cierres->(dbskip())
xper:= {cierres->ano,cierres->mes,cierres->feccierre,cierres->fecvenc,cierres->(recno())}
cierres->(dbskip(-1))



apnl:= {}


dfeccierre:= cierres->feccierre
dfecvencim:= cierres->fecvenc
cierres->(ordSetFocus(1))
cierres->(dbSkip(-1))
if cierres->(!bof())
   xCierreAnt:= cierres->FECCIERRE
   xVencAnt:=   cierres->FECVENC
   cierres->(dbSkip())
else
   xCierreAnt:= ctod('')
   xVencAnt:=   ctod('')
endif

error(dtoc(dfeccierre),dtoc(xCierreAnt))

/*
xPer:= GetCAct()
if Empty(xPer)
   Error("No esta cargado el archivo de cierres")
   Return
endif
*/
dmes:= xPer[2]
dano:= xPer[1]
ErrorZ("*** PERIODO ***",Str(dMes,2)+'/'+Str(dAno,4))
nRecu(3,10,8,50)
xDeta:= "S"
xAct:= "A"
xbarrio:= -1
@ 05,11 Say "[A]ctivos/[E]xtraJud.:" get xAct Picture "!" valid xAct$"AE"
@ 06,11 Say "Barrio...:" Color nGetColor(6) Get xbarrio Picture "9999" valid xbarrio==-1 .or. ayubarrios(xbarrio)
@ 07,11 Say "[C]ompleto/[S]in carta:" get xModo Picture "!" valid xModo$"CS"
Read
if LastKey()!=27 .and. Confirm("Confirma Operaci¢n:",{"Si","No"})==1
   ddMes:= dMes
   ddAno:= dAno
   ddMes--
   if ddMes==0
      ddMes:= 12
      ddAno--
   endif
   h:= 1
   xCANT_TARJ:= 0
   xSALD_ANT:= 0
   xEXCESO:= 0
   xPAGOS:= 0
   xCOMPRAS:= 0
   xSELLADOS:= 0
   xINTERESCOB:= 0
   xINTERESES:= 0
   xDESCUENTOS:= 0
   xDDESCUENTOS:= 0
   xSALD_ACT:= 0
   xGASTOS:= 0
   xGASTOSR:= 0
   xGASTOSS:= 0
   xDGASTOS:= 0
   xAJUSTE:= 0
   xDAJUSTE:= 0
   xDSALD_ANT:= 0
   xDPAGOS:= 0
   xDCOMPRAS:= 0
   xDSELLADOS:= 0
   xDINTERESCOB:= 0
   xDINTER:= 0
   xDSALD_ACT:= 0

   xnCANT_TARJ:= 0
   xnSALD_ANT:= 0
   xnEXCESO:= 0
   xnPAGOS:= 0
   xnCOMPRAS:= 0
   xnSELLADOS:= 0
   xnINTERESCOB:= 0
   xnINTERESES:= 0
   xnDESCUENTOS:= 0
   xnDDESCUENTOS:= 0
   xnSALD_ACT:= 0
   xnGASTOS:= 0
   xnGASTOSR:= 0
   xnGASTOSS:= 0
   xnDGASTOS:= 0
   xnAJUSTE:= 0
   xnDAJUSTE:= 0
   xnDSALD_ANT:= 0
   xnDPAGOS:= 0
   xnDCOMPRAS:= 0
   xnDSELLADOS:= 0
   xnDINTERESCOB:= 0
   xnDINTER:= 0
   xnDSALD_ACT:= 0

   xfCANT_TARJ:= 0
   xfSALD_ANT:= 0
   xfEXCESO:= 0
   xfPAGOS:= 0
   xfCOMPRAS:= 0
   xfSELLADOS:= 0
   xfINTERESCOB:= 0
   xfINTERESES:= 0
   xfDESCUENTOS:= 0
   xfDDESCUENTOS:= 0
   xfSALD_ACT:= 0
   xfGASTOS:= 0
   xfGASTOSR:= 0
   xfGASTOSS:= 0
   xfDGASTOS:= 0
   xfAJUSTE:= 0
   xfDAJUSTE:= 0
   xfDSALD_ANT:= 0
   xfDPAGOS:= 0
   xfDCOMPRAS:= 0
   xfDSELLADOS:= 0
   xfDINTERESCOB:= 0
   xfDINTER:= 0
   xfDSALD_ACT:= 0
   

   StartPrn(,1)
   mendesde("PROCESANDO RESUMEN DETALLADO",time())
   if xbarrio>0
      ?
      ? "BARRIO:",xbarrio,barrios->descrip
      ?
   endif
   if xDeta=="S"
      SetOrientation(1)
   endif
   Tarjetas->(ordSetFocus(2))
   Tarjetas->(dbGoTop())
   While Tarjetas->(!Eof())
      if Tarjetas->DNI==Tarjetas->TITULAR
         if liquida->(cmpreturn(str(Tarjetas->titular)+str(dano,4)+str(dmes,2),,2,.f.))
            Mae_Cli->(CmpReturn(Tarjetas->titular,,1,.f.))
            if xbarrio==-1 .or. mae_cli->barrio==xbarrio
               xxpase:= .f.
               xxok:= .f.
               if en_AJT(tarjetas->titular,,tarjetas->ntarj)
                  if xAct=="E"
                     xxok:= caj_tarj->fecha<=liquida->feccierre
                     if xxok
                        xxpase:= caj_tarj->fecha>xcierreant
                     endif
                  else
                     xxok:= caj_tarj->fecha>liquida->feccierre
                     if !xxok
                        xxpase:= caj_tarj->fecha>xcierreant
                     endif
                  endif
               else
                  xxok:= xAct=="A"
               endif
               if xDeta=="S"
                  xxpase:= .f.
               endif
               if xxok
                  //sumo
   	          //desglosar el gasto...
		  xgr:= 0
		  xsv:= 0
		  cta_tarj->(dbsetorder(1))
		  cta_tarj->(dbseek(str(liquida->titular)+dtos(xCierreAnt+1),.t.))
		  while cta_tarj->(!eof() .and. titular==liquida->titular .and. fecmov<=dfeccierre)
                     if alltrim(Cta_tarj->userid)=="RES" .and. cta_tarj->codint==8
                        xgr+= cta_tarj->(debe-haber)
                     endif
                     if alltrim(Cta_tarj->userid)=="SGV" .and. cta_tarj->codint==8
                        xsv+= cta_tarj->(debe-haber)
                     endif
		     cta_tarj->(dbskip())
		     work()
		  enddo
		     
		  //fin de desglosar el gasto...
		  
                  if xdeta=="S"
		     xcartas:= ""
		     //imprimir numero de carta
		     ctrlcart->(dbsetorder(3))
		     ctrlcart->(dbseek(str(tarjetas->titular)+"RESUTARJ",.f.))
		     while ctrlcart->(!eof() .and. dni==tarjetas->titular .and. tipocart=="RESUTARJ")
		        if ctrlcart->fecha>dfeccierre
			   xcartas+= alltrim(str(ctrlcart->cartanum))+"-"
			endif
		        ctrlcart->(dbskip())
		     enddo
		  
		     if xmodo=="C" .or. (xmodo=="S" .and. empty(xcartas))
                        tRes_Liq(@h,dmes,dano,liquida->fecvenc,xAct)
                        SetComp(.t.)
                        ? Tarjetas->nTarj,Mae_Cli->(CmpReturn(Tarjetas->titular,{|| nombre},1,.f.)),;
                          Str(liquida->SALD_ANT,10,2),;
                          Str(liquida->PAGOS,10,2),;
                          Str(liquida->COMPRAS,10,2),;
                          Str(liquida->SELLADOS,10,2),;
                          Str(liquida->(INTERESCOB+INTERESES),10,2),;
                          Str(liquida->GASTOS-(xgr+xsv),10,2),;
                          Str(xgr,7,2),; 
                          Str(xsv,7,2),; 
                          Str(liquida->EXCESO,10,2),;
                          Str(liquida->DESCUENTOS,10,2),;
                          Str(liquida->SALD_ACT,10,2)
                        /*
                        ? Space(56),"U$S",;
                          Str(liquida->DSALD_ANT,10,2),;
                          Str(liquida->DPAGOS,10,2),;
                          Str(liquida->DCOMPRAS,10,2),;
                          Str(liquida->DSELLADOS,10,2),;
                          Str(liquida->(DINTERESCO+DINTERESES),10,2),;
                          Str(liquida->DGASTOS,10,2),;
                          Str(0,10,2),;
                          Str(liquida->DDESCUENTO,10,2),;
                          Str(liquida->DSALD_ACT,10,2)
                        */
    		        ?? " "
			if alltrim(mae_cli->email)=="SIN MAIL"
			    ?? "SM "
			endif
			if empty(mae_cli->email)
			    ?? "FM "
			endif
  		        if !tarjetas->resumen
		           ?? "SIN RES. "
		        endif
                        if mae_cli->nomandardo 
		           ?? "ERROR DOM. "
		        endif
                        if liquida->SALD_ACT<=1
			   ?? "SALDO < 1 "
			endif
		     
   		        ?? xcartas
		     
                        SetComp(.f.)
		     endif	
                  endif
                  xCANT_TARJ++
                  if xxpase
                     xfSALD_ANT+=liquida->SALD_ANT
                     xfEXCESO+=liquida->EXCESO
                     xfPAGOS+=liquida->PAGOS
                     xfCOMPRAS+=liquida->COMPRAS
                     xfSELLADOS+=liquida->SELLADOS
                     xfINTERESCOB+=liquida->INTERESCOB
                     xfINTERESES+=liquida->INTERESES
                     xfDESCUENTOS+=liquida->DESCUENTOS
                     xfDDESCUENTOS+=liquida->DDESCUENTO
                     xfSALD_ACT+=liquida->SALD_ACT
                     xfGASTOS+=liquida->GASTOS-(xgr+xsv)
                     xfGASTOSR+= xgr
                     xfGASTOSS+= xsv
                     xfDGASTOS+=liquida->DGASTOS
                     xfAJUSTE+=liquida->AJUSTE
                     xfDAJUSTE+=liquida->DAJUSTE
                     xfDSALD_ANT+= liquida->DSALD_ANT
                     xfDPAGOS+= liquida->DPAGOS
                     xfDCOMPRAS+= liquida->DCOMPRAS
                     xfDSELLADOS+= liquida->DSELLADOS
                     xfDINTERESCOB+= liquida->DINTERESCO
                     xfDINTER+= liquida->DINTERESES
                     xfDSALD_ACT+=liquida->DSALD_ACT
                  else
                     xSALD_ANT+=liquida->SALD_ANT
                     xEXCESO+=liquida->EXCESO
                     xPAGOS+=liquida->PAGOS
                     xCOMPRAS+=liquida->COMPRAS
                     xSELLADOS+=liquida->SELLADOS
                     xINTERESCOB+=liquida->INTERESCOB
                     xINTERESES+=liquida->INTERESES
                     xDESCUENTOS+=liquida->DESCUENTOS
                     xDDESCUENTOS+=liquida->DDESCUENTO
                     xSALD_ACT+=liquida->SALD_ACT
                     xGASTOS+=liquida->GASTOS-(xgr+xsv)
                     xGASTOSR+= xgr
                     xGASTOSS+= xsv
                     xDGASTOS+=liquida->DGASTOS
                     xAJUSTE+=liquida->AJUSTE
                     xDAJUSTE+=liquida->DAJUSTE
                     xDSALD_ANT+= liquida->DSALD_ANT
                     xDPAGOS+= liquida->DPAGOS
                     xDCOMPRAS+= liquida->DCOMPRAS
                     xDSELLADOS+= liquida->DSELLADOS
                     xDINTERESCOB+= liquida->DINTERESCO
                     xDINTER+= liquida->DINTERESES
                     xDSALD_ACT+=liquida->DSALD_ACT
                  endif
               else
                  if xxpase
                     xfSALD_ANT+=liquida->SALD_ANT
                     xfEXCESO+=liquida->EXCESO
                     xfPAGOS+=liquida->PAGOS
                     xfCOMPRAS+=liquida->COMPRAS
                     xfSELLADOS+=liquida->SELLADOS
                     xfINTERESCOB+=liquida->INTERESCOB
                     xfINTERESES+=liquida->INTERESES
                     xfDESCUENTOS+=liquida->DESCUENTOS
                     xfDDESCUENTOS+=liquida->DDESCUENTO
                     xfSALD_ACT+=liquida->SALD_ACT
                     xfGASTOS+=liquida->GASTOS-(xgr+xsv)
                     xfGASTOSR+= xgr
                     xfGASTOSS+= xsv
                     xfDGASTOS+=liquida->DGASTOS
                     xfAJUSTE+=liquida->AJUSTE
                     xfDAJUSTE+=liquida->DAJUSTE
                     xfDSALD_ANT+= liquida->DSALD_ANT
                     xfDPAGOS+= liquida->DPAGOS
                     xfDCOMPRAS+= liquida->DCOMPRAS
                     xfDSELLADOS+= liquida->DSELLADOS
                     xfDINTERESCOB+= liquida->DINTERESCO
                     xfDINTER+= liquida->DINTERESES
                     xfDSALD_ACT+=liquida->DSALD_ACT
                  endif
               endif
            endif
	 else
	    //ver si tiene pagos en el mes.
	    pnll:= 0
	    pnl:= 0
	    cta_tarj->(dbseek(str(tarjetas->titular)+dtos(xCierreAnt+1),.t.))
	    while cta_tarj->(!eof() .and. titular==tarjetas->titular .and. fecmov<=dcierreprox)
	       if cta_tarj->codint==2
	          if left(cta_tarj->nrorec,2)$"^B3^B5^"
	             pnll+= cta_tarj->(haber-debe)
		  else
	             pnl+= cta_tarj->(haber-debe)
		  endif
	       endif
	       cta_tarj->(dbskip())
	    enddo
	    if pnl+pnll<>0
	       aAdd(apnl,{tarjetas->(recno()),pnl,pnll})
	    endif	 
         endif
      EndIf
      tarjetas->(dbSkip())
      Work()
   EndDo
   if xdeta=="S"
      SetComp(.t.)
      ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
      ? Space(60),;
        Str(xSALD_ANT,10,2),;
        Str(xPAGOS,10,2),;
        Str(xCOMPRAS,10,2),;
        Str(xSELLADOS,10,2),;
        Str(xINTERESCOB+xINTERESES,10,2),;
        Str(xGASTOS,10,2),;
        Str(xGASTOSR,7,2),;
        Str(xGASTOSS,7,2),;
        Str(xEXCESO,10,2),;
        Str(xDESCUENTOS,10,2),;
        Str(xSALD_ACT,10,2)
      /*
      ? Space(56),"U$S",;
        Str(xDSALD_ANT,10,2),;
        Str(xDPAGOS,10,2),;
        Str(xDCOMPRAS,10,2),;
        Str(xDSELLADOS,10,2),;
        Str(xDINTERESCOB+xDINTER,10,2),;
        Str(xDGASTOS,10,2),;
        Str(0,10,2),;
        Str(xDDESCUENTOS,10,2),;
        Str(xDSALD_ACT,10,2)
      */
      ?
      ? "CANTIDAD DE TARJETAS:",Str(xCANT_TARJ,10)
      SetComp(.f.)
   else
      ?
      ?
      ? nExpande("RESUMEN DE LIQUIDACION")
      ?
      ?
      ? nNegrita("FECHA DE EMISION:"+DTOC(myDate()))
      ?
      ? nNegrita("PERIODO:"+STR(dmes,2)+"/"+STR(dano,4))
      ?
      ?
      if xAct=="A"
         ? "                   ACTIVO    NO LIQ.  A EXT.JUD      TOTAL"
      else
         ? "                   EXT.JUD.  NO LIQ.  DE ACTIVOS     TOTAL"
      endif
      ?
      ? "SALDO ANTER.:",Str(xSALD_ANT,10,2)               ,Str(xnSALD_ANT,10,2)                ,Str(xfSALD_ANT,10,2)                   ,Str(xSALD_ANT+xnSALD_ANT+xfSALD_ANT,10,2)
      ? "PAGOS.......:",Str(xPAGOS,10,2)                  ,Str(xnPAGOS,10,2)                   ,Str(xfPAGOS,10,2)                      ,Str(xPAGOS+xnPAGOS+xfPAGOS,10,2)
      ? "COMPRAS.....:",Str(xCOMPRAS,10,2)                ,Str(xnCOMPRAS,10,2)                 ,Str(xfCOMPRAS,10,2)                    ,Str(xCOMPRAS+xnCOMPRAS+xfCOMPRAS,10,2)
      ? "SELLADOS....:",Str(xSELLADOS,10,2)               ,Str(xnSELLADOS,10,2)                ,Str(xfSELLADOS,10,2)                   ,Str(xSELLADOS+xnSELLADOS+xfSELLADOS,10,2)
      ? "INTERESES...:",Str(xINTERESCOB+xINTERESES,10,2)  ,Str(xnINTERESCOB+xnINTERESES,10,2)  ,Str(xfINTERESCOB+xfINTERESES,10,2)     ,Str(xINTERESCOB+xINTERESES+xnINTERESCOB+xnINTERESES+xfINTERESCOB+xfINTERESES,10,2)
      ? "GASTOS......:",Str(xGASTOS,10,2)                 ,Str(xnGASTOS,10,2)                  ,Str(xfGASTOS,10,2)                     ,Str(xGASTOS+xnGASTOS+xfGASTOS,10,2)
      ? "GASTOS RESUM:",Str(xGASTOSR,10,2)                ,Str(xnGASTOSR,10,2)                 ,Str(xfGASTOS,10,2)                     ,Str(xGASTOSR+xnGASTOSR+xfGASTOSR,10,2)
      ? "GASTOS SEG.V:",Str(xGASTOSS,10,2)                ,Str(xnGASTOSS,10,2)                 ,Str(xfGASTOS,10,2)                     ,Str(xGASTOSS+xnGASTOSS+xfGASTOSS,10,2)
      ? "EXCESO......:",Str(xEXCESO,10,2)                 ,Str(xnEXCESO,10,2)                  ,Str(xfEXCESO,10,2)                     ,Str(xEXCESO+xnEXCESO+xfEXCESO,10,2)
      ? "DESCUENTOS..:",Str(xDESCUENTOS,10,2)             ,Str(xnDESCUENTOS,10,2)              ,Str(xfDESCUENTOS,10,2)                 ,Str(xDESCUENTOS+xnDESCUENTOS+xfDESCUENTOS,10,2)
      ? "AJUSTES.....:",Str(xAJUSTE,10,2)                 ,Str(xnAJUSTE,10,2)                  ,Str(xfAjuste,10,2)                     ,Str(xAJUSTE+xnAJUSTE+xfAJUSTE,10,2)
      ? "SALDO ACTUAL:",Str(xSALD_ACT,10,2)               ,Str(xnSALD_ACT,10,2)                ,Str(xfSALD_ACT,10,2)                   ,Str(xSALD_ACT+xnSALD_ACT+xfSALD_ACT,10,2)
      ?
      /*
      ? "U$S"
      ? "SALDO ANTER.:",Str(xDSALD_ANT,10,2)               ,Str(xnDSALD_ANT,10,2)                ,Str(xfDSALD_ANT,10,2)                   ,Str(xDSALD_ANT+xnDSALD_ANT+xfDSALD_ANT,10,2)
      ? "PAGOS.......:",Str(xDPAGOS,10,2)                  ,Str(xnDPAGOS,10,2)                   ,Str(xfDPAGOS,10,2)                      ,Str(xDPAGOS+xnDPAGOS+xfDPAGOS,10,2)
      ? "COMPRAS.....:",Str(xDCOMPRAS,10,2)                ,Str(xnDCOMPRAS,10,2)                 ,Str(xfDCOMPRAS,10,2)                    ,Str(xDCOMPRAS+xnDCOMPRAS+xfDCOMPRAS,10,2)
      ? "SELLADOS....:",Str(xDSELLADOS,10,2)               ,Str(xnDSELLADOS,10,2)                ,Str(xfDSELLADOS,10,2)                   ,Str(xDSELLADOS+xnDSELLADOS+xfDSELLADOS,10,2)
      ? "INTERESES...:",Str(xDINTERESCOB+xDINTER,10,2)     ,Str(xnDINTERESCOB+xnDINTER,10,2)     ,Str(xfDINTERESCOB+xfDINTER,10,2)        ,Str(xDINTERESCOB+xDINTER+xnDINTERESCOB+xnDINTER+xfDINTERESCOB+xfDINTER,10,2)
      ? "GASTOS......:",Str(xDGASTOS,10,2)                 ,Str(xnDGASTOS,10,2)                  ,Str(xfGASTOS,10,2)                      ,Str(xGASTOS+xnGASTOS+xfGASTOS,10,2)
      ? "DESCUENTOS..:",Str(xDDESCUENTOS,10,2)             ,Str(xnDDESCUENTOS,10,2)              ,Str(xfDDESCUENTOS,10,2)                 ,Str(xDDESCUENTOS+xnDDESCUENTOS+xfDDESCUENTOS,10,2)
      ? "AJUSTES.....:",Str(xDAJUSTE,10,2)                 ,Str(xnDAJUSTE,10,2)                  ,Str(xfDAjuste,10,2)                     ,Str(xDAJUSTE+xnDAJUSTE+xfDAJUSTE,10,2)
      ? "SALDO ACTUAL:",Str(xDSALD_ACT,10,2)               ,Str(xnDSALD_ACT,10,2)                ,Str(xfDSALD_ACT,10,2)                   ,Str(xDSALD_ACT+xnDSALD_ACT+xfDSALD_ACT,10,2)
      */
      ?
      ? "TARJETAS....:",Str(xCANT_TARJ,10)
   endif
   ?
   ? "DETALLES DE PAGOS NO LIQUIDADOS"
   tpnl:= 0
   tpnll:= 0
   for i:= 1 to len(apnl)
      tarjetas->(dbgoto(apnl[i,1]))
      ? tarjetas->titular,str(apnl[i,2],10,2),str(apnl[i,3],10,2)
      tpnl+= apnl[i,2]
      tpnll+= apnl[i,3]
   endfor
   setcomp(.t.)
   ? "Pagos no liquidados: B2:",str(tpnl,12,2),"  B3:",str(tpnll,12,2),"  TOTAL:",str(tpnl+tpnll,12,2)
   setcomp(.f.)
   Eject
   EndPrn()
   menhasta()
   Tarjetas->(ordSetFocus(1))
   Liquida->(ordSetFocus(1))
endif
restore Screen From Scr
Return nil


********************
Function Res_LiqII()
local ca:= select(),PrintOk
local dmes,dano
local scr:= saveScreen()
local lpt,xPer,liqDesde:=liqHasta:=Space(14),xDeta:= " ",h
local atarj
if !n_Login()
   Return
endif
if !Autorizado({"EXTRASUP"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
xPer:= GetCAct()
if Empty(xPer)
   Error("No esta cargado el archivo de cierres")
   Return
endif
dmes:= xPer[2]
dano:= xPer[1]
ddmes:= dmes+1
ddano:= dano
if ddmes>12
   ddmes:= 1
   ddano++
endif
aDatos:= {}
aTarj:= {}
limite1:= 30 //15
ErrorZ("*** PERIODO ***",Str(dMes,2)+'/'+Str(dAno,4))
xDeta:= "S"
if Confirm("Confirma Operaci¢n:",{"Si","No"})==1
   h:= 1
   xCANT_TARJ:= 0
   xSALD_ANT:= 0
   xEXCESO:= 0
   xPAGOS:= 0
   xCOMPRAS:= 0
   xSELLADOS:= 0
   xINTERESCOB:= 0
   xINTERESES:= 0
   xDESCUENTOS:= 0
   xSALD_ACT:= 0
   xGASTOS:= 0
   xDSALD_ANT:= 0
   xDPAGOS:= 0
   xDCOMPRAS:= 0
   xDSELLADOS:= 0
   xDINTERESCOB:= 0
   xDINTERESES:= 0
   xDDESCUENTOS:= 0
   xDSALD_ACT:= 0
   xDGASTOS:= 0
   StartPrn(,1)
   SetOrientation(1)
   Tarjetas->(ordSetFocus(2))
   Tarjetas->(dbGoTop())
   While Tarjetas->(!Eof())
      if Tarjetas->DNI==Tarjetas->TITULAR
         if liquida->(cmpreturn(str(Tarjetas->titular)+str(dano,4)+str(dmes,2),,2,.f.))
            if ((liquida->sald_act<=limite1 .and. liquida->sald_act<>0) .or. (liquida->dsald_act<=limite1 .and. liquida->dsald_act<>0)) .and. fcomprastar(tarjetas->titular,ddmes,ddano)<=0.001
               //controlar que no haya nuevos movimientos en la cuenta.
               cta_Tarj->(dbSetOrder(1))
               cta_tarj->(dbSeek(str(tarjetas->titular)+dtos(liquida->feccierre+1),.t.))  // STR(TITULAR)+DTOS(FECMOV)
               if cta_tarj->titular<>tarjetas->titular
                  //sumo
                  tRes_LiqII(@h,dmes,dano,liquida->fecvenc)
                  SetComp(.t.)
                  ? Tarjetas->nTarj,Mae_Cli->(CmpReturn(Tarjetas->titular,{|| nombre},1,.f.)),;
                    Str(liquida->SALD_ANT,10,2),;
                    Str(liquida->PAGOS,10,2),;
                    Str(liquida->COMPRAS,10,2),;
                    Str(liquida->SELLADOS,10,2),;
                    Str(liquida->(INTERESCOB+INTERESES),10,2),;
                    Str(liquida->GASTOS,10,2),;
                    Str(liquida->EXCESO,10,2),;
                    Str(liquida->DESCUENTOS,10,2),;
                    Str(liquida->SALD_ACT,10,2)
                  if liquida->DSALD_ACT<>0
                     ? Space(56),"U$S",;
                       Str(liquida->DSALD_ANT,10,2),;
                       Str(liquida->DPAGOS,10,2),;
                       Str(liquida->DCOMPRAS,10,2),;
                       Str(liquida->DSELLADOS,10,2),;
                       Str(liquida->(DINTERESCO+DINTERESES),10,2),;
                       Str(liquida->DGASTOS,10,2),;
                       Str(0,10,2),;
                       Str(liquida->DDESCUENTO,10,2),;
                       Str(liquida->DSALD_ACT,10,2)
                  endif
                  SetComp(.f.)
		  aAdd(aTarj,str(tarjetas->titular)+"-"+mae_cli->nombre+" "+str(liquida->SALD_ACT,10,2)+" ")
		  aAdd(aDatos,{tarjetas->titular,tarjetas->(recno()),liquida->SALD_ACT})
                  xCANT_TARJ++
                  xSALD_ANT+=liquida->SALD_ANT
                  xEXCESO+=liquida->EXCESO
                  xPAGOS+=liquida->PAGOS
                  xCOMPRAS+=liquida->COMPRAS
                  xSELLADOS+=liquida->SELLADOS
                  xINTERESCOB+=liquida->INTERESCOB
                  xINTERESES+=liquida->INTERESES
                  xDESCUENTOS+=liquida->DESCUENTOS
                  xSALD_ACT+=liquida->SALD_ACT
                  xGASTOS+=liquida->GASTOS
                  xDSALD_ANT+=liquida->DSALD_ANT
                  xDPAGOS+=liquida->DPAGOS
                  xDCOMPRAS+=liquida->DCOMPRAS
                  xDSELLADOS+=liquida->DSELLADOS
                  xDINTERESCOB+=liquida->DINTERESCO
                  xDINTERESES+=liquida->DINTERESES
                  xDDESCUENTOS+=liquida->DDESCUENTO
                  xDSALD_ACT+=liquida->DSALD_ACT
                  xGASTOS+=liquida->DGASTOS
               endif
            endif
         endif
      EndIf
      tarjetas->(dbSkip())
      Work()
   EndDo
   SetComp(.t.)
   ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
   ? Space(60),;
     Str(xSALD_ANT,10,2),;
     Str(xPAGOS,10,2),;
     Str(xCOMPRAS,10,2),;
     Str(xSELLADOS,10,2),;
     Str(xINTERESCOB+xINTERESES,10,2),;
     Str(xGASTOS,10,2),;
     Str(xEXCESO,10,2),;
     Str(xDESCUENTOS,10,2),;
     Str(xSALD_ACT,10,2)
   ? Space(56),"U$S",;
     Str(xDSALD_ANT,10,2),;
     Str(xDPAGOS,10,2),;
     Str(xDCOMPRAS,10,2),;
     Str(xDSELLADOS,10,2),;
     Str(xDINTERESCOB+xINTERESES,10,2),;
     Str(xDGASTOS,10,2),;
     Str(0,10,2),;
     Str(xDDESCUENTOS,10,2),;
     Str(xDSALD_ACT,10,2)
   ?
   ? "CANTIDAD DE TARJETAS:",Str(xCANT_TARJ,10)
   SetComp(.f.)
   Eject
   EndPrn()
   Tarjetas->(ordSetFocus(1))
   Liquida->(ordSetFocus(1))
   @ 3,4 Say "Tildar las tarjetas que se van a Ajustar"
   aRtaTarj:= nPickLst(aTarj,5,5)
   for t:= 1 to len(aRtaTarj)
      mendesde("Ajustando "+aTarj[aRtaTarj[t]],time())
      tarjetas->(dbgoto(aDatos[aRtaTarj[t],2]))
      AjusteCtaTarj(tarjetas->titular,tarjetas->ntarj,.f.)
      menhasta()
   endfor
   if len(aRtaTarj)>0
      for t:= 1 to len(aRtaTarj)
         tarjetas->(dbgoto(aDatos[aRtaTarj[t],2]))
      endfor
   endif

endif
restore Screen From Scr
Return nil

Function SellaFut(xtitu)
local xper
local xcompras
local hsellados
local calc
local xok:= .t.
if defunc->(dbseek(xtitu,.f.))
   if defunc->pagado=="S"
      xok:= .f.
   endif   
endif
if xok
   calc:= CalculosTarj(xtitu,,,,,,.t.)
   xPer:= GetCAct()
   xPer[2]++
   if xPer[2]>12
      xPer[2]:= 1
      xPer[1]++
   endif
   xCompras:= fcomprastar(xTitu,xPer[2],xPer[1])
   hSellados:= max(Round((xCompras+calc[1]+calc[2]+calc[7])*param->sellado,2),0)
else
   hsellados:= 0
endif
return hsellados

Function fComprasTar(titu,dmes,dano,ptope)
Local rta:= 0
Local po:= Cup_Item->(IndexOrd())
Cup_Item->(ordSetFocus(3))
Cup_Item->(cmpReturn(Str(Titu,8)+Str(dAno,4)+Str(dMes,2),,3,.t.))
While Cup_Item->(!Eof() .and. titular==titu)
   if empty(cup_item->nroliq)
      Cupones->(cmpReturn(cup_item->nroCupon,,2,.f.))
      if ptope==nil .or. cupones->fecalt<=ptope
         rta+= impcuota(cup_item->cuota)
      endif      
   endif
   Cup_Item->(dbSkip())
EndDo
Cup_Item->(ordSetFocus(po))
Return Rta


Function tRes_LiqII(h,dmes,dano,venc)
if h==1 .or. (prow()>40 .and. !PrDev())
   if h>1
      eject
   endif
   ? nExpande("DETALLE DE LIQUIDACION  VENCIMIENTO:"+DTOC(venc))
   ? nNegrita("CON SALDO MENOR O IGUAL A UNO Y SIN COMPRAS FUTURAS")
   ? nNegrita("FECHA DE EMISION:"+DTOC(myDate()))
   ? nNegrita("PERIODO:"+STR(dmes,2)+"/"+STR(dano,4)),Space(30),nNegrita("HOJA N§"+Str(h,4))
   SetComp(.t.)
   ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
   ? "     TARJETA        APELLIDO Y NOMBRE                        SALDO ANT.   PAGOS      COMPRAS   SELLADOS  INTERESES   GASTOS      EXCESO  DESCUENTOS  SALDO ACT."
   ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
   SetComp(.f.)
   h++
endif
return

***************
Function CERTar(titu,dVenc)
Local aRta:= {0,0,0,0}
Local tdolar:= 0
Local tpagos:= 0
Local npagos:= 0
local sd:= 0
local xcer:= 0
local mcer:= 0
local icer:= 0
local ctrlsaldo:= 0
if !CER_TARJ->(dbSeek(str(titu,8),.f.,.t.))
   Cupones->(ordSetFocus(1))
   Cupones->(dbSeek(Str(Titu,8),.f.))
   While Cupones->(!Eof() .and. titular==titu)
      if cupones->comercio==3000 .and. cupones->moneda=="D" .and. cupones->fecalt<ctod("07/01/2002")
         tdolar+= cupones->total
      endif
      Cupones->(dbSkip())
   EndDo
   xcer:= 0
   mcer:= 0
   sd:= 0
   if tdolar>0
      cta_Tarj->(dbSetOrder(1))
      cta_tarj->(dbSeek(str(titu,8),.f.))  // STR(TITULAR)+DTOS(FECMOV)
      while cta_tarj->(!Eof() .and. titular==titu)
         if cta_tarj->moneda=="D"
            if cta_tarj->codint==2
               if cta_tarj->fecmov<ctod("07/01/2002")
                  tpagos+= cta_tarj->(haber-debe)
               else
                  npagos+= cta_tarj->(haber-debe)
               endif
            endif
            ctrlsaldo+= cta_tarj->(debe-haber)
         endif
         cta_tarj->(dbSkip())
      Enddo
      if ctrlsaldo>0
         if tdolar-tpagos>0
            sd:= tdolar-tpagos
         else
            sd:= 0
         endif
         if sd>0
            xcer:= GetCer(dVenc)
            mcer:= round(sd*xcer,2)
            sd+= mcer-npagos
         endif
      else
         sd:= 0
      endif
   endif
   if sd<0
      sd:= 0
   endif
   icer:= xcer
   CER_TARJ->(ndbAppend())
   CER_TARJ->TITULAR := titu
   CER_TARJ->FECHA   := myDate()
   CER_TARJ->SALDO   := sd
   CER_TARJ->CER     := xcer
   CER_TARJ->INCCER  := icer
   CER_TARJ->MONTOCER:= mcer
   CER_TARJ->FECVTO  := dVenc
else
   sd:= CER_TARJ->saldo
   if sd>0
      cta_Tarj->(dbSetOrder(1))
      cta_tarj->(dbSeek(str(titu,8)+dtos(CER_TARJ->FECHA+1),.t.))  // STR(TITULAR)+DTOS(FECMOV)
      while cta_tarj->(!Eof() .and. titular==titu)
         if cta_tarj->moneda=="D" .and. cta_tarj->codint==2
            if cta_tarj->fecmov<=CER_TARJ->FECVTO
               tpagos+= cta_tarj->(haber-debe)
            else
               npagos+= cta_tarj->(haber-debe)
            endif
         endif
         cta_tarj->(dbSkip())
      Enddo
      sd-= tpagos
      if sd>0
         xcer:= GetCer(dVenc)
         icer:= ((1+xCer)/(1+CER_TARJ->CER))-1
         mcer:= round(sd*icer,2)
         sd+= mcer-npagos
      endif
      if sd<0
         sd:= 0
      endif
      CER_TARJ->(ndbAppend())
      CER_TARJ->TITULAR := titu
      CER_TARJ->FECHA   := myDate()
      CER_TARJ->SALDO   := sd
      CER_TARJ->CER     := xcer
      CER_TARJ->INCCER  := icer
      CER_TARJ->MONTOCER:= mcer
      CER_TARJ->FECVTO  := dVenc
   endif
endif
aRta[1]:= sd
aRta[2]:= xcer
aRta[3]:= mcer
aRta[4]:= icer
Return aRta

***************
Function ComprasTar(titu,dmes,dano,tdolar,xCompDS3,xajustarseguro)
Local rta:= 0
Local po:= Cup_Item->(IndexOrd())
Local btarj:= {|| !PROPIO$NOPROPIO}
Local xpos
local bbloque
local xxxok
tDolar:= 0
xCompDS3:= {}
Cup_Item->(ordSetFocus(3))
Cup_Item->(cmpReturn(Str(Titu,8)+Str(dAno,4)+Str(dMes,2),,3,.f.))
ifnil(@xajustarseguro,.f.)
if xajustarseguro
   bbloque:= {|| Cup_Item->(!Eof() .and. titular==titu)}
else
   bbloque:= {|| Cup_Item->(!Eof() .and. ano==dano .and. mes==dmes .and. titular==titu)}
endif
While eval(bbloque)
   if xajustarseguro
      xxxok:= empty(cup_item->anoliq)
   else
      xxxok:= .t.
   endif
   if xxxok
      Cupones->(cmpReturn(cup_item->nroCupon,,2,.f.))
      rta+= impcuota(cup_item->cuota)
      if cupones->moneda=="D"
         tdolar+= impcuota(cup_item->cuota)
      endif
      if cupones->plan=="J  "
         if cup_item->cuota==cupones->cuotas
            xpos:= aScan(xCompDS3,{|x| x[1]==cupones->cuotas})
            if xpos==0
               aAdd(xCompDS3,{cupones->cuotas,0})
               xpos:= len(xCompDS3)
            endif
            xCompDS3[xpos,2]+= cupones->(round((total-(total/(1+comision)))/cuotas,2))
         endif
      endif
   endif
   Cup_Item->(dbSkip())
EndDo
xCompDS3:= aSort(xCompDS3,,,{|x,y| x[1] < y[1]})
Cup_Item->(ordSetFocus(po))
Return Rta

*************
Function InteresTar(titu,dCierreAnt,dCierreAct,dVencAnt,dproxvto,dtasa,dpagos,dSaldo,xIntCobF,xIntCobP,xOtrosGastos,xDescu,xAjuste,dDpagos,dDSaldo,xIntCobFD,xIntCobPD,totb3,xDDescu,xDOtrosGastos,xDAjuste,_pap,_pad,_pm,_tasaant)
Local rta:= {{0,0},{0,0}},xDPagos:= xpagos:= 0,xSaldo:= dSaldo,xDSaldo:= dDSaldo,xDUltPago:= xUltPago:= dVencAnt,xdDias,xdias,xDescuTarj:= xDDescuTarj:= 0
Local po:= Cta_Tarj->(IndexOrd())
Local btarj:= {|| !PROPIO$NOPROPIO}
Local xIF:= xIFD:= 0
Local xIP:= xIPD:= 0
local rl:= 0
local rtadp:= rtadf:= rtapp:= rtapf:= 0
if _pap==nil
   rl:= liquida->(recno())
   if liquida->(cmpreturn(str(titu,8)+str(year(dCierreAct),4)+str(month(dCierreAct),2),,2,.f.))
      _pap:= liquida->punacup
      _pad:= liquida->punacud
   else
      _pap:= 0
      _pad:= 0
   endif
   liquida->(dbgoto(rl))
endif

if _pm==nil
   //buscar en archivo de cierres
   _pm:= val(cierres->(cmpreturn(dCierreAct,{|| pagomin},2,.f.,.t.)))
endif

//aca va el monto maximo que puede estar impago... 
//en realidad no es el pago minimo sino el saldo minimo

_PagoMin:= max(dSaldo*((100-_pm)/100),0)
_PagoMinD:= max(dDsaldo*((100-_pm)/100),0)


if _tasaant==nil
    //esto esta mal es el cierre anterior
    xTIF:= ((_tem(year(dCierreAnt),month(dCierreAnt)) * 1.21)  /100)/30 //tasa diaria  iva incluido
else
    xTIF:= ( _tasaant / 100 ) / 30 //tasa diaria  iva incluido
endif


xTIP:= xTIF / 2
_pm:= .t.
_cpm:= .f.
_pmd:= .t.
_cpmd:= .f.


totb3:= 0
xDOtrosGastos:= 0
xAjuste:= 0
xDAjuste:= 0
xIntCobF:= 0
xIntCobP:= 0
xIntCobFD:= 0
xIntCobPD:= 0
Cta_Tarj->(ordSetFocus(1))
Cta_Tarj->(cmpReturn(Str(Titu,8)+DToS(dCierreAnt+1),,1,.t.))
While Cta_Tarj->(!Eof() .and. Titular==Titu .and. fecmov<=dCierreAct)
      do case
      Case cta_tarj->codint==2 .or. cta_tarj->codint==10
         ///////////////////
         if cta_tarj->moneda=="D"
            if Cta_Tarj->fecMov>dVencAnt .and. Round(xDSaldo,2)>0
               if _pmd
                  if round(xDSaldo,2)>round(_PagoMinD,2)
                     _cpmd:= .t.
                  endif
                  _pmd:= .f.
               endif

               xDdias:= Cta_Tarj->fecmov-xDUltPago

               if _cpmd
                  _ip:= Round(max(xDSaldo-_pad,0)*(xTIP*xDdias),2)
		  _pad+= _ip
		  _pad-= Round(Cta_Tarj->(Haber-Debe),2)
		  if _pad<0
		     _pad:= 0
		  endif		  
                  xIPD+= _ip
               else
                  _ip:= 0
               endif

               _if:= Round(xDSaldo*(xTIF*xDdias),2)
               xIFD+= _if

               xDSaldo+= Round(_if+_ip,2)
               rta[2,1]+= _if
               rta[2,2]+= _ip
	       rtadp+= _ip
	       rtadf+= _if

               xDUltPago:= Cta_Tarj->FecMov
            else
               xDdias:= 0
            endif

            xDSaldo-=Round(Cta_Tarj->(Haber-Debe),2)
            xDPagos+= Round(Cta_Tarj->(Haber-Debe),2)
         else
            if Cta_Tarj->fecMov>dVencAnt .and. Round(xSaldo,2)>0
               if _pm
                  if round(xSaldo,2)>round(_PagoMin,2)
                     _cpm:= .t.
                  endif
                  _pm:= .f.
               endif
               xdias:= Cta_Tarj->fecmov-xUltPago
               if _cpm
                  //_ip:= Round(max(xSaldo-_pap,0)*(xTIP*xdias),2)
                  _ip:= Round(max((xSaldo-_PagoMin)-_pap,0)*(xTIP*xdias),2) //cambiado el 23/03/17
		  _pap+= _ip
		  _pap-= Round(Cta_Tarj->(Haber-Debe),2)
		  if _pap<0
		     _pap:= 0
		  endif		  
                  xIP+= _ip
               else
                  _ip:= 0
               endif
               _if:= Round(xSaldo*(xTIF*xdias),2)
               xIF+= _if
               xSaldo+= Round(_if+_ip,2)
               rta[1,1]+= _if
               rta[1,2]+= _ip

	       rtapp+= _ip
	       rtapf+= _if
	       
	       
	       
               xUltPago:= Cta_Tarj->FecMov
            else
               xdias:= 0
            endif

            xSaldo-=Round(Cta_Tarj->(Haber-Debe),2)
            xPagos+= Round(Cta_Tarj->(Haber-Debe),2)
            //error(str(rtapp,10,2),str(rtapf,10,2),str(xsaldo,10,2))
            //error(str(xdias,10),str(xtif,10,6),str(xtip,10,6))

         endif
         if left(cta_tarj->nrorec,2)$"B3B5"
            totb3+= Round(Cta_Tarj->(Haber-Debe),2)
         endif
         ///////////////////
      Case Cta_Tarj->CodInt==6 // punitorios
         if Cta_Tarj->Moneda=="D"
            if alltrim(Cta_Tarj->USERID)=="PUNI"
               xIntCobPD+=Round(Cta_Tarj->(Debe-Haber),2)
            else
               xIntCobFD+=Round(Cta_Tarj->(Debe-Haber),2)
            endif
         else
            if alltrim(Cta_Tarj->USERID)=="PUNI"
               xIntCobP+=Round(Cta_Tarj->(Debe-Haber),2)
            else
               xIntCobF+=Round(Cta_Tarj->(Debe-Haber),2)
            endif
         endif
      Case Cta_Tarj->CodInt==8 // gastos
         if cta_tarj->moneda=="D"
            xDOtrosGastos+=Round(Cta_Tarj->(Debe-Haber),2)
            xDSaldo+= Round(Cta_Tarj->(Debe-Haber),2)
         else
            xOtrosGastos+=Round(Cta_Tarj->(Debe-Haber),2)
            xSaldo+= Round(Cta_Tarj->(Debe-Haber),2)
         endif
      Case Cta_Tarj->CodInt==12 // descuentos
         if cta_tarj->moneda=="D"
            xDDescuTarj+=Round(Cta_Tarj->(Haber-Debe),2)
            xDSaldo-= Round(Cta_Tarj->(Haber-Debe),2)
         else
            xDescuTarj+=Round(Cta_Tarj->(Haber-Debe),2)
            xSaldo-= Round(Cta_Tarj->(Haber-Debe),2)
         endif
      Case Cta_Tarj->CodInt==13 // ajuste
         if cta_tarj->moneda=="D"
            xDAjuste+=Round(Cta_Tarj->(Debe-Haber),2)
            xDSaldo+= Round(Cta_Tarj->(Debe-Haber),2)
         else
            xAjuste+=Round(Cta_Tarj->(Debe-Haber),2)
            xSaldo+= Round(Cta_Tarj->(Debe-Haber),2)
         endif
      EndCase
   Cta_Tarj->(dbSkip())
EndDo

xDias:= 0
if Round(xSaldo,2)>0 .and. myDate()>dVencAnt
   xdias:= dproxvto-xUltPago

   if _pm
      if round(xSaldo,2)>round(_PagoMin,2)
         _cpm:= .t.
      endif
      _pm:= .f.
   endif
   if _cpm
      //_ip:= Round(max(xSaldo-_pap,0)*(xTIP*xdias),2)
      _ip:= Round(max((xSaldo-_PagoMin)-_pap,0)*(xTIP*xdias),2) //cambiado el 23/03/17
      _pap+= _ip
      if _pap<0
	 _pap:= 0
      endif		  
      xIp+= _ip
   else
      _ip:= 0
   endif

   _if:= Round(xSaldo*(xTIF*xdias),2)
   xIF+= _if

   xSaldo+= Round(_if+_ip,2)
   rta[1,1]+= _if
   rta[1,2]+= _ip
   
   rtapp+= _ip
   rtapf+= _if

endif

if Round(xDSaldo,2)>0 .and. myDate()>dVencAnt
   xddias:= dproxvto-xDUltPago

   if _pmd
      if round(xDSaldo,2)>round(_PagoMinD,2)
         _cpmd:= .t.
      endif
      _pmd:= .f.
   endif
   if _cpmd
      _ip:= Round(max(xDSaldo-_pad,0)*(xTIP*xDdias),2)
      _pad+= _ip
      if _pad<0
	 _pad:= 0
      endif		  
      xIPD+= _ip
   else
      _ip:= 0
   endif

   _if:= Round(xDSaldo*(xTIF*xddias),2)
   xIFD+= _if

   xDSaldo+= Round(_if+_ip,2)
   rta[2,1]+= _if
   rta[2,2]+= _ip
   rtadp+= _ip
   rtadf+= _if

endif

xDescu:= xDescuTarj
xDDescu:= xDDescuTarj
rta[1,1]-= Round(xIntCobF,2)
rta[1,2]-= Round(xIntCobP,2)
rta[2,1]-= Round(xIntCobFD,2)
rta[2,2]-= Round(xIntCobPD,2)

if rta[1,1]<0
   rta[1,1]:= 0
endif
if rta[1,2]<0
   rta[1,2]:= 0
endif
if rta[2,1]<0
   rta[2,1]:= 0
endif
if rta[2,2]<0
   rta[2,2]:= 0
endif

rtapp-= Round(xIntCobP,2)
rtapf-= Round(xIntCobF,2)
rtadp-= Round(xIntCobPD,2)
rtadf-= Round(xIntCobFD,2)

if rtapp<0
    rtapp:= 0
endif
if rtapf<0
    rtapf:= 0
endif
if rtadp<0
    rtadp:= 0
endif
if rtadf<0
    rtadf:= 0
endif

rta:= {{rtapf,rtapp},{rtadf,rtadp}}

dPagos:= xPagos
dDPagos:= xDPagos
Cta_Tarj->(ordSetFocus(po))
Return rta

*************
Function CalculosTarj(titu,dCierreAnt,dCierreAct,dVencAnt,dtasa,dSaldo,buscadatos,xAjuste,ddSaldo,xDAjuste,_pap,_pad,_pm)
local totAnti:= 0
Local rta:= {}
local xintereses:= 0
local xDintereses:= 0
local xpagos:= 0
local xdpagos:= 0
local xdDpagos:= 0
local xDescuTarj:= 0
local xDDescuTarj:= 0
local xSaldo:= dSaldo
local xdSaldo:= ddSaldo
local xUltPago:= xDUltPago:= dCierreAnt
local xdias:= xdDias:= 0
Local po:= Cta_Tarj->(IndexOrd())
Local rn:= Cta_tarj->(recNo())
Local xIF:= 0
Local xIP:= 0
Local xIntcob:=0
Local xIntcobF:=0
Local xIntcobP:=0
Local xDIntcob:=0
Local xPer
Local xOtrosGastos:= 0
Local xDOtrosGastos:= 0
Local dMes:= 0,dAno:= 0
Local hSellados:= 0
Local hDSellados:= 0
Local bTarj:= {|| !PROPIO$NOPROPIO }
ifnil(@buscadatos,.f.)
xAjuste:= 0
xDAjuste:= 0
if buscadatos
   // calculo los dias de cierre, tasas de int. y vencim segun ultima liq
   ifnil(@dtasa,_Tem()*1.21/100/30)
   dSaldo:= 0
   ddSaldo:= 0
   tarjetas->(cmpReturn(titu,,1,.f.))
   liquida->(cmpReturn(str(tarjetas->titular+1,8),,2,.t.))
   liquida->(ordSetFocus(2))
   liquida->(dbSkip(-1))
   liquida->(ordSetFocus(1))
   if liquida->titular==tarjetas->titular
      dMes:= liquida->mes
      dAno:= liquida->ano
      dTasa:= liquida->tasaint/100/30
      dSaldo:= liquida->Sald_Act
      ddSaldo:= liquida->DSald_Act
      _pap:= liquida->punacup
      _pad:= liquida->punacud
      _pm:= liquida->pagomin
   else
      _pap:= 0
      _pad:= 0
      xPer:= GetCAct()
      if empty(xPer)
         Return Rta
      endif
      dano:= xPer[1]
      dmes:= xPer[2]
      _pm:= cierres->pagomin
   endif
   if !cierres->(cmpReturn(str(dano,4)+str(dmes,2),,1,.f.))
      Return Rta
   endif
   dCierreAct:= cierres->fecCierre
   dCierreAct:= if(myDate()>dCierreAct,dCierreAct,myDate())
   cierres->(dbSkip(-1))
   if !cierres->(bof())
      dCierreAnt:= cierres->fecCierre
      dVencAnt:= cierres->fecVenc
      cierres->(dbSkip())
   else
      dCierreAnt:= ctod('')
      dVencAnt:= ctod('')
   endif
endif
_puninue:= .f.
xSaldo:= dSaldo
xdSaldo:= ddSaldo
if dCierreAnt<ctod("20/10/2007")
   xUltPago:= dCierreAnt
   xDUltPago:= dCierreAnt
else
   _puninue:= .t.
   xUltPago:= dVencAnt
   xDUltPago:= dVencAnt
endif

/*
_pagomin es el saldo que puede quedar como minimo
si queda mas que eso entonces no se cumplio con el 
pago minimo
*/


_PagoMin:= max(xSaldo*((100-_pm)/100),0)

/*
_PagoMin:= max(xSaldo/2,0)

if dcierreAnt>ctod("20/10/2007")
    //ahora 100% del resumen
    _PagoMin:= 0
else
    //antes 50% del resumen
    _PagoMin:= max(xsaldo/2,0)
endif
*/

xTIF:= ((_tem() * 1.21)  /100)/30 //tasa diaria  iva incluido
xTIP:= xTIF / 2
_pm:= .t.
_cpm:= .f.



totAnti:= 0
Cupones->(dbSetOrder(1))
cupones->(dbSeek(str(titu,8),.f.))
while cupones->(!eof() .and. titular==titu)
   if cupones->anticipo>0 .and. cupones->fecpres>=dCierreAnt+1 .and. cupones->fecpres<=dCierreAct
      totAnti+= cupones->anticipo
   endif
   cupones->(dbSkip())
enddo
Cta_Tarj->(ordSetFocus(1))
Cta_Tarj->(cmpReturn(Str(Titu,8)+DToS(dCierreAnt+1),,1,.t.))
While Cta_Tarj->(!Eof() .and. Titular==Titu .and. fecmov<=dCierreAct)
      do case
      Case cta_tarj->codint==2 .or. cta_tarj->codint==10
         ///////////////////
         if cta_tarj->moneda=="D"
            if Cta_Tarj->fecMov>dVencAnt .and. Round(xDSaldo,2)>0
               xDdias:= Cta_Tarj->fecmov-xDUltPago
               xDIntereses+= Round(xDSaldo*(dTasa*xDdias),2)
               xDSaldo+=Round(xDSaldo*(dTasa*xDDias),2)
               xDUltPago:= Cta_Tarj->FecMov
            else
               xDdias:= 0
            endif
            xDSaldo-=Round(Cta_Tarj->(Haber-Debe),2)
            xDPagos+= Round(Cta_Tarj->(Haber-Debe),2)
         else
            if Cta_Tarj->fecMov>dVencAnt .and. Round(xSaldo,2)>0
               if _puninue
                  if _pm
                     if round(xSaldo,2)>round(_PagoMin,2)
                        _cpm:= .t.
                     endif
                     _pm:= .f.
                  endif
                  xdias:= Cta_Tarj->fecmov-xUltPago

                  if _cpm
                     //_ip:= Round(max(xSaldo-_pap,0)*(xTIP*xdias),2)
                     _ip:= Round(max((xSaldo-_PagoMin)-_pap,0)*(xTIP*xdias),2) //cambiado el 23/03/17
		     _pap+= _ip
  		     _pap-= Round(Cta_Tarj->(Haber-Debe),2)
  		     if _pap<0
		        _pap:= 0
 		     endif		  
                     xIp+= _ip
                  else
                     _ip:= 0
                  endif

                  _if:= Round(xSaldo*(xTIF*xdias),2)
                  xIF+= _if

                  xSaldo+= Round(_if+_ip,2)

                  xUltPago:= Cta_Tarj->FecMov
               else
                  xdias:= Cta_Tarj->fecmov-xUltPago
                  xIntereses+= Round(xSaldo*(dTasa*xdias),2)
                  xSaldo+=Round(xSaldo*(dTasa*xDias),2)
                  xUltPago:= Cta_Tarj->FecMov
               endif
            else
               xdias:= 0
            endif
            xSaldo-=Round(Cta_Tarj->(Haber-Debe),2)
            xPagos+= Round(Cta_Tarj->(Haber-Debe),2)
         endif
      Case Cta_Tarj->CodInt==6 // punitorios
         if cta_tarj->moneda=="D"
            xDIntCob+=Round(Cta_Tarj->(Debe-Haber),2)
         else
            if _puninue
               if alltrim(Cta_Tarj->USERID)=="PUNI"
                  xIntCobP+=Round(Cta_Tarj->(Debe-Haber),2)
               else
                  xIntCobF+=Round(Cta_Tarj->(Debe-Haber),2)
               endif
            else
               xIntCob+=Round(Cta_Tarj->(Debe-Haber),2)
            endif
         endif
      Case Cta_Tarj->CodInt==8 // otros gastos
         if cta_tarj->moneda=="D"
            xDOtrosGastos+=Round(Cta_Tarj->(Debe-Haber),2)
            xDSaldo+= Round(Cta_Tarj->(Debe-Haber),2)
         else
            xOtrosGastos+=Round(Cta_Tarj->(Debe-Haber),2)
            xSaldo+= Round(Cta_Tarj->(Debe-Haber),2)
         endif
      Case Cta_Tarj->CodInt==12 // descuentos
         if cta_tarj->moneda=="D"
            xDDescuTarj+=Round(Cta_Tarj->(Haber-Debe),2)
            xDSaldo-= Round(Cta_Tarj->(Haber-Debe),2)
         else
            xDescuTarj+=Round(Cta_Tarj->(Haber-Debe),2)
            xSaldo-= Round(Cta_Tarj->(Haber-Debe),2)
         endif
      Case Cta_Tarj->CodInt==13 // ajuste
         if cta_tarj->moneda=="D"
            xDAjuste+=Round(Cta_Tarj->(Debe-Haber),2)
            xDSaldo-= Round(Cta_Tarj->(Haber-Debe),2)
         else
            xAjuste+=Round(Cta_Tarj->(Debe-Haber),2)
            xSaldo-= Round(Cta_Tarj->(Haber-Debe),2)
         endif
      EndCase
   Cta_Tarj->(dbSkip())
EndDo
xdias:= 0
if _puninue
   if Round(xSaldo,2)>0 .and. myDate()>dVencAnt
      xdias:= myDate()-xUltPago
      //error(str(xsaldo,10,2)+str(xdias,10),dtoc(xultpago),"1111")
      if _pm
         if round(xSaldo,2)>round(_PagoMin,2)
            _cpm:= .t.
         endif
         _pm:= .f.
      endif
      if _cpm
         //_ip:= Round(max(xSaldo-_pap,0)*(xTIP*xdias),2)
         _ip:= Round(max((xSaldo-_PagoMin)-_pap,0)*(xTIP*xdias),2) //cambiado el 23/03/17
         _pap+= _ip
         if _pap<0
   	    _pap:= 0
         endif		  

         xIp+= _ip
         //error(str(xIP,10,2)+str(_pap,10,2),str(xTIP*xdias,10,5),"22222")

      else
         _ip:= 0
      endif

      _if:= Round(xSaldo*(xTIF*xdias),2)
      xIF+= _if

      xSaldo+= Round(_if+_ip,2)

      //error(str(xIF,10,2)+str(xSaldo,10,2),str(xTIF*xdias,10,5),"33333")

   endif

   xIF-= xIntCobF
   if xIF<0
      xIF:= 0
   endif
   xIP-= xIntCobP
   if xIP<0
      xIP:= 0
   endif
   
   //error(str(xIF,10,2),str(xIP,10,2),"44444")

else
   if Round(xSaldo,2)>0 .and. myDate()>dVencAnt
      xdias:= dCierreAct-xUltPago
      xIntereses+= Round(xSaldo*(dTasa*xdias),2)
      xSaldo+=Round(xSaldo*(dTasa*xDias),2)
   endif
   xIntereses-= Round(xIntCob,2)
   if xIntereses<0
      xIntereses:= 0
   endif
endif
if Round(xdSaldo,2)>0 .and. myDate()>dVencAnt
   xddias:= dCierreAct-xdUltPago
   xdIntereses+= Round(xdSaldo*(dTasa*xddias),2)
   xdSaldo+=Round(xdSaldo*(dTasa*xdDias),2)
endif
xdIntereses-= Round(xdIntCob,2)
if xdIntereses<0
   xdIntereses:= 0
endif
Cta_Tarj->(ordSetFocus(po))
Cta_tarj->(dbGoto(rn))
//                 1              2                  3             4             5          6              7                        8                    9                10                11                 12              13               14                   15                16                       17
Rta:= {Round(xIntereses+xIF+xIP,2),Round(xIntCob+xIntCobF+xIntCobP,2),Round(xDias,0),Round(xPagos,2),xUltPago,Round(xSaldo,2),Round(xOtrosGastos,2),Round(xDescuTarj,2),Round(xAjuste,2),Round(xDIntereses,2),Round(xDIntCob,2),Round(xDPagos,2),Round(xDSaldo,2),Round(xDDescuTarj,2),Round(totAnti,2),Round(xDOtrosGastos,2),Round(xDAjuste,2)}
Return rta

Function PagosTarj(titu,dCierreAct,dCierreAnt,xAjustes,xDescu)
local xPagos:= 0
local btarj:= {|| !PROPIO$NOPROPIO}
xAjustes:= 0
xDescu:= 0
Cta_Tarj->(ordSetFocus(1))
Cta_Tarj->(cmpReturn(Str(Titu,8)+DToS(dCierreAnt+1),,1,.t.))
While Cta_Tarj->(!Eof() .and. Titular==Titu .and. fecmov<=dCierreAct)
      if cta_tarj->codint==2 .or. cta_tarj->codint==10
         xPagos+= Round(Cta_Tarj->(Haber-Debe),2)
      Endif
      if cta_tarj->codint==13
         xAjustes+= Round(Cta_Tarj->(Haber-Debe),2)
      Endif
      if cta_tarj->codint==12
         xDescu+= Round(Cta_Tarj->(Haber-Debe),2)
      Endif
   Cta_Tarj->(dbSkip())
EndDo
Return Round(xPagos,2)

*********************
* Cobros a clientes *
*********************


Function arreImpu()
Select tarjetas
go top
While !Eof()
   if dni==titular
      xtej:= .f.
      xok:= .t.
      if en_ajt(tarjetas->titular,,tarjetas->ntarj)
         abog:= caj_tarj->abogado
         if abog==0
            abog:= 4
         endif
         if T_en_Abo()
            xok:= .f.
         else
            xtej:= .t.
         endif
      endif
      if xok
         ImputaMov(tarjetas->titular,tarjetas->ntarj,0,"AJUSTE","",0,,if(xtej,"E"," "),,"P")
         ImputaMov(tarjetas->titular,tarjetas->ntarj,0,"AJUSTE","",0,,if(xtej,"E"," "),,"D")
      endif
   endif
   select tarjetas
   dbSkip()
EndDo
Return

Function DolarPesos(dPagos,dSaldoAlDia,ddPagos,ddSaldoAlDia)
if dPagos>dSaldoAldia
   //es probable que se este pagando con pesos el saldo en dolares
   excpesos:= dPagos-dSaldoAlDia
   if ddPagos<dDSaldoAlDia
      xcoti:= 1
      //tomo el excedente de pesos y lo convierto a dolares y lo aplico al saldo en dolares
      excpesos:= excpesos/xcoti
      if excpesos > (dDSaldoAlDia-ddPagos)
         //el excedente en pesos sobra
         excpesos:= dDSaldoAlDia-ddPagos
      endif
      ddPagos+= excpesos
      dPagos-= excpesos*xcoti
      ReDrawGet(getList)
      Error("Sr.Cliente. de su pago en pesos,","se tomar n "+alltrim(str(excpesos*xcoti,10,2)),"para el saldo en dolares por u$s "+alltrim(str(excpesos,10,2)))
   endif
endif
return .t.


************************************
* PROYECCION DE DEUDA DE CLIENTES
*     DE TARJETAS DE CREDITO

Function Proye_Deuda(xTarj)
local Scr:= SaveScreen()
local Tarj:= Space(19)
local xx,xPagos,xDPagos,dCierreAnt,dCierreAct,xSaldAct,dVencAnt,calc:= {},xOtrosGastos,dDni:= 0
local dano,danoPrev
local dmes,dmesPrev
local deta:= 'N',h
local aInfo:= {},tgautor:= 0,tautor:= 0,aInfoBole:= {}
local btarj
local xtotp
local xtotb
btarj:= {|| !Propio$NOPROPIO}
while .t.
   h:= 1
   Restore Screen From Scr
   if xTarj!=nil
      Tarj:= xTarj
      if !tarjetas->(cmpReturn(Tarj,,3,.f.))
         Error("tarjeta invalida","verifique!!!")
         Return
      endif
      if !tarjetas->(cmpReturn(tarjetas->titular,,1,.f.))
         Error("tarjeta sin titular","verifique!!!")
         Return
      endif
   else
      nRecu(10,10,20,75)
      @ 11,11 Say "DNI:" Color nGetColor(6) Get dDNI      Picture "99999999" valid {|| xx:= ayuTarj(@dDNI,@Tarj), If(xx,Say(mae_cli->nombre,11,35),Say(space(50),11,35)),If(xx,Say(tarjetas->ntarj,12,35),Say(space(50),12,35)),xx}
      @ 12,11 Say "Detallado:" Get deta Picture "!" valid deta$'SN'
      Read
      if lastkey()==27
         exit
      endif
   endif
   if en_ajt(tarjetas->titular,,tarjetas->ntarj)
      if t_en_abo()
         Error("tarjeta en legales")
         Return
      else
         Error("tarjeta en ExtraJudicial")
      endif
   endif
   liquida->(cmpReturn(str(tarjetas->titular+1,8),,2,.t.))
   liquida->(ordSetFocus(2))
   liquida->(dbSkip(-1))
   liquida->(ordSetFocus(1))
   if liquida->titular==tarjetas->titular
      dMes:= liquida->mes
      dAno:= liquida->ano
   else
      // si no hay resumenes busco el mes del primer cupon
      cup_item->(cmpReturn(Str(tarjetas->Titular),,3,.f.))
      if cup_item->titular==tarjetas->titular
         dano:= cup_item->ano
         dmes:= cup_item->mes
      else
         dano:= year(myDate())
         dmes:= month(myDate())
      endif
   endif
   dMesPrev:= dMes
   dAnoPrev:= dAno
   if !cierres->(cmpReturn(str(dano,4)+str(dmes,2),,1,.f.))
      Error("Error Archivo de cierres","probable problema de indices","verifique")
      exit
   endif
   dCierreAct:= cierres->fecCierre
   cierres->(dbSkip(-1))
   if !cierres->(bof())
      dCierreAnt:= cierres->fecCierre
      dVencAnt:= cierres->fecVenc
      cierres->(dbSkip())
   else
      dCierreAnt:= ctod('')
      dVencAnt:= ctod('')
   endif
   if !tarjetas->(cmpReturn(tarjetas->titular,,1,.f.))
      Error("tarjeta sin titular","verifique!!!")
      Return
   endif
   StartPrn(if(xTarj!=nil,.t.,nil),1)
   xSaldAct:= 0
   xInteres:= 0
   titu_proye(@h,dMesPrev,dAnoPrev)
   aInfoBole:= {}
   if boletin_dni(tarjetas->titular,@aInfoBole)
      ? nNegrita("Bolet¡n Protectivo")
      ? "TARJETA             FECHA    MOTIVO IMP"
      for i:= 1 to len(aInfoBole)
         ? aInfoBole[i,1],aInfoBole[i,2],aInfoBole[i,3],aInfoBole[i,4]
      endfor
      ? Replicate("Ä",80)
   endif
   aj:= en_ajt(tarjetas->titular,,tarjetas->ntarj)
   if aj
      ? "ATENCION: Tarjeta con tr mites legales. Fecha E.J.:",caj_tarj->fecha
   endif
   if liquida->(cmpReturn(str(tarjetas->titular)+Str(dano,4)+Str(dmes,2),,2,.f.))
      calc:= CalculosTarj(tarjetas->titular,dCierreAnt,myDate(),dVencAnt,liquida->tasaInt/100/30,liquida->Sald_act,,,liquida->dSald_act,0,liquida->punacup,liquida->punacud,liquida->pagomin)
      if !empty(calc)
         xSaldAct:= calc[6]
         xDSaldAct:= calc[13]
         xPagos:=   calc[4]
         xDPagos:=   calc[12]
         xInteres:= calc[2]
         xDInteres:= calc[11]
         xIntACob:= calc[1]
         xDIntACob:= calc[10]
         xOtrosGastos:= calc[7]
         xDescuTarj:= calc[8]
         xDDescuTarj:= calc[14]
         xAjuste:= calc[9]
         xDAjuste:= calc[17]
         xAnticipos:= calc[15]
         xDOtrosGastos:= calc[16]
      else
         xSaldAct:= 0
         xDSaldAct:= 0
         xPagos:=   0
         xDPagos:= 0
         xInteres:= 0
         xDInteres:= 0
         xIntACob:= 0
         xDIntACob:= 0
         xOtrosGastos:= 0
         xDescuTarj:= 0
         xDDescuTarj:= 0
         xAjuste:= 0
         xDAjuste:= 0
         xAnticipos:= 0
         xDOtrosGastos:= 0
      endif
      descauto->(dbsetorder(2))
      if descauto->(dbseek(tarjetas->titular,.f.,.t.))
         if descauto->importe>0 .and. descauto->fecha>=mydate()
            ? "Cancela con: $"+alltrim(str(descauto->importe))
	    ?? ". Autorizado por "+n_whoami(descauto->userid)
	    ?? ". Valido hasta el "+dtoc(descauto->fecha)
         endif
      endif
      descauto->(dbsetorder(1))
      if deta=='S'
         ? "Periodo.....:",CMonth(aToD({01,dMes,dAno})),Str(dAno,4)
         ? "Ult.Liquid..:",liquida->nroliq
         ? "Saldo Ant...:",liquida->sald_ant,liquida->dsald_ant
         ? "Pagos ......:",str(liquida->pagos+xAnticipos,10,2),liquida->dpagos
         ? "Ant.Imp.Ser.:",Str(xAnticipos,10,2)
         ? "Compras.....:",liquida->compras,liquida->dcompras
         ? "Sellados....:",liquida->sellados,liquida->dsellados
         ? "Intereses...:",liquida->intereses,liquida->dintereses
         ? "Exceso......:",liquida->exceso
         ? "Descuentos..:",liquida->descuentos,liquida->DDESCUENTO
         ? "Ajuste......:",liquida->ajuste,liquida->dajuste
         ? "Saldo.......:",liquida->sald_act,liquida->dsald_act
         ? "Pagos Mes...:",Str(xPagos,10,2)  ,Str(xdPagos,10,2)
         ? "Int.Cobrados:",Str(xInteres,10,2),Str(xdInteres,10,2)
         ? "Int.a Cobrar:",Str(xIntACob,10,2),Str(xdIntACob,10,2)
         ? "Otros Gastos:",Str(xOtrosGastos,10,2),Str(xDOtrosGastos,10,2)
         ? "Desc. Mes...:",Str(xDescuTarj,10,2)
         ? "Ajuste......:",Str(xAjuste,10,2),Str(xDAjuste,10,2)
         ? Replicate("Ä",80)
      else
         ? "Saldo.......:",liquida->sald_act,liquida->dsald_act
         ? "Pagos Mes...:",Str(xPagos+xAnticipos,10,2)  ,Str(xdPagos,10,2)
         ? "Ant.Imp.Ser.:",Str(xAnticipos,10,2)
         ? "Int.Cobrados:",Str(xInteres,10,2),Str(xdInteres,10,2)
         ? "Int.a Cobrar:",Str(xIntACob,10,2),Str(xdIntACob,10,2)
         ? "Otros Gastos:",Str(xOtrosGastos,10,2),Str(xDOtrosGastos,10,2)
         ? "Desc. Mes...:",Str(xDescuTarj,10,2),Str(xDDescuTarj,10,2)
         ? "Ajuste......:",Str(xAjuste,10,2),Str(xDAjuste,10,2)
         ? Replicate("Ä",80)
      endif
      dMes++
      if dMes>12
         dMes:=1
         dAno++
      endif
   else
      calc:= CalculosTarj(tarjetas->titular,,,,,,.t.)
//    xIntereses/xIntCob/xDias/xPagos/xUltPago/xSaldo/xOtrosGastos
      if !empty(calc)
         xSaldAct:= calc[6]
         xPagos:=   calc[4]
         xInteres:= calc[2]
         xIntACob:= calc[1]
         xOtrosGastos:= calc[7]
         xDescuTarj:= calc[8]
         xDDescuTarj:= calc[14]
         xAjuste:= calc[9]
         xDAjuste:= calc[17]
         xDSaldAct:= calc[13]
         xDPagos:=   calc[12]
         xDInteres:= calc[11]
         xDIntACob:= calc[10]
         xAnticipos:= calc[15]
         xDOtrosGastos:= calc[16]
      else
         xSaldAct:= 0
         xPagos:=   0
         xInteres:= 0
         xIntACob:= 0
         xOtrosGastos:= 0
         xDescuTarj:= 0
         xDDescuTarj:= 0
         xAjuste:= 0
         xDAjuste:= 0
         xDSaldAct:= 0
         xDPagos:= 0
         xDInteres:= 0
         xDIntACob:= 0
         xAnticipos:= 0
         xDOtrosGastos:= 0
      endif
   endif
   If deta=='S'
      ? "Saldo Actual ->                                                  ",Str(xSaldAct,10,2),Str(xDSaldAct,10,2)
   else
      ? "Saldo Actual ->   $"+Str(xSaldAct,10,2)+" U$S"+Str(xDSaldAct,10,2)
   endif
   if Cup_Item->(cmpReturn(Str(tarjetas->titular)+Str(dano,4)+Str(dmes,2),,3,.t.))
      Cup_Item->(ordSetFocus(3))
      tcontCup:= ttotImp:= dttotImp:=0
      while Cup_Item->(!Eof() .and. titular==tarjetas->titular)
          xMes:= Cup_Item->mes
          xAno:= Cup_Item->Ano
          titu_proye(@h,dMesPrev,dAnoPrev)
          ? PadR(CMonth(aToD({01,xMes,xAno})),10)+' '+Str(xAno,4)
          xtotp:= xtotb:= 0
          contCup:= totImp:= dtotImp:= 0
          while Cup_Item->(!Eof() .and. titular==tarjetas->titular .and. mes==xMes .and. ano==xAno)
	      if empty(cup_item->nroliq)
                cupones->(cmpReturn(cup_Item->nrocupon,,2,.f.))
                if deta=='S'
                   if contcup>0
                      titu_proye(@h,dMesPrev,dAnoPrev)
                      ? Space(15)
                   endif
                   ?? '',cupones->nrocupon,Str(cup_Item->cuota)+'/'+Str(cupones->cuotas),comercio->(cmpReturn(cupones->comercio,{|| left(nombre,20) },1,.f.)),cupones->moneda,impcuota(cup_item->cuota)
                endif
                contCup++
                if cupones->moneda=="D"
                   dtotImp+= impcuota(cup_item->cuota)
                else
                   totImp+= impcuota(cup_item->cuota)
                   if alltrim(cupones->cheque)=="BONOS"
                      xtotb+= impcuota(cup_item->cuota)
                   else
                      if !empty(cupones->cheque)
                         xtotp+= impcuota(cup_item->cuota)
                      else
                         xtotb+= impcuota(cup_item->cuota)/2
                         xtotp+= impcuota(cup_item->cuota)/2
                      endif
                   endif
                endif
	     endif
             cup_Item->(dbSkip())
          endDo
          if deta=='S'
             ?? 'ÄÄ> $'+Str(totImp,10,2)+' U$S'+Str(dtotImp,10,2)
          else
             ?? '   $'+Str(totImp,10,2)+' U$S'+Str(dtotImp,10,2) //+' en Bonos:'+Str(xtotb,10,2)+' en $:'+Str(xtotp,10,2)
          endif
          tcontCup+=contcup
          ttotImp+=totImp
          dttotImp+=dtotImp
      endDo
      if deta=='S'
         ? 'Totales                                                      ÄÄ> $'+Str(ttotImp+xSaldAct,10,2)+' U$S'+Str(dttotImp+xDSaldAct,10,2)
      else
         ? "Totales:          $"+Str(ttotImp+xSaldAct,10,2)+" U$S"+Str(dttotImp+xdSaldAct,10,2)
      endif
      Cup_Item->(ordSetFocus(1))
   endif
   aInfo:= {}
   tgautor:= 0
   tautor:= autor_dni(tarjetas->titular,@ainfo)
   if !empty(aInfo)
      titu_proye(@h,dMesPrev,dAnoPrev)
      ?
      ? "Autorizaciones pendientes"
      ? Replicate("Ä",80)
      ? nComprime(" Autoriz.   Fecha   Imp.Cta. Ct.  Total        Comercio        Tarjeta      Operador")
      ? Replicate("Ä",80)
      for i:= 1 to len(aInfo)
         titu_proye(@h,dMesPrev,dAnoPrev)
         SetComp(.t.)
         ? Str(aInfo[i,1],10),aInfo[i,2],str(aInfo[i,6],8,2),str(aInfo[i,5],2),str(aInfo[i,7],8,2),comercio->(cmpReturn(aInfo[i,4],{|| str(comercio)+'-'+left(nombre,15)},1,.f.)),aInfo[i,8],n_WhoAmi(aInfo[i,9])
         SetComp(.f.)
         tgautor+=aInfo[i,7]
      endfor
      SetComp(.t.)
      ? "                    ",Str(tautor,7,2),Str(tgautor,11,2)
      SetComp(.f.)
   endif
   ?
   ConsRec(,,tarjetas->titular,.f.)
   eject
   endPrn(,,6,,,,.t.)
   if xTarj!=Nil
      exit
   else
      loop
   endif
enddo
Restore Screen From Scr

Return nil

Function titu_proye(h,dMes,dAno)
if h==1 .or. (pRow()>ObtUltLin()-2 .and. !prdev())
   if h>1
      eject
   endif
   ? nNegrita("PROYECCION DE TARJETAS DE CREDITO")
   ?? "   Solicitud:",tarjetas->nrosol
   ? "Tarjeta:",tarjetas->ntarj,mae_cli->(cmpReturn(tarjetas->titular,{|| nombre},1,.f.))
   if !Empty(tarjetas->Garante)
      ? "Garantia:",tarjetas->Garante,mae_cli->(cmpReturn(tarjetas->garante,{|| nombre},1,.f.,.t.))
   endif
   ? 'Venc.:',tarjetas->venc,'L¡mite Compras:',Tarjetas->LimCom,'L¡mite Cr‚dito:',Tarjetas->LimCre
   ? "Periodo",Str(dMes,2)+'/'+Str(dAno,4),"     Emisi¢n:",myDate(),"  Hoja:",Str(h++,3)
   ? Replicate("Í",80)
endif
Return


************************************
* LISTADO DE CUPONES POR COMERCIO
*
* .fe.12/94

procedure lCupCome()
local rx:=24,ry:=15
local pa
local nCom,ecom,tFecha
local fec1,fec2
save screen to pa
fec1=fec2:=myDate()
eCom="S"
nCom:=0
tfecha=1
if !n_Login()
   Return
endif
if !Autorizado({"SUPER","SUPLENTE"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif

do while .t.
  lcom:= {}
  dDni:= 0
  cajas(ry-1,rx-2,ry+5,rx+50)
  @ry,rx say "Elegir comercio?" color ngetcolor(6) Get eCom picture "!" valid eCom $"SN"
  read
  if lastkey()=27
      exit
  endif
  if ecom="S"
       lcom:= {}
       while .t.
          @ry,rx say "Numero del Comercio:" color ngetcolor(6) get nCom Picture "99999" valid {|| xx:= ayuComercios(@nCom),Say(left(COMERCIO->NOMBRE,20),ry,rx+28),xx}
          Read
          if (lastkey()==27)
             exit
          endif
          if aScan(lcom,ncom)==0
             aAdd(lcom,ncom)
          endif
       enddo
       if len(lcom)==0
          loop
      endif
   else
       nCom:=0
       @ry,rx say "Seleccion: TODOS LOS COMERCIOS" ctx
  endif
  tfecha=1
  @ry+2,rx say "Ordenado por fecha de:" ctx
  @ry+2,rx+25 prompt "PRESENTACION"
  @ry+2,rx+40 prompt " PAGO "
  menu to tFecha
  if tfecha=0
      exit
  endif
  @ry+4 ,rx say "Fecha desde:" ctx get fec1
  @ry+4 ,rx+23 say "hasta:" ctx get fec2 valid fec2>=fec1 .or. lastkey()=K_LEFT
  read
  if lastkey()==27
     exit
  endif
  private xp
  private hoja:=1
  if len(lcom)>0
     for xi:= 1 to len(lcom)
        infCupCome(lCom[xi],tFecha,fec1,fec2,xi==1,xi==len(lcom))
     endfor
  else
     infCupCome(nCom,tFecha,fec1,fec2,.t.,.t.)
  endif
  rest scree from pa
enddo
rest scree from pa
return

Procedure InfCupCome
 Parameters nCom,tFecha,fec1,fec2,pini,pfin
 local or
 scr=savescreen()
 sl=select()
 select cupones
 or=indexord()
 If tfecha=1
   set order to 4 //dtos(fecpres)+str(comercio)
   xcond="FecPres<=fec2 .and. !eof()"
 else
   set order to 3 //dtos(fecpago)+str(comercio)
   xcond="FecPago<=fec2 .and. !eof()"
 endif
 nnk=CmpReturn(dtos(fec1),,,.t.)
 if if(tfecha=1,fecpres>fec2,fecpago>fec2) .or. eof()
   error("No hay cupones que listar")
   set order to or
   select (sl)
   return
 endif
 _xp:= 0
 if pini
    StartPrn(,1)
    if lastkey()=27
      ClosePrn()
      error("Operaci¢n Cancelada")
      set order to or
      select (sl)
      return
    endif
    if len(lcom)>0
       sscom:= ""
       for xxi:= 1 to len(lcom)
          sscom+= "-"+alltrim(str(lCom[xxi]))
       endfor
       sscom:= substr(sscom,2)
    else
       sscom:= alltrim(str(ncom))
    endif
    if !PrDev()
      addproceso("SUBDIARIO CUPONES","PERIODO "+if(tfecha==1,"PRESENTACION","PAGO")+" "+dtoc(fec1)+" "+dtoc(fec2)+" "+sscom)
      _xp:= procesos->(recno())
    else
      _xp:= 0
    endif
 endif
 nncomis=0
 ntporc=0
 ntcomis=0
 ntsubtot=0
 ntimcuota=0
 ntmtotal=0

 antporc:= {0,0}
 antcomis= {0,0}
 antsubtot= {0,0}
 antimcuota= {0,0}
 antmtotal= {0,0}
 ancup= {0,0}
 anccup= {0,0}

 ngcomis=0
 ngporc=0
 ncup=0
 nccup=0
 ngsubtot=0
 ngimcuota=0
 ngmtotal=0
 fecAux:= fec1
 prTitCupCom()
 if !Empty(ncom)
    ? "Comercio:"+Str(ncom,5)+" - "+alltrim(comercio->(Cmpreturn(ncom,{||nombre},1)))
 endif
 do while &xcond
    if !empty(nCom)
      if comercio!=nCom
         skip
         loop
      endif
    endif
    //prTitCupCom(.t.)
    ocomercio=comercio
    If tfecha=1
       oFecha:= FecPres
       xCond2:= "!eof() .and. FecPres==oFecha"
    else
       oFecha:= FecPago
       xCond2:= "!eof() .and. FecPago==oFecha"
    endif
    if Empty(ncom)
       ? "Comercio:"+Str(ocomercio,5)+" - "+alltrim(comercio->(Cmpreturn(ocomercio,{||nombre},1)))
    endif
    do while &xcond2 .and. if(nCom=0,comercio=ocomercio,comercio=nCom)
     prTitCupCom()
     SETCOMP(.T.)
     ?FecPres,FecPago,NroCupon,"",NTarj,mae_cli->(CmpReturn(cupones->DNI,{||Left(nombre,25)},1,.t.,.t.))+" "
     if !Empty(plan)
        if (comercio==3000 .or. comercio==3001) .and. plan<>"MAR" .and. cupones->fecalt>ctod("21/01/2005") .and. cupones->fecalt<=ctod("31/01/2012")
            msubtot=total
            mtotal=msubtot/(1+comision)
            mcomision=round((msubtot-mtotal),2)
            manticli:= mcomision
            if cupones->fecalt>ctod("12/11/2007")
               mtotal:= int(total-(mcomision*0.70))
	    else   
               mtotal:= int(total-(mcomision/2))
	    endif   
            if cupones->fecalt>=ctod("26/09/2006")
               //redondear el capital de 5 en 5
               auxi:= val(substr(str(mtotal,10,2),7,1))
               do case
               case auxi==0
                  xsuma:= 0
               case auxi==1
                  xsuma:= -1
               case auxi==2
                  xsuma:= -2
               case auxi==3
                  xsuma:= 2
               case auxi==4
                  xsuma:= 1
               case auxi==5
                  xsuma:= 0
               case auxi==6
                  xsuma:= -1
               case auxi==7
                  xsuma:= -2
               case auxi==8
                  xsuma:= 2
               case auxi==9
                  xsuma:= 1
               endcase
            else
               xsuma:= 0
            endif
            mtotal+= xsuma
            mcomision= round(msubtot-mtotal,2)
         else
            msubtot=total
            mcomision=msubtot-(msubtot/(1+comision))
            mtotal=msubtot-mcomision
         endif
     else
        if comercio==98 .or. comercio==99 .or. comercio==100 .or. comercio==101 .or. comercio==103 .or. comercio==106
           msubtot=total
           mtotal=msubtot/(1+(comision/100))
           mcomision=msubtot-mtotal
        else
           msubtot=total
           mcomision=msubtot*comision*0.01
           mtotal=msubtot-mcomision
        endif
     endif
     ntporc+=comision
     ntcomis+=round(mcomision,2)
     ntsubtot+=round(msubtot,2)
     ntimcuota+=round(impcuota,2)
     ntmtotal+= round(mtotal,2)
     if sucursal>0
        xx:= sucursal/2	
        antporc[xx]+=comision
        antcomis[xx]+=round(mcomision,2)
        antsubtot[xx]+=round(msubtot,2)
        antimcuota[xx]+=round(impcuota,2)
        antmtotal[xx]+= round(mtotal,2)
        ancup[xx]++
        anccup[xx]++
     endif
     ncup++
     nccup++
     ??impcuota,"",cuotas,"",str(total,11,2),space(7),str(mcomision,6,2)
     ??str(mtotal,10,2),sucursal,tipoplan
     SETCOMP(.F.)
     work()
     skip
    enddo
    setcomp(.t.)
    ?
    for xs:= 1 to 2
       if anccup[xs]>0
          ?"Totales Suc: "+str(xs*2,2)+"      ->   N£mero de Cupones:"+str(anccup[xs],5)+space(31-9)
          ??str(antimcuota[xs],12,2),space(4),str(antsubtot[xs],11,2),space(7) //str(ntcomis/ntsubtot*100,6,2)+"%"
          ??str(antcomis[xs],11,2)+str(antmtotal[xs],11,2)
       endif	
    endfor
    ?"Totales del Comercio ->   N£mero de Cupones:"+str(nccup,5)+space(31-9)
    ??str(ntimcuota,12,2),space(4),str(ntsubtot,11,2),space(7) //str(ntcomis/ntsubtot*100,6,2)+"%"
    ??str(ntcomis,11,2)+str(ntmtotal,11,2)
    setcomp(.f.)
    ngporc+=ntporc
    ngcomis+=round(ntcomis,2)
    ngsubtot+=round(ntsubtot,2)
    ngimcuota+=round(ntimcuota,2)
    ngmtotal+=round(ntmtotal,2)
    nncomis=ntporc:=nccup:=ntcomis:=ntsubtot:=ntimcuota:=ntmtotal:= 0
    anccup:= {0,0}
 enddo
 if nCom=0
     ?
     setcomp(.t.)
     ?"Totales Generales ->     "
     ??" N£mero de cupones:"+str(ncup,5)+space(56-34)
     ??str(ngimcuota,12,2),space(4),str(ngsubtot,11,2),space(7) //str(ngcomis/ngsubtot*100,6,2)+"%"
     ??str(ngcomis,11,2)+str(ngmtotal,11,2)
     setcomp(.f.)
 endif
 if pfin
    eject
    endprn(,,,,,pSubdiarios)
    if _xp>0
       endproceso(,_xp)    
    endif
 endif
 set order to or
 select (sl)
 rest scree from scr
return

Procedure PrTitCupCom()
if hoja==1 .or. prow()>60
   if hoja>1
      eject
   endif
   ? nExpande("   LISTADO DE CUPONES POR COMERCIO")
   if nCom=0
      s="Todos los Comercios | Comercio:"
      s=s+Str(cupones->comercio,5)+" - "+alltrim(comercio->(Cmpreturn(cupones->Comercio,{||nombre},1)))
   else
      s=""
   endif
  s=PadC(s,70)
  s+="Hoja:"+Transform(hoja++,"999")
  ? s
  s:="Por Fecha de "
  if tfecha=1
    s+="Presentaci¢n"
   else
    s+="Pago"
  endif
  s+=",  entre el "+dtoc(fec1)+" y el "+dtoc(fec2)
  ?PadC(s,80)
  ?PadR(empresa,53)+"Fecha de Emisi¢n:"+dtoc(myDate())
  setcomp(.t.)
  ?replicate("-",135)
  ?"F. PRES. F. PAGO    CUPON  TARJETA_NUMERO      NOMBRE DEL CLIENTE         I. CUOTA CUOTAS   SUBTOT    %COMIS COMISION  TOTAL SUC"
  ?REPLICATE("-",135)
  setcomp(.f.)
endif
return

***************************
* utilizada en pagos de creditos


*************
Procedure Info_Cupones()
// listado de cupones procesados para liquidar en un periodo
local scr:= saveScreen()
local dmes:= month(myDate()),dano:= year(myDate()),narea,tmp,h:= 1,dmodo:= " ",aj,ok
while .t.
   dmodo:= " "
   nRecu(10,10,20,70)
   @ 11,11 Say "Mes:" Get dmes Picture '99' Valid dmes>=1 .and. dmes<=12
   @ 12,11 Say "A¤o:" Get dano Picture '9999'
   @ 13,11 Say "Accion [J]udicial [F]ama [A]mbos:" Get dmodo Picture '!' valid dmodo$"JFA"
   Read
   Read
   if lastkey()!=27
      cup_item->(ordSetFocus(1))
      if !cup_item->(cmpReturn(str(dano,4)+str(dmes,2),,1,.f.))
         error("no hay datos para listar")
         loop
      endif
      tmp:= getnomdbfAux("cup")
      aStru:={}
      aAdd(aStru,{'nrocupon','N',8,0})
      aAdd(aStru,{'titular ','N',8,0})
      aAdd(aStru,{'cuota   ','N',2,0})
      aAdd(aStru,{'impcuota','N',10,2})
      aAdd(aStru,{'cuotas  ','N',2,0})
      aAdd(aStru,{'fecmov  ','D',8,0})
      dbCreate(tmp,aStru)
      nUse(tmp,{},.f.,.t.)
      narea:= select()
      index on titular to (left(tmp,8))
      totcup:= totcta:= tcup:= 0
      xtotcup:= xtotcta:= xtcup:= 0
      startprn(,1)
      while cup_item->(!eof() .and. mes==dmes .and. ano==dano)
         if cupones->(cmpReturn(cup_item->nrocupon,,2,.f.))
             //fijarse si tarjeta en aj
             ok:= .f.
            if dmodo$"JF"
               tarjetas->(cmpReturn(cupones->titular,,1,.f.))
               aj:= en_AJT(tarjetas->titular,,tarjetas->ntarj)
               if dmodo=="J" .and. aj
                  ok:= .t.
               endif
               if dmodo=="F" .and. !aj
                  ok:= .t.
               endif
            else
               ok:= .t.
            endif
            if ok
               (narea)->(ndbAppend())
               replace (nArea)->nrocupon with cup_item->nrocupon
               replace (nArea)->titular  with cup_item->titular
               replace (nArea)->cuota    with cup_item->cuota
               replace (nArea)->impcuota with ImpCuota(cup_item->cuota)
               replace (nArea)->cuotas   with cupones->cuotas
               replace (nArea)->fecmov   with cupones->fecmov
            endif
         endif
         cup_item->(dbskip())
         work()
      enddo
      (nArea)->(dbGoTop())
      while (nArea)->(!eof())
         ctaprev:= (narea)->titular
         totcup:= totcta:= tcup:= 0
         while (nArea)->(!eof() .and. titular==ctaprev)
            if h==1 .or. prow()>(ObtUltLin()-4)
               // titulo
               if h>1
                  eject
               endif
               ? "Listado de cupones liquidados en:",Str(dmes,2),Str(dAno,4),"  hoja:",str(h++,4)
               SetComp(.t.)
               ? " Cupon  titular  Nombre                         ctas.  imp.cta.   imp.cupon f.compra   subtotales"
               SetComp(.f.)
               ? Replicate('Ä',70)
            endif
            SetComp(.t.)
            ? (nArea)->nrocupon,;
              (nArea)->titular ,;
              mae_cli->(cmpreturn((nArea)->titular,{|| left(nombre,30)},1,.f.)),;
              (nArea)->(str(cuota)+'/'+str(cuotas)),;
              (nArea)->impcuota,;
              (nArea)->(str(cuotas*impcuota,10,2)),;
              (nArea)->fecmov
            SetComp(.f.)
            totcta+= (nArea)->impcuota
            totcup+= (nArea)->(impcuota*cuotas)
            tcup++
            (nArea)->(dbSkip())
         enddo
         SetComp(.t.)
         ?? '',str(totcta,10,2),str(totcup,10,2)
         SetComp(.f.)
         xtotcta+=totcta
         xtotcup+=totcup
         xtcup+=tcup
      enddo
      ? Replicate('Ä',70)
      ? 'Total de importe de cuota:',str(xtotcta,10,2)
      ? 'Total de importe de cupon:',str(xtotcup,10,2)
      ? 'Cantidad de cupones:',str(xtcup,10)
      ? Replicate('Ä',70)
      eject
      endprn()
      (nArea)->(nUse())
      fErase(tmp)
      fErase(left(tmp,8)+OrdBagExt())
   else
      exit
   endIf
enddo
Restore Screen From Scr
Return

*************
Procedure Cupones_Dia()
// listado de cupones procesados en un dia
local scr:= saveScreen()
local h:= 1,dFecha:= myDate()
if !n_Login()
   Return
endif
while .t.
   H:= 1
   xCtrl:= "N"
   nRecu(10,10,20,70)
   @ 11,11 Say "Fecha:" Get dFecha
   @ 12,11 Say "Para Control:" Get xCtrl Picture "!" valid xCtrl$"SN"
   Read
   if lastkey()!=27
      cupones->(ordSetFocus(4))
      if !cupones->(cmpReturn(dtos(dfecha),,4,.f.))
         cupones->(ordSetFocus(1))
         error("no hay datos para listar")
         loop
      endif
      totcup:= totcta:= tcup:= 0
      dtotcup:= dtotcta:= dtcup:= 0
      atotcup:= {0,0}
      atotcta:= {0,0}
      atcup:= {0,0}
      adtotcup:= {0,0}
      adtotcta:= {0,0}
      adtcup:= {0,0}



      xtotcup:= xtotcta:= xtcup:= 0
      xdtotcup:= xdtotcta:= xdtcup:= 0
      xatotcup:= {0,0}
      xatotcta:= {0,0}
      xatcup:= {0,0}
      xadtotcup:= {0,0}
      xadtotcta:= {0,0}
      xadtcup:= {0,0}

      xntporc    := 0
      xntcomis   := 0
      xntmtotal  := 0
      xdntporc   := 0
      xdntcomis  := 0
      xdntmtotal := 0

      xantporc    := {0,0}
      xantcomis   := {0,0}
      xantmtotal  := {0,0}
      xadntporc   := {0,0}
      xadntcomis  := {0,0}
      xadntmtotal := {0,0}
      
      aResult:= {}


      startprn(,1)
      if !PrDev() .and. xCtrl=="N"
         addproceso("SUBD. CARGA CUP","SUBDIARIO CARGA CUPONES "+dtoc(dfecha))
         _xp:= procesos->(recno())
      else
         _xp:= 0
      endif
      while cupones->(!eof() .and. fecpres==dFecha)
         totcup:= totcta:= tcup:= 0
         dtotcup:= dtotcta:= dtcup:= 0

         atotcup:= {0,0}
	 atotcta:= {0,0}
	 atcup:= {0,0}
         adtotcup:= {0,0}
	 adtotcta:= {0,0}
	 adtcup:= {0,0}

         ntporc:= 0
         ntcomis:= 0
         ntmtotal:= 0
         dntporc:= 0
         dntcomis:= 0
         dntmtotal:= 0

         antporc:= {0,0}
         antcomis:= {0,0}
         antmtotal:= {0,0}
         adntporc:= {0,0}
         adntcomis:= {0,0}
         adntmtotal:= {0,0}

         xComercio:= Cupones->Comercio
         pv:= .t.
         while cupones->(!eof() .and. fecpres==dFecha .and. comercio==xcomercio)
            if h==1 .or. prow()>(ObtUltLin()-4)
               // titulo
               if h>1
                  eject
               endif
               ? "cupones presentados el ",dfecha,"  Emisi¢n:",myDate(),"  hoja:",str(h++,4)
               SetComp(.t.)
               ? " Cupon  Tarjeta             Nombre                         capital   cuotas monto cuota    %comis. comision    total"
               SetComp(.f.)
               ? Replicate('Ä',70)
            endif
            if pv
               ?
               ? nNegrita(Str(xComercio,5)+'-'+Comercio->(cmpReturn(xComercio,{|| nombre },1,.f.)))
               ?
               pv:= .f.
            endif
            SetComp(.t.)
            ? Cupones->nrocupon,;
              Cupones->ntarj ,;
              mae_cli->(cmpreturn(Cupones->dni,{|| left(nombre,30)},1,.f.)),;
              Cupones->(str(total,10,2)),;
              Cupones->Cuotas,;
              Cupones->impcuota,;
              if(Cupones->moneda=="D","  U$S ","  $ ")

            if aScan({98,99,100,101,103,106,3000,3001},Cupones->comercio)>0
               if !Empty(Cupones->plan)
                  if (Cupones->comercio==3000 .or. Cupones->comercio==3001) .and. plan<>"MAR" .and. cupones->fecalt>ctod("21/01/2005")
                     msubtot=Cupones->total
                     mtotal=msubtot/(1+Cupones->comision)
                     mcomision=round((msubtot-mtotal),2)
  		     xxpos:= ascan(aResult,{|x| x[1]==cupones->sucursal})
		     if xxpos==0
		        aAdd(aResult,{cupones->sucursal,0,0})
		        xxpos:= len(aResult)
		     endif
		     aResult[xxpos,2]++
		     aResult[xxpos,3]+= round(mtotal,2)
		  endif
	       endif
	    endif 	


            if Autorizado("EXTRASUP")
               if aScan({98,99,100,101,103,106,3000,3001},Cupones->comercio)>0
                  if !Empty(Cupones->plan)
                    if (Cupones->comercio==3000 .or. Cupones->comercio==3001) .and. plan<>"MAR" .and. cupones->fecalt>ctod("21/01/2005") .and. cupones->fecalt<=ctod("31/01/2012")
                        msubtot=Cupones->total
                        mtotal=msubtot/(1+Cupones->comision)
                        mcomision=round((msubtot-mtotal),2)
                        manticli:= mcomision
                        if cupones->fecalt>ctod("12/11/2007")
                           mtotal:= int(Cupones->total-(mcomision*0.70))
                        else   
                           mtotal:= int(Cupones->total-(mcomision/2))
 	                endif  

                        if cupones->fecalt>=ctod("26/09/2006")
                           //redondear el capital de 5 en 5
                           auxi:= val(substr(str(mtotal,10,2),7,1))
                           do case
                           case auxi==0
                              xsuma:= 0
                           case auxi==1
                              xsuma:= -1
                           case auxi==2
                              xsuma:= -2
                           case auxi==3
                              xsuma:= 2
                           case auxi==4
                              xsuma:= 1
                           case auxi==5
                              xsuma:= 0
                           case auxi==6
                              xsuma:= -1
                           case auxi==7
                              xsuma:= -2
                           case auxi==8
                              xsuma:= 2
                           case auxi==9
                              xsuma:= 1
                           endcase
         	        else
            	           xsuma:= 0
         	        endif
         	        mtotal+= xsuma
                        mcomision= round(msubtot-mtotal,2)
                     else
                        msubtot=Cupones->total
                        mcomision=msubtot-(msubtot/(1+Cupones->comision))
                        mtotal=msubtot-mcomision
                     endif
                  else
                     if Cupones->comercio==98 .or. Cupones->comercio==99 .or. Cupones->comercio==100 .or. Cupones->comercio==101 .or. Cupones->comercio==103 .or. Cupones->comercio==106
                        msubtot=Cupones->total
                        mtotal=msubtot/(1+(Cupones->comision/100))
                        mcomision=msubtot-mtotal
                     else
                        msubtot=Cupones->total
                        mcomision=msubtot*Cupones->comision*0.01
                        mtotal=msubtot-mcomision
                     endif
                  endif
                  ?? "",str(Cupones->comision,6,2)+"%",str(mcomision,10,2)
                  ?? str(mtotal,11,2)
                  if cupones->moneda=="D"
                     dntporc+= Cupones->comision
                     dntcomis+=round(mcomision,2)
                     dntmtotal+= round(mtotal,2)
                  else
                     ntporc+= Cupones->comision
                     ntcomis+=round(mcomision,2)
                     ntmtotal+= round(mtotal,2)
                  endif
		  if cupones->sucursal>0
		     xs:= cupones->sucursal/2
                     if cupones->moneda=="D"
                        adntporc[xs]+= Cupones->comision
                        adntcomis[xs]+=round(mcomision,2)
                        adntmtotal[xs]+= round(mtotal,2)
                     else
                        antporc[xs]+= Cupones->comision
                        antcomis[xs]+=round(mcomision,2)
                        antmtotal[xs]+= round(mtotal,2)
                     endif
	          endif

                  ///////
               endif
            endif
            ?? "",cupones->sucursal,cupones->tipoplan
            SetComp(.f.)
            if cupones->moneda=="D"
               dtotcta+= Cupones->impcuota
               dtotcup+= Cupones->total
               dtcup++
            else
               totcta+= Cupones->impcuota
               totcup+= Cupones->total
               tcup++
            endif
	    if cupones->sucursal>0
	       xs:= cupones->sucursal/2
               if cupones->moneda=="D"
                  adtotcta[xs]+= Cupones->impcuota
                  adtotcup[xs]+= Cupones->total
                  adtcup[xs]++
               else
                  atotcta[xs]+= Cupones->impcuota
                  atotcup[xs]+= Cupones->total
                  atcup[xs]++
               endif
            endif
            cupones->(dbskip())
         enddo
         setComp(.t.)
	 for xs:= 1 to 2
            if atcup[xs]>0
               ? Space(48),"Suc:"+str(xs*2,2),"  $ "
               ?? Str(atotcup[xs],10,2),Str(atcup[xs],2),Str(atotcta[xs],10,2)
               ?? "",space(12),str(antcomis[xs],10,2)
               ?? str(antmtotal[xs],11,2)
            endif
            if adtcup[xs]>0
               ? Space(48),"Suc:"+str(xs*2,2),"U$S "
               ?? Str(adtotcup[xs],10,2),Str(adtcup[xs],2),Str(adtotcta[xs],10,2)
               ?? "",space(12),str(adntcomis[xs],10,2)
               ?? str(adntmtotal[xs],11,2)
            endif
	 endfor
         if tcup>0
            ? Space(55),"  $ "
            ?? Str(totcup,10,2),Str(tcup,2),Str(totcta,10,2)
            ?? "",space(12),str(ntcomis,10,2)
            ?? str(ntmtotal,11,2)
         endif
         if dtcup>0
            ? Space(55),"U$S "
            ?? Str(dtotcup,10,2),Str(dtcup,2),Str(dtotcta,10,2)
            ?? "",space(12),str(dntcomis,10,2)
            ?? str(dntmtotal,11,2)
         endif
         setComp(.f.)
         xtotcta+= totcta
         xtcup+= tcup
         xtotcup+= totcup
         xdtotcta+= dtotcta
         xdtcup+= dtcup
         xdtotcup+= dtotcup
         for xs:= 1 to 2
            xatotcta[xs]+= atotcta[xs]
            xatcup[xs]+= atcup[xs]
            xatotcup[xs]+= atotcup[xs]
            xadtotcta[xs]+= adtotcta[xs]
            xadtcup[xs]+= adtcup[xs]
            xadtotcup[xs]+= adtotcup[xs]

            xantporc[xs]    += antporc[xs]
            xantcomis[xs]   += antcomis[xs]
            xantmtotal[xs]  += antmtotal[xs]
            xadntporc[xs]   += adntporc[xs]
            xadntcomis[xs]  += adntcomis[xs]
            xadntmtotal[xs] += adntmtotal[xs]

	 endfor
         xntporc    += ntporc
         xntcomis   += ntcomis
         xntmtotal  += ntmtotal
         xdntporc   += dntporc
         xdntcomis  += dntcomis
         xdntmtotal += dntmtotal
         work()
      enddo
      ? Replicate('Í',70)
      setComp(.t.)
      for xs:= 1 to 2
          if xatcup[xs]>0
             ? Space(48),"Suc:"+str(xs*2,2),"  $ "
             ?? Str(xatotcup[xs],10,2),Str(xatcup[xs],2),Str(xatotcta[xs],10,2)
             ?? "",space(12),str(xantcomis[xs],10,2)
             ?? str(xantmtotal[xs],11,2)
          endif
          if xadtcup[xs]>0
             ? Space(48),"Suc:"+str(xs*2,2),"U$S "
             ?? Str(xadtotcup[xs],10,2),Str(xadtcup[xs],2),Str(xadtotcta[xs],10,2)
             ?? "",space(12),str(xadntcomis[xs],10,2)
             ?? str(xadntmtotal[xs],11,2)
          endif
      endfor

      if xtcup>0
         ? Space(55),"  $"
         ?? Str(xtotcup,10,2),Str(xtcup,3),Str(xtotcta,10,2)
         ?? "",space(12),str(xntcomis,10,2)
         ?? str(xntmtotal,11,2)
      endif
      if xdtcup>0
         ? Space(55),"U$S "
         ?? Str(xdtotcup,10,2),Str(xdtcup,2),Str(xdtotcta,10,2)
         ?? "",space(12),str(xdntcomis,10,2)
         ?? str(xdntmtotal,11,2)
      endif
      setComp(.f.)
      cupones->(ordSetFocus(1))
      //agregar total de ordenes de pagos del dia
      ximpo:= 0
      civa:= 0
      cretgan:= 0
      cretiva:= 0
      cretibr:= 0
      cimpucheq:= 0
      select pagos
      if dFecha > ctod("10/09/2007")
         set order to 5
	 bl:= {|| pagos->fecemision==dFecha }
	 bl2:= {|| pagos->fecpres>ctod("10/09/2007")}
         ?
         ? "Comision Ganada a Comercios. Por ordenes emitidas en:",dfecha
      else	 
         set order to 3
	 bl:= {|| pagos->fecpres==dFecha }
	 bl2:= {|| .t.}
         ?
         ? "Comision Ganada a Comercios. Por cupones presentados en:",dfecha
      endif	 
      dbseek(dtos(dfecha),.f.)
      while !Eof() .and. eval(bl) 
         if !anulado .and. eval(bl2) //fecha de ultimo traspaso con modalidad anterior
            ximpo+= comision
            civa+= ivainsc+ivanoinsc
            cretgan+= Reten_gan
            cretiva+= Reten_iva
            cretibr+= Reten_ibr
            cimpucheq+= ImpuCheq
         endif
         skip
      enddo
      ?
      ? "Resumen por sucursal:"
      for xxpos:= 1 to len(aResult)
         ? "Sucursal: "+str(aResult[xxpos,1],2),"Cupones: "+str(aResult[xxpos,2],4),"Capital: "+str(aResult[xxpos,3],10,2)
      endfor
      ?      
      ? "Comercios a pagar:",str(ximpo+civa+cretgan+cretiva+cretibr+cimpucheq,10,2)
      ? "Total de Comision:",str(ximpo,10,2)
      ? "IVA Debito Fiscal:",str(civa,10,2)
      ? "Retencion Gananc.:",str(cretgan,10,2)
      ? "Retencion IVA....:",str(cretiva,10,2)
      ? "Retencion Ing.Br.:",str(cretibr,10,2)
      ? "Impuesto Deb/Cred:",str(cimpucheq,10,2)
      ?      
      eject
      if xCtrl=="N"
         endprn(,,,,,pSubdiarios)
      else
         endprn()
      endif
      if _xp>0
         endproceso(,_xp)
      endif	 
   else
      exit
   endIf
enddo
Restore Screen From Scr
Return

*************
Procedure Cupon_Dias()
// listado de cupones procesados en un periodo
local scr:= saveScreen()
local h:= 1,dFecha1:= dFecha2:= myDate()
while .t.
   nRecu(10,10,20,70)
   @ 11,11 Say "Fecha:" Get dFecha1 valid !empty(dFecha1)
   @ 12,11 Say "Fecha:" Get dFecha2 valid dFecha2>dFecha1
   Read
   if lastkey()!=27
      cupones->(ordSetFocus(4))
      if !cupones->(cmpReturn(dtos(dfecha),,4,.f.))
         cupones->(ordSetFocus(1))
         error("no hay datos para listar")
         loop
      endif
      totcup:= totcta:= tcup:= 0
      xtotcup:= xtotcta:= xtcup:= 0
      startprn(,1)
      while cupones->(!eof() .and. fecpres==dFecha)
         totcup:= totcta:= tcup:= 0
         xComercio:= Cupones->Comercio
         pv:= .t.
         while cupones->(!eof() .and. fecpres==dFecha .and. comercio==xcomercio)
            if h==1 .or. prow()>(ObtUltLin()-4)
               // titulo
               if h>1
                  eject
               endif
               ? "Listado de cupones presentados el ",dfecha,"  Fecha de Emisi¢n:",myDate(),"  hoja:",str(h++,4)
               SetComp(.t.)
               ? " Cupon  titular  Nombre                         capital   cuotas monto cuota"
               SetComp(.f.)
               ? Replicate('Ä',70)
            endif
            if pv
               ?
               ? nNegrita(Str(xComercio,5)+'-'+Comercio->(cmpReturn(xComercio,{|| nombre },1,.f.)))
               ?
               pv:= .f.
            endif
            SetComp(.t.)
            ? Cupones->nrocupon,;
              Cupones->titular ,;
              mae_cli->(cmpreturn(Cupones->titular,{|| left(nombre,30)},1,.f.)),;
              Cupones->(str(cuotas*impcuota,10,2)),;
              Cupones->Cuotas,;
              Cupones->impcuota
            SetComp(.f.)
            totcta+= Cupones->impcuota
            totcup+= Cupones->(impcuota*cuotas)
            tcup++
            cupones->(dbskip())
         enddo
         setComp(.t.)
         ? Space(40)
         ?? Str(totcup,10,2),Str(tcup,5),Str(totcta,10,2)
         setComp(.t.)
         xtotcta+= totcta
         xtcup+= tcup
         xtotcup+= totcup
         work()
      enddo
      setComp(.t.)
      ? Space(40)
      ?? Str(totcup,10,2),Str(tcup,5),Str(totcta,10,2)
      setComp(.t.)
      eject
      cupones->(ordSetFocus(1))
      endprn()
   else
      exit
   endIf
enddo
Restore Screen From Scr
Return


***********************
*
* Total de autorizaciones
*
***********************
Function Autor_DNI(x,aInfo)
* x -> dni
local rta:= 0
local btarj:= {|| !PROPIO$NOPROPIO}
aInfo:= {}
if auto_cup->(cmpReturn(x,,2,.f.,,btarj))
   auto_cup->(ordSetFocus(2))
   while auto_cup->(!eof() .and. codigo==x)
      if !auto_cup->anulado .and. empty(auto_cup->nrocupon) .and. auto_cup->fecha>=myDate()-30 ;
         .and. auto_cup->(Eval(btarj))
         rta+= auto_cup->impCuota
         auto_cup->(aAdd(aInfo,{nautor,fecha,hora,comercio,cuotas,impcuota,total,ntarj,userid,montobase,plan}))
      endif
      auto_cup->(dbSkip())
   endDo
endif
Return rta

**************************
* Modificacion de cupones
*
Procedure Modi_Cupones()
Local SCR:= SaveScreen()
Local DNAUTOR:= 0,DFECMOV:= myDate(),DNROCUPON:= 0,;
      DIMPORTE:= 0,DIMPCUOTA:= 0,DCUOTAS:= 0,DDNI:= DTITULAR:=0,DNTARJ:= SPACE(19),;
      DCOMERCIO:= 0,XX,DFECPRES:= myDate(),DFECPAGO:= myDate(),DCOMISION:= 0,I,;
      dFecCorte:= ctod(''),op,gl
if !n_Login()
   Return
endif
if !Autorizado({"SUPER","SUPLENTE"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
xPer:= GetCAct()
dFecVto:= cierres->fecVenc
xPer:= GetCAnt()
if Empty(xPer)
   Error("No esta cargado el archivo de cierres")
   Return
endif
dFecCorte:= cierres->feccierre
xFecCorte:= dFecCorte
if dFecPres<=dFecCorte
   error("PERIODO CERRADO",;
         "NO SE PUEDE CARGAR EL CUPON")
   Return
endif
While .t.
   DNAUTOR:= 0
   DNROCUPON:= 0
   DIMPORTE:= 0
   DIMPCUOTA:= 0
   DCUOTAS:= 0
   DDNI:= DTITULAR:=0
   DNTARJ:= SPACE(19)
   DCOMERCIO:= 0
   DCOMISION:= 0
   nRecu(4,5,20,75)
   Say(n_WhoAmi(),5,7)
   @ 5, 6 Say "CUPON..........:" Color nGetColor(6) Get DNROCUPON Picture "9999999" valid {|| xx:= DNROCUPON>0 .and. cupones->(cmpreturn(dNroCupon,,2,.f.)), if(!xx,if(dnrocupon>0,Error("CUPON NO REGISTRADO","VERIFIQUE!!!"),Error("DEBE INGRESAR NUMERO DE CUPON")),nil) ,xx }
   Read
   if lastkey()==27
      exit
   endif
   DNAUTOR:= Cupones->NAUTOR
   DCOMERCIO:= Cupones->COMERCIO
   DFECMOV:= Cupones->FECMOV
   DFECMOVANT:= DFECMOV
   DDNI:= Cupones->DNI
   DIMPORTE:= Cupones->TOTAL
   DCUOTAS:= Cupones->CUOTAS
   DIMPCUOTA:=Round(dImporte/dCuotas,2)
   DFECCORTE:= CUPONES->DIACORTE
   DCOMISION:= CUPONES->COMISION
   DNTARJ:= CUPONES->NTARJ
   DFECPAGO:= CUPONES->FECPAGO
   DFECPRES:= CUPONES->FECPRES
   DTITU:= CUPONES->TITULAR
   DPLAN:= CUPONES->PLAN
   if dcomercio==99 .or. dcomercio==100 .or. dcomercio==101 .or. dcomercio==103 .or. dcomercio==106
      DIMPORTE := DIMPORTE/(1+(DCOMISION/100))
   endif
   mae_cli->(cmpreturn(dDNI,,1,.f.))
   Cup_Item->(CmpReturn(Str(dNroCupon,8),,2,.f.))
   Cup_Item->(ordSetFocus(2))
   dNroLiq:= Space(14)
   While Cup_Item->(!Eof() .and. nrocupon==dNroCupon)
      If !Empty(Cup_Item->NroLiq)
         dNroLiq:= Cup_Item->NroLiq
         exit
      endif
      Cup_Item->(dbSkip())
   EndDo
   Cup_Item->(ordSetFocus(1))
   IF !EMPTY(dNROLIQ) .or. dFecCorte<xFecCorte //estaba en != pero por el cambio de navidad de 1996 con se paso a <
      ERROR("CUPON YA FUE LIQUIDADO EN LIQ. N§",dNROLIQ)
      LOOP
   ENDIF
   IF !EMPTY(CUPONES->NROPAGO)
      ERROR("CUPON TIENE ORDEN DE PAGO N§",STR(CUPONES->NROPAGO))
      LOOP
   ENDIF
   IF !TARJETAS->(CMPRETURN(DNTARJ,,3,.F.))
      ERROR("TARJETAS N§",DNTARJ,"NO ESTA ACTIVA")
      LOOP
   ENDIF
   @ 6, 6 Say "AUTORIZACION...:" Color nGetColor(6) Get DNAUTOR   Picture "9999999999" WHEN .F.
   @ 7, 6 Say "COMERCIO.......:" Color nGetColor(6) Get DCOMERCIO Picture "99999" valid {|| xx:= ayuComercios(@DCOMERCIO),Say(COMERCIO->NOMBRE,07,35),xx} when .f.
   @ 8, 6 Say "FECHA COMPRA...:" Color nGetColor(6) Get DFECMOV   when .f.
   @ 9, 6 Say "DNI............:" Color nGetColor(6) Get dDNI      Picture "99999999" valid {|| xx:= ayuTarj(@dDNI,@DNTarj), If(xx,Say(mae_cli->nombre,10,35),Say(space(50),10,35)),If(xx,Say(tarjetas->ntarj,9,35),Say(space(50),9,35)) ,xx .and. DDNI==Cupones->TITULAR}
   @10, 6 Say "IMPORTE .......:" Color nGetColor(6) Get DIMPORTE  Picture "9999999.99" when .f. //valid RANGOS(DIMPORTE,0.01)
   @11, 6 Say "CUOTAS.........:" Color nGetColor(6) Get DCUOTAS   Picture "99" when .f. //valid DCUOTAS>0 .AND. planTarj->(cmpReturn(Str(DCOMERCIO,5)+Str(DCUOTAS,2),,1,.f.))
   @12, 6 Say "CIERRE.........:" Color nGetColor(6) Get dFecCorte when .f.
   gl:= getlist
   getlist:= {}
   op:= Confirm("SELECCIONE",{"MODIFICA","BORRA","CANCELA OPERACION"}) //{"MODIFICA","BORRA","CANCELA OPERACION"})
   do case
      case op==0 .or. op==3
         loop
      case op==1
         getList:= gl
         Read
         if lastkey()==27
            LOOP
         endif
         if Confirm("CONFIRMA MODIFICACION?",{"SI","NO"})==1
            modi:= .t.
         else
            Loop
         endif
      case op==2
         if Confirm("CONFIRMA BAJA?",{"SI","NO"})==1
            modi:= .f.
         else
            loop
         endif
   endcase
   Start_TTS()
   modi_cup->(ndBAppend())
   replace modi_cup->USERID    with cupones->USERID
   replace modi_cup->NUSERID   with n_UserId()
   replace modi_cup->nroCupon  with dnrocupon
   replace modi_cup->FECHA     with myDate()
   replace modi_cup->IMPORTE   with cupones->TOTAL
   replace modi_cup->FECMOV    with cupones->FECMOV
   replace modi_cup->CUOTAS    with cupones->CUOTAS
   replace modi_cup->COMISION  with cupones->COMISION
   replace modi_cup->IMPCUOTA  with cupones->IMPCUOTA
   replace modi_cup->NAUTOR    with cupones->NAUTOR
   if modi
      replace modi_cup->NIMPORTE  with DIMPORTE
      replace modi_cup->NFECMOV   with DFECMOV
      replace modi_cup->NCUOTAS   with DCUOTAS
      replace modi_cup->NCOMISION with DCOMISION
      replace modi_cup->NIMPCUOTA with DIMPCUOTA
      replace modi_cup->OPERACION with "M"
   else
      replace modi_cup->OPERACION with "B"
   endif
   modi_cup->(ndbunlock())
   modi_cup->(DBCommit())
   if !modi
      if !empty(dnAutor)
         auto_cup->(cmpReturn(dnAutor,,1,.f.))
         auto_cup->(nRlock())
         Replace auto_cup->nrocupon with 0
         auto_cup->(ndbunlock())
         auto_cup->(dbCommit())
      endif
      //tambien buscar cupprom
      cupprom->(dbsetorder(1))
      if cupprom->(dbseek(cupones->titular,.f.))
         if cupprom->cupon == dnrocupon
            cupprom->(nrlock())
            cupprom->cupon:= 0
            cupprom->(ndbunlock())
            cupprom->(dbCommit())
         endif
      endif
      Cup_Item->(CmpReturn(Str(dNroCupon,8),,2,.f.))
      Cup_Item->(ordSetFocus(2))
      While Cup_Item->(!Eof() .and. nrocupon==dNroCupon)
         Cup_Item->(nRLock())
         Cup_Item->(dbDelete())
         Cup_Item->(ndbunlock())
         Cup_Item->(dbcommit())
         Cup_Item->(dbSkip())
      EndDo
      Cup_Item->(ordSetFocus(1))
      Cta_Tarj->(ordSetFocus(1))
      Cta_Tarj->(CmpReturn(STR(dTitu,8),,1,.f.))
      While Cta_Tarj->(!Eof() .and. titular==dTitu)
         if Cta_tarj->CUPON==dNroCupon
            Cta_Tarj->(nRLock())
            Cta_Tarj->(dbDelete())
            Cta_Tarj->(ndbunlock())
            Cta_Tarj->(dbCommit())
         EndIf
         Cta_Tarj->(dbSkip())
      EndDo
      //borrar imputaciones
      imputarj->(dbSetOrder(1))
      imputarj->(dbSeek(str(dtitu,8),.f.))
      while imputarj->(!Eof() .and. titular==dtitu)
         if imputarj->CUPON==dNroCupon
            impuTarj->(nRLock())
            impuTarj->(dbDelete())
            impuTarj->(ndbunlock())
            impuTarj->(dbCommit())
         EndIf
         imputarj->(dbSkip())
      EndDo
      //borrar detalle de debitos
      DetaDeb->(dbSetOrder(1))
      DetaDeb->(dbSeek(dnrocupon,.f.))
      While DetaDeb->(!Eof() .and. nrocupon==dnrocupon)
         DetaDeb->(nRLock())
         DetaDeb->(dbDelete())
         DetaDeb->(ndbunlock())
         DetaDeb->(dbCommit())
         DetaDeb->(dbSkip())
      Enddo
      Ventas->(dbSetOrder(2))
      if Ventas->(dbSeek(dnrocupon,.f.))
         ventas->(nrlock())
         monopat->(nrlock())
         monopat->dr := monopat->dr + ventas->dr
         monopat->tr := monopat->tr + ventas->tr
         monopat->mp := monopat->mp + ventas->mp
         monopat->bb := monopat->bb + (ventas->bb+ventas->pk)
         monopat->co := monopat->co + (ventas->co+ventas->pk)
         monopat->bolso := monopat->bolso + (ventas->bolso)
         ventas->(dbDelete())
      endif
      if !empty(cupones->recanti)
         if rec_Fac->(dbSeek(dtos(cupones->fecalt)+cupones->recanti,.f.))
            rec_fac->(nrLock())
            rec_fac->(dbDelete())
            rec_fac->(ndbunlock())
            rec_fac->(dbCommit())
         Endif
      endif
      Cupones->(nRLock())
      Cupones->(dbDelete())
      Cupones->(ndbunlock())
      Cupones->(dbCommit())
   endif
   if modi
      Cupones->(nRLock())
      replace cupones->USERID   with n_UserId()
      replace cupones->FECMOV   with DFECMOV
      replace cupones->DNI      with TARJETAS->DNI
      replace cupones->TITULAR  with TARJETAS->TITULAR
      replace cupones->NTARJ    with TARJETAS->NTARJ
      replace cupones->COMERCIO with DCOMERCIO

      cta_tarj->(dbsetorder(1))
      cta_tarj->(dbseek(str(tarjetas->titular)+dtos(cupones->fecalt),.f.))
      while cta_tarj->(!eof() .and. titular==tarjetas->titular .and. fecmov==cupones->fecalt)
         if cta_tarj->cupon==cupones->nrocupon
	    cta_tarj->(nrlock())
	    cta_tarj->dni:= tarjetas->dni
            cta_Tarj->NTARJ:= tarjetas->ntarj
	 endif
         cta_tarj->(dbskip())
      enddo
   endif
   dbunlockAll()
   dbcommitall()
   End_TTS()
enddo
Restore Screen From Scr
Return

******************************
Function vEstad_Cup()
local scr:= savescreen()
local dFecPres1:= dFecPres2:= myDate()
local dComercio:= 0,tCupon:= Array(99,4)
if !n_Login()
   Return
endif
if !Autorizado({"SUPER","SUPLENTE"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
While .t.
   tCupon:= Array(99,4)
   xmoneda:= "P"
   nRecu(10,10,20,70)
   @ 11,11 Say "FECHA DE PRESENTACION DESDE:" Color nGetColor(6) Get dFecPres1   Valid !Empty(dFecPres1)
   @ 12,11 Say "FECHA DE PRESENTACION HASTA:" Color nGetColor(6) Get dFecPres2   Valid dFecPres2>=dFecPres1
   @ 13,11 Say "COMERCIO.(99999 - TODOS)...:" Color nGetColor(6) Get DCOMERCIO Picture "99999" valid {|| xx:= (dcomercio==99999 .or. ayuComercios(@DCOMERCIO)),Say(if(dcomercio==99999,"TODOS LOS COMERCIOS   ",COMERCIO->NOMBRE),13,45),xx}
   @ 14,11 Say "MONEDA................[D/P]:" Color nGetColor(6) Get XMONEDA   Picture "!" valid XMONEDA$"DP"
   Read
   if lastkey()==27
      exit
   endif

   Startprn(,1)
   setOrientation(1) //pone apaisado
   cupones->(ordSetFocus(4))
   cupones->(cmpreturn(dtos(dfecpres1),,4,.t.))
   while cupones->(!Eof() .and. FecPres<=dFecPres2)
      amoneda:= cupones->moneda
      if empty(amoneda)
         amoneda:= "P"
      endif
      if (dComercio==99999 .or. cupones->comercio==dComercio) .and. amoneda==xmoneda
         if tCupon[cupones->cuotas,if(empty(cupones->nropago),2,1)]==nil
            tCupon[cupones->cuotas,if(empty(cupones->nropago),2,1)]:= 0
            tCupon[cupones->cuotas,if(empty(cupones->nropago),4,3)]:= 0
         endif
         tCupon[cupones->cuotas,if(empty(cupones->nropago),2,1)]+= cupones->impcuota
         tCupon[cupones->cuotas,if(empty(cupones->nropago),4,3)]++
      endif
      cupones->(dbSkip())
      work()
   endDo
   xtotal:= 0
   ? nNegrita(empresa)
   ? nNegrita(direcc+' '+Telef)
   ?
   ? nNegrita("ESTADISTICA DE CUPONES PRESENTADOS ENTRE EL "+dtoc(dFecPres1)+" Y EL "+dtoc(dFecPres2))
   ? nNegrita("MONEDA:"+if(xmoneda=="D"," U$S"," $"))
   ? nNegrita("Fecha de emisi¢n:"+dtoc(myDate()))
   if dcomercio!=99999
      ?
      ? nNegrita("     COMERCIO "+comercio->(CmpReturn(dComercio,{|| str(comercio)+'-'+nombre },1,.f.)))
      ?
   Else
      ?
      ? nNegrita("DE TODOS LOS COMERCIOS")
      ?
   endif
   ? "                     ÉÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍËÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍËÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍ»"
   ? "                     º   CON ORDEN DE PAGO º   SIN ORDEN DE PAGO º   TOTAL DE CUPONES  º"
   ? "                     º CANTIDAD  IMP.CUOTA º CANTIDAD  IMP.CUOTA º CANTIDAD  IMP.CUOTA º"
   ? "ÉÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÎÍÍÍÍÍÍÍÍÍÍÑÍÍÍÍÍÍÍÍÍÍÎÍÍÍÍÍÍÍÍÍÍÑÍÍÍÍÍÍÍÍÍÍÎÍÍÍÍÍÍÍÍÍÍÑÍÍÍÍÍÍÍÍÍÍ¹"
   T1:= T2:= X1:= X2:= 0
   For I:= 1 to len(tCupon)
      if !(tCupon[I,1]==nil .and. tcupon[I,2]==nil)
         ? "ºCUPONES EN "+Str(I,2)+" CUOTASº"
         xx1:= xx2:= 0
         if tCupon[I,1]!=nil
            ?? Str(tCupon[I,3],10)+'³'
            ?? Str(tCupon[I,1],10,2)+'º'
            xx1+= tCupon[I,1]
            xx2+= tCupon[I,3]
            T1+= tCupon[I,1]
            X1+= tCupon[I,3]
         else
            ?? Space(10)+'³'+Space(10)+'º'
         endif
         if tCupon[I,2]!=nil
            ?? Str(tCupon[I,4],10)+'³'
            ?? Str(tCupon[I,2],10,2)+'º'
            xx1+= tCupon[I,2]
            xx2+= tCupon[I,4]
            T2+= tCupon[I,2]
            X2+= tCupon[I,4]
         else
            ?? Space(10)+'³'+Space(10)+'º'
         endif
         ?? Str(xx2,10)+'³'+Str(xx1,10,2)+'º'
         if autorizado("EXTRASUP")
            ?? Str(I*xx1,10,2)
         endif
         xtotal+= I*xx1
      endif
   EndFor
   ? "ÌÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÎÍÍÍÍÍÍÍÍÍÍØÍÍÍÍÍÍÍÍÍÍÎÍÍÍÍÍÍÍÍÍÍØÍÍÍÍÍÍÍÍÍÍÎÍÍÍÍÍÍÍÍÍÍØÍÍÍÍÍÍÍÍÍÍ¹"
   ? "ºTOTAL GENERAL ......º"+Str(x1,10)+'³'+Str(t1,10,2)+'º'+Str(x2,10)+'³'+Str(t2,10,2)+'º'+Str(x1+x2,10)+'³'+Str(t1+t2,10,2)+'º'
   if autorizado("EXTRASUP")
      ?? Str(xtotal,10,2)
   endif
   ? "ÈÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÍÊÍÍÍÍÍÍÍÍÍÍÏÍÍÍÍÍÍÍÍÍÍÊÍÍÍÍÍÍÍÍÍÍÏÍÍÍÍÍÍÍÍÍÍÊÍÍÍÍÍÍÍÍÍÍÏÍÍÍÍÍÍÍÍÍÍ¼"
   Eject
   EndPrn()
EndDo
Restore Screen From Scr
Return


******************************
Function Estad_Cup()
local scr:= savescreen()
local cleg:= {}
local dFecPres1:= dFecPres2:= myDate()
local aLeg:= {}
local dComercio:= 0
local aCuotas:= {}
local j
local aCanti:= {}
if !n_Login()
   Return
endif
if !Autorizado({"SUPER","SUPLENTE"})
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
While .t.
   tCupon:= Array(99,4)
   xmoneda:= "P"
   nRecu(10,10,20,70)
   @ 14,11 Say "MONEDA................[D/P]:" Color nGetColor(6) Get XMONEDA   Picture "!" valid XMONEDA$"DP"
   Read
   if lastkey()==27
      exit
   endif
   gtot:= 0
   Startprn(,1)
   ? nNegrita(empresa)
   ? nNegrita(direcc+' '+Telef)
   ?
   ? nNegrita("ESTADISTICA DE CUPONES")
   ? nNegrita("MONEDA:"+if(xmoneda=="D"," U$S"," $"))
   ? nNegrita("Fecha de emisi¢n:"+dtoc(myDate()))

   //CUP_ITE2.NTX  >>>>  STR(NROCUPON)+STR(ANO)+STR(MES)
   cup_item->(dbSetOrder(2))
   select cierres
   locate for !cerrado
   cierres->(dbSetOrder(1))
   dmes:= cierres->mes
   dano:= cierres->ano
   cierres->(dbskip(-1))
   xFecCierre:= cierres->feccierre
   cierres->(dbskip(-1))
   xplan:= 0
   tleg:= 0
   xsuma:= 0
   aCupones:= {}
   acupdif:= {}
   While cierres->(!bof() .and. feccierre>=(FecIniAct-60))
      cupones->(ordSetFocus(4))
      cupones->(cmpreturn(dtos(cierres->FecCierre+1),,4,.t.))
      aCuotas:= {0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0}
      xtot:= 0
      aLeg:= {0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0}
      xcan:= 0
      cLeg:= {0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0}
      xleg:= 0
      xcleg:= 0
      aCanti:= {0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0}
      while cupones->(!Eof() .and. FecPres<=xFecCierre)
         if cupones->cuotas > xplan
            amoneda:= cupones->moneda
            if empty(amoneda)
               amoneda:= "P"
            endif
            if amoneda==xmoneda
               xic:= cupones->impcuota
               if cup_item->(dbSeek(str(cupones->nrocupon)+str(dano,4)+str(dmes,2),.f.))
                  xic:= impCuota(cup_item->cuota)
                  if left(cup_item->nroliq,2)=="TJ"
                     aLeg[cupones->cuotas]+= xic
                     xleg+= xic
                     tleg+= xic
                     cLeg[cupones->cuotas]++
                     xcleg++
                  endif
		  if !empty(cup_item->anoliq) .and. cup_item->(str(anoliq)+str(mesliq)<str(ano)+str(mes))
		      aAdd(acupdif,{cupones->titular,cupones->nrocupon,cup_item->cuota,xic})
		      xsuma+= xic
    		  endif
	       else
	    	  ? "error",cupones->nrocupon,cupones->impcuota,cupones->cuotas
               endif
               aCuotas[cupones->cuotas]+= xic
               aCanti[cupones->cuotas]++
               xtot+= xic
               xcan++
            endif
         endif
         cupones->(dbSkip())
         work()
      endDo
      if xtot<>0
         ? "Cierre:",cierres->FecCierre+1,xFecCierre
         For j:= 1 to len(aCuotas)
            if aCuotas[j]<>0
               ? Str(j,2),str(aCanti[j],5),str(aCuotas[j],10,2),str(cLeg[j],5),str(aLeg[j],10,2)
            endif
         endfor
         ? "  ",Str(xcan,5),Str(xtot,10,2),Str(xcleg),Str(xleg,10,2)
         ?
      endif
      gtot+= xtot
      xFecCierre:= cierres->feccierre
      cierres->(dbSkip(-1))
      xplan++
   EndDo
   ? "         --------------------"
   ? "        ",Str(gtot,10,2),space(5),Str(tleg,10,2)
   if xsuma>0
      ? "Titular     Cupon Ct Monto Cta."
      for i:= 1 to len(acupdif)
    	  ? acupdif[i,1],acupdif[i,2],acupdif[i,3],acupdif[i,4]
      endfor
      ? "        ",str(-xsuma,10,2)
      ? "        ",Str(gtot-xsuma,10,2)
   endif
   fano:= dano
   fmes:= dmes+1
   if fmes>12
	fmes-= 12
	fano++
   endif
   xtotal:= 0
   cup_item->(dbsetorder(1)) //str aÃ±o y mes
   cup_item->(dbseek(str(fano,4)+str(fmes,2),.f.))
   while cup_item->(!eof())
	if cup_item->mesliq==dmes .and. cup_item->anoliq==dano
	    if xsuma==0 .and. xtotal==0
    		? "Titular     Cupon Ct Monto Cta."
	    endif
	    cupones->(cmpreturn(cup_item->nrocupon,,2,.f.))
            xic:= impCuota(cup_item->cuota)
	    ? cup_item->titular,cup_item->nrocupon,cup_item->cuota,xic
	    xtotal+= xic
	endif	
	cup_item->(dbskip())
   enddo
   if xtotal<>0
      ? "        ",str(xtotal,10,2)
   endif
   ? "        ",Str(gtot-xsuma+xtotal,10,2)," <--- Debe coincidir con:"
   ? "                             Total de Compras en Resumen de liquidacion"
   Eject
   EndPrn()
EndDo
Restore Screen From Scr
Return

******************************
Function InvCupJud()
local scr:= savescreen()
local cleg:= {}
local dFecPres1:= dFecPres2:= myDate()
local aLeg:= {}
local dComercio:= 0
local aCuotas:= {}
local j
local aCanti:= {}
if !n_Login()
   Return
endif
if !Autorizado("EXTRASUP")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
While .t.
   tCupon:= Array(99,4)
   xmoneda:= "P"
   cPer1:= cPer2:= strzero(month(lstday(myDate())+1),2)+"/"+strzero(year(lstday(myDate())+1),4)
   nRecu(10,10,20,70)
   @ 11,11 Say "PERIODO DESDE:" Color nGetColor(6) Get cPer1 Picture "99/9999" valid !empty(ctod("01/"+cPer1))
   @ 12,11 Say "        HASTA:" Color nGetColor(6) Get cPer2 Picture "99/9999" valid !empty(ctod("01/"+cPer2))
   @ 13,11 Say "MONEDA..[D/P]:" Color nGetColor(6) Get XMONEDA   Picture "!" valid XMONEDA$"DP"
   Read
   if lastkey()==27
      exit
   endif
   gtot:= 0
   xminper:= ctod('')
   xmaxper:= ctod('')
   StartPrn(,1)
   ? nNegrita(empresa)
   ? nNegrita(direcc+' '+Telef)
   ? nNegrita("INV.CUPONES EN LEGALES")
   ? nNegrita("MONEDA:"+if(xmoneda=="D"," U$S"," $"))
   ? nNegrita("Fecha de emisi¢n:"+dtoc(myDate()))
   aGrilla:= {}
   cupones->(ordSetFocus(2)) //nrocupon
   //CUP_ITE1.NTX  >>>>  STR(ANO)+STR(MES)
   cup_item->(dbSetOrder(1))
   cPer1:= str(val(substr(cPer1,4)),4)+str(val(left(cPer1,2)),2)
   cPer2:= str(val(substr(cPer2,4)),4)+str(val(left(cPer2,2)),2)
   cup_item->(dbSeek(cPer1,.t.))
   While cup_item->(!Eof() .and. STR(ANO)+STR(MES)<=cPer2)
      if left(cup_item->nroliq,2)=="TJ" .and. cupones->(dbSeek(cup_item->nrocupon,.f.))
         if xMoneda=="D"
            xok:= cupones->moneda=="D"
         else
            xok:= cupones->moneda<>"D"
         endif
         if xok
            xper:= atod({01,cup_item->mes,cup_item->ano})
            if empty(xminper)
               xminper:= xper
            endif
            if xmaxper<=xper
               xmaxper:= xper
            endif
            xpt:= aScan(aGrilla,{|x| x[1]==cup_item->titular})
            if xpt==0
               aAdd(aGrilla,{cup_item->titular,{}})
               xpt:= len(aGrilla)
            endif
            xpp:= aScan(aGrilla[xpt,2],{|x| x[1]==xper})
            if xpp==0
               aAdd(aGrilla[xpt,2],{xper,0})
               xpp:= len(aGrilla[xpt,2])
            endif
            aGrilla[xpt,2,xpp,2]+= cupones->impcuota
         endif
      endif
      cup_item->(dbSkip())
      work()
   EndDo
   aTotal:= {}
   xper:= xminper
   while xper<=xmaxper
      aAdd(aTotal,{xPer,0})
      xper:= incmonth(xper,1)
   enddo
   For xpt:= 1 to len(aGrilla)
      ? str(aGrilla[xpt,1],8)+"³"
      xper:= xminper
      while xper<=xmaxper
         xpp:= aScan(aGrilla[xpt,2],{|x| x[1]==xper})
         if xpp==0
            ?? str(0,10,2)+"³"
         else
            ?? str(aGrilla[xpt,2,xpp,2],10,2)+"³"
            xppt:= aScan(aTotal,{|x| x[1]==xper})
            aTotal[xppt,2]+= aGrilla[xpt,2,xpp,2]
         endif
         xper:= incmonth(xper,1)
      enddo
   endFor
   ? "Total:  ³"
   For xppt:= 1 to len(aTotal)
      ?? str(aTotal[xppt,2],10,2)+"³"
   endfor
   Eject
   EndPrn()
EndDo
Restore Screen From Scr
Return

********************
Function lPagos_Tarj2(xmodo)   //revisar este programa
local aTD3419:= {89,90,96,00,94,99}
local ca:= select(),PrintOk
local scr:= saveScreen()
local lpt,xPer,liqDesde:=liqHasta:=Space(14),xDeta:= " ",h
private fdesde,fhasta,primerh
fdesde=myDate()
fhasta=myDate()
primerh:=1
if !n_Login()
   Return
endif
if !(Autorizado("SUPER") .OR. Autorizado("AUDITOR"))
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
nrecu(10,18,14,70)
@ 11,20 say "Ingrese Fecha comienzo de Per¡odo    : " get fdesde
@ 12,20 say "Ingrese Fecha finalizaci¢n de Per¡odo: " get fhasta  valid (fhasta>=fdesde)
@ 13,20 say "A Partir de Hoja N§                  : " get primerh pict "9999"
read
h:=primerh
if LastKey()!=27 .and. Confirm("Confirma Operaci¢n:",{"Si","No"})==1
   StartPrn(,1)
   ? "     TARJETA        APELLIDO Y NOMBRE                        INTERESES     GASTOS     EXCESO        IVA      TOTAL"
   while lstday(fdesde)<=fhasta
   xCANT_TARJ:= 0
   xSALD_ANT:= 0
   xEXCESO:= 0
   xPAGOS:= 0
   xCOMPRAS:= 0
   xSELLADOS:= 0
   xINTERESCOB:= 0
   xINTERESES:= 0
   xSALD_ACT:= 0
   xGASTOS:= 0
   xDGASTOS:= 0
   tPagos:= 0
   tIva:= 1+nII()
   dano:= year(fdesde)
   dmes:= month(fdesde)
   if xmodo==1
      xxop:= 1 
   else
      xxop:= 1
   endif
   Tarjetas->(ordSetFocus(2))
   Tarjetas->(dbGoTop())
   While Tarjetas->(!Eof())
      if Tarjetas->DNI==Tarjetas->TITULAR
         xxPagos:= PagosTarj(Tarjetas->TITULAR,lstday(fDesde),fDesde-1)
         if xxPagos>0
            liquida->(ordSetFocus(2))
            liquida->(dbseek(str(tarjetas->titular)+Str(year(fDesde),4)+Str(month(fDesde),2),.f.))
            liquida->(ordSetFocus(1))
            if liquida->titular==tarjetas->titular
               if year(fdesde)==2004 .and. month(fdesde)==09
                  auxsellados:= liquida->(round(((SELLADOS+DSELLADOS)/0.01)*0.006,2))
               else
                  auxsellados:= liquida->(round(SELLADOS+DSELLADOS,2))
               endif
                     tIVA:= 1+nII(liquida->feccierre)
                     ? Tarjetas->nTarj,Mae_Cli->(CmpReturn(Tarjetas->titular,{|| nombre},1,.f.)),;
                       Str(liquida->(INTERESCOB+INTERESES+DINTERESCO+DINTERESES)/tIVA,10,2),;
                       Str(liquida->GASTOS/tIVA,10,2),;
                       Str(liquida->EXCESO/tIVA,10,2),;
                       Str(liquida->(INTERESCOB+INTERESES+DINTERESCO+DINTERESES+GASTOS+EXCESO)/tIVA*(tIVA-1),10,2),;
                       Str(liquida->(INTERESCOB+INTERESES+DINTERESCO+DINTERESES+GASTOS+EXCESO),10,2)
               xCANT_TARJ++
               xEXCESO+=liquida->EXCESO
               xCOMPRAS+=liquida->COMPRAS
               xSELLADOS+= auxSELLADOS
               xINTERESCOB+=liquida->(INTERESCOB+DINTERESCO)
               xINTERESES+=liquida->(INTERESES+DINTERESES)
               xSALD_ACT+=liquida->(SALD_ACT+DSALD_ACT)
               xGASTOS+=liquida->GASTOS
               tPagos+= xxPagos
            endif
         endif
      EndIf
      tarjetas->(dbSkip())
      Work()
   EndDo
         ? Space(60),;
           Str((xINTERESCOB+xINTERESES)/tIVA,10,2),;
           Str(xGASTOS/tIVA,10,2),;
           Str(xEXCESO/tIVA,10,2),;
           Str((xINTERESCOB+xINTERESES+xGASTOS+xEXCESO)/tIVA*(tIVA-1),10,2),;
           Str((xINTERESCOB+xINTERESES+xGASTOS+xEXCESO),10,2)
   Tarjetas->(ordSetFocus(1))
   Liquida->(ordSetFocus(1))
   fdesde:= lstday(fdesde)+1
   enddo
   EndPrn(,,,,,'./ivaresumen.txt') //"LPT2")
endif
restore Screen From Scr
Return nil

********************
Function lPagos_Tarj(xmodo)   //revisar este programa
local aTD3419:= {89,90,96,00,94,99}
local ca:= select(),PrintOk
local scr:= saveScreen()
local lpt,xPer,liqDesde:=liqHasta:=Space(14),xDeta:= " ",h
private fdesde,fhasta,primerh
fdesde=myDate()
fhasta=myDate()
primerh:=1
if !n_Login()
   Return
endif
if !(Autorizado("SUPER") .OR. Autorizado("AUDITOR"))
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
nrecu(10,18,14,70)
@ 11,20 say "Ingrese Fecha comienzo de Per¡odo    : " get fdesde
@ 12,20 say "Ingrese Fecha finalizaci¢n de Per¡odo: " get fhasta  valid (fhasta>=fdesde)
@ 13,20 say "A Partir de Hoja N§                  : " get primerh pict "9999"
read
h:=primerh
if LastKey()!=27 .and. Confirm("Confirma Operaci¢n:",{"Si","No"})==1
   xCANT_TARJ:= 0
   xSALD_ANT:= 0
   xEXCESO:= 0
   xPAGOS:= 0
   xCOMPRAS:= 0
   xSELLADOS:= 0
   xINTERESCOB:= 0
   xINTERESES:= 0
   xSALD_ACT:= 0
   xGASTOS:= 0
   xDGASTOS:= 0
   tPagos:= 0
   tIva:= 1+nII()
   dano:= year(fdesde)
   dmes:= month(fhasta)
   if xmodo==1
      xxop:= Confirm("Formato ASCII Resol.3419?",{"No","Si"})
      if xxop==0
         restore Screen From Scr
         Return nil
      endif
   else
      xxop:= 1
   endif
   if xxop==1
      StartPrn(,1)
   else
      xCanReg:= 0
      Set Console Off
      Set Print On
      Set Print to ("IV"+right(str(dAno,4),2)+left(tmes(dMes),3)+".TAR")
      Set Device To Printer
      ?? '001';
         +right(str(dAno,4),2)+strzero(dMes,2);
         +right(str(dAno,4),2)+strzero(dMes,2);
         +'30694291674';
         +'FACIL S.A.                    ';
         +'0000';
         +SPACE(164)
   endif
   Tarjetas->(ordSetFocus(2))
   Tarjetas->(dbGoTop())
   While Tarjetas->(!Eof())
      if Tarjetas->DNI==Tarjetas->TITULAR
         xxPagos:= PagosTarj(Tarjetas->TITULAR,fHasta,fDesde-1)
         if xxPagos>0
            liquida->(ordSetFocus(2))
            liquida->(dbseek(str(tarjetas->titular)+Str(year(fDesde),4)+Str(month(fDesde),2),.f.))
            liquida->(ordSetFocus(1))
            if liquida->titular==tarjetas->titular
               if xxop==1
                  tlPagos_Tarj(@h,liquida->fecvenc,xmodo)
               endif
               if year(fdesde)==2004 .and. month(fdesde)==09
                  auxsellados:= liquida->(round(((SELLADOS+DSELLADOS)/0.01)*0.006,2))
               else
                  auxsellados:= liquida->(round(SELLADOS+DSELLADOS,2))
               endif
               if xxop==1
                  if xmodo==1
                     tIVA:= 1+nII(liquida->feccierre)
                     SetComp(.t.)
                     ? Tarjetas->nTarj,Mae_Cli->(CmpReturn(Tarjetas->titular,{|| nombre},1,.f.)),;
                       Str(liquida->(INTERESCOB+INTERESES+DINTERESCO+DINTERESES)/tIVA,10,2),;
                       Str(liquida->GASTOS/tIVA,10,2),;
                       Str(liquida->EXCESO/tIVA,10,2),;
                       Str(liquida->(INTERESCOB+INTERESES+DINTERESCO+DINTERESES+GASTOS+EXCESO)/tIVA*(tIVA-1),10,2),;
                       Str(liquida->(INTERESCOB+INTERESES+DINTERESCO+DINTERESES+GASTOS+EXCESO),10,2)
                     SetComp(.f.)
                  else
                     SetComp(.t.)
                     ? Tarjetas->nTarj,Mae_Cli->(CmpReturn(Tarjetas->titular,{|| nombre},1,.f.)),;
                       Str(liquida->(COMPRAS+DCOMPRAS),10,2),;
                       Str(liquida->(auxSELLADOS),10,2),;
                       Str(liquida->(INTERESCOB+INTERESES+DINTERESCO+DINTERESES),10,2),;
                       Str(liquida->GASTOS,10,2),;
                       Str(liquida->EXCESO,10,2)
                     SetComp(.f.)
                  endif
               else
                  xCanReg++
                  xFactura:= strZero(Tarjetas->titular,8)
                  ? '002';
                   +Right(dtos(fdesde),6);
                   +'88';
                   +'0000'+xFactura;
                   +'001';
                   +Left(GetSolic(Tarjetas->titular),30);
                   +strZero(iIf(mae_cli->tipodoc>=1 .and. mae_cli->tipodoc<=6,aTD3419[mae_cli->tipodoc],96),2);
                   +StrZero(Tarjetas->titular,11);
                   +StrZero(liquida->(INTERESCOB+INTERESES+DINTERESCO+DINTERESES+GASTOS+EXCESO)*100,18);
                   +StrZero(0,18);
                   +StrZero((liquida->(INTERESCOB+INTERESES+DINTERESCO+DINTERESES+GASTOS+EXCESO)/tIVA)*100,18);
                   +StrZero((nII(fdesde)*100)*100,4);
                   +StrZero(((liquida->(INTERESCOB+INTERESES+DINTERESCO+DINTERESES+GASTOS+EXCESO)/tIVA)*(tIVA-1))*100,18);
                   +StrZero(0,18);
                   +StrZero(0,18);
                   +StrZero(0,18);
                   +'05';
                   +'01';
                   +StrZero(10000,10);
                   +' ';
                   +' ';
                   +Space(5)
               endif
               xCANT_TARJ++
               xEXCESO+=liquida->EXCESO
               xCOMPRAS+=liquida->COMPRAS
               xSELLADOS+= auxSELLADOS
               xINTERESCOB+=liquida->(INTERESCOB+DINTERESCO)
               xINTERESES+=liquida->(INTERESES+DINTERESES)
               xSALD_ACT+=liquida->(SALD_ACT+DSALD_ACT)
               xGASTOS+=liquida->GASTOS
               tPagos+= xxPagos
            endif
         endif
      EndIf
      tarjetas->(dbSkip())
      Work()
   EndDo
   if xxop==1
      if xmodo==1
         SetComp(.t.)
         ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
         ? Space(60),;
           Str((xINTERESCOB+xINTERESES)/tIVA,10,2),;
           Str(xGASTOS/tIVA,10,2),;
           Str(xEXCESO/tIVA,10,2),;
           Str((xINTERESCOB+xINTERESES+xGASTOS+xEXCESO)/tIVA*(tIVA-1),10,2),;
           Str((xINTERESCOB+xINTERESES+xGASTOS+xEXCESO),10,2)
         ?
         ? "CANTIDAD DE TARJETAS:",Str(xCANT_TARJ,10)
         SetComp(.f.)
         Eject
         //Captura("CONTINUOS","2")
         EndPrn(,,,,,pLaser) //"LPT2")
         //EndCap("2")
      else
         SetComp(.t.)
         ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
         ? Space(60),;
           Str(xCOMPRAS,10,2),;
           Str(xSELLADOS,10,2),;
           Str(xINTERESCOB+xINTERESES,10,2),;
           Str(xGASTOS,10,2),;
           Str(xEXCESO,10,2)//,;
           //Str(xSALD_ACT,10,2),;
           //Str(tPagos,10,2)
         ?
         ? "CANTIDAD DE TARJETAS:",Str(xCANT_TARJ,10)
         SetComp(.f.)
         Eject
         //Captura("CONTINUOS","2")
         EndPrn(,,,,,pContinuos) //"LPT2")
         //EndCap("2")
      endif
   else
      ? '003';
        +right(str(dAno,4),2)+strzero(dMes,2);
        +right(str(dAno,4),2)+strzero(dMes,2);
        +strzero(xcanreg,18);
        +space(191)
      ?
      Set Print Off
      Set Printer To
      Set Console On
      Set Device To Screen
      //EndPrint()
      Set Console Off
      Set Print On
      Set Print to ("TO"+right(str(dAno,4),2)+left(tmes(dMes),3)+".TAR")
      Set Device To Printer
      ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
      ? Space(60),;
        Str(xCOMPRAS,10,2),;
        Str(xSELLADOS,10,2),;
        Str(xINTERESCOB+xINTERESES,10,2),;
        Str(xGASTOS,10,2),;
        Str(xEXCESO,10,2)//,;
        //Str(xSALD_ACT,10,2),;
        //Str(tPagos,10,2)
      ?
      ? "CANTIDAD DE TARJETAS:",Str(xCANT_TARJ,10)
      Set Print Off
      Set Printer To
      Set Console On
      Set Device To Screen
   endif
   Tarjetas->(ordSetFocus(1))
   Liquida->(ordSetFocus(1))
   if xmodo==2 .and. day(fdesde)==1 .and. lstday(fdesde)==fhasta
      //si es todo el mes y es sellados armo el archivo para ely
      if fstday(fdesde)<=ctod("01/03/2015")
         xsella:= (xcompras+xinterescob+xintereses+xgastos+xexceso)*0.01
      else
         xsella:= (xcompras+xinterescob+xintereses+xgastos+xexceso)*0.015
      endif
      if abs(xsella-xsellados)>1
         Error("Diferencia en calculo de sellados",str(xsella,12,4),str(xsellados,12,4))
      endif
      if confirm("Envia mail al estudio contable?",{"Si","No"})==1
         cierres->(cmpreturn(str(year(fdesde),4)+str(month(fdesde),2),,1,.f.))
         strfile:= "01000011008"+fmtdate(cierres->feccierre,"dd/mm/yyyy")+fmtdate(cierres->feccierre,"dd/mm/yyyy")+"130-69429167-4"
	 if fstday(fdesde)==ctod("01/03/2015")
	    xbase := xsella/0.015 //en marzo se cambio la alicuota y se recalcula la base para que de igual
            strfile+= strtran(strzero(xbase,13,2),".",",")
	 else
            strfile+= strtran(strzero(xcompras+xinterescob+xintereses+xgastos+xexceso,13,2),".",",")
	 endif
	 if fstday(fdesde)<ctod("01/03/2015")
            strfile+= "010,0000"
	 else
            strfile+= "015,0000"
	 endif
         strfile+= "00000"
         strfile+= "0000,00"
         strfile+= space(25)
         strfile+= "0000000000,00"
         strfile+= strtran(strzero(xsella,11,2),".",",")
         memowrit("sellados.txt",strfile)
         strfile:= "0000101/01/1998AV OLMOS                                          20   L ABSUBCENTRO                                            CORDOBA                                           5000    04"
                   //              1234567890123456789012345678901234567890123456789012345123412312345678901234567890123456789012345678901234567890123456789012345678901234567890123456789012345678901234567812
         memowrit("suc.txt",strfile)
         __run('php -f /var/www/phpmailer/mailsellos.php')
         error("grabado y enviado al Estudio Contable por mail","mailsellos.php")
      endif
   endif
endif
restore Screen From Scr
Return nil

Function tlPagos_Tarj(h,venc,xmodo)
if h==primerh .or. (prow()>60 .and. !PrDev())
   if h>primerh
      eject
   endif
   if xmodo==1
      ?nExpande('LIBRO IVA VENTAS (LIQ.TARJ.VTO:'+DTOC(venc)+')')
      ?nNegrita(Empresa)
      ?nNegrita(Direcc+' '+Telef+' C.U.I.T.:'+mCuit+' I.BRUTOS:'+mIngBru)
      ? nNegrita("VENCIMIENTO:"+DTOC(venc))
      ? nNegrita("PERIODO:"+dtoc(fdesde)+" Al "+dtoc(fhasta)),Space(5),nNegrita("HOJA N§"+Str(h,5))
      SetComp(.t.)
      ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
      ? "     TARJETA        APELLIDO Y NOMBRE                        INTERESES     GASTOS     EXCESO        IVA      TOTAL"
      ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
      SetComp(.f.)
   else
      ? nNegrita("DETALLE DE LIQUIDACION   VENCIMIENTO:"+DTOC(venc))
      ?
      ? nNegrita("FECHA DE EMISION:"+DTOC(myDate()))
      ? nNegrita("PERIODO:"+dtoc(fdesde)+" Al "+dtoc(fhasta)),Space(5),nNegrita("HOJA N§"+Str(h,4))
      SetComp(.t.)
      ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"//ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
      ? "     TARJETA        APELLIDO Y NOMBRE                          COMPRAS   SELLADOS  INTERESES   GASTOS      EXCESO "//  SALDO ACT.   PAGOS   "
      ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"//ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
      SetComp(.f.)
   endif
   h++
endif
return

procedure calculo
private mesano,i,mescup,termina
mesano=0
mesmod=0
anomod=0
baseant=alias()
sele cup_item
mescup=dmes-cuota
if mescup<=0
   anomod=dano-1
   termina=mescup
   do while termina<=(-12)
      termina=termina+12
      anomod=anomod-1
   enddo
   mesmod=12+termina
else
  mesmod=mescup
  anomod=dano
endif
sele &baseant
return



procedure tit_cup(dmes,dano,dmodo)
conhoj=conhoj+1
if conhoj>1
   eject
endif
smodo:= ""
do case
case dmodo=="J"
   smodo:= "LEGALES"
case dmodo=="E"
   smodo:= "EXTRAJUD."
case dmodo=="A"
   smodo:= "AMBOS"
case dmodo=="F"
   smodo:= "ACTIVOS"
endcase
? nexpande(" LIQUIDACION DE CUPONES POR FECHA ")
? nnegrita(empresa)+"    VENCIMIENTO:"+Str(dmes,2)+"/"+Str(dano,4)+"  MODO:"+smodo+"   HOJA: "+str(conhoj,3)
? " "
? Replicate('Ä',80)
? "                       Cuota          Importe              Cupones  "
? Replicate('Ä',80)
return



*************
Procedure Resu_Cupones()
// listado de cupones procesados para liquidar en un periodo
local scr:= saveScreen()
local  narea,tmp,h:= 1,dmodo,aj,ok
private dmes:=month(lstday(myDate())+1),dano:=year(lstday(myDate())+1),mesmod,anomod,conhoj,mes,totfecimp,totfeccup

while .t.
   dmodo:= " "
   nRecu(10,10,20,70)
   @ 11,11 Say "Mes:" Get dmes Picture '99' Valid dmes>=1 .and. dmes<=12
   @ 12,11 Say "A¤o:" Get dano Picture '9999'
   Read
   if lastkey()!=27
      cierres->(dbSetOrder(1))
      if !cierres->(cmpReturn(str(dano,4)+str(dmes,2),,1,.f.))
         // POSIBLE PROBLEMA DE INDICES
         wTarje:= .f.
         Return 0
      endif
      dbSkip(-1)
      xFecCierre:= cierres->fecCierre
      error(dtoc(xFecCierre))
      tmp:= getnomdbfAux("cup")
      aStru:={}
      aAdd(aStru,{'modo'    ,'C',1,0})
      aAdd(aStru,{'impcuota','N',10,2})
      aAdd(aStru,{'cuotas  ','N',2,0})
      aAdd(aStru,{'cupones ','N',10,0})
      aAdd(aStru,{'mes     ','N',2,0})
      aAdd(aStru,{'ano     ','N',4,0})
      dbCreate(tmp,aStru)
      nUse(tmp,{},.f.,.t.)
      narea:= select()
      index on modo+str(ano)+str(mes)+str(cuotas) to (left(tmp,8))
      totcup:= totcta:= tcup:= 0
      xtotcup:= xtotcta:= xtcup:= 0
      conhoj=0
      mesaux=0
      totfecimp:=0
      totfeccup:=0
      startprn(,1)
      select tarjetas
      go top
      While !Eof()
         if tarjetas->titular==tarjetas->dni
            if en_ajt(tarjetas->titular,,tarjetas->ntarj) .and. caj_tarj->fecha< xfeccierre
               if !empty(caj_Tarj->fec2) .and. caj_Tarj->fec2 < xfeccierre
                  aj:= .t.
                  xmodo:= "J"
               else
                  aj:= .f.
                  xmodo:= "E"
               endif
            else
               aj:= .f.
               xmodo:= "F"
            endif
            if aj
               //en legales
               cierres->(ordSetFocus(2))
               // CIERRES2.NTX  >>>>  FECCIERRE
               cierres->(dbSeek(caj_tarj->fec2,.t.))
               cierres->(dbSkip())
               ddAno:= Cierres->Ano
               ddMes:= Cierres->Mes
               if ddMes==dMes .and. ddAno==dAno
                  cupones->(ordSetFocus(2))
                  // CUPONES2.NTX  >>>>  NROCUPON
                  cup_item->(ordSetFocus(3))
                  // CUP_ITE3.NTX  >>>>  STR(TITULAR)+STR(ANO)+STR(MES)
                  Cup_Item->(dbSeek(Str(tarjetas->Titular)+STR(ddANO,4)+STR(ddMES,2),.f.))
                  While Cup_Item->(!Eof() .and. titular==tarjetas->titular)
                     Cupones->(dbSeek(Cup_Item->nrocupon,.f.))
                     if cupones->fecpres <= xfeccierre
                        xmescup:= month(lstday(cupones->diacorte)+1)
                        xanocup:= year(lstday(cupones->diacorte)+1)
                        if !(nArea)->(dbSeek(xMODO+str(xanocup,4)+str(xmescup,2)+Str(Cupones->Cuotas),.f.))
                           (narea)->(ndbAppend())
                           replace (nArea)->modo     with xmodo
                           replace (nArea)->cuotas   with cupones->cuotas
                           replace (nArea)->mes      with xmescup //es el mes en que se origino el cupon
                           replace (nArea)->ano      with xanocup //es el a¤o
                        endif
                        replace (nArea)->impcuota with (nArea)->impCuota+cupones->impcuota
                        replace (nArea)->cupones  with (nArea)->cupones+1
                     endif
                     Cup_Item->(dbSkip())
                     Work()
                  EndDo
               endif
            else
               //activa
               cupones->(ordSetFocus(2))
               // CUPONES2.NTX  >>>>  NROCUPON
               cup_item->(ordSetFocus(3))
               // CUP_ITE3.NTX  >>>>  STR(TITULAR)+STR(ANO)+STR(MES)
               Cup_Item->(dbSeek(Str(tarjetas->Titular)+STR(dANO,4)+STR(dMES,2),.f.))
               While Cup_Item->(!Eof() .and. titular==tarjetas->titular .and. ano==dANO .and. mes==dMES)
                  Cupones->(dbSeek(Cup_Item->nrocupon,.f.))
                  if cupones->fecpres <= xfeccierre
                     xmescup:= month(lstday(cupones->diacorte)+1)
                     xanocup:= year(lstday(cupones->diacorte)+1)
                     if !(nArea)->(dbSeek(xMODO+str(xanocup,4)+str(xmescup,2)+Str(Cupones->Cuotas),.f.))
                        (narea)->(ndbAppend())
                        replace (nArea)->modo     with xmodo
                        replace (nArea)->cuotas   with cupones->cuotas
                        replace (nArea)->mes      with xmescup //es el mes en que se origino el cupon
                        replace (nArea)->ano      with xanocup //es el a¤o
                     endif
                     replace (nArea)->impcuota with (nArea)->impCuota+cupones->impcuota
                     replace (nArea)->cupones  with (nArea)->cupones+1
                  endif
                  Cup_Item->(dbSkip())
                  Work()
               EndDo
            endif
         endif
         tarjetas->(dbskip())
         work()
      enddo
      For III:= 1 to 4
         Select (nArea)
         do case
         case iii==1
            (nArea)->(dbSeek("F",.f.))
            bfin:= {|| (nArea)->modo=="F"}
            dModo:= "F"
         case iii==2
            (nArea)->(dbSeek("E",.f.))
            bfin:= {|| (nArea)->modo=="E"}
            dModo:= "E"
         case iii==3
            (nArea)->(dbSeek("J",.f.))
            bfin:= {|| (nArea)->modo=="J"}
            dModo:= "J"
         otherwise
            index on str(ano)+str(mes)+modo+str(cuotas) to (left(tmp,8))
            (nArea)->(dbGoTop())
            bfin:= {|| .t.}
            dModo:= "A"
         endcase
         mesaux=mes
         anoaux=ano
         tit_cup(dmes,dano,dmodo)
         xtotcup:= xtotcta:= xtcup:= 0
         totfecimp:=0
         totfeccup:=0
         ?
         ? tmes(mes)+' de '+str(ano,4)
         ? replicate('-',80)
         while (nArea)->(!eof()) .and. eval(bFin)
            if prow()>60
                tit_cup(dmes,dano,dmodo)
            endif
            if mes<>mesaux .or. ano<>anoaux
                 ? Replicate('Ä',80)
                 ? '                                 Total de importe de cuota:'+str(totfecimp,10,2)
                 ? '                                 Cantidad de cupones      :'+str(totfeccup,10)
                 ? Replicate('Ä',80)
                 totfecimp:=0
                 totfeccup:=0
                 ?
                 ? tmes(mes)+' de '+str(ano,4)
                 ? replicate('-',80)
            endif
            ? '                      '+(nArea)->modo+'   '+str((nArea)->Cuotas,2)+'        '+transform((nArea)->ImpCuota,"9999999.99")+'           '+str((nArea)->Cupones,10)
            mesaux=mes
            anoaux=ano
            totfecimp+=(nArea)->ImpCuota
            totfeccup+=(nArea)->Cupones
            xtotcta+= (nArea)->ImpCuota
            xtcup+= (nArea)->Cupones
            (nArea)->(dbSkip())
         enddo
         ? Replicate('Ä',80)
         ? '                                 Total de importe de cuota:',str(xtotcta,10,2)
         ? '                                 Cantidad de cupones      :',str(xtcup,10)
         ? Replicate('Ä',80)
         eject
      endfor
      endprn()
      (nArea)->(nUse())
      fErase(tmp)
      fErase(left(tmp,8)+OrdBagExt())
   else
      exit
   endIf
enddo
Restore Screen From Scr
Return

Function ImputaDescu(titu,xntarj,t_descu,xrec,xliq,xcup,xvenc,xxleg)

   if xxleg==nil
      xxleg:= " "
   endif
   //controlar total a cuenta
   if xvenc = nil
      cierres->(dbSetOrder(2))
      cierres->(dbSeek(myDate(),.t.))
      xvenc:= cierres->(atod({01,mes,ano}))
      cierres->(dbSetOrder(1))
   endif
   t_capital:= 0
   t_interes:= 0
   t_gastos:= 0
   t_punitorios:= 0
   t_sellados:= 0
   t_acuenta:= 0
   imputarj->(dbSeek(str(titu,8),.f.))
   while imputarj->(!Eof() .and. titular==titu)
      ok:= .t.
      if imputarj->codint==1 .and. imputarj->venc>xvenc
         ok:= .f.
      endif
      if ok
         t_capital+= imputarj->capital
         t_interes+= imputarj->interes
         t_gastos+= imputarj->gastos
         t_punitorios+= imputarj->punitorios
         t_sellados+= imputarj->sellados
         t_acuenta+= imputarj->acuenta
      endif
      imputarj->(dbSkip())
   enddo

   if round(t_descu,2) <> 0 .or. round(t_acuenta,2) <> 0

      totacuenta:= t_acuenta

      //primero imputo el monto acuenta
      ia_capital:= 0
      ia_interes:= 0
      ia_gastos:= 0
      ia_punitorios:= 0
      ia_sellados:= 0
      ia_acuenta:= 0
      if t_acuenta > 0
         While .t.
            if t_capital > 0
               if t_capital > t_acuenta
                  ia_capital += t_acuenta
                  t_capital -= t_acuenta
                  t_acuenta:= 0
                  exit
               else
                  ia_capital += t_capital
                  t_acuenta-= t_capital
                  t_capital:= 0
                  if t_acuenta <= 0
                     exit
                  endif
               endif
            endif

            if t_sellados > 0
               if t_sellados > t_acuenta
                  ia_sellados += t_acuenta
                  t_sellados -= t_acuenta
                  t_acuenta:= 0
                  exit
               else
                  ia_sellados += t_sellados
                  t_acuenta-= t_sellados
                  t_sellados:= 0
                  if t_acuenta <= 0
                     exit
                  endif
               endif
            endif

            if t_gastos > 0
               if t_gastos > t_acuenta
                  ia_gastos += t_acuenta
                  t_gastos -= t_acuenta
                  t_acuenta:= 0
                  exit
               else
                  ia_gastos += t_gastos
                  t_acuenta-= t_gastos
                  t_gastos:= 0
                  if t_acuenta <= 0
                     exit
                  endif
               endif
            endif

            if t_interes > 0
               if t_interes > t_acuenta
                  ia_interes += t_acuenta
                  t_interes -= t_acuenta
                  t_acuenta:= 0
                  exit
               else
                  ia_interes += t_interes
                  t_acuenta-= t_interes
                  t_interes:= 0
                  if t_acuenta <= 0
                     exit
                  endif
               endif
            endif

            if t_punitorios > 0
               if t_punitorios > t_acuenta
                  ia_punitorios += t_acuenta
                  t_punitorios -= t_acuenta
                  t_acuenta:= 0
                  exit
               else
                  ia_punitorios += t_punitorios
                  t_acuenta-= t_punitorios
                  t_punitorios:= 0
                  if t_acuenta <= 0
                     exit
                  endif
               endif
            endif
            exit
         enddo
      endif

      //ahora imputo el monto de pago
      ip_capital:= 0
      ip_interes:= 0
      ip_gastos:= 0
      ip_punitorios:= 0
      ip_sellados:= 0
      ip_acuenta:= 0
      if t_descu > 0
         While .t.
            if t_punitorios > 0
               if t_punitorios > t_descu
                  ip_punitorios += t_descu
                  t_punitorios -= t_descu
                  t_descu:= 0
                  exit
               else
                  ip_punitorios += t_punitorios
                  t_descu-= t_punitorios
                  t_punitorios:= 0
                  if t_descu <= 0
                     exit
                  endif
               endif
            endif
            if t_gastos > 0
               if t_gastos > t_descu
                  ip_gastos += t_descu
                  t_gastos -= t_descu
                  t_descu:= 0
                  exit
               else
                  ip_gastos += t_gastos
                  t_descu-= t_gastos
                  t_gastos:= 0
                  if t_descu <= 0
                     exit
                  endif
               endif
            endif
            if t_sellados > 0
               if t_sellados > t_descu
                  ip_sellados += t_descu
                  t_sellados -= t_descu
                  t_descu:= 0
                  exit
               else
                  ip_sellados += t_sellados
                  t_descu-= t_sellados
                  t_sellados:= 0
                  if t_descu <= 0
                     exit
                  endif
               endif
            endif
            if t_interes > 0
               if t_interes > t_descu
                  ip_interes += t_descu
                  t_interes -= t_descu
                  t_descu:= 0
                  exit
               else
                  ip_interes += t_interes
                  t_descu-= t_interes
                  t_interes:= 0
                  if t_descu <= 0
                     exit
                  endif
               endif
            endif
            if t_capital > 0
               if t_capital > t_descu
                  ip_capital += t_descu
                  t_capital -= t_descu
                  t_descu:= 0
                  exit
               else
                  ip_capital += t_capital
                  t_descu-= t_capital
                  t_capital:= 0
                  if t_descu <= 0
                     exit
                  endif
               endif
            endif
            exit
         enddo
      endif

      //agrego la imputacion

      if !((ia_capital+ip_capital)==0 .and. (ia_interes+ip_interes)==0 .and. (ia_gastos+ip_gastos)==0 .and. (ia_punitorios+ip_punitorios)==0 .and. (ia_sellados+ip_sellados)==0 .and. (-totacuenta + (t_descu+t_acuenta))==0)
         imputarj->(ndbappend())
         imputarj->titular := titu
         imputarj->ntarj := xntarj
         imputarj->codint:= 6
         imputarj->fecha:= myDate()
         imputarj->recibo:= xrec
         imputarj->liq:= xliq
         imputarj->cupon:= xcup
         imputarj->venc:= myDate()
         imputarj->capital:= -(ia_capital+ip_capital)
         imputarj->interes:= -(ia_interes+ip_interes)
         imputarj->gastos:= -(ia_gastos+ip_gastos)
         imputarj->punitorios:= -(ia_punitorios+ip_punitorios)
         imputarj->sellados:= -(ia_sellados+ip_sellados)
         imputarj->acuenta:= -totacuenta + (t_descu+t_acuenta)
         imputarj->leg := xxleg
         imputarj->(ndbunlock())
         imputarj->(dbcommit())
      endif
   endif

Return


Procedure ConfAdelanto()
Local Scr:= SaveScreen()
Local dNroCupon:= 0
Local xTot:= 0
Local Reng
Local xCuenta:= Space(10)
if !n_Login()
   Return
endif
if !Autorizado("FACTURACION")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
While .t.
   nRecu(2,5,22,70)
   @ 3,6 Say "N§ de Cupon:" Get dNroCupon Picture "99999999" valid Cupones->(cmpreturn(dNroCupon,,2,.f.)) .and. (Cupones->Comercio==106 .or. Cupones->comercio==103 .or. Cupones->Comercio==3000 .or. Cupones->Comercio==3001)
   Read
   if lastkey()==27
      exit
   endif
   if !Empty(Cupones->FechaConf)
      Error("Cupon ya confirmado")
      Loop
   endif
   @ 4,6 Say "Total: "+Str(cupones->total,10,2)
   if Confirm("Confirma datos",{"Si","No"})==1
      Cupones->(nrlock())
      Cupones->FechaConf:= myDate()
      Cupones->CajeroID:= n_userid()
      Cupones->CuentaDeb:= "EFE"
   endif
   dbCommitAll()
   dbunlockAll()
EndDo
Restore Screen From Scr
Return


Procedure ConfDeb()
Local Scr:= SaveScreen()
Local dNroCupon:= 0
Local xTot:= 0
Local Reng
Local xCuenta:= Space(10)
if !n_Login()
   Return
endif
if !Autorizado("FACTURACION")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
While .t.
   nRecu(2,5,22,70)
   //@ 3,6 Say "N§ de Cupon:" Get dNroCupon Picture "99999999" valid DetaDeb->(cmpreturn(dNroCupon,,1,.f.)) .and. Cupones->(cmpreturn(dNroCupon,,2,.f.))
   @ 3,6 Say "Credito CEI:" Get dNroCupon Picture "99999999" valid mae_cred->(cmpreturn("CEI"+str(dNroCupon,10),,3,.f.)) .and. DetaDeb->(cmpreturn("CEI"+str(dNroCupon,10),,2,.f.))
   @ 4,6 Say "Cuenta:" Get xCuenta Picture "@!" valid ayuBancos(@xCuenta)
   @ 5,6 Say "SERVICIO                          IMPORTE"
   Read
   if lastkey()==27
      exit
   endif
    /*
   if !Empty(Cupones->FechaConf)
      Error("Cupon ya confirmado")
      Loop
   endif
    */
   if !Empty(DetaDeb->FechaConf)
      Error("Debito ya confirmado")
      Loop
   endif
   if xCuenta<>"EFE"
      if tab_banc->tb_codcaja==0
         Error("Error en cuenta")
	 Loop
      else
         Error("Esto esta siendo debitado del Banco",tab_banc->tb_denom)
      endif      
   endif
   xtot:= 0
   reng:= 6
   //While DetaDeb->(!Eof() .and. NroCupon==dNroCupon)
    detadeb->(dbsetorder(2)) //codop+nrocred
   While DetaDeb->(!Eof() .and. NroCred==dNroCupon .and. codop=="CEI")
      @ reng,6 Say DetaDeb->Detalle+" "+Str(DetaDeb->Importe)
      xtot+= DetaDeb->Importe
      reng++
      DetaDeb->(dbSkip())
   EndDo
   @ reng,6 Say Padl("Total:",30)+" "+Str(xtot,10,2)
   if AllTrim(xCuenta)=="EFE"
      xrecendolar:= .t.
      aFP:= FormaPago(xtot,0,.t.,.t.,.f.,0,.t.)
      if empty(aFP)
         Loop
      endif
   endif
   if Confirm("Confirma datos",{"Si","No"})==1
	DetaDeb->(cmpreturn("CEI"+str(dNroCupon,10),,2,.f.))      
	DetaDeb->(nrlock())
        DetaDeb->FechaConf:= myDate()
        DetaDeb->CajeroID:= n_userid()
        DetaDeb->CuentaDeb:= xCuenta
        DetaDeb->caja:= __caja
	DetaDeb->ctaban:= Alltrim(xCuenta)
	DetaDeb->total := xtot
        if AllTrim(xCuenta)<>"EFE"
            ctaban->(ndbAppend())
            ctaban->codmov   := "CUP"
            ctaban->detalle  := "CUPON DE IMP/SERV"
            ctaban->ctabanc  := xCuenta
            ctaban->fecemis  := myDate()
            ctaban->fecacre  := myDate()
            ctaban->fecconf  := myDate()
            ctaban->compid   := "CEI-"+AllTrim(Str(dnrocupon))
            ctaban->haber    := xTot
            xNota:= "DEB.CLIENTES CUP:"+"CEI-"+AllTrim(Str(dnrocupon))
            nInterno:= asiMovBco(xnota,ctaban->ctabanc,myDate(),ctaban->debe,ctaban->haber,0,ctaban->fecacre,.f.)
            CtaBan->NroInt := nInterno
	    DetaDeb->NroInt:= nInterno
        else
            replace detadeb->totp    with aFP[1]
            replace detadeb->totd    with aFP[2]
            replace detadeb->pesos   with aFP[3]
            replace detadeb->dolar   with aFP[4]
            replace detadeb->bonos   with aFP[5]
            replace detadeb->lecop   with aFP[14]
            replace detadeb->difdxp  with aFP[10]
            replace detadeb->difbxp  with aFP[11]
            replace detadeb->numtira with prntira(aFP,"CEI-"+AllTrim(Str(dnrocupon)),DetaDeb->FechaConf,"DEBITO:")
        endif
	/*
      Cupones->(nrlock())
      Cupones->FechaConf:= myDate()
      Cupones->CajeroID:= n_userid()
      Cupones->CuentaDeb:= xCuenta
      Cupones->caja:= __caja
      if AllTrim(xCuenta)<>"EFE"
         ctaban->(ndbAppend())
         ctaban->codmov   := "CUP"
         ctaban->detalle  := "CUPON DE IMP/SERV"
         ctaban->ctabanc  := xCuenta
         ctaban->fecemis  := myDate()
         ctaban->fecacre  := myDate()
         ctaban->fecconf:= myDate()
         ctaban->compid   := AllTrim(Str(Cupones->nrocupon))
         ctaban->haber    := xTot
         xNota:= "DEB.CLIENTES CUP:"+AllTrim(Str(Cupones->nrocupon))
         nInterno:= asiMovBco(xnota,ctaban->ctabanc,myDate(),ctaban->debe,ctaban->haber,0,ctaban->fecacre,.f.)
         CtaBan->NroInt := nInterno
      else
         replace cupones->totp    with aFP[1]
         replace cupones->totd    with aFP[2]
         replace cupones->pesos   with aFP[3]
         replace cupones->dolar   with aFP[4]
         replace cupones->bonos   with aFP[5]
         replace cupones->lecop   with aFP[14]
         replace cupones->difdxp  with aFP[10]
         replace cupones->difbxp  with aFP[11]
         replace cupones->numtira with prntira(aFP,AllTrim(Str(dNroCupon)),Cupones->FechaConf,"DEBITO:")
      endif
	*/
   endif
   dbCommitAll()
   dbunlockAll()
EndDo
Restore Screen From Scr
Return

Procedure ConsuCup()
Local scr:= saveScreen()
Local dNroCupon:= 0
While .t.
   nRecu(5,5,9,70)
   @ 8,6 Say "CUPON:" Color nGetColor(6) Get DNROCUPON Picture "9999999" valid {|| xx:= DNROCUPON>0 .and. cupones->(cmpreturn(dNroCupon,,2,.f.)), if(!xx,if(dnrocupon>0,Error("CUPON NO REGISTRADO","VERIFIQUE!!!"),Error("DEBE INGREAR NUMERO DE CUPON")),nil) ,xx }
   Read
   if lastkey()==27
      exit
   endif
   StartPrn(,1)
   ? nExpande(Empresa)
   ?
   ? "Consulta de Cupon:",str(dnrocupon,8)
   ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
   ? "Fecha de Carga:",cupones->FecAlt
   ? "Fecha de Cupon:",cupones->FecMov
   ? "  Dia de Corte:",cupones->diacorte
   ? "Fecha de Pres.:",cupones->FecPres
   ? " Fecha de Pago:",cupones->FecPago
   ? "      Comercio:",cupones->comercio,comercio->(cmpreturn(cupones->comercio,{|| nombre },1,.f.))
   ? "      Sucursal:",cupones->sucursal
   ? "      Vendedor:",cupones->vendedor
   ? "  Autorizaci¢n:",cupones->nautor
   ? "    Tarjeta N§:",cupones->ntarj
   ? "       Cliente:",mae_cli->(cmpreturn(cupones->dni ,{||nombre},1,.f.))
   ? "       Titular:",mae_cli->(cmpreturn(cupones->titular ,{||nombre},1,.f.))
   if en_ajt(cupones->titular)
      ? "Tarjeta en Legales"
   endif
   ? "        Moneda:",if(cupones->moneda=='D','DOLARES','PESOS')
   ? "          Plan:",cupones->PLAN,cupones->tipoplan
   ? "Monto de Cuota:",cupones->impcuota
   ? "        Cuotas:",cupones->cuotas
   ? "         Total:",cupones->total
   do case
   case "^"+alltrim(str(cupones->comercio))+"^"$"^98^99^100^101^103^106^"
      msubtot:=cupones->total
      mtotal=msubtot/(1+(cupones->comision/100))
      mcomision=msubtot-mtotal
   case cupones->comercio==3000 .or. cupones->comercio==3001
      if cupones->plan<>"MAR"
         if cupones->fecalt>ctod("21/01/2005") .and. cupones->fecalt<=ctod("31/01/2012")
            msubtot=cupones->total
            mtotal=msubtot/(1+cupones->comision)
            mcomision=round((msubtot-mtotal),2)
            manticli:= mcomision
            if cupones->fecalt>ctod("12/11/2007")
               mtotal:= int(total-(mcomision*0.70))
	    else   
               mtotal:= int(total-(mcomision/2))
	    endif   
            if cupones->fecalt>=ctod("26/09/2006")
               //redondear el capital de 5 en 5
               auxi:= val(substr(str(mtotal,10,2),7,1))
               do case
               case auxi==0
                  xsuma:= 0
               case auxi==1
                  xsuma:= -1
               case auxi==2
                  xsuma:= -2
               case auxi==3
                  xsuma:= 2
               case auxi==4
                  xsuma:= 1
               case auxi==5
                  xsuma:= 0
               case auxi==6
                  xsuma:= -1
               case auxi==7
                  xsuma:= -2
               case auxi==8
                  xsuma:= 2
               case auxi==9
                  xsuma:= 1
               endcase
            else
               xsuma:= 0
            endif
            mtotal+= xsuma
            mcomision= round(msubtot-mtotal,2)
         else
            msubtot=cupones->total
            mtotal=msubtot/(1+cupones->comision)
            mcomision=msubtot-mtotal
         endif
      else
         msubtot=cupones->total
         mtotal=0
         mcomision=msubtot
      endif
   otherwise
      mcomision:= cupones->total-cupones->montobase
      mtotal:= cupones->montobase
   endcase
   ? "       Capital:",str(mtotal,10,2)
   ? "       Interes:",str(mcomision,10,2)
   if mcomision<>0
      tcap:= 0
      tint:= 0
      //mostrar el devengamiento
      ? "Devengamiento"
      ? "Periodo Ct    Capital    Interes"
      ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
      if cupones->coddev==1
         Cup_Item->(CmpReturn(Str(dNroCupon,8),,2,.f.))
         Cup_Item->(ordSetFocus(2))
         While Cup_Item->(!Eof() .and. nrocupon==dNroCupon)
            ? Cup_item->mes,Cup_item->ano,Cup_item->cuota
            if cupones->impcuota<=mtotal
	       if cup_item->cuota==1
                  cCap:= cupones->(impcuota+redondeo)
	       else
                  cCap:= cupones->impcuota
	       endif
            else
               cCap:= mtotal
            endif
            if cup_item->cuota==1
               cInt:= cupones->(impcuota+redondeo)-cCap
	    else
               cInt:= cupones->impcuota-cCap
	    endif
            ?? "",str(cCap,10,2),str(cInt,10,2)
            tCap+= cCap
            tInt+= cInt
            mTotal-= cCap
            Cup_Item->(dbSkip())
         EndDo
      else
         cCap:= mTotal/cupones->cuotas
         cInt:= cupones->impcuota-cCap
         Cup_Item->(CmpReturn(Str(dNroCupon,8),,2,.f.))
         Cup_Item->(ordSetFocus(2))
         While Cup_Item->(!Eof() .and. nrocupon==dNroCupon)
            ? Cup_item->mes,Cup_item->ano,Cup_item->cuota
            ?? "",str(cCap,10,2),str(cInt,10,2)
            tCap+= cCap
            tInt+= cInt
            mTotal-= cCap
            Cup_Item->(dbSkip())
         EndDo
      endif
      ? "    Total:",str(tCap,10,2),str(tInt,10,2)
   endif
   if !"^"+alltrim(str(cupones->comercio))+"^"$"^98^99^100^101^103^106^3000^3001^"
      ? "Comision a Comercio"
      ? "Orden de Pago:",Cupones->NroPago
      if empty(Cupones->Plan)
         dTotal:=Cupones->MontoBase
         dTotComi:=Cupones->(MontoBase*(Comision/100))
      else
         dTotal:=Round(Cupones->(Total/(1+comision)),2)
         dTotComi:= 0
      endif
      ? "     Comision:",str(dTotComi,10,2)
   endif
   Eject
   EndPrn()
enddo
Restore Screen From Scr
Return

Function GetInfoCupon()
local msubtot:= 0
local mtotal:= 0
local mcomision:= 0
local manticli:= 0
local auxi:= 0
local xsuma:= 0
local tcap:= 0
local tint:= 0
local c
local aCupon:= {}
   do case
   case "^"+alltrim(str(cupones->comercio))+"^"$"^98^99^100^101^103^106^"
      msubtot:=cupones->total
      mtotal=msubtot/(1+(cupones->comision/100))
      mcomision=msubtot-mtotal
   case cupones->comercio==3000 .or. cupones->comercio==3001
      if cupones->plan<>"MAR"
         if cupones->fecalt>ctod("21/01/2005") .and. cupones->fecalt<=ctod("31/01/2012")
            msubtot=cupones->total
            mtotal=msubtot/(1+cupones->comision)
            mcomision=round((msubtot-mtotal),2)
            manticli:= mcomision
            if cupones->fecalt>ctod("12/11/2007")
               mtotal:= int(total-(mcomision*0.70))
	    else   
               mtotal:= int(total-(mcomision/2))
	    endif   
            if cupones->fecalt>=ctod("26/09/2006")
               //redondear el capital de 5 en 5
               auxi:= val(substr(str(mtotal,10,2),7,1))
               do case
               case auxi==0
                  xsuma:= 0
               case auxi==1
                  xsuma:= -1
               case auxi==2
                  xsuma:= -2
               case auxi==3
                  xsuma:= 2
               case auxi==4
                  xsuma:= 1
               case auxi==5
                  xsuma:= 0
               case auxi==6
                  xsuma:= -1
               case auxi==7
                  xsuma:= -2
               case auxi==8
                  xsuma:= 2
               case auxi==9
                  xsuma:= 1
               endcase
            else
               xsuma:= 0
            endif
            mtotal+= xsuma
            mcomision= round(msubtot-mtotal,2)
         else
            msubtot=cupones->total
            mtotal=msubtot/(1+cupones->comision)
            mcomision=msubtot-mtotal
         endif
      else
         msubtot=cupones->total
         mtotal=0
         mcomision=msubtot
      endif
   otherwise
      mcomision:= cupones->total-cupones->montobase
      mtotal:= cupones->montobase
   endcase
   if mcomision<>0
      tcap:= 0
      tint:= 0
      if cupones->coddev==1
	 for c:= 1 to cupones->cuotas
            if cupones->impcuota<=mtotal
	       if c==1
                  cCap:= cupones->(impcuota+redondeo)
	       else
                  cCap:= cupones->impcuota
	       endif
            else
               cCap:= mtotal
            endif
            if c==1
               cInt:= cupones->(impcuota+redondeo)-cCap
	    else
               cInt:= cupones->impcuota-cCap
	    endif
	    aAdd(aCupon,{c,cCap,cInt})
            tCap+= cCap
            tInt+= cInt
            mTotal-= cCap
	 endfor
      else
         cCap:= mTotal/cupones->cuotas
         cInt:= cupones->impcuota-cCap
	 for c:= 1 to cupones->cuotas
	    aAdd(aCupon,{c,cCap,cInt})
            tCap+= cCap
            tInt+= cInt
            mTotal-= cCap
         Endfor
      endif
   else
      //sin comision
      cCap:= mTotal/cupones->cuotas
      cInt:= cupones->impcuota-cCap
      for c:= 1 to cupones->cuotas
         aAdd(aCupon,{c,cCap,cInt})
         tCap+= cCap
         tInt+= cInt
         mTotal-= cCap
      Endfor
   endif
Return aCupon


Procedure CupSL()
Local Scr:= SaveScreen()
Local xdni:= 0
if !n_Login()
   return
endif
if !Autorizado("FACTURACION")
   return
endif
While .t.
   xdni:= _ultdni
   nRecu(1,1,23,78)
   @ 2,2 Say "DNI:" get xdni picture "99999999" Valid AyuCli(@xdni)
   read
   If lastkey()==27
      exit
   endif
   @ 2,35 say mae_cli->nombre
   StartPrn(,1)
   ? "Listado de Cupones Sin Liquidar de",str(xdni,8),mae_cli->nombre
   ? "F.COMPRA F.PRESE. CUPON   N§ C.  PERIODO"
   cupones->(dbSetOrder(2))
   cup_item->(dbSetOrder(3)) //STR(TITULAR)+STR(ANO)+STR(MES)
   if cup_item->(dbSeek(str(xdni,8),.f.))
      while cup_item->(!Eof() .and. titular==xdni)
         if empty(cup_item->nroliq) .or. left(cup_item->nroliq,2)=="TJ"
            cupones->(dbSeek(cup_Item->nrocupon,.f.))
            ? cupones->fecmov,cupones->fecpres,cup_item->nrocupon,str(cup_item->cuota,2)+"/"+str(cupones->cuotas,2),tmes(cup_item->mes),cup_item->ano
         endif
         cup_item->(dbSkip())
      enddo
   endif
   Eject
   Endprn()
Enddo
Return
