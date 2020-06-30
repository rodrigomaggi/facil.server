
procedure main()

SET DATE FRENCH
SET DELETE ON
SET EPOCH TO 1930

if date()<>ctod("22/10/2013")
   return
endif

use ctrlcart index ctrlcar1,ctrlcar2,ctrlcar3 new shared
use mae_cli new shared
dbgotop()

while !eof()
   if mae_cli->sexo=="F"
      xmail:= getmail(mae_cli->email)
      if !empty(xmail) 
         lf:= chr(10)
	 datos:= "<?php"+lf
	 datos+= "$querido = 'Estimada';"+lf
	 datos+= "$nombre = '"+alltrim(mae_cli->nombre)+"';"+lf
	 datos+= "$htmlnombre = '"+alltrim(str2html(mae_cli->nombre))+"';"+lf
         datos+= "$email  = '"+xmail+"';"+lf
	 datos+= "$tema   = 'FELIZ DIA DE LA MADRE!';"+lf
         datos+= "$body = file_get_contents('/var/www/phpmailer/diamadre"+str(year(date()),4)+".html', dirname(__FILE__));"+lf
         //datos+= "$body = eregi_replace('[\]','',$body);"+lf

         datos+= "$body = str_replace('%htmlnombre%',$htmlnombre,$body);"+lf
         datos+= "$body = str_replace('%nombre%',$nombre,$body);"+lf
         datos+= "$body = str_replace('%querido%',$querido,$body);"+lf
         datos+= "$body = str_replace('%email%',$email,$body);"+lf
	 datos+= "?>"
	 memowrit('/datos/sistema/datos.php',datos)
	    
	 __run('php -f /var/www/phpmailer/enviar.php')
	 

         ctrlcart->(dbappend())
         ctrlcart->fecha:= date()
         ctrlcart->hora:= time()
         ctrlcart->dni:= mae_cli->codigo
         ctrlcart->tipocart:= "DIAMADRE"
         ctrlcart->email:= xmail
         ctrlcart->adj:= 'diamadre'+str(year(date()),4)+'.html'
         ctrlcart->(dbunlock())
         ctrlcart->(dbcommit())
	 
	 inkey(10)

      endif	       
   endif      
   dbskip()
enddo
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


procedure str2html(x)
x:= strtran(x,"¥","&Ntilde;")
x:= strtran(x,"¤","&Ntilde;")
x:= strtran(x,"ñ","&Ntilde;")
x:= strtran(x,"š","&Uuml;")
return x

