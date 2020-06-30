
procedure main()

use mae_cli new shared
dbgotop()

while !eof()
   if day(fecnac)==day(date()) .and. month(fecnac)==month(date())
      xmail:= getmail(mae_cli->email)
      if !empty(xmail) 
	       lf:= chr(10)
	       datos:= "<?php"+lf
	       datos+= "$nombre = '"+alltrim(mae_cli->nombre)+"';"+lf
	       datos+= "$htmlnombre = '"+alltrim(str2html(mae_cli->nombre))+"';"+lf
               datos+= "$email  = '"+xmail+"';"+lf
	       datos+= "$tema   = 'Feliz cumple!';"+lf

               datos+= "$body = file_get_contents('/var/www/phpmailer/cumple.html');"+lf
               datos+= "$body = eregi_replace('[\]','',$body);"+lf

               datos+= "$body = str_replace('%htmlnombre%',$htmlnombre,$body);"+lf
               datos+= "$body = str_replace('%nombre%',$nombre,$body);"+lf
               datos+= "$body = str_replace('%email%',$email,$body);"+lf
	       datos+= "?>"+lf
	       memowrit('/datos/sistema/datos.php',datos)
	    
	       __run('php -f /var/www/phpmailer/enviar.php')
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

return x