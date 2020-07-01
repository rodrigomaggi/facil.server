procedure str2html(x)
x:= strtran(x,"¥","&Ntilde;")
x:= strtran(x,"¤","&Ntilde;")
x:= strtran(x,"ñ","&Ntilde;")
x:= strtran(x,"š","&Uuml;")
return x

