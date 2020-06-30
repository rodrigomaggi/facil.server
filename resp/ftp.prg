
procedure main()

curl:= "ftp://" + "comprobantes@79" +":"+ "c0mpr0b4nt3s" +"@ftp.sigjs.com.ar"
oFtp:= tipclient():new(curl,,.t.)
oFtp:nConnTimeout:= 20000
//oFtp:bUsePasv:= .T.

oFTPUrl:cServer := "ftp.sigjs.com.ar"
oFTPUrl:cUserID := "comprobantes@79"
oFTPUrl:cPassword := "c0mpr0b4nt3s"

oFtp:Open(curl)
return