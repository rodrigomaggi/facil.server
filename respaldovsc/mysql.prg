procedure main()
? 'hola'
conn:= mysql_init(NULL)
if !mysql_real_connect(conn,"192.168.100.191","root","rm1403","sistema",0, NULL, 0)
   ? mysql_error(conn)
endif
? 'cierre'
return