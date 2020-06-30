Function VerMensajes(x)
local campos:= {}
local descris:= {}
local indices:= {}
local tmp:= "",ca
//local control:= {.f.,.f.,.t.,"nborra()"}
local control:= {.f.,.f.,.f.,.f.}

aAdd(campos,'{"FECHA"           ,"M"  ,".f.",".f."}')
aAdd(campos,'{"MENSAJE"         ,"M"  ,".f.",".f."}')
aAdd(campos,'{"n_WhoAmi(userid)","M"  ,".f.",".f."}')
aAdd(campos,'{"FECPAGO"         ,"M"  ,".f.",".f."}')

aAdd(descris,'{"FECHA;CARGA       ",""    , ""         }')
aAdd(descris,'{"MENSAJE           ",""    , "@!"       }')
aAdd(descris,'{"CARGADO;POR       ",""    , "@!"       }')
aAdd(descris,'{"FECHA;PAGO        ",""    , ""         }')

mensajes->(dbSetOrder(1))
if mensajes->(dbSeek(Str(x,8),.f.))
   tmp:= GetNomDbfAux("MEN",".NTX")
   ca:= select()
   select mensajes
   dbSetOrder(1)
   auxi:= alltrim(str(x))
   index on Fecha To (tmp) While codigo==&auxi.
   mensajes->(AbmInSitu(Campos,Descris,Indices,Control,6,1,22,MaxCol()-1))
   set Index To mensaje1,mensaje2,mensaje3
   ferase(tmp)
   select (ca)
endif
Return
