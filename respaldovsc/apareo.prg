
REQUEST DBFNTXAX
AX_SetRdd("DBFNTXAX")

carred(.f.)

nuse("caj_Tarj",{"caj_Tar1"},.t.,.t.,,"cajnue")
nuse("\ppp\caj_Tarj",{},.t.,.t.,,"cajvie")
sele cajvie
dbgoTop()
while !Eof()
   if !empty(cancela)
      cajnue->(dbSeek(cajvie->titular,.f.))
      if cancela <> cajnue->cancela
         ? "error",cajvie->ntarj
      endif
   endif
   skip
endDo

