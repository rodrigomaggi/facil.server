procedure main(p)
   local i
   i:= val(p)
   do case
   case i==1
     base:= "cuita"
   case i==2
     base:= "cuitb"
   case i==3
     base:= "cuitc"
   case i==4
     base:= "cuitd"
   case i==5
     base:= "cuite"
   case i==6
     base:= "cuitf"
   case i==7
     base:= "cuitg"
   case i==8
     base:= "cuith"
   case i==9
     base:= "cuiti"
   case i==10
     base:= "cuitj"
   case i==11
     base:= "cuitk"
   endcase
   ? base
   use (base) new exclusive
   zap
   append from ("/mnt/pd/padron/padfyj_"+str(i-1,1)+".txt") sdf
   index on cuit to (base)
   dbgobottom()
   ultcuit:= cuit
   close data
   use rcuil index rcuil1 new exclusive
   dbgoto(i)
   rcuil->cuil:= ultcuit
   close data
   ferase("/mnt/pd/padron/padfyj_"+str(i-1,1)+".txt")
   return
