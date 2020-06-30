local i
for i:= 1 to 6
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
   endcase
   use (base) new exclusive
   zap
   append from ("c:\padfyj"+str(i,1)+".txt") sdf
   index on cuit to (base)
   close data
endfor
