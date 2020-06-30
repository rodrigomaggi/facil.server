#include "error.ch"
#INCLUDE "INKEY.CH"
#INCLUDE "PRINT.CH"
REQUEST DBFNTXAX

Procedure arqbono(param1)
Local Op:=0
Local aDatos:= {}, aIndices:= {}, tmp, tmpntx, scr:= saveScreen(),opc

AX_SetRdd("DBFNTXAX")

Carred(.f.)

if !n_Login()
   Return
endif
if !Autorizado("FACTURACION")
   Error(n_WhoAmi(),"USUARIO NO AUTORIZADO")
   Return
endif
select mae_bon

tmp:= getnomdbfaux("CECOR")
copy stru to (tmp)
nuse(tmp,{},.t.,.t.)

tmpntx:= getnomdbfaux("CECOR",".NTX")
index on serie+str(numero) to (tmpntx)
while .t.

   aAdd(aDatos,{"SERIE"               ,"M","SERIE"          ,"!"         ,".T.",".T."               ,Nil   })
   aAdd(aDatos,{"NUMERO"              ,"M","NUMERO"         ,"9999999"   ,".T.",".T."               ,Nil   })
   aAdd(aDatos,{"IMPORTE"             ,"M","IMPORTE"        ,"999"       ,".T.",".T."               ,Nil   })

   aAdd(aIndices,{"SERIE+NUMERO:",1,'',.t.,.t.})

   (tmp)->(abmTabla(,,,,aDatos,1,,aIndices))
   ok:= .t.

   xini   := 0
   xing   := 0
   xingmat:= 0
   xegr   := 0
   xSaldo := 0

   i5:= 0
   i10:= 0
   i20:= 0
   i50:= 0
   i100:= 0
   c5:= 0
   c10:= 0
   c20:= 0
   c50:= 0
   c100:= 0
   (tmp)->(dbGoTop())
   while (tmp)->(!Eof())
      if !(tmp)->serie$"ABC"
         ok:= .f.
         exit
      endif
      if (tmp)->numero==0
         ok:= .f.
         exit
      endif
      do case
         case (tmp)->importe == 5
            i5+= 5
            c5++
         case (tmp)->importe == 10
            i10+= 10
            c10++
         case (tmp)->importe == 20
            i20+= 20
            c20++
         case (tmp)->importe == 50
            i50+= 50
            c50++
         case (tmp)->importe == 100
            i100+= 100
            c100++
         otherwise
            Error("Error en importe","Verifique")
            (tmp)->(dbGoTop())
            ok:= .f.
            exit
      endcase
      (tmp)->(dbSkip())
   endDo
   if !ok
      Loop
   endif

   nRecu(5,5,20,70)
   @ 6,6 Say "Cajero:"+n_WhoAmi()
   @ 7,6 Say Str(c5  ,5)+" x   5 = "+Str(i5  ,10)
   @ 8,6 Say Str(c10 ,5)+" x  10 = "+Str(i10 ,10)
   @ 9,6 Say Str(c20 ,5)+" x  20 = "+Str(i20 ,10)
   @10,6 Say Str(c50 ,5)+" x  50 = "+Str(i50 ,10)
   @11,6 Say Str(c100,5)+" x 100 = "+Str(i100,10)
   @12,6 Say Str(c5+c10+c20+c50+c100,5)+" ------- "+Str(i5+i10+i20+i50+i100,10)
   @13,6 Say "Saldo Inicial...:" Get xini    Picture "999999.99"
   @14,6 Say "Ingresos .......:" Get xing    Picture "999999.99"
   @15,6 Say "Ingresos Matilde:" Get xingmat Picture "999999.99"
   @16,6 Say "Egresos ........:" Get xegr    Picture "999999.99"
   @17,6 Say "Saldo ..........:" Get xSaldo  Picture "999999.99" valid lastkey()==K_UP .or. (abs((xini+xing+xingmat-xegr)-xSaldo)<0.005 .and. (abs((i5+i10+i20+i50+i100)-xSaldo)<0.005))
   ok:= .t.
   while .t.
      opc:= confirm("Seleccione:",{"Planilla en Provisoria","Carga Nuevamente","Confirma"})
      do case
         case opc==1
            h:= 1
            StartPrn(,1)
            @ 0,1 Say "FAMA S.R.L. PLANILLA PROVISORIA"
            @ 1,1 Say "Cajero:"+n_WhoAmi()+"            FECHA: "+dtoc(date())
            @ 2,1 Say Str(c5  ,5)+" x   5 = "+Str(i5  ,10)
            @ 3,1 Say Str(c10 ,5)+" x  10 = "+Str(i10 ,10)
            @ 4,1 Say Str(c20 ,5)+" x  20 = "+Str(i20 ,10)
            @ 5,1 Say Str(c50 ,5)+" x  50 = "+Str(i50 ,10)
            @ 6,1 Say Str(c100,5)+" x 100 = "+Str(i100,10)
            @ 7,1 Say Str(c5+c10+c20+c50+c100,5)+" ------- "+Str(i5+i10+i20+i50+i100,10)
            ?
            ? "Saldo Inicial...:",Str(xIni,10,2)
            ? "Ingresos........:",Str(xIng,10,2)
            ? "Ingresos Matilde:",Str(xIniMat,10,2)
            ? "Egresos.........:",Str(xEgr,10,2)
            ? "Saldo...........:",Str(xSaldo,10,2)
            ?
            ? nNegrita("SERIE NUMERO    IMPORTE       HOJA N§:"+Str(h,3))
            ?
            (tmp)->(dbGoTop())
            While (tmp)->(!Eof())
               if prow()>50
                  h++
                  eject
                  ?
                  ? nNegrita("SERIE NUMERO    IMPORTE       HOJA N§:"+Str(h,3))
                  ?
               endif
               ? nNegrita((tmp)->(serie+" "+Str(numero)+" "+Str(Importe)))
               (tmp)->(dbSkip())
            EndDo
            eject
            EndPrn()
            ok:= .f.
            Loop
         case opc==2
            ok:= .f.
         case opc==3
            ok:= .t.
         otherwise
            ok:= .f.
      endcase
      exit
   endDo
   if ok
      exit
   else
      loop
   endif
EndDo
if ok
   h:= 1
   StartPrn(.f.,1)
   @ 0,1 Say "PLANILLA DESCRIPTIVA BONO CECOR     FECHA: "+dtoc(date())
   @ 1,1 Say "Cajero:"+n_WhoAmi()
   @ 2,1 Say "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
   @ 3,1 Say "CANTIDAD VALOR UNITARIO      TOTAL"
   @ 4,1 Say "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
   @ 5,1 Say Str(c100,8)+"    x $ 100.00  "+Str(i100,10)
   @ 6,1 Say Str(c50 ,8)+"    x $  50.00  "+Str(i50 ,10)
   @ 7,1 Say Str(c20 ,8)+"    x $  20.00  "+Str(i20 ,10)
   @ 8,1 Say Str(c10 ,8)+"    x $  10.00  "+Str(i10 ,10)
   @ 9,1 Say Str(c5  ,8)+"    x $   5.00  "+Str(i5  ,10)
   @10,1 Say Str(c5+c10+c20+c50+c100,8)+"  <-- TOTAL --> "+Str(i5+i10+i20+i50+i100,10)
   ?
   ? "Saldo Inicial...:",Str(xIni,10,2)
   ? "Ingresos........:",Str(xIng,10,2)
   ? "Ingresos Matilde:",Str(xIniMat,10,2)
   ? "Egresos.........:",Str(xEgr,10,2)
   ? "Saldo...........:",Str(xSaldo,10,2)
   ?
   ?
   ? nNegrita("SERIE NUMERO    IMPORTE       HOJA N§:"+Str(h,3))
   ?
   (tmp)->(dbGoTop())
   While (tmp)->(!Eof())
      if prow()>50
         h++
         ? "contin£a en hoja:",Str(h,3)
         ?
         ?
         ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
         ? "SELLO Y FIRMA DEL CAJERO"
         eject
         @ 0,1 Say "PLANILLA DESCRIPTIVA BONO CECOR     FECHA: "+dtoc(date())
         @ 1,1 Say "Cajero:"+n_WhoAmi()
         ?
         ? nNegrita("SERIE NUMERO    IMPORTE       HOJA N§:"+Str(h,3))
         ?
      endif
      ? nNegrita((tmp)->(serie+" "+Str(numero)+" "+Str(Importe)))
      (tmp)->(dbSkip())
   EndDo
   ?
   ? "ÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄÄ"
   ? "SELLO Y FIRMA DEL CAJERO"
   eject
   EndPrn()
endif
Restore Screen From Scr
Return
