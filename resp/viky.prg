#include "error.ch"
#INCLUDE "INKEY.CH"
#INCLUDE "PRINT.CH"
#include "button.ch"   // Menu definitions

Carred(.f.)

aEstCiv:= {;
"           ",;
"Soltero    ",;
"Casado     ",;
"Divorciado ",;
"Separado   ",;
"Viudo      ",;
"Concubinato";
}

pLaser:= "\\SERVER\LASER\"+upper(alltrim(netname()))+".PRN"
prnDef(pLaser)

startprn(,1)

select mc2
while !Eof()
   if prow()>55
      eject
   endif
   mae_Cli->(dbSeek(mc2->codsolic,.f.))
   ? "컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴컴�"
   SetComp(.t.)
   ? mc2->codsolic,mae_cli->nombre,"Tel: "+mae_cli->telefono,"Fec.Nac:",mae_cli->fecnac,"Est.Civ.:",aEstCiv[mae_cli->estciv+1]
   ? "Domicilio: "+AllTrim(mae_cli->domicilio),AllTrim(barrios->(cmpReturn(mae_cli->barrio,{|| descrip },1,.f.))),AllTrim(mae_cli->localidad)+" C.P.: "+str(mae_cli->codpost,5)
   empresas->(cmpReturn(mae_cli->emprecod,,1,.f.))
   ? "Empresa: ",empresas->nombre,"Tel: "+empresas->telefono
   ? "Domicilio: "+AllTrim(empresas->domicilio),AllTrim(barrios->(cmpReturn(empresas->barrio,{|| descrip },1,.f.))),AllTrim(empresas->localidad)+" C.P.: "+str(empresas->codpost,5)
   ? "Leg: "+str(mc2->legajo)+" Ing.: "+dtoc(mc2->FecIng),"Sec: "+mc2->Seccion+" Car: "+mc2->Cargo,"Tur: "+mc2->Turno+" CUIT: "+mc2->NJub,"Remu.: "+str(mc2->sueldo,10,2)
   SetComp(.f.)
   dbSkip()
enddo

eject
endprn()

