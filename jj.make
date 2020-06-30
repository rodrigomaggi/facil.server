#GCC
!ifndef CC_DIR
CC_DIR = $(MAKE_DIR)
!endif

!ifndef HB_DIR
HB_DIR = $(HARBOUR_DIR)
!endif
 
RECURSE= NO 
 
SHELL = 
COMPRESS = NO
EXTERNALLIB = NO
XFWH = NO
FILESTOADD =  5
WARNINGLEVEL =  0
USERDEFINE = 
USERINCLUDE = 
USERLIBS = 
EDITOR = mcedit
GUI = NO
MT = NO
OBJ = obj 
PROJECT = prestamo $(PR) 
OBJFILES = $(OBJ)/prestamo.o $(OBJ)/abm.o $(OBJ)/abmprov.o $(OBJ)/ac_jud.o $(OBJ)/archivo.o //
 $(OBJ)/boletin.o $(OBJ)/browse.o $(OBJ)/carga.o $(OBJ)/cartas.o $(OBJ)/cartsev.o //
 $(OBJ)/cobrador.o $(OBJ)/comercio.o $(OBJ)/comi.o $(OBJ)/compras.o $(OBJ)/consulta.o //
 $(OBJ)/cupones.o $(OBJ)/debitos.o $(OBJ)/exo.o $(OBJ)/form.o $(OBJ)/fp.o //
 $(OBJ)/fuera.o $(OBJ)/infoabog.o $(OBJ)/informe2.o $(OBJ)/informes.o $(OBJ)/ivavta.o //
 $(OBJ)/lista.o $(OBJ)/listajud.o $(OBJ)/lst.o $(OBJ)/lvarios.o $(OBJ)/menupri2.o //
 $(OBJ)/menuprin.o $(OBJ)/pagoscom.o $(OBJ)/plazofij.o $(OBJ)/prinliq.o $(OBJ)/puntos.o //
 $(OBJ)/rutinas.o $(OBJ)/saldos.o $(OBJ)/seven.o $(OBJ)/soltarj.o $(OBJ)/tmenuitm.o //
 $(OBJ)/tpase.o $(OBJ)/tpopup.o $(OBJ)/ttopbar.o $(OBJ)/tvarios.o $(OBJ)/utils.o //
 $(OBJ)/varios.o $(OBJ)/variosaj.o $(OBJ)/vtarj.o $(OBJ)/premios.o $(OBJ)/iseven.o $(OBJ)/epr.o $(OB) 
PRGFILES = prestamo.prg abm.prg abmprov.prg ac_jud.prg archivo.prg //
 boletin.prg browse.prg carga.prg cartas.prg cartsev.prg //
 cobrador.prg comercio.prg comi.prg compras.prg consulta.prg //
 cupones.prg debitos.prg exo.prg form.prg fp.prg //
 fuera.prg infoabog.prg informe2.prg informes.prg ivavta.prg //
 lista.prg listajud.prg lst.prg lvarios.prg menupri2.prg //
 menuprin.prg pagoscom.prg plazofij.prg prinliq.prg puntos.prg //
 rutinas.prg saldos.prg seven.prg soltarj.prg tmenuitm.prg //
 tpase.prg tpopup.prg ttopbar.prg tvarios.prg utils.prg //
 varios.prg variosaj.prg vtarj.prg premios.prg iseven.prg epr.prg $(PS) 
OBJCFILES = $(OBC) 
CFILES = $(CF)
RESFILES = 
RESDEPEN = 
TOPMODULE = prestamo.prg
LIBFILES = 
EXTLIBFILES =
DEFFILE = 
HARBOURFLAGS =  -w0
CFLAG1 = $(SHELL) -I/usr/include/xharbour -c -Wall 
CFLAG2 = -L$(HB_LIB_INSTALL)
RFLAGS = 
LFLAGS = -Wl,--noinhibit-exec -static -gtcrs -mt
IFLAGS = 
LINKER = xhblnk
 
ALLOBJ = $(OBJFILES)  $(OBJCFILES)
ALLRES = $(RESDEPEN) 
ALLLIB = $(USERLIBS) $(LIBFILES) 
.autodepend
 
#DEPENDS
 
#COMMANDS
.cpp.o:
gcc $(CFLAG1) $(CFLAG2) -o$* $**
 
.c.o:
gcc -I/usr/include/xharbour $(CFLAG1) $(CFLAG2) -I. -g -o$* $**
 
.prg.o:
harbour -D__EXPORT__  -n  -go -I/usr/include/xharbour $(HARBOURFLAGS) -I.  -o$* $**
 
#BUILD
 
$(PROJECT): $(CFILES) $(OBJFILES) $(RESDEPEN) $(DEFFILE)
    $(LINKER) @&&!
    $(PROJECT) 
    $(ALLOBJ)  
    $(LFLAGS)  
    $(ALLLIB)  
!
