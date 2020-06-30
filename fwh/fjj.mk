#BCC
VERSION=BCB.01
!ifndef CC_DIR
CC_DIR = $(MAKE_DIR)
!endif

!ifndef HB_DIR
HB_DIR = $(HARBOUR_DIR)
!endif
 
RECURSE= NO 
 
SHELL =
COMPRESS = YES
EXTERNALLIB = NO
XFWH = YES
FILESTOADD =  5
WARNINGLEVEL =  0
USERDEFINE = 
USERINCLUDE = 
USERLIBS =
EDITOR = notepad
GUI = NO
MT = NO
SRC02 = obj
PROJECT = prestamo.exe $(PR)
OBJFILES = $(SRC02)\prestamo.obj $(SRC02)\abm.obj $(SRC02)\abmprov.obj $(SRC02)\ac_jud.obj $(SRC02)\archivo.obj //
 $(SRC02)\boletin.obj $(SRC02)\browse.obj $(SRC02)\carga.obj $(SRC02)\cartas.obj $(SRC02)\cartsev.obj //
 $(SRC02)\cobrador.obj $(SRC02)\comercio.obj $(SRC02)\comi.obj $(SRC02)\compras.obj $(SRC02)\consulta.obj //
 $(SRC02)\cupones.obj $(SRC02)\debitos.obj $(SRC02)\exo.obj $(SRC02)\form.obj $(SRC02)\fp.obj //
 $(SRC02)\fuera.obj $(SRC02)\infoabog.obj $(SRC02)\informe2.obj $(SRC02)\informes.obj $(SRC02)\ivavta.obj //
 $(SRC02)\lista.obj $(SRC02)\listajud.obj $(SRC02)\lst.obj $(SRC02)\lvarios.obj $(SRC02)\menupri2.obj //
 $(SRC02)\menuprin.obj $(SRC02)\pagoscom.obj $(SRC02)\plazofij.obj $(SRC02)\prinliq.obj $(SRC02)\puntos.obj //
 $(SRC02)\rutinas.obj $(SRC02)\saldos.obj $(SRC02)\seven.obj $(SRC02)\soltarj.obj $(SRC02)\tmenuitm.obj //
 $(SRC02)\tpase.obj $(SRC02)\tpopup.obj $(SRC02)\ttopbar.obj $(SRC02)\tvarios.obj $(SRC02)\utils.obj //
 $(SRC02)\varios.obj $(SRC02)\variosaj.obj $(SRC02)\vtarj.obj $(OB)
PRGFILES = prestamo.prg abm.prg abmprov.prg ac_jud.prg archivo.prg //
 boletin.prg browse.prg carga.prg cartas.prg cartsev.prg //
 cobrador.prg comercio.prg comi.prg compras.prg consulta.prg //
 cupones.prg debitos.prg exo.prg form.prg fp.prg //
 fuera.prg infoabog.prg informe2.prg informes.prg ivavta.prg //
 lista.prg listajud.prg lst.prg lvarios.prg menupri2.prg //
 menuprin.prg pagoscom.prg plazofij.prg prinliq.prg puntos.prg //
 rutinas.prg saldos.prg seven.prg soltarj.prg tmenuitm.prg //
 tpase.prg tpopup.prg ttopbar.prg tvarios.prg utils.prg //
 varios.prg variosaj.prg vtarj.prg $(PS)
OBJCFILES = $(OBC)
CFILES = $(CF)
RESFILES =
RESDEPEN =
TOPMODULE = PRESTAMO.PRG
LIBFILES = lang.lib vm.lib rtl.lib rdd.lib macro.lib pp.lib dbfntx.lib dbfcdx.lib dbffpt.lib common.lib gtwin.lib codepage.lib ct.lib tip.lib pcrepos.lib hsx.lib hbsix.lib
EXTLIBFILES =
DEFFILE =
HARBOURFLAGS =  -w0
CFLAG1 =  -OS $(SHELL)  $(CFLAGS) -d -c -L$(HB_DIR)\lib
CFLAG2 =  -I$(HB_DIR)\include;$(CC_DIR)\include
RFLAGS =
LFLAGS = -L$(CC_DIR)\lib\obj;$(CC_DIR)\lib;$(HB_DIR)\lib -Gn -M -m -s -Tpe -x -ap
IFLAGS =
LINKER = ilink32

ALLOBJ = c0x32.obj $(OBJFILES) $(OBJCFILES)
ALLRES = $(RESDEPEN)
ALLLIB = $(USERLIBS) $(LIBFILES) import32.lib cw32.lib
.autodepend

#DEPENDS

#COMMANDS
.cpp.obj:
$(CC_DIR)\BIN\bcc32 $(CFLAG1) $(CFLAG2) -o$* $**

.c.obj:
$(CC_DIR)\BIN\bcc32 -I$(HB_DIR)\include $(CFLAG1) $(CFLAG2) -o$* $**

.prg.obj:
$(HB_DIR)\bin\harbour -D__EXPORT__ -n -go -I$(HB_DIR)\include $(HARBOURFLAGS) -o$* $**

.rc.res:
$(CC_DIR)\BIN\brcc32 $(RFLAGS) $<

#BUILD

$(PROJECT): $(CFILES) $(OBJFILES) $(RESDEPEN) $(DEFFILE)
    $(CC_DIR)\BIN\$(LINKER) @&&!
    $(LFLAGS) +
    $(ALLOBJ), +
    $(PROJECT),, +
    $(ALLLIB), +
    $(DEFFILE), +
    $(ALLRES)
!
