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
PROJECT = lpab $(PR)
OBJFILES = $(OBJ)/lpab.o $(OBJ)/lbvarios.o  $(OBJ)/limcre.o $(OBJ)/getprn.o $(OBJ)/consulta.o $(OBJ)/ac_jud.o $(OBJ)/utils.o $(OBJ)/fuera.o $(OBJ)/rutinas.o $(OBJ)/form.o $(OBJ)/iseven.o $(OB)
PRGFILES = lpab.prg lbvarios.prg limcre.prg getprn.prg consulta.prg ac_jud.prg utils.prg fuera.prg rutinas.prg form.prg iseven.prg $(PS)
OBJCFILES = $(OBC)
CFILES = $(CF)
RESFILES =
RESDEPEN =
TOPMODULE = lpab.prg
LIBFILES = 
EXTLIBFILES =
DEFFILE = 
HARBOURFLAGS =  -w0
CFLAG1 = $(SHELL) -I/usr/include/xharbour -c -Wall 
CFLAG2 = -L$(HB_LIB_INSTALL)
RFLAGS = 
LFLAGS = -Wl,--noinhibit-exec -static -gtcgi -mt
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
