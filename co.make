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
PROJECT = conta $(PR)
OBJFILES = $(OBJ)/conta.o $(OBJ)/plan.o $(OBJ)/lstlibro.o $(OBJ)/asien.o $(OBJ)/getprn.o $(OBJ)/browse.o $(OBJ)/fuera.o $(OBJ)/rutinas.o $(OBJ)/form.o $(OB)
PRGFILES = conta.prg plan.prg lstlibro.prg asien.prg getprn.prg browse.prg fuera.prg rutinas.prg form.prg  $(PS)
OBJCFILES = $(OBC)
CFILES = $(CF)
RESFILES =
RESDEPEN =
TOPMODULE = conta.prg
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
