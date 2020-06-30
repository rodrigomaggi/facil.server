#BCC
VERSION=BCB.01
!ifndef BCB
BCB = $(MAKEDIR)
!endif

!ifndef BHC
BHC = $(HMAKEDIR)
!endif
 
RECURSE= NO 
 
COMPRESS = NO
EXTERNALLIB = NO
XFWH = NO
FILESTOADD =  5
WARNINGLEVEL =  0
USERDEFINE = 
USERINCLUDE = 
GUI = NO
MT = NO
OBJ = obj 
PROJECT = conta $(PR)
lstlibro
asien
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
CFLAG1 = -I/usr/include/xharbour -c -Wall
CFLAG2 = -L$(HB_LIB_INSTALL)
RFLAGS =
LFLAGS =-static -gtcrs
IFLAGS =
LINKER = xhblnk

ALLOBJ = $(OBJFILES)  $(OBJCFILES)
ALLRES = $(RESDEPEN)
ALLLIB = $(LIBFILES)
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
