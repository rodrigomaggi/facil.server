@echo off
%HB_PATH%\bin\harbour %1 -n -q0 -gc -w -i%HB_PATH%\include -i%XHGTK_PATH%\include
pause
%MINGW_PATH%\bin\gcc %1.c -o%1.exe %CFLAGS% -mms-bitfields -mwindows -Wall -I%HB_INC_INSTALL% -I%XHGTK_PATH%\include -L%HB_LIB_INSTALL% -L%GTK_LIB% -ldebug -lxhgtk -lvm -lrtl -lgtwin -llang -lrdd -lrtl -lvm -lmacro -lpp -ldbfdbt -ldbfntx -ldbfcdx -lcommon -lcodepage -lgtwin -lgtstd -lgtnul -lgtwin -lgtk-win32-2.0 -lgdk-win32-2.0 -lgthread-2.0 -lgdi32 -lole32 -luuid -latk-1.0 -lgdk_pixbuf-2.0 -lpangowin32-1.0 -lgdi32 -lpango-1.0 -lgobject-2.0 -lgmodule-2.0 -lglib-2.0 -lintl -liconv -lmpr -lcomdlg32 -lshell32 -luser32 -lwinmm -ladvapi32 -lwinspool -loleaut32
pause
del %1.c
%1.exe
