procedure main()
//ejecutar como root
//ejecutar lsof +D /mnt/pd para ver que aplicaciones abren los archivos
while .t.
   cls
   ? "espere un momento"
   run('/usr/sbin/lsof +D /mnt/pd > /tmp/pd')
   cls
   ? "espere un momento"

   fh:= 0
   while fh==0
      fh:= fopen('/tmp/pd')
   enddo
   fl:= FSeek(fh,0,2)
   FSeek(fh,0,0)
   buff:= Space(fl)
   FRead(fh,@buff,fl)
   FClose(fh)
   aCmd:= {}
   aProcesos:= {}
   cls
   while len(buff)>0
      xpos:= at(chr(10),buff)
      if xpos>0
         xreng:= left(buff,xpos-1)
         buff:= substr(buff,xpos+1)
      else
         xreng:= buff
         buff:= ""
      endif
      pid:= val(substr(xreng,10,5))
      if pid>0
         cmd:= left(xreng,9)
         aAdd(aProcesos,pid)
         aAdd(aCmd,cmd)
      endif
   enddo
   if len(aCmd)==0
      exit
   endif
   for i:= 1 to len(aCmd)
      ? aCmd[I],aProcesos[i]
      inkey(1)
      __run('kill -s HUP '+str(aProcesos[i]))
   endfor
enddo
__run('umount /mnt/pd')
cls
? "listo..."
inkey(10)
return