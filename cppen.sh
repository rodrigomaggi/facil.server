if [ ! -f /mnt/pd/sistema/cheq_ter.dbf ]; then
   echo "1* no esta conectado el DISCO"
else
   ./copypen
   if [ $? -eq 0 ];then
      echo "todo ok"
   else
      echo "desconectando el disco"
      sudo umount /mnt/pd
      if [ ! -f /mnt/pd/sistema/cheq_ter.dbf ]; then
         echo "3* el disco ya esta desconectado. puede retirar"
      else
         echo "4* problema para desconectar... desconectar todos los programas"
         sudo fuser -km /mnt/pd
         sudo umount /mnt/pd
         if [ ! -f /mnt/pd/sistema/cheq_ter.dbf ]; then
            echo "5* el disco ya esta desconectado. puede retirar"
         else
            echo "6* sigue habiendo problemas para desconectar el disco, vuelva a intentar"
         fi
      fi
   fi    
fi
