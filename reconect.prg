procedure main(ip)
   __run('ping '+ip+' -c 3 > test')
   buf:= memoread('test')
   if "100% packet loss"$buf
      __run('/etc/init.d/network restart')
   endif
   return