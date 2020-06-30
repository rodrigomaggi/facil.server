
pb := pushbutton(5,5,"Hola")
pb:fblock:= {|| qout(time())}
pb:display()

inkey(0)

