program subpf
    implicit real (a-h,o-z)
    dimension alpha(3)
    character (30) filename
    pi = acos(-1.0)
    alpha = (/45.0, 0.0, -45.0/)
    
    v_0 = 10.0
    y_0 = 100.0
    t_0 = 0.0
    x_0 = 0.0
    eps = 0.01
    a_0 = -10.0
    gam = 0.1
    !quando a bola perde 0.3 de sua energia
    dxy = 0.3

    do i = 1, 3
        ang = alpha(i)*pi/180
	!constante nesse caso
        vx_0 = v_0*cos(ang)
        vy_0 = v_0*sin(ang)

	write(filename, '(A6, A4, f6.4, A10)') 'ytempo', 'alp=', ang,'t_vs_y.dat'	
	open(11, file=filename, action='write')
		
        write(filename, '(A3, A4, f6.4, A10)') 'x_y', 'alp=', ang, 'x_vs_y.dat'
        open(13, file=filename, action='write')
         
        !em t = 0
	posx = x_0
	posy = y_0
	vx = vx_0
	vy = vy_0
	tempo = t_0

        write(11,*) tempo, posy
        write(13, *) posx, posy

	!repete enquanto ele não chega no chão pela primeira vez
	!dessa vez defino as acelerações
        do while (posy .GT. 0) 
	    ay = a_0 - gam*vy
	    ax = -gam*vx          
	    vy = vy + eps*ay
	    posy = posy + eps*vy
	    vx = vx + eps*ax
            posx = posx + eps*vx
	    tempo = tempo + eps            
            write(11,*) tempo, posy
            write(13,*) posx, posy
        end do

        posy = 0
	!preciso inverter o sinal pra ele subir
	vy = -vy
        vy = vy - vy*dxy
	vx = vx - vx*dxy

	!loop que repete enquanto a velocidade em x não está próxima de 0
        do while (abs(vx) .GT. 0.001)
	    ay = a_0 - gam*vy
	    ax = -gam*vx   
            vy = vy + eps*ay
	    vx = vx + eps*ax
            tempo = tempo + eps
            posx = posx + eps*vx
            posy = posy + eps*vy
	    !a cada vez que bater no chão, redefino novamente
            if (posy .LT. 0.01) then                
                posy = 0
		vy = -vy
                vy = vy - vy*dxy
                vx = vx - vx*dxy
            end if         
            write(11,*) tempo, posy
            write(13, *) posx, posy
        end do        
    end do
end program subpf
