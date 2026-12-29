program subpe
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
    !quando a bola perde 0.3 de sua energia
    dxy = 0.3

    do i = 1, 3
        ang = alpha(i)*pi/180
	!constante nesse caso
        vx_0 = v_0*cos(ang)
        vy_0 = v_0*sin(ang)

        write(filename, '(A6, A4, f6.4, A10)') 'xtempo', 'alp=', ang, 't_vs_x.dat'
	open(41, file=filename, action='write')

	write(filename, '(A6, A4, f6.4, A10)') 'ytempo', 'alp=', ang,'t_vs_y.dat'	
	open(42, file=filename, action='write')
		
        write(filename, '(A3, A4, f6.4, A10)') 'x_y', 'alp=', ang, 'x_vs_y.dat'
        open(43, file=filename, action='write')
         
        !em t = 0
	posx = x_0
	posy = y_0
	vx = vx_0
	vy = vy_0
	tempo = t_0

        write(41,*) tempo, posx
        write(42,*) tempo, posy
        write(43, *) posx, posy

	!repete enquanto ele não chega no chão pela primeira vez
        do while (posy .GT. 0)           
	    vy = vy + eps*a_0
	    posy = posy + eps*vy
            posx = posx + eps*vx
	    tempo = tempo + eps            
            write(41,*) tempo, posx
            write(42,*) tempo, posy
            write(43,*) posx, posy
        end do

        !quando y=0 a bola começa a quicar, ou seja,
	!o movimento oblíquo "reinicia", agora com direção contrária
        posy = 0
	!preciso inverter o sinal pra ele subir
	vy = -vy
	!as velocidades perdem uma fração
        vy = vy - vy*dxy
	vx = vx - vx*dxy

	!loop que repete enquanto a velocidade em x não está próxima de 0
        do while (abs(vx) .GT. 0.001)
            vy = vy + eps*a_0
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
            write(41,*) tempo, posx
            write(42,*) tempo, posy
            write(43, *) posx, posy
        end do        
    end do
end program subpe
