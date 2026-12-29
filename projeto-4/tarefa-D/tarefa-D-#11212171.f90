program subpd
    implicit real (a-h,o-z)
    dimension alpha(3) 
    character(30) filename
    pi = acos(-1.0)
    alpha = (/45.0, 0.0, -45.0/)

    y_0 = 100.0
    a_0 = -10.0
    t_0 = 0.0
    x_0 = 0.0
    !gamma do ar
    g = 0.1
    v_0 = 10.0
    eps = 0.01

    do i = 1, 3
        ang = alpha(i)*pi/180
        vx_0 = v_0*cos(ang)
        vy_0 = v_0*sin(ang)

	write(filename, '(A7, A4, f6.4, A10)') 'xtempo', 'alp=', ang, 't_vs_x.dat'
	open(11, file=filename, action='write')

	write(filename, '(A7, A4, f6.4, A10)') 'ytempo', 'alp=', ang,'t_vs_y.dat'	
	open(12, file=filename, action='write')
		
	write(filename, '(A6, A4, f6.4, A10)') 'xpory', 'alp=', ang, 'x_vs_y.dat'
 	open(13, file=filename, action='write')
	
        !em t = 0
	posx = x_0
	posy = y_0
	tempo = t_0
	vx = vx_0
	vy = vy_0

	write(11,*) tempo, posx
	write(12,*) tempo, posy
	write(13,*) posx, posy

	!em t = 0 + eps
	tempo = tempo + eps
	vx = vx_0
	vy = vy_0 + (eps/2)*a_0
	posx = x_0 + vx*eps
	posy = y_0 + vy_0*eps

	write(11,*) tempo, posx
	write(12,*) tempo, posy
	write(13,*) posx, posy

        !loop até chegar no chão
        do while (posy .GE. 0)       	 
	    ay = a_0 + g*vy 
	    vy = vy + eps*ay
            posy  = posy + vy*eps
	    ax = -g*vx
            vx = vx + eps*ax	   
            posx  = posx + vx*eps
            tempo = tempo + eps
            write(11,*) tempo, posx
            write(12,*) tempo, posy
            write(13,*) posx, posy
        end do
	close(11)
	close(12)
	close(13)
    end do
end program subpd
