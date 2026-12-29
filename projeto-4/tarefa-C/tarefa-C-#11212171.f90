program subpc
	implicit real*8(a-h,o-z)
	character(30) filename
	!vetor que vai conter os angulos
	dimension alpha(3)
	pi = acos(-1.0)
	alpha = (/45.0, 0.0, -45.0/)
	x_0 = 0.0
	y_0 = 100.0
	v_0 = 10.0
	a = -10.0
	!escolhi um incremento de tempo arbitrário
	eps = 0.010
	t_0 = 0.0
	

	do i = 1, 3
		ang = alpha(i)*pi/180
		!lembrando que vx_0 é a mesma em todo o problema
		vx_0 = v_0*cos(ang)
		vy_0 = v_0*sin(ang)

		write(filename, '(A6, A4, f6.4, A10)') 'xtempo', 'alp=', ang, 't_vs_x.dat'
		open(5, file=filename, action='write')

		write(filename, '(A6, A4, f6.4, A10)') 'ytempo', 'alp=', ang,'t_vs_y.dat'	
	       	open(6, file=filename, action='write')
		
		write(filename, '(A5, A4, f6.4, A10)') 'xpory', 'alp=', ang, 'x_vs_v.dat'
 		open(7, file=filename, action='write')

		!em t = 0
		posx = x_0
		posy = y_0
		tempo = t_0
		vx = vx_0
		vy = vy_0

		write(5,*) tempo, posx
		write(6,*) tempo, posy
		write(7,*) posx, posy

		!em t = 0 + eps
		tempo = tempo + eps
		vx = vx_0
		vy = vy_0 + (eps/2)*a
		posx = x_0 + vx*eps
		posy = y_0 + vy_0*eps

		write(5,*) tempo, posx
		write(6,*) tempo, posy
		write(7,*) posx, posy
		
		!agora o loop pro resto do movimento
		do while (posy .GT. 0)
			tempo = tempo + eps
			vx = vx_0
			vy = vy + eps*a
			posx = posx + vx*eps
			posy = posy + vy*eps

			if (posy .GT. 0) then
				write(5,*) tempo, posx
				write(6,*) tempo, posy
				write(7,*) posx, posy

			end if
		end do
		close(5)
		close(6)
		close(7)
	end do
end program subpc
