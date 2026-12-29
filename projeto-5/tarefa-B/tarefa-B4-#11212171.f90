program tarefab4
	implicit real(a-h, l-z)
	character(50) filename
	dimension forca(3)
	pi = acos(-1.0)
	!vetor com meus valores de força externa
	forca = (/0.0, 0.50, 1.20/)
	!incremento de tempo
	dt = 0.030
	omega = 2/3.0
	g = 9.8d0
	l = 9.8d0
	!gamma de resistividade
	ar = 0.50
	!estabeleço um tempo total pra ser o critério de parada
	itempo = 2500

	!dessa vez, eu preciso deixar w_old e theta_0 dentro
	!do loop de fora pra que quando o índice mude os valores
	!não estejam modificados por conta do índice anterior

	do k = 1, 3
		f_0 = forca(k)
		w_old = 0.0
		theta_0 = pi/6.0
		write(filename, '(A12, f6.2, A13)') 'thetavstempo', f_0, 't_vs_temp.dat'
                open(1, file=filename, action='write')

		write(filename, '(A8, f6.2, A13)') 'wvstempo', f_0, 'w_vs_temp.dat'
                open(2, file=filename, action='write')

		do i = 1, itempo
			!tempo correspondente à iteração
			t = dt*i
			w = w_old - (g/l)*sin(theta_0)*dt - ar*w_old*dt + f_0*sin(omega*t)*dt
			theta = theta_0 + w*dt
			!garanto que o theta percorre apenas um ciclo		
			if (theta .GT. 2*pi) then
				theta = theta - 2*pi
			else if (theta .LT. -2*pi) then
				theta = theta + 2*pi
			end if
			write(1,*) t, theta
			write(2,*) t, w_old
			theta_0 = theta
			w_old = w
		end do
		close(1)
		close(2)
	end do
end program tarefab4
