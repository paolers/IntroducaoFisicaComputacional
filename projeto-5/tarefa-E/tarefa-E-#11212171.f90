program fractais
implicit real(a-g, l-z)
	character(50) filename
	dimension forca(2)
	dimension vetor_theta(3)
	pi = acos(-1.0)
	!vetor com meus valores de força externa
	forca = (/0.50, 1.20/)
	!vetor com diferentes thetas
	vetor_theta = (/0.201, 0.200, 0.199/)
	omega = 2.0/3d0
	dt = 0.030
	g = 9.8d0
	l = 9.8d0
	ar = 0.5d0
	itempo = 5e4

	do j = 1, 3
		do k = 1, 2
			f_0 = forca(k)
			theta_0 = vetor_theta(j)
			!preciso redefinir a cada vez que sai de um loop
			w_old = 0.0
			!fator inteiro pra condição da secção de poincare
			ip = 1
			write(filename, '(A12, A6, f6.2, f6.3, A13)') 'thetavsw', 'forca=', f_0, theta_0, 't_vs_temp.dat'
               	 	open(1, file=filename, action='write')
			do i = 1, itempo
				!tempo correspondente à iteração
				t = dt*i
				w = w_old - (g/l)*sin(theta_0)*dt - ar*w_old*dt + f_0*sin(omega*t)*dt
				theta = theta_0 + w*dt
				!condição que evita sobreposição de posições
				if (theta .GT. 2*pi) then
					theta = theta - 2*pi
				else if (theta .LT. -2*pi) then
					theta = theta + 2*pi
				end if
				!condição secção de poincare
				if (abs(t - ((ip*pi)/omega)) .LT. dt/2.0) then
					write(1,*) theta_0, w_old
					ip = ip + 1
				end if
				theta_0 = theta
				w_old = w
			end do
			close(1)
		end do
	end do
end program fractais
