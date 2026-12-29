program tarefac
	implicit real*8(a-h, l-z)
	character(50) filename
	dimension forca(2)
	pi = acos(-1.0)
	!vetor com meus valores de força externa
	forca = (/0.50, 1.20/)
	!incremento de tempo
	dt = 0.030
	omega = 2/3.0
	g = 9.8d0
	l = 9.8d0
	!gamma de resistividade
	ar = 0.50

	!estabeleço um tempo total pra ser o critério de parada
	itempo = 3000

	!dessa vez, eu preciso deixar w_old e theta_0 dentro
	!do loop de fora pra que quando o índice mude os valores
	!não estejam modificados por conta do índice anterior

	do k = 1, 2
		f_0 = forca(k)
		!criei uma variável pra cada angulo
		wold_1 = 0.0
		wold_2 = 0.0
		!meus angulos iniciais
		theta_1 = 0.212d0
		theta_2 = 0.211d0

		write(filename, '(A13, f6.2, A15)') 'dthetamonolog', f_0, 't_vs_dtheta.dat'
                open(10, file=filename, action='write')

		write(filename, '(A6, f6.2, A15)') 'dtheta', f_0, 't_vs_dtheta.dat'
                open(20, file=filename, action='write')

		do i = 1, itempo
			!tempo correspondente à iteração
			t = dt*i
			!modificações no primeiro
			w_1 = wold_1 - (g/l)*sin(theta_1)*dt - ar*wold_1*dt + f_0*sin(omega*t)*dt
			ang_1 = theta_1 + w_1*dt
			!modificações no segundo
			w_2 = wold_2 - (g/l)*sin(theta_2)*dt - ar*wold_2*dt + f_0*sin(omega*t)*dt
			ang_2 = theta_2 + w_2*dt
			!garanto que os thetas percorre apenas um ciclo		
			if (ang_1 .GT. 2*pi) then
				ang_1 = ang_1 - 2*pi
			else if (ang_1 .LT. -2*pi) then
				ang_1 = ang_1 + 2*pi
			else if (ang_2 .GT. 2*pi) then
				ang_2 = ang_2 - 2*pi
			else if (ang_2 .LT. -2*pi) then
				ang_2 = ang_2 + 2*pi
			end if
			!printo com o log no eixo y para escala semi-logaritmica
			write(10,*) t, log(abs(theta_1 - theta_2))
			write(20,*) t, abs(theta_1 - theta_2) 
			theta_1 = ang_1
			theta_2 = ang_2
			wold_1 = w_1
			wold_2 = w_2
		end do
		close(10)
		close(20)
	end do
end program tarefac
