program orbita
	implicit real*8(a-h, o-z)
	character(30) filename
	!vetor que contém os raios das órbitas
	dimension r(9)
	pi = acos(-1.0)
	r = (/0.39, 0.72, 1.00, 1.52, 5.20, 9.24, 19.19, 30.06, 39.53/)
	dt = 0.001
	!tempo pra controlar minha simulação
	itempo = 5e7
	!constante gravitacional
	GM_s = 4*(pi**2)
	
	open(2, file='periodos')
	open(3, file='kepler')

	do j = 1, 9
		 !arquivos para graficar a órbita de cada planeta
		 write(filename, '(A8, I0, A10)') 'planeta=', j, 'orbita.dat'
		 open(1, file=filename, action='write')
		
		!posição y inicial
		y_i = 0d0

		!velocidade que garante órbitas circulares
		v_0 = (2.0*pi)/sqrt(r)

		!o primeiro passo é feito a partir do método de euler
		y_old = y_i + v_0*dt

		!a posição inicial x é o raio da órbita
		x_i = r(j)

		!o primeiro passo mantém x constante, de acordo
		!com o vetor aceleração perpendicular ao movimento
		x_old = x_i 

		write(1,*) x_i, y_i
		write(1,*) x_old, y_old
		periodo = 2*dt

		!loop que dá inicio ao método de verlet a partir do passo 3
		do i = 3, itempo
			!definições da aceleração
			ay = - (GM_s*y_old)/(sqrt(x_old**2 + y_old**2)**3)
			ax = - (GM_s*x_old)/(sqrt(x_old**2 + y_old**2)**3)
			!método de verlet
			y = 2*y_old - y_i + ay*(dt**2)
			x = 2*x_old - x_i + ax*(dt**2)
			write(1,*) x, y
			!atualizando as variáveis
			y_i = y_old
			y_old = y
			x_i = x_old
			x_old = x
			periodo = periodo + dt

			!garanto que ele da apenas uma volta
			!analisando a mudança de sinal do y
			if ((y_old .GT. 0) .and. (y_i .LT. 0)) then
				exit
			end if
		end do
		close(1)
		write(2,*) periodo
		!terceira lei de kepler
		write(3, *) (periodo**2)/(r(j)**3)
	end do
	close(2)
end program orbita
