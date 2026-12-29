program euler
	implicit real(a-h, l-z)
	pi = acos(-1.0)
	!considerei um incremento arbitrário
	dt = 0.010
	!começo com uma posição inicial
	theta_0 = pi/6
	!constantes nesse problema
	g = 9.8d0
	l = 9.8d0
	m = 1d0
	!omega que inicia a iteração
	w_old = 0d0
	!estabeleço um tempo total pra ser o critério de parada
	tempo = 100d0
	!minhas iterações são baseadas no intervalo detempo
	it = tempo/dt

	open(1, file='eulertheta-#11212171', action='write')
	open(2, file='eulerenergy-#11212171', action='write')
	open(3, file='eulercrotheta-#11212171', action='write')
	open(4, file='eulercroenergy-#11212171', action='write')

	!método de Euler
	do i = 1, it
		!definição do theta
		theta = theta_0 + w_old*dt
		!garanto que o theta percorre apenas um ciclo;
		!de forma que não haja sobreposição de posições		
		if (theta .GT. 2*pi) then
			theta = theta - 2*pi
		else if (theta .LT. -2*pi) then
			theta = theta + 2*pi
		end if
		!definição do omega e da energia
		w = w_old - (g/l)*theta_0*dt
		e = m*(l**2)*(0.5)*(w_old**2) + m*g*l*(1 - cos(theta_0))
		write(1,*) dt*i, theta
		write(2,*) dt*i, e
		!atualizando as variáveis 
		theta_0 = theta
		w_old = w
	end do

	!preciso redefinir minhas condições pois elas 
	!saem do primeiro loop com valor modificado	
	w_old = 0d0
	theta_0 = pi/6

	!método de Euler-Cromer
	do i = 1, it
		w = w_old - (g/l)*theta_0*dt
		!a definição do theta agora é com w atualizado
		theta = theta_0 + w*dt		
		if (theta .GT. 2*pi) then
			theta = theta - 2*pi
		else if (theta .LT. -2*pi) then
			theta = theta + 2*pi
		end if
		e = m*(l**2)*(0.5)*(w_old**2) + m*g*l*(1 - cos(theta_0))
		write(3,*) dt*i, theta
		write(4,*) dt*i, e
		theta_0 = theta
		w_old = w
	end do
	close(1)
	close(2)
	close(3)
	close(4)
end program euler
