program amortecido
	implicit real*8(a-h, l-z)
	!vou utilizar a função para a integração numérica
	f(th, th_0) = 1/sqrt(cos(th) - cos(th_0))
	pi = acos(-1.0)
	theta_0 = pi/6.0
	!epsilon que separa as singularidades dos extremos
	eps = 1e-3
	!espaço analisado, tamanho arbitrário
	j_int = 2**10
	!extremos superior e inferior
	vmax = theta_0 - eps 
	vmin = -theta_0 + eps
	!tamanho dos intervalos
	h = (vmax - vmin)/j_int
	!vai conter o valor numérico da integral
	soma_s = 0d0
	!constantes nesse problema
	f_0 = 0d0
	g = 9.8d0
	l = 9.8d0
	dt = 0.010
	!gamma de resistividade
	ar = 0.0
	itempo = 1500
	w_old = 0

	!indicador de raizes
	r = 0
	!indicador do eixo x pra buscar as raizes
	t0 = 0d0

	open(10, file ='thetaB-#11212171')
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
		!verifica se a raiz está dentro do intervalo dos thetas
        	if (theta_0*theta .LT. 0) then
			!se estiver, o periodo  é 2x a diferença entre os tempos de cada um 
			t0 = 2*(i*dt - r)
			!essa variável atualiza o intervalo que estou analisando
			r = i*dt
		end if			
		theta_0 = theta
		w_old = w
	end do

	!agora, vou fazer a integração numérica da fórmula do período
	
	!preciso redefinir já que ele sai do loop alterado
	theta_0 = pi/6.0

	!regra de simpson
	do k = 1, j_int - 1, 2
		xi = vmin + k*h
		soma_s = soma_s + (h/3)*(f(xi - h, theta_0) + 4*f(xi, theta_0) + f(xi + h, theta_0))
	end do
	
	!relações dadas no pdf
	a = sqrt(2*l/g)*(1/sqrt(sin(theta_0)))*(sqrt(eps)*2)
	areasimp = (sqrt(2*l/g)*soma_s) + 2*a

	!fórmula analítica de T para thetas pequenos 
	t = 2*pi*sqrt(l/g)*(1 + (theta_0**2/16))
	
	write(10,*) 'Valor integral:', areasimp	
	write(10,*) 'Valor pelos dados:', t0
	write(10,*) 'Valor fórmula dada:', t
end program amortecido
