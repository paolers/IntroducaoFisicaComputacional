program jupiter
	implicit real*8(a-h, o-z)
	pi = acos(-1.0)
    	GM_s = 4*(pi**2)
	!constante gravit. terra
	!ela provém do fato de que massa terra = 10^-5 * massa sol / 3
    	GM_t = 3*GM_s*(1e-6) 
	!constante gravit. jupiter
	!sabemos que massa sol = 10^3 * massa jup
    	GM_j = GM_s*(1e-3)
	!tempo pra controlar minha simulação
	t_total = 100
	dt = 0.001d0
	!raio de júpiter
	rj = 5.2d0

        open(10, file='terra-tarefa-b1-#11212171.dat',action='write')
        open(30, file='jupiter-tarefa-b1-#11212171.dat', action='write')   	
	!posição e velocidade da terra, mesmos que em A1
    	v0_ter = 2*pi
    	yi_ter = 0d0
   	xi_ter = 1d0
	write(10, *) xi_ter, yi_ter

	!primeiro passo feito com euler
	yold_ter = yi_ter + v0_ter*dt
        xold_ter = xi_ter 
	write(10, *) xold_ter, yold_ter
	
	!posição e velocidade de júpiter
    	yi_jup = 0d0
	!posição inicial em x é o raio
    	xi_jup = rj
    	v0_jup = 2*pi/sqrt(rj) 
	write(30, *) xi_jup, yi_jup

	!primeiro passo feito com euler
	yold_jup = yi_jup + v0_jup*dt
	xold_jup = xi_jup
	write(30, *) xold_jup, yold_jup

	!variável que simula a passagem de tempo
	tempo = 2*dt

    	!loop que dá inicio ao método de verlet a partir do passo 3
	!primeiramente é feita a simulação da terra, e em seguida júpiter
	do while (tempo .LE. t_total)
		!órbita da terra ao redor do sol
		!coloquei separadamente pra expressão da aceleração não ficar enorme e confusa
        	posterra_sol = sqrt(xold_ter**2 + yold_ter**2)
		!distãncia da terra em relação á jupiter
        	posterra_jup = sqrt((xold_ter - xold_jup)**2 + (yold_ter - yold_jup)**2)

        	!componentes da aceleração da terra
		!agora sofrerá efeito da atração gravit. do sol e de jupiter
        	ax_ter = - (GM_s*xold_ter)/(posterra_sol**3) - GM_j*(xold_ter - xold_jup)/(posterra_jup**3)
        	ay_ter = - (GM_s*yold_ter)/(posterra_sol**3) - GM_j*(yold_ter - yold_jup)/(posterra_jup**3)

        	!coordenadas da terra pelo método de verlet
        	y_ter = 2*yold_ter - yi_ter + ay_ter*(dt**2)
        	x_ter = 2*xold_ter - xi_ter + ax_ter*(dt**2)
        	write(10,*) x_ter, y_ter
	
        	!atualizando variáveis da terra
        	yi_ter = yold_ter
        	yold_ter = y_ter
        	xi_ter = xold_ter
        	xold_ter = x_ter

		!posição júpiter em relação ao sol
        	posjup_sol = sqrt(xold_jup**2 + yold_jup**2)
        	!componentes da aceleração de júpiter
		!são afetadas pela força gravitacional do sol e da terra
        	ax_jup = - (GM_s*xold_jup)/(posjup_sol**3) - GM_t*(xold_jup - xold_ter)/(posterra_jup**3)
        	ay_jup = - (GM_s*yold_jup)/(posjup_sol**3) - GM_t*(yold_jup - yold_ter)/(posterra_jup**3)

        	!coordenadas de jupiter pelo método de verlet
        	y_jup = 2*yold_jup - yi_jup + ay_jup*(dt**2)
        	x_jup = 2*xold_jup - xi_jup + ax_jup*(dt**2)
		write(30, *) x_jup, y_jup

        	!atualizando variáveis de jupiter
        	yi_jup = yold_jup
        	yold_jup = y_jup
        	xi_jup = xold_jup
        	xold_jup = x_jup
	
        	!o intervalo dt é contabilizado
        	tempo = tempo +dt
    	end do
    	close(10)
end program jupiter
