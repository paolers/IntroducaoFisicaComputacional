program integral
	implicit real*8 (a-h, o-z)
	dimension N(11)
	f(x) = exp(x/2)*cos(pi*x)
	fint(x) = (exp(x/2)/(pi**2 + 1.d0/4))*(pi*sin(pi*x) + cos(pi*x)/2)
		
	a = 0d0             
	b = 1d0 
	pi = acos(-1d0)
	N = (/4, 8, 16, 32, 64, 128, 256, 512, 1024, 2048, 4096/)
	valor = fint(b) - fint(a)

	open(2,file='saida-B-#11212171')
	do i = 1, 11
		!variáveis que vão armazenar o valor da integral	
		soma_t = 0d0
		soma_s = 0d0
		soma_b = 0d0
		!tamanho das repartições, é a mesma pros 3
		h = (b - a)/N(i) 

		!regra do trapézio
   		!vai até n(i) - 1 porque soma o h no final e chega em b, senão seria b+h
		do k = 0, N(i) - 1
			xo = a + k*h
			soma_t = soma_t + (h/2)*(f(xo)+f(xo+h))
		end do

		!regra de simpson
		do k = 1, N(i) - 1, 2
			xi = a + k*h
			soma_s = soma_s + (h/3)*(f(xi - h) + 4*f(xi) + f(xi + h))
		end do

		!regra de bode
		do k = 0, N(i) - 1, 4
			xj = a + k*h
			soma_b = soma_b + (7*f(xj) + 32*f(xj + h) + 12*f(xj + 2*h) + 32*f(xj + 3*h) + 7*f(xj + 4*h))*(2*h/45)
		end do
		
		errot = abs(soma_t - valor)
		erros = abs(soma_s - valor)
		errob = abs(soma_b - valor)
		
		1 format(i4, e16.6, e16.6, e16.6)
		write(2,1) N(i), errot, erros, errob				
	end do
	close(2)
	print *, 'Um arquivo de saída com os valores dos desvios foi criado.' 	
	print *, 'O valor exato da integral analítica é:', valor
end program integral
