program derivada
	implicit real*8 (a-h,o-z)
	!esse vetor vai conter os valores de h utilizados
	dimension h(14)     
	!funções analíticas 
	f(x) = sinh(2*x)*sin(x/4)
	df(x) = 2*cosh(2*x)*sin(x/4) + sinh(2*x)*cos(x/4)/4
	d2f(x) = cos(x/4)*cosh(2*x) + 63*sin(x/4)*sinh(2*x)/16
	d3f(x) = 61*cosh(2*x)*sin(x/4)/8 + 191*cos(x/4)*sinh(2*x)/64 


	!derivadas numéricas
	d2ff(x, d) = (f(x + d) - f(x))/d
	d2b(x, d) = (f(x) - f(x - d))/d	
	d3sim(x, d) = (f(x + d) - f(x - d))/(2*d)
	d5sim(x, d) = (f(x-2*d) - 8*f(x-d) + 8*f(x+d) -f(x+2*d))/(12*d)
	ds5sim(x, d) = (-f(x-2*d) + 16*f(x-d) - 30*f(x) + 16*f(x+d) - f(x+2*d)) / (12*d**2)
	dt5sim(x, d) = (-f(x-2*d) + 2*f(x-d) - 2*f(x+d) + f(x+2*d)) / (2*d**3)

	!colocando os valores de h, para que depois eu percorra o vetor substituindo cada coordenada na fórmula da derivada
	h = (/0.5, 0.2, 0.1, 0.05, 0.01, 0.005, 0.001, 0.0005, 0.0001, 0.00005, 0.00001, 0.000001, 0.0000001, 0.00000001/)
	x = 1d0
	open(1, file='saida-A-#11212171')
		!substituindo os valores de h e calculando os desvios
		do i = 1, 14
			d2_f = d2ff(x, h(i))
			d2_b = d2b(x, h(i))		
			d3_sim = d3sim(x, h(i))
			d5_sim = d5sim(x, h(i))
			ds5_sim = ds5sim(x, h(i))	
			dt5_sim = dt5sim(x, h(i))
			
			2 format (f10.8, e16.5, e16.5, e16.7, e16.7, e16.7, e16.7)
			write(1,2) h(i), abs(d3_sim - df(x)), abs(d2_f - df(x)), abs(d2_b - df(x)), abs(d5_sim - df(x)), &
				   abs(ds5_sim - d2f(x)), abs(dt5_sim - d3f(x))
		end do
	close(1)
	print *, 'Um arquivo de saída com os valores dos desvios foi criado.'
	print *, 'Os valores analíticos para primeira, segunda e terceira derivada são:'
	print *, df(x)
	print *, d2f(x)
	print *, d3f(x)
end program derivada
