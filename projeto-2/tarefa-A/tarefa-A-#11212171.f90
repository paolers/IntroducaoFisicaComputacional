program tarefaa
	write(*,*) "Escolha uma quantidade de números aleatórios"
	read(*,*) N
	x1 = 0
	x2 = 0
	x3 = 0
	x4 = 0
	do i = 1, N
		x = rand()
		x1 = x1 + x
		x2 = x2 + x**2
		x3 = x3 + x**3
		x4 = x4 + x**4
	end do

	print *, x1/N , x2/N, x3/N, x4/N   !printando a média 
end program tarefaa

