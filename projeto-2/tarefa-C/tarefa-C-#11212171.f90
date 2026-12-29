program tarefac
	parameter(nmax=10000)
	dimension posx(nmax), posy(nmax)
	open(unit=3, file='saida-C-#11212171',action='write')
	write(*,*) "Escolha um número de bêbados"
	read(*,*) nb
	write(*,*) "Escolha um número de passos a serem dados"
	read(*,*) np
	somax = 0
	somay = 0
	do i = 1, np
		do j = 1, nb
			valor = rand()
			ix = posx(j)
			iy = posy(j)			
			if (valor .LT. 0.25) then
				ix = ix + 1
			else if ((valor .GE. 0.25) .and. (valor .LT. 0.5)) then
				ix = ix - 1
			else if ((valor .GE. 0.5) .and. (valor .LT. 0.75)) then
				iy = iy + 1
			else
				iy = iy - 1
			end if 
                        posx(j) = ix
			posy(j) = iy
	       end do
	end do
	do k = 1, nb
		somax = somax + posx(k)
		somay = somay + posy(k)
		write(3,*) posx(k), posy(k)
	end do
	mediax = somax/nb
	mediay = somay/nb
	r = ((somax**2) + (somay**2))**1/2
	print *, "A média encontrada foi:", r
	print *, "Foi gerado um arquivo com as posições x e y de cada bêbado"
	close(3)
end program tarefac
