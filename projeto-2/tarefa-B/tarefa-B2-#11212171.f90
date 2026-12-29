program b2
	parameter(nmax = 10000)
	dimension vetor(nmax), nbebado(-nmax:nmax)
	write(*,*) "Escolha um número de bêbados"
	read(*,*) nb
	write(*,*) "Insira um valor para a probabilidade dos bêbados irem para determinada direção"
	read(*,*) p
	open(unit=2, file='saida-B2-#11212171',action='write')
	soma1 = 0
	soma2 = 0
	do ibebado = 1, nb
		x = 0.e0
		do jpassos = 1, nmax
			if (rand() .GT. p) then
				x = x + 1
			else
				x = x - 1
			end if
		end do
		vetor (ibebado) = x                               
	end do
	do k = -nmax, nmax
		nbebado(k) = 0                                   
	end do
	do k = 1, nb
		ix = vetor(k)
		nbebado(ix) = nbebado(ix) + 1                     
	end do
	do k = -nmax, nmax
		if (nbebado(k) .NE. 0) write(2,*) k, nbebado(k)        
	end do
	soma1 = soma1 + vetor(ibebado)
	soma2 = soma2 + (vetor(ibebado)**2)

	print *, "As médias obtidas foram:", soma1/nb, soma2/nb 
	print *,  "Foi gerado um arquivo de saída com o número de bêbados em cada posição"
	close(2)
end program b2
