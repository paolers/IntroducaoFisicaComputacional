program b1
	parameter(nmax = 1000)
	dimension vetor(nmax), nbebado(-nmax:nmax)
	write(*,*) "Escolha um número de bêbados (no máximo 1000)"
	read(*,*) nb
	open(unit=1, file='saida-B1-#11212171',action='write')
	p = 0.5
	soma1 = 0
	soma2 = 0
	do ibebado = 1, nb
		x = 0.e0                       !posição inicial             
		do jpassos = 1, nmax
			if (rand() .LT. p) then
				x = x + 1       !o bêbado vai para direita  
			else
				x = x - 1       !o bêbado vai para direita  
			end if
		end do
		vetor (ibebado) = x             !vetor posição final de cada bêbado individualmente            
	end do
	do k = -nmax, nmax
		nbebado(k) = 0                  !contador da quantidade de bêbados em cada posição         
	end do 
	do k = 1, nb
		ix = vetor(k)                                  
		nbebado(ix) = nbebado(ix) + 1       !para cada bêbado na posição, soma no meu contador
	end do
	do k = -nmax, nmax
		if (nbebado(k) .NE. 0) write(1,*) k, nbebado(k)        
	end do
	soma1 = soma1 + vetor(ibebado)
	soma2 = soma2 + (vetor(ibebado)**2)

	print *, "As médias obtidas foram:", soma1/nb, soma2/nb         
	print *, "Foi gerado um arquivo de saída (fort.1) com as posições e o valor de bebâdos em cada uma delas"
	close(1)	
end program b1
