program entropia
	!usei o comando allocatable pois utilizando o método dimension com um vetor grande o programa se tornava lento
	INTEGER, allocatable :: posicao(:,:)
	dimension ipx(4), ipy(4)   
	write(*,*) "Escolha um número de bêbados"
	read(*,*) nb
	write(*,*) "Escolha um número de passos a serem dados"
	read(*,*) np

	open(unit=4, file='saida-D-#11212171',action='write')
	allocate(posicao(nb,2)) !fiz um vetor de duas entradas pra cada andarilho
	!índices que indicam pra onde eu to indo
	ipx(1) = 1
    	ipx(2) = -1
    	ipx(3) = 0        !zero quando for o correspondente dele andar em outra direção
    	ipx(4) = 0
    	ipy(1) = 0
    	ipy(2) = 0
    	ipy(3) = 1
    	ipy(4) = -1

	!a cada passo, gero uma quantia aleatória que indica a direção
	do j = 1, np
		do i = 1, nb		
           		r = 4*rand() + 1        !mínimo 1 e máximo 4.9999, pra indicar a posição baseado nos índices criados
            		irr = r 
           		posicao(i,1) = posicao(i,1) + ipx(irr) 
           		posicao(i,2) = posicao(i,2) + ipy(irr)
		end do 

		entrop = 0.e0
		!divido a região em pequenos quadrados de tamanho arbitrário pra analisar a quant. de bêbados lá dentro
		iarea = 25
		!percorrendo meu intervalo de área em x e y baseado nos passos 
		do ixx = -int(np/2), (int(np/2) - 25), 25                 
			do iyy = -int(np/2), (int(np/2) - 25), 25
				bebados = 0
				do k = 1, nb
					!vou verificar se existem indivíduos na área analisada
                    			if ((posicao(k,1) .GE. ixx) .and. (posicao(k,1) .LE. real(ixx) + 25) &
                    			& .and. (posicao(k,2) .GE. iyy) .and. (posicao(k,2) .LE. real(iyy) + 25)) then
                        			bebados = bebados + 1
                    			end if
                		end do
				!se existe pessoas na região, contabilizo a probab. e a entropia
				if (bebados .GT. 0) then
                    			pi = real(bebados)/nb
                    			entrop = entrop - pi*log(pi)
                		end if
			end do
		end do
	write(4,*) j, entrop
	end do
	close(4)
	print *, "Foi gerado um arquivo com os valores de entropia em função do tempo (passos)" 
end program entropia















