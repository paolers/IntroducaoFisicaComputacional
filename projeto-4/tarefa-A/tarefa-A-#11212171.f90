program subpa
	implicit real(a-h, o-z)
	!vetores com minhas diferentes condições iniciais
	dimension vetorv_0(2)
	dimension eps(3)
	!esse comando define o tamanho total do texto usado para gerar meus arquivos
	character(50) filename

	!definindo minhas condições iniciais
	vetorv_0 = (/0, 10/)
	eps = (/0.01, 0.001, 0.0001/)
	y_0 = 100.0
	a = -10.0
	t_0 = 0.0

	do i = 1, 2
		do k = 1, 3
			!variáveis que vão conter o valor usado por vez
			e = eps(k)
			v_0 = vetorv_0(i)

			!esse comando vai gerar um total de 6 arquivos, divididos em duas pastas (vtempo e ytempo), cada um contendo
	                !os valores de v e y para cada epsilon e velocidade inicial indicados pelo indice do loop
			write(filename, '(A10, I0, A9, f6.4, A10)') 'vtempov0 =', int(v_0), 'epsilon =', e, 't_vs_v.dat'
			open(1, file=filename, action='write')

			write(filename, '(A10, I0, A9, f6.4, A10)') 'ytempov0 =', int(v_0), 'epsilon =', e, 't_vs_y.dat'
			open(2, file=filename, action='write')
		        !escrevo as condições iniciais nos arquivos e as atribuo à variáveis que usarei depois
			tempo = t_0
			posy = y_0
			vy = v_0
			write(1,*) tempo,  vy
            		write(2,*) tempo,  posy

			!agora atualizo com o primeiro "passo" dado
			tempo = tempo + e
			v = vy + (e/2)*a
			y = posy + vy*e

			write(1,*) tempo,  v
            		write(2,*) tempo,  y
		
			!loop que repete as funções enquanto não chego no chão
			do while (y .GT. 0)
				tempo = tempo + e
				v = v + e*a
				y = y + e*v
				!fiz esse if pra não sair o valor de posição negativa (o que foi a critério de parada do loop)
				if (y .GT. 0) then
					write(1,*) tempo,  v
            				write(2,*) tempo,  y	
				end if	
			end do
			close(1)
			close(2)
		end do
	end do
	print *, 'Arquivos com os valores de x(t) e v(t) em cada caso foram criados.'
end program subpa
