program subpb
    implicit real(a-h, o-z)
    dimension vetorv_0(2)
    dimension eps(3)
    !vetor com os valores de gamma
    dimension ar(2)
    character(50) filename
    vetorv_0 = (/0, 10/)
    eps = (/0.01, 0.001, 0.0001/)
    ar = (/0.1, 0.01/)
    
    y_0 = 100.0
    a_0 = -10.0
    t_0 = 0.0
    
    do i = 1, 2
        do j = 1 ,2
            do k = 1, 3
                v_0 = vetorv_0(i)
                g = ar(j)
                e = eps(k)
                
		write(filename, '(A10, I0, A6, f6.2, A9, f6.4, A10)') 'vtempoBv0',int(v_0),'gamma=', g,'epsilon =', e,'t_vs_v.dat'
                open(3, file=filename, action='write')
                
		write(filename, '(A10, I0, A6, f6.2, A9, f6.4, A10)') 'ytempoBv0=', int(v_0),'gamma=', g,'epsilon =', e,'t_vs_y.dat'
                open(4, file=filename, action='write')
                
                tempo = t_0
                vy = v_0
                posy = y_0
                
                write(3,*) tempo,  vy
                write(4,*) tempo,  posy
                
                tempo = tempo + e
                v = vy + (e/2)*a_0
                y = posy + vy*e
                a = a_0 - g*v
                
                write(3,*) tempo,  v
                write(4,*) tempo,  y
                
                !loop que repete as funções enquanto não chego no chão, ou
		!enquanto não alcanço a veloc. terminal
                do while ((y .GT. 0) .OR. (abs(a) .LT. 0.001))                    
                    tempo = tempo + e
                    a = a_0 - g*v
                    v = v + e*a
                    y = y + e*v
		    if (y .GT. 0) then
                    	write(3,*) tempo,  v
                    	write(4,*) tempo,  y
		    end if
                end do
                close(3)
                close(4)
            end do
end do
    end do
    print *, 'Arquivos com os valores de x(t) e v(t) em cada caso foram criados.'
end program subpb
