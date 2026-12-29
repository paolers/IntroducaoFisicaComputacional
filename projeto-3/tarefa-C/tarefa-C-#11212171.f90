program raiz
    implicit real*8 (a-h,o-z)
    f(x) = x**3 - 21.d0*x - 20.d0 
    df(x)= 3.d0*x**2 - 21.d0 
    !meu intervalo é de -10 a 10
    a = -10.d0 
    b = 10.d0 
    h = 0.55 
    erro = 10d-6 
    !contadores de iterações
    i1 = 0
    i2 = 0
    i3 = 0
   
    print *, 'Busca Direta'
    !enquanto estiver dentro do intervalo estipulado
    do while (a .LE. (b - h)) 
        xleft = a
        xright = xleft + h
        desvio = 2.d0*erro
	!verifica se a raiz está dentro do intervalo
        if (f(xright)*f(xleft) .LT. 0) then 
		!garante que o resultado esteja dentro da precisão
                do while (desvio .GT. erro)
		!reparto minha divisão original no ponto médio 
                c = (xleft + xright)/2.d0 
                !dentro dessa nova divisão, verifica onde está a raiz e redefine os intervalos de análise
                if (f(xright)*fc .GT. 0) then 
                    xright = c
                else 
                    xleft = c
                end if
		!redefino o desvio 
                desvio = abs(f(xleft)-f(xright))  
                i1 = i1 + 1 
           	print *, 'Iteração:', i1, 'Raiz:', c
            end do
        end if
 	!ajusta o valor de a para continuar a condição
        a = a + h 
    end do
 
    print *, '----------------------------------------------'   
    print *, 'Newton-Raphson'
    !tive que redefinir a e b senão o código não rodava
    a = -10.d0 
    b = 10.d0
    do while (a .LE. (b - h)) 
        xleft = a 
        xright = xleft + h
        desvio = 2.d0*erro 
	!verifica se existe raiz no intervalo
        if (f(xright)*f(xleft) .LT. 0) then 
            do while (desvio .GT. erro)
                xright = xleft - f(xleft)/df(xleft) 
                desvio = abs(f(xleft) - f(xright))
		!ajustando o intervalo para olhar o próximo ponto 
                xleft = xright
                i2 = i2 + 1
                print *, 'Iteração:', i2, 'Raiz:', xright
            end do
        end if
        a = a + h 
    end do

    print *, '----------------------------------------------'
    print *, 'Método da Secante'
    a = -10.d0
    b = 10.d0
    do while (a .LE. (b - h)) 
        xleft = a
        xright = xleft + h
        desvio = 2.d0*erro 
        if (f(xright)*f(xleft) .LT. 0) then 
            do while (desvio .GT. erro)  
		xright = xleft - (f(xleft)*(((xleft - h) - xleft))/ (f(xleft - h) - f(xleft)))
		desvio = abs(f(xleft) - f(xright))
		xleft = xright
                i3 = i3 + 1 
                print*, 'Iteração:', i3, 'Raiz:', xright
            end do
        end if
        a = a + h 
    end do

end program raiz

