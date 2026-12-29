program asteroides
    implicit real*8(a-h,o-z)
    character (30) filename
    !vetores que vão conter os raios e velocidades dos asteroides
    dimension r_ast(3)
    dimension v_ast(3)
    pi = acos(-1.0)
    r_ast = (/3.0, 3.276, 3.70/)
    v_ast = (/3.628, 3.471, 3.267/)
    !dados de jupiter fornecidos no pdf
    rj = 5.2d0
    vj = 2.755d0
    !constantes gravitacionais de sol e jupiter
    GM_s = 4*(pi**2)
    GM_j = GM_s*(1e-3)
    !tempo para controlar a minha simulação
    t_total = 80
    dt = 0.001

    do i = 1, 3 
	!variável que reinicia o tempo a cada vez que muda de índice
	periodo = 0d0
	write(filename, '(A16, I0, A7) ') 'orbita-asteroide', i, 'ast.dat'
	open(12, file=filename, action='write')

        !posição e velocidade iniciais de cada asteroide
        xi_ast = r_ast(i)
	yi_ast = 0d0
        v0_ast = v_ast(i)
	write(12,*) xi_ast, yi_ast

	!primeiro passo do asteroide usando euler
	yold_ast = yi_ast + v0_ast*dt
        xold_ast = xi_ast
        write(12,*) xold_ast, yold_ast

        !posição e velocidade iniciais de júpiter     
        xi_jup = rj
	yi_jup = 0d0
        v0_jup = vj

        !primeiro passo de júpiter usando euler
        yold_jup = yi_jup + v0_jup*dt
        xold_jup = xi_jup

	!tempo das duas primeiras posições passadas
	periodo = 2*dt
        
        !método de verlet conforme o tempo passa
        do while (periodo .LE. t_total)
            !posição de jupiter em relação ao sol
            posjup_sol = sqrt(xold_jup**2 + yold_jup**2)
	    !componentes da aceleração de júpiter devido a
	    !atração gravit. do sol
            ay_jup = - (GM_s*yold_jup)/(posjup_sol**3)
            ax_jup = - (GM_s*xold_jup)/(posjup_sol**3)
		
            y_jup = 2*yold_jup - yi_jup + ay_jup*(dt**2)
            x_jup = 2*xold_jup - xi_jup + ax_jup*(dt**2)
            
	    !atualização de variáveis de jupiter
            yi_jup = yold_jup
            yold_jup = y_jup
            xi_jup = xold_jup
            xold_jup = x_jup

            !posição do asteroide em relação ao sol
            posast_sol = sqrt(xold_ast**2 + yold_ast**2)
            !posição do asteroide em relação a jupiter
            posast_jup = sqrt((xold_ast - xold_jup)**2 + (yold_ast - yold_jup)**2)
	    !componentes da aceleração dos asteroides devido à ambas forças gravitacionais
            ay_ast = - (GM_s*yold_ast)/(posast_sol**3) - GM_j*(yold_ast - yold_jup)/(posast_jup**3)
            ax_ast = - (GM_s*xold_ast)/(posast_sol**3) - GM_j*(xold_ast - xold_jup)/(posast_jup**3)
            
            y_ast = 2*yold_ast - yi_ast + ay_ast*(dt**2)
            x_ast = 2*xold_ast - xi_ast + ax_ast*(dt**2)
            write(12,*) x_ast, y_ast
 
            !atualização de variaveis do asteroide
            yi_ast = yold_ast
            yold_ast = y_ast
            xi_ast = xold_ast
            xold_ast = x_ast
            
	    !atualização do tempo
            periodo = periodo + dt
        end do
    end do
end program asteroides
