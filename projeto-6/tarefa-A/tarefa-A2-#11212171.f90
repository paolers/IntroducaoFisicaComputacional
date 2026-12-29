program planeta
    implicit real*8(a-h,o-z)
    !vetores auxiliares que vou utilizar na verificação da 1ª lei
    dimension xaux(100)
    dimension yaux(100)
    pi = acos(-1.0)
    !raio órbita do planeta em questão
    r = 0.39d0
    GM_s = 4*(pi**2)
    dt = 0.0001
    !tempo que controla a simulação
    t_total = 250
    !variável que controla a passagem de tempo
    tempo = 0d0
    !velocidade inicial arbitrária
    v0 = 10.28d0

    !variáveis que vão armazenar os extremos de x e y para primeira lei
    !(serão usados para verificar a definição de elipse)
    grtx = 0d0
    smallx = 0d0 
    grty = 0d0
    smally = 0d0
	
    !variáveis que vão armazenar o valor das áreas encontradas
    !para verificação da segunda lei
    area_1 = 0d0
    area_2 = 0d0
    area_3 = 0d0
  
    open(12, file='a2areas.dat')
    open(10, file='distânciasa2.dat')
    open(3, file='a2orbitas.dat', action='write')
 
    !posição inicial   
    y_i = 0d0
    x_i = r
    write(3,*) x_i, y_i

    !primeiro passo com método de euler	       
    y_old = y_i + v0*dt
    x_old = x_i       
    write(3,*) x_old, y_old 
    tempo = 2*dt

    !método de verlet
    do while (tempo .LE. t_total)
	 ay = - (GM_s*y_old)/(sqrt(x_old**2 + y_old**2)**3)
	 ax = - (GM_s*x_old)/(sqrt(x_old**2 + y_old**2)**3)
         y = 2*y_old - y_i + ay*(dt**2)
	 x = 2*x_old - x_i + ax*(dt**2)
	 write(3,*) x, y

	!vou armazenar uma quantidade suficiente de posições nos meus vetores auxiliares
	!para que depois eu possa verificar se a soma das distâncias de todos esses pontos até
	!os focos se mantém constante  
         do i = 1, 100
         	xaux(i) = x
                yaux(i) = y
         end do

	!para verificação da primeira lei, tenho que encontrar os extremos (assim encontro os semi-eixos)
	!para encontrar os valores extremos de x e de y, analiso cada passo e comparo
	!de posição em posição, salvando as variáveis x/y até encontrar a maior ou menor de todas

         if (x .LT. smallx) then
		!se o meu x atual for menor que os outros, ele passa a ser o menor valor
          	smallx = x
         end if
        
         if(x .GT. grtx) then
		!se meu x atual for maior que os outros, ele passa a ser o maior valor
               grtx = x
         endif
            
         if (y .LT. smally) then
		!se meu y atual for menor que os outros, ele passa a ser o menor valor
                smally = y
         endif
            
         if (y .GT. grty) then
		!se meu y atual for maior que os outros, ele passa a ser o maior valor
                grty = y
         end if

         !para a verificação da segunda lei, escolhe-se intervalos de tempo arbitrários
	 !e com os vetores posição do planeta em cada instante e no instante anterior, são calculadas áreas de subdivisões
	 !cada uma dessas subdivisões tem formato triângular, no final, temos a somatória que gera a área percorrida

         if (tempo .GT. 0.0 .AND. tempo .LT. 0.06 ) then 
         	a_1 = sqrt(x_old**2 + y_old**2)
                b_1 = sqrt((x - x_old)**2 + (y - y_old)**2)
                c_1 = sqrt(x**2 + y**2)
                s_1 = (a_1 + b_1 + c_1)/2
                area_1 = area_1 + sqrt(s*(s - a_1)*(s - b_1)*(s - c_1)) 
         end if

	 !segundo intervalo de tempo escolhido, de mesmo tamanho
         if (tempo .GT. 0.06 .AND. tempo .LT. 0.12 ) then 
         	a_2 = sqrt(x_old**2 + y_old**2)
                b_2 = sqrt((x - x_old)**2 + (y - y_old)**2)
                c_2 = sqrt(x**2 + y**2)
                s_2 = (a_2 + b_2 + c_2)/2
                area_2 = area_2 + sqrt(s*(s - a_2)*(s - b_2)*(s - c_2))
         end if

         !terceiro intervalo de tempo
         if (tempo .GT. 0.12 .AND. tempo .LT. 0.18 ) then 
                a_3 = sqrt(x_old**2 + y_old**2)
                b_3 = sqrt((x - x_old)**2 + (y - y_old)**2)
                c_3 = sqrt(x**2 + y**2)
                s_3 = (a_3 + b_3 + c_3)/2
                area_3 = area_3 + sqrt(s*(s - a_3)*(s - b_3)*(s - c_3))
         end if

	 !atualizando variáveis
         y_i = y_old
         y_old = y
         x_i = x_old
         x_old = x
         tempo = tempo + dt
         !garanto que ele dá apenas uma volta
         if( (y_old .gt. 0) .and. (y_i .lt. 0)) then
         	exit
         end if
    end do

        write(12,*) 'Área 1:', a_1
        write(12,*) 'Área 2:', a_2
        write(12,*) 'Área 3:', a_3

        !semi-eixo maior
        a = (grtx - smallx)/2
        !semi-eixo menor
        b = (grty - smally)/2
        !fórmula excentricidade fornecida no pdf
        e = sqrt(a**2 - b**2)/a
        !encontrando o outro foco, além do sol que já sabemos estar na origem
	!sei que ele precisa estar alinhado com a origem, então possui y = 0 e algum x
	fy = 0d0
	!expressão que fornece a distância em x do foco
        fx = 2*a*e

	!terceira lei de kepler
	T = (tempo**2)/(a**3)
	write(12, *) 'Terceira Lei:', T 

        !verificando se a soma das distâncias aos dois focos é constante
        do j = 1, 100
	    !a distância até o sol é o vetor posição
	    d_sol = sqrt(xaux(j)**2 + yaux(j)**2)
	    !distância até o outro foco
            d_foco = sqrt((xaux(j) - fx)**2 + (yaux(j) - fy)**2)
            soma = d_sol + d_foco
            write(10,*) soma
        end do
    close(12)
    close(10)
    close(3)
end program planeta
