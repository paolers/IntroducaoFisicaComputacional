program planetas
	implicit real*8 (a-h,o-z)
	!vetor com o raio das orbitas
    	dimension r(9)
    	pi = acos(-1.0)
    	r = (/0.39, 0.72, 1.00, 1.52, 5.20, 9.24, 19.19, 30.06, 39.53/)
    	dt = 0.001
	t_total = 300

	!constantes gravitacionais respectivas de cada planeta
	!que foram obtidas dividindo a massa do planeta pela massa do sol
    	GM_sol = 4*(pi**2)
    	GM_me = GM_sol*1.2*(1e-7)
    	GM_v = GM_sol*2.45*(1e-6)
    	GM_ter = 3*GM_sol*(1e-6) 
    	GM_ma = GM_sol*3.3*(1e-7)
    	GM_j = GM_sol*(1e-3)
    	GM_sat = GM_sol*2.85*(1e-4)
    	GM_ur = GM_sol*4.4*(1e-5)
    	GM_ne = GM_sol*5.15*(1e-5)
    	GM_pl = GM_sol*3*(1e-6)

	!agora vou definir as respectivas velocidades e posições iniciais
	!de cada planeta separadamente + o primeiro passo feito com euler, na ordem

	!mercúrio
	yi_me = 0d0 
    	xi_me = r(1)
	!órbita circular
    	v0_me = 2*pi/sqrt(r(1))
	!método de euler
	yold_me = yi_me + v0_me*dt
    	xold_me = xi_me

	!vênus
	yi_v = 0d0
    	xi_v = r(2)
    	v0_v = 2*pi/sqrt(r(2))
	yold_v = yi_v + v0_v*dt
    	xold_v = xi_v

	!terra
    	xi_ter = r(3)
    	yi_ter = 0d0
    	v0_ter = 2*pi
	yold_ter = yi_ter + v0_ter*dt
    	xold_ter = xi_ter

	!marte
    	xi_ma = r(4)
    	yi_ma = 0d0
   	v0_ma = 2*pi/sqrt(r(4))
	yold_ma = yi_ma + v0_ma*dt
    	xold_ma = xi_ma

 	!júpiter
    	xi_j = r(5)
    	yi_j = 0d0 
    	v0_j = 2*pi/sqrt(r(5))
	yold_j = yi_j + v0_j*dt
    	xold_j = xi_j

 	!saturno
    	xi_sat = r(6)
    	yi_sat = 0d0
    	v0_sat = 2*pi/sqrt(r(6))
	yold_sat = yi_sat + v0_sat*dt
    	xold_sat = xi_sat

 	!urano
    	xi_ur = r(7)
    	yi_ur = 0d0
    	v0_ur = 2*pi/sqrt(r(7))
	yold_ur = yi_ur + v0_ur*dt
    	xold_ur = xi_ur

 	!netuno
    	xi_ne = r(8)
    	yi_ne = 0d0
    	v0_ne = 2*pi/sqrt(r(8))
	yold_ne = yi_ne + v0_ne*dt
    	xold_ne = xi_ne

 	!plutão
    	xi_pl = r(9)
    	yi_pl = 0d0
    	v0_pl = 2*pi/sqrt(r(9))
	yold_pl = yi_pl + v0_pl*dt
    	xold_pl = xi_pl

	!tempo que já se passou desde o primeiro passo
    	tempo = 2*dt

	open(13, file='orbitab4.dat', action='write')
    	do while (tempo .LE. t_total)
		!posição de cada planeta ao redor do sol
		posme_sol = sqrt(xold_me**2 + yold_me**2)
		posv_sol = sqrt(xold_v**2 + yold_v**2)
        	poster_sol = sqrt(xold_ter**2 + yold_ter**2)
		posma_sol = sqrt(xold_ma**2 + yold_ma**2)
		posj_sol = sqrt(xold_j**2 + yold_j**2)
		possat_sol = sqrt(xold_sat**2 + yold_sat**2)
		posur_sol = sqrt(xold_ur**2 + yold_ur**2)
		posne_sol = sqrt(xold_ne**2 + yold_ne**2)
		pospl_sol = sqrt(xold_pl**2 + yold_pl**2)
	
		!posição relativa de mercúrio em relação aos outros planetas
		posme_v = sqrt((xold_me - xold_v)**2 + (yold_me - yold_v)**2)
		posme_ter = sqrt((xold_me - xold_ter)**2 + (yold_me - yold_ter)**2)
		posme_ma = sqrt((xold_me - xold_ma)**2 + (yold_me - yold_ma)**2)
		posme_j = sqrt((xold_me - xold_j)**2 + (yold_me - yold_j)**2)
		posme_sat = sqrt((xold_me - xold_sat)**2 + (yold_me - yold_sat)**2)
		posme_ur = sqrt((xold_me - xold_ur)**2 + (yold_me - yold_ur)**2)
		posme_ne = sqrt((xold_me - xold_ne)**2 + (yold_me - yold_ne)**2)
		posme_pl = sqrt((xold_me - xold_pl)**2 + (yold_me - yold_pl)**2)

		!posição relativa de vênus em relação aos outros planetas
		posv_ter = sqrt((xold_v - xold_ter)**2 + (yold_v - yold_ter)**2)
		posv_ma = sqrt((xold_v - xold_ma)**2 + (yold_v - yold_ma)**2)
		posv_j = sqrt((xold_v - xold_j)**2 + (yold_v - yold_j)**2)
		posv_sat = sqrt((xold_v - xold_sat)**2 + (yold_v - yold_sat)**2)
		posv_ur = sqrt((xold_v - xold_ur)**2 + (yold_v - yold_ur)**2)
		posv_ne = sqrt((xold_v - xold_ne)**2 + (yold_v - yold_ne)**2)
		posv_pl = sqrt((xold_v - xold_pl)**2 + (yold_v - yold_pl)**2)

		!posição relativa da terra em relação aos outros planetas
		poster_ma = sqrt((xold_ter - xold_ma)**2 + (yold_ter - yold_ma)**2)
		poster_j = sqrt((xold_ter - xold_j)**2 + (yold_ter - yold_j)**2)
		poster_sat = sqrt((xold_ter - xold_sat)**2 + (yold_ter - yold_sat)**2)
		poster_ur = sqrt((xold_ter - xold_ur)**2 + (yold_ter - yold_ur)**2)
		poster_ne = sqrt((xold_ter - xold_ne)**2 + (yold_ter - yold_ne)**2)
		poster_pl = sqrt((xold_ter - xold_pl)**2 + (yold_ter - yold_pl)**2)

		!posição relativa de marte em relação aos outros planetas
		posma_j = sqrt((xold_ma - xold_j)**2 + (yold_ma - yold_j)**2)
		posma_sat = sqrt((xold_ma - xold_sat)**2 + (yold_ma - yold_sat)**2)
		posma_ur = sqrt((xold_ma - xold_ur)**2 + (yold_ma - yold_ur)**2)
		posma_ne = sqrt((xold_ma - xold_ne)**2 + (yold_ma - yold_ne)**2)
		posma_pl = sqrt((xold_ma - xold_pl)**2 + (yold_ma - yold_pl)**2)

		!posição relativa de jupiter em relação aos outros planetas
		posj_sat = sqrt((xold_j - xold_sat)**2 + (yold_j - yold_sat)**2)
		posj_ur = sqrt((xold_j - xold_ur)**2 + (yold_j - yold_ur)**2)
		posj_ne = sqrt((xold_j - xold_ne)**2 + (yold_j - yold_ne)**2)
		posj_pl = sqrt((xold_j - xold_pl)**2 + (yold_j - yold_pl)**2)

		!posição relativa de saturno em relação aos outros planetas
		possat_ur = sqrt((xold_sat - xold_ur)**2 + (yold_sat - yold_ur)**2)
		possat_ne = sqrt((xold_sat - xold_ne)**2 + (yold_sat - yold_ne)**2)
		possat_pl = sqrt((xold_sat - xold_pl)**2 + (yold_sat - yold_pl)**2)

		!posição relativa de urano em relação aos outros planetas
		posur_ne = sqrt((xold_ur - xold_ne)**2 + (yold_ur - yold_ne)**2)
		posur_pl = sqrt((xold_ur - xold_pl)**2 + (yold_ur - yold_pl)**2)

		!posição relativa de netuno em relação a plutao e vice-versa
		posne_pl = sqrt((xold_ne - xold_pl)**2 + (yold_ne - yold_pl)**2)


		!agora, as equações de movimento (aceleração xy e verlet) pra cada planeta
		!considerando que cada um sofre efeito do sol + todos os outros

		!mercúrio
		ax_me = - (GM_s*xold_me)/(posme_sol**3) - GM_v*(xold_me - xold_v)/(posme_v**3) - GM_ter*(xold_me - xold_ter)/(posme_ter**3) &
		- GM_ma*(xold_me - xold_ma)/(posme_ma**3) - GM_j*(xold_me - xold_j)/(posme_j**3) - GM_sat*(xold_me - xold_sat)/(posme_sat**3) &
		- GM_ur*(xold_me - xold_ur)/(posme_ur**3) - GM_ne*(xold_me - xold_ne)/(posme_ne**3) - GM_pl*(xold_me - xold_pl)/(posme_pl**3)
		
		ay_me = - (GM_s*yold_me)/(posme_sol**3) - GM_v*(yold_me - yold_v)/(posme_v**3) - GM_ter*(yold_me - yold_ter)/(posme_ter**3) &
		- GM_ma*(yold_me - yold_ma)/(posme_ma**3) - GM_j*(yold_me - yold_j)/(posme_j**3) - GM_sat*(yold_me - yold_sat)/(posme_sat**3) &
		- GM_ur*(yold_me - yold_ur)/(posme_ur**3) - GM_ne*(yold_me - yold_ne)/(posme_ne**3) - GM_pl*(yold_me - yold_pl)/(posme_pl**3)
		       	
        	!coordenadas de mercúrio pelo método de verlet
        	y_me = 2*yold_me - yi_me + ay_me*(dt**2)
        	x_me = 2*xold_me - xi_me + ax_me*(dt**2)

		!venus
		ax_v = - (GM_s*xold_v)/(posv_sol**3) - GM_me*(xold_v - xold_me)/(posme_v**3) - GM_ter*(xold_v - xold_ter)/(posv_ter**3) &
		- GM_ma*(xold_v - xold_ma)/(posv_ma**3) - GM_j*(xold_v - xold_j)/(posv_j**3) - GM_sat*(xold_v - xold_sat)/(posv_sat**3) &
		- GM_ur*(xold_v - xold_ur)/(posv_ur**3) - GM_ne*(xold_v - xold_ne)/(posv_ne**3) - GM_pl*(xold_v - xold_pl)/(posv_pl**3)
		
		ay_v = - (GM_s*yold_v)/(posv_sol**3) - GM_me*(yold_v - yold_me)/(posme_v**3) - GM_ter*(yold_v - yold_ter)/(posv_ter**3) &
		- GM_ma*(yold_v - yold_ma)/(posv_ma**3) - GM_j*(yold_v - yold_j)/(posv_j**3) - GM_sat*(yold_v - yold_sat)/(posv_sat**3) &
		- GM_ur*(yold_v - yold_ur)/(posv_ur**3) - GM_ne*(yold_v - yold_ne)/(posv_ne**3) - GM_pl*(yold_v - yold_pl)/(posv_pl**3)
		       	
        	!coordenadas de venus pelo método de verlet
        	y_v = 2*yold_v - yi_v + ay_v*(dt**2)
        	x_v = 2*xold_v - xi_v + ax_v*(dt**2)

		!terra
		ax_ter = -(GM_s*xold_ter)/(poster_sol**3) -GM_me*(xold_ter - xold_me)/(posme_ter**3) - GM_v*(xold_ter - xold_v)/(posv_ter**3) &
		- GM_ma*(xold_ter - xold_ma)/(poster_ma**3) - GM_j*(xold_ter - xold_j)/(poster_j**3) &
		- GM_sat*(xold_ter - xold_sat)/(poster_sat**3) - GM_ur*(xold_ter - xold_ur)/(poster_ur**3) &
                - GM_ne*(xold_ter - xold_ne)/(poster_ne**3) - GM_pl*(xold_ter - xold_pl)/(poster_pl**3)
		
		ay_ter = - (GM_s*yold_ter)/(poster_sol**3) - GM_me*(yold_ter - yold_me)/(posme_v**3) - GM_v*(yold_ter - yold_v)/(posv_ter**3) &
		- GM_ma*(yold_ter - yold_ma)/(poster_ma**3) - GM_j*(yold_ter - yold_j)/(poster_j**3) &
		- GM_sat*(yold_ter - yold_sat)/(poster_sat**3) - GM_ur*(yold_ter - yold_ur)/(poster_ur**3) &
		- GM_ne*(yold_ter - yold_ne)/(poster_ne**3) - GM_pl*(yold_ter - yold_pl)/(poster_pl**3)
		       	
        	!coordenadas de terra pelo método de verlet
        	y_ter = 2*yold_ter - yi_ter + ay_ter*(dt**2)
        	x_ter = 2*xold_ter - xi_ter + ax_ter*(dt**2)
		write(13, *) x_ter, y_ter

		!marte
		ax_ma = -(GM_s*xold_ma)/(posma_sol**3) -GM_me*(xold_ma - xold_me)/(posme_ma**3) - GM_v*(xold_ma - xold_v)/(posv_ma**3) &
		- GM_ter*(xold_ma - xold_ter)/(poster_ma**3) - GM_j*(xold_ma - xold_j)/(posma_j**3) &
		- GM_sat*(xold_ma - xold_sat)/(posma_sat**3) - GM_ur*(xold_ma - xold_ur)/(posma_ur**3) &
                - GM_ne*(xold_ma - xold_ne)/(posma_ne**3) - GM_pl*(xold_ma - xold_pl)/(posma_pl**3)
		
		ay_ma = -(GM_s*yold_ma)/(posma_sol**3) -GM_me*(yold_ma - yold_me)/(posme_ma**3) - GM_v*(yold_ma - yold_v)/(posv_ma**3) &
		- GM_ter*(yold_ma - yold_ter)/(poster_ma**3) - GM_j*(yold_ma - yold_j)/(posma_j**3) &
		- GM_sat*(yold_ma - yold_sat)/(posma_sat**3) - GM_ur*(yold_ma - yold_ur)/(posma_ur**3) &
                - GM_ne*(yold_ma - yold_ne)/(posma_ne**3) - GM_pl*(yold_ma - yold_pl)/(posma_pl**3)
		       	
        	!coordenadas de marte pelo método de verlet
        	y_ma = 2*yold_ma - yi_ma + ay_ma*(dt**2)
        	x_ma = 2*xold_ma - xi_ma + ax_ma*(dt**2)
		
		!jupiter
		ax_j = -(GM_s*xold_j)/(posj_sol**3) -GM_me*(xold_j - xold_me)/(posme_j**3) - GM_v*(xold_j - xold_v)/(posv_j**3) &
		- GM_ter*(xold_j - xold_ter)/(poster_j**3) - GM_ma*(xold_j - xold_ma)/(posma_j**3) &
		- GM_sat*(xold_j - xold_sat)/(posj_sat**3) - GM_ur*(xold_j - xold_ur)/(posj_ur**3) &
                - GM_ne*(xold_j - xold_ne)/(posj_ne**3) - GM_pl*(xold_j - xold_pl)/(posj_pl**3)
		
		ay_j = -(GM_s*yold_j)/(posj_sol**3) -GM_me*(yold_j - yold_me)/(posme_j**3) - GM_v*(yold_j - yold_v)/(posv_j**3) &
		- GM_ter*(yold_j - yold_ter)/(poster_j**3) - GM_ma*(yold_j - yold_ma)/(posma_j**3) &
		- GM_sat*(yold_j - yold_sat)/(posj_sat**3) - GM_ur*(yold_j - yold_ur)/(posj_ur**3) &
                - GM_ne*(yold_j - yold_ne)/(posj_ne**3) - GM_pl*(yold_j - yold_pl)/(posj_pl**3)
		       	
        	!coordenadas de jupiter pelo método de verlet
        	y_j = 2*yold_j - yi_j + ay_j*(dt**2)
        	x_j = 2*xold_j - xi_j + ax_j*(dt**2)

		!saturno
		ax_sat = -(GM_s*xold_sat)/(possat_sol**3) -GM_me*(xold_sat - xold_me)/(posme_sat**3) - GM_v*(xold_sat - xold_v)/(posv_sat**3) &
		- GM_ter*(xold_sat - xold_ter)/(poster_sat**3) - GM_ma*(xold_sat - xold_ma)/(posma_sat**3) &
		- GM_j*(xold_sat - xold_j)/(posj_sat**3) - GM_ur*(xold_sat - xold_ur)/(possat_ur**3) &
                - GM_ne*(xold_sat - xold_ne)/(possat_ne**3) - GM_pl*(xold_sat - xold_pl)/(possat_pl**3)
		
		ay_sat = -(GM_s*yold_sat)/(possat_sol**3) -GM_me*(yold_sat - yold_me)/(posme_sat**3) - GM_v*(yold_sat - yold_v)/(posv_sat**3) &
		- GM_ter*(yold_sat - yold_ter)/(poster_sat**3) - GM_ma*(yold_sat - yold_ma)/(posma_sat**3) &
		- GM_j*(yold_sat - yold_j)/(posj_sat**3) - GM_ur*(yold_sat - yold_ur)/(possat_ur**3) &
                - GM_ne*(yold_sat - yold_ne)/(possat_ne**3) - GM_pl*(yold_sat - yold_pl)/(possat_pl**3)
        	!coordenadas de saturno pelo método de verlet
        	y_sat = 2*yold_sat - yi_sat + ay_sat*(dt**2)
        	x_sat = 2*xold_sat - xi_sat + ax_sat*(dt**2)

		!urano
		ax_ur = -(GM_s*xold_ur)/(posur_sol**3) -GM_me*(xold_ur - xold_me)/(posme_ur**3) - GM_v*(xold_ur - xold_v)/(posv_ur**3) &
		- GM_ter*(xold_ur - xold_ter)/(poster_ur**3) - GM_ma*(xold_ur - xold_ma)/(posma_ur**3) &
		- GM_j*(xold_ur - xold_j)/(posj_ur**3) - GM_sat*(xold_ur - xold_sat)/(possat_ur**3) &
                - GM_ne*(xold_ur - xold_ne)/(posur_ne**3) - GM_pl*(xold_ur - xold_pl)/(posur_pl**3)
		
		ay_ur = -(GM_s*yold_ur)/(posur_sol**3) -GM_me*(yold_ur - yold_me)/(posme_ur**3) - GM_v*(yold_ur - yold_v)/(posv_ur**3) &
		- GM_ter*(yold_ur - yold_ter)/(poster_ur**3) - GM_ma*(yold_ur - yold_ma)/(posma_ur**3) &
		- GM_j*(yold_ur - yold_j)/(posj_ur**3) - GM_sat*(yold_ur - yold_sat)/(possat_ur**3) &
                - GM_ne*(yold_ur - yold_ne)/(posur_ne**3) - GM_pl*(yold_ur - yold_pl)/(posur_pl**3)

        	!coordenadas de urano pelo método de verlet
        	y_ur = 2*yold_ur - yi_ur + ay_ur*(dt**2)
        	x_ur = 2*xold_ur - xi_ur + ax_ur*(dt**2)

		!netuno
		ax_ne = -(GM_s*xold_ne)/(posne_sol**3) -GM_me*(xold_ne - xold_me)/(posme_ne**3) - GM_v*(xold_ne - xold_v)/(posv_ne**3) &
		- GM_ter*(xold_ne - xold_ter)/(poster_ne**3) - GM_ma*(xold_ne - xold_ma)/(posma_ne**3) &
		- GM_j*(xold_ne- xold_j)/(posj_ne**3) - GM_sat*(xold_ne - xold_sat)/(possat_ne**3) &
                - GM_ur*(xold_ne - xold_ur)/(posur_ne**3) - GM_pl*(xold_ne - xold_pl)/(posne_pl**3)

		ay_ne = -(GM_s*yold_ne)/(posne_sol**3) -GM_me*(yold_ne - yold_me)/(posme_ne**3) - GM_v*(yold_ne - yold_v)/(posv_ne**3) &
		- GM_ter*(yold_ne - yold_ter)/(poster_ne**3) - GM_ma*(yold_ne - yold_ma)/(posma_ne**3) &
		- GM_j*(yold_ne- yold_j)/(posj_ne**3) - GM_sat*(yold_ne - yold_sat)/(possat_ne**3) &
                - GM_ur*(yold_ne - yold_ur)/(posur_ne**3) - GM_pl*(yold_ne - yold_pl)/(posne_pl**3)
		
        	!coordenadas de netuno pelo método de verlet
        	y_ne = 2*yold_ne - yi_ne + ay_ne*(dt**2)
        	x_ne = 2*xold_ne - xi_ne + ax_ne*(dt**2)
	
		!plutão
		ax_pl = -(GM_s*xold_pl)/(pospl_sol**3) -GM_me*(xold_pl - xold_me)/(posme_pl**3) - GM_v*(xold_pl - xold_v)/(posv_pl**3) &
		- GM_ter*(xold_pl - xold_ter)/(poster_pl**3) - GM_ma*(xold_pl - xold_ma)/(posma_pl**3) &
		- GM_j*(xold_pl - xold_j)/(posj_pl**3) - GM_sat*(xold_pl - xold_sat)/(possat_pl**3) &
                - GM_ur*(xold_pl - xold_ur)/(posur_pl**3) - GM_ne*(xold_pl - xold_ne)/(posne_pl**3)
		
        	!coordenadas de plutão pelo método de verlet
        	y_pl = 2*yold_pl - yi_pl + ay_pl*(dt**2)
        	x_pl = 2*xold_pl - xi_pl + ax_pl*(dt**2)
		
		!atualização das variáveis para cada planeta respectivamente
        	yi_me = yold_me
       		yold_me = y_me
       	 	xi_me = xold_me
        	xold_me = x_me

		yi_v = yold_v
        	yold_v = y_v
        	xi_v = xold_v
        	xold_v = x_v
	
		yi_ter = yold_ter
        	yold_ter = y_ter
        	xi_ter = xold_ter
        	xold_ter = x_ter

		yi_ma = yold_ma
        	yold_ma = y_ma
        	xi_ma = xold_ma
        	xold_ma = x_ma

		yi_j = yold_j
        	yold_j = y_j
        	xi_j = xold_j
        	xold_j = x_j
	
		yi_sat = yold_sat
       	 	yold_sat = y_sat
        	xi_sat = xold_sat
        	xold_sat = x_sat

		yi_ur = yold_ur
        	yold_ur = y_ur
        	xi_ur = xold_ur
       		xold_ur = x_ur

		yi_ne = yold_ne
        	yold_ne = y_ne
        	xi_ne = xold_ne
        	xold_ne = x_ne
	
		yi_pl = yold_pl
        	yold_pl = y_pl
        	xi_pl = xold_pl
        	xold_pl = x_pl

        	tempo = tempo + dt
    end do
    close(13)
end program planetas
