c----- Code to simulate the electronic specific heat of solids , cvt.txt file contains the data for plotting

        program elec
        implicit double precision (a-h,o-z)
        parameter (N1=1000)
        dimension Cv(N1),T(N1)
        external f,simp
        N=N1
        T_l=0.1
        t_h=0.3
        dT=t_h-T_l
        dT=dT/N1 
        do i =1,N1
        T(i)=T_l+(i-1)*dT 
        end do 
        open(10,file="cvt.txt",status="replace")
        do i=1,N
        Cv(i)=simp(1.0d0/(T(i)+dT))-simp((1/(T(i)-dT)))
        Cv(i)=Cv(i)/(2*dT)
        write(10,*)T(i),Cv(i)
        end do 
        stop
        end 
        double precision function simp(beta)
        implicit double precision (a-h,o-z)
        parameter(N=10000)
        simp=0
        a=0.0d0
        b=11.0d0
        h=(b-a)/real(N)
        simp=simp+f(a,beta)+f(b,beta)
        do i =1,N-1
        if(mod(i,2).eq.0) then 
        simp=simp+2*f(a+i*h,beta)
        else 
        simp =simp + 4*f(a+i*h,beta)
        end if 
        end do
        simp =simp*h/3.0d0 
        return 
        end 
        double precision function f(ep,beta)
        implicit double precision (a-h,o-z)
        f=ep**(1.50d0)
        z=exp(beta*(ep-1))+1.0d0
        f=f/z
        return 
        end 