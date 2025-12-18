c --- code to simulate phononic specific heat of solids 
        implicit double precision (a-h,o-z)
        parameter(N=9000)
        dimension T(N),Beta(N),E(N),Cv(N),Z(N)
        external z1 
        T_low=0.15
        dt=1.0d0/3000
        do i=1,N
            T(i)=i*dt+T_low
            Beta(i)=1.0d0/T(i)
            Z(i)=log(z1(Beta(i)))
        end do 
        do i =2,N-1
            E(i)=-3.0d0*(Z(i+1)-Z(i-1))/(Beta(i+1)-Beta(i-1))
        end do 
        open(10,file="eins.txt",status="unknown")
        do i =3,N-2
            Cv(i)=(E(i+1)-E(i-1))/(T(i+1)-T(i-1))
            write(10,*) T(i),Z(i),E(i),Cv(i),Beta(i)
        end do 

        stop 
         end 
        double precision function z1(beta)
        implicit double precision (a-h,o-z)
        z1=0.0d0
        do i =0,50000
        z1=z1+exp(-beta*(i+0.50d0))
        end do 
        return 
        end 