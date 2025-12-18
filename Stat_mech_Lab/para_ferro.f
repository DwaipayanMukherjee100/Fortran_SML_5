        program mag
        parameter(p=0.8,N=10000)
c ----- A code to simulate the Magnetization and Magnetization enery of a 1d lattice filled with electrons having a p probability of being spin up 
        dimension x(N)
        k=1
        do i =1,N
        x(i)=1
        xk=rand()
        if(xk.gt.p) then 
        x(i)=-1
        k=k+1
        end if
        end do 
        x(1)=1
        x(N)=1
        xM=x(i)+x(N)
        E=1.0
        do i =2,N-1
            xM=xM+real(x(i))
            E=E+x(i)*x(i-1)

        end do 
        E=-E/N 
        xM=xM/real(N)
        write(*,*)E,xM,k
        stop 
        end 