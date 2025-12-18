c- this code is to simulate the that for a randomwalker , with step size 1 with an equal probability , the mean sqaure displacement is equal to time step 
        program random_walker
        parameter (N=1000,Nsam=1000)
        dimension x(N,Nsam),A1(N),A2(N)
        do i =1,Nsam
            do j =1,N
                x(j,i)=0
            end do 
            A1(i)=0
            A2(i)=0
        end do
        do j=1,Nsam
            do i =2,N
                xk=rand()
                
                if(xk.le.0.5) then
                    x(i,j)=x(i-1,j)+1
                else 
                    x(i,j)=x(i-1,j)-1 
                end if 
            end do 
        end do 
        i1=50
        do i=1,N
            do j=1,Nsam
                A1(i)=A1(i)+x(i,j)
                A2(i)=A2(i)+x(i,j)**2
            end do  
            A2(i)=A2(i)/Nsam-(A1(i)/Nsam)**2
        end do 
        open(10,file="rw1.txt",status="unknown")
        open(20,file="rw2.txt",status="unknown")
        do i =1,N
            write(20,*)(i-1),A2(i)
        end do 
        do i =1,Nsam
            write(10,*)x(50,i)
        end do 
        stop
        end 
