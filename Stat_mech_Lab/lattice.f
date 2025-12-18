        program system
        parameter(N=10)
        dimension x(N,N)
c-  This code is to simulate a 2d lattice with ech particle having p probability of being a conductive or non-conductive.
c-- another version of this code will be uploaded with an algorithm that detects system spanning clusters

        p=0.5
        do i =1,N
        do j =1,N
        x(i,j)=0.0
        xk=(rand())
        write(*,*) xk
        if(xk.le.p) then 
        x(i,j)=1
        end if 
        end do 
        end do 
        open(10,file="cond.txt",status="replace")
        open(20,file="ncond.txt",status="replace")
        do i=1,N
        do j=1,N 
        if(x(i,J).eq.0) then
        write(20,*) i,j 
        else
        write(10,*)i,j
        end if  
        end do  
        end do 
        stop 
        end 