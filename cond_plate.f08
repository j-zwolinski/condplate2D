program thermal
implicit none

real,allocatable :: plate(:,:),previous(:,:),diff(:,:)
integer :: i,j
integer :: flag,outfile
integer :: nrow,ncol

open(newunit=outfile,file='thermal_output',status='replace',iostat = flag)
if(flag /= 0)stop "error opening output file"

write(*,*)"Enter the number of rows and columns"
read(*,*)nrow,ncol

allocate(plate(nrow,ncol),stat=flag)
if(flag /= 0)stop "error allocating plate array"

allocate(previous(nrow,ncol),stat=flag)
if(flag /= 0)stop "error allocating previous array"

allocate(diff(nrow,ncol),stat=flag)
if(flag /= 0)stop "error allocating diff array"



plate = 50.

do i = 1,nrow
    do j = 1,ncol
        if((i == 1) .or. (i == nrow) .or. (j == 1) .or. (j == ncol))then
            plate(i,j) = 0
        endif
    enddo
enddo

plate(3,8) = 100.

do i=1,nrow
    write(outfile,*)(plate(i,j),j=1,10)
enddo

do
    write(outfile,'(//)')
    previous = plate
    
    do i = 2,nrow
        do j = 2,ncol
            if((i == 3) .and. (j == 8))then
                cycle
            else
                plate(i,j) = (plate(i+1,j) + plate(i-1,j) + &
                    plate(i,j+1) + plate(i,j-1)) / 4.
            endif
        enddo
    enddo !end do i
    diff = abs(previous - plate)
    
    do i=1,nrow
        write(outfile,*)(plate(i,j),j=1,ncol)
    enddo
    write(outfile,'(//)')
    
    if(maxval(diff) < 0.01)exit
    
enddo ! end while loop


                    

end program thermal
