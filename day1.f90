program day1
  implicit none
  integer :: info,num,start,finish,total,containers(2000),tid(3,2),bid(3,2)

  write(*,*)"Advent of Code 2026 day 1, parts 1 and 2"

! Ensure containers array is zeroed
  containers=0

! Read the list of container ids from file
  open(10,file="day1in.txt")
  num=0
  do
    read(10,'(i8)',iostat=info) containers(num+1)
    if (info<0) exit
    num=num+1
  end do
  close(10)

! Sort the list in ascending order (small enough list for insertion sort)
  call insort(num,containers)

! Use the findloc intrinsic to find the last location of each container id 
! in the sorted array. Subtract last from first to get number of instances
! of that id. Set top results low, set bottom results high.

  tid=0
  bid=9999
  start=1
  do
    if (start>num) exit
    finish=findloc(containers,containers(start),1,back=.true.)
    total=finish+1-start

!   write(*,*)start,finish,total,containers(start)    

    call top3(tid,total,containers(start))
    call bottom3(bid,total,containers(start))

    start=finish+1
  end do

  write(*,*)""
  write(*,*)"Part 1"
  write(*,*)""
  write(*,*)"The three most common IDs are",tid(1,1),tid(2,1),tid(3,1)
  write(*,*)"Multiplied together gives",tid(1,1)*tid(2,1)*tid(3,1)
  write(*,*)""
  write(*,*)"Part 2"
  write(*,*)""
  write(*,*)"The three least common IDs are",bid(1,1),bid(2,1),bid(3,1)
  write(*,*)"Multiplied together gives",bid(1,1)*bid(2,1)*bid(3,1)

end program day1

subroutine top3(id,total,cid)
  implicit none
  integer,intent(inout) :: id(3,2)
  integer,intent(in) :: total,cid

!   Is this id in the top 3?
    if (id(1,2) < total) then
      id(3,2)=id(2,2)
      id(3,1)=id(2,1)
      id(2,2)=id(1,2)
      id(2,1)=id(1,1)
      id(1,2)=total
      id(1,1)=cid
    else if (id(2,2) < total) then
      id(3,2)=id(2,2)
      id(3,1)=id(2,1)
      id(2,2)=total
      id(2,1)=cid
    else if (id(3,2) < total) then
      id(3,2)=total
      id(3,1)=cid
    end if

end subroutine top3

subroutine bottom3(id,total,cid)
  implicit none
  integer,intent(inout) :: id(3,2)
  integer,intent(in) :: total,cid

!   Is this id in the botom 3?
    if (id(1,2) > total) then
      id(3,2)=id(2,2)
      id(3,1)=id(2,1)
      id(2,2)=id(1,2)
      id(2,1)=id(1,1)
      id(1,2)=total
      id(1,1)=cid
    else if (id(2,2) > total) then
      id(3,2)=id(2,2)
      id(3,1)=id(2,1)
      id(2,2)=total
      id(2,1)=cid
    else if (id(3,2) > total) then
      id(3,2)=total
      id(3,1)=cid
    end if

end subroutine bottom3

subroutine insort(num,list)
  implicit none
  integer,intent(in) :: num
  integer,intent(inout) :: list(num)
  integer :: temp,j,k

  do j=2,num
    temp=list(j)
    k=j-1
    do
      if (k<1) exit
      if (list(k)<temp) exit
      list(k+1)=list(k)
      k=k-1
    end do
    list(k+1)=temp
  end do

end subroutine insort
