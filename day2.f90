program day2
  implicit none
  integer :: info,idx,distance1,distance2,l1,proglen,waycount(6)
  character :: waypoint
  character(len=6) :: farsequence
  character(len=1000) :: prog,temp

  write(*,*)"Advent of Code 2026 day 2, parts 1 and 2"

! Read in the program
  open(10,file="day2in.txt")
  read(10,'(a)',iostat=info) prog
  close(10)

! Store the program length
  proglen=len(trim(prog))

! Run the program with the original input (Part 1)
  call runprog(prog,proglen,distance1)

! Re-arrange program so that it is in blocks of furthest possible distance order
! i.e. r,v,b,g,y,o

  waycount=0
! Count the number of each letter in the program
! Start with r, then go backwards to o
  farsequence="rvbgyo"
  do l1=1,6
    waypoint=farsequence(l1:l1)
    temp=prog(1:proglen)
    do
      idx=index(temp,waypoint)
      ! index returns 0 if waypoint not found
      if (idx==0) exit
      waycount(l1)=waycount(l1)+1
      temp=temp(idx+1:)
    end do
  end do

! Create the new program - the waypoints are in the correct order in
! waycount()
  prog=""
  idx=1
  do l1=1,6
    ! Ignore any waypoints that are not in the program   
    if (waycount(l1) > 0) then
      prog(idx:)=repeat(farsequence(l1:l1),waycount(l1))
      idx=idx+waycount(l1)
    end if
  end do

! Run the new program (Part 2)
  call runprog(prog,proglen,distance2)

  write(*,*)""
  write(*,*)"Part 1: The distance travelled by the robot is ",distance1
  write(*,*)"Part 2: The distance travelled by the robot is ",distance2

end program day2

subroutine runprog(prog,proglen,distance)
  implicit none
  character(len=1000),intent(in) :: prog
  integer,intent(in) :: proglen
  integer,intent(out) :: distance

  character :: position,waypoint
  integer :: idxp,idxw,pos

! Set up a sequence so we can determine the distance between any
! 2 waypoints. The initial waypoint is always 'r'.
  character(len=12) :: sequence="roygbvroygbv"

! Execute the robot's program, starting from a waypoint labelled "r"
  position="r"
  distance=0
  do pos=1,proglen
    waypoint=prog(pos:pos)
!   Get the index for our current position from the start of sequence
    idxp=index(sequence,position)
!   Get the index for the waypoint that's after our current position
    idxw=index(sequence(idxp+1:),waypoint)
!   The distance travelled will be idxw
    distance=distance+idxw
!   Store our new position
    position=waypoint
  end do

end subroutine runprog
