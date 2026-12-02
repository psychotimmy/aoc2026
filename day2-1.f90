program day2p1
  implicit none
  integer :: info,idxp,idxw,pos,distance
  character(len=1) :: waypoint,position
  character(len=12) :: sequence

  write(*,*)"Advent of Code 2026 day 2, part 1"

! Set up a sequence so we can determine the distance between any
! 2 waypoints. The initial waypoint is always 'r'.
  sequence="roygbvroygbv"

! Read the robot's program tape as a formatted stream of waypoints
! As the last character read is EOF, the distance between the last real 
! waypoint and EOF is 0 (as EOF is not in our waypoint sequence), 
! therefore no special handling is required.
  position="r"
  distance=0
  pos=1
  open(10,access='stream',form='formatted',file="day2in.txt")
  do
    read(10,'(a)',pos=pos,iostat=info) waypoint
    if (info<0) exit
!   Get the index for our current position from the start of sequence
    idxp=index(sequence,position)
!   Get the index for the waypoint that's after our current position
    idxw=index(sequence(idxp+1:),waypoint)
!   The distance travelled will be idxw
    distance=distance+idxw
!   Store our new position and advance the robot's program 1 character
    position=waypoint
    pos=pos+1
  end do
  close(10)

  write(*,*)""
  write(*,*)"The distance travelled by the robot is ",distance

end program day2p1
