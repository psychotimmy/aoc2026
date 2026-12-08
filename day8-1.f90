program day8p1
  implicit none
  integer :: info,idx,passpos,passlen,epos,elen
  character(len=80) :: lines(3)
  character(len=2000) :: longstr,extract

  write(*,*)"Advent of Code 2026 day 8, part 1"

! Read the seed, password position and length, convert to something useful
  open(10,file="day8in.txt")
  idx=1
  do 
    read(10,'(a)',iostat=info) lines(idx)
    if (info<0) exit
    lines(idx)=lines(idx)(index(lines(idx),":")+2:)
    if (idx==2) read(lines(idx),'(i8)') passpos
    if (idx==3) read(lines(idx),'(i8)') passlen
    idx=idx+1
  end do
  close(10)

  longstr=lines(1)
  epos=1
  elen=0

  do
     if (len_trim(longstr)>=passpos+passlen) exit
     extract=longstr(epos+elen:epos+elen)
     do idx=epos+elen-1,epos,-1
       extract=extract(1:len_trim(extract))//longstr(idx:idx)
     end do
     longstr=longstr(1:len_trim(longstr))//extract(1:len_trim(extract))
     epos=epos+1
     elen=elen+1
  end do

  write(*,*)""
  write(*,*)"Part 1: The password is ",longstr(passpos:passpos+passlen-1)

! Part 2 - The naive approach taken for part 1 won't work, however, there
! must be some mathematical pattern that will help ...

end program day8p1
