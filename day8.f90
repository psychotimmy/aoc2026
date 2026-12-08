program day8
  use iso_fortran_env
  implicit none
  integer :: info
  integer(int64) :: bpos,idx,passpos,passlen,epos,elen
  character(len=80) :: lines(3)
  character(len=2000) :: longstr,extract
  character :: letter,getletter

  write(*,*)"Advent of Code 2026 day 8, parts 1 and 2"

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
  write(*,*)""
  write(*,'(a)',advance='no')" Part 1 respun: The password is "
  do bpos=passpos,passpos+passlen-1
    letter=getletter(lines(1),bpos)
    write(*,'(a)',advance='no') letter
  end do
  write(*,*)""
  write(*,*)""
  write(*,'(a)',advance='no')" Part 2: The password is "
  passpos=passpos+100000000000000_int64
  do bpos=passpos,passpos+passlen-1
    letter=getletter(lines(1),bpos)
    write(*,'(a)',advance='no') letter
  end do
  write(*,*)""

end program day8

recursive character function getletter(seed,atpos) result(letter)
  use iso_fortran_env
  implicit none
  character(len=80),intent(in) :: seed
  integer(int64),intent(inout) :: atpos

  integer(int64) :: n,nstart,ourpos,posoff,newpos

! If we're within the seed, then return the letter at position atpos+1
  if (atpos<=len_trim(seed)) then 
    letter=seed(atpos:atpos)
    return
  end if

! Subtract the length of the seed from atpos to get ourpos
  ourpos=atpos-len_trim(seed)

! We know that after the nth iteration of string building, the
! length of the string will be len_trim(seed)+n(n+1)/2, where n(n+1)/2 is
! a triangular number. Therefore, ourpos*2 <= n*n+n  which is larger than n*n,
! and n < sqrt(ourpos*2). Set n to be the number of iterations
! required.
  n=floor(sqrt(real(ourpos*2)))

! Ensure we don't undershoot the number of iterations required (we may be on
! the next row of the triangle)
  if (n*(n+1)/2 < ourpos) n=n+1

! Set the start point in this iteration (triangle row). 
! This is the end point of row below n, plus 1 point
  nstart=n*(n-1)/2 + 1
! 
  posoff=ourpos-(nstart+1)
  newpos=2*(n-1)-posoff

  letter=getletter(seed,newpos)

end function getletter
