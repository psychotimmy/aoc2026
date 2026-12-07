module mapmodule

  type mapkind
    character(len=16) :: label
    complex :: coord
  end type mapkind

  type(mapkind) :: map(850)
  integer :: mapentry

end module mapmodule

program day7p1
  use mapmodule
  implicit none
  integer :: info,num,seen,idx
  character(len=80) :: ins(850)

  write(*,*)"Advent of Code 2026 day 7, part 1"

! Read the instructions from the file
  open(10,file="day7in.txt")
  num=0
  do
    read(10,'(a)',iostat=info) ins(num+1)
    if (info<0) exit
    num=num+1
  end do
  close(10)

! Deal with all the 'is at' instructions
  mapentry=0
  call decode_isat(ins,num)

! Deal exhaustvely with the "is from" & "is between instructions until 
! only SHOVEL is left ... or we are unable to resolve any of the others(!)

  do
    seen=mapentry
    call decode_isfrom(ins,num)
    call decode_isfromrev(ins,num)
    call decode_between(ins,num)
    if (mapentry==seen) exit 
  end do

  do idx=1,mapentry
    if (map(idx)%label(1:6)=="SHOVEL") then
      write(*,*)""
      write(*,*)"Part 1 : Co-ordinates for the SHOVEL are ",map(idx)%coord
      exit
    end if
  end do

end program day7p1

subroutine decode_isfromrev(ins,n)
  use mapmodule
  implicit none

  character(len=80),intent(inout) :: ins(850)
  integer,intent(in) :: n

  integer :: idx,jdx,x,y
  character(len=16) :: from
  character(len=80) :: str

  do idx=1,n
    str=ins(idx)
    if (index(str,"from") /= 0) then
      from=str(1:index(str," is")-1)
      do jdx=1,mapentry
        if (map(jdx)%label(1:len_trim(map(jdx)%label)) == &
            from(1:len_trim(from))) then
          mapentry=mapentry+1
          map(mapentry)%label=str(index(str,"from ")+5:)
          read(str(index(str,'is ')+3:index(str,' from')-1),*) x,y
          map(mapentry)%coord=complex(-x,-y)+map(jdx)%coord
          ins(idx)=""
        end if
      end do
    end if
  end do

end subroutine decode_isfromrev

subroutine decode_isfrom(ins,n)
  use mapmodule
  implicit none

  character(len=80),intent(inout) :: ins(850)
  integer,intent(in) :: n

  integer :: idx,jdx,x,y
  character(len=16) :: from
  character(len=80) :: str

  do idx=1,n
    str=ins(idx)
    if (index(str,"from") /= 0) then
      from=str(index(str,"from ")+5:)
      do jdx=1,mapentry
        if (map(jdx)%label(1:len_trim(map(jdx)%label)) == &
            from(1:len_trim(from))) then
          mapentry=mapentry+1
          map(mapentry)%label=str(1:index(str,' ')-1)
          read(str(index(str,'is ')+3:index(str,' from')-1),*) x,y
          map(mapentry)%coord=complex(x,y)+map(jdx)%coord
          ins(idx)=""
        end if
      end do
    end if
  end do

end subroutine decode_isfrom

subroutine decode_between(ins,n)
  use mapmodule
  implicit none

  character(len=80),intent(inout) :: ins(850)
  integer,intent(in) :: n

  integer :: idx,jdx,x,y,lhsp,rhsp
  character(len=16) :: lhs,rhs
  character(len=80) :: str

  do idx=1,n
    str=ins(idx)
    if (index(str,"between") /= 0) then
      lhs=str(index(str,"between ")+8:index(str," and")-1)
      rhs=str(index(str,"and ")+4:len_trim(str))
      lhsp=0
      rhsp=0
      do jdx=1,mapentry
        if (map(jdx)%label(1:len_trim(map(jdx)%label)) == &
            lhs(1:len_trim(lhs))) then
          lhsp=jdx
        end if
        if (map(jdx)%label(1:len_trim(map(jdx)%label)) == &
            rhs(1:len_trim(rhs))) then
          rhsp=jdx
        end if
      end do
      if ((lhsp>0).and.(rhsp>0)) then
        mapentry=mapentry+1
        map(mapentry)%label=str(1:index(str,' ')-1)
        map(mapentry)%coord=(map(lhsp)%coord+map(rhsp)%coord)/2
        ins(idx)=""
      end if
    end if
  end do

end subroutine decode_between

subroutine decode_isat(ins,n)
  use mapmodule
  implicit none
  character(len=80),intent(inout) :: ins(850)
  integer,intent(in) :: n

  integer :: idx,x,y

  do idx=1,n
    if (index(ins(idx),"is at") /= 0) then
      mapentry=mapentry+1
      map(mapentry)%label=ins(idx)(1:index(ins(idx),' ')-1)
      ins(idx)=ins(idx)(index(ins(idx),'at ')+3:)
      read(ins(idx)(1:),*) x,y
      map(mapentry)%coord=complex(x,y)
      ins(idx)=""
    end if
  end do

end subroutine decode_isat
