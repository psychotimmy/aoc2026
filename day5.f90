module microw

! Puzzle has 6 different kinds of button operations - opcodes 1 to 6
  type bkind
    integer :: opcode,value1,value2
  end type bkind

end module microw

program day5
  use microw
  implicit none

! The number of different buttons on the microwave 
  type(bkind) :: microwave(9)

  character(len=80) :: buttons
  integer :: num,nb,button(3),b1,b2,b3,display,pos,res1,res2,res3
  integer :: result(10000),newresult(10000)

  write(*,*)"Advent of Code 2026 day 5, parts 1 and 2"

! Read the list of buttons
  open(10,file="day5in.txt")
  read(10,'(a)') buttons
  close(10)

! Determine how many buttons are on the microwave 
  pos=0
  nb=0
  do
    call split(buttons,'[',pos)
    if (pos>len(buttons)) exit
    nb=nb+1
  end do

! Create the microwave's buttons from the input
  call makepanel(microwave,nb,buttons)

! Part 1
! Press all the buttons up to 3 times, store the results in result array ...
! e.g. if we get 123, then result(123)=123 as this makes it easy to calculate
! the sum of all possible (unique) display values at the end

  result=0
  do b1=1,nb
    ! Single button presses
    button(1)=b1
    display=0
    call dopress(button,1,display,microwave,nb)
    ! Check that we haven't exceeded the bounds of the result array
    if (display>10000) stop 10000
    result(display)=display
    do b2=1,nb
      ! Two button presses
      button(2)=b2
      display=0
      call dopress(button,2,display,microwave,nb)
      ! Check that we haven't exceeded the bounds of the result array
      if (display>10000) stop 10000
      result(display)=display
      do b3=1,nb
        ! Three button presses
        button(3)=b3
        display=0
        call dopress(button,3,display,microwave,nb)
        ! Check that we haven't exceeded the bounds of the result array
        if (display>10000) stop 10000
        result(display)=display
      end do
    end do
  end do

  res1=sum(result)

! Part 2
! Start from the result array above and count the non-zero results. For each
! non zero result press all of the buttons once and store the result if it
! is less than 10,000 in the result array. Count the number of non-zero 
! results again. If there is the same number, we've finished. If not, go round
! the loop again with just the newly found results.

  do
    newresult=0
    res2=0
    do b1=1,10000
      if (result(b1)>0) then 
        res2=res2+1
        ! Press all the buttons for this value, record results in newresult
        do b2=1,nb
          button(1)=b2
          display=result(b1)
          call dopress(button,1,display,microwave,nb)
          if (display < 10000) newresult(display)=display
        end do
      end if
    end do
    !write(*,*)"There were ",res2," distinct values at the start of this pass"
    res3=0
    do b3=1,10000
      if (result(b3)==0) result(b3)=newresult(b3)
      if (result(b3)>0) res3=res3+1
    end do
    !write(*,*)"There are now ",res3," distinct values"
    if (res2==res3) exit
  end do

  res2=sum(result)

  write(*,*)""
  write(*,*)"Part 1: Sum of numbers reached in up to 3 presses:",res1
  write(*,*)""
  write(*,*)"Part 2: Sum of numbers reached in any number of presses:",res2

end program day5

subroutine makepanel(microwave,n,buttons)
  use microw
  implicit none
  integer,intent(in) :: n
  character(len=80),intent(inout) :: buttons
  type(bkind),intent(out) :: microwave(9)

  integer :: idx,lhs

! Parse the string of buttons and convert to opcodes and values for the
! microwave's panel. Opcodes 1 - 3 have one value, opcode 4 2 and opcodes 5 & 6
! have none.

  lhs=0
  do idx=1,n
    call split(buttons,'[',lhs)
    if (lhs>len(buttons)) exit

    if (buttons(lhs+2:lhs+2 )== ']') then
      microwave(idx)%opcode=1
      read(buttons(lhs+1:lhs+1),'(i1)') microwave(idx)%value1
      microwave(idx)%value2=0
    else if (buttons(lhs+1:lhs+1) == '*') then
      microwave(idx)%opcode=2
      read(buttons(lhs+2:lhs+2),'(i1)') microwave(idx)%value1
      microwave(idx)%value2=0
    else if (buttons(lhs+1:lhs+1) == '/') then
      microwave(idx)%opcode=3
      read(buttons(lhs+2:lhs+2),'(i1)') microwave(idx)%value1
      microwave(idx)%value2=0
    else if (buttons(lhs+3:lhs+3) == '>') then
      microwave(idx)%opcode=4
      read(buttons(lhs+1:lhs+1),'(i1)') microwave(idx)%value1
      read(buttons(lhs+4:lhs+4),'(i1)') microwave(idx)%value2
    else if (buttons(lhs+1:lhs+1) == 'o') then
      microwave(idx)%opcode=5
      microwave(idx)%value1=0
      microwave(idx)%value2=0
    else if (buttons(lhs+1:lhs+1) == 'b') then
      microwave(idx)%opcode=6
      microwave(idx)%value1=0
      microwave(idx)%value2=0
    else
      write(*,*)"Bad button!"
      stop 8
    end if
  end do
    
end subroutine makepanel

subroutine dopress(button,numb,display,microwave,n)
  use microw
  implicit none
  integer,intent(in) :: numb, button(numb), n
  integer,intent(inout) :: display
  type(bkind),intent(in) :: microwave(9)

  integer :: idx,l1,temp
  character :: v1,v2
  character(len=8) :: str
   
  do idx=1,numb
    !write(*,'(2i4)',advance='no') button(idx),microwave(button(idx))%opcode
    select case (microwave(button(idx))%opcode)
      case(1)
        display=display*10+microwave(button(idx))%value1
      case(2)
        display=display*microwave(button(idx))%value1
      case(3)
        display=display/microwave(button(idx))%value1
      case(4)
        ! Substitute any digits that match v1 with v2
        ! Use internal Fortran writes and reads because why not ...
        write(v1,'(i1)') microwave(button(idx))%value1
        write(v2,'(i1)') microwave(button(idx))%value2
        write(str,'(i8)') display
        do l1=1,len_trim(str)
          if (str(l1:l1)==v1) str(l1:l1)=v2
        end do
        read(str,'(i8)') display
      case(5)
        ! Convert to octal
        temp=display
        display=0
        l1=1
        do
          if (temp<=0) exit
          display=display+l1*iand(maskr(3),temp)
          temp=shiftr(temp,3)
          l1=l1*10
        end do
      case(6)
        ! Backspace
        write(str,'(i8)') display
        ! Set display to 0 if it's just a backspace on a single digit
        if (len_trim(str)==1) then
          display=0
        else
          str=str(1:len_trim(str)-1)
          read(str,'(i8)') display
        end if
      case default
        write(*,*)"Bad opcode!"
        stop 8
    end select
  end do

end subroutine dopress
