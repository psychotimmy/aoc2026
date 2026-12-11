program day11p1
  use iso_fortran_env
  implicit none
  integer :: info,num,step
  integer(int64) :: acc
  character(len=80) :: prog(200)

  write(*,*)"Advent of Code 2026 day 11, part 1"

! Read the program
  open(10,file="day11in.txt")
  num=0
  do
    read(10,'(a)',iostat=info) prog(num+1)
    if (info<0) exit
    num=num+1
  end do
  close(10)

! Run the program
  acc=2026
  do step=1,num
    call run(prog(step),acc)
  end do

  write(*,*)""
  write(*,*)"Part 1: The location of pi is ",acc

end program day11p1

subroutine parse(str,op1,op2,opr)
  implicit none
  character(len=80),intent(inout) :: str
  character(len=80),intent(out) :: op1,op2,opr

  str=str(index(str,'=')+2:)
  op1=trim(str(1:index(str,' ')-1))
  str=str(index(str,' ')+1:)
  opr=trim(str(1:index(str,' ')-1))
  str=str(index(str,' ')+1:)
  op2=trim(str(1:index(str,' ')-1))

end subroutine parse

subroutine convertops(op1,op2,acc,v1,v2)
  use iso_fortran_env
  implicit none
  character(len=80),intent(in) :: op1,op2
  integer(int64),intent(in) :: acc
  integer(int64),intent(out) :: v1,v2

  if (op1=='acc') then
    v1=acc
  else
    read(op1,'(i16)') v1
  end if
  if (op2=='acc') then
    v2=acc
  else
    read(op2,'(i16)') v2
  end if

end subroutine convertops

subroutine run(code,acc)
  use iso_fortran_env
  implicit none
  character(len=80),intent(in) :: code
  integer(int64),intent(inout) :: acc

  integer :: cp
  integer(int64) :: v1,v2
  logical :: ctrue
  character(len=80) :: str,op1,opr,op2

  str=code
! Check for a conditional
  ctrue=.true.
  if (scan(str,'if') > 0) then
    ! Deal with the conditional
    str=str(index(str,'if')+2:)
    call parse(str,op1,op2,opr)

    ! Convert operands to int64s
    call convertops(op1,op2,acc,v1,v2)

    ! Only allowable comparisons are > and <
    if (opr=='>') then 
      ctrue=(v1>v2)
    else
      ctrue=(v1<v2)
    end if

    ! Set str to be the instruction (not used if conditional evaluated false)
    str=code(1:index(code,'if')-1)
  end if

! If there was no conditional or it has evaluated to .true., parse the step
! and evaluate it

  if (ctrue) then
    call parse(str,op1,op2,opr)

  ! Convert operands to int64s
    call convertops(op1,op2,acc,v1,v2)

  ! Only allowable operators are + and -
    if (opr=='+') then 
      acc=v1+v2
    else
      acc=v1-v2
    end if
  end if

end subroutine run
