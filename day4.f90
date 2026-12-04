program day4
  implicit none
  integer :: info,num,bc,total1,total2,mininstseq
  character(len=16) :: barcodes(4010)
  character(len=65000) :: bigbarcode

  write(*,*)"Advent of Code 2026 day 4, parts 1 and 2"

! Read the list of barcodes
  open(10,file="day4in.txt")
  num=0
  bigbarcode=""
  do
    read(10,'(a)',iostat=info) barcodes(num+1)
    if (info<0) exit
    bigbarcode=bigbarcode(1:len_trim(bigbarcode))// & 
               barcodes(num+1)(1:len_trim(barcodes(num+1)))
    num=num+1
  end do
  close(10)

! Process each individual barcode - part 1
  total1=0
  do bc=1,num
    total1=total1+mininstseq(barcodes(bc),len_trim(barcodes(bc)))
  end do

! Process the big barcode - part 2
  total2=mininstseq(bigbarcode,len_trim(bigbarcode))

  write(*,*)""
  Write(*,*)"Part 1: Minimum number of instructions required is",total1
  write(*,*)""
  Write(*,*)"Part 2: Minimum number of instructions required is",total2

end program day4

integer function mininstseq(barcode,length)
  implicit none
  integer,intent(in) :: length
  character(len=length),intent(in) :: barcode
  integer :: stepsize,pos1,pos2,pos3
  character(len=length) :: tempbarcode
  character(len=2000) :: chunk1,chunk2
  character(len=6) :: colours="roygbv"
  integer :: l1,minsteps
  logical :: match,compare

! The minimum size of an instruction sequence will always be the number 
! of distinct characters from "roygbv" that are present in the barcode.

  minsteps=0
  do l1=1,6
    minsteps=minsteps+(scan(barcode,colours(l1:l1))>0 ? 1:0)
  end do

! If minsteps is still zero then we have a barcode of all ?s - skip the
! rest of this function and return 1.

  if (minsteps==0) then
    mininstseq=1
  else

    do stepsize=minsteps,length
!     Check for a barcode of length stepsize - answer is always stepsize
!     (also traps the case where barcode length is 1 - not in my puzzle input)
      if (length==stepsize) then
        mininstseq=length
        exit
      end if
!     Otherwise get the first chunk of the barcode to compare with the next
!     chunk until we reach the end of the barcode. As we may need to update 
!     the barcode depending on wildcards used, make a copy of it first.
      tempbarcode=barcode 
      pos1=1
!     Assume we will get a match for this stepsize
      match=.true.
      do
!       If pos1 >= length of the barcode we've finished
        if (pos1 >= length) exit
!       Otherwise get the two chunks to compare
        pos2=pos1+stepsize
!       If pos2 is greater than the length of the barcode we've finished
!       as there's no chunk2 to compare chunk1 with
        if (pos2>length) exit
!       Set up chunk 1
        chunk1(1:)=tempbarcode(pos1:pos2-1)
!       Ensure that we won't run off the end of the barcode in the second chunk
        pos3=((pos2+stepsize)>length ? length:pos2+stepsize)
!       Set up chunk 2
        chunk2(1:)=tempbarcode(pos2:pos3)
!       Pad the end of chunk2 with enough ?s so we can more easily compare
!       chunks of different lengths.
        chunk2=trim(chunk2(1:stepsize))//repeat('?',stepsize)
        if (compare(chunk1,len_trim(chunk1),chunk2,len_trim(chunk2))) then
!         There's a match, so move pos1 to pos2 and repeat, after fixing
!         any wildcards we may have used to get the match into barcode
          do l1=1,len_trim(chunk1)
            if ((chunk2(l1:l1)=='?').and. &
                (chunk1(l1:l1)/='?').and. &
                (pos2+l1-1<=length)) then
              tempbarcode(pos2+l1-1:pos2+l1-1)=chunk1(l1:l1)
            end if
          end do
          pos1=pos2
        else
!         No match found, so abandon this stepsize
          match=.false.
          exit
        end if
      end do
!     If we have a match, then we've found the minimum instruction sequence.
!     There will always be a match as the largest possible instruction sequence
!     is simply the length of the whole barcode.
      if (match) then
        mininstseq=stepsize
        exit
      end if
    end do
  end if
  
end function mininstseq

logical function compare(str1,len1,str2,len2)
  implicit none
  integer,intent(in) :: len1,len2
  character(len=len1),intent(in) :: str1
  character(len=len2),intent(in) :: str2
  integer :: l1

  compare=.true.

  compareblock:block
  do l1=1,len1
    ! A wildcard either side means that the characters match
    if ((str1(l1:l1)/='?').and.(str2(l1:l1)/='?')) then
      if (str1(l1:l1)/=str2(l1:l1)) then
        ! No point checking further - exit the compareblock
        compare=.false.
        exit compareblock
      end if
    end if
  end do

  end block compareblock

end function compare
