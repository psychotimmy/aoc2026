module graph
  type vertex
    integer :: adjacent(4)
    integer :: numadj
  end type vertex

  type(vertex) :: square(2000)

end module graph

program day6p1
  use graph
  implicit none
  integer :: info,idx,jdx,m,n(4),corner(4),plen(3),adjcornerlen
  integer,allocatable :: vset(:,:)
  character(len=80) :: vertexdata

  write(*,*)"Advent of Code 2026 day 6, part"

! Initialise the graph
  do idx=1,2000
    square(idx)%adjacent=0
    square(idx)%numadj=0
  end do

! Read the list of vertices and connections from the file and add to graph
  open(10,file="day6in.txt")
  do
    read(10,'(a)',iostat=info) vertexdata
    if (info<0) exit

    ! Parse the vertexdata into something usable
    call parsev(vertexdata,m,n)

    ! Add this data to the graph, ensuring that both directions are added,
    ! i.e. m -> n(x) and n(x) -> m
    call addtograph(m,n)

  end do
  close(10)

! Find the four corners of the graph (these will have square(idx)%numadj == 2)

  jdx=1
  do idx=1,2000
    if (square(idx)%numadj==2) then
      corner(jdx)=idx
      jdx=jdx+1
    end if
  end do

! The distance between any two adjacent corners will be the same as the
! distance from all four corners to the centre vertex. Find this distance

  do jdx=1,2
    plen(jdx)=0
    call shortestpath(corner(1),corner(jdx+1),plen(jdx))
  end do

! One of the adjacent corners to corner(1) will have the shortest length found
  adjcornerlen=(plen(1)<=plen(2) ? plen(1):plen(2))

! Now find all paths from two corners of this length. The intersection of these
! sets (of adjcornerlen+1 elements) will be the central vertex of the square.

  allocate(vset(2,adjcornerlen+1))

  do idx=1,2
    call allpaths(corner(idx),adjcornerlen,vset,idx)
  end do

! Find the unique intersection vertex of the two sets
  intersection : block
  do idx=1,adjcornerlen+1
    do jdx=1,adjcornerlen+1
      if (vset(1,jdx)==vset(2,idx)) exit intersection
    end do
  end do
  end block intersection

  write(*,*) ""
  write(*,*) "Part 1: The central vertex of the square has id ",vset(1,jdx)

end program day6p1

subroutine allpaths(source,plen,output,cidx)
  use graph
  implicit none
  integer,intent(in) :: source,plen,cidx
  integer,intent(out) :: output(2,plen+1)

  integer :: idx,jdx,sdist,nextv,ptr,vtr
  integer :: pq(4000),visited(2000),dist(2000)
  logical :: empty,visit,queued

  pq=0
  visited=0
  dist=huge(1)

  ! Distance to the source is 0, insert into the priority queue, visited 0.
  dist(source)=0
  ptr=1
  pq(ptr)=source
  vtr=0

  ! Process the priority queue until empty
  do
     empty=.true.
     do idx=1,ptr
       if (pq(idx)>0) then
         empty=.false.
         exit
       end if
     end do
     if (empty) exit

!    Find the smallest entry on the queue
     sdist=huge(1)
     do idx=1,ptr
       if (pq(idx)>=1) then
         if (dist(pq(idx)) < sdist) then
           sdist=dist(pq(idx))
           nextv=pq(idx)
         end if
       end if
     end do

  !  Don't need to go any further if we're at 1 past the target distance
     if (sdist==plen+1) exit
  
  !  Add the nextv to the visited list
     vtr=vtr+1
     visited(vtr)=nextv

  !  Remove this vertex off the priority queue by setting it negative
     do idx=1,ptr
       if (pq(idx)==nextv) then 
         pq(idx)=-pq(idx)
         exit
       end if
     end do

  !  Add the connected entries onto the queue, set their distances
  !  to dist(nextv)+1 if not already visited.
     do idx=1,square(nextv)%numadj
       visit=.false.
       do jdx=vtr,1,-1
         if (visited(jdx)==square(nextv)%adjacent(idx)) then
           visit=.true.
           exit
         end if
       end do
       if (.not.visit) then
         queued=.false.
         do jdx=1,ptr
           if (abs(pq(jdx))==square(nextv)%adjacent(idx)) then
             queued=.true.
             exit
           end if
         end do
         if (.not.queued) then
           ptr=ptr+1
           pq(ptr)=square(nextv)%adjacent(idx)
           dist(pq(ptr))=dist(nextv)+1
         end if
       end if
     end do
  end do

! Return the set of vertices of plen distance from source
  jdx=0
  do idx=1,2000
    if (dist(idx)==plen) then
      jdx=jdx+1
      output(cidx,jdx)=idx
    end if
  end do

end subroutine allpaths

subroutine shortestpath(source,goal,plen)
  use graph
  implicit none
  integer,intent(inout) :: plen
  integer,intent(in) :: source,goal

  integer :: idx,jdx,sdist,nextv,ptr,vtr
  integer :: pq(4000),visited(2000),dist(2000)
  logical :: empty,visit,queued

  pq=0
  visited=0
  dist=huge(1)

  ! Distance to the source is 0, insert into the priority queue, visited 0.
  dist(source)=0
  ptr=1
  pq(ptr)=source
  vtr=0

  ! Process the priority queue until empty
  do
     empty=.true.
     do idx=1,ptr
       if (pq(idx)>0) then
         empty=.false.
         exit
       end if
     end do
     if (empty) exit

!    Find the smallest entry on the queue
     sdist=huge(1)
     do idx=1,ptr
       if (pq(idx)>=1) then
         if (dist(pq(idx)) < sdist) then
           sdist=dist(pq(idx))
           nextv=pq(idx)
         end if
       end if
     end do

  !  Don't need to go any further if we're at the goal vertex
     if (nextv==goal) exit
  
  !  Add the nextv to the visited list
     vtr=vtr+1
     visited(vtr)=nextv

  !  Remove this vertex off the priority queue by setting it negative
     do idx=1,ptr
       if (pq(idx)==nextv) then 
         pq(idx)=-pq(idx)
         exit
       end if
     end do

  !  Add the connected entries onto the queue, set their distances
  !  to dist(nextv)+1 if not already visited.
     do idx=1,square(nextv)%numadj
       visit=.false.
       do jdx=vtr,1,-1
         if (visited(jdx)==square(nextv)%adjacent(idx)) then
           visit=.true.
           exit
         end if
       end do
       if (.not.visit) then
         queued=.false.
         do jdx=1,ptr
           if (abs(pq(jdx))==square(nextv)%adjacent(idx)) then
             queued=.true.
             exit
           end if
         end do
         if (.not.queued) then
           ptr=ptr+1
           pq(ptr)=square(nextv)%adjacent(idx)
           dist(pq(ptr))=dist(nextv)+1
         end if
       end if
     end do
  end do

! Return the (shortest) distance from source to goal in plen
  plen=dist(nextv)

end subroutine shortestpath

subroutine parsev(vdata,m,n)
  implicit none
  character(len=80),intent(inout) :: vdata
  integer,intent(out) :: m,n(4)
  integer :: idx,pos

! Parse the data into the node that is connected to all others (m) and
! up to 4 connected nodes (n). There will always be at least 1 of these in
! the vdata input.

  pos=index(vdata,'-')
  read(vdata(1:pos-1),'(i8)') m

  n=0
  idx=1
  do
    vdata=vdata(pos+1:)
    pos=index(vdata,',')
    if (pos==0) then 
      read(vdata(1:len_trim(vdata)),'(i8)') n(idx)
      exit
    else
      read(vdata(1:pos-1),'(i8)') n(idx)
      idx=idx+1
    end if
  end do

end subroutine parsev

subroutine addtograph(m,n)
  use graph
  implicit none
  integer,intent(in) :: m,n(4)
  integer :: idx,jdx,kdx
  logical :: found

! Add the relationships m -> n(idx) to the graph

! Calculate idx - will always be at least 1, will not exceed 4
  do idx=1,4
    if (n(idx)==0) exit
  end do
  idx=idx-1

! Work through each n(jdx) and add to vertex square(m) if it's not present
  do jdx=1,idx
    found=.false.
    do kdx=1,square(m)%numadj
      ! Already have this n(jdx), mark it found and exit kdx loop
      if (square(m)%adjacent(kdx) == n(jdx)) then 
        found=.true.
        exit
      end if
    end do
    ! If we didn't find the n(jdx), add it to the vertex as adjacent
    if (.not.found) then
      square(m)%numadj=square(m)%numadj+1
      square(m)%adjacent(square(m)%numadj)=n(jdx)
    end if
  end do

! Now work through each square(n(jdx)) vertex and add m if it's not present
  do jdx=1,idx
    found=.false.
    do kdx=1,square(n(jdx))%numadj
      ! Already have m for this n(jdx), mark it found and exit kdx loop
      if (square(n(jdx))%adjacent(kdx) == m) then
        found=.true.
        exit
      end if
    end do
    ! If we didn't find the m, add it to the vertex as adjacent
    if (.not.found) then
      square(n(jdx))%numadj=square(n(jdx))%numadj+1
      square(n(jdx))%adjacent(square(n(jdx))%numadj)=m
    end if
  end do

end subroutine addtograph
