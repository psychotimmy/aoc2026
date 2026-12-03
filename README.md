# Advent of Code 2026
Advent of Code 2026 in Modern Fortran. Solutions use gfortran 16.2.0 and hence may use some Fortran 2023 constructs. A Raspberry Pi 4B running Raspberry PiOS (Debian Trixie) was used for the puzzles.

**gfortran -O3 -o** *file* *file.f90* to compile.

## Notes

**Day 1** A relatively gentle introduction to the year. I dusted off my insertion sort subroutine from previous events and used it to order the list of container ids (there's only a few hundred of them, with repeated ids, so this method works well enough). The findloc() intrinsic function is then used to work out the number of times an id is repeated by working through the ordered list. It was as easy to cut and paste the top3 subroutine from part 1 to make the bottom3 subroutine required by part 2 as to generalise the top3 subroutine. The resulting code finds the answer for both parts in 0.015s.

**Day 2** I originally did part 1 using a Fortran formatted stream file, which took 0.025s to execute (day2-1.f90). Having seen part 2, it made sense to change this to read the program data into an array and then process it twice - once with the original program data for part 1 and then with the rearranged program data for part 2. Part 2 tripped me up for a little while as I'd not figured out the correct sequence for ensuring that the transition between different waypoints at the end of each block was the furthest distance. The sample puzzle data helped me to figure out where I'd gone wrong. The combined program (day2.f90) takes 0.006s to calculate the answers for parts 1 and 2 - I'm somewhat surprised how relatively inefficient reading a file as a stream seems to be. 

**Day 3** An entertaining grid problem. I decided to play around with allocatable arrays and found a use for complex numbers in the second part of the puzzle. (The solution doesn't need them, but they helped keep my thinking straight while performing the rotations required). The Modern Fortran conditional expression (?) operator is also used. Part 2 was fiddly, and the test cases given were useful for ensuring that I'd spotted the gotchas before running the puzzle input, for example, a # on the grid is not counted as a square in it's own right. Both parts run in 0.049s.
