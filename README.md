# Advent of Code 2026
Advent of Code 2026 in Modern Fortran. Solutions use gfortran 16.2.0 and hence some Fortran 2023 constructs. A Raspberry Pi 4B running Raspberry PiOS (Debian Trixie) was used for the puzzles.

**gfortran -O3 -o** *file* *file.f90* to compile.

## Notes

**Day 1** A relatively gentle introduction to the year. I dusted off my insertion sort subroutine from previous events and used it to order the list of container ids (there's only a few hundred of them, with repeated ids, so this method works well enough). The findloc() intrinsic function is then used to work out the number of times an id is repeated by working through the ordered list. It was as easy to cut and paste the top3 subroutine from part 1 to make the bottom3 subroutine required by part 2 as to generalise the top3 subroutine. The resulting code finds the answer for both parts in 0.015s.
