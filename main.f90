  program aoc2026
    use day2601_mod, only : day2601
    use day2602_mod, only : day2602
    use day2603_mod, only : day2603
    use day2604_mod, only : day2604
    implicit none

    goto 99
    01 call day2601('./inp/01/input')
    02 call day2602('./inp/02/input')
    03 call day2603('./inp/03/input')
99 continue
    04 call day2604('./inp/04/input')
  end program aoc2026
