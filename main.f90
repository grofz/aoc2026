  program aoc2026
    use day2601_mod, only : day2601
    use day2602_mod, only : day2602
    use day2603_mod, only : day2603
    use day2604_mod, only : day2604
    use day2605_mod, only : day2605
    use day2606_mod, only : day2606
    use day2607_mod, only : day2607
    use day2608_mod, only : day2608
    use day2609_mod, only : day2609
    use day2610_mod, only : day2610
    implicit none

!   goto 99
    01 call day2601('./inp/01/input')
    02 call day2602('./inp/02/input')
    03 call day2603('./inp/03/input')
    04 call day2604('./inp/04/input')
    05 call day2605('./inp/05/input')
    06 call day2606('./inp/06/input')
    07 call day2607('./inp/07/input')
    08 call day2608('./inp/08/input')
    09 call day2609('./inp/09/input')
99 continue
    10 call day2610('./inp/10/input')
  end program aoc2026
