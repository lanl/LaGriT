!-----------------------------------------------------------------------
! log_hold_lg: detail lines that are shown only when they are needed.
!
! A command that ends with a short report holds its detail lines back:
!
!    call hold_begin()       from here on writloga keeps the lines of
!                            the screen and of lagrit.out ('default')
!    ... the work, with all its lines ...
!    call hold_speak()       the next lines are written at once
!    ... the short report ...
!    call hold_end(show)     show: the held lines are written now, below
!                            the report (a check failed). Not show: they
!                            are dropped
!
! The screen and lagrit.out always get the same lines. A held line with
! the word ERROR or WARNING counts as show, so no such line is lost.
! mode / verbose / on: nothing is held, every line is written at once.
!
! The lines are kept in arrays of a fixed size. If there are more than
! that, the first ones are kept and hold_end says how many are missing.
!
! writloga calls log_hold_line (below) for every line.
!-----------------------------------------------------------------------
module log_hold_lg
   implicit none
   private
   public :: hold_begin, hold_speak, hold_quiet, hold_end, hold_line, &
             set_verbose, is_verbose, hold_lost
   integer, parameter :: maxline = 2000, maxlen = 320
   character(len=maxlen), save :: held(maxline)
   ! nheld: lines kept; nlost: lines there was no room for
   integer, save :: nheld = 0, nlost = 0
   ! depth: begins without their end; only the outermost pair counts
   integer, save :: depth = 0
   logical, save :: holding = .false., trouble = .false.
   logical, save :: verbose = .false.
   ! verbose as it was at the outermost begin
   logical, save :: open_run = .false.

contains

   subroutine set_verbose(on)
      logical, intent(in) :: on
      verbose = on
   end subroutine set_verbose

   logical function is_verbose()
      is_verbose = verbose
   end function is_verbose

   subroutine hold_begin()
      depth = depth + 1
      if (depth > 1) return
      nheld = 0
      nlost = 0
      trouble = .false.
      open_run = verbose
      holding = .not. open_run
   end subroutine hold_begin

   ! the next lines are written at once, until hold_quiet
   subroutine hold_speak()
      holding = .false.
   end subroutine hold_speak

   subroutine hold_quiet()
      holding = depth > 0 .and. .not. open_run
   end subroutine hold_quiet

   ! did lines with ERROR or WARNING come (they will be shown)?
   logical function hold_lost()
      hold_lost = trouble
   end function hold_lost

   subroutine hold_end(show)
      logical, intent(in) :: show
      integer :: i, ierr
      character(len=132) :: ln
      if (depth == 0) return
      if (show) trouble = .true.
      depth = depth - 1
      if (depth > 0) return
      holding = .false.
      if (trouble) then
         do i = 1, nheld
            call writloga('default', 0, held(i), 0, ierr)
         end do
         if (nlost > 0) then
            write (ln, '(a,i0,a)') '  ... and ', nlost, ' more '// &
               'lines. To see them all: mode / verbose / on'
            call writloga('default', 0, ln, 0, ierr)
         end if
      end if
      nheld = 0
      nlost = 0
   end subroutine hold_end

   ! taken: .true. if the line is held (or there is no room for it)
   ! twice: the same line came a moment ago, it is taken but not kept
   subroutine hold_line(nbefore, msg, nafter, twice, taken)
      integer, intent(in) :: nbefore, nafter
      logical, intent(in) :: twice
      character(len=*), intent(in) :: msg
      logical, intent(out) :: taken
      integer :: i
      taken = holding
      if (.not. taken .or. twice) return
      if (index(msg, 'ERROR') > 0 .or. index(msg, 'WARNING') > 0) &
         trouble = .true.
      do i = 1, nbefore
         call keep(' ')
      end do
      call keep(msg)
      do i = 1, nafter
         call keep(' ')
      end do
   end subroutine hold_line

   subroutine keep(msg)
      character(len=*), intent(in) :: msg
      if (nheld >= maxline) then
         nlost = nlost + 1
         return
      end if
      nheld = nheld + 1
      held(nheld) = msg
   end subroutine keep

end module log_hold_lg

!-----------------------------------------------------------------------
! For the fixed-form files. log_hold_line: iheld in -1: the same line
! came just before (for the other log); out 1 if the line is held.
! log_hold_flush: LaGriT stops: write what is held. log_verbose: the
! command mode / verbose / on | off (ion 1, 0).
!-----------------------------------------------------------------------
subroutine log_hold_line(nbefore, msg, nafter, iheld)
   use log_hold_lg, only: hold_line
   implicit none
   integer :: nbefore, nafter, iheld
   character(len=*) :: msg
   logical :: taken
   call hold_line(nbefore, msg, nafter, iheld == -1, taken)
   iheld = 0
   if (taken) iheld = 1
end subroutine log_hold_line

subroutine log_hold_flush()
   use log_hold_lg, only: hold_end
   implicit none
   call hold_end(.true.)
end subroutine log_hold_flush

subroutine log_verbose(ion)
   use log_hold_lg, only: set_verbose
   implicit none
   integer :: ion
   call set_verbose(ion == 1)
end subroutine log_verbose
