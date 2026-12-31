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
   ! LaGriT was started with -mode silent
   logical, save, public :: silent = .false.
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
! run_summary_lg: the block at the end of a run that made checks: the
! last mesh, the result of each check, the warnings and errors, the time.
!-----------------------------------------------------------------------
module run_summary_lg
   implicit none
   integer, parameter :: maxres = 12
   ! nres: how many checks there were; the first maxres by name
   integer, save :: nres = 0, ngood = 0, nwarn = 0, nerr = 0
   character(len=60), save :: res(maxres)
   character(len=120), save :: mesh = ' '
   integer*8, save :: started = 0

contains

   ! a check is done: its name, and is it good
   subroutine summary_add(what, good)
      character(len=*), intent(in) :: what
      logical, intent(in) :: good
      nres = nres + 1
      if (good) ngood = ngood + 1
      if (nres > maxres) return
      res(nres) = what//' LOOK'
      if (good) res(nres) = what//' GOOD'
   end subroutine summary_add

   subroutine summary_mesh(text)
      character(len=*), intent(in) :: text
      mesh = text
   end subroutine summary_mesh

end module run_summary_lg

! LaGriT starts: the time runs
subroutine summary_start()
   use run_summary_lg, only: started
   implicit none
   call system_clock(started)
end subroutine summary_start

! A line that goes to the screen: count warnings and commands that failed
subroutine summary_count(msg)
   use run_summary_lg, only: nwarn, nerr
   implicit none
   character(len=*) :: msg
   if (index(msg, 'WARNING') > 0) nwarn = nwarn + 1
   if (index(msg, 'error in command') > 0) nerr = nerr + 1
end subroutine summary_count

! LaGriT ends. Nothing is written if there were no checks.
subroutine summary_write()
   use run_summary_lg, only: nres, ngood, nwarn, nerr, res, mesh, &
                             started, maxres
   implicit none
   character(len=132) :: ln
   integer*8 :: now, rate
   integer :: i, ierr, nw
   if (nres == 0) return
   nw = nwarn
   call put(' ')
   call put(repeat('=', 70))
   call put(' SUMMARY')
   if (len_trim(mesh) > 0) call put('   mesh       '//trim(mesh))
   if (nres > maxres) then
      write (ln, '(a,i0,a,i0,a)') '   checks     ', ngood, ' of ', nres, &
         ' GOOD'
      call put(ln)
   else
      ln = '   checks    '
      do i = 1, nres
         if (len_trim(ln) + len_trim(res(i)) + 2 > 78) then
            call put(trim(ln)//',')
            ln = repeat(' ', 14)//trim(res(i))
         else if (i == 1) then
            ln = '   checks     '//trim(res(i))
         else
            ln = trim(ln)//', '//trim(res(i))
         end if
      end do
      call put(ln)
   end if
   write (ln, '(a,i0)') '   warnings   ', nw
   call put(ln)
   if (nerr > 0) then
      write (ln, '(a,i0,a)') '   errors     ', nerr, &
         ' commands did not work: see the lines with ERROR'
      call put(ln)
   end if
   call system_clock(now, rate)
   write (ln, '(a,i0,a)') '   time       ', &
      nint(dble(now - started)/dble(rate)), ' s'
   call put(ln)
   call put(repeat('=', 70))
contains
   subroutine put(msg)
      character(len=*), intent(in) :: msg
      character(len=132) :: buf
      buf = msg
      call writloga('default', 0, buf, 0, ierr)
   end subroutine put
end subroutine summary_write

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

! log_detail: a line that only mode / verbose / on shows.
subroutine log_detail(msg)
   use log_hold_lg, only: is_verbose
   implicit none
   character(len=*) :: msg
   integer :: ierr
   if (is_verbose()) call writloga('default', 0, msg, 0, ierr)
end subroutine log_detail

! log_rest_note: n more lines of a long list are not shown (they went to
! log_detail).
subroutine log_rest_note(n)
   use log_hold_lg, only: is_verbose
   implicit none
   integer :: n, ierr
   character(len=80) :: ln
   if (is_verbose()) return
   write (ln, '(a,i0,a)') '  ... and ', n, &
      ' more (mode / verbose / on shows them all)'
   call writloga('default', 0, ln, 0, ierr)
end subroutine log_rest_note

subroutine log_verbose(ion)
   use log_hold_lg, only: set_verbose
   implicit none
   integer :: ion
   call set_verbose(ion == 1)
end subroutine log_verbose

! LaGriT was started with -mode silent (ion 1): nothing on the screen,
! everything in lagrit.out.
subroutine log_silent(ion)
   use log_hold_lg, only: silent
   implicit none
   integer :: ion
   silent = ion == 1
end subroutine log_silent

! A line while a command has turned the screen off: ihide 1, it is not
! written to lagrit.out either.
subroutine log_hidden(msg, ihide)
   use log_hold_lg, only: silent, is_verbose
   implicit none
   character(len=*) :: msg
   integer :: ihide
   ihide = 0
   if (silent .or. is_verbose()) return
   if (index(msg, 'ERROR') > 0 .or. index(msg, 'WARNING') > 0) return
   ihide = 1
end subroutine log_hidden

! iprompt 1: a person types the commands (or mode / verbose / on), so
! "Enter a command" is written. PyLaGriT waits for it: it runs LaGriT in
! a terminal of its own, which counts as a person.
subroutine log_prompt(iprompt)
   use, intrinsic :: iso_c_binding, only: c_int
   use log_hold_lg, only: is_verbose
   implicit none
   integer :: iprompt
   interface
      function c_isatty(fd) bind(c, name='isatty') result(r)
         import :: c_int
         integer(c_int), value :: fd
         integer(c_int) :: r
      end function c_isatty
   end interface
   iprompt = 0
   if (is_verbose()) iprompt = 1
   if (c_isatty(0_c_int) == 1_c_int) iprompt = 1
end subroutine log_prompt

! The echo of a command. iuser 1: of the input, 0: one that LaGriT gives
! itself, shown only with mode / verbose / on. Over 80 characters it goes
! on in the next line, after a slash if possible, with & as in an input file, so
! lagrit.log can be run again.
subroutine echo_command_lg(command, iuser)
   use log_hold_lg, only: is_verbose
   implicit none
   character(len=*) :: command
   integer :: iuser
   character(len=132) :: ln
   character(len=2) :: ahead
   integer :: a, b, n, ierr
   if (iuser /= 1 .and. .not. is_verbose()) return
   n = len_trim(command)
   a = 1
   ahead = ' '
   do
      if (n - a + 1 <= 80 - merge(0, 2, a == 1)) then
         b = n
      else
         ! after the last slash that fits; if that is far from the end,
         ! after the last comma or blank (a blank stays before the &: at
         ! the begin of the next line LaGriT would drop it); none of
         ! them: a long word is cut
         b = a - 1 + index(command(a:a + 76), '/', back=.true.)
         if (b < a + 49) then
            b = max(b, a - 1 + index(command(a:a + 76), ',', &
                                     back=.true.))
            b = max(b, a - 1 + index(command(a:a + 76), ' ', &
                                     back=.true.))
         end if
         if (b < a) b = a + 76
      end if
      ln = command(a:b)
      if (b < n) ln = command(a:b)//'&'
      if (iuser == 1) call writloga('log', 0, ln, 0, ierr)
      if (a > 1) ln = ahead//ln
      call writloga('tty', 0, ln, 0, ierr)
      call writloga('bat', 0, ln, 0, ierr)
      a = b + 1
      if (a > n) exit
   end do
end subroutine echo_command_lg
