!-----------------------------------------------------------------------
! Small checks for commands (msgtty.f, quadxy.f, quadxyz.f, cmo_setatt.f).
!
! need_mesh_object    an ERROR for a command that works on the current
!                     mesh object when there is none, or an empty one
! quad_counts_ok      the numbers of points of quadxy and quadxyz
! number_text         a number as text, with the E at every exponent
!-----------------------------------------------------------------------

! In:  cmd      the command (its first word)
!      nwds     number of words of the command
! Out: ierror   0, or 1 after an ERROR: there is no current mesh object
!               (none made yet, or it was deleted) and cmd needs one.
!               These commands took their arrays without a look: LaGriT
!               stopped, or crashed. Commands that name their mesh
!               object, or check it themselves, are not in the list.
subroutine need_mesh_object(cmd, nwds, ierror)
   use dump_control_volume_lg, only: to_writloga
   implicit none
   character(len=*), intent(in) :: cmd
   integer, intent(in) :: nwds
   integer, intent(out) :: ierror
   character(len=32) :: cmo
   integer :: e
   ierror = 0
   select case (cmd)
   case ('surface', 'offsetsurf', 'region', 'mregion', &     ! geometry
         'pset', 'eltset', 'setpts', 'settets', &            ! sets
         'quadxy', 'quadxyz', 'rz', 'rzbrick', 'rzs', &      ! points
         'rm', 'rmmat', 'rmregion', 'rmpoint', 'filter', &   ! removal
         'trans', 'rotatept', 'rotateln', 'scale', &         ! moves
         'connect', 'recon', 'smooth', 'massage', &          ! mesh
         'crush_thin_tets', 'radapt')
      continue
   case ('lower_d')
      if (nwds > 2) return             ! it may name the mesh object
   case default
      return
   end select
   call cmo_get_name(cmo, e)
   if (e == 0 .and. cmo(1:8) /= '-notset-') then
      call cmo_exist(cmo, e)
      if (e == 0) then
         call no_vertices()
         return
      end if
   end if
   ierror = 1
   call to_writloga('ERROR '//trim(cmd)// &
                    ': there is no current mesh object.')
   call to_writloga('  Make one first, e.g. cmo / create / mo / / / tet')

contains

   ! There is a mesh object, but it is empty: an ERROR for the commands
   ! that crash then (their work arrays have no length).
   subroutine no_vertices()
      integer :: nn, ilen, ityp
      select case (cmd)
      case ('setpts', 'rm', 'rotatept', 'smooth', 'massage', &
            'crush_thin_tets')
         continue
      case default
         return
      end select
      call cmo_get_info('nnodes', cmo, nn, ilen, ityp, e)
      if (e /= 0 .or. nn > 0) return
      ierror = 1
      call to_writloga('ERROR '//trim(cmd)//': mesh object '// &
                       trim(cmo)//' has no vertices.')
   end subroutine no_vertices
end subroutine need_mesh_object

! In:  cmd      quadxy or quadxyz
!      n        the numbers of points along each side
! Out: ierror   0, or 1 after an ERROR. A count of 0 (2.5 is read as 0)
!               made no points, but damaged memory.
subroutine quad_counts_ok(cmd, n, m, ierror)
   use dump_control_volume_lg, only: to_writloga
   implicit none
   character(len=*), intent(in) :: cmd
   integer, intent(in) :: m
   integer, intent(in) :: n(m)
   integer, intent(out) :: ierror
   character(len=80) :: ln
   ierror = 0
   if (all(n >= 1)) return
   ierror = 1
   call to_writloga('ERROR '//cmd// &
                    ': the numbers of points must be whole and 1 or more.')
   write (ln, '(a,3(1x,i0))') '  They were read as', n
   call to_writloga(ln)
end subroutine quad_counts_ok

! x as Fortran's 1pEw.d, right-justified in text(1:w). With an exponent
! of three digits Fortran leaves out the E (1.000-150), and other
! programs cannot read that; here the E stays and one digit goes.
subroutine number_text(x, w, d, text)
   implicit none
   real*8, intent(in) :: x
   integer, intent(in) :: w, d
   character(len=*), intent(out) :: text
   character(len=16) :: f
   text = ' '
   if (x /= 0.0d0 .and. abs(x) <= huge(x) .and. &
       (abs(x) < 1.0d-99 .or. abs(x) >= 9.9d99)) then
      write (f, '(a,i0,a,i0,a)') '(es', w, '.', d - 1, 'e3)'
   else
      write (f, '(a,i0,a,i0,a)') '(1pe', w, '.', d, ')'
   end if
   write (text(1:w), f) x
end subroutine number_text
