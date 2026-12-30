!-----------------------------------------------------------------------
! ball_size_lg: how thick the materials are along their surfaces.
!
! The thickness at a vertex of a surface, on one side of it, is the
! diameter of the largest ball that touches the surface there and holds no
! other part of it. compute / medial_axis finds the balls; this module
! runs it on a copy of the mesh object and sorts out which are of use.
!
! Used by
!   compute / plc_check                 the table of thickness by material
!   createpts / conforming_voronoi /    the size of the cells: a part of
!     cells_across, n                   the smaller of the two balls
!
! 3D: triangles; 2D: lines in a plane of constant z. No direction is
! special.
!-----------------------------------------------------------------------
module ball_size_lg
   implicit none
   private
   public :: ball_sizes, ball_spread, no_ball

   ! no ball: a corner, a place where three materials meet, the open
   ! outside
   real*8, parameter :: no_ball = huge(1.0d0)
   ! a corner wider than this (degrees) says nothing about thickness, as
   ! in compute / cv_check
   real*8, parameter :: alpha = 60.0d0

contains

   ! t0, t1: the thickness at each vertex of mo, on the side of the
   ! smaller and of the larger of the two materials there (no_ball:
   ! none). c0, c1: the materials of mo's triangles or lines, itetclr0
   ! and itetclr1. mo is not changed, and the current mesh object stays.
   subroutine ball_sizes(mo, c0, c1, t0, t1, ier)
      character(len=*), intent(in) :: mo
      integer, intent(in) :: c0(:), c1(:)
      real*8, allocatable, intent(out) :: t0(:), t1(:)
      integer, intent(out) :: ier
      character(len=12), parameter :: srf = 'ball_srf_tmp', &
                                      axis = 'ball_axs_tmp'
      character(len=32) :: current
      character(len=160) :: task
      pointer (ipti, ti), (ipto, to), (ipki, ki), (ipko, ko)
      pointer (ipt, itet), (ipo, itetoff)
      real*8 :: ti(*), to(*)
      integer :: ki(*), ko(*), itet(*), itetoff(*)
      integer :: ilen, ityp, nn, nv, i, j, k, e(4)
      call cmo_get_name(current, ier)
      call hf_quiet(1_8)
      call dotask('cmo/copy/'//srf//'/'//trim(mo)//' ; finish', ier)
      call cmo_get_info('nnodes', srf, nn, ilen, ityp, ier)
      call cmo_get_info('itet', srf, ipt, ilen, ityp, ier)
      call cmo_get_info('itetoff', srf, ipo, ilen, ityp, ier)
      ! all turned the same way between two materials (the smaller one on
      ! the normal's side): a vertex's normal is an average
      nv = 3
      if (size(c0) > 1) nv = itetoff(2) - itetoff(1)
      do j = 1, size(c0)
         if (c0(j) <= c1(j)) cycle
         k = itetoff(j) + nv
         i = itet(k)
         itet(k) = itet(k - 1)
         itet(k - 1) = i
      end do
      write (task, '(a,f8.3,a)') 'compute/medial_axis/'//axis//'/'// &
         srf//'/both/', alpha, ' ; finish'
      call dotask(trim(task), ier)
      call mmfindbk('ma_thick_in', srf, ipti, ilen, e(1))
      call mmfindbk('ma_thick_out', srf, ipto, ilen, e(2))
      call mmfindbk('ma_keep_in', srf, ipki, ilen, e(3))
      call mmfindbk('ma_keep_out', srf, ipko, ilen, e(4))
      allocate (t0(nn), t1(nn))
      t0 = no_ball
      t1 = no_ball
      ier = 0
      if (any(e /= 0)) then
         ier = 1
      else
         ! in: against the normal
         do i = 1, nn
            if (ko(i) == 1 .and. to(i) > 0.0d0) t0(i) = to(i)
            if (ki(i) == 1 .and. ti(i) > 0.0d0) t1(i) = ti(i)
         end do
      end if
      call dotask('cmo/delete/'//srf//' ; finish', j)
      call dotask('cmo/delete/'//axis//' ; finish', j)
      call dotask('cmo/select/'//trim(current)//' ; finish', j)
      call hf_quiet(0_8)
   end subroutine ball_sizes

   ! Vertices that have no value in t (no_ball) take it from their
   ! neighbors along the edges ev, growing by g per unit of length. The
   ! values that are there do not change.
   subroutine ball_spread(ev, x, g, t)
      integer, intent(in) :: ev(:, :)
      real*8, intent(in) :: x(:, :), g
      real*8, intent(inout) :: t(:)
      logical, allocatable :: own(:)
      integer :: k, n, a, b, i, sweep
      real*8 :: d
      logical :: more
      own = t < no_ball
      if (all(own) .or. .not. any(own)) return
      n = size(ev, 2)
      more = .true.
      sweep = 0
      ! over all the edges, forward and back, until nothing changes
      do while (more)
         more = .false.
         sweep = sweep + 1
         do i = 1, n
            k = i
            if (mod(sweep, 2) == 0) k = n + 1 - i
            a = ev(1, k)
            b = ev(2, k)
            if (own(a) .and. own(b)) cycle
            d = g*norm2(x(:, a) - x(:, b))
            if (.not. own(a) .and. t(b) < no_ball) then
               if (t(b) + d < t(a)) then
                  t(a) = t(b) + d
                  more = .true.
               end if
            end if
            if (.not. own(b) .and. t(a) < no_ball) then
               if (t(a) + d < t(b)) then
                  t(b) = t(a) + d
                  more = .true.
               end if
            end if
         end do
      end do
   end subroutine ball_spread

end module ball_size_lg
