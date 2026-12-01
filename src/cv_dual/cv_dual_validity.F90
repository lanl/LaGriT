!-----------------------------------------------------------------------
! cv_dual_validity: the checks every run makes before any geometry.
! A failure is fatal in every mode: the program reports and stops.
!
!   positive size   tets: det(x2-x1, x3-x1, x4-x1) > 0 in LaGriT's
!                   vertex order; triangles: area > 0. A tet whose
!                   determinant is not positive in double precision
!                   is tried again in double-double (cv_dual_dd):
!                   positive there, it is flat only to round-off
!                   (connect / exact makes such tets where points lie
!                   on common spheres) and passes; zero there (its
!                   four points coplanar as stored), it passes as a
!                   tie when none of its faces is on the boundary and
!                   its four points lie on a circle: then every sphere
!                   through the circle is its circumsphere, the mesh
!                   is Delaunay either way, and the tet adds no volume
!                   and only faces of zero area (it is skipped).
!                   Otherwise (negative, or flat and not a tie) the
!                   check fails.
!   conformity      a tet face in at most 2 tets; a triangle edge in
!                   at most 2 triangles of one itetclr (cv_dual_jtet)
!   orientation     neighboring triangles of one itetclr run along
!                   their shared edge in opposite directions
!                   (cv_dual_jtet); each fracture may be either way
!
! Not fatal: vertices in no cell (for example LaGriT's dudded
! vertices) are counted and get no control volume.
!-----------------------------------------------------------------------
module cv_dual_validity
   use cv_dual_kinds, only: ik, rk
   use cv_dual_geometry, only: tet_det, tri_area
   use cv_dual_dd, only: tet_sign_dd
   use cv_dual_jtet, only: jtet_stats_t
   use cv_dual_log, only: log_line
   implicit none
   private
   public :: check_validity, validity_t

   type :: validity_t
      integer(ik) :: nbad_size = 0     ! cells of zero or negative size
      integer(ik) :: bad_size_cell = 0 ! first one
      integer(ik) :: nunused = 0       ! vertices in no cell
      integer(ik) :: unused_vertex = 0 ! first one
      integer(ik) :: nround = 0        ! tets flat to round-off (pass)
      integer(ik) :: ntie = 0          ! flat tets on a circle (pass)
      integer :: nfatal = 0            ! kinds of fatal problem found
   end type validity_t

contains

   subroutine check_validity(nnodes, nelements, nen, xic, yic, zic, &
                             itetoff, itet, itetclr, jtetoff, jtet, &
                             mbndry, js, v)
      integer(ik), intent(in) :: nnodes, nelements, nen
      real(rk), intent(in) :: xic(nnodes), yic(nnodes), zic(nnodes)
      integer(ik), intent(in) :: itetoff(nelements), itet(*)
      integer(ik), intent(in) :: itetclr(nelements)
      integer(ik), intent(in) :: jtetoff(nelements), jtet(*), mbndry
      type(jtet_stats_t), intent(in) :: js
      type(validity_t), intent(out) :: v

      real(rk) :: x(3, 4), x0(3), s, xa(3, 4)
      integer(ik) :: it, iv(4), i
      integer :: isg
      logical, allocatable :: used(:)
      character(len=80) :: msg
      character(len=5) :: fw
      integer :: j

      allocate (used(nnodes))
      used = .false.
      do it = 1, nelements
         do j = 1, int(nen)
            iv(j) = itet(itetoff(it) + j)
            used(iv(j)) = .true.
         end do
         x0 = [xic(iv(1)), yic(iv(1)), zic(iv(1))]
         do j = 1, int(nen)
            x(:, j) = [xic(iv(j)), yic(iv(j)), zic(iv(j))] - x0
         end do
         if (nen == 4) then
            s = tet_det(x)
            if (.not. (s > 0.0_rk)) then
               ! flat to round-off, a tie, or wrong (see the top)
               xa(:, 1) = [xic(iv(1)), yic(iv(1)), zic(iv(1))]
               xa(:, 2) = [xic(iv(2)), yic(iv(2)), zic(iv(2))]
               xa(:, 3) = [xic(iv(3)), yic(iv(3)), zic(iv(3))]
               xa(:, 4) = [xic(iv(4)), yic(iv(4)), zic(iv(4))]
               isg = tet_sign_dd(xa(:, 1), xa(:, 2), xa(:, 3), &
                                 xa(:, 4))
               if (isg > 0) then
                  v%nround = v%nround + 1
                  s = 1.0_rk
               else if (isg == 0) then
                  if (interior(it) .and. on_circle(x)) then
                     v%ntie = v%ntie + 1
                     s = 1.0_rk
                  end if
               end if
            end if
         else
            s = tri_area(x(:, 1:3))
         end if
         if (.not. (s > 0.0_rk)) then
            v%nbad_size = v%nbad_size + 1
            if (v%bad_size_cell == 0) v%bad_size_cell = it
         end if
      end do
      do i = 1, nnodes
         if (.not. used(i)) then
            v%nunused = v%nunused + 1
            if (v%unused_vertex == 0) v%unused_vertex = i
         end if
      end do
      deallocate (used)

      call log_line(' ')
      call log_line('cv_dual mesh checks')
      if (v%nbad_size > 0) then
         v%nfatal = v%nfatal + 1
         if (nen == 4) then
            write (msg, '(a,i12,a)') '  ERROR:', v%nbad_size, &
               ' tets with zero or negative volume'
         else
            write (msg, '(a,i12,a)') '  ERROR:', v%nbad_size, &
               ' triangles with zero area'
         end if
         call log_line(msg)
         write (msg, '(a,i12,a,i8)') '         first: cell', &
            v%bad_size_cell, '  itetclr', itetclr(v%bad_size_cell)
         call log_line(msg)
      end if
      if (v%nround > 0) then
         write (msg, '(a,i12)') '  tets flat to round-off, positive'// &
            ' exactly', v%nround
         call log_line(msg)
      end if
      if (v%ntie > 0) then
         write (msg, '(a,i12)') '  flat tets, 4 vertices on a circle'// &
            ' (ties)', v%ntie
         call log_line(msg)
      end if
      if (js%nnonconf > 0) then
         v%nfatal = v%nfatal + 1
         if (nen == 4) then
            write (msg, '(a,i12,a)') '  ERROR:', js%nnonconf, &
               ' tet faces shared by 3 or more tets'
         else
            write (msg, '(a,i12,a)') '  ERROR:', js%nnonconf, &
               ' edges in 3 or more triangles of one itetclr'
         end if
         call log_line(msg)
         write (msg, '(a,i12,a,i2)') '         first: cell', &
            js%nonconf_cell, '  local face', js%nonconf_face
         call log_line(msg)
      end if
      if (js%norient > 0) then
         v%nfatal = v%nfatal + 1
         write (msg, '(a,i12,a)') '  ERROR:', js%norient, &
            ' pairs of neighboring triangles oriented differently'
         call log_line(msg)
         write (msg, '(a,i12,a,i12)') '         first: cells', &
            js%orient_cell(1), ' and', js%orient_cell(2)
         call log_line(msg)
         call log_line('         (each itetclr must be oriented '// &
                       'one way; a Moebius strip cannot be)')
      end if
      if (v%nunused > 0) then
         write (msg, '(a,i12,a)') '  WARNING:', v%nunused, &
            ' vertices in no cell (no control volume)'
         call log_line(msg)
         write (msg, '(a,i12)') '         first: vertex', &
            v%unused_vertex
         call log_line(msg)
      end if
      fw = 'faces'
      if (nen == 3) fw = 'edges'
      write (msg, '(a,t33,i12)') '  '//fw//' paired, same itetclr', &
         js%ninterior
      call log_line(msg)
      write (msg, '(a,t33,i12)') '  '//fw//' paired, other itetclr', &
         js%ninterface
      call log_line(msg)
      write (msg, '(a,t33,i12)') '  boundary '//fw, &
         js%nboundary
      call log_line(msg)
      if (nen == 3) then
         write (msg, '(a,t33,i12)') '  fracture intersection edges', &
            js%nintersect
         call log_line(msg)
      end if
      if (v%nfatal == 0) then
         call log_line('  mesh checks passed')
      else
         call log_line('  mesh checks FAILED: nothing is computed')
      end if
   contains

      ! no face of tet it on the boundary (every face has a neighbor)
      logical function interior(it)
         integer(ik), intent(in) :: it
         integer :: k
         interior = .true.
         do k = 1, 4
            if (jtet(jtetoff(it) + k) == mbndry) interior = .false.
         end do
      end function interior

      ! the four points of a flat tet (relative to its first vertex)
      ! on one circle: the fourth point's distance from the center of
      ! the circle through the other three (the largest face) equals
      ! its radius to 1e-8 of it
      logical function on_circle(y)
         real(rk), intent(in) :: y(3, 4)
         real(rk) :: u(3), w(3), n(3), c(3), ar, best, r
         integer :: k, kb, f(3)
         best = -1.0_rk
         kb = 1
         do k = 1, 4
            f = pack([1, 2, 3, 4], [1, 2, 3, 4] /= k)
            n = crs(y(:, f(2)) - y(:, f(1)), y(:, f(3)) - y(:, f(1)))
            ar = norm2(n)
            if (ar > best) then
               best = ar
               kb = k
            end if
         end do
         on_circle = .false.
         if (.not. (best > 0.0_rk)) return
         f = pack([1, 2, 3, 4], [1, 2, 3, 4] /= kb)
         u = y(:, f(2)) - y(:, f(1))
         w = y(:, f(3)) - y(:, f(1))
         n = crs(u, w)
         c = y(:, f(1)) + (dot_product(u, u)*crs(w, n) + &
                           dot_product(w, w)*crs(n, u))/ &
             (2.0_rk*dot_product(n, n))
         r = norm2(y(:, f(1)) - c)
         on_circle = abs(norm2(y(:, kb) - c) - r) <= 1.0e-8_rk*r
      end function on_circle

      pure function crs(a, b) result(c)
         real(rk), intent(in) :: a(3), b(3)
         real(rk) :: c(3)
         c = [a(2)*b(3) - a(3)*b(2), a(3)*b(1) - a(1)*b(3), &
              a(1)*b(2) - a(2)*b(1)]
      end function crs
   end subroutine check_validity

end module cv_dual_validity
