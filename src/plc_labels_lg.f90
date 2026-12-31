!-----------------------------------------------------------------------
! plc_labels: the LaGriT command
!
!   compute / plc_labels / mo_plc
!
! Finds the regions of space that a triangle surface encloses, numbers
! them, and writes the numbers on the two sides of every triangle. A
! surface that came without materials is then ready for createpts /
! conforming_voronoi, compute / plc_check and compute / cv_check. No
! tets are needed and no points inside.
!
! mo_plc     triangles that share their vertices, turned either way. Any
!            number of them can meet at an edge. Every region must be
!            closed: an edge with one triangle on it is an ERROR.
!
! Set in mo_plc (made if they are not there, replaced if they are):
!   itetclr0   the region on the side the normal points to
!   itetclr1   the region on the other side
! 0 is outside. The regions are 1, 2, 3, ..., from the one with the
! lowest center up. A hollow is a region like the others: the surface
! cannot tell it from a material. With an ERROR nothing is changed.
!
! How
!   1. A triangle has two sides. Around every edge the triangles are
!      sorted by their angle. The two sides that face each other between
!      neighboring triangles are in the same region: they are joined
!      (union-find).
!   2. That gives the regions of every connected piece of the surface,
!      and one side of it that has no end: the one with a negative
!      volume, seen from inside.
!   3. A piece may float inside a region of another one (a lens in a
!      layer). It is inside where the triangles around that region
!      fill the whole sphere of directions, 4 pi, seen from the piece. Of
!      several pieces around it the smallest is the one next to it.
!   No tolerance decides anything but the check for triangles on top of
!   each other. Surfaces that cross without a common vertex are not
!   found here (createpts stops there).
!
! Edges and union-find: plc_surface_lg.f90, as for plc_check.
!-----------------------------------------------------------------------
subroutine plc_labels(imsgin, xmsgin, cmsgin, msgtype, nwds, ierror)
   use plc_surface_lg, only: surface_t, surface_read, surface_edges, &
                             root, number_roots
   use cv_check_lg, only: tree_t, tree_make, tree_near, tree_free
   use dump_control_volume_lg, only: to_writloga, clock_now, done_line
   use cv_report_lg, only: line_ok
   implicit none
   integer :: nwds, ierror
   integer :: imsgin(nwds), msgtype(nwds)
   real*8 :: xmsgin(nwds)
   character(len=*) :: cmsgin(nwds)

   ! as in plc_check: a triangle has no area if its height is under
   ! flat x its longest side; two vertices closer than same_place x the
   ! mean edge length are at the same place; two triangles closer than
   ! on_top (radians) at an edge are on top of each other
   real*8, parameter :: flat = 1.0d-10, same_place = 1.0d-6, &
                        on_top = 1.0d-9
   ! how many places of a problem are printed
   integer, parameter :: nshow = 3

   type(surface_t) :: s
   character(len=32) :: plc
   character(len=132) :: ln, why
   real*8 :: t0
   logical :: quads
   integer :: ier
   ! side 2 k - 1 of triangle k is the one its normal points to, side
   ! 2 k the other. up: the union-find forest of the sides; reg: the
   ! number of each side's region, 0 outside; num of them
   integer, allocatable :: up(:), reg(:)
   integer :: num, npiece
   ! a side that is outside
   integer :: out_side
   ! per region: volume and center
   real*8, allocatable :: vol(:), mid(:, :)

   ierror = 1
   t0 = clock_now()
   if (nwds /= 3) then
      call fail('one mesh object is needed, and nothing after it:')
      call to_writloga('  compute / plc_labels / mo_plc')
      return
   end if
   if (msgtype(3) /= 3) then
      call fail('mo_plc must be a mesh object name')
      return
   end if
   plc = cmsgin(3)
   call cmo_exist(plc, ier)
   if (ier /= 0) then
      call fail('no mesh object '//trim(plc))
      return
   end if
   call surface_read(plc, s, why, quads)
   if (why /= ' ') then
      call fail(trim(why))
      if (quads) call to_writloga('  quads: grid2grid / quadtotri2 first')
      return
   end if
   call surface_edges(s)

   call to_writloga(' ')
   write (ln, '(a,i0,a,i0,a)') 'plc_labels: the surface '//trim(plc)// &
      ', ', s%nf, ' triangles, ', s%nn, ' vertices'
   call to_writloga(ln)

   call check_triangles(ier)
   if (ier /= 0) return
   call join_sides(ier)
   if (ier /= 0) return
   call line_ok('  closed: 0 open edges', 'OK')
   call place_pieces()
   call number_regions()
   call write_labels(ier)
   if (ier /= 0) return
   call report()
   call done_line('COMPUTE plc_labels', t0)
   ierror = 0

contains

   subroutine fail(text)
      character(len=*), intent(in) :: text
      call to_writloga('ERROR compute / plc_labels: '//text)
   end subroutine fail

   ! "  at x y z": one place
   subroutine place(p)
      real*8, intent(in) :: p(3)
      write (ln, '(2x,a,3es14.6)') 'at', p
      call to_writloga(ln)
   end subroutine place

   ! after an ERROR about the surface: what to do
   subroutine nothing_set(try)
      character(len=*), intent(in) :: try
      call to_writloga('  itetclr0 and itetclr1 are not changed')
      call to_writloga('  Try: '//try)
   end subroutine nothing_set

   ! vertex v
   function point(v) result(p)
      integer, intent(in) :: v
      real*8 :: p(3)
      p = [s%x(v), s%y(v), s%z(v)]
   end function point

   ! vertex v from the surface's first vertex (UTM coordinates)
   function near(v) result(p)
      integer, intent(in) :: v
      real*8 :: p(3)
      p = point(v) - point(s%tri(1, 1))
   end function near

   function cross(u, v) result(w)
      real*8, intent(in) :: u(3), v(3)
      real*8 :: w(3)
      w = [u(2)*v(3) - u(3)*v(2), u(3)*v(1) - u(1)*v(3), &
           u(1)*v(2) - u(2)*v(1)]
   end function cross

   ! Triangles of zero area have no sides, and where two vertices are at
   ! the same place the triangles beside them do not share an edge: both
   ! would give wrong regions, so they are ERRORs.
   subroutine check_triangles(e)
      integer, intent(out) :: e
      real*8 :: a(3), b(3), c(3), d
      integer :: k, n, j, t, et, bad(nshow)
      integer, allocatable :: vtx(:, :), id(:), skip(:)
      logical, allocatable :: used(:)
      type(tree_t) :: t1
      e = 1
      n = 0
      do k = 1, s%nf
         a = point(s%tri(2, k)) - point(s%tri(1, k))
         b = point(s%tri(3, k)) - point(s%tri(1, k))
         c = b - a
         if (norm2(cross(a, b)) > flat*max(sum(a*a), sum(b*b), &
                                           sum(c*c))) cycle
         n = n + 1
         if (n <= nshow) bad(n) = s%tri(1, k)
      end do
      if (n > 0) then
         write (ln, '(a,i0)') 'triangles of zero area: ', n
         call fail(trim(ln))
         do j = 1, min(n, nshow)
            call place(point(bad(j)))
         end do
         call nothing_set('compute / plc_check / '//trim(plc))
         return
      end if

      ! the nearest other vertex of every vertex on a triangle
      allocate (used(s%nn))
      used = .false.
      do k = 1, s%nf
         used(s%tri(:, k)) = .true.
      end do
      n = count(used)
      allocate (vtx(3, n), id(n), skip(n))
      n = 0
      do j = 1, s%nn
         if (.not. used(j)) cycle
         n = n + 1
         vtx(:, n) = j
         id(n) = n
      end do
      call tree_make(s%x, s%y, s%z, vtx, id, t1, et)
      if (et /= 0) then
         call fail('the search tree could not be made')
         return
      end if
      skip = 0
      k = 0
      do j = 1, n
         skip(j) = j
         call tree_near(t1, point(vtx(1, j)), skip, j, &
                        same_place*s%hmean, d, t)
         if (t == 0) cycle
         k = k + 1
         if (k <= nshow) bad(k) = vtx(1, j)
      end do
      call tree_free(t1)
      if (k > 0) then
         write (ln, '(a,i0)') 'vertices at the same place as another: ', k
         call fail(trim(ln))
         do j = 1, min(k, nshow)
            call place(point(bad(j)))
         end do
         call nothing_set('filter / 1 0 0 ; rmpoint / compress')
         return
      end if
      e = 0
   end subroutine check_triangles

   ! 1. up: the sides that face each other around every edge joined.
   subroutine join_sides(e)
      integer, intent(out) :: e
      real*8 :: d(3), x(3), y(3), r(3), o(3), t(3), an, gap, pi
      real*8, allocatable :: ang(:)
      integer, allocatable :: ahead(:), behind(:), wh(:)
      integer :: k, n, j, q, i, f, m, no, nt, open(nshow), top(nshow)
      pi = acos(-1.0d0)
      e = 1
      up = [(k, k=1, 2*s%nf)]
      no = 0
      nt = 0
      m = maxval(s%eoff(2:s%ne + 1) - s%eoff(1:s%ne))
      allocate (ang(m), ahead(m), behind(m), wh(m))
      do k = 1, s%ne
         n = s%eoff(k + 1) - s%eoff(k)
         if (n == 1) then
            no = no + 1
            if (no <= nshow) open(no) = k
            cycle
         end if
         ! axes across the edge: x, y and the edge's direction d are
         ! right-handed, so angles grow counterclockwise around d
         o = point(s%ev(1, k))
         d = point(s%ev(2, k)) - o
         d = d/norm2(d)
         t = [1.0d0, 0.0d0, 0.0d0]
         if (abs(d(1)) >= 0.9d0) t = [0.0d0, 1.0d0, 0.0d0]
         x = cross(d, t)
         x = x/norm2(x)
         y = cross(d, x)
         do j = 1, n
            q = s%eoff(k) + j
            f = s%etri(q)
            r = point(sum(s%tri(:, f)) - s%ev(1, k) - s%ev(2, k)) - o
            an = atan2(dot_product(r, y), dot_product(r, x))
            ! into its place in the sorted list
            i = j
            do while (i > 1)
               if (ang(i - 1) <= an) exit
               ang(i) = ang(i - 1)
               ahead(i) = ahead(i - 1)
               behind(i) = behind(i - 1)
               i = i - 1
            end do
            ang(i) = an
            ! a triangle that runs along the edge has its normal ahead,
            ! counterclockwise; one that runs backward, behind
            if (s%edir(q) > 0) then
               ahead(i) = 2*f - 1
               behind(i) = 2*f
            else
               ahead(i) = 2*f
               behind(i) = 2*f - 1
            end if
         end do
         do j = 1, n
            i = mod(j, n) + 1
            gap = ang(i) - ang(j)
            if (j == n) gap = gap + 2.0d0*pi
            if (gap < on_top) then
               nt = nt + 1
               if (nt <= nshow) top(nt) = k
            end if
            call join(ahead(j), behind(i))
         end do
      end do
      if (no > 0) then
         write (ln, '(a,i0)') 'not closed, open edges: ', no
         call fail(trim(ln))
         do j = 1, min(no, nshow)
            call place(0.5d0*(point(s%ev(1, open(j))) + &
                              point(s%ev(2, open(j)))))
         end do
         call nothing_set('close the surface there. compute / '// &
                          'plc_check / '//trim(plc)//' / lines, mo_lines')
         call to_writloga('  makes a mesh object of all these edges '// &
                          '(nfacets 1)')
         return
      end if
      if (nt > 0) then
         write (ln, '(a,i0)') 'edges with two triangles on top of each '// &
            'other: ', nt
         call fail(trim(ln))
         do j = 1, min(nt, nshow)
            call place(0.5d0*(point(s%ev(1, top(j))) + &
                              point(s%ev(2, top(j)))))
         end do
         call nothing_set('compute / plc_check / '//trim(plc))
         return
      end if
      e = 0
   end subroutine join_sides

   subroutine join(a, b)
      integer, intent(in) :: a, b
      integer :: ra, rb
      ra = root(up, a)
      rb = root(up, b)
      if (ra /= rb) up(ra) = rb
   end subroutine join

   ! 2. and 3. The connected pieces of the surface, the side of each
   ! that has no end, and the region that side is in.
   subroutine place_pieces()
      integer, allocatable :: pa(:), pc(:), off(:), at(:), lst(:), &
                              sd(:), endl(:), inside(:)
      real*8, allocatable :: v(:), size(:), lo(:, :), hi(:, :), w(:)
      real*8 :: d, x(3), best
      integer :: k, q, r1, r2, p, o, c, i, j, nside, into
      ! the pieces: triangles joined across all edges. pc(k): of
      ! triangle k; the triangles of piece p are lst(off(p) + 1 ..)
      pa = [(k, k=1, s%nf)]
      do k = 1, s%ne
         do q = s%eoff(k) + 2, s%eoff(k + 1)
            r1 = root(pa, s%etri(q - 1))
            r2 = root(pa, s%etri(q))
            if (r1 /= r2) pa(r1) = r2
         end do
      end do
      allocate (pc(s%nf))
      call number_roots(pa, pc, npiece)
      allocate (off(npiece + 1), lst(s%nf))
      off = 0
      do k = 1, s%nf
         off(pc(k) + 1) = off(pc(k) + 1) + 1
      end do
      do p = 1, npiece
         off(p + 1) = off(p + 1) + off(p)
      end do
      at = off
      do k = 1, s%nf
         at(pc(k)) = at(pc(k)) + 1
         lst(at(pc(k))) = k
      end do

      ! the volume on every side, by the divergence theorem: positive
      ! for a region with an end, and for the other one minus the sum of
      ! them
      allocate (sd(2*s%nf))
      call number_roots(up, sd, nside)
      allocate (v(nside), w(nside), endl(npiece), size(npiece), &
                lo(3, npiece), hi(3, npiece), inside(npiece))
      v = 0.0d0
      do k = 1, s%nf
         d = dot_product(near(s%tri(1, k)), &
                         cross(near(s%tri(2, k)), near(s%tri(3, k))))
         v(sd(2*k)) = v(sd(2*k)) + d/6.0d0
         v(sd(2*k - 1)) = v(sd(2*k - 1)) - d/6.0d0
      end do
      do p = 1, npiece
         ! endl: a side of piece p that has no end; size: the volume
         ! that the piece encloses
         endl(p) = 2*lst(off(p) + 1)
         lo(:, p) = huge(1.0d0)
         hi(:, p) = -huge(1.0d0)
         do i = off(p) + 1, off(p + 1)
            k = lst(i)
            do j = 2*k - 1, 2*k
               if (v(sd(j)) < v(sd(endl(p)))) endl(p) = j
            end do
            do j = 1, 3
               lo(:, p) = min(lo(:, p), point(s%tri(j, k)))
               hi(:, p) = max(hi(:, p), point(s%tri(j, k)))
            end do
         end do
         size(p) = -v(sd(endl(p)))
      end do

      ! which region of another piece is the point x of piece p in? Seen
      ! from x the triangles around that region fill 4 pi. The smallest
      ! piece around p counts. In none of them: p is outside, with the
      ! first piece found there (inside(p): a side of the region p is in)
      out_side = 0
      w = 0.0d0
      do p = 1, npiece
         k = lst(off(p) + 1)
         x = (point(s%tri(1, k)) + point(s%tri(2, k)) + &
              point(s%tri(3, k)))/3.0d0
         into = 0
         best = huge(1.0d0)
         do o = 1, npiece
            if (o == p .or. size(o) >= best) cycle
            if (any(x < lo(:, o)) .or. any(x > hi(:, o))) cycle
            do i = off(o) + 1, off(o + 1)
               k = lst(i)
               d = seen(x, k)
               w(sd(2*k)) = w(sd(2*k)) + d
               w(sd(2*k - 1)) = w(sd(2*k - 1)) - d
            end do
            c = 0
            do i = off(o) + 1, off(o + 1)
               k = lst(i)
               do j = 2*k - 1, 2*k
                  ! more than half of 4 pi: x is in there
                  if (w(sd(j)) > 2.0d0*acos(-1.0d0)) c = j
                  w(sd(j)) = 0.0d0
               end do
            end do
            if (c > 0) then
               into = c
               best = size(o)
            end if
         end do
         if (into == 0) then
            if (out_side == 0) out_side = endl(p)
            into = out_side
         end if
         inside(p) = into
      end do
      do p = 1, npiece
         call join(endl(p), inside(p))
      end do
   end subroutine place_pieces

   ! The solid angle of triangle k seen from x, positive if its normal
   ! points away from x (van Oosterom and Strackee, 1983).
   real*8 function seen(x, k)
      real*8, intent(in) :: x(3)
      integer, intent(in) :: k
      real*8 :: a(3), b(3), c(3), la, lb, lc
      a = point(s%tri(1, k)) - x
      b = point(s%tri(2, k)) - x
      c = point(s%tri(3, k)) - x
      la = norm2(a)
      lb = norm2(b)
      lc = norm2(c)
      seen = 2.0d0*atan2(dot_product(a, cross(b, c)), &
                         la*lb*lc + dot_product(a, b)*lc + &
                         dot_product(b, c)*la + dot_product(c, a)*lb)
   end function seen

   ! The regions, their volumes and centers, and their numbers: outside 0,
   ! the others from the lowest center up (then x, then y).
   subroutine number_regions()
      real*8, allocatable :: v(:), c(:, :)
      integer, allocatable :: sd(:), key(:, :), at(:), new(:)
      real*8 :: d, x(3), h
      integer :: k, n, i, j, l, o
      allocate (sd(2*s%nf))
      call number_roots(up, sd, n)
      allocate (v(n), c(3, n), key(3, n), at(n), new(n))
      v = 0.0d0
      c = 0.0d0
      do k = 1, s%nf
         d = dot_product(near(s%tri(1, k)), &
                         cross(near(s%tri(2, k)), &
                               near(s%tri(3, k))))/6.0d0
         ! the center of the tet from the first vertex to the triangle
         x = 0.25d0*(near(s%tri(1, k)) + near(s%tri(2, k)) + &
                     near(s%tri(3, k)))
         v(sd(2*k)) = v(sd(2*k)) + d
         v(sd(2*k - 1)) = v(sd(2*k - 1)) - d
         c(:, sd(2*k)) = c(:, sd(2*k)) + d*x
         c(:, sd(2*k - 1)) = c(:, sd(2*k - 1)) - d*x
      end do
      o = sd(out_side)
      ! centers that differ by less than 1.0d-6 of the model are at the
      ! same height: round-off must not change the numbers
      h = max(maxval(s%x) - minval(s%x), maxval(s%y) - minval(s%y), &
              maxval(s%z) - minval(s%z))*1.0d-6
      num = 0
      do k = 1, n
         if (k == o) cycle
         if (v(k) > 0.0d0) c(:, k) = c(:, k)/v(k)
         key(:, k) = nint([c(3, k), c(1, k), c(2, k)]/h)
         ! into its place in the sorted list
         num = num + 1
         i = num
         do while (i > 1)
            l = at(i - 1)
            j = findloc(key(:, l) /= key(:, k), .true., 1)
            if (j == 0) exit
            if (key(j, l) < key(j, k)) exit
            at(i) = l
            i = i - 1
         end do
         at(i) = k
      end do
      allocate (vol(num), mid(3, num), reg(2*s%nf))
      new = 0
      do i = 1, num
         new(at(i)) = i
         vol(i) = v(at(i))
         mid(:, i) = c(:, at(i)) + point(s%tri(1, 1))
      end do
      reg = new(sd)
   end subroutine number_regions

   ! itetclr0 and itetclr1 of mo_plc
   subroutine write_labels(e)
      integer, intent(out) :: e
      pointer (ip0, ic0), (ip1, ic1)
      integer :: ic0(*), ic1(*)
      character(len=32) :: current, ctype, crank, clen, cinter, cpers, &
                           cio
      character(len=8) :: name
      integer :: j, k, ind, ilen, ityp, ie
      logical :: there(2)
      e = 1
      do j = 1, 2
         name = 'itetclr0'
         if (j == 2) name = 'itetclr1'
         call cmo_get_attparam(name, plc, ind, ctype, crank, clen, &
                               cinter, cpers, cio, ie)
         there(j) = ie == 0
         if (.not. there(j)) cycle
         if (ctype /= 'VINT' .or. crank /= 'scalar' .or. &
             clen /= 'nelements') then
            call fail(name//' of '//trim(plc)//' is not whole '// &
                      'numbers per cell')
            return
         end if
      end do
      call cmo_get_name(current, ie)
      call hf_quiet(1_8)
      do j = 1, 2
         name = 'itetclr0'
         if (j == 2) name = 'itetclr1'
         if (.not. there(j)) &
            call dotask('cmo/addatt/'//trim(plc)//'/'//name// &
                        '/VINT/scalar/nelements/linear/permanent/ /0'// &
                        ' ; finish', ie)
      end do
      call dotask('cmo/select/'//trim(current)//' ; finish', ie)
      call hf_quiet(0_8)
      ! the pointers after both addatt (attributes may move memory)
      call cmo_get_info('itetclr0', plc, ip0, ilen, ityp, ie)
      call cmo_get_info('itetclr1', plc, ip1, ilen, ityp, ie)
      do k = 1, s%nf
         ic0(k) = reg(2*k - 1)
         ic1(k) = reg(2*k)
      end do
      e = 0
   end subroutine write_labels

   ! The regions with volume and center, so that the user can see which
   ! is which.
   subroutine report()
      integer :: m, n
      write (ln, '(a,i0,a,i0)') '  separate pieces of surface: ', &
         npiece, ', regions: ', num
      call to_writloga(ln)
      call to_writloga('    material          volume          center x'// &
                       '             y             z')
      do m = 1, num
         write (ln, '(i12,es16.6,2x,3es14.5)') m, vol(m), mid(:, m)
         call to_writloga(ln)
      end do
      write (ln, '(a12,es16.6)') 'all', sum(vol)
      call to_writloga(ln)
      n = count(reg(1:2*s%nf:2) == reg(2:2*s%nf:2))
      if (n > 0) then
         write (ln, '(a,i0,a)') '  ', n, ' triangles have the same '// &
            'material on both sides: they divide nothing'
         call to_writloga(ln)
      end if
      if (s%labels) then
         call to_writloga('  itetclr0 and itetclr1 of '//trim(plc)// &
                          ' replaced; 0 is outside')
      else
         call to_writloga('  itetclr0 and itetclr1 of '//trim(plc)// &
                          ' set; 0 is outside')
      end if
   end subroutine report

end subroutine plc_labels
