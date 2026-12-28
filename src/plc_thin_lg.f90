!-----------------------------------------------------------------------
! plc_thin_lg: is anything in a triangle surface thinner, closer or
! shorter than t_min?  Used by compute / plc_check / ... / t_min, T.
!
! The rule. The surface is cut into patches and feature lines (corner
! to corner), as plc_check finds them. For every point p of a patch or
! line, and every other patch or line:
!   - if they do not touch, they are at least t_min apart;
!   - if they touch, they may be closer than t_min only near the place
!     where they touch: the distance is at least sin(min_open) x the
!     distance from p to that place. So they open at min_open degrees
!     or more.
! A patch and the lines around it are not compared. A patch can also be
! too close to itself, where it folds back: only its triangles that face
! each other count (normals more than 120 degrees apart).
! And every feature line is at least t_min long.
!
! No direction, layer or box is assumed.
!
! How. A triangle is cut in two, at the middle of its longest side,
! again and again, but only while something else is within t_min of it;
! most triangles are done after one look. The pieces that are left have
! sides of at most t_min / 2, and the center of each is tested. The
! distances are exact (closest_pt_tri_lg, down the k-D tree of
! cv_check_lg). Centers that are too close to something, and within t_min
! of each other, are one "place".
!
!   thin_find   the test: a surface_t with its edges and features, and
!               the number of each feature edge's line, into a thin_t
!-----------------------------------------------------------------------
module plc_thin_lg
   use plc_surface_lg, only: surface_t, tri_normal, root, number_roots
   use cv_check_lg, only: tree_t, tree_make, tree_free, tree_box2, &
                          rows_t, rows_make
   implicit none
   private
   public :: thin_t, thin_find

   ! two parts that touch must open by this much (degrees)
   real*8, parameter, public :: min_open = 15.0d0
   ! normals with a smaller product than this face each other
   real*8, parameter :: faces = -0.5d0
   ! no angle: the two do not touch, or not near here
   real*8, parameter :: far = 1.0d300

   ! What was found. Group g is patch g, or line g - npatch.
   ! The n points that are too close: x(:, i), its distance gap(i), the
   ! angle at which the two parts open there (degrees, -1 if they do not
   ! touch near it), the area it stands for (0 on a line), its two groups
   ! pair(:, i) and its place.
   ! The np places: pmin(j) its point with the smallest gap, parea(j) its
   ! area, popen(j) the smallest angle in it (-1: none).
   ! share: the area that is too close over the whole area.
   ! length(l): the length of line l; mid(:, l): a point on it.
   type :: thin_t
      integer :: n = 0, np = 0
      real*8 :: share = 0.0d0
      real*8, allocatable :: x(:, :), gap(:), open(:), area(:)
      integer, allocatable :: pair(:, :), place(:), pmin(:)
      real*8, allocatable :: parea(:), popen(:), length(:), mid(:, :)
   end type thin_t

   ! triangles near a point, and how far they are
   type :: found_t
      integer :: n = 0
      integer, allocatable :: it(:)
      real*8, allocatable :: d(:)
   end type found_t

contains

   ! s: with edges and features. line(e): the line of feature edge e, of
   ! nline. tmin: the smallest distance. ierr: not 0 if a tree failed.
   subroutine thin_find(s, line, nline, tmin, t, ierr)
      type(surface_t), intent(in) :: s
      integer, intent(in) :: line(:), nline
      real*8, intent(in) :: tmin
      type(thin_t), intent(out) :: t
      integer, intent(out) :: ierr
      type(tree_t) :: parts, edges
      type(rows_t) :: border, meet
      type(found_t) :: near, seams
      real*8, allocatable :: nr(:, :)
      integer, allocatable :: tri(:, :), grp(:), skip(:), order(:)
      logical, allocatable :: folds(:)
      real*8 :: whole, sina
      integer :: ng, g, e, i, k

      ng = s%npatch + nline
      sina = sin(min_open*acos(-1.0d0)/180.0d0)
      allocate (t%x(3, 64), t%gap(64), t%open(64), t%area(64), &
                t%pair(2, 64))
      call normals()
      call neighbors()

      ! every triangle and every feature edge (a, b, b) in one tree; the
      ! feature edges also in one of their own
      allocate (tri(3, s%nf + s%nedge), grp(s%nf + s%nedge))
      tri(:, 1:s%nf) = s%tri
      grp(1:s%nf) = s%patch
      do e = 1, s%nedge
         tri(:, s%nf + e) = [s%edge(1, e), s%edge(2, e), s%edge(2, e)]
         grp(s%nf + e) = s%npatch + line(e)
      end do
      call tree_make(s%x, s%y, s%z, tri, grp, parts, ierr)
      if (ierr /= 0) return
      grp = 1
      call tree_make(s%x, s%y, s%z, tri(:, s%nf + 1:), &
                     grp(s%nf + 1:), edges, ierr)
      if (ierr /= 0) return

      ! the triangles patch by patch, then the edges line by line:
      ! skip(q) = g while group g is tested says q is not compared with it
      allocate (skip(max(ng, 1)))
      skip = 0
      whole = 0.0d0
      call by_group(s%patch, s%npatch, order)
      g = 0
      do k = 1, s%nf
         i = order(k)
         if (s%patch(i) /= g) then
            g = s%patch(i)
            if (.not. folds(g)) skip(g) = g
            skip(border%lst(border%off(g) + 1:border%off(g + 1))) = g
         end if
         call test_part(s%tri(1, i), s%tri(2, i), s%tri(3, i), i)
      end do
      call by_group(line, nline, order)
      do k = 1, s%nedge
         e = order(k)
         if (s%npatch + line(e) /= g) then
            g = s%npatch + line(e)
            skip(g) = g
            skip(border%lst(border%off(g) + 1:border%off(g + 1))) = g
         end if
         call test_part(s%edge(1, e), s%edge(2, e), s%edge(2, e), 0_8)
      end do
      call tree_free(parts)
      call tree_free(edges)

      call places()
      if (whole > 0.0d0) t%share = sum(t%area(1:t%n))/whole
      call lengths()

   contains

      ! nr: the triangles' normals, to the same side all over a patch (its
      ! two materials are the same everywhere, but not on which side each
      ! is). folds(g): patch g may have triangles that face each other. It
      ! has none if all its normals are within 60 degrees of their mean.
      subroutine normals()
         real*8 :: m(3, s%npatch)
         allocate (nr(3, s%nf), folds(s%npatch))
         m = 0.0d0
         do i = 1, s%nf
            call tri_normal(s, i, nr(:, i))
            if (s%c0(i) > s%c1(i)) nr(:, i) = -nr(:, i)
            m(:, s%patch(i)) = m(:, s%patch(i)) + nr(:, i)
         end do
         folds = .false.
         do i = 1, s%nf
            g = s%patch(i)
            if (dot_product(nr(:, i), m(:, g)) < &
                0.5d0*norm2(m(:, g))) folds(g) = .true.
         end do
      end subroutine normals

      ! border: for each group the groups it is not compared with (a
      ! patch and the lines around it). meet: for each vertex the groups
      ! that are there.
      subroutine neighbors()
         integer, allocatable :: a(:), b(:)
         integer :: q, n
         n = 0
         do e = 1, s%nedge
            n = n + s%eoff(s%fedge(e) + 1) - s%eoff(s%fedge(e))
         end do
         allocate (a(2*n), b(2*n))
         n = 0
         do e = 1, s%nedge
            do q = s%eoff(s%fedge(e)) + 1, s%eoff(s%fedge(e) + 1)
               a(n + 1) = s%patch(s%etri(q))
               b(n + 1) = s%npatch + line(e)
               a(n + 2) = b(n + 1)
               b(n + 2) = a(n + 1)
               n = n + 2
            end do
         end do
         call rows_make(ng, a, b, border)
         deallocate (a, b)
         allocate (a(3*s%nf + 2*s%nedge), b(3*s%nf + 2*s%nedge))
         do i = 1, s%nf
            a(3*i - 2:3*i) = s%tri(:, i)
            b(3*i - 2:3*i) = s%patch(i)
         end do
         do e = 1, s%nedge
            n = 3*s%nf + 2*e
            a(n - 1:n) = s%edge(:, e)
            b(n - 1:n) = s%npatch + line(e)
         end do
         call rows_make(s%nn, a, b, meet)
      end subroutine neighbors

      ! The triangle with the vertices v1, v2, v3 (its number it), or the
      ! feature edge v1 v2 (it = 0, v3 = v2), of group g: cut it up where
      ! something is near, and test the centers of the small pieces.
      subroutine test_part(v1, v2, v3, it)
         integer, intent(in) :: v1, v2, v3, it
         real*8 :: st(3, 3, 200), p(3, 3), c(3), m(3), l(3), r, ar
         integer :: top, j, a, b
         st(:, 1, 1) = [s%x(v1), s%y(v1), s%z(v1)]
         st(:, 2, 1) = [s%x(v2), s%y(v2), s%z(v2)]
         st(:, 3, 1) = [s%x(v3), s%y(v3), s%z(v3)]
         if (it > 0) whole = whole + size3(st(:, :, 1))
         top = 1
         do while (top > 0)
            p = st(:, :, top)
            top = top - 1
            if (it > 0) then
               c = sum(p, 2)/3.0d0
            else
               c = 0.5d0*(p(:, 1) + p(:, 2))
            end if
            r = max(norm2(p(:, 1) - c), norm2(p(:, 2) - c), &
                    norm2(p(:, 3) - c))
            ! nothing within tmin of any of its points: done
            call look(parts, .true., c, tmin + r, .true., it, near)
            if (near%n == 0) cycle
            ! side j lies opposite of vertex j
            do j = 1, 3
               l(j) = norm2(p(:, mod(j, 3) + 1) - p(:, mod(j + 1, 3) + 1))
            end do
            j = maxloc(l, 1)
            if (l(j) > 0.5d0*tmin .and. top < 198) then
               a = mod(j, 3) + 1
               b = mod(j + 1, 3) + 1
               if (it == 0) then
                  a = 1
                  b = 2
               end if
               m = 0.5d0*(p(:, a) + p(:, b))
               st(:, :, top + 1) = p
               st(:, a, top + 1) = m
               st(:, :, top + 2) = p
               st(:, b, top + 2) = m
               ! an edge stays an edge: its third point is its second
               if (it == 0) st(:, 3, top + 1) = st(:, 2, top + 1)
               if (it == 0) st(:, 3, top + 2) = st(:, 2, top + 2)
               top = top + 2
               cycle
            end if
            ar = 0.0d0
            if (it > 0) ar = size3(p)
            call test_point(c, it, ar)
         end do
      end subroutine test_part

      ! Is something too close to p, a point of group g (on triangle it,
      ! 0 on a line), which stands for the area ar?
      subroutine test_point(p, it, ar)
         real*8, intent(in) :: p(3), ar
         integer, intent(in) :: it
         real*8 :: best, d, w, bw
         integer :: j, h, bh
         logical :: known
         call look(parts, .true., p, tmin, .false., it, near)
         best = tmin
         bh = 0
         bw = far
         known = .false.
         do j = 1, near%n
            d = near%d(j)
            if (d >= best) cycle
            h = parts%grp(near%it(j))
            w = far
            if (h /= g) then
               if (.not. known) &
                  call look(edges, .false., p, tmin/sina, .false., it, &
                            seams)
               known = .true.
               w = touching(p, h)
            end if
            if (d >= w*sina) cycle
            best = d
            bh = h
            bw = w
         end do
         if (bh == 0) return
         call more_room()
         t%n = t%n + 1
         t%x(:, t%n) = p
         t%gap(t%n) = best
         t%area(t%n) = ar
         t%pair(:, t%n) = [min(g, bh), max(g, bh)]
         t%open(t%n) = -1.0d0
         if (bw < far) t%open(t%n) = &
            asin(min(1.0d0, best/bw))*180.0d0/acos(-1.0d0)
      end subroutine test_point

      ! The distance from p to the nearest place where group g touches
      ! group h, if it is one of the feature edges in seams or one of
      ! their ends; else far.
      real*8 function touching(p, h)
         real*8, intent(in) :: p(3)
         integer, intent(in) :: h
         integer :: j, q, a, v
         logical :: lg, lh
         real*8 :: d
         touching = far
         do j = 1, seams%n
            q = s%fedge(seams%it(j))
            lg = any(s%patch(s%etri(s%eoff(q) + 1:s%eoff(q + 1))) == g)
            lh = any(s%patch(s%etri(s%eoff(q) + 1:s%eoff(q + 1))) == h)
            if (lg .and. lh) then
               touching = min(touching, seams%d(j))
               cycle
            end if
            do a = 1, 2
               v = s%edge(a, seams%it(j))
               lg = any(meet%lst(meet%off(v) + 1:meet%off(v + 1)) == g)
               lh = any(meet%lst(meet%off(v) + 1:meet%off(v + 1)) == h)
               if (.not. (lg .and. lh)) cycle
               ! an end farther away than the edges were looked for says
               ! nothing: a nearer place may have been left out
               d = norm2([s%x(v), s%y(v), s%z(v)] - p)
               if (d < tmin/sina) touching = min(touching, d)
            end do
         end do
      end function touching

      ! f: the triangles of the tree tr nearer than rad to p. In the tree
      ! of all parts (all) without the groups that skip leaves out, and a
      ! triangle of group g itself counts only if it faces triangle it.
      ! one: stop at the first one.
      subroutine look(tr, all, p, rad, one, it, f)
         type(tree_t), intent(in) :: tr
         real*8, intent(in) :: p(3), rad
         logical, intent(in) :: all, one
         integer, intent(in) :: it
         type(found_t), intent(inout) :: f
         integer :: stack(200), top, node, k, a, b, c, j
         real*8 :: r2, d2, q(3)
         external closest_pt_tri_lg
         f%n = 0
         if (tr%nt == 0) return
         if (.not. allocated(f%it)) allocate (f%it(64), f%d(64))
         r2 = rad*rad
         top = 1
         stack(1) = 1
         do while (top > 0)
            node = stack(top)
            top = top - 1
            if (tree_box2(tr, node, p) >= r2) cycle
            if (all .and. tr%ngrp(node) > 0) then
               if (skip(tr%ngrp(node)) == g) cycle
            end if
            k = tr%link(node)
            if (k > 0) then
               stack(top + 1) = k
               stack(top + 2) = k + 1
               top = top + 2
               cycle
            end if
            j = -k
            if (all) then
               if (tr%grp(j) == g) then
                  if (dot_product(nr(:, it), nr(:, j)) >= faces) cycle
               end if
            end if
            a = tr%tri(1, j)
            b = tr%tri(2, j)
            c = tr%tri(3, j)
            call closest_pt_tri_lg(p(1), p(2), p(3), tr%x(a), tr%y(a), &
                                   tr%z(a), tr%x(b), tr%y(b), tr%z(b), &
                                   tr%x(c), tr%y(c), tr%z(c), q(1), &
                                   q(2), q(3), d2)
            if (d2 >= r2) cycle
            if (f%n == size(f%it)) then
               f%it = [f%it, f%it]
               f%d = [f%d, f%d]
            end if
            f%n = f%n + 1
            f%it(f%n) = j
            f%d(f%n) = sqrt(d2)
            if (one) return
         end do
      end subroutine look

      ! room for one more point in t
      subroutine more_room()
         if (t%n < size(t%gap)) return
         t%x = reshape([t%x, t%x], [3_8, 2*size(t%gap, kind=8)])
         t%pair = reshape([t%pair, t%pair], [2_8, 2*size(t%gap, kind=8)])
         t%gap = [t%gap, t%gap]
         t%open = [t%open, t%open]
         t%area = [t%area, t%area]
      end subroutine more_room

      ! The points into places: points within tmin of each other are at one
      ! place, whatever they belong to. (By pair of groups, one spot is
      ! several places, and the finer the pieces the more there are.)
      subroutine places()
         type(tree_t) :: pts
         type(found_t) :: f
         integer, allocatable :: pa(:), one(:, :), id(:)
         integer :: j, r1, r2
         allocate (t%place(t%n))
         if (t%n == 0) then
            allocate (t%pmin(0), t%parea(0), t%popen(0))
            return
         end if
         allocate (pa(t%n), one(3, t%n), id(t%n))
         do i = 1, t%n
            pa(i) = i
            one(:, i) = i
            id(i) = 1
         end do
         call tree_make(t%x(1, 1:t%n), t%x(2, 1:t%n), t%x(3, 1:t%n), &
                        one, id, pts, ierr)
         if (ierr /= 0) return
         do i = 1, t%n
            call look(pts, .false., t%x(:, i), tmin, .false., i, f)
            do j = 1, f%n
               k = f%it(j)
               if (k <= i) cycle
               r1 = root(pa, i)
               r2 = root(pa, k)
               if (r1 /= r2) pa(r2) = r1
            end do
         end do
         call tree_free(pts)
         call number_roots(pa, t%place, t%np)
         allocate (t%pmin(t%np), t%parea(t%np), t%popen(t%np))
         t%pmin = 0
         t%parea = 0.0d0
         t%popen = -1.0d0
         do i = 1, t%n
            j = t%place(i)
            t%parea(j) = t%parea(j) + t%area(i)
            if (t%pmin(j) == 0) t%pmin(j) = i
            if (t%gap(i) < t%gap(t%pmin(j))) t%pmin(j) = i
            if (t%open(i) < 0.0d0) cycle
            if (t%popen(j) < 0.0d0 .or. t%open(i) < t%popen(j)) &
               t%popen(j) = t%open(i)
         end do
      end subroutine places

      ! the length of every feature line, and a point on it (the middle of
      ! one of its edges)
      subroutine lengths()
         real*8 :: a(3), b(3)
         allocate (t%length(nline), t%mid(3, nline))
         t%length = 0.0d0
         do e = 1, s%nedge
            a = [s%x(s%edge(1, e)), s%y(s%edge(1, e)), s%z(s%edge(1, e))]
            b = [s%x(s%edge(2, e)), s%y(s%edge(2, e)), s%z(s%edge(2, e))]
            t%length(line(e)) = t%length(line(e)) + norm2(b - a)
            t%mid(:, line(e)) = 0.5d0*(a + b)
         end do
      end subroutine lengths

   end subroutine thin_find

   ! the area of a triangle, its corners in p(:, 1), p(:, 2), p(:, 3)
   pure real*8 function size3(p)
      real*8, intent(in) :: p(3, 3)
      real*8 :: u(3), v(3)
      u = p(:, 2) - p(:, 1)
      v = p(:, 3) - p(:, 1)
      size3 = 0.5d0*norm2([u(2)*v(3) - u(3)*v(2), &
                           u(3)*v(1) - u(1)*v(3), &
                           u(1)*v(2) - u(2)*v(1)])
   end function size3

   ! order: 1 to size(id) sorted by id, which is 1 to n
   subroutine by_group(id, n, order)
      integer, intent(in) :: id(:), n
      integer, allocatable, intent(out) :: order(:)
      integer, allocatable :: at(:)
      integer :: i, g
      allocate (at(n + 1), order(size(id)))
      at = 0
      do i = 1, size(id)
         at(id(i) + 1) = at(id(i) + 1) + 1
      end do
      do g = 1, n
         at(g + 1) = at(g + 1) + at(g)
      end do
      do i = 1, size(id)
         at(id(i)) = at(id(i)) + 1
         order(at(id(i))) = i
      end do
   end subroutine by_group

end module plc_thin_lg
