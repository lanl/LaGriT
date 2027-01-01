!-----------------------------------------------------------------------
! plc_surface_lg: a triangle surface with materials on its two sides (a
! PLC, piecewise linear complex), and its edges, patches and feature
! lines. Used by compute / cv_check and compute / plc_check.
!
!   surface_read      a mesh object into a surface_t
!   surface_edges     every edge once, with the triangles on it
!   surface_features  the feature edges, the smooth patches between
!                     them, and which materials are not closed
!   surface_volumes   each material's volume
!   root, number_roots   groups of joined things (union-find)
!-----------------------------------------------------------------------
module plc_surface_lg
   implicit none
   private
   public :: surface_t, surface_read, surface_edges, surface_features, &
             surface_volumes, tri_normal, root, number_roots

   ! vertices (x, y, z) and triangles tri, with their two materials: c0
   ! on the side the normal points to, c1 on the other, 0 outside.
   ! labels: the mesh object had them (itetclr0, itetclr1); if not they
   ! are all 0.
   !
   ! From surface_edges: edge k of ne runs from vertex ev(1, k) to
   ! ev(2, k), the smaller number first. Its triangles are
   ! etri(q), q from eoff(k) + 1 to eoff(k + 1), and edir(q) is 1 if
   ! that triangle runs along it the same way, -1 if backward. hmean:
   ! the mean edge length.
   !
   ! From surface_features: patch(i) the patch of triangle i, of npatch;
   ! edge(:, n) the vertices of feature edge n, of nedge, and fedge(n)
   ! its number among all the edges; nopen(m) at how many edges the
   ! triangles around material m do not close (0: they hold a volume),
   ! and eopen(k) if edge k is one of those (without materials: if it is
   ! on one triangle only; three meet where two regions touch).
   type :: surface_t
      integer :: nn = 0, nf = 0, ne = 0, npatch = 0, nedge = 0
      logical :: labels = .false.
      real*8 :: hmean = 0.0d0
      real*8, allocatable :: x(:), y(:), z(:)
      integer, allocatable :: tri(:, :), c0(:), c1(:)
      integer, allocatable :: ev(:, :), eoff(:), etri(:), edir(:)
      integer, allocatable :: patch(:), edge(:, :), fedge(:), nopen(:)
      logical, allocatable :: eopen(:)
   end type surface_t

contains

   ! ------------------------------------------------- the mesh object

   ! The mesh object mo into s. why: what is wrong with it, blank if
   ! nothing; quads: it holds quads (the caller can say what to do).
   subroutine surface_read(mo, s, why, quads)
      character(len=*), intent(in) :: mo
      type(surface_t), intent(out) :: s
      character(len=*), intent(out) :: why
      logical, intent(out) :: quads
      pointer (ipx, xic), (ipy, yic), (ipz, zic)
      pointer (ipt, itet), (ipo, itetoff), (ipk, itettyp)
      pointer (ip0, ic0), (ip1, ic1)
      real*8 :: xic(*), yic(*), zic(*)
      integer :: itet(*), itetoff(*), itettyp(*), ic0(*), ic1(*)
      integer :: ilen, ityp, i, ier, e0, e1
      why = ' '
      quads = .false.
      call cmo_get_info('nnodes', mo, s%nn, ilen, ityp, ier)
      call cmo_get_info('nelements', mo, s%nf, ilen, ityp, ier)
      if (s%nn < 3 .or. s%nf < 1) then
         why = trim(mo)//' has no triangles'
         return
      end if
      call cmo_get_info('xic', mo, ipx, ilen, ityp, ier)
      call cmo_get_info('yic', mo, ipy, ilen, ityp, ier)
      call cmo_get_info('zic', mo, ipz, ilen, ityp, ier)
      call cmo_get_info('itet', mo, ipt, ilen, ityp, ier)
      call cmo_get_info('itetoff', mo, ipo, ilen, ityp, ier)
      call cmo_get_info('itettyp', mo, ipk, ilen, ityp, ier)
      if (any(itettyp(1:s%nf) /= 3)) then
         why = trim(mo)//' must be triangles only'
         quads = any(itettyp(1:s%nf) == 4)
         return
      end if
      s%x = xic(1:s%nn)
      s%y = yic(1:s%nn)
      s%z = zic(1:s%nn)
      allocate (s%tri(3, s%nf), s%c0(s%nf), s%c1(s%nf))
      do i = 1, s%nf
         s%tri(:, i) = itet(itetoff(i) + 1:itetoff(i) + 3)
      end do
      s%c0 = 0
      s%c1 = 0
      e0 = 1
      e1 = 1
      call mmfindbk('itetclr0', mo, ip0, ilen, e0)
      call mmfindbk('itetclr1', mo, ip1, ilen, e1)
      s%labels = e0 == 0 .and. e1 == 0
      if (s%labels) then
         s%c0 = ic0(1:s%nf)
         s%c1 = ic1(1:s%nf)
      end if
   end subroutine surface_read

   ! --------------------------------------------- groups (union-find)

   ! The root of i in a forest pa, the path halved.
   integer function root(pa, i)
      integer, intent(inout) :: pa(:)
      integer, intent(in) :: i
      root = i
      do while (pa(root) /= root)
         pa(root) = pa(pa(root))
         root = pa(root)
      end do
   end function root

   ! The roots of a forest as the numbers 1, 2, ..., n.
   subroutine number_roots(pa, id, n)
      integer, intent(inout) :: pa(:)
      integer, intent(out) :: id(:), n
      integer, allocatable :: new(:)
      integer :: i, r
      allocate (new(size(pa)))
      new = 0
      n = 0
      do i = 1, size(pa)
         r = root(pa, i)
         if (new(r) == 0) then
            n = n + 1
            new(r) = n
         end if
         id(i) = new(r)
      end do
   end subroutine number_roots

   ! ----------------------------------------------- edges and patches

   ! The unit normal nr of triangle it (0 if it has no area).
   subroutine tri_normal(s, it, nr)
      type(surface_t), intent(in) :: s
      integer, intent(in) :: it
      real*8, intent(out) :: nr(3)
      real*8 :: p(3), q(3), l
      integer :: i1, i2, i3
      i1 = s%tri(1, it)
      i2 = s%tri(2, it)
      i3 = s%tri(3, it)
      p = [s%x(i2) - s%x(i1), s%y(i2) - s%y(i1), s%z(i2) - s%z(i1)]
      q = [s%x(i3) - s%x(i1), s%y(i3) - s%y(i1), s%z(i3) - s%z(i1)]
      nr = [p(2)*q(3) - p(3)*q(2), p(3)*q(1) - p(1)*q(3), &
            p(1)*q(2) - p(2)*q(1)]
      l = sqrt(sum(nr*nr))
      if (l > 0.0d0) nr = nr/l
   end subroutine tri_normal

   ! s%ev, s%eoff, s%etri, s%edir, s%hmean: every side of every
   ! triangle is filed under its smaller vertex, and there the sides
   ! with the same other vertex are one edge.
   subroutine surface_edges(s)
      type(surface_t), intent(inout) :: s
      integer, allocatable :: off(:), at(:), oth(:), tr(:), dir(:), &
                              ev(:, :), eoff(:)
      integer :: i, a, u, v, lo, k, q, n, m
      real*8 :: sm
      allocate (off(s%nn + 1), oth(3*s%nf), tr(3*s%nf), dir(3*s%nf), &
                ev(2, 3*s%nf), eoff(3*s%nf + 1), s%etri(3*s%nf), &
                s%edir(3*s%nf))
      ! count the sides at each vertex, then place them: the other
      ! vertex, the triangle, which way the triangle runs along it
      off = 0
      sm = 0.0d0
      do i = 1, s%nf
         do a = 1, 3
            u = s%tri(a, i)
            v = s%tri(mod(a, 3) + 1, i)
            off(min(u, v) + 1) = off(min(u, v) + 1) + 1
            sm = sm + sqrt((s%x(u) - s%x(v))**2 + &
                           (s%y(u) - s%y(v))**2 + (s%z(u) - s%z(v))**2)
         end do
      end do
      s%hmean = sm/dble(3*s%nf)
      do i = 1, s%nn
         off(i + 1) = off(i + 1) + off(i)
      end do
      at = off
      do i = 1, s%nf
         do a = 1, 3
            u = s%tri(a, i)
            v = s%tri(mod(a, 3) + 1, i)
            lo = min(u, v)
            at(lo) = at(lo) + 1
            oth(at(lo)) = max(u, v)
            tr(at(lo)) = i
            dir(at(lo)) = 1
            if (u > v) dir(at(lo)) = -1
         end do
      end do
      ! the sides at u with the same other vertex: one edge
      n = 0
      m = 0
      do u = 1, s%nn
         do k = off(u) + 1, off(u + 1)
            v = oth(k)
            if (v == 0) cycle
            n = n + 1
            ev(:, n) = [u, v]
            eoff(n) = m
            do q = k, off(u + 1)
               if (oth(q) /= v) cycle
               m = m + 1
               s%etri(m) = tr(q)
               s%edir(m) = dir(q)
               oth(q) = 0
            end do
         end do
      end do
      eoff(n + 1) = m
      s%ne = n
      s%ev = ev(:, 1:n)
      s%eoff = eoff(1:n + 1)
   end subroutine surface_edges

   ! s%patch, s%edge, s%fedge, s%nopen, s%eopen (surface_edges first).
   ! A feature edge: not on exactly two triangles, or between two
   ! triangles with other materials, or a turn of more than angle
   ! degrees. Triangles joined across the other edges are a patch.
   subroutine surface_features(s, angle)
      type(surface_t), intent(inout) :: s
      real*8, intent(in) :: angle
      integer, allocatable :: pa(:), odd(:), fe(:)
      integer :: i, k, q, n, m, t1, t2, r1, r2
      real*8 :: n1(3), n2(3), cs, sg
      logical :: feat
      ! a turn of angle itself is not more than angle, to round-off
      cs = cos(angle*acos(-1.0d0)/180.0d0) - 1.0d-10
      m = max(maxval(s%c0), maxval(s%c1), 0)
      allocate (pa(s%nf), fe(s%ne), odd(0:m), s%nopen(0:m), &
                s%eopen(s%ne))
      do i = 1, s%nf
         pa(i) = i
      end do
      odd = 0
      s%nopen = 0
      n = 0
      do k = 1, s%ne
         ! closed around material m: an even number of its triangles at
         ! every edge
         s%eopen(k) = .false.
         do q = s%eoff(k) + 1, s%eoff(k + 1)
            call flip(s%etri(q))
         end do
         do q = s%eoff(k) + 1, s%eoff(k + 1)
            call settle(s%etri(q))
         end do
         if (.not. s%labels) &
            s%eopen(k) = s%eoff(k + 1) - s%eoff(k) == 1
         feat = s%eoff(k + 1) - s%eoff(k) /= 2
         if (.not. feat) then
            q = s%eoff(k) + 1
            t1 = s%etri(q)
            t2 = s%etri(q + 1)
            feat = min(s%c0(t1), s%c1(t1)) /= &
                   min(s%c0(t2), s%c1(t2)) .or. &
                   max(s%c0(t1), s%c1(t1)) /= max(s%c0(t2), s%c1(t2))
            if (.not. feat) then
               ! two triangles facing the same way run along their edge
               ! in opposite directions
               sg = 1.0d0
               if (s%edir(q) == s%edir(q + 1)) sg = -1.0d0
               call tri_normal(s, t1, n1)
               call tri_normal(s, t2, n2)
               feat = sg*dot_product(n1, n2) < cs
            end if
            if (.not. feat) then
               r1 = root(pa, t1)
               r2 = root(pa, t2)
               if (r1 /= r2) pa(r1) = r2
            end if
         end if
         if (feat) then
            n = n + 1
            fe(n) = k
         end if
      end do
      allocate (s%patch(s%nf))
      call number_roots(pa, s%patch, s%npatch)
      s%nedge = n
      s%fedge = fe(1:n)
      allocate (s%edge(2, n))
      do i = 1, n
         s%edge(:, i) = s%ev(:, fe(i))
      end do

   contains

      ! one more triangle, it, for its materials at the edge at hand
      ! (a triangle with one material on both sides bounds nothing)
      subroutine flip(it)
         integer, intent(in) :: it
         if (s%c0(it) == s%c1(it)) return
         if (s%c0(it) > 0) odd(s%c0(it)) = 1 - odd(s%c0(it))
         if (s%c1(it) > 0) odd(s%c1(it)) = 1 - odd(s%c1(it))
      end subroutine flip

      ! the edge is done: an odd number is an open edge; start anew
      subroutine settle(it)
         integer, intent(in) :: it
         integer :: j, mm
         do j = 1, 2
            mm = s%c0(it)
            if (j == 2) mm = s%c1(it)
            if (mm <= 0) cycle
            if (odd(mm) == 1) then
               s%nopen(mm) = s%nopen(mm) + 1
               s%eopen(k) = .true.
            end if
            odd(mm) = 0
         end do
      end subroutine settle

   end subroutine surface_features

   ! v(m): the volume of material m, from the triangles around it (the
   ! divergence theorem), counted from the surface's first vertex, not
   ! from 0 (UTM coordinates). Only the volume of a closed material
   ! means anything; it is negative if its triangles are turned inside
   ! out.
   subroutine surface_volumes(s, v)
      type(surface_t), intent(in) :: s
      real*8, intent(out) :: v(0:)
      real*8 :: a(3), b(3), c(3), d
      integer :: i, i1, i2, i3
      v = 0.0d0
      do i = 1, s%nf
         i1 = s%tri(1, i)
         i2 = s%tri(2, i)
         i3 = s%tri(3, i)
         a = [s%x(i1) - s%x(1), s%y(i1) - s%y(1), s%z(i1) - s%z(1)]
         b = [s%x(i2) - s%x(1), s%y(i2) - s%y(1), s%z(i2) - s%z(1)]
         c = [s%x(i3) - s%x(1), s%y(i3) - s%y(1), s%z(i3) - s%z(1)]
         d = (a(1)*(b(2)*c(3) - b(3)*c(2)) + &
              a(2)*(b(3)*c(1) - b(1)*c(3)) + &
              a(3)*(b(1)*c(2) - b(2)*c(1)))/6.0d0
         ! the normal points into c0: the triangle faces out of c1
         if (s%c1(i) > 0) v(s%c1(i)) = v(s%c1(i)) + d
         if (s%c0(i) > 0) v(s%c0(i)) = v(s%c0(i)) - d
      end do
   end subroutine surface_volumes

end module plc_surface_lg
