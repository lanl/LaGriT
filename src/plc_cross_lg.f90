!-----------------------------------------------------------------------
! plc_cross_lg: parts of a model's surfaces that cross or touch.
!
! Two triangles of a PLC may have only whole vertices or a whole edge in
! common, and two line cells of a 2D model only a whole vertex. Any other
! point that they have in common is a mistake. Each pair is decided
! exactly (lg_tri_cross.c); only pairs whose boxes touch are tested.
!
! For compute / plc_check, and for createpts / conforming_voronoi with
! h_floor.
!-----------------------------------------------------------------------
module plc_cross_lg
   use cv_check_lg, only: tree_t, tree_make, tree_free
   implicit none
   private
   public :: crossing_triangles, crossing_lines

contains

   ! The pairs among the triangles tri(:, j) of the vertices x, y, z that
   ! cross or touch. skip(j): leave triangle j out (it has no area, so no
   ! sides). n: how many pairs; the first ones, as many as pair has room
   ! for: pair(:, k) and a point at(:, k) that the two have in common.
   ! ierr: not 0 if the search tree could not be made.
   subroutine crossing_triangles(x, y, z, tri, skip, n, pair, at, ierr)
      real*8, intent(in) :: x(:), y(:), z(:)
      integer, intent(in) :: tri(:, :)
      logical, intent(in) :: skip(:)
      integer, intent(out) :: n, pair(:, :), ierr
      real*8, intent(out) :: at(:, :)
      type(tree_t) :: t1
      real*8 :: p(3, 3), q(3, 3), lo(3), hi(3), c(3)
      integer :: stack(200), top, j, k, m, i, yes
      n = 0
      call tree_make(x, y, z, tri, [(j, j=1, size(tri, 2))], t1, ierr)
      if (ierr /= 0) return
      do j = 1, size(tri, 2)
         if (skip(j)) cycle
         do m = 1, 3
            p(:, m) = [x(tri(m, j)), y(tri(m, j)), z(tri(m, j))]
         end do
         lo = minval(p, 2)
         hi = maxval(p, 2)
         ! down the tree to the triangles after j whose boxes touch its own
         top = 1
         stack(1) = 1
         do while (top > 0)
            i = stack(top)
            top = top - 1
            if (any(t1%sbox(1, :, i) > hi .or. t1%sbox(2, :, i) < lo)) cycle
            k = t1%link(i)
            if (k > 0) then
               stack(top + 1) = k
               stack(top + 2) = k + 1
               top = top + 2
               cycle
            end if
            k = -k
            if (k <= j .or. skip(k)) cycle
            do m = 1, 3
               q(:, m) = [x(tri(m, k)), y(tri(m, k)), z(tri(m, k))]
            end do
            call lg_tri_cross(p, q, yes, c)
            if (yes == 0) cycle
            n = n + 1
            if (n > size(pair, 2)) cycle
            pair(:, n) = [j, k]
            at(:, n) = c
         end do
      end do
      call tree_free(t1)
   end subroutine crossing_triangles

   ! The same for the line cells sg(:, k) of a 2D model, along x: each with
   ! the ones that begin before it ends. at: x and y, near the place
   subroutine crossing_lines(x, y, sg, n, pair, at)
      real*8, intent(in) :: x(:), y(:)
      integer, intent(in) :: sg(:, :)
      integer, intent(out) :: n, pair(:, :)
      real*8, intent(out) :: at(:, :)
      integer, allocatable :: o(:)
      real*8, allocatable :: a(:), b(:)
      real*8 :: p(2, 2), q(2, 2)
      integer :: i, j, k, m, yes, ns
      ns = size(sg, 2)
      n = 0
      a = [(min(x(sg(1, k)), x(sg(2, k))), k=1, ns)]
      b = [(max(x(sg(1, k)), x(sg(2, k))), k=1, ns)]
      o = [(k, k=1, ns)]
      call in_order(a, o)
      do i = 1, ns
         k = o(i)
         do m = 1, 2
            p(:, m) = [x(sg(m, k)), y(sg(m, k))]
         end do
         do j = i + 1, ns
            if (a(o(j)) > b(k)) exit
            do m = 1, 2
               q(:, m) = [x(sg(m, o(j))), y(sg(m, o(j)))]
            end do
            if (minval(q(2, :)) > maxval(p(2, :)) .or. &
                maxval(q(2, :)) < minval(p(2, :))) cycle
            call lg_seg_cross(p, q, yes)
            if (yes == 0) cycle
            n = n + 1
            if (n > size(pair, 2)) cycle
            pair(:, n) = [min(k, o(j)), max(k, o(j))]
            ! the middle of the box that both boxes have in common
            at(:, n) = 0.5d0*(max(minval(p, 2), minval(q, 2)) + &
                              min(maxval(p, 2), maxval(q, 2)))
         end do
      end do
   end subroutine crossing_lines

   ! The numbers at in the order of key(at), the smallest first. (A merge
   ! sort.)
   recursive subroutine in_order(key, at)
      real*8, intent(in) :: key(:)
      integer, intent(inout) :: at(:)
      integer, allocatable :: a(:), b(:)
      integer :: i, j, k, m
      m = size(at)/2
      if (m == 0) return
      a = at(1:m)
      b = at(m + 1:)
      call in_order(key, a)
      call in_order(key, b)
      i = 1
      j = 1
      do k = 1, size(at)
         if (i > size(a)) then
            at(k) = b(j)
            j = j + 1
         else if (j > size(b)) then
            at(k) = a(i)
            i = i + 1
         else if (key(a(i)) <= key(b(j))) then
            at(k) = a(i)
            i = i + 1
         else
            at(k) = b(j)
            j = j + 1
         end if
      end do
   end subroutine in_order

end module plc_cross_lg
