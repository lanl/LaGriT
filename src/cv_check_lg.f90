!-----------------------------------------------------------------------
! cv_check: the LaGriT command
!
!   compute / cv_check / mo_mesh / mo_plc [/ exclude, imt_id_ghost ...]
!           [/ bad_faces, mo_bad [, threshold]]
!
! How well do the control volumes of a tet mesh follow the input
! surface they were made for? Two questions:
!
!   1. Conformity. A control-volume face between two materials (or
!      between a material and an excluded ghost) should lie on the
!      input surface. For each such face: the largest distance of its
!      corners from the surface, over
!        a. the size of its cell: the cube root of the larger of its
!           two volumes (a ghost's is not counted);
!        b. the local feature size of the surface there (below).
!      Reported: how many are beyond 5% and 10%, and the worst.
!   2. Volume. Each material's volume, the control volumes against
!      the input surface.
!
! mo_mesh   tets, the seeds' imt set; changed in nothing
! mo_plc    triangles that share their vertices, with the cell
!           attributes itetclr0 (the material on the side the normal
!           points to) and itetclr1 (the other side), 0 outside, as
!           extract / surfmesh makes them. Without them: no volumes,
!           and conformity all the same (then all the triangles must
!           be turned the same way, for the medial axis). A material
!           whose triangles do not close has no volume to compare.
! exclude   the ghost materials around the model, as in
!           dump / control_volume
!
! bad_faces the faces whose distance from the surface is more than
!           threshold (default 0.05) of the local feature size, as the
!           new mesh object mo_bad: a point at the center of each, with
!             rel_feature  the distance over the local feature size
!             rel_cell     the distance over the cell's size
!             dist         the distance
!             zero_area    1: the face has zero area, 0: it has not
!             vertex_i, vertex_j   its two vertices in mo_mesh
!
! The local feature size at a vertex v of the surface is the smaller of
!   - the thickness radius: the smaller ball of compute / medial_axis /
!     both, corners wider than 60 degrees flagged and not counted;
!   - the distance to the nearest part of the surface that has nothing
!     to do with v. The surface is cut into smooth patches along its
!     feature lines (turns of more than 30 degrees, changes of
!     material, edges not on two triangles). Counted for v: patches
!     that share no vertex with a patch at v; feature lines that touch
!     no patch at v (if v is on a feature line itself: lines that share
!     no vertex with v's).
! Vertices with neither take their neighbors' values, growing along
! the surface. General 3D: no direction, layer or box is assumed.
!
! The control volumes and their faces are cv_dual's
! (cv_dual_run: want_cv_faces), the same as in the ParaView files.
! Many can have zero area (edges whose tets' circumcenters coincide),
! so every share is reported twice: without them, and with them.
!-----------------------------------------------------------------------
module cv_check_lg
   use plc_surface_lg, only: surface_t, root, number_roots
   implicit none
   private
   public :: tree_t, tree_make, tree_near, tree_free, tree_box2, &
             rows_t, rows_make, feature_size, grade

   ! a feature line: a turn of more than this (degrees); a corner of
   ! the medial axis wider than ma_alpha is no thickness
   real*8, parameter, public :: sharp_angle = 30.0d0
   real*8, parameter, public :: ma_alpha = 60.0d0
   ! no feature is looked for farther away than this many mean edges
   real*8, parameter, public :: reach = 20.0d0
   ! how fast the two parts of the feature size grow along the surface
   ! where they have no value of their own
   real*8, parameter :: grow_thick = 0.3d0/0.9d0
   real*8, parameter :: grow_dist = 0.3d0/0.7d0

   ! rows of whole numbers: row i is lst(off(i) + 1:off(i + 1))
   type :: rows_t
      integer, allocatable :: off(:), lst(:)
   end type rows_t

   ! a k-D tree (kdtree.f) over triangles; a line is (a, b, b), a
   ! vertex (a, a, a). grp: a group number per triangle; ngrp: per node
   ! the group of everything below it, 0 if there are several
   type :: tree_t
      integer :: nt = 0
      real*8, allocatable :: x(:), y(:), z(:), sbox(:, :, :)
      integer, allocatable :: tri(:, :), link(:), grp(:), ngrp(:)
   end type tree_t

contains

   ! ------------------------------------------------ rows of numbers

   ! Rows from pairs: val(k) goes in row key(k), once however often it
   ! comes.
   subroutine rows_make(n, key, val, r)
      integer, intent(in) :: n, key(:), val(:)
      type(rows_t), intent(out) :: r
      integer, allocatable :: at(:), all(:)
      integer :: i, k, m, q, w
      allocate (r%off(n + 1), at(n + 1), all(size(key)))
      ! count, then place
      at = 0
      do k = 1, size(key)
         at(key(k) + 1) = at(key(k) + 1) + 1
      end do
      do i = 1, n
         at(i + 1) = at(i + 1) + at(i)
      end do
      r%off = at
      do k = 1, size(key)
         i = key(k)
         at(i) = at(i) + 1
         all(at(i)) = val(k)
      end do
      ! drop the repeats within a row
      m = 0
      w = 0
      do i = 1, n
         q = w + 1
         do k = m + 1, r%off(i + 1)
            if (any(all(q:w) == all(k))) cycle
            w = w + 1
            all(w) = all(k)
         end do
         m = r%off(i + 1)
         r%off(i + 1) = w
      end do
      r%lst = all(1:w)
   end subroutine rows_make

   ! ------------------------------------------------------- the tree

   ! A tree over the triangles tri of the points x, y, z; grp: a group
   ! per triangle (tree_near can leave groups out).
   subroutine tree_make(x, y, z, tri, grp, t, ierr)
      real*8, intent(in) :: x(:), y(:), z(:)
      integer, intent(in) :: tri(:, :), grp(:)
      type(tree_t), intent(out) :: t
      integer, intent(out) :: ierr
      integer :: i, k
      external kdtree
      t%nt = size(tri, 2)
      ierr = 0
      if (t%nt == 0) return
      t%x = x
      t%y = y
      t%z = z
      t%tri = tri
      t%grp = grp
      allocate (t%link(2*t%nt), t%sbox(2, 3, 2*t%nt), t%ngrp(2*t%nt))
      call kdtree(t%x, t%y, t%z, t%tri, t%nt, t%link, t%sbox, ierr)
      if (ierr /= 0) return
      ! children come after their parent: from the last node back
      do i = 2*t%nt - 1, 1, -1
         k = t%link(i)
         if (k < 0) then
            t%ngrp(i) = t%grp(-k)
         else
            t%ngrp(i) = 0
            if (t%ngrp(k) == t%ngrp(k + 1)) t%ngrp(i) = t%ngrp(k)
         end if
      end do
   end subroutine tree_make

   subroutine tree_free(t)
      type(tree_t), intent(inout) :: t
      if (allocated(t%x)) deallocate (t%x, t%y, t%z, t%tri, t%grp, &
                                      t%link, t%sbox, t%ngrp)
      t%nt = 0
   end subroutine tree_free

   ! The triangle it nearest the point p and its distance d, among the
   ! groups g with skip(g) /= mark; only nearer than dmax (it = 0 and
   ! d = dmax if there is none). Down the tree, the nearer child first,
   ! past every box farther than the best so far.
   subroutine tree_near(t, p, skip, mark, dmax, d, it)
      type(tree_t), intent(in) :: t
      real*8, intent(in) :: p(3), dmax
      integer, intent(in) :: skip(:), mark
      real*8, intent(out) :: d
      integer, intent(out) :: it
      integer :: stack(200), top, node, k, a, b, c
      real*8 :: sd(200), best, d1, d2, q(3)
      external closest_pt_tri_lg
      it = 0
      d = dmax
      if (t%nt == 0) return
      best = dmax*dmax
      top = 1
      stack(1) = 1
      sd(1) = tree_box2(t, 1_8, p)
      do while (top > 0)
         node = stack(top)
         d1 = sd(top)
         top = top - 1
         if (d1 >= best) cycle
         if (t%ngrp(node) > 0) then
            if (skip(t%ngrp(node)) == mark) cycle
         end if
         k = t%link(node)
         if (k < 0) then
            a = t%tri(1, -k)
            b = t%tri(2, -k)
            c = t%tri(3, -k)
            call closest_pt_tri_lg(p(1), p(2), p(3), t%x(a), t%y(a), &
                                   t%z(a), t%x(b), t%y(b), t%z(b), &
                                   t%x(c), t%y(c), t%z(c), q(1), &
                                   q(2), q(3), d2)
            if (d2 < best) then
               best = d2
               it = -k
            end if
            cycle
         end if
         d1 = tree_box2(t, k, p)
         d2 = tree_box2(t, k + 1, p)
         ! the farther one first on the stack, the nearer on top
         if (d1 <= d2) then
            stack(top + 1) = k + 1
            sd(top + 1) = d2
            stack(top + 2) = k
            sd(top + 2) = d1
         else
            stack(top + 1) = k
            sd(top + 1) = d1
            stack(top + 2) = k + 1
            sd(top + 2) = d2
         end if
         top = top + 2
      end do
      if (it > 0) d = sqrt(best)
   end subroutine tree_near

   ! The squared distance from p to the box of the tree's node n (0
   ! inside it).
   pure real*8 function tree_box2(t, n, p)
      type(tree_t), intent(in) :: t
      integer, intent(in) :: n
      real*8, intent(in) :: p(3)
      real*8 :: e
      integer :: j
      tree_box2 = 0.0d0
      do j = 1, 3
         e = max(0.0d0, t%sbox(1, j, n) - p(j), p(j) - t%sbox(2, j, n))
         tree_box2 = tree_box2 + e*e
      end do
   end function tree_box2

   ! The feature edges (s%edge) joined at the vertices that have exactly
   ! two of them are a chain: chain(n) of feature edge n, of nchain.
   subroutine chains(s, chain, nchain)
      type(surface_t), intent(in) :: s
      integer, allocatable, intent(out) :: chain(:)
      integer, intent(out) :: nchain
      integer, allocatable :: pa(:), nfe(:), last(:)
      integer :: a, e, v, n, r1, r2
      n = s%nedge
      allocate (pa(n), nfe(s%nn), last(s%nn), chain(n))
      nfe = 0
      do e = 1, n
         pa(e) = e
         nfe(s%edge(:, e)) = nfe(s%edge(:, e)) + 1
      end do
      last = 0
      do e = 1, n
         do a = 1, 2
            v = s%edge(a, e)
            if (nfe(v) == 2 .and. last(v) > 0) then
               r1 = root(pa, e)
               r2 = root(pa, last(v))
               if (r1 /= r2) pa(r1) = r2
            end if
            last(v) = e
         end do
      end do
      call number_roots(pa, chain, nchain)
   end subroutine chains

   ! ---------------------------------------------------- feature size

   ! The local feature size fs at every vertex of s. thick: in, the
   ! radius of the smaller kept medial ball at each vertex (huge: none).
   subroutine feature_size(s, thick, fs, ierr)
      type(surface_t), intent(in) :: s
      real*8, intent(inout) :: thick(:)
      real*8, intent(out) :: fs(:)
      integer, intent(out) :: ierr
      type(tree_t) :: tf, tl
      ! the patches at a vertex; the patches that share a vertex with a
      ! patch; the chains at a vertex, touching a patch, sharing a
      ! vertex with a chain
      type(rows_t) :: pat, pnb, vch, pch, cnb
      integer, allocatable :: key(:), val(:), skp(:), skc(:), &
                              lin(:, :), chain(:)
      real*8 :: far, d, p(3)
      integer :: i, a, b, c, v, n, it, m, nchain

      ! the patches at each vertex, and the patches they touch
      allocate (key(3*s%nf), val(3*s%nf))
      n = 0
      do i = 1, s%nf
         do a = 1, 3
            n = n + 1
            key(n) = s%tri(a, i)
            val(n) = s%patch(i)
         end do
      end do
      call rows_make(s%nn, key, val, pat)
      call joined(pat, s%npatch, pnb)

      ! the same for the chains
      call chains(s, chain, nchain)
      deallocate (key, val)
      allocate (key(2*s%nedge), val(2*s%nedge))
      n = 0
      do i = 1, s%nedge
         do a = 1, 2
            n = n + 1
            key(n) = s%edge(a, i)
            val(n) = chain(i)
         end do
      end do
      call rows_make(s%nn, key, val, vch)
      call joined(vch, nchain, cnb)
      ! the chains that touch a patch at any of their vertices
      n = 0
      do v = 1, s%nn
         n = n + (pat%off(v + 1) - pat%off(v))* &
             (vch%off(v + 1) - vch%off(v))
      end do
      deallocate (key, val)
      allocate (key(n), val(n))
      n = 0
      do v = 1, s%nn
         do a = pat%off(v) + 1, pat%off(v + 1)
            do b = vch%off(v) + 1, vch%off(v + 1)
               n = n + 1
               key(n) = pat%lst(a)
               val(n) = vch%lst(b)
            end do
         end do
      end do
      call rows_make(s%npatch, key, val, pch)

      ! trees over the triangles (group: patch) and the feature edges
      ! (group: chain)
      call tree_make(s%x, s%y, s%z, s%tri, s%patch, tf, ierr)
      if (ierr /= 0) return
      allocate (lin(3, s%nedge))
      do i = 1, s%nedge
         lin(:, i) = [s%edge(1, i), s%edge(2, i), s%edge(2, i)]
      end do
      call tree_make(s%x, s%y, s%z, lin, chain, tl, ierr)
      if (ierr /= 0) return

      ! skp(p) = v: patch p is not counted for v; skc likewise
      allocate (skp(s%npatch), skc(max(nchain, 1)))
      skp = 0
      skc = 0
      far = reach*s%hmean
      do v = 1, s%nn
         fs(v) = huge(1.0d0)
         if (pat%off(v + 1) == pat%off(v)) cycle
         p = [s%x(v), s%y(v), s%z(v)]
         do a = pat%off(v) + 1, pat%off(v + 1)
            i = pat%lst(a)
            skp(pnb%lst(pnb%off(i) + 1:pnb%off(i + 1))) = v
         end do
         call tree_near(tf, p, skp, v, far, d, it)
         if (it > 0) fs(v) = d
         if (vch%off(v + 1) > vch%off(v)) then
            ! on a feature line: its chains and those they meet
            do a = vch%off(v) + 1, vch%off(v + 1)
               c = vch%lst(a)
               skc(cnb%lst(cnb%off(c) + 1:cnb%off(c + 1))) = v
            end do
         else
            ! inside a patch: the chains that touch it
            do a = pat%off(v) + 1, pat%off(v + 1)
               i = pat%lst(a)
               skc(pch%lst(pch%off(i) + 1:pch%off(i + 1))) = v
            end do
         end if
         call tree_near(tl, p, skc, v, min(far, fs(v)), d, m)
         if (m > 0) fs(v) = d
      end do
      call tree_free(tf)
      call tree_free(tl)

      call grade(s, fs, grow_dist)
      call grade(s, thick, grow_thick)
      fs = min(fs, thick)
   end subroutine feature_size

   ! Which of the n things (patches, chains) share a vertex: at row v
   ! of r, the things at vertex v. Each is joined to itself.
   subroutine joined(r, n, j)
      type(rows_t), intent(in) :: r
      integer, intent(in) :: n
      type(rows_t), intent(out) :: j
      integer, allocatable :: key(:), val(:)
      integer :: v, a, b, m
      m = 0
      do v = 1, size(r%off) - 1
         m = m + (r%off(v + 1) - r%off(v))**2
      end do
      allocate (key(m), val(m))
      ! most vertices touch one patch only: that pair once
      m = 0
      do v = 1, size(r%off) - 1
         do a = r%off(v) + 1, r%off(v + 1)
            do b = r%off(v) + 1, r%off(v + 1)
               if (m > 0) then
                  if (key(m) == r%lst(a) .and. val(m) == r%lst(b)) cycle
               end if
               m = m + 1
               key(m) = r%lst(a)
               val(m) = r%lst(b)
            end do
         end do
      end do
      call rows_make(n, key(1:m), val(1:m), j)
   end subroutine joined

   ! Lowers f so that it grows by at most g per unit of length along
   ! the surface's edges (huge: no value yet). Dijkstra's method: the
   ! smallest value first, passed on to its neighbors; a heap (hs, hv)
   ! gives the next smallest.
   subroutine grade(s, f, g)
      type(surface_t), intent(in) :: s
      real*8, intent(inout) :: f(:)
      real*8, intent(in) :: g
      integer, allocatable :: off(:), at(:), nb(:), hv(:), iw(:)
      real*8, allocatable :: hs(:), rw(:)
      integer :: i, a, u, v, n, k, c
      real*8 :: t, x
      ! each vertex's neighbors (both ways along every side)
      allocate (off(s%nn + 1), nb(6*s%nf))
      off = 0
      do i = 1, s%nf
         do a = 1, 3
            off(s%tri(a, i) + 1) = off(s%tri(a, i) + 1) + 2
         end do
      end do
      do i = 1, s%nn
         off(i + 1) = off(i + 1) + off(i)
      end do
      at = off
      do i = 1, s%nf
         do a = 1, 3
            u = s%tri(a, i)
            v = s%tri(mod(a, 3) + 1, i)
            at(u) = at(u) + 1
            nb(at(u)) = v
            at(v) = at(v) + 1
            nb(at(v)) = u
         end do
      end do
      allocate (hs(2*s%nn + 16), hv(2*s%nn + 16))
      n = 0
      do v = 1, s%nn
         if (f(v) < huge(1.0d0)) call push(f(v), v)
      end do
      do while (n > 0)
         t = hs(1)
         v = hv(1)
         ! take the top off: the last entry sinks from the root
         x = hs(n)
         c = hv(n)
         n = n - 1
         i = 1
         do
            k = 2*i
            if (k > n) exit
            if (k < n) then
               if (hs(k + 1) < hs(k)) k = k + 1
            end if
            if (hs(k) >= x) exit
            hs(i) = hs(k)
            hv(i) = hv(k)
            i = k
         end do
         if (n > 0) then
            hs(i) = x
            hv(i) = c
         end if
         if (t > f(v)) cycle
         do k = off(v) + 1, off(v + 1)
            u = nb(k)
            x = t + g*sqrt((s%x(u) - s%x(v))**2 + &
                           (s%y(u) - s%y(v))**2 + (s%z(u) - s%z(v))**2)
            if (x < f(u)) then
               f(u) = x
               call push(x, u)
            end if
         end do
      end do

   contains

      ! put value y at vertex w on the heap
      subroutine push(y, w)
         real*8, intent(in) :: y
         integer, intent(in) :: w
         integer :: j
         if (n == size(hs)) then
            allocate (rw(2*n), iw(2*n))
            rw(1:n) = hs
            iw(1:n) = hv
            call move_alloc(rw, hs)
            call move_alloc(iw, hv)
         end if
         n = n + 1
         j = n
         do while (j > 1)
            if (hs(j/2) <= y) exit
            hs(j) = hs(j/2)
            hv(j) = hv(j/2)
            j = j/2
         end do
         hs(j) = y
         hv(j) = w
      end subroutine push

   end subroutine grade

end module cv_check_lg

! The command: reads it, runs the pieces, writes the report. ierror 0,
! or 1 after an ERROR line.
subroutine cv_check(imsgin, xmsgin, cmsgin, msgtype, nwds, ierror)
   use cv_check_lg
   use plc_surface_lg, only: surface_t, surface_read, surface_edges, &
                             surface_features, surface_volumes
   use dump_control_volume_lg, only: to_writloga, cv_dual_mo_run
   use log_hold_lg, only: hold_begin, hold_speak, hold_quiet, &
                          hold_end, is_verbose
   use run_summary_lg, only: summary_add
   use cv_report_lg, only: line_ok, cv_checks, cv_result, cv_advice, &
                           cv_advice_stop, &
                           count_ghosts, clock_now, done_line
   use cv_dual_run, only: want_cv_faces, cvf_n, cvf_i, cvf_j, &
                          cvf_off, cvf_conn, cvf_xyz, cvf_vol, &
                          cvf_zero, last_model
   implicit none
   integer :: nwds, ierror
   integer :: imsgin(nwds), msgtype(nwds)
   real*8 :: xmsgin(nwds)
   character(len=*) :: cmsgin(nwds)

   type(surface_t) :: s
   type(tree_t) :: tf, tv
   character(len=32) :: mo, plc, current, bad
   character(len=1024) :: options
   character(len=132) :: ln, why
   integer, allocatable :: gx(:), imt(:), one(:), vtx(:, :), pair(:, :)
   ! per face: its distance, that over the cell size and over the
   ! feature size
   real*8, allocatable :: dist(:), rc(:), rf(:), thick(:), fs(:)
   ! per face: the sum of its corners' distances
   real*8, allocatable :: dcor(:)
   ! per pair of materials: faces, beyond 5%, beyond 10% (1 to 3: the
   ! faces with area; 4 to 6: all), and the worst of each
   integer, allocatable :: pn(:, :)
   real*8, allocatable :: pw(:, :), vin(:), vcv(:)
   integer :: i, k, n, q, ierr, nnodes, nx, it, a, b, no_skip(1), nv, &
              mx, mlow, mhigh
   real*8 :: d, p(3), sz, limit, t0
   logical :: quads
   ! the short report: the largest error of a volume and its material
   ! (0: none compared), the ghosts, checks that are not OK
   real*8 :: vworst
   integer :: mworst, nghost, nbad
   ! a face farther off than this part of its cell's size, a volume
   ! more wrong than this: a NOTE (the mesh is not wrong for it)
   real*8, parameter :: face_note = 0.10d0, vol_note = 0.01d0
   ! more than this part of the faces that far off, or a volume more
   ! wrong than this: the cells do not follow the surfaces: LOOK
   real*8, parameter :: share_look = 0.01d0, vol_look = 0.05d0

   ierror = 1

   ! ---- the command
   if (nwds < 4) then
      call fail('mo_mesh and mo_plc are needed:')
      call to_writloga('  compute / cv_check / mo_mesh / mo_plc '// &
                       '[/ exclude, imt_id_ghost ...]')
      call to_writloga('          [/ bad_faces, mo_bad [, threshold]]')
      return
   end if
   if (msgtype(3) /= 3 .or. msgtype(4) /= 3) then
      call fail('mo_mesh and mo_plc must be mesh object names')
      return
   end if
   call cmo_get_name(current, ierr)
   mo = cmsgin(3)
   plc = cmsgin(4)
   options = ' '
   nx = 0
   bad = ' '
   limit = 0.05d0
   allocate (gx(nwds))
   ! the keywords, each with what follows it
   i = 5
   do while (i <= nwds)
      if (msgtype(i) == 3 .and. cmsgin(i) == 'exclude') then
         ! material numbers up to the next word
         i = i + 1
         do while (i <= nwds)
            if (msgtype(i) /= 1) exit
            nx = nx + 1
            gx(nx) = imsgin(i)
            i = i + 1
         end do
         if (nx == 0) then
            call fail('exclude needs at least one material number')
            return
         end if
      else if (msgtype(i) == 3 .and. cmsgin(i) == 'bad_faces') then
         ! a name, and perhaps a number
         if (i == nwds) then
            call fail('bad_faces needs a mesh object name')
            return
         end if
         if (msgtype(i + 1) /= 3) then
            call fail('bad_faces needs a mesh object name')
            return
         end if
         bad = cmsgin(i + 1)
         if (bad == mo .or. bad == plc) then
            call fail('bad_faces would replace '//trim(bad))
            return
         end if
         i = i + 2
         if (i <= nwds) then
            if (msgtype(i) == 1 .or. msgtype(i) == 2) then
               limit = xmsgin(i)
               if (msgtype(i) == 1) limit = dble(imsgin(i))
               if (limit < 0.0d0) then
                  call fail('the threshold must not be negative')
                  return
               end if
               i = i + 1
            end if
         end if
      else
         if (msgtype(i) == 3) then
            call fail('not an option: '//trim(cmsgin(i)))
         else
            call fail('a number where a keyword should be')
         end if
         return
      end if
   end do
   ! cv_dual's own option line
   if (nx > 0) then
      options = 'exclude'
      do i = 1, nx
         write (options, '(a,i0)') trim(options)//', ', gx(i)
      end do
   end if
   call cmo_exist(mo, ierr)
   if (ierr /= 0) then
      call fail('no mesh object '//trim(mo))
      return
   end if
   call cmo_exist(plc, ierr)
   if (ierr /= 0) then
      call fail('no mesh object '//trim(plc))
      return
   end if

   call surface_read(plc, s, why, quads)
   if (why /= ' ') then
      call fail(trim(why))
      if (quads) call to_writloga('  quads: grid2grid / quadtotri2 first')
      return
   end if
   call read_materials(ierr)
   if (ierr /= 0) return

   ! ---- what comes now; then the work, its lines held back
   t0 = clock_now()
   call count_ghosts(mo, gx(1:nx), nghost, why)
   call to_writloga(' ')
   call to_writloga('Check how well the Voronoi cells of '//trim(mo)// &
                    ' conform to the')
   call to_writloga('Piecewise Linear Complex '//trim(plc))
   if (nghost > 0) then
      write (ln, '(a,i0,a)') 'cv_check: the cells of '//trim(mo)// &
         ' against the surfaces '//trim(plc)//', without ', nghost, &
         ' ghosts'
   else
      ln = 'cv_check: the cells of '//trim(mo)//' against the '// &
           'surfaces '//trim(plc)
   end if
   call to_writloga(ln)
   call hold_begin()

   ! ---- the control volumes and their interface faces
   want_cv_faces = .true.
   call cv_dual_mo_run(mo, trim(options), 'compute / cv_check', 1_8, &
                       nnodes, ierr)
   want_cv_faces = .false.
   if (ierr /= 0) then
      call fail('no control volumes: see the lines above')
      call cv_advice_stop(4_8)
      return
   end if

   ! ---- the surface's feature size
   call surface_edges(s)
   call surface_features(s, sharp_angle)
   allocate (thick(s%nn), fs(s%nn))
   call medial_radius(ierr)
   if (ierr /= 0) return
   call feature_size(s, thick, fs, ierr)
   if (ierr /= 0) then
      call fail('no k-D tree for '//trim(plc))
      return
   end if

   ! ---- the faces against the surface
   n = cvf_n
   allocate (dist(n), dcor(n), rc(n), rf(n), one(max(s%nf, s%nn)), &
             vtx(3, s%nn))
   one = 1
   no_skip = 0
   ! the surface's vertices, less those on no triangle (they have no
   ! feature size)
   vtx = 0
   do i = 1, s%nf
      vtx(1, s%tri(:, i)) = 1
   end do
   nv = 0
   do i = 1, s%nn
      if (vtx(1, i) == 0) cycle
      nv = nv + 1
      vtx(:, nv) = i
   end do
   call tree_make(s%x, s%y, s%z, s%tri, one(1:s%nf), tf, ierr)
   call tree_make(s%x, s%y, s%z, vtx(:, 1:nv), one(1:nv), tv, ierr)
   do k = 1, n
      ! the corner farthest from the surface, and the face's center
      dist(k) = 0.0d0
      dcor(k) = 0.0d0
      p = 0.0d0
      do q = cvf_off(k) + 1, cvf_off(k + 1)
         a = cvf_conn(q)
         call tree_near(tf, cvf_xyz(:, a), no_skip, 1_8, &
                        sqrt(huge(1.0d0)), d, it)
         dist(k) = max(dist(k), d)
         p = p + cvf_xyz(:, a)
         dcor(k) = dcor(k) + d
      end do
      p = p/dble(cvf_off(k + 1) - cvf_off(k))
      ! over the larger cell's size
      sz = abs(cvf_vol(cvf_i(k)))
      if (.not. ghost(imt(cvf_j(k)))) &
         sz = max(sz, abs(cvf_vol(cvf_j(k))))
      rc(k) = 0.0d0
      if (sz > 0.0d0) rc(k) = dist(k)/sz**(1.0d0/3.0d0)
      ! over the feature size at the surface vertex nearest the center
      call tree_near(tv, p, no_skip, 1_8, sqrt(huge(1.0d0)), d, it)
      rf(k) = 0.0d0
      if (it == 0) cycle          ! a center that is no number
      it = vtx(1, it)
      if (fs(it) > 0.0d0 .and. fs(it) < huge(1.0d0)) &
         rf(k) = dist(k)/fs(it)
   end do
   call report()
   call hold_speak()
   call short_report(nbad)
   if (bad /= ' ') call bad_faces(ierr)
   call done_line('COMPUTE cv_check', t0)
   if (nbad > 0 .and. .not. is_verbose()) &
      call to_writloga('All the numbers of the checks:')
   call hold_end(nbad > 0)
   call summary_add('cv_check', nbad == 0)
   call tree_free(tf)
   call tree_free(tv)
   deallocate (cvf_i, cvf_j, cvf_off, cvf_conn, cvf_xyz, cvf_vol, &
               cvf_zero)
   ierror = 0

contains

   subroutine fail(why)
      character(len=*), intent(in) :: why
      call hold_speak()
      call hold_end(.true.)
      call to_writloga('ERROR compute / cv_check: '//why)
      ierror = 1
   end subroutine fail

   ! m is an excluded (ghost) material
   logical function ghost(m)
      integer, intent(in) :: m
      ghost = any(gx(1:nx) == m)
   end function ghost

   ! the mesh's vertex materials into imt; tets only
   subroutine read_materials(ier)
      integer, intent(out) :: ier
      pointer (ipi, imt1)
      integer :: imt1(*)
      integer :: ilen, ityp, nen
      call cmo_get_info('nnodes', mo, nnodes, ilen, ityp, ier)
      call cmo_get_info('nodes_per_element', mo, nen, ilen, ityp, ier)
      if (nnodes < 1 .or. nen /= 4) then
         call fail(trim(mo)//' must be a tet mesh')
         ier = 1
         return
      end if
      call cmo_get_info('imt1', mo, ipi, ilen, ityp, ier)
      imt = imt1(1:nnodes)
      ier = 0
   end subroutine read_materials

   ! thick: at each vertex of the surface the radius of its smaller
   ! kept ball of compute / medial_axis. It runs on a copy of mo_plc:
   ! the command adds attributes, and the copy's triangles are all
   ! turned the same way between two materials (the smaller number on
   ! the normal's side), since vertex normals are averages over them.
   subroutine medial_radius(ier)
      integer, intent(out) :: ier
      pointer (ipti, ti), (ipto, to), (ipki, ki), (ipko, ko)
      pointer (ipt, itet), (ipo, itetoff)
      real*8 :: ti(*), to(*)
      integer :: ki(*), ko(*), itet(*), itetoff(*)
      integer :: ilen, ityp, j, e(4)
      character(len=256) :: cbuf
      real*8 :: rmax
      rmax = reach*s%hmean
      call hf_quiet(1_8)
      call dotask('cmo/copy/cv_check_srf/'//trim(plc)//' ; finish', ier)
      call cmo_get_info('itet', 'cv_check_srf', ipt, ilen, ityp, ier)
      call cmo_get_info('itetoff', 'cv_check_srf', ipo, ilen, ityp, ier)
      do j = 1, s%nf
         if (s%c0(j) <= s%c1(j)) cycle
         itet(itetoff(j) + 2) = s%tri(3, j)
         itet(itetoff(j) + 3) = s%tri(2, j)
      end do
      write (cbuf, '(a,f8.3,a,es22.15,a)') &
         'compute/medial_axis/cv_check_ma/cv_check_srf/both/', &
         ma_alpha, '/', rmax, ' ; finish'
      call dotask(trim(cbuf), ier)
      call hf_quiet(0_8)
      call mmfindbk('ma_thick_in', 'cv_check_srf', ipti, ilen, e(1))
      call mmfindbk('ma_thick_out', 'cv_check_srf', ipto, ilen, e(2))
      call mmfindbk('ma_keep_in', 'cv_check_srf', ipki, ilen, e(3))
      call mmfindbk('ma_keep_out', 'cv_check_srf', ipko, ilen, e(4))
      thick = huge(1.0d0)
      ier = 0
      if (any(e /= 0)) then
         ier = 1
         call fail('compute / medial_axis failed on '//trim(plc))
      else
         do j = 1, s%nn
            if (ki(j) == 1 .and. ti(j) > 0.0d0 .and. &
                ti(j) < 2.0d0*rmax*0.999d0) thick(j) = 0.5d0*ti(j)
            if (ko(j) == 1 .and. to(j) > 0.0d0 .and. &
                to(j) < 2.0d0*rmax*0.999d0) &
               thick(j) = min(thick(j), 0.5d0*to(j))
         end do
      end if
      call hf_quiet(1_8)
      call dotask('cmo/delete/cv_check_srf ; finish', ityp)
      call dotask('cmo/delete/cv_check_ma ; finish', ityp)
      call dotask('cmo/select/'//trim(current)//' ; finish', ityp)
      call hf_quiet(0_8)
   end subroutine medial_radius

   ! the mesh object bad: a point at the center of each face beyond
   ! limit (dist over the feature size), its values as attributes; the
   ! current mesh object stays current
   subroutine bad_faces(ier)
      integer, intent(out) :: ier
      pointer (ipx, xb), (ipy, yb), (ipz, zb), (ipi, imtb)
      pointer (ipf, rfb), (ipc, rcb), (ipd, db)
      pointer (ipa, izb), (ip1, ivb), (ip2, jvb)
      real*8 :: xb(*), yb(*), zb(*), rfb(*), rcb(*), db(*)
      integer :: imtb(*), izb(*), ivb(*), jvb(*)
      integer :: j, m, nb, ilen, ityp
      real*8 :: c(3)
      nb = count(rf > limit)
      call hf_quiet(1_8)
      call cmo_exist(bad, ier)
      if (ier == 0) call dotask('cmo/delete/'//trim(bad)// &
                                ' ; finish', ier)
      call dotask('cmo/create/'//trim(bad)//'///tet ; finish', ier)
      call cmo_set_info('nnodes', bad, nb, 1, 1, ier)
      call cmo_set_info('nelements', bad, 0_8, 1, 1, ier)
      call cmo_newlen(bad, ier)
      call add('rel_feature', 'VDOUBLE')
      call add('rel_cell', 'VDOUBLE')
      call add('dist', 'VDOUBLE')
      call add('zero_area', 'VINT')
      call add('vertex_i', 'VINT')
      call add('vertex_j', 'VINT')
      ! the pointers after every addatt (attributes may move memory)
      call cmo_get_info('xic', bad, ipx, ilen, ityp, ier)
      call cmo_get_info('yic', bad, ipy, ilen, ityp, ier)
      call cmo_get_info('zic', bad, ipz, ilen, ityp, ier)
      call cmo_get_info('imt1', bad, ipi, ilen, ityp, ier)
      call cmo_get_info('rel_feature', bad, ipf, ilen, ityp, ier)
      call cmo_get_info('rel_cell', bad, ipc, ilen, ityp, ier)
      call cmo_get_info('dist', bad, ipd, ilen, ityp, ier)
      call cmo_get_info('zero_area', bad, ipa, ilen, ityp, ier)
      call cmo_get_info('vertex_i', bad, ip1, ilen, ityp, ier)
      call cmo_get_info('vertex_j', bad, ip2, ilen, ityp, ier)
      m = 0
      do j = 1, n
         if (.not. rf(j) > limit) cycle
         m = m + 1
         c = center(j)
         xb(m) = c(1)
         yb(m) = c(2)
         zb(m) = c(3)
         imtb(m) = 1
         rfb(m) = rf(j)
         rcb(m) = rc(j)
         db(m) = dist(j)
         izb(m) = 0
         if (cvf_zero(j)) izb(m) = 1
         ivb(m) = cvf_i(j)
         jvb(m) = cvf_j(j)
      end do
      call dotask('cmo/select/'//trim(current)//' ; finish', ier)
      call hf_quiet(0_8)
      if (limit > 0.0d0 .and. limit < 1.0d-3) then
         write (ln, '(a,i0,a,es10.3,a)') '  '//trim(bad)//': ', nb, &
            ' points, the faces beyond', limit, ' of the feature size'
      else
         write (ln, '(a,i0,a,f8.4,a)') '  '//trim(bad)//': ', nb, &
            ' points, the faces beyond', limit, ' of the feature size'
      end if
      call to_writloga(ln)
      ier = 0
   end subroutine bad_faces

   ! a vertex attribute for the mesh object bad
   subroutine add(what, kind)
      character(len=*), intent(in) :: what, kind
      integer :: ier
      call dotask('cmo/addatt/'//trim(bad)//'/'//what//'/'//kind// &
                  '/scalar/nnodes/linear/permanent/ /0 ; finish', ier)
   end subroutine add

   ! the center of face j: the mean of its corners
   function center(j) result(c)
      integer, intent(in) :: j
      real*8 :: c(3)
      integer :: m
      c = 0.0d0
      do m = cvf_off(j) + 1, cvf_off(j + 1)
         c = c + cvf_xyz(:, cvf_conn(m))
      end do
      c = c/dble(cvf_off(j + 1) - cvf_off(j))
   end function center

   ! ---- the report

   subroutine report()
      real*8, allocatable :: sorted(:)
      integer :: j, m
      call to_writloga(' ')
      call to_writloga('cv_check: the control volumes of '//trim(mo)// &
                       ' against the surface '//trim(plc))
      if (n == 0) then
         call to_writloga('  no faces between materials')
      else
         write (ln, '(a,i0,a,i0,a)') '  faces between materials: ', &
            n, ', ', count(cvf_zero), ' of them with zero area'
         call to_writloga(ln)
         call to_writloga('  each face''s largest distance   '// &
                          'beyond 5%         beyond 10%        worst')
         call shares('without the zero-area faces', .not. cvf_zero)
         call shares('with the zero-area faces', &
                     cvf_zero .or. .not. cvf_zero)
         k = maxloc(rf, 1)
         p = center(k)
         write (ln, '(a,3es15.7)') '  worst (feature size) at', p
         call to_writloga(ln)
         write (ln, '(a,i0,a,i0,a)') '    between vertices ', cvf_i(k), &
            ' and ', cvf_j(k), ' of '//trim(mo)
         call to_writloga(ln)
         ! the feature size itself, smallest and median
         sorted = pack(fs, fs < huge(1.0d0))
         if (size(sorted) > 0) then
            call sort(sorted)
            write (ln, '(a,es10.3,a,es10.3)') &
               '  local feature size of the surface: smallest', &
               sorted(1), ', median', sorted(size(sorted)/2 + 1)
            call to_writloga(ln)
         else
            call to_writloga('  the surface has no local feature '// &
                             'size: nothing is near anything')
         end if
         call pairs()
      end if

      ! volumes
      mx = max(maxval(imt), maxval(s%c0), maxval(s%c1), 1)
      allocate (vcv(0:mx), vin(0:mx))
      vcv = 0.0d0
      vin = 0.0d0
      mworst = 0
      vworst = 0.0d0
      do j = 1, nnodes
         if (.not. ghost(imt(j)) .and. imt(j) >= 0) &
            vcv(imt(j)) = vcv(imt(j)) + cvf_vol(j)
      end do
      if (.not. s%labels) then
         call to_writloga('  volumes: '//trim(plc)//' has no '// &
                          'itetclr0 and itetclr1: not compared')
         return
      end if
      call surface_volumes(s, vin)
      call to_writloga('  material   control volumes   surface'// &
                       '           difference')
      do m = 1, mx
         if (vcv(m) == 0.0d0 .and. vin(m) == 0.0d0) cycle
         if (ghost(m)) cycle
         k = 0
         if (m <= ubound(s%nopen, 1)) then
            if (s%nopen(m) > 0) k = 1
         end if
         if (k == 1) then
            write (ln, '(i10,2x,es16.8,2x,a)') m, vcv(m), &
               'surface not closed: not compared'
         else if (vin(m) /= 0.0d0) then
            d = (vcv(m) - vin(m))/vin(m)
            write (ln, '(i10,2x,es16.8,2x,es16.8,2x,es10.2)') m, &
               vcv(m), vin(m), d
            if (mworst == 0 .or. abs(d) > abs(vworst)) then
               mworst = m
               vworst = d
            end if
         else
            write (ln, '(i10,2x,es16.8,2x,a)') m, vcv(m), &
               'not in the surface'
         end if
         call to_writloga(ln)
      end do
   end subroutine report

   ! The short report: each check with its number and OK; the volumes
   ! of the materials. NOTE: a number to look at, the mesh is not wrong
   ! for it. bad: how many checks are not OK.
   subroutine short_report(bad)
      integer, intent(out) :: bad
      character(len=200) :: look
      character(len=160) :: words
      character(len=4) :: w
      integer :: nchecks, nnote, j, m, nfar, narea, kw
      logical :: comp
      real*8 :: worst, c(3), wide, thin
      call cv_checks(nchecks, bad, look, words)
      nnote = 0
      write (ln, '(a,t31,i12)') '  cells', last_model%nkept
      call to_writloga(ln)
      call number('Delaunay violations', last_model%nfatal)
      if (last_model%nfatal == 0 .and. last_model%nviol > 0) &
         call to_writloga('    (tiny ones, from round-off: '// &
                          'mode / verbose / on shows them)')
      call number('negative volumes', last_model%nnegv)
      call number('negative coefficients', last_model%nneg)
      if (last_model%nunused > 0) &
         call number('vertices in no cell', last_model%nunused)
      if (last_model%asked .and. nghost == 0) &
         call line_ok('  exclude, '//trim(last_model%asked_for)// &
                      ': no vertex has this imt', 'LOOK')

      ! the faces with area
      kw = 0
      worst = 0.0d0
      nfar = 0
      narea = count(.not. cvf_zero)
      do j = 1, n
         if (cvf_zero(j)) cycle
         if (rc(j) > face_note) nfar = nfar + 1
         if (rc(j) > worst .or. kw == 0) then
            worst = rc(j)
            kw = j
         end if
      end do
      if (kw == 0) then
         call to_writloga('  no faces between materials')
      else
         nchecks = nchecks + 1
         w = 'OK'
         if (dble(nfar) > share_look*dble(narea)) then
            w = 'LOOK'
            call one_bad(bad, look, 'faces off the surfaces')
         else if (nfar > 0) then
            w = 'NOTE'
            nnote = nnote + 1
         end if
         write (ln, '(a,t31,f12.1,a)') '  worst face off its surface', &
            100.0d0*worst, ' % (of its cell)'
         call line_ok(ln, w)
      end if
      if (mworst > 0) then
         nchecks = nchecks + 1
         w = 'OK'
         if (abs(vworst) > vol_look) then
            w = 'LOOK'
            call one_bad(bad, look, 'volumes of materials')
         else if (abs(vworst) > vol_note) then
            w = 'NOTE'
            nnote = nnote + 1
         end if
         write (ln, '(a,t31,f12.3,a,i0,a)') &
            '  largest error of a volume', 100.0d0*abs(vworst), &
            ' % (material ', mworst, ')'
         call line_ok(ln, w)
      end if

      ! the materials
      if (.not. s%labels) then
         call to_writloga('  volumes: '//trim(plc)//' has no '// &
                          'itetclr0 and itetclr1: not compared')
      else
         call to_writloga('    material           cells          '// &
                          'surfaces     difference')
         do m = 1, mx
            if (vcv(m) == 0.0d0 .and. vin(m) == 0.0d0) cycle
            if (ghost(m)) cycle
            comp = vin(m) /= 0.0d0
            if (open_material(m)) then
               write (ln, '(i12,es16.6,2x,a)') m, vcv(m), &
                  'surface not closed: not compared'
            else if (comp) then
               write (ln, '(i12,es16.6,es18.6,f13.4,a)') m, vcv(m), &
                  vin(m), 100.0d0*(vcv(m) - vin(m))/vin(m), ' %'
            else
               write (ln, '(i12,es16.6,2x,a)') m, vcv(m), &
                  'not in the surface'
            end if
            call to_writloga(ln)
         end do
      end if

      write (words, '(a,i0,a)') 'all ', nchecks, ' checks passed'
      if (nnote > 0) words = 'the mesh can be used'
      call cv_result(nchecks, bad, look, nnote, trim(words))
      if (last_model%nnegv > 0 .or. last_model%nneg > 0 .or. &
          last_model%nunused > 0 .or. &
          last_model%asked) call cv_advice(mo, nghost)

      ! the faces far off: how many, where, and what the numbers say
      ! about the reason
      if (nfar > 0) then
         c = center(kw)
         write (ln, '(a,i0,a,i0,a)') '  ', nfar, ' of ', narea, &
            ' faces are off by more than 10 % of their cell''s size.'
         call to_writloga(ln)
         write (ln, '(a,3(1x,es14.7))') '  The worst is at', c
         call to_writloga(ln)
         ! the size of the cells there, and the model's own size there:
         ! dist/rc and dist/rf
         wide = 0.0d0
         thin = 0.0d0
         m = 0
         do j = 1, n
            if (cvf_zero(j) .or. .not. rc(j) > face_note) cycle
            wide = dist(j)/rc(j)
            thin = huge(1.0d0)
            if (rf(j) > 0.0d0) thin = dist(j)/rf(j)
            if (wide > thin) m = m + 1
         end do
         if (2*m > nfar) then
            call to_writloga('  The cells there are larger than the '// &
                             'model''s own size (a thin part, or two')
            call to_writloga('  surfaces that are close).')
            call to_writloga('  Try: smaller cells there '// &
                             '(createpts: cells_across with t_min),')
            call to_writloga('       or no thin parts (condition / '// &
                             'thin_units with a larger t_min)')
         else
            call to_writloga('  Nothing is thin there. Often the '// &
                             'cells cut across small bends of the')
            call to_writloga('  surface.')
            call to_writloga('  Try: smaller cells there (h_ceiling, '// &
                             'or h_factor of an hfield)')
         end if
      else if (abs(vworst) > vol_note .and. mworst > 0) then
         call to_writloga('  No single face is far off, but '// &
                          'the errors add up.')
         call to_writloga('  Try: smaller cells there (h_ceiling, '// &
                          'or h_factor of an hfield)')
      end if

   end subroutine short_report

   ! one more check that is not OK
   subroutine one_bad(bad, look, what)
      integer, intent(inout) :: bad
      character(len=*), intent(inout) :: look
      character(len=*), intent(in) :: what
      bad = bad + 1
      if (bad > 1) look = trim(look)//','
      look = adjustl(trim(look)//' '//what)
   end subroutine one_bad

   subroutine number(what, k)
      character(len=*), intent(in) :: what
      integer, intent(in) :: k
      write (ln, '(a,t31,i12)') '  '//what, k
      if (k == 0) then
         call line_ok(ln, 'OK')
      else
         call line_ok(ln, 'LOOK')
      end if
   end subroutine number

   ! does the surface of material m not close?
   logical function open_material(m)
      integer, intent(in) :: m
      open_material = .false.
      if (m <= ubound(s%nopen, 1)) open_material = s%nopen(m) > 0
   end function open_material

   ! the block of the faces marked in use: both ratios, and the
   ! distance of their corners from the surface
   subroutine shares(what, use)
      character(len=*), intent(in) :: what
      logical, intent(in) :: use(:)
      integer :: m, np
      m = count(use)
      write (ln, '(2x,a,a,i0)') what, ': ', m
      call to_writloga(ln)
      if (m == 0) return
      call share('over its cell''s size       ', pack(rc, use))
      call share('over the local feature size ', pack(rf, use))
      np = sum(cvf_off(2:n + 1) - cvf_off(1:n), use)
      write (ln, '(4x,a,es10.3,a,es10.3)') &
         'corners from the surface: largest', maxval(dist, use), &
         ', mean', sum(dcor, use)/dble(np)
      call to_writloga(ln)
   end subroutine shares

   ! one line of shares beyond 5% and 10%
   subroutine share(what, r)
      character(len=*), intent(in) :: what
      real*8, intent(in) :: r(:)
      integer :: n5, n10
      n5 = count(r > 0.05d0)
      n10 = count(r > 0.10d0)
      write (ln, '(4x,a,2(i7,a,f7.3,a),f9.3)') what, n5, ' (', &
         100.0d0*n5/dble(size(r)), '%)', n10, ' (', &
         100.0d0*n10/dble(size(r)), '%)', maxval(r)
      call to_writloga(ln)
   end subroutine share

   ! the same per pair of materials, the feature size only
   subroutine pairs()
      integer :: j, m, np2, w
      allocate (pair(2, n), pn(6, n), pw(2, n))
      np2 = 0
      do j = 1, n
         a = imt(cvf_i(j))
         b = imt(cvf_j(j))
         mlow = min(a, b)
         mhigh = max(a, b)
         do m = 1, np2
            if (pair(1, m) == mlow .and. pair(2, m) == mhigh) exit
         end do
         if (m > np2) then
            np2 = m
            pair(:, m) = [mlow, mhigh]
            pn(:, m) = 0
            pw(:, m) = 0.0d0
         end if
         ! w 1: the faces with area; 2: all
         do w = 1, 2
            if (w == 1 .and. cvf_zero(j)) cycle
            a = 3*(w - 1)
            pn(a + 1, m) = pn(a + 1, m) + 1
            if (rf(j) > 0.05d0) pn(a + 2, m) = pn(a + 2, m) + 1
            if (rf(j) > 0.10d0) pn(a + 3, m) = pn(a + 3, m) + 1
            pw(w, m) = max(pw(w, m), rf(j))
         end do
      end do
      call to_writloga('  over the feature size, by materials:')
      call to_writloga('                without zero-area faces  '// &
                       '   with zero-area faces')
      call to_writloga('  materials     faces   >5%  >10%  worst '// &
                       '   faces   >5%  >10%  worst')
      do m = 1, np2
         write (ln, '(i4,a,i4,2(i9,i6,i6,f7.3),a)') pair(1, m), &
            ' and', pair(2, m), pn(1:3, m), pw(1, m), pn(4:6, m), &
            pw(2, m), &
            trim(merge('   ghost', '        ', &
                       ghost(pair(1, m)) .or. ghost(pair(2, m))))
         call to_writloga(ln)
      end do
   end subroutine pairs

   ! r in rising order (heapsort)
   subroutine sort(r)
      real*8, intent(inout) :: r(:)
      integer :: l, e, i1, k1
      real*8 :: t
      e = size(r)
      l = e/2 + 1
      do while (e > 1)
         if (l > 1) then
            l = l - 1
            t = r(l)
         else
            t = r(e)
            r(e) = r(1)
            e = e - 1
         end if
         i1 = l
         do
            k1 = 2*i1
            if (k1 > e) exit
            if (k1 < e) then
               if (r(k1 + 1) > r(k1)) k1 = k1 + 1
            end if
            if (r(k1) <= t) exit
            r(i1) = r(k1)
            i1 = k1
         end do
         r(i1) = t
      end do
   end subroutine sort

end subroutine cv_check
