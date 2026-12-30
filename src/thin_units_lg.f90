!-----------------------------------------------------------------------
! thin_units_lg: no unit of a tet mesh thinner than t_min. Used by
! condition / thin_units (condition_lg.f90).
!
! How.
! 1. Thickness. For every unit (the tets of one itetclr), at each of its
!    vertices: the distance through the unit to the part of its boundary
!    that faces the vertex. Measured once, on the model as it came.
! 2. Cut. A unit that is thinner than t_min somewhere is cut where it is
!    over x t_min thick (a little more than t_min, so that the end that
!    is left is not thin itself). Vertices that face each other across a
!    unit get the same thickness, so the cut is a straight wall. The cut
!    goes on through the thin units above and below, along lines of
!    vertices that face each other (a stack), so the pieces of a stack
!    have the same outline.
! 3. Give away. Each piece of a thin part goes to a neighbor unit that
!    is thick along at least a quarter of its surface: the first such
!    unit on the list prefer, else the one that takes the most of the
!    part. Where that unit ends, the rest goes to the next one.
! 4. Small bits, where two cuts cross, go to the unit they share most
!    surface with; so do separate pieces of a unit that are smaller
!    than a cube of side 2 x t_min.
! The surfaces between units do not move. New ones are only the cuts.
!
!   thin_units   steps 1 to 4 on a model_t
!
! No direction, layer or box is assumed, but step 2 needs vertices that
! face each other: stacked layers (hextotet / 24 of a stack) have them.
! Turned by any angle, a model gives the same tets. A vertex that faces
! none, inside a unit or in the middle of one of its walls, does not take
! part: it gets the thickness of its place between the surfaces (settle),
! so that the wall of a cut is straight from one surface to the other.
!
! A model in 2D is a strip of tets between two copies of its triangles,
! 2 x t_min wide (strip below): so 8 t_min**3 is 4 t_min**2 of it, a square
! of side 2 x t_min, and all limits are the same. Its two sides do not
! count as surfaces, and what is on one side is always also on the other.
!
!   strip        triangles as such a model
!   front        and back: the triangles on its front side
!-----------------------------------------------------------------------
module thin_units_lg
   use plc_surface_lg, only: root, number_roots
   use cv_check_lg, only: tree_t, tree_make, tree_free, tree_box2
   implicit none
   private
   public :: model_t, thin_units, strip, front

   ! The tets: nv vertices x(:, v), nt tets tet(:, i) (LaGriT's order),
   ! each in unit(i), one of nu. unit0(i): its unit before step 3; the
   ! volume of tet i is vol(i). flat: a strip, width wide; vertex v of
   ! the front, v = 1 to nv/2, is v + nv/2 at the back.
   type :: model_t
      logical :: flat = .false.
      real*8 :: width = 0.0d0
      integer :: nv = 0, nt = 0, nu = 0
      real*8, allocatable :: x(:, :), vol(:)
      integer, allocatable :: tet(:, :), unit(:), unit0(:)
   end type model_t

   ! face a of a tet, opposite of vertex a, seen from outside
   integer, parameter :: fc(3, 4) = reshape( &
                         [2, 3, 4, 1, 4, 3, 1, 2, 4, 1, 3, 2], [3, 4])

   ! ---- the numbers of the method (lengths and volumes in t_min)
   ! normals with a smaller product than this face each other. Wide: the
   ! thickness must not jump from vertex to vertex, or the cut lands in
   ! the wrong place
   real*8, parameter :: faces = -0.5d0
   ! no thickness is measured over this
   real*8, parameter :: far_t = 6.0d0
   ! a cut nearer to a vertex than this share of its edge goes through
   ! the vertex, so that no tiny edges are made
   real*8, parameter :: snap = 0.3d0
   ! the vertex across is looked for within this x the thickness (steep
   ! layers: the vertical gap is larger than the thickness), and in the
   ! direction of an inward normal, cosine at least aim
   real*8, parameter :: reach = 1.6d0, aim = 0.6d0
   ! if they are not each other's nearest, they are only a pair if their
   ! thickness differs by less than this share. (Else, in steep layers,
   ! whole rows of vertices would become one group, and its mean is too
   ! thick for the thin ones.)
   real*8, parameter :: alike_t = 0.1d0
   ! a stack goes on through a unit that is under this x the cut
   ! thickness there. Well past the cut, or the carried cuts go wrong
   real*8, parameter :: link = 9.0d0
   ! a piece can go to a unit that has this share of its surface
   real*8, parameter :: along = 0.25d0
   ! a thin part stays if less than this volume of it is under t_min
   real*8, parameter :: crumb = 0.16d0
   ! small bits and separate pieces under these volumes move (step 4)
   real*8, parameter :: bit = 24.0d0, island = 8.0d0
   ! two lengths, areas or volumes that differ by less than this share
   ! are the same: a tie does not hang on the last digit
   real*8, parameter :: same = 1.0d-9

   ! the same for a vertex inside a unit. It must not move: the wall
   ! would bend there, in a thin unit into flat ledges
   real*8, parameter :: snap_in = 1.0d-3

   ! no value: the vertex is not in that unit
   real*8, parameter :: none = -1.0d0

contains

   ! tmin: nothing thinner than this is left. over: see step 2. prefer:
   ! units (numbers 1 to nu) that take thin parts first, the first one
   ! first. why: what is wrong with the model, blank if nothing.
   subroutine thin_units(m, tmin, over, prefer, why)
      type(model_t), intent(inout) :: m
      real*8, intent(in) :: tmin, over
      integer, intent(in) :: prefer(:)
      character(len=*), intent(out) :: why

      ! f(v, u): unit u's thickness at vertex v; f(v, nu + b): the
      ! thickness that cut b was made with, carried to every vertex
      real*8, allocatable :: f(:, :)
      integer :: nf
      ! xc: the coordinates from the middle (large ones lose digits)
      real*8, allocatable :: xc(:, :)
      ! nbr(a, i): the tet behind face a of tet i, 0 if none
      integer, allocatable :: nbr(:, :)
      ! the unit's facets, facing out of it, and their unit normals
      integer, allocatable :: g(:, :)
      real*8, allocatable :: gn(:, :)
      integer :: ng
      type(tree_t) :: tree
      ! the directions a boundary vertex v faces: dn(:, q), q from
      ! dhead(v) on along dnext; dkey: the same, rounded
      integer, allocatable :: dhead(:), dnext(:), dkey(:, :)
      real*8, allocatable :: dn(:, :)
      integer :: nd
      ! pairs of vertices on one line: lk(1:2, q), for the stack
      ! (lk(3, q) = 0) or only while unit lk(3, q) is cut
      integer, allocatable :: lk(:, :)
      integer :: nl
      ! a vertex made by a cut: on edge on(1:2, v), at share on_s(v) of
      ! it, by the cut of unit by(v). The first nv0 came with the model
      integer, allocatable :: on(:, :), by(:)
      real*8, allocatable :: on_s(:)
      integer :: nv0
      ! a vertex v inside a unit lies between the two facets with the
      ! vertices iv(1:3, v) and iv(4:6, v): its place, as shares iw(:, v)
      ! of these six. inside(v): so is v, or it lies on an edge to one
      integer, allocatable :: iv(:, :)
      real*8, allocatable :: iw(:, :)
      logical, allocatable :: inside(:)
      ! v has its place from unit placed(v), 0: none, which is place_t(v)
      ! thick there; v faces another vertex, in some unit
      integer, allocatable :: placed(:)
      real*8, allocatable :: place_t(:)
      logical, allocatable :: paired(:)
      ! the tets at each vertex: slot 4 (i - 1) + a is vertex a of tet
      ! i; thead(v) is v's first slot, tnext the next one
      integer, allocatable :: thead(:), tnext(:)
      ! the vertices that move with v: those with its number in cls
      ! (cls(v), and the list of each class: chead, cnext)
      integer, allocatable :: cls(:), chead(:), cnext(:)
      ! still(q): unit c is cut already at the vertices of class q, and
      ! the cuts through the other units must end there
      logical, allocatable :: still(:)
      real*8 :: hc, far
      integer :: u, i, ierr
      logical, allocatable :: cut_it(:)

      why = ' '
      hc = over*tmin
      far = far_t*tmin
      nv0 = m%nv
      call volumes()
      call match_faces(ierr)
      if (ierr /= 0) then
         why = 'three tets share a face'
         return
      end if

      ! 1. the thickness, and who faces whom
      nf = m%nu
      allocate (f(m%nv, 2*m%nu), xc(3, m%nv), dhead(m%nv), lk(3, 1024))
      allocate (iv(6, m%nv), iw(6, m%nv), inside(m%nv), &
                paired(m%nv), placed(m%nv), place_t(m%nv))
      inside = .false.
      paired = .false.
      placed = 0
      place_t = far
      iv = 0
      iw = 0.0d0
      f = none
      dhead = 0
      nl = 0
      do i = 1, 3
         xc(i, :) = m%x(i, 1:m%nv) - sum(m%x(i, 1:m%nv))/dble(m%nv)
      end do
      do u = 1, m%nu
         call unit_facets(u, ierr)
         if (ierr /= 0) then
            why = 'the search tree could not be made'
            return
         end if
         call thickness(u)
         call pair_up(u)
         call tree_free(tree)
      end do
      ! in the middle of a wall, and facing no vertex in any unit: also
      ! only a place
      inside = inside .or. (placed > 0 .and. .not. paired)
      do u = 1, m%nu
         call settle(u)
      end do
      if (m%flat) then
         ! the front and the back of a strip stay the same
         do i = 1, nv0/2
            call add_link(i, i + nv0/2, 0_8)
         end do
      end if

      ! 2. cut the units that are thin somewhere
      cut_it = [(is_thin_somewhere(u), u=1, m%nu)]
      call start_cuts()
      do u = 1, m%nu
         if (cut_it(u)) call cut_stack(u)
      end do

      ! 3 and 4
      m%unit0 = m%unit(1:m%nt)
      call volumes()
      call match_faces(ierr)
      if (ierr /= 0) then
         why = 'three tets share a face, after the cuts'
         return
      end if
      call give_away()
      call islands()

   contains

      ! ------------------------------------------------ the tets

      ! m%vol
      subroutine volumes()
         real*8 :: a(3), b(3), c(3)
         integer :: k
         m%vol = [(0.0d0, k=1, m%nt)]
         do k = 1, m%nt
            a = m%x(:, m%tet(2, k)) - m%x(:, m%tet(1, k))
            b = m%x(:, m%tet(3, k)) - m%x(:, m%tet(1, k))
            c = m%x(:, m%tet(4, k)) - m%x(:, m%tet(1, k))
            m%vol(k) = abs(dot_product(cross(a, b), c))/6.0d0
         end do
      end subroutine volumes

      ! nbr: every face is filed under its smallest vertex; the second
      ! tet that comes with the same face is the first one's neighbor.
      subroutine match_faces(ier)
         integer, intent(out) :: ier
         integer, allocatable :: head(:), next(:), key(:, :)
         integer :: k, a, s(3), q, t
         ier = 1
         if (allocated(nbr)) deallocate (nbr)
         allocate (nbr(4, m%nt), head(m%nv), next(4*m%nt), &
                   key(2, 4*m%nt))
         nbr = 0
         head = 0
         do k = 1, m%nt
            do a = 1, 4
               s = m%tet(fc(:, a), k)
               t = maxval(s)
               key(:, 4*k + a - 4) = [sum(s) - t - minval(s), t]
               t = minval(s)
               q = head(t)
               do while (q > 0)
                  if (all(key(:, q) == key(:, 4*k + a - 4))) exit
                  q = next(q)
               end do
               if (q == 0) then
                  next(4*k + a - 4) = head(t)
                  head(t) = 4*k + a - 4
               else
                  if (nbr(mod(q - 1, 4) + 1, (q + 3)/4) /= 0) return
                  nbr(mod(q - 1, 4) + 1, (q + 3)/4) = k
                  nbr(a, k) = (q + 3)/4
               end if
            end do
         end do
         ier = 0
      end subroutine match_faces

      ! ------------------------------------------- 1. the thickness

      ! Face a of tet k is on one of the two sides of a strip.
      logical function on_side(a, k)
         integer, intent(in) :: a, k
         integer :: s(3)
         on_side = m%flat
         if (.not. m%flat) return
         s = m%tet(fc(:, a), k)
         on_side = all(s <= nv0/2) .or. all(s > nv0/2)
      end function on_side

      ! Unit w's boundary: g, gn, the tree over it, and the directions
      ! that each of its vertices faces. Facets of no area are left out.
      subroutine unit_facets(w, ier)
         integer, intent(in) :: w
         integer, intent(out) :: ier
         real*8, allocatable :: ar(:)
         integer, allocatable :: one(:)
         integer :: k, a, j, n, q, key(3)
         real*8 :: big
         ! count, then fill
         do n = 0, 1
            ng = 0
            do k = 1, m%nt
               if (m%unit(k) /= w) cycle
               do a = 1, 4
                  j = nbr(a, k)
                  if (j > 0) then
                     if (m%unit(j) == w) cycle
                  else if (on_side(a, k)) then
                     cycle
                  end if
                  ng = ng + 1
                  if (n == 1) g(:, ng) = m%tet(fc(:, a), k)
               end do
            end do
            if (n == 1) exit
            if (allocated(g)) deallocate (g, gn)
            allocate (g(3, ng), gn(3, ng), ar(ng))
         end do
         do k = 1, ng
            gn(:, k) = cross(xc(:, g(2, k)) - xc(:, g(1, k)), &
                             xc(:, g(3, k)) - xc(:, g(1, k)))
            ar(k) = norm2(gn(:, k))
         end do
         big = maxval(ar(1:ng))
         n = 0
         do k = 1, ng
            if (ar(k) <= 1.0d-12*big) cycle
            n = n + 1
            g(:, n) = g(:, k)
            gn(:, n) = gn(:, k)/ar(k)
         end do
         ng = n
         allocate (one(ng))
         one = 1
         call tree_make(xc(1, :), xc(2, :), xc(3, :), g(:, 1:ng), one, &
                        tree, ier)
         if (ier /= 0) return
         ! every distinct normal at a vertex, not their mean: on the rim
         ! of a layer that one points nowhere useful
         if (allocated(dnext)) deallocate (dnext, dkey, dn)
         allocate (dnext(3*ng), dkey(3, 3*ng), dn(3, 3*ng))
         dhead = 0
         nd = 0
         do k = 1, ng
            key = nint(100.0d0*gn(:, k))
            do a = 1, 3
               q = dhead(g(a, k))
               do while (q > 0)
                  if (all(dkey(:, q) == key)) exit
                  q = dnext(q)
               end do
               if (q > 0) cycle
               nd = nd + 1
               dkey(:, nd) = key
               dn(:, nd) = gn(:, k)
               dnext(nd) = dhead(g(a, k))
               dhead(g(a, k)) = nd
            end do
         end do
      end subroutine unit_facets

      ! The distance d from p, along the direction n (out of the unit),
      ! to the nearest facet it of the unit that faces the other way
      ! (the product of the normals is under c) and lies on the inner
      ! side of p. it = 0 and d = far if there is none nearer than far.
      subroutine look(p, n, c, d, it)
         real*8, intent(in) :: p(3), n(3), c
         real*8, intent(out) :: d
         integer, intent(out) :: it
         integer :: stack(200), top, node, k, a, b, e
         real*8 :: best, q(3), d2, sd(200)
         external closest_pt_tri_lg
         it = 0
         best = far*far
         top = 1
         stack(1) = 1
         sd(1) = tree_box2(tree, 1_8, p)
         do while (top > 0)
            node = stack(top)
            d2 = sd(top)
            top = top - 1
            if (d2 > best*(1.0d0 + same)) cycle
            k = tree%link(node)
            if (k > 0) then
               ! the farther child first on the stack, the nearer on top
               d2 = tree_box2(tree, k, p)
               d = tree_box2(tree, k + 1, p)
               a = merge(1, 0, d2 <= d)
               stack(top + 1:top + 2) = [k + a, k + 1 - a]
               sd(top + 1:top + 2) = [max(d, d2), min(d, d2)]
               top = top + 2
               cycle
            end if
            k = -k
            if (dot_product(gn(:, k), n) >= c) cycle
            a = g(1, k)
            b = g(2, k)
            e = g(3, k)
            call closest_pt_tri_lg(p(1), p(2), p(3), xc(1, a), &
                                   xc(2, a), xc(3, a), xc(1, b), &
                                   xc(2, b), xc(3, b), xc(1, e), &
                                   xc(2, e), xc(3, e), q(1), q(2), &
                                   q(3), d2)
            if (.not. nearer(d2, k, best, it)) cycle
            if (dot_product(q - p, n) > 1.0d-9*sqrt(d2)) cycle
            best = d2
            it = k
         end do
         d = far
         if (it > 0) d = sqrt(best)
      end subroutine look

      ! f(:, w): the thickness of unit w at its vertices.
      subroutine thickness(w)
         integer, intent(in) :: w
         real*8 :: d, e, e2, no(3)
         integer :: v, q, k, j, a
         logical, allocatable :: rim(:)
         real*8 :: d1, d2
         integer :: k1, k2
         no = 0.0d0
         do v = 1, m%nv
            if (dhead(v) == 0) cycle
            k1 = 0
            f(v, w) = far
            q = dhead(v)
            do while (q > 0)
               call look(xc(:, v), dn(:, q), faces, d, k)
               ! (a tie, but for the last digit, changes nothing)
               if (d < f(v, w)*(1.0d0 - same)) then
                  f(v, w) = d
                  k1 = 0
               end if
               ! A vertex on a wall sees only sideways with its own
               ! normal. So also: to the nearest facet of another
               ! direction, plus from there to the one that faces it (on
               ! top of a layer this gives the same thickness again).
               call look(xc(:, v), dn(:, q), 0.5d0, e, k)
               if (k > 0) then
                  call look(xc(:, v), gn(:, k), faces, e2, j)
                  if (e + e2 < f(v, w)*(1.0d0 - same)) then
                     f(v, w) = e + e2
                     k1 = 0
                     if (min(e, e2) > 1.0d-6*tmin) then
                        k1 = k
                        k2 = j
                        d1 = e
                        d2 = e2
                     end if
                  end if
               end if
               q = dnext(q)
            end do
            ! in the middle of a wall: its place (if it is in two units,
            ! that in the thinner one)
            if (k1 == 0) cycle
            if (f(v, w) >= place_t(v)*(1.0d0 - same)) cycle
            call set_place(v, k1, d1, k2, d2)
            placed(v) = w
            place_t(v) = f(v, w)
         end do
         ! a vertex inside the unit: to the nearest facet, plus from
         ! there to the one that faces it. (rim: on a facet, also of no
         ! area.)
         allocate (rim(m%nv))
         rim = .false.
         do k = 1, m%nt
            if (m%unit(k) /= w) cycle
            do a = 1, 4
               j = nbr(a, k)
               if (j > 0) then
                  if (m%unit(j) == w) cycle
               else if (on_side(a, k)) then
                  cycle
               end if
               rim(m%tet(fc(:, a), k)) = .true.
            end do
         end do
         do k = 1, m%nt
            if (m%unit(k) /= w) cycle
            do a = 1, 4
               v = m%tet(a, k)
               if (f(v, w) >= 0.0d0) cycle
               if (rim(v)) then
                  ! only on facets of no area: as thick as anything
                  f(v, w) = far
                  cycle
               end if
               call look(xc(:, v), no, 2.0d0, e, j)
               d = far
               if (j == 0) then
                  f(v, w) = far
                  cycle
               end if
               call look(xc(:, v), gn(:, j), faces, d, q)
               f(v, w) = min(e + d, far)
               inside(v) = .true.
               placed(v) = w
               call set_place(v, j, e, q, d)
            end do
         end do
      end subroutine thickness

      ! The place of vertex v between facet k, at the distance d, and
      ! facet k2, at d2 (k2 = 0: there is none): a mean of the nearest
      ! points on the two, the nearer one counts more.
      subroutine set_place(v, k, d, k2, d2)
         integer, intent(in) :: v, k, k2
         real*8, intent(in) :: d, d2
         iv(1:3, v) = g(:, k)
         iw(1:3, v) = shares(xc(:, v), k)
         iv(4:6, v) = g(:, k)
         iw(4:6, v) = 0.0d0
         if (k2 == 0) return
         iv(4:6, v) = g(:, k2)
         iw(4:6, v) = shares(xc(:, v), k2)*d/(d + d2)
         iw(1:3, v) = iw(1:3, v)*d2/(d + d2)
      end subroutine set_place

      ! The point of facet k nearest to p, as shares of its vertices.
      function shares(p, k) result(s)
         real*8, intent(in) :: p(3)
         integer, intent(in) :: k
         real*8 :: s(3), q(3), d2, x(3, 3)
         integer :: a
         external closest_pt_tri_lg
         x = xc(:, g(:, k))
         call closest_pt_tri_lg(p(1), p(2), p(3), x(1, 1), x(2, 1), &
                                x(3, 1), x(1, 2), x(2, 2), x(3, 2), &
                                x(1, 3), x(2, 3), x(3, 3), q(1), q(2), &
                                q(3), d2)
         do a = 1, 3
            s(a) = norm2(cross(x(:, mod(a, 3) + 1) - q, &
                               x(:, mod(a + 1, 3) + 1) - q))
         end do
         s = s/sum(s)
      end function shares

      ! Give the vertices of unit w that face each other the same
      ! thickness, the mean, so that a cut passes both at the same place
      ! and its wall is straight. The pairs across a part that is not too
      ! thick go into lk, for the stacks; the groups too, for when w
      ! itself is cut. A vertex inside the unit is in no pair: it gets the
      ! thickness of its place (settle).
      subroutine pair_up(w)
         integer, intent(in) :: w
         integer, allocatable :: pa(:), first(:), n(:), near(:), &
                                 todo(:), mate(:)
         real*8, allocatable :: sm(:), d(:)
         logical, allocatable :: joined(:), taken(:)
         integer :: v, q, r, i
         allocate (near(m%nv), d(m%nv), joined(m%nv), taken(m%nv))
         near = 0
         d = 0.0d0
         do v = 1, m%nv
            if (f(v, w) < 0.0d0 .or. f(v, w) >= far) cycle
            if (inside(v)) cycle
            call across(v, reach*f(v, w)*(1.0d0 + same), near(v))
            ! (rounded, so that their order does not hang on the last digit)
            if (near(v) > 0) d(v) = dble(nint( &
                norm2(xc(:, near(v)) - xc(:, v))/(1.0d-6*tmin)))
         end do
         ! The nearest pairs first. A vertex can join another one, but
         ! then nothing can join it: where one surface is flat and the
         ! other one slopes, each vertex is nearest to one in the next
         ! column, and all columns would become one group. (joined:
         ! it has; taken: another one has joined it)
         joined = .false.
         taken = .false.
         mate = [(0, v=1, m%nv)]
         pa = [(v, v=1, m%nv)]
         todo = pack(pa, near > 0)
         call sort_by(d, todo)
         do i = 1, size(todo)
            v = todo(i)
            q = near(v)
            if (near(q) /= v) then
               if (abs(f(v, w) - f(q, w)) > &
                   alike_t*max(f(v, w), f(q, w))) cycle
               if (joined(q) .or. taken(v)) cycle
               joined(v) = .true.
               taken(q) = .true.
            end if
            pa(root(pa, v)) = root(pa, q)
            mate(v) = q
            if (mate(q) == 0) mate(q) = v
            if (f(v, w) < link*hc) call add_link(v, q, 0_8)
         end do
         allocate (first(m%nv), n(m%nv), sm(m%nv))
         n = 0
         sm = 0.0d0
         do v = 1, m%nv
            if (f(v, w) < 0.0d0) cycle
            r = root(pa, v)
            n(r) = n(r) + 1
            sm(r) = sm(r) + f(v, w)
            if (n(r) == 1) first(r) = v
            if (n(r) > 1) call add_link(first(r), v, w)
         end do
         do v = 1, m%nv
            if (f(v, w) < 0.0d0) cycle
            r = root(pa, v)
            if (n(r) == 1) cycle
            f(v, w) = sm(r)/dble(n(r))
            paired(v) = .true.
         end do
         do v = 1, m%nv
            if (placed(v) == w) call on_a_line(v, mate)
         end do
      end subroutine pair_up

      ! The place of vertex v inside a unit, better than nearest points:
      ! where the line through v goes through the two surfaces, along the
      ! nearest pair (mate) of vertices that face each other. On layers
      ! that slope or get thinner the nearest points are off to the side.
      subroutine on_a_line(v, mate)
         integer, intent(in) :: v, mate(:)
         real*8 :: t(3), no(3), p(3), s, d(2), sh(3, 2), e
         integer :: a, r, i, k, fv(3, 2), round
         r = 0
         do a = 1, 6
            if (mate(iv(a, v)) == 0) cycle
            if (r > 0) then
               if (iw(a, v) <= iw(r, v)*(1.0d0 + same)) cycle
            end if
            r = a
         end do
         if (r == 0) return
         r = iv(r, v)
         t = xc(:, mate(r)) - xc(:, r)
         t = t/norm2(t)
         do i = 1, 2
            ! the facet, its normal; where the line meets its plane; the
            ! facet nearest to there; again
            fv(:, i) = iv(3*i - 2:3*i, v)
            do round = 1, 4
               no = cross(xc(:, fv(2, i)) - xc(:, fv(1, i)), &
                          xc(:, fv(3, i)) - xc(:, fv(1, i)))
               no = no/norm2(no)
               e = dot_product(t, no)
               if (abs(e) < 0.3d0) return
               s = dot_product(xc(:, fv(1, i)) - xc(:, v), no)/e
               ! (from a little inside: look wants that)
               p = xc(:, v) + 0.99d0*s*t
               call look(p, -no, faces, e, k)
               if (k == 0) return
               if (all(g(:, k) == fv(:, i))) exit
               fv(:, i) = g(:, k)
            end do
            sh(:, i) = shares(xc(:, v) + s*t, k)
            d(i) = s
         end do
         ! one on each side of v, and v on neither
         if (minval(abs(d)) < 1.0d-6*tmin .or. d(1)*d(2) > 0.0d0) return
         d = abs(d)/sum(abs(d))
         iv(:, v) = [fv(:, 1), fv(:, 2)]
         iw(:, v) = [sh(:, 1)*d(2), sh(:, 2)*d(1)]
      end subroutine on_a_line

      ! The vertices inside a unit get the thickness f(:, k) that belongs
      ! to their place between the surfaces. So a wall is as straight
      ! inside as at its ends.
      subroutine settle(k)
         integer, intent(in) :: k
         integer :: v
         do v = 1, m%nv
            if (.not. inside(v)) cycle
            if (v > nv0) then
               if (min(f(on(1, v), k), f(on(2, v), k)) < 0.0d0) cycle
               f(v, k) = f(on(1, v), k) + &
                         on_s(v)*(f(on(2, v), k) - f(on(1, v), k))
            else if (m%flat .and. v > nv0/2) then
               ! the back of a strip is as the front
               f(v, k) = f(v - nv0/2, k)
            else if (k > m%nu .or. f(v, k) >= 0.0d0) then
               ! (if all that count are in unit k)
               if (any(iw(:, v) > 1.0d-9 .and. f(iv(:, v), k) < 0.0d0)) &
                  cycle
               f(v, k) = sum(iw(:, v)*max(f(iv(:, v), k), 0.0d0))
            end if
         end do
      end subroutine settle

      subroutine add_link(a, b, w)
         integer, intent(in) :: a, b, w
         integer, allocatable :: more(:, :)
         if (nl == size(lk, 2)) then
            allocate (more(3, 2*nl))
            more(:, 1:nl) = lk
            call move_alloc(more, lk)
         end if
         nl = nl + 1
         lk(:, nl) = [a, b, w]
      end subroutine add_link

      ! The nearest vertex q on the unit's boundary that is across the
      ! unit from v, within r of it; 0 if none. For a vertex v inside
      ! the unit: the nearest one.
      subroutine across(v, r, q)
         integer, intent(in) :: v
         real*8, intent(in) :: r
         integer, intent(out) :: q
         integer :: stack(200), top, node, k, a, w
         real*8 :: best, d2
         q = 0
         best = r*r
         top = 1
         stack(1) = 1
         do while (top > 0)
            node = stack(top)
            top = top - 1
            if (tree_box2(tree, node, xc(:, v)) > best*(1.0d0 + same)) &
               cycle
            k = tree%link(node)
            if (k > 0) then
               stack(top + 1:top + 2) = [k + 1, k]
               top = top + 2
               cycle
            end if
            do a = 1, 3
               w = g(a, -k)
               if (w == v .or. w == q) cycle
               d2 = sum((xc(:, w) - xc(:, v))**2)
               if (.not. nearer(d2, w, best, q)) cycle
               if (dhead(v) > 0) then
                  if (.not. facing(v, w)) cycle
               end if
               best = d2
               q = w
            end do
         end do
      end subroutine across

      ! Vertex w is across the unit from v: it lies along one of v's
      ! inward normals, and has a normal that faces that one.
      logical function facing(v, w)
         integer, intent(in) :: v, w
         real*8 :: d(3), l
         integer :: q, r
         facing = .false.
         d = xc(:, w) - xc(:, v)
         l = norm2(d)
         q = dhead(v)
         do while (q > 0)
            if (dot_product(dn(:, q), d) < -aim*l) then
               r = dhead(w)
               do while (r > 0)
                  if (dot_product(dn(:, q), dn(:, r)) < faces) then
                     facing = .true.
                     return
                  end if
                  r = dnext(r)
               end do
            end if
            q = dnext(q)
         end do
      end function facing

      ! -------------------------------------------------- 2. the cuts

      ! Unit w has a tet, with a volume, that is thinner than tmin.
      logical function is_thin_somewhere(w) result(yes)
         integer, intent(in) :: w
         integer :: k
         yes = .false.
         do k = 1, m%nt
            if (m%unit(k) /= w .or. m%vol(k) <= 0.0d0) cycle
            yes = sum(f(m%tet(:, k), w))/4.0d0 < tmin
            if (yes) return
         end do
      end function is_thin_somewhere

      ! The lists that split needs.
      subroutine start_cuts()
         integer :: k, a, v
         allocate (thead(m%nv), tnext(4*m%nt), on(2, m%nv), by(m%nv), &
                   on_s(m%nv))
         thead = 0
         on = 0
         by = 0
         on_s = 0.0d0
         do k = 1, m%nt
            do a = 1, 4
               v = m%tet(a, k)
               tnext(4*k + a - 4) = thead(v)
               thead(v) = 4*k + a - 4
            end do
         end do
      end subroutine start_cuts

      ! Cut unit c where it is hc thick, and carry the cut through the
      ! thin units above and below it. A vertex of another unit gets c's
      ! thickness on its own line through the stack (0: c is not there),
      ! or, inside its unit, that of its place between the surfaces.
      subroutine cut_stack(c)
         integer, intent(in) :: c
         real*8, allocatable :: e(:)
         integer :: v, b, w
         call classes(c)
         still = [(.false., v=1, m%nv)]
         call cut(c, c, 0_8, c)
         call classes(c)
         nf = nf + 1
         b = nf
         allocate (e(m%nv))
         e = huge(1.0d0)
         do v = 1, m%nv
            if (f(v, c) >= 0.0d0) e(cls(v)) = min(e(cls(v)), f(v, c))
         end do
         still = e < huge(1.0d0)
         do v = 1, m%nv
            if (f(v, c) >= 0.0d0) then
               f(v, b) = f(v, c)
            else if (still(cls(v))) then
               f(v, b) = e(cls(v))
            else if (v > nv0) then
               f(v, b) = f(on(1, v), b) + &
                         on_s(v)*(f(on(2, v), b) - f(on(1, v), b))
            else
               f(v, b) = 0.0d0
            end if
         end do
         ! (those inside a unit: see settle, called by cut)
         do w = 1, m%nu
            if (w /= c) call cut(w, b, w, c)
         end do
      end subroutine cut_stack

      ! cls: which vertices lie on the same line through the stack, when
      ! unit c is cut. The links give it for the vertices of the model. A
      ! new one is in one class with those that the same cut put on
      ! edges between the same two classes.
      subroutine classes(c)
         integer, intent(in) :: c
         integer, allocatable :: pa(:), head(:), next(:), key(:, :)
         integer :: v, q, n, a, b
         if (allocated(cls)) deallocate (cls, chead, cnext)
         allocate (cls(m%nv), chead(m%nv), cnext(m%nv))
         pa = [(v, v=1, nv0)]
         do q = 1, nl
            if (lk(3, q) /= 0 .and. lk(3, q) /= c) cycle
            pa(root(pa, lk(1, q))) = root(pa, lk(2, q))
         end do
         call number_roots(pa, cls(1:nv0), n)
         ! new classes, filed under the smaller of the two they lie
         ! between; key(:, n) of class n: the larger one, the cut
         allocate (head(m%nv), next(m%nv), key(2, m%nv))
         head = 0
         do v = nv0 + 1, m%nv
            a = min(cls(on(1, v)), cls(on(2, v)))
            b = max(cls(on(1, v)), cls(on(2, v)))
            q = head(a)
            do while (q > 0)
               if (key(1, q) == b .and. key(2, q) == by(v)) exit
               q = next(q)
            end do
            if (q == 0) then
               n = n + 1
               q = n
               key(:, q) = [b, by(v)]
               next(q) = head(a)
               head(a) = q
            end if
            cls(v) = q
         end do
         chead = 0
         do v = m%nv, 1, -1
            cnext(v) = chead(cls(v))
            chead(cls(v)) = v
         end do
      end subroutine classes

      ! Cut unit w's tets where the thickness f(:, k) at their vertices
      ! is hc; the new vertices get hc. only: a second unit's thickness,
      ! only tets that reach under hc in it are cut (0: all). c: the
      ! unit whose cut this is.
      subroutine cut(w, k, only, c)
         integer, intent(in) :: w, k, only, c
         integer, allocatable :: ed(:, :)
         integer :: q, a, b, pass
         real*8 :: s
         ! a crossing too near a vertex: the thickness there becomes hc,
         ! with that of the vertices that face it. (Never where the unit
         ! is under tmin: that would leave a thin rim. The thicker end is
         ! always good.) First along the surfaces, then inside
         do pass = 1, 2
            call crossed(w, k, only, ed)
            do q = 1, size(ed, 2)
               a = ed(1, q)
               b = ed(2, q)
               if ((inside(a) .or. inside(b)) .neqv. pass == 2) cycle
               if (.not. crosses(a, b, k)) cycle
               s = (hc - f(a, k))/(f(b, k) - f(a, k))
               if (s < near_end(a, k, pass)) then
                  call on_the_cut(a, k)
               else if (s > 1.0d0 - near_end(b, k, pass)) then
                  call on_the_cut(b, k)
               end if
            end do
            if (pass == 1) call settle(k)
         end do
         ! (again: other edges can cross it now)
         call crossed(w, k, only, ed)
         do q = 1, size(ed, 2)
            a = ed(1, q)
            b = ed(2, q)
            call split(a, b, (hc - f(a, k))/(f(b, k) - f(a, k)), c)
            f(m%nv, k) = hc
         end do
      end subroutine cut

      ! ed: the edges of unit w's tets that a cut crosses (see cut), in
      ! the order of their vertices: the result depends on the order, so
      ! it must be a fixed one.
      subroutine crossed(w, k, only, ed)
         integer, intent(in) :: w, k, only
         integer, allocatable, intent(out) :: ed(:, :)
         integer, allocatable :: all(:, :)
         integer :: q, a, b, n, i1, i2, pass
         do pass = 0, 1
            n = 0
            do q = 1, m%nt
               if (m%unit(q) /= w) cycle
               if (only > 0) then
                  if (minval(f(m%tet(:, q), only)) >= hc*(1.0d0 - same)) &
                     cycle
               end if
               do i1 = 2, 4
                  do i2 = 1, i1 - 1
                     a = min(m%tet(i1, q), m%tet(i2, q))
                     b = max(m%tet(i1, q), m%tet(i2, q))
                     if (.not. crosses(a, b, k)) cycle
                     n = n + 1
                     if (pass == 1) all(:, n) = [a, b]
                  end do
               end do
            end do
            if (pass == 0) allocate (all(2, n))
         end do
         call sort_edges(all, n)
         ed = all(:, 1:n)
      end subroutine crossed

      logical function crosses(a, b, k)
         integer, intent(in) :: a, b, k
         ! (a vertex on the cut but for the last digit is on it)
         crosses = max(f(a, k), f(b, k)) > hc*(1.0d0 + same) .and. &
                   min(f(a, k), f(b, k)) < hc*(1.0d0 - same)
      end function crosses

      ! A crossing nearer to vertex v than this share of the edge goes
      ! through v. pass: see cut.
      ! (Not through a vertex that an earlier cut made, v > nv0: the
      ! vertices inside would not know, and the wall would be folded
      ! where several units end close together.)
      real*8 function near_end(v, k, pass)
         integer, intent(in) :: v, k, pass
         near_end = 0.0d0
         if (inside(v) .or. v > nv0) then
            near_end = snap_in
         else if (pass == 1 .and. f(v, k) >= tmin) then
            near_end = snap
            if (v <= size(cls)) then
               if (still(cls(v))) near_end = 0.0d0
            end if
         end if
      end function near_end

      ! Vertex v and those that move with it get the thickness hc. (One
      ! inside a unit moves alone.)
      subroutine on_the_cut(v, k)
         integer, intent(in) :: v, k
         integer :: q
         f(v, k) = hc
         if (inside(v) .or. v > size(cls)) return
         q = chead(cls(v))
         do while (q > 0)
            if (f(q, k) >= 0.0d0) f(q, k) = hc
            q = cnext(q)
         end do
      end subroutine on_the_cut

      ! Put a vertex on edge a-b, at a + s (b - a), and cut every tet
      ! around the edge in two. (Not refine_edge_add_tet: that one
      ! leaves out an edge if a piece would be very small, and the cut
      ! would have a hole.)
      subroutine split(a, b, s, c)
         integer, intent(in) :: a, b, c
         real*8, intent(in) :: s
         integer :: p, q, before, next, t, j, k
         call more_room()
         p = m%nv + 1
         m%nv = p
         m%x(:, p) = m%x(:, a) + s*(m%x(:, b) - m%x(:, a))
         on(:, p) = [a, b]
         on_s(p) = s
         by(p) = c
         inside(p) = inside(a) .or. inside(b)
         thead(p) = 0
         ! every thickness that both ends have
         f(p, :) = none
         do k = 1, nf
            if (f(a, k) >= 0.0d0 .and. f(b, k) >= 0.0d0) &
               f(p, k) = f(a, k) + s*(f(b, k) - f(a, k))
         end do
         ! the tets at b that also have a: the old number keeps the half
         ! at a, a new one gets the half at b
         before = 0
         q = thead(b)
         do while (q > 0)
            next = tnext(q)
            t = (q + 3)/4
            j = findloc(m%tet(:, t), a, 1)
            if (j == 0) then
               before = q
               q = next
               cycle
            end if
            ! slot q leaves b's list; it is p's now
            if (before == 0) thead(b) = next
            if (before > 0) tnext(before) = next
            tnext(q) = thead(p)
            thead(p) = q
            m%nt = m%nt + 1
            m%tet(:, m%nt) = m%tet(:, t)
            m%tet(j, m%nt) = p
            m%unit(m%nt) = m%unit(t)
            m%tet(q - 4*(t - 1), t) = p
            do k = 1, 4
               j = 4*(m%nt - 1) + k
               if (m%tet(k, m%nt) == b .and. before == 0) then
                  ! at the head of the list that is being walked
                  before = j
               end if
               tnext(j) = thead(m%tet(k, m%nt))
               thead(m%tet(k, m%nt)) = j
            end do
            q = next
         end do
      end subroutine split

      ! Room for one more vertex, and for the tets around an edge.
      subroutine more_room()
         integer, parameter :: around = 1000
         real*8, allocatable :: r2(:, :), r1(:)
         integer, allocatable :: i2(:, :), i1(:)
         integer :: n, old, i
         old = size(by)
         if (m%nv + 1 > old) then
            n = old + old/2 + 1000
            allocate (r2(3, n))
            r2(:, 1:m%nv) = m%x(:, 1:m%nv)
            call move_alloc(r2, m%x)
            allocate (r2(n, 2*m%nu))
            r2(1:m%nv, :) = f(1:m%nv, :)
            r2(m%nv + 1:, :) = none
            call move_alloc(r2, f)
            allocate (i2(2, n))
            i2(:, 1:m%nv) = on(:, 1:m%nv)
            call move_alloc(i2, on)
            allocate (r1(n))
            r1(1:m%nv) = on_s(1:m%nv)
            call move_alloc(r1, on_s)
            allocate (i1(n))
            i1(1:m%nv) = by(1:m%nv)
            call move_alloc(i1, by)
            inside = [inside(1:m%nv), (.false., i=m%nv + 1, n)]
            allocate (i1(n))
            i1(1:m%nv) = thead(1:m%nv)
            call move_alloc(i1, thead)
         end if
         if (m%nt + around > size(m%unit)) then
            n = m%nt + m%nt/2 + 2*around
            allocate (i2(4, n))
            i2(:, 1:m%nt) = m%tet(:, 1:m%nt)
            call move_alloc(i2, m%tet)
            allocate (i1(n))
            i1(1:m%nt) = m%unit(1:m%nt)
            call move_alloc(i1, m%unit)
            allocate (i1(4*n))
            i1(1:4*m%nt) = tnext(1:4*m%nt)
            call move_alloc(i1, tnext)
         end if
      end subroutine more_room

      ! --------------------------------------------- 3. give away

      ! The tets on the thin side of the cuts, in connected pieces, go
      ! to other units: m%unit.
      subroutine give_away()
         ! per tet: it is thin, its piece, its mean thickness
         logical, allocatable :: thin(:)
         integer, allocatable :: lab(:), pa(:)
         real*8, allocatable :: tk(:)
         ! per piece: its volume, its unit (now), its part (the pieces
         ! of one unit joined across the cuts of others), its surface
         ! outside the part, whether it has to go, and whether it has
         real*8, allocatable :: v(:), outer(:)
         integer, allocatable :: own(:), now(:), part(:)
         logical, allocatable :: go(:), done(:)
         ! piece p touches piece tq(q) along the area ts(q), q from
         ! toff(p) + 1 to toff(p + 1)
         integer, allocatable :: toff(:), tq(:)
         real*8, allocatable :: ts(:)
         ! per part and unit: the volume of the part that the unit can
         ! take, the area it touches that along, its place on the list
         real*8, allocatable :: gain(:, :), touch(:, :), under(:)
         integer, allocatable :: rank(:), take(:), id(:), todo(:)
         real*8 :: c(m%nu), t4(4), need
         integer :: np, npt, i, j, a, p, q, w, n, bp, bw

         allocate (thin(m%nt), tk(m%nt), lab(m%nt))
         do i = 1, m%nt
            t4 = f(m%tet(:, i), m%unit(i))
            thin(i) = maxval(t4) <= hc*(1.0d0 + same) .and. &
                      minval(t4) < hc*(1.0d0 - same)
            tk(i) = sum(t4)/4.0d0
         end do
         ! the parts, then the pieces
         pa = [(i, i=1, m%nt)]
         do i = 1, m%nt
            do a = 1, 4
               j = nbr(a, i)
               if (j <= i) cycle
               if (m%unit(i) == m%unit(j) .and. (thin(i) .eqv. thin(j))) &
                  pa(root(pa, i)) = root(pa, j)
            end do
         end do
         call number_roots(pa, lab, npt)
         allocate (under(npt))
         under = 0.0d0
         do i = 1, m%nt
            ! the volume that is too thin, or what it misses to tmin if
            ! that is more: a sheet of no thickness has no volume either
            if (tk(i) < tmin) under(lab(i)) = under(lab(i)) + m%vol(i)* &
                              max(1.0d0, tmin/max(tk(i), 1.0d-9*tmin) - 1.0d0)
         end do
         id = lab
         pa = [(i, i=1, m%nt)]
         do i = 1, m%nt
            do a = 1, 4
               j = nbr(a, i)
               if (j <= i) cycle
               if (m%unit(i) /= m%unit(j)) cycle
               if (thin(i) .neqv. thin(j)) cycle
               if (thin(i)) then
                  if (.not. one_side(i, j)) cycle
               end if
               pa(root(pa, i)) = root(pa, j)
            end do
         end do
         call number_roots(pa, lab, np)
         allocate (v(np), own(np), part(np), go(np), outer(np), done(np))
         v = 0.0d0
         do i = 1, m%nt
            p = lab(i)
            v(p) = v(p) + m%vol(i)
            own(p) = m%unit(i)
            part(p) = id(i)
            ! a part that is hardly under tmin stays
            go(p) = thin(i) .and. under(id(i)) >= crumb*tmin**3
         end do
         call touching(lab, np, toff, tq, ts)
         do p = 1, np
            outer(p) = 0.0d0
            do q = toff(p) + 1, toff(p + 1)
               if (part(tq(q)) /= part(p)) outer(p) = outer(p) + ts(q)
            end do
         end do

         ! who gets it: a unit that is thick along the piece, or that
         ! has already got the piece next to it. A part goes to the unit
         ! that can take most of it; what is left goes to the next one.
         ! So a part and its neighbor end on the same line, and no
         ! tongue is left between them.
         now = own
         done = .not. go
         allocate (rank(m%nu))
         rank = size(prefer) + 1
         do i = size(prefer), 1, -1
            rank(prefer(i)) = i
         end do
         need = along
         ! only the parts that have to go, numbered anew
         id = [(0, i=1, npt)]
         n = 0
         do p = 1, np
            if (.not. go(p)) cycle
            if (id(part(p)) == 0) then
               n = n + 1
               id(part(p)) = n
            end if
         end do
         allocate (gain(n, m%nu), touch(n, m%nu))
         todo = pack([(p, p=1, np)], go)
         do while (size(todo) > 0)
            gain = 0.0d0
            touch = 0.0d0
            do i = 1, size(todo)
               p = todo(i)
               call contacts(p, toff, tq, ts, part, own, now, done, &
                             need <= 0.0d0, c)
               do w = 1, m%nu
                  if (c(w) <= 0.0d0 .or. c(w) < need*outer(p)) cycle
                  gain(id(part(p)), w) = gain(id(part(p)), w) + v(p)
                  touch(id(part(p)), w) = touch(id(part(p)), w) + c(w)
               end do
            end do
            ! the best: first on the list prefer; the most volume; the
            ! most contact; the lowest numbers
            bp = 0
            bw = 0
            do w = 1, m%nu
               do i = 1, n
                  if (touch(i, w) <= 0.0d0) cycle
                  if (bp > 0) then
                     if (need > 0.0d0 .and. rank(w) /= rank(bw)) then
                        if (rank(w) > rank(bw)) cycle
                     else if (.not. alike(gain(i, w), gain(bp, bw))) then
                        if (gain(i, w) < gain(bp, bw)) cycle
                     else if (touch(i, w) <= &
                              touch(bp, bw)*(1.0d0 + same)) then
                        cycle
                     end if
                  end if
                  bp = i
                  bw = w
               end do
            end do
            if (bp == 0) then
               ! only slight contacts are left: they will do
               if (need <= 0.0d0) exit
               need = 0.0d0
               cycle
            end if
            take = [integer ::]
            do i = 1, size(todo)
               p = todo(i)
               if (id(part(p)) /= bp) cycle
               call contacts(p, toff, tq, ts, part, own, now, done, &
                             need <= 0.0d0, c)
               if (c(bw) > 0.0d0 .and. c(bw) >= need*outer(p)) &
                  take = [take, p]
            end do
            now(take) = bw
            done(take) = .true.
            todo = pack(todo, .not. done(todo))
         end do

         ! 4. small bits where two cuts cross: to the unit they share
         ! most surface with, so that surface goes away
         take = pack([(p, p=1, np)], go .and. v < bit*tmin**3)
         call sort_by(v, take)
         do n = 1, 10
            j = 0
            do i = 1, size(take)
               p = take(i)
               c = 0.0d0
               do q = toff(p) + 1, toff(p + 1)
                  c(now(tq(q))) = c(now(tq(q))) + ts(q)
               end do
               w = maxloc(c, 1)
               if (c(w) <= 1.0001d0*c(now(p))) cycle
               now(p) = w
               j = j + 1
            end do
            if (j == 0) exit
         end do
         m%unit(1:m%nt) = now(lab)
      end subroutine give_away

      ! c(w): the area along which piece p touches unit w, or what w has
      ! got (see give_away). Beside it in the same part does not count,
      ! but at the end (all) it does.
      subroutine contacts(p, toff, tq, ts, part, own, now, done, all, c)
         integer, intent(in) :: p, toff(:), tq(:), part(:), own(:), now(:)
         real*8, intent(in) :: ts(:)
         logical, intent(in) :: done(:), all
         real*8, intent(out) :: c(:)
         integer :: q, r
         c = 0.0d0
         do q = toff(p) + 1, toff(p + 1)
            r = tq(q)
            if (part(r) == part(p) .and. .not. all) cycle
            if (done(r) .and. now(r) /= own(p)) &
               c(now(r)) = c(now(r)) + ts(q)
         end do
      end subroutine contacts

      ! Two thin tets are on the same side of every cut.
      logical function one_side(i, j)
         integer, intent(in) :: i, j
         integer :: b
         one_side = .true.
         do b = m%nu + 1, nf
            one_side = (sum(f(m%tet(:, i), b)) > 4*hc*(1 - same)) .eqv. &
                       (sum(f(m%tet(:, j), b)) > 4*hc*(1 - same))
            if (.not. one_side) return
         end do
      end function one_side

      ! Which pieces touch, along which area (see give_away). lab: the
      ! piece of each tet, of np.
      subroutine touching(lab, np, off, tq, ts)
         integer, intent(in) :: lab(:), np
         integer, allocatable, intent(out) :: off(:), tq(:)
         real*8, allocatable, intent(out) :: ts(:)
         integer, allocatable :: at(:), oth(:), pos(:)
         real*8, allocatable :: s(:)
         integer :: i, j, a, p, q, n, e(3)
         allocate (at(np + 1))
         at = 0
         do i = 1, m%nt
            do a = 1, 4
               j = nbr(a, i)
               if (j == 0) cycle
               if (lab(j) /= lab(i)) at(lab(i) + 1) = at(lab(i) + 1) + 1
            end do
         end do
         do p = 1, np
            at(p + 1) = at(p + 1) + at(p)
         end do
         off = at
         allocate (oth(at(np + 1)), s(at(np + 1)))
         do i = 1, m%nt
            do a = 1, 4
               j = nbr(a, i)
               if (j == 0) cycle
               if (lab(j) == lab(i)) cycle
               p = lab(i)
               at(p) = at(p) + 1
               oth(at(p)) = lab(j)
               e = m%tet(fc(:, a), i)
               s(at(p)) = 0.5d0*norm2(cross( &
                                      m%x(:, e(2)) - m%x(:, e(1)), &
                                      m%x(:, e(3)) - m%x(:, e(1))))
            end do
         end do
         ! the same two pieces only once
         allocate (pos(np))
         pos = 0
         n = 0
         i = 0
         do p = 1, np
            j = n
            do q = i + 1, off(p + 1)
               if (pos(oth(q)) <= j) then
                  n = n + 1
                  pos(oth(q)) = n
                  oth(n) = oth(q)
                  s(n) = s(q)
               else
                  s(pos(oth(q))) = s(pos(oth(q))) + s(q)
               end if
            end do
            i = off(p + 1)
            off(p + 1) = n
         end do
         tq = oth(1:n)
         ts = s(1:n)
      end subroutine touching

      ! Every separate piece of a unit that is too small goes to the
      ! neighbor unit that it shares most surface with; again, until
      ! there is none.
      subroutine islands()
         integer, allocatable :: pa(:), lab(:), own(:), off(:), tq(:), &
                                 new(:), small(:)
         real*8, allocatable :: v(:), ts(:)
         real*8 :: c(m%nu)
         integer :: round, i, j, a, p, q, np, n
         allocate (lab(m%nt))
         do round = 1, 20
            pa = [(i, i=1, m%nt)]
            do i = 1, m%nt
               do a = 1, 4
                  j = nbr(a, i)
                  if (j <= i) cycle
                  if (m%unit(i) == m%unit(j)) &
                     pa(root(pa, i)) = root(pa, j)
               end do
            end do
            call number_roots(pa, lab, np)
            v = [(0.0d0, p=1, np)]
            own = [(0, p=1, np)]
            do i = 1, m%nt
               v(lab(i)) = v(lab(i)) + m%vol(i)
               own(lab(i)) = m%unit(i)
            end do
            small = pack([(p, p=1, np)], v < island*tmin**3)
            if (size(small) == 0) return
            call touching(lab, np, off, tq, ts)
            new = own
            n = 0
            do i = 1, size(small)
               p = small(i)
               c = 0.0d0
               do q = off(p) + 1, off(p + 1)
                  c(own(tq(q))) = c(own(tq(q))) + ts(q)
               end do
               if (maxval(c) <= 0.0d0) cycle
               new(p) = maxloc(c, 1)
               n = n + 1
            end do
            if (n == 0) return
            m%unit(1:m%nt) = new(lab)
         end do
      end subroutine islands

   end subroutine thin_units

   ! ------------------------------------------------- models in 2D

   ! m: the strip of tets over the triangles tri (counterclockwise from
   ! above) with the vertices x, each in unit(i) of nu, width wide.
   subroutine strip(x, tri, unit, nu, width, m)
      real*8, intent(in) :: x(:, :), width
      integer, intent(in) :: tri(:, :), unit(:), nu
      type(model_t), intent(out) :: m
      integer :: n, i, s(3)
      n = size(x, 2)
      m%flat = .true.
      m%width = width
      m%nv = 2*n
      m%nt = 3*size(tri, 2)
      m%nu = nu
      allocate (m%x(3, 2*n), m%tet(4, m%nt), m%unit(m%nt))
      m%x(1:2, 1:n) = x(1:2, :)
      m%x(1:2, n + 1:) = x(1:2, :)
      m%x(3, 1:n) = 0.0d0
      m%x(3, n + 1:) = width
      do i = 1, size(tri, 2)
         ! the smallest vertex first. The diagonals of the prism's walls
         ! go from the smaller vertex in front to the larger one behind,
         ! so that they fit those of the next prism
         s = cshift(tri(:, i), minloc(tri(:, i), 1) - 1)
         if (s(2) < s(3)) then
            m%tet(:, 3*i - 2) = [s(1), s(2), s(3), s(3) + n]
            m%tet(:, 3*i - 1) = [s(1), s(2), s(3) + n, s(2) + n]
         else
            m%tet(:, 3*i - 2) = [s(1), s(2), s(3), s(2) + n]
            m%tet(:, 3*i - 1) = [s(1), s(2) + n, s(3), s(3) + n]
         end if
         m%tet(:, 3*i) = [s(1), s(2) + n, s(3) + n, s(1) + n]
         m%unit(3*i - 2:3*i) = unit(i)
      end do
   end subroutine strip

   ! The triangles on the front side of a strip: tri (counterclockwise),
   ! their vertices x, unit, and unit0 before step 3. The vertices that
   ! came with the model are first and keep their order.
   subroutine front(m, x, tri, unit, unit0)
      type(model_t), intent(in) :: m
      real*8, allocatable, intent(out) :: x(:, :)
      integer, allocatable, intent(out) :: tri(:, :), unit(:), unit0(:)
      integer, allocatable :: new(:)
      logical, allocatable :: on(:)
      integer :: pass, i, a, k, s(3)
      allocate (on(m%nv), new(m%nv))
      on = m%x(3, 1:m%nv) == 0.0d0
      new = 0
      k = 0
      do i = 1, m%nv
         if (on(i)) then
            k = k + 1
            new(i) = k
         end if
      end do
      allocate (x(2, k))
      do i = 1, m%nv
         if (on(i)) x(:, new(i)) = m%x(1:2, i)
      end do
      do pass = 0, 1
         k = 0
         do i = 1, m%nt
            do a = 1, 4
               s = m%tet(fc(:, a), i)
               if (.not. all(on(s))) cycle
               k = k + 1
               if (pass == 0) cycle
               tri(:, k) = new(s([1, 3, 2]))
               unit(k) = m%unit(i)
               unit0(k) = m%unit0(i)
            end do
         end do
         if (pass == 0) allocate (tri(3, k), unit(k), unit0(k))
      end do
   end subroutine front

   ! ------------------------------------------------- small things

   pure function cross(a, b) result(c)
      real*8, intent(in) :: a(3), b(3)
      real*8 :: c(3)
      c = [a(2)*b(3) - a(3)*b(2), a(3)*b(1) - a(1)*b(3), &
           a(1)*b(2) - a(2)*b(1)]
   end function cross

   ! Two numbers are the same but for the last digits.
   pure logical function alike(a, b)
      real*8, intent(in) :: a, b
      alike = abs(a - b) <= same*max(abs(a), abs(b))
   end function alike

   ! Thing k at the squared distance d2 is nearer than thing it at best;
   ! if they are as near, the lower number (it = 0: nothing yet).
   pure logical function nearer(d2, k, best, it)
      real*8, intent(in) :: d2, best
      integer, intent(in) :: k, it
      if (it > 0 .and. alike(d2, best)) then
         nearer = k < it
      else
         nearer = d2 < best
      end if
   end function nearer

   ! The pairs ed(:, 1:n) in order of the first number, then the second,
   ! each once: n is smaller then.
   subroutine sort_edges(ed, n)
      integer, intent(inout) :: ed(:, :), n
      integer, allocatable :: k(:), at(:)
      integer :: i, j, big
      if (n == 0) return
      big = maxval(ed(:, 1:n)) + 1
      allocate (k(n))
      do i = 1, n
         k(i) = ed(1, i)*big + ed(2, i)
      end do
      at = [(i, i=1, n)]
      call sort_by(dble(k), at)
      j = 0
      do i = 1, n
         if (j > 0) then
            if (ed(1, j)*big + ed(2, j) == k(at(i))) cycle
         end if
         j = j + 1
         ed(:, j) = [k(at(i))/big, mod(k(at(i)), big)]
      end do
      n = j
   end subroutine sort_edges

   ! The numbers at in the order of key(at), smallest first; equal keys
   ! in the order of the numbers. (A heap sort.)
   subroutine sort_by(key, at)
      real*8, intent(in) :: key(:)
      integer, intent(inout) :: at(:)
      integer :: n, i, top, a
      n = size(at)
      do i = n/2, 1, -1
         call sift(i, n)
      end do
      do top = n, 2, -1
         a = at(1)
         at(1) = at(top)
         at(top) = a
         call sift(1_8, top - 1)
      end do
   contains
      ! at(i) down the heap of the first n, until no child is after it
      subroutine sift(i, n)
         integer, intent(in) :: i, n
         integer :: p, c, w
         p = i
         do while (2*p <= n)
            c = 2*p
            if (c < n) then
               if (after(at(c + 1), at(c))) c = c + 1
            end if
            if (.not. after(at(c), at(p))) return
            w = at(p)
            at(p) = at(c)
            at(c) = w
            p = c
         end do
      end subroutine sift
      logical function after(i, j)
         integer, intent(in) :: i, j
         after = key(i) > key(j) .or. (key(i) == key(j) .and. i > j)
      end function after
   end subroutine sort_by

end module thin_units_lg
