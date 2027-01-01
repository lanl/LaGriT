!-----------------------------------------------------------------------
! createpts / conforming_voronoi: seeds (vertices) whose Voronoi cells
! follow the surfaces of a model. The LaGriT command
!
!   createpts / conforming_voronoi / mo_seeds / mo_plc /
!             hfield, NAME | h_ceiling, size
!             [/ h_floor, size] [/ cells_across, n / t_min, T]
!             [/ imt_id_ghost, N] [/ seed, N] [/ sharp_angle, degrees]
!
! In 2D the same, one dimension down: see mo_plc.
!
! mo_seeds   a new mesh object of vertices (replaced if it is there), and
!            the current one afterwards. imt1: the material that a vertex
!            is in; the ghosts, outside the model, have imt_id_ghost
! mo_plc     the surfaces (a PLC, piecewise linear complex): triangles
!            with the cell attributes itetclr0 (the material on the side
!            the normal points to) and itetclr1 (the other side), 0
!            outside, as extract / surfmesh or compute / plc_labels
!            makes them. They must close
!            around every material.
!            2D: line cells in a plane of constant z, also with itetclr0
!            (the material on the right, from the line's first vertex to
!            its second) and itetclr1 (on the left), as extract /
!            surfmesh makes them from triangles
! h_ceiling, hfield  the largest size of a cell: one number, or a field made by
!            hfield. Near surfaces that are close to each other the cells
!            are smaller
! h_floor    the smallest size of a cell at a surface: details that need
!            smaller cells (folds, sharp wedges) are followed only roughly.
!            Default: none
! cells_across   (with h_ceiling and t_min) the size follows how thick
!            the materials are: the largest ball that fits, over n
!            (ball_size_lg.f90), but not under T / n. T: no part of the
!            model that matters is thinner, as in condition / thin_units
! imt_id_ghost   default: the largest material + 1
! seed       of the random numbers, default 1: another number gives other
!            seeds, the same number the same ones
! sharp_angle    a surface that turns by more than this has a feature
!            line there (2D: a line has a corner), default 25 degrees
!
! How. The surfaces are covered with balls: one on every corner, then on
! the feature lines, then on the patches between them. A ball is not
! larger than that, nor than 0.48 x the distance to the nearest other
! surface, line or corner (but never smaller than h_floor). Where three balls meet, their spheres cross at
! two points, one on each side of the surface: a pair of seeds, and the
! face between their cells is on the surface. Where another ball covers
! one of the two, or the face would miss the surface by more than 4% of
! the feature size (curved surfaces), the balls shrink, and the gaps are
! filled again, up to 20 rounds. At last the materials are filled with
! well-spaced seeds. (2D: disks on corners and lines; two circles cross at
! the two seeds of a pair.)
!
! The next step: connect / exact / noadd (2D: connect / noadd), then
! dump / fehm or dump / control_volume with exclude, imt_id_ghost.
!
! The sampling: cvor_balls.c. The size field on LaGriT's octree:
! cvor_octree.cpp. Edges, patches, feature lines: plc_surface_lg.f90.
!-----------------------------------------------------------------------
module cvor_c_lg
   ! the C side (int: 4 bytes, long: 8), described in cvor_balls.c
   use iso_c_binding, only: c_int, c_long, c_double, c_char
   implicit none
   public
   interface
      subroutine cvor_seed(s) bind(c)
         import :: c_long
         integer(c_long), value :: s
      end subroutine cvor_seed
      subroutine cvor_geom(nf, tri, nrm, patch, ns, seg, line, costh, &
                           vn, ma, mb) bind(c)
         import :: c_int, c_double
         integer(c_int), value :: nf, ns
         real(c_double), value :: costh
         real(c_double), intent(in) :: tri(*), nrm(*), seg(*), vn(*)
         integer(c_int), intent(in) :: patch(*), line(*), ma(*), mb(*)
      end subroutine cvor_geom
      subroutine cvor_material(n, p, s, hmean, out) bind(c)
         import :: c_int, c_long, c_double
         integer(c_long), value :: n
         integer(c_int), value :: s
         real(c_double), value :: hmean
         real(c_double), intent(in) :: p(*)
         integer(c_int), intent(out) :: out(*)
      end subroutine cvor_material
      subroutine cvor_size(h, fr, rm, lip, oct, scale) bind(c)
         import :: c_int, c_double
         real(c_double), value :: h, fr, rm, lip, scale
         integer(c_int), value :: oct
      end subroutine cvor_size
      subroutine cvor_reset(base) bind(c)
         import :: c_double
         real(c_double), value :: base
      end subroutine cvor_reset
      real(c_double) function cvor_cap(p, np, pp, n, nl, l, d) bind(c)
         import :: c_int, c_double
         integer(c_int), value :: np, nl
         real(c_double), intent(in) :: p(*), n(*), d(*)
         integer(c_int), intent(in) :: pp(*), l(*)
      end function cvor_cap
      subroutine cvor_corners(n, x, po, pp, pn, lo, ll, ld) bind(c)
         import :: c_int, c_double
         integer(c_int), value :: n
         real(c_double), intent(in) :: x(*), pn(*), ld(*)
         integer(c_int), intent(in) :: po(*), pp(*), lo(*), ll(*)
      end subroutine cvor_corners
      subroutine cvor_vertices(nv, fv, voff, vf, loff, vl, vd, n, sv) &
         bind(c)
         import :: c_int, c_double
         integer(c_int), value :: nv, n
         integer(c_int), intent(in) :: fv(*), voff(*), vf(*), loff(*), &
                                       vl(*), sv(*)
         real(c_double), intent(in) :: vd(*)
      end subroutine cvor_vertices
      integer(c_long) function cvor_lines(n, seg, po, pp, pn, lo, ll, &
                                          ld, be, g, maxb) bind(c)
         import :: c_int, c_long, c_double
         integer(c_int), value :: n
         integer(c_long), value :: maxb
         real(c_double), value :: be, g
         real(c_double), intent(in) :: seg(*), pn(*), ld(*)
         integer(c_int), intent(in) :: po(*), pp(*), lo(*), ll(*)
      end function cvor_lines
      integer(c_long) function cvor_facets(be, g, maxb) bind(c)
         import :: c_long, c_double
         real(c_double), value :: be, g
         integer(c_long), value :: maxb
      end function cvor_facets
      integer(c_long) function cvor_holes(maxb) bind(c)
         import :: c_long
         integer(c_long), value :: maxb
      end function cvor_holes
      subroutine cvor_small(o, w) bind(c)
         import :: c_int, c_double
         real(c_double), intent(out) :: o(5)
         integer(c_int), intent(out) :: w(4)
      end subroutine cvor_small
      integer(c_long) function cvor_triples(shrink, keep, htol, etol, &
                                            out) bind(c)
         import :: c_int, c_long, c_double
         integer(c_int), value :: shrink
         real(c_double), value :: keep, htol, etol
         integer(c_long), intent(out) :: out(8)
      end function cvor_triples
      integer(c_long) function cvor_nball() bind(c)
         import :: c_long
      end function cvor_nball
      subroutine cvor_getballs(o, k, s) bind(c)
         import :: c_int, c_double
         real(c_double), intent(out) :: o(*)
         integer(c_int), intent(out) :: k(*), s(*)
      end subroutine cvor_getballs
      subroutine cvor_seeds(o, t) bind(c)
         import :: c_int, c_double
         real(c_double), intent(out) :: o(*)
         integer(c_int), intent(out) :: t(*)
      end subroutine cvor_seeds
      subroutine cvor_thin(m, tol, keep, out) bind(c)
         import :: c_int, c_long, c_double
         integer(c_int), intent(in) :: m(*)
         real(c_double), value :: tol
         integer(c_int), intent(out) :: keep(*)
         integer(c_long), intent(out) :: out(2)
      end subroutine cvor_thin
      integer(c_long) function cvor_cand(lo, hi, fs, g, hf, nd) bind(c)
         import :: c_int, c_long, c_double
         real(c_double), intent(in) :: lo(3), hi(3)
         real(c_double), value :: fs, g, hf
         integer(c_int), value :: nd
      end function cvor_cand
      subroutine cvor_getcand(o) bind(c)
         import :: c_double
         real(c_double), intent(out) :: o(*)
      end subroutine cvor_getcand
      integer(c_long) function cvor_poisson(nfix, x, n, c, ff, keep) &
         bind(c)
         import :: c_long, c_double, c_char
         integer(c_long), value :: nfix, n
         real(c_double), intent(in) :: x(*), c(*)
         real(c_double), value :: ff
         character(kind=c_char), intent(out) :: keep(*)
      end function cvor_poisson
      integer(c_int) function cvor_places(w, least, most, x, n) bind(c)
         import :: c_int, c_long, c_double
         real(c_double), value :: w
         integer(c_long), value :: least
         integer(c_int), value :: most
         real(c_double), intent(out) :: x(3, *)
         integer(c_int), intent(out) :: n(*)
      end function cvor_places
      subroutine cvor_facet_sizes(r) bind(c)
         import :: c_double
         real(c_double), intent(out) :: r(*)
      end subroutine cvor_facet_sizes
      subroutine cvor_why(x, w) bind(c)
         import :: c_double
         real(c_double), intent(in) :: x(3)
         real(c_double), value :: w
      end subroutine cvor_why
      subroutine cvor_free() bind(c)
      end subroutine cvor_free
      integer(c_int) function cvor_octree_build(box, floor, name, &
                                                hmin, hmax, leaves, why) &
         bind(c)
         import :: c_int, c_long, c_double, c_char
         real(c_double), intent(in) :: box(6)
         real(c_double), value :: floor
         character(kind=c_char), intent(in) :: name(*)
         real(c_double), intent(out) :: hmin, hmax
         integer(c_long), intent(out) :: leaves
         character(kind=c_char), intent(out) :: why(80)
      end function cvor_octree_build
      subroutine cvor_octree_free() bind(c)
      end subroutine cvor_octree_free
   end interface

   ! Rows of different lengths end to end, for C: row i is entries
   ! off(i) + 1 to off(i + 1), each a number id and a vector vec
   type :: rows3_t
      integer :: n = 0, m = 0
      integer(c_int), allocatable :: off(:), id(:)
      real(c_double), allocatable :: vec(:, :)
   end type rows3_t

contains

   ! start anew
   subroutine rows_open(r)
      type(rows3_t), intent(out) :: r
      allocate (r%off(1024), r%id(1024), r%vec(3, 1024))
      r%off(1) = 0_c_int
      r%id = 0_c_int
      r%vec = 0.0d0
   end subroutine rows_open

   ! one more entry of the row at hand
   subroutine rows_put(r, id, vec)
      type(rows3_t), intent(inout) :: r
      integer, intent(in) :: id
      real*8, intent(in) :: vec(3)
      integer(c_int), allocatable :: i1(:)
      real(c_double), allocatable :: r2(:, :)
      if (r%m == size(r%id)) then
         allocate (i1(2*r%m), r2(3, 2*r%m))
         i1(1:r%m) = r%id
         r2(:, 1:r%m) = r%vec
         call move_alloc(i1, r%id)
         call move_alloc(r2, r%vec)
      end if
      r%m = r%m + 1
      r%id(r%m) = int(id, c_int)
      r%vec(:, r%m) = vec
   end subroutine rows_put

   ! the row is done
   subroutine rows_end(r)
      type(rows3_t), intent(inout) :: r
      integer(c_int), allocatable :: i1(:)
      if (r%n + 2 > size(r%off)) then
         allocate (i1(2*size(r%off)))
         i1(1:r%n + 1) = r%off(1:r%n + 1)
         call move_alloc(i1, r%off)
      end if
      r%n = r%n + 1
      r%off(r%n + 1) = int(r%m, c_int)
   end subroutine rows_end

end module cvor_c_lg

!-----------------------------------------------------------------------
module cvor_tell_lg
   ! What a long run shows while it works: which step, how much of it is
   ! done, how many vertices (balls) there are. A line at every 10%, but
   ! not sooner than soon seconds after the last one, so that a short run
   ! shows nothing; and one after late seconds in any case.
   use, intrinsic :: iso_c_binding
   use dump_control_volume_lg, only: to_writloga
   implicit none
   private
   public :: tell_start, tell_step, tell_end, tell_line, hushed

   real*8, parameter :: soon = 3.0d0, late = 30.0d0
   ! the step at hand, what it counts, and whether its name was shown
   character(len=60) :: step = ' ', what = ' '
   logical :: shown = .false.
   ! the last 10% shown, the time of the last line
   integer :: tenth = 0
   real*8 :: before = 0.0d0
   ! the logs are off (hf_quiet): turn them on for a line
   logical :: hushed = .false.

contains

   real*8 function clock()
      integer(8) :: k, rate
      call system_clock(k, rate)
      clock = dble(k)/dble(rate)
   end function clock

   subroutine tell_start()
      before = clock()
      shown = .false.
      hushed = .false.
   end subroutine tell_start

   ! a new step begins
   ! by_lines: tell_line shows it, cvor_tell only after late seconds
   subroutine tell_step(name, counts, by_lines)
      character(len=*), intent(in) :: name, counts
      logical, intent(in), optional :: by_lines
      step = name
      what = counts
      shown = .false.
      tenth = 0
      if (present(by_lines)) tenth = 10
   end subroutine tell_step

   ! done of all is done, n (balls, vertices) are made; all = 0: nobody
   ! knows how much there is to do. Called from cvor_balls.c too.
   subroutine cvor_tell(done, all, n) bind(c)
      integer(c_long), value :: done, all, n
      character(len=80) :: ln
      real*8 :: wait
      integer :: k
      wait = clock() - before
      if (wait < soon) return
      k = 0
      if (all > 0) k = int(100.0d0*dble(done)/dble(all))
      if (k/10 <= tenth .and. wait < late) return
      if (all > 0) then
         tenth = max(tenth, k/10)
         write (ln, '(i7,a,i12,1x,a)') k, '% done', n, trim(what)
      else
         write (ln, '(i25,1x,a)') n, trim(what)
      end if
      call put(ln)
   end subroutine cvor_tell

   ! the step is done, n are made: said only if the step was shown
   subroutine tell_end(n)
      integer, intent(in) :: n
      character(len=80) :: ln
      if (.not. shown) return
      write (ln, '(i7,a,i12,1x,a)') 100, '% done', n, trim(what)
      call put(ln)
   end subroutine tell_end

   ! a line of the caller's, if nothing was shown for a while
   subroutine tell_line(text)
      character(len=*), intent(in) :: text
      if (clock() - before < soon) return
      call put(text)
   end subroutine tell_line

   subroutine put(text)
      character(len=*), intent(in) :: text
      if (hushed) call hf_quiet(2_8)
      if (.not. shown) call to_writloga('  '//trim(step))
      shown = .true.
      call to_writloga(trim(text))
      if (hushed) call hf_quiet(3_8)
      flush (6)
      before = clock()
   end subroutine put

end module cvor_tell_lg

!-----------------------------------------------------------------------
module cvor_sample_lg
   ! the surfaces covered with balls, and the seeds from them
   use cvor_c_lg
   use cvor_tell_lg
   use plc_surface_lg, only: surface_t, tri_normal, root, number_roots
   implicit none
   private
   public :: sample_t, sample_surface, outline_t, sample_outline, &
             need_t, max_place, place_wide, place_share

   ! The numbers of the method.
   ! A ball is not larger than frac x the distance to the nearest other
   ! surface (under 1/2: balls on two surfaces never touch)
   real*8, parameter :: frac = 0.48d0
   ! a facet that is turned by more than this from the surface at a point
   ! counts as another surface, also in the same patch (degrees). So
   ! sharp_angle can not be larger
   real*8, parameter, public :: turn = 50.0d0
   ! a feature line that bends by more than this has a corner there; so
   ! has a chain of ridges (degrees)
   real*8, parameter :: corner_bend = 30.0d0
   ! ridges: edges inside a patch that turn by more than this (degrees)
   ! and are longer than the ball there. They get balls of their own, so
   ! that the ridge is not cut off
   real*8, parameter :: ridge = 4.0d0
   ! how near to another ball's center a new one may be, and how deep in a
   ! ball a piece of surface must be to count as covered, x the radius
   real*8, parameter :: closest = 0.85d0, depth = 0.95d0
   ! repairs: at most so many rounds; a ball that covers a seed is not
   ! shrunk under keep x its first radius; a seed that is covered by less
   ! than htol x the radius is a near-tie, and nothing shrinks; a face may
   ! miss the surface by etol x the feature size
   integer, parameter :: rounds = 20
   real*8, parameter :: keep = 0.35d0, htol = 0.01d0, etol = 0.04d0
   ! two pairs of seeds nearer to each other than this x the radius: one
   ! goes
   real*8, parameter :: thin = 0.1d0
   ! more balls than this: something is far too thin for h
   integer(c_long), parameter, public :: max_balls = 2000000_c_long

   ! The seeds x(:, i), i = 1 to n, and their materials m (0: outside).
   ! nball: balls on corners, lines, surfaces; rmin, rmax their smallest
   ! and largest radius, xmin where the smallest is; nround: rounds of
   ! repair; nlone: seeds without a partner; nhalf: pairs that are still
   ! half covered; nmiss: faces that still miss the surface; nsame: pairs
   ! with the same material on both sides (a mistake in the surfaces);
   ! nthin: seeds dropped because they almost coincide with others
   type :: sample_t
      integer :: n = 0, ncorner = 0, nline = 0, nball(0:2) = 0
      integer :: nround = 0, nlone = 0, nhalf = 0, nmiss = 0, nsame = 0
      integer :: nthin = 0
      real*8 :: rmin = 0.0d0, rmax = 0.0d0, xmin(3) = 0.0d0
      ! how many balls are as small as the floor
      integer :: nfloor = 0
      ! It stopped at the ball rmin, xmin because that is too small.
      ! small: 0 no, 1 yes, with nothing near it, 2 yes: for pair(1) and
      ! pair(2), two triangles of the surface (2D: two line cells). They
      ! are apart from each other at that place, have ncommon vertices in
      ! common, and may touch or cross elsewhere than there
      integer :: small = 0, pair(2) = 0, ncommon = 0
      real*8 :: apart = 0.0d0
      logical :: cross = .false.
      real(c_double), allocatable :: x(:, :)
      integer(c_int), allocatable :: m(:)
   end type sample_t

   ! For compute / plc_check: places with many balls. A place is place_wide
   ! x the model's size wide to each side, and has at least place_share of
   ! all the balls, and place_least
   integer, parameter :: max_place = 3
   real*8, parameter :: place_wide = 0.02d0, place_share = 0.1d0
   integer, parameter :: place_least = 200

   ! What a surface needs: the balls of the first round, before any repair.
   ! nball of them; rmin, rmed, rmax: the smallest radius, the one that
   ! half of them are under, the largest. size(i): the smallest ball on
   ! triangle i. Places with many balls, nplace of them: the middle x(:, k),
   ! n(k) balls; most of them are small because the triangles pair(:, k)
   ! are near each other: apart(k) at the smallest of these balls (pair 0:
   ! nothing is near)
   type :: need_t
      integer :: nball = 0, nplace = 0
      real*8 :: rmin = 0.0d0, rmed = 0.0d0, rmax = 0.0d0
      real*8 :: x(3, max_place) = 0.0d0, apart(max_place) = 0.0d0
      integer :: n(max_place) = 0, pair(2, max_place) = 0
      real(c_double), allocatable :: size(:)
   end type need_t

   ! A 2D model: nn vertices x, y, all at the height z; ns segments from
   ! vertex sg(1, k) to sg(2, k), with the material c0(k) on their right
   ! and c1(k) on their left, c0 <= c1. cell(k): its number in the mesh
   ! object. hmean: their mean length
   type :: outline_t
      integer :: nn = 0, ns = 0
      real*8 :: z = 0.0d0, hmean = 0.0d0
      real*8, allocatable :: x(:), y(:)
      integer, allocatable :: sg(:, :), c0(:), c1(:), cell(:)
   end type outline_t

contains

   ! s: with edges and features. hmax: the largest size; oct: it varies,
   ! ask the octree. floor: the smallest size (0: none). seed: of the random numbers. full: there were more
   ! than max_balls balls, or one that is too small (then only t%nball,
   ! rmin, xmin, and small and what follows it, are set).
   ! need: only the first round of balls, and what they say about the
   ! surface. No vertices then. It is set when full is, too: with the balls
   ! that there were
   subroutine sample_surface(s, hmax, oct, floor, seed, t, full, need)
      type(surface_t), intent(in) :: s
      real*8, intent(in) :: hmax, floor
      logical, intent(in) :: oct
      integer, intent(in) :: seed
      type(sample_t), intent(out) :: t
      logical, intent(out) :: full
      type(need_t), intent(out), optional :: need

      ! per triangle: its unit normal, to the same side all over a patch;
      ! the smoothed normals at its vertices (the mean over the triangles
      ! of its patch there)
      real(c_double), allocatable :: nr(:, :), vn(:, :, :)
      ! the triangles at vertex v: vtri(q), q from voff(v) + 1 on
      integer, allocatable :: voff(:), vtri(:)
      ! the feature edges and the ridges, by the numbers of their
      ! vertices: fe(k), rd(k) are numbers of s's edges
      integer, allocatable :: fe(:), rd(:)
      integer :: nfe, nrd
      real*8, allocatable :: dir(:, :)
      ! line(k): the line of feature edge k; corner(j): the vertex of
      ! corner j, cnum(v) the corner at vertex v (0: none)
      integer, allocatable :: line(:), corner(:), cnum(:)
      ! the feature edges at vertex v: elst(q), q from eoff(v) + 1 on
      integer, allocatable :: eoff(:), elst(:)
      type(rows3_t) :: cp, cl, lp, ll
      real(c_double), allocatable :: seg(:, :)
      real*8 :: pi

      pi = acos(-1.0d0)
      call normals()
      call edges()
      call lines()
      call give_geometry()
      call cvor_seed(int(seed, c_long))
      call cvor_size(hmax, frac, floor, 0.0d0, merge(1_c_int, 0_c_int, oct), &
                     1.0d0)
      call cvor_reset(hmax)
      call own_sheets()
      call peaks()
      call give_vertices()
      call cover_all(nfe + nrd, seg, lp, ll, floor, t, full, present(need))
      if (full) call too_near(t)
      if (present(need)) then
         call what_it_needs(need)
      else if (.not. full) then
         call take_seeds(s%hmean, t)
      end if

   contains

      function point(v) result(p)
         integer, intent(in) :: v
         real*8 :: p(3)
         p = [s%x(v), s%y(v), s%z(v)]
      end function point

      ! nr, voff, vtri, vn
      subroutine normals()
         real*8 :: u(3), w(3), c(3), a
         real*8, allocatable :: acc(:, :)
         integer, allocatable :: head(:), next(:), pat(:), slot(:, :)
         integer :: i, j, v, q, n
         allocate (nr(3, s%nf), vn(3, 3, s%nf), voff(s%nn + 1), &
                   vtri(3*s%nf))
         voff = 0
         do i = 1, s%nf
            call tri_normal(s, i, nr(:, i))
            if (s%c0(i) > s%c1(i)) nr(:, i) = -nr(:, i)
            do j = 1, 3
               voff(s%tri(j, i) + 1) = voff(s%tri(j, i) + 1) + 1
            end do
         end do
         do v = 1, s%nn
            voff(v + 1) = voff(v + 1) + voff(v)
         end do
         allocate (head(s%nn))
         head = voff(1:s%nn)
         do i = 1, s%nf
            do j = 1, 3
               v = s%tri(j, i)
               head(v) = head(v) + 1
               vtri(head(v)) = i
            end do
         end do
         ! the mean normal of each patch at each vertex, weighted by the
         ! triangles' angles there
         allocate (next(3*s%nf), pat(3*s%nf), slot(3, s%nf), &
                   acc(3, 3*s%nf))
         head = 0
         n = 0
         acc = 0.0d0
         do i = 1, s%nf
            do j = 1, 3
               v = s%tri(j, i)
               u = point(s%tri(mod(j, 3) + 1, i)) - point(v)
               w = point(s%tri(mod(j + 1, 3) + 1, i)) - point(v)
               c = [u(2)*w(3) - u(3)*w(2), u(3)*w(1) - u(1)*w(3), &
                    u(1)*w(2) - u(2)*w(1)]
               a = atan2(norm2(c), dot_product(u, w))
               q = head(v)
               do while (q > 0)
                  if (pat(q) == s%patch(i)) exit
                  q = next(q)
               end do
               if (q == 0) then
                  n = n + 1
                  q = n
                  pat(q) = s%patch(i)
                  next(q) = head(v)
                  head(v) = q
               end if
               slot(j, i) = q
               acc(:, q) = acc(:, q) + a*nr(:, i)
            end do
         end do
         do i = 1, s%nf
            do j = 1, 3
               q = slot(j, i)
               vn(:, j, i) = acc(:, q)/max(norm2(acc(:, q)), 1.0d-300)
            end do
         end do
      end subroutine normals

      ! fe, dir and rd. The seeds depend on the order of the edges, so it
      ! must be a fixed one. fe: as the triangles meet them, one triangle
      ! after the other. That is scattered over the lines, and needs about
      ! 5% to 10% fewer balls than going along each line (there the next
      ! ball is always just one radius away). rd: in the order of their
      ! vertices.
      subroutine edges()
         integer, allocatable :: at(:)
         real*8, allocatable :: first(:)
         logical, allocatable :: feat(:)
         integer :: k, j, i, q, t1, t2
         real*8 :: cs
         allocate (at(s%ne), feat(s%ne), fe(s%nedge), rd(s%ne), &
                   dir(3, s%nedge))
         feat = .false.
         feat(s%fedge) = .true.
         ! s's edges are in the order of their first vertex already
         do k = 1, s%ne
            j = k
            do while (j > 1)
               i = at(j - 1)
               if (s%ev(1, i) /= s%ev(1, k)) exit
               if (s%ev(2, i) < s%ev(2, k)) exit
               at(j) = i
               j = j - 1
            end do
            at(j) = k
         end do
         ! first(k): minus the place of feature edge k among the sides of
         ! all the triangles, side 1, 2, 3 of the first one, and so on
         allocate (first(s%ne))
         do k = 1, s%nedge
            i = s%fedge(k)
            first(k) = -huge(1.0d0)
            do q = s%eoff(i) + 1, s%eoff(i + 1)
               do j = 1, 3
                  t1 = s%tri(j, s%etri(q))
                  t2 = s%tri(mod(j, 3) + 1, s%etri(q))
                  if (min(t1, t2) == s%ev(1, i) .and. &
                      max(t1, t2) == s%ev(2, i)) &
                     first(k) = max(first(k), -dble(3*s%etri(q) + j))
               end do
            end do
         end do
         nfe = s%nedge
         fe = [(k, k=1, nfe)]
         call largest_first(first, fe)
         do k = 1, nfe
            fe(k) = s%fedge(fe(k))
            dir(:, k) = point(s%ev(2, fe(k))) - point(s%ev(1, fe(k)))
            dir(:, k) = dir(:, k)/max(norm2(dir(:, k)), 1.0d-300)
         end do
         cs = cos(ridge*pi/180.0d0)
         nrd = 0
         do j = 1, s%ne
            k = at(j)
            if (feat(k)) cycle
            t1 = s%etri(s%eoff(k) + 1)
            t2 = s%etri(s%eoff(k) + 2)
            if (dot_product(nr(:, t1), nr(:, t2)) >= cs) cycle
            nrd = nrd + 1
            rd(nrd) = k
         end do
      end subroutine edges

      ! Feature edges joined into lines: at a vertex with two of them that
      ! go on in about the same direction between the same patches, they
      ! are one line. Every other vertex on a feature edge is a corner.
      subroutine lines()
         integer, allocatable :: at(:), pa(:)
         integer :: k, j, v, a, b
         real*8 :: u(3), w(3), cb
         cb = cos(corner_bend*pi/180.0d0)
         allocate (eoff(s%nn + 1), elst(2*nfe), cnum(s%nn), &
                   corner(2*nfe), pa(nfe), line(nfe))
         eoff = 0
         do k = 1, nfe
            do j = 1, 2
               v = s%ev(j, fe(k))
               eoff(v + 1) = eoff(v + 1) + 1
            end do
            pa(k) = k
         end do
         do v = 1, s%nn
            eoff(v + 1) = eoff(v + 1) + eoff(v)
         end do
         at = eoff
         do k = 1, nfe
            do j = 1, 2
               v = s%ev(j, fe(k))
               at(v) = at(v) + 1
               elst(at(v)) = k
            end do
         end do
         cnum = 0
         t%ncorner = 0
         do k = 1, nfe
            do j = 1, 2
               v = s%ev(j, fe(k))
               if (cnum(v) /= 0) cycle
               cnum(v) = -1
               if (eoff(v + 1) - eoff(v) == 2) then
                  a = elst(eoff(v) + 1)
                  b = elst(eoff(v) + 2)
                  if (same_sheets(fe(a), fe(b))) then
                     ! the directions out of v: opposite if it goes on
                     u = dir(:, a)
                     if (s%ev(1, fe(a)) /= v) u = -u
                     w = dir(:, b)
                     if (s%ev(1, fe(b)) /= v) w = -w
                     if (-dot_product(u, w) > cb) then
                        pa(root(pa, a)) = root(pa, b)
                        cycle
                     end if
                  end if
               end if
               t%ncorner = t%ncorner + 1
               corner(t%ncorner) = v
               cnum(v) = t%ncorner
            end do
         end do
         call number_roots(pa, line, t%nline)
         cnum = max(cnum, 0)
      end subroutine lines

      ! the same patches meet at two edges, as often
      logical function same_sheets(a, b)
         integer, intent(in) :: a, b
         integer :: q, p
         same_sheets = s%eoff(a + 1) - s%eoff(a) == &
                       s%eoff(b + 1) - s%eoff(b)
         if (.not. same_sheets) return
         do q = s%eoff(a) + 1, s%eoff(a + 1)
            p = s%patch(s%etri(q))
            same_sheets = &
               count(s%patch(s%etri(s%eoff(a) + 1:s%eoff(a + 1))) == p) &
               == count(s%patch(s%etri(s%eoff(b) + 1:s%eoff(b + 1))) == p)
            if (.not. same_sheets) return
         end do
      end function same_sheets

      ! the triangles, and the feature edges and corners (lines of no
      ! length, with numbers after those of the lines)
      subroutine give_geometry()
         real(c_double), allocatable :: tri(:, :, :), sg(:, :)
         integer(c_int), allocatable :: id(:)
         integer :: i, j, k, n
         allocate (tri(3, 3, s%nf))
         do i = 1, s%nf
            do j = 1, 3
               tri(:, j, i) = point(s%tri(j, i))
            end do
         end do
         n = nfe + t%ncorner
         allocate (sg(6, max(n, 1)), id(max(n, 1)))
         do k = 1, nfe
            sg(:, k) = [point(s%ev(1, fe(k))), point(s%ev(2, fe(k)))]
            id(k) = int(line(k), c_int)
         end do
         do j = 1, t%ncorner
            sg(:, nfe + j) = [point(corner(j)), point(corner(j))]
            id(nfe + j) = int(t%nline + j, c_int)
         end do
         call cvor_geom(int(s%nf, c_int), tri, nr, int(s%patch, c_int), &
                        int(n, c_int), sg, id, cos(turn*pi/180.0d0), vn, &
                        int(s%c0, c_int), int(s%c1, c_int))
      end subroutine give_geometry

      ! Which triangles, feature edges and ridges meet at the vertices
      ! (after peaks: that leaves out some of the ridges). Numbers from 0.
      subroutine give_vertices()
         integer(c_int), allocatable :: sv(:, :)
         integer :: k
         allocate (sv(2, nfe + nrd))
         do k = 1, nfe
            sv(:, k) = int(s%ev(:, fe(k)) - 1, c_int)
         end do
         do k = 1, nrd
            sv(:, nfe + k) = int(s%ev(:, rd(k)) - 1, c_int)
         end do
         call cvor_vertices(int(s%nn, c_int), int(s%tri - 1, c_int), &
                            int(voff, c_int), int(vtri - 1, c_int), &
                            int(eoff, c_int), int(line(elst), c_int), &
                            dir(:, elst), int(nfe + nrd, c_int), sv)
      end subroutine give_vertices

      ! What each corner, feature edge and ridge lies on (Sig in
      ! cvor_balls.c): the patches with their normals, the lines with
      ! their directions. The corners that a line runs into do not limit
      ! its own balls.
      subroutine own_sheets()
         integer, allocatable :: at(:), cnext(:), c(:)
         real(c_double), allocatable :: x(:, :)
         integer :: k, j, q, i, v, e, n, a
         real*8 :: zero(3)
         zero = 0.0d0
         call rows_open(cp)
         call rows_open(cl)
         do j = 1, t%ncorner
            v = corner(j)
            do q = voff(v) + 1, voff(v + 1)
               call rows_put(cp, s%patch(vtri(q)), nr(:, vtri(q)))
            end do
            call rows_end(cp)
            do q = eoff(v) + 1, eoff(v + 1)
               call rows_put(cl, line(elst(q)), dir(:, elst(q)))
            end do
            call rows_put(cl, t%nline + j, zero)
            call rows_end(cl)
         end do
         ! the corners at the ends of each line: a list
         allocate (at(t%nline), cnext(2*nfe), c(2*nfe))
         at = 0
         n = 0
         do k = 1, nfe
            do j = 1, 2
               v = s%ev(j, fe(k))
               if (cnum(v) == 0) cycle
               q = at(line(k))
               do while (q > 0)
                  if (c(q) == cnum(v)) exit
                  q = cnext(q)
               end do
               if (q > 0) cycle
               n = n + 1
               c(n) = cnum(v)
               cnext(n) = at(line(k))
               at(line(k)) = n
            end do
         end do
         call rows_open(lp)
         call rows_open(ll)
         allocate (seg(6, max(nfe + nrd, 1)))
         do k = 1, nfe
            e = fe(k)
            seg(:, k) = [point(s%ev(1, e)), point(s%ev(2, e))]
            ! the triangles' own normals, and the smoothed ones at the
            ! edge's two ends
            do q = s%eoff(e) + 1, s%eoff(e + 1)
               i = s%etri(q)
               call rows_put(lp, s%patch(i), nr(:, i))
            end do
            do j = 1, 2
               do q = s%eoff(e) + 1, s%eoff(e + 1)
                  i = s%etri(q)
                  a = 1
                  if (s%tri(2, i) == s%ev(j, e)) a = 2
                  if (s%tri(3, i) == s%ev(j, e)) a = 3
                  call rows_put(lp, s%patch(i), vn(:, a, i))
               end do
            end do
            call rows_end(lp)
            call rows_put(ll, line(k), dir(:, k))
            q = at(line(k))
            do while (q > 0)
               call rows_put(ll, t%nline + c(q), zero)
               q = cnext(q)
            end do
            call rows_end(ll)
         end do
         if (t%ncorner > 0) then
            allocate (x(3, t%ncorner))
            do j = 1, t%ncorner
               x(:, j) = point(corner(j))
            end do
            call cvor_corners(int(t%ncorner, c_int), x, cp%off, cp%id, &
                              cp%vec, cl%off, cl%id, cl%vec)
         end if
      end subroutine own_sheets

      ! The ridges that stay get balls as lines do; where they meet, end
      ! or bend, a ball at the point itself, as at a corner; but they do
      ! not limit any size, for both sides are one surface. On a finely
      ! triangulated curved surface the ridges are only the triangles of a
      ! smooth shape: shorter than the ball, they are left out.
      subroutine peaks()
         real(c_double) :: pn(3, 2), mid(3), no(3)
         integer(c_int) :: pp(2), none(1)
         real*8 :: cb, u(3), r
         real*8, allocatable :: out(:, :), rad(:), dc(:, :), dr(:)
         integer, allocatable :: num(:), who(:), at(:)
         logical, allocatable :: bend(:)
         type(rows3_t) :: ap, al, op, ol
         real(c_double), allocatable :: x(:, :)
         integer :: k, j, v, q, e, n, i, nd, nu
         no = 0.0d0
         none = 0_c_int
         cb = cos(corner_bend*pi/180.0d0)
         n = 0
         do k = 1, nrd
            e = rd(k)
            mid = 0.5d0*(point(s%ev(1, e)) + point(s%ev(2, e)))
            do j = 1, 2
               i = s%etri(s%eoff(e) + j)
               pp(j) = int(s%patch(i), c_int)
               pn(:, j) = nr(:, i)
            end do
            r = cvor_cap(mid, 2_c_int, pp, pn, 0_c_int, none, no)
            if (norm2(point(s%ev(1, e)) - point(s%ev(2, e))) < r) cycle
            n = n + 1
            rd(n) = e
            seg(:, nfe + n) = [point(s%ev(1, e)), point(s%ev(2, e))]
            call rows_put(lp, int(pp(1), 8), nr(:, s%etri(s%eoff(e) + 1)))
            call rows_put(lp, int(pp(2), 8), nr(:, s%etri(s%eoff(e) + 2)))
            call rows_end(lp)
            call rows_put(ll, -1_8, no)
            call rows_end(ll)
         end do
         nrd = n
         ! the vertices where they meet, end or bend
         allocate (num(s%nn), out(3, s%nn), who(2*nrd), bend(2*nrd))
         num = 0
         n = 0
         do k = 1, nrd
            u = point(s%ev(2, rd(k))) - point(s%ev(1, rd(k)))
            u = u/norm2(u)
            do j = 1, 2
               v = s%ev(j, rd(k))
               if (num(v) == 0) then
                  n = n + 1
                  who(n) = v
                  out(:, v) = u
                  bend(n) = .true.
                  num(v) = -n
               else
                  ! the second one: a bend, or does it go on? A third:
                  ! they meet
                  if (num(v) < 0) then
                     bend(-num(v)) = -dot_product(out(:, v), u) <= cb
                  else
                     bend(num(v)) = .true.
                  end if
                  num(v) = abs(num(v))
               end if
               ! the direction out of the other end is the opposite
               u = -u
            end do
         end do
         i = 0
         do k = 1, n
            if (cnum(who(k)) > 0 .or. .not. bend(k)) cycle
            i = i + 1
            who(i) = who(k)
         end do
         n = i
         if (n == 0) return
         ! what each lies on, and its radius there
         call rows_open(ap)
         call rows_open(al)
         allocate (rad(n))
         do k = 1, n
            v = who(k)
            do q = voff(v) + 1, voff(v + 1)
               call rows_put(ap, s%patch(vtri(q)), nr(:, vtri(q)))
            end do
            call rows_end(ap)
            ! on a feature line: that line is its own
            do q = eoff(v) + 1, eoff(v + 1)
               call rows_put(al, line(elst(q)), dir(:, elst(q)))
            end do
            call rows_put(al, -1_8, no)
            call rows_end(al)
            rad(k) = cvor_cap(point(v), ap%off(k + 1) - ap%off(k), &
                              ap%id(ap%off(k) + 1:), &
                              ap%vec(:, ap%off(k) + 1:), &
                              al%off(k + 1) - al%off(k), &
                              al%id(al%off(k) + 1:), &
                              al%vec(:, al%off(k) + 1:))
         end do
         ! the largest first; none that is inside another such ball
         allocate (dc(3, t%ncorner + n), dr(t%ncorner + n), at(n), x(3, n))
         do j = 1, t%ncorner
            dc(:, j) = point(corner(j))
            dr(j) = cvor_cap(dc(:, j), cp%off(j + 1) - cp%off(j), &
                             cp%id(cp%off(j) + 1:), &
                             cp%vec(:, cp%off(j) + 1:), &
                             cl%off(j + 1) - cl%off(j), &
                             cl%id(cl%off(j) + 1:), &
                             cl%vec(:, cl%off(j) + 1:))
         end do
         nd = t%ncorner
         at = [(k, k=1, n)]
         call largest_first(rad, at)
         call rows_open(op)
         call rows_open(ol)
         nu = 0
         do i = 1, n
            k = at(i)
            mid = point(who(k))
            do j = 1, nd
               if (norm2(mid - dc(:, j)) < max(rad(k), dr(j))) exit
            end do
            if (j <= nd) cycle
            nd = nd + 1
            dc(:, nd) = mid
            dr(nd) = rad(k)
            nu = nu + 1
            x(:, nu) = mid
            do q = ap%off(k) + 1, ap%off(k + 1)
               call rows_put(op, int(ap%id(q), 8), ap%vec(:, q))
            end do
            call rows_end(op)
            do q = al%off(k) + 1, al%off(k + 1)
               call rows_put(ol, int(al%id(q), 8), al%vec(:, q))
            end do
            call rows_end(ol)
         end do
         if (nu > 0) call cvor_corners(int(nu, c_int), x, op%off, op%id, &
                                       op%vec, ol%off, ol%id, ol%vec)
      end subroutine peaks

      ! What the balls that there are say about the surface
      subroutine what_it_needs(d)
         type(need_t), intent(out) :: d
         type(sample_t) :: w
         real(c_double), allocatable :: b(:, :)
         integer(c_int), allocatable :: kind(:), from(:)
         integer(c_int) :: n(max_place)
         integer, allocatable :: at(:)
         real*8 :: wide
         integer :: i, k
         d%nball = int(cvor_nball())
         allocate (d%size(s%nf), b(4, d%nball), kind(d%nball), &
                   from(d%nball))
         call cvor_facet_sizes(d%size)
         call cvor_getballs(b, kind, from)
         at = [(i, i=1, d%nball)]
         call largest_first(b(4, :), at)
         d%rmax = b(4, at(1))
         d%rmed = b(4, at(d%nball/2 + 1))
         d%rmin = b(4, at(d%nball))
         wide = norm2([maxval(s%x) - minval(s%x), &
                       maxval(s%y) - minval(s%y), &
                       maxval(s%z) - minval(s%z)])
         d%nplace = cvor_places(place_wide*wide, &
                                int(max(ceiling(place_share*d%nball), &
                                        place_least), c_long), &
                                int(max_place, c_int), d%x, n)
         do k = 1, d%nplace
            d%n(k) = n(k)
            call cvor_why(d%x(:, k), place_wide*wide)
            w = sample_t()
            call too_near(w)
            if (w%small /= 2) cycle
            d%pair(:, k) = w%pair
            d%apart(k) = w%apart
         end do
      end subroutine what_it_needs

      ! It stopped at a ball that is too small: the two triangles that
      ! are to blame. Into t
      subroutine too_near(t)
         type(sample_t), intent(inout) :: t
         real(c_double) :: w(5)
         integer(c_int) :: at(4)
         integer :: q, i, j
         integer, allocatable :: a(:), b(:)
         logical, allocatable :: yes(:, :)
         call cvor_small(w, at)
         call set_small(w, at, t)
         if (t%small /= 2) return
         q = int(at(2)) + 1
         if (q == 0) q = minloc((s%x - w(1))**2 + (s%y - w(2))**2 + &
                                (s%z - w(3))**2, 1)
         a = around(int(at(1)), q, .true.)
         b = around(int(at(3)), int(at(4)) + 1, .false.)
         allocate (yes(size(a), size(b)))
         do i = 1, size(a)
            do j = 1, size(b)
               yes(i, j) = meet(a(i), b(j))
            end do
         end do
         call find_pair(a, b, yes, s%tri, 3, &
                        max(maxval(abs(s%x)), maxval(abs(s%y)), &
                            maxval(abs(s%z))), t)
      end subroutine too_near

      ! The triangles at a facet (what = 1), a segment (2) or a vertex (3)
      ! of cvor_balls.c, number k. own: a segment of cvor_lines, else of
      ! cvor_geom
      function around(what, k, own) result(a)
         integer, intent(in) :: what, k
         logical, intent(in) :: own
         integer, allocatable :: a(:)
         integer :: q
         select case (what)
         case (1)
            a = [k]
         case (2)
            if (k <= nfe) then
               q = fe(k)
            else if (own) then
               q = rd(k - nfe)
            else
               q = corner(k - nfe)
               a = vtri(voff(q) + 1:voff(q + 1))
               return
            end if
            a = s%etri(s%eoff(q) + 1:s%eoff(q + 1))
         case default
            a = vtri(voff(k) + 1:voff(k + 1))
         end select
      end function around

      ! Do the triangles i and j touch or cross, other than at common
      ! vertices?
      logical function meet(i, j)
         integer, intent(in) :: i, j
         real*8 :: p(3, 3), q(3, 3), x(3)
         integer :: k, yes
         do k = 1, 3
            p(:, k) = point(s%tri(k, i))
            q(:, k) = point(s%tri(k, j))
         end do
         call lg_tri_cross(p, q, yes, x)
         meet = yes == 1
      end function meet

   end subroutine sample_surface

   ! The same for a 2D model. sharp: a line that turns by more than this
   ! (degrees) has a corner there.
   subroutine sample_outline(o, sharp, hmax, oct, floor, seed, t, full)
      type(outline_t), intent(in) :: o
      real*8, intent(in) :: sharp, hmax, floor
      logical, intent(in) :: oct
      integer, intent(in) :: seed
      type(sample_t), intent(out) :: t
      logical, intent(out) :: full
      type(rows3_t) :: none, own, lp, ll
      real(c_double), allocatable :: seg(:, :), sg(:, :), x(:, :), dir(:, :)
      integer(c_int), allocatable :: id(:)
      integer, allocatable :: pa(:), line(:), cnum(:), off(:), lst(:), at(:)
      real(c_double) :: no(9)
      integer(c_int) :: zero(1)
      real*8 :: pi, cs
      integer :: k, j, v, a, b, q

      pi = acos(-1.0d0)
      cs = cos(sharp*pi/180.0d0) - 1.0d-10
      no = 0.0d0
      zero = 0_c_int
      ! the segments at each vertex
      allocate (off(o%nn + 1), lst(2*o%ns), pa(o%ns), line(o%ns), &
                cnum(o%nn), dir(3, o%ns))
      off = 0
      do k = 1, o%ns
         do j = 1, 2
            off(o%sg(j, k) + 1) = off(o%sg(j, k) + 1) + 1
         end do
         dir(:, k) = spot(o%sg(2, k)) - spot(o%sg(1, k))
         dir(:, k) = dir(:, k)/norm2(dir(:, k))
         pa(k) = k
      end do
      do v = 1, o%nn
         off(v + 1) = off(v + 1) + off(v)
      end do
      at = off
      do k = 1, o%ns
         do j = 1, 2
            v = o%sg(j, k)
            at(v) = at(v) + 1
            lst(at(v)) = k
         end do
      end do
      ! One line goes on where two segments with the same materials meet
      ! and do not turn too much. (The smaller material is on the right of
      ! both, so one of them ends there and the other begins.) Every other
      ! vertex is a corner.
      cnum = 0
      do v = 1, o%nn
         if (off(v + 1) == off(v)) cycle
         if (off(v + 1) - off(v) == 2) then
            a = lst(off(v) + 1)
            b = lst(off(v) + 2)
            if (o%c0(a) == o%c0(b) .and. o%c1(a) == o%c1(b) .and. &
                ((o%sg(1, a) == v) .neqv. (o%sg(1, b) == v)) .and. &
                dot_product(dir(:, a), dir(:, b)) >= cs) then
               pa(root(pa, a)) = root(pa, b)
               cycle
            end if
         end if
         t%ncorner = t%ncorner + 1
         cnum(v) = t%ncorner
      end do
      call number_roots(pa, line, t%nline)

      ! the segments, and the corners as segments of no length
      k = o%ns + t%ncorner
      allocate (seg(6, o%ns), sg(6, k), id(k), x(3, max(t%ncorner, 1)))
      do k = 1, o%ns
         seg(:, k) = [spot(o%sg(1, k)), spot(o%sg(2, k))]
         sg(:, k) = seg(:, k)
         id(k) = int(line(k), c_int)
      end do
      do v = 1, o%nn
         if (cnum(v) == 0) cycle
         x(:, cnum(v)) = spot(v)
         sg(:, o%ns + cnum(v)) = [spot(v), spot(v)]
         id(o%ns + cnum(v)) = int(t%nline + cnum(v), c_int)
      end do
      call cvor_seed(int(seed, c_long))
      call cvor_geom(0_c_int, no, no, zero, int(size(id), c_int), sg, id, &
                     cos(turn*pi/180.0d0), no, &
                     int([o%c0, (0, k=1, t%ncorner)], c_int), &
                     int([o%c1, (0, k=1, t%ncorner)], c_int))
      call cvor_size(hmax, frac, floor, 0.0d0, merge(1_c_int, 0_c_int, oct), &
                     1.0d0)
      call cvor_reset(hmax)

      ! what each corner and each segment lies on: its lines, and the
      ! corners at the ends of its line
      call rows_open(none)
      call rows_open(own)
      do v = 1, o%nn
         if (cnum(v) == 0) cycle
         call rows_end(none)
         do q = off(v) + 1, off(v + 1)
            call rows_put(own, line(lst(q)), dir(:, lst(q)))
            ! both ways: a corner looks along its lines
            call rows_put(own, line(lst(q)), -dir(:, lst(q)))
         end do
         call rows_put(own, t%nline + cnum(v), no(1:3))
         call rows_end(own)
      end do
      if (t%ncorner > 0) &
         call cvor_corners(int(t%ncorner, c_int), x, none%off, none%id, &
                           none%vec, own%off, own%id, own%vec)
      call rows_open(lp)
      call rows_open(ll)
      call line_ends()
      call cover_all(o%ns, seg, lp, ll, floor, t, full)
      if (full) then
         call too_near()
      else
         call take_seeds(o%hmean, t)
      end if

   contains

      function spot(v) result(p)
         integer, intent(in) :: v
         real*8 :: p(3)
         p = [o%x(v), o%y(v), o%z]
      end function spot

      ! ll: for each segment its line, and the (at most two) corners of
      ! that line
      subroutine line_ends()
         integer, allocatable :: en(:, :)
         integer :: l
         allocate (en(2, t%nline))
         en = 0
         do k = 1, o%ns
            do j = 1, 2
               l = cnum(o%sg(j, k))
               if (l > 0) en(j, line(k)) = l
            end do
         end do
         do k = 1, o%ns
            call rows_end(lp)
            call rows_put(ll, line(k), dir(:, k))
            do j = 1, 2
               l = en(j, line(k))
               if (l > 0) call rows_put(ll, t%nline + l, no(1:3))
            end do
            call rows_end(ll)
         end do
      end subroutine line_ends

      ! It stopped at a ball that is too small: the two segments that are
      ! to blame.
      subroutine too_near()
         real(c_double) :: w(5)
         integer(c_int) :: kd(4)
         real*8 :: p(2, 2), r(2, 2)
         integer, allocatable :: ow(:), ot(:)
         logical, allocatable :: yes(:, :)
         call cvor_small(w, kd)
         call set_small(w, kd, t)
         if (t%small /= 2) return
         ow = [int(kd(2)) + 1]
         if (kd(1) == 3) then
            ! the corner at w
            v = minloc((o%x - w(1))**2 + (o%y - w(2))**2, 1)
            ow = lst(off(v) + 1:off(v + 1))
         end if
         k = int(kd(4)) + 1
         if (k <= o%ns) then
            ot = [k]
         else
            ! a corner: the segments there
            do v = 1, o%nn
               if (cnum(v) == k - o%ns) exit
            end do
            ot = lst(off(v) + 1:off(v + 1))
         end if
         allocate (yes(size(ow), size(ot)))
         do a = 1, size(ow)
            do b = 1, size(ot)
               do j = 1, 2
                  p(:, j) = [o%x(o%sg(j, ow(a))), o%y(o%sg(j, ow(a)))]
                  r(:, j) = [o%x(o%sg(j, ot(b))), o%y(o%sg(j, ot(b)))]
               end do
               call lg_seg_cross(p, r, q)
               yes(a, b) = q == 1
            end do
         end do
         call find_pair(ow, ot, yes, o%sg, 2, &
                        max(maxval(abs(o%x)), maxval(abs(o%y))), t)
         t%pair = o%cell(t%pair)
      end subroutine too_near

   end subroutine sample_outline

   ! cvor_small's answer w, at into t: why it stopped, at which ball.
   subroutine set_small(w, at, t)
      real(c_double), intent(in) :: w(5)
      integer(c_int), intent(in) :: at(4)
      type(sample_t), intent(inout) :: t
      if (at(1) == 0) return
      t%small = merge(1, 2, at(3) == 0)
      t%xmin = w(1:3)
      t%rmin = w(4)
      t%apart = w(5)
   end subroutine set_small

   ! Of the cells a at one place and b at another: two that are not the
   ! same. yes(i, j): a(i) and b(j) touch or cross. First a pair that does,
   ! then one with as few vertices in common as there are. vt(:, i): the n
   ! vertices of cell i. big: the largest coordinate; what is as near as
   ! its last digits, without a common vertex, touches. Into t
   subroutine find_pair(a, b, yes, vt, n, big, t)
      integer, intent(in) :: a(:), b(:), vt(:, :), n
      logical, intent(in) :: yes(:, :)
      real*8, intent(in) :: big
      type(sample_t), intent(inout) :: t
      integer :: i, j, k, m
      t%ncommon = n + 1
      do i = 1, size(a)
         do j = 1, size(b)
            if (a(i) == b(j)) cycle
            if (t%cross .and. .not. yes(i, j)) cycle
            m = count([(any(vt(1:n, a(i)) == vt(k, b(j))), k=1, n)])
            if (m >= t%ncommon .and. (t%cross .eqv. yes(i, j))) cycle
            t%ncommon = m
            t%pair = [a(i), b(j)]
            t%cross = yes(i, j)
         end do
      end do
      ! only the same cell on both sides: cannot be
      if (t%ncommon > n) t%small = 1
      if (t%ncommon == 0 .and. t%apart <= 4.0d0*spacing(big)) &
         t%cross = .true.
   end subroutine find_pair

   ! Rounds: cover the n lines seg (feature edges and ridges, with what
   ! they lie on: lp, ll) and the surfaces, and the small holes left in
   ! them; make the triples, shrink the balls that cover one seed of a
   ! pair, and fill the gaps that opens;
   ! until nothing shrinks (one round if all is flat). floor: no ball is
   ! smaller than this. full: see above.
   ! first: only the balls of the first round, no triples and no repair.
   subroutine cover_all(n, seg, lp, ll, floor, t, full, first)
      integer, intent(in) :: n
      real(c_double), intent(in) :: seg(:, :)
      type(rows3_t), intent(in) :: lp, ll
      real*8, intent(in) :: floor
      type(sample_t), intent(inout) :: t
      logical, intent(out) :: full
      logical, intent(in), optional :: first
      real(c_double), allocatable :: b(:, :)
      integer(c_int), allocatable :: kind(:), from(:)
      integer(c_long) :: k, cnt(8)
      integer(c_int) :: shrink
      integer :: r, i
      character(len=80) :: ln
      full = .false.
      cnt = 0
      do r = 0, rounds
         k = 0
         if (r == 0) &
            call tell_step('covering the surfaces with balls', 'balls')
         if (n > 0) k = cvor_lines(int(n, c_int), seg, lp%off, lp%id, &
                                   lp%vec, ll%off, ll%id, ll%vec, &
                                   closest, depth, max_balls)
         if (k >= 0) k = cvor_facets(closest, depth, max_balls)
         if (k >= 0) k = cvor_holes(max_balls)
         full = k < 0
         if (full) exit
         if (r == 0) then
            call tell_end(int(cvor_nball()))
            if (present(first)) then
               if (first) return
            end if
            call tell_step('making vertices where the balls meet', &
                           'vertices')
         end if
         shrink = merge(0_c_int, 1_c_int, r == rounds)
         k = cvor_triples(shrink, keep, htol, etol, cnt)
         t%nround = r
         if (r == 0) call tell_end(int(k))
         if (shrink == 1 .and. cnt(5) == 0) then
            k = cvor_triples(0_c_int, keep, htol, etol, cnt)
            exit
         end if
         ! the next rounds: a line for each, with this round's numbers
         if (r == 0) call tell_step('repair: balls that are too large '// &
                                    'shrink, up to 20 rounds', 'vertices', &
                                    .true.)
         write (ln, '(a,i3,a,i9,a,i12,a)') '  round', r + 1, ':', &
            cnt(5), ' balls,', k, ' vertices'
         if (shrink == 1) call tell_line(ln)
      end do
      t%n = int(k)
      t%nhalf = int(cnt(3))
      t%nmiss = int(cnt(7))
      ! what the balls are like
      i = int(cvor_nball())
      allocate (b(4, i), kind(i), from(i))
      call cvor_getballs(b, kind, from)
      do i = 0, 2
         t%nball(i) = count(kind == i)
      end do
      i = minloc(b(4, :), 1)
      t%rmin = b(4, i)
      t%xmin = b(1:3, i)
      t%rmax = maxval(b(4, :))
      t%nfloor = count(b(4, :) <= floor)
   end subroutine cover_all

   ! t%x and t%m: the seeds that stay
   subroutine take_seeds(hmean, t)
      real*8, intent(in) :: hmean
      type(sample_t), intent(inout) :: t
      real(c_double), allocatable :: x(:, :)
      integer(c_int), allocatable :: b(:, :), m(:), k(:)
      integer(c_long) :: out(2)
      integer :: i, n
      allocate (x(3, t%n), b(4, t%n), m(t%n), k(t%n))
      call cvor_seeds(x, b)
      call tell_step('finding the material of the vertices', 'vertices')
      call cvor_material(int(t%n, c_long), x, 3_c_int, hmean, m)
      t%nlone = count(b(4, :) == 1)
      do i = 2, t%n
         if (all(b(1:3, i) == b(1:3, i - 1)) .and. m(i) == m(i - 1)) &
            t%nsame = t%nsame + 1
      end do
      call cvor_thin(m, thin, k, out)
      t%nthin = int(sum(out))
      n = count(k == 1)
      allocate (t%x(3, n), t%m(n))
      n = 0
      do i = 1, t%n
         if (k(i) == 0) cycle
         n = n + 1
         t%x(:, n) = x(:, i)
         t%m(n) = m(i)
      end do
      t%n = n
   end subroutine take_seeds

   ! The numbers at in the order of key(at), the largest first; equal ones
   ! stay as they are. (A merge sort.)
   recursive subroutine largest_first(key, at)
      real*8, intent(in) :: key(:)
      integer, intent(inout) :: at(:)
      integer, allocatable :: a(:), b(:)
      integer :: i, j, k, m
      m = size(at)/2
      if (m == 0) return
      a = at(1:m)
      b = at(m + 1:)
      call largest_first(key, a)
      call largest_first(key, b)
      i = 1
      j = 1
      do k = 1, size(at)
         if (j > size(b)) then
            at(k) = a(i)
            i = i + 1
         else if (i > size(a)) then
            at(k) = b(j)
            j = j + 1
         else if (key(a(i)) >= key(b(j))) then
            at(k) = a(i)
            i = i + 1
         else
            at(k) = b(j)
            j = j + 1
         end if
      end do
   end subroutine largest_first

end module cvor_sample_lg

!-----------------------------------------------------------------------
subroutine createpts_cvor(imsgin, xmsgin, cmsgin, msgtype, nwds, ierror)
   use cvor_c_lg
   use cvor_tell_lg
   use cvor_sample_lg, only: sample_t, sample_surface, outline_t, &
                             sample_outline, max_balls, turn
   use plc_surface_lg, only: surface_t, surface_read, surface_edges, &
                             surface_features
   use dump_control_volume_lg, only: to_writloga, num_short, &
                                     clock_now, done_line
   use ball_size_lg, only: ball_sizes, ball_spread, no_ball
   use plc_cross_lg, only: crossing_triangles, crossing_lines
   implicit none
   integer :: nwds, ierror
   integer :: imsgin(nwds), msgtype(nwds)
   real*8 :: xmsgin(nwds)
   character(len=*) :: cmsgin(nwds)

   ! the fill inside: its spacing is not more than the radius of a ball
   ! plus grow x the distance from it (with an hfield: its h_growth); a
   ! filled seed keeps gap x its spacing from a seed at a surface
   real*8, parameter :: grow = 0.4d0, gap = 0.7d0
   ! cells_across: how fast the size grows away from the surfaces; how
   ! fast the ball grows along a surface where a vertex has none of its
   ! own; the names of the hfield and the surface made for it
   real*8, parameter :: across_grow = 0.3d0, ball_grow = 1.0d0/3.0d0
   character(len=12), parameter :: across_hf = 'cvor_hf_tmp', &
                                   across_mo = 'cvor_srf_tmp'

   type(surface_t) :: s
   type(outline_t) :: o
   type(sample_t) :: t
   character(len=32) :: mo_seeds, mo_plc, field
   character(len=132) :: ln, why
   ! hfloor: h_floor, 0: not given
   real*8 :: h, angle, hlow, hgrow, t0, hfloor
   ! cells_across and t_min, 0: not given
   real*8 :: across, tmin
   real*8 :: hmean
   integer :: ghost, seed, nfill, top, i
   ! e: what a routine of LaGriT returns; bad: not 0 after an ERROR
   integer :: e, bad
   integer, allocatable :: mats(:)
   ! flat: a 2D model, o instead of s
   ! turned: see right_way
   logical :: quads, full, flat, turned
   ! the filled seeds and their materials
   real(c_double), allocatable :: xf(:, :)
   integer(c_int), allocatable :: mf(:)

   ierror = 1
   call read_command(bad)
   if (bad /= 0) return
   call read_lines(flat, bad)
   if (bad /= 0) return
   if (flat) then
      call outline_ok(bad)
   else
      call surface_read(mo_plc, s, why, quads)
      if (why /= ' ') then
         call fail(trim(why))
         if (quads) call to_writloga('  quads: grid2grid / quadtotri2 '// &
                                     'first')
         return
      end if
      call surface_ok(bad)
   end if
   if (bad /= 0) return
   call right_way(bad)
   if (bad /= 0) return
   t0 = clock_now()
   call to_writloga(' ')
   if (flat) then
      call to_writloga('createpts / conforming_voronoi: the lines '// &
                       trim(mo_plc)//' (2D)')
   else
      call to_writloga('createpts / conforming_voronoi: the surfaces '// &
                       trim(mo_plc))
   end if
   call tell_start()
   if (turned .and. flat) call to_writloga( &
      '  the section faces -z (right-hand rule): read from that side')
   if (turned .and. .not. flat) call to_writloga( &
      '  the triangles face from itetclr0 to itetclr1: turned')
   if (across > 0.0d0) then
      call make_across(bad)
      if (bad /= 0) return
   end if
   if (field /= ' ') then
      call make_octree(bad)
      if (across > 0.0d0) call drop_across()
      if (bad /= 0) return
   end if

   if (hfloor > 0.0d0) call look_for_crossing()
   if (flat) then
      hmean = o%hmean
      call sample_outline(o, angle, h, field /= ' ', hfloor, seed, t, full)
   else
      hmean = s%hmean
      call sample_surface(s, h, field /= ' ', hfloor, seed, t, full)
   end if
   if (full) then
      call too_many()
   else
      call fill()
      call report()
      call make_out()
      ierror = 0
   end if
   call cvor_free()
   call cvor_octree_free()
   if (ierror == 0) &
      call done_line('CREATEPTS conforming_voronoi', t0)

contains

   subroutine fail(text)
      character(len=*), intent(in) :: text
      call to_writloga('ERROR createpts / conforming_voronoi: '//text)
   end subroutine fail

   subroutine usage()
      call to_writloga('  createpts / conforming_voronoi / mo_seeds / '// &
                       'mo_plc /')
      call to_writloga('            hfield, name  or  h_ceiling, size '// &
                       '[/ cells_across, n / t_min, distance]')
      call to_writloga('            [/ h_floor, size] '// &
                       '[/ imt_id_ghost, n] [/ seed, n]')
      call to_writloga('            [/ sharp_angle, degrees]')
   end subroutine usage

   ! The command's words into mo_seeds, mo_plc, field or h, ghost (0: not
   ! given), seed and angle.
   subroutine read_command(ier)
      integer, intent(out) :: ier
      integer :: k, e
      real*8 :: v
      logical :: whole
      character(len=32) :: key
      ier = 1
      h = 0.0d0
      hfloor = 0.0d0
      field = ' '
      ghost = 0
      seed = 1
      angle = 25.0d0
      hgrow = grow
      across = 0.0d0
      tmin = 0.0d0
      e = 0
      if (nwds >= 4) then
         if (msgtype(3) == 3 .and. msgtype(4) == 3) e = 1
      end if
      if (e == 0) then
         call fail('mo_seeds and mo_plc are needed:')
         call usage()
         return
      end if
      mo_seeds = cmsgin(3)
      mo_plc = cmsgin(4)
      k = 5
      do while (k <= nwds)
         if (msgtype(k) /= 3) then
            call fail('a number where a keyword should be')
            return
         end if
         key = cmsgin(k)
         ! what follows, if it is a number
         v = 0.0d0
         whole = .false.
         if (k < nwds) then
            if (msgtype(k + 1) == 1) v = dble(imsgin(k + 1))
            if (msgtype(k + 1) == 2) v = xmsgin(k + 1)
            whole = msgtype(k + 1) == 1
         end if
         select case (key)
         case ('h_ceiling')
            h = v
            if (h <= 0.0d0) then
               call fail('h_ceiling needs a size, over 0')
               return
            end if
         case ('h_floor')
            hfloor = v
            if (hfloor <= 0.0d0) then
               call fail('h_floor needs a size, over 0')
               return
            end if
         case ('hfield')
            if (k < nwds) then
               if (msgtype(k + 1) == 3) field = cmsgin(k + 1)
            end if
            if (field == ' ') then
               call fail('hfield needs a name')
               return
            end if
         case ('cells_across')
            across = v
            if (across < 1.0d0) then
               call fail('cells_across needs a number, 1 or more')
               return
            end if
         case ('t_min')
            tmin = v
            if (tmin <= 0.0d0) then
               call fail('t_min needs a distance, over 0')
               return
            end if
         case ('imt_id_ghost')
            if (.not. whole .or. v < 1.0d0) then
               call fail('imt_id_ghost needs a whole number, over 0')
               return
            end if
            ghost = nint(v)
         case ('seed')
            if (.not. whole) then
               call fail('seed needs a whole number')
               return
            end if
            seed = nint(v)
         case ('sharp_angle')
            angle = v
            if (angle <= 0.0d0 .or. angle > turn) then
               call fail('sharp_angle needs degrees, over 0 and up to 50')
               return
            end if
         case ('h')
            call fail('the largest size is h_ceiling, size (not h)')
            return
         case default
            call fail('not an option: '//trim(key))
            return
         end select
         k = k + 2
      end do
      if ((h > 0.0d0) .eqv. (field /= ' ')) then
         call fail('give hfield, name or h_ceiling, size (one of them):')
         call usage()
         return
      end if
      if (across > 0.0d0 .and. (h <= 0.0d0 .or. tmin <= 0.0d0)) then
         call fail('cells_across needs h_ceiling and t_min:')
         call usage()
         return
      end if
      if (tmin > 0.0d0 .and. across <= 0.0d0) then
         call fail('t_min is only for cells_across')
         return
      end if
      if (across > 0.0d0 .and. tmin > across*h) then
         call fail('t_min / cells_across is over h_ceiling')
         return
      end if
      call cmo_exist(mo_plc, e)
      if (e /= 0) then
         call fail('no mesh object '//trim(mo_plc))
         return
      end if
      if (mo_seeds == mo_plc) then
         call fail('mo_seeds and mo_plc need two names')
         return
      end if
      if (field /= ' ') then
         call read_field(e)
         if (e /= 0) return
      end if
      if (hfloor >= h) then
         call fail('h_floor must be under h_ceiling')
         return
      end if
      ier = 0
   end subroutine read_command

   ! the hfield's floor, ceiling and h_growth (hfield_lg.f: hr(2) to (4))
   subroutine read_field(ier)
      integer, intent(out) :: ier
      pointer (ipr, hr)
      real*8 :: hr(*)
      integer :: ilen
      ier = 0
      call mmfindbk('hfr_'//trim(field), 'hfield_lg', ipr, ilen, ier)
      if (ier /= 0) then
         call fail('no hfield '//trim(field)//' (hfield / create)')
         return
      end if
      hlow = hr(2)
      h = max(hr(3), hr(2))
      hgrow = hr(4)
   end subroutine read_field

   ! h_floor: no ball gets so small that it would stop where surfaces cross
   ! or touch. So look for that here, and say it. It goes on: the cells
   ! follow such a place roughly, as every other detail that is smaller.
   subroutine look_for_crossing()
      integer :: n, pair(2, 1), ier, k
      real*8 :: at(3, 1), u(3), v(3)
      logical, allocatable :: skip(:)
      if (flat) then
         call crossing_lines(o%x, o%y, o%sg, n, pair, at(1:2, :))
         at(3, 1) = o%z
         if (n > 0) pair = reshape(o%cell(pair(:, 1)), [2, 1])
      else
         allocate (skip(s%nf))
         do k = 1, s%nf
            u = [s%x(s%tri(2, k)) - s%x(s%tri(1, k)), &
                 s%y(s%tri(2, k)) - s%y(s%tri(1, k)), &
                 s%z(s%tri(2, k)) - s%z(s%tri(1, k))]
            v = [s%x(s%tri(3, k)) - s%x(s%tri(1, k)), &
                 s%y(s%tri(3, k)) - s%y(s%tri(1, k)), &
                 s%z(s%tri(3, k)) - s%z(s%tri(1, k))]
            skip(k) = norm2([u(2)*v(3) - u(3)*v(2), u(3)*v(1) - u(1)*v(3), &
                             u(1)*v(2) - u(2)*v(1)]) <= &
                      1.0d-10*max(sum(u*u), sum(v*v), sum((u - v)**2))
         end do
         call crossing_triangles(s%x, s%y, s%z, s%tri, skip, n, pair, at, &
                                 ier)
         if (ier /= 0) return
      end if
      if (n == 0) return
      write (ln, '(a,i0,a)') 'WARNING createpts / conforming_voronoi: ', n, &
         ' pairs of '//trim(merge('lines    ', 'triangles', flat))// &
         ' cross or touch,'
      call to_writloga(ln)
      write (ln, '(a,i0,a,i0,a,3es14.6)') '  the first ', pair(1, 1), &
         ' and ', pair(2, 1), ' at', at(:, 1)
      call to_writloga(ln)
      call to_writloga('  With h_floor it goes on. The cells follow the '// &
                       'surface only roughly there,')
      call to_writloga('  and can have the wrong material.')
   end subroutine look_for_crossing

   ! The surfaces must have materials and close around them; mats: the
   ! materials; ghost: a number that is none of them.
   subroutine surface_ok(ier)
      integer, intent(out) :: ier
      integer :: m
      ier = 1
      if (.not. s%labels) then
         call fail(trim(mo_plc)//' has no itetclr0 and itetclr1')
         call to_writloga('  Try: compute / plc_labels / '//trim(mo_plc)// &
                          ' sets them in a closed surface')
         return
      end if
      if (min(minval(s%c0), minval(s%c1)) < 0) then
         call fail('itetclr0 and itetclr1 must be 0 (outside) or more')
         return
      end if
      call surface_edges(s)
      call surface_features(s, angle)
      top = max(maxval(s%c0), maxval(s%c1))
      if (top == 0) then
         call fail(trim(mo_plc)//' has no material')
         return
      end if
      do m = 1, top
         if (s%nopen(m) == 0) cycle
         write (ln, '(a,i0,a,i0,a)') 'material ', m, &
            ' is not closed (', s%nopen(m), ' open edges)'
         call fail(trim(ln))
         call to_writloga('  compute / plc_check / '//trim(mo_plc)// &
                          ' shows where')
         return
      end do
      call find_materials(s%c0, s%c1, ier)
   end subroutine surface_ok

   ! mats and ghost, from the materials on the two sides
   subroutine find_materials(c0, c1, ier)
      integer, intent(in) :: c0(:), c1(:)
      integer, intent(out) :: ier
      integer :: m
      logical :: there(0:top)
      ier = 0
      there = .false.
      there(c0) = .true.
      there(c1) = .true.
      mats = pack([(m, m=0, top)], there)
      mats = pack(mats, mats > 0)
      if (ghost == 0) ghost = top + 1
      if (any(mats == ghost)) then
         write (ln, '(a,i0,a)') 'imt_id_ghost: ', ghost, &
            ' is a material of '//trim(mo_plc)
         call fail(trim(ln))
         ier = 1
      end if
   end subroutine find_materials

   ! The materials are on the right sides of the surfaces (2D: lines) if
   ! each has a volume (area) over 0. If all are under 0 the whole model
   ! faces the other way, and is turned: 2D lines from a section that
   ! faces -z by the right-hand rule are like that, and right, seen from
   ! that side. If only some materials are, the model is wrong.
   subroutine right_way(ier)
      integer, intent(out) :: ier
      real*8 :: v(0:top), q, p(3, 3), mid(3)
      integer :: k, a, b
      v = 0.0d0
      if (flat) then
         mid(1) = sum(o%x)/size(o%x)
         mid(2) = sum(o%y)/size(o%y)
         do k = 1, o%ns
            a = o%sg(1, k)
            b = o%sg(2, k)
            q = (o%x(a) - mid(1))*(o%y(b) - mid(2)) - &
                (o%x(b) - mid(1))*(o%y(a) - mid(2))
            v(o%c1(k)) = v(o%c1(k)) + q
            v(o%c0(k)) = v(o%c0(k)) - q
         end do
      else
         mid = [sum(s%x), sum(s%y), sum(s%z)]/size(s%x)
         do k = 1, s%nf
            do a = 1, 3
               b = s%tri(a, k)
               p(:, a) = [s%x(b), s%y(b), s%z(b)] - mid
            end do
            q = p(1, 1)*(p(2, 2)*p(3, 3) - p(3, 2)*p(2, 3)) + &
                p(2, 1)*(p(3, 2)*p(1, 3) - p(1, 2)*p(3, 3)) + &
                p(3, 1)*(p(1, 2)*p(2, 3) - p(2, 2)*p(1, 3))
            v(s%c1(k)) = v(s%c1(k)) + q
            v(s%c0(k)) = v(s%c0(k)) - q
         end do
      end if
      ier = 0
      turned = all(v(mats) <= 0.0d0)
      if (turned .and. flat) o%sg = o%sg([2, 1], :)
      if (turned .and. .not. flat) then
         do k = 1, s%nf
            a = s%c0(k)
            s%c0(k) = s%c1(k)
            s%c1(k) = a
         end do
      end if
      if (turned) return
      do k = 1, size(mats)
         if (v(mats(k)) >= -1.0d-9*sum(abs(v))) cycle
         write (ln, '(a,i0,a)') 'material ', mats(k), &
            ' of '//trim(mo_plc)//' is inside out'
         call fail(trim(ln))
         call to_writloga('  (it faces the other way than the rest, by '// &
                          'the right-hand rule)')
         ier = 1
         return
      end do
   end subroutine right_way

   ! Is mo_plc a 2D model: line cells? Then into o.
   subroutine read_lines(yes, ier)
      logical, intent(out) :: yes
      integer, intent(out) :: ier
      pointer (ipx, xic), (ipy, yic), (ipz, zic)
      pointer (ipt, itet), (ipo, itetoff), (ipk, itettyp)
      pointer (ip0, ic0), (ip1, ic1)
      real*8 :: xic(*), yic(*), zic(*)
      integer :: itet(*), itetoff(*), itettyp(*), ic0(*), ic1(*)
      integer :: ilen, ityp, e0, e1, n, k, a, b
      real*8 :: z1, z2, big
      ier = 0
      yes = .false.
      call cmo_get_info('nnodes', mo_plc, o%nn, ilen, ityp, e)
      call cmo_get_info('nelements', mo_plc, n, ilen, ityp, e)
      if (o%nn < 3 .or. n < 1) return
      call cmo_get_info('itettyp', mo_plc, ipk, ilen, ityp, e)
      ! cell type 2 is a line (local_element.h, ifelmlin)
      if (any(itettyp(1:n) /= 2)) return
      yes = .true.
      ier = 1
      call cmo_get_info('xic', mo_plc, ipx, ilen, ityp, e)
      call cmo_get_info('yic', mo_plc, ipy, ilen, ityp, e)
      call cmo_get_info('zic', mo_plc, ipz, ilen, ityp, e)
      call cmo_get_info('itet', mo_plc, ipt, ilen, ityp, e)
      call cmo_get_info('itetoff', mo_plc, ipo, ilen, ityp, e)
      e0 = 1
      e1 = 1
      call mmfindbk('itetclr0', mo_plc, ip0, ilen, e0)
      call mmfindbk('itetclr1', mo_plc, ip1, ilen, e1)
      if (e0 /= 0 .or. e1 /= 0) then
         call fail(trim(mo_plc)//' has no itetclr0 and itetclr1')
         call to_writloga('  (extract / surfmesh of triangles makes '// &
                          'lines with them)')
         return
      end if
      z1 = minval(zic(1:o%nn))
      z2 = maxval(zic(1:o%nn))
      big = max(maxval(xic(1:o%nn)) - minval(xic(1:o%nn)), &
                maxval(yic(1:o%nn)) - minval(yic(1:o%nn)))
      if (z2 - z1 > 1.0d-8*big) then
         call fail('lines (2D) must all have the same z')
         return
      end if
      if (min(minval(ic0(1:n)), minval(ic1(1:n))) < 0) then
         call fail('itetclr0 and itetclr1 must be 0 (outside) or more')
         return
      end if
      o%z = z1
      o%x = xic(1:o%nn)
      o%y = yic(1:o%nn)
      allocate (o%sg(2, n), o%c0(n), o%c1(n), o%cell(n))
      do k = 1, n
         a = itet(itetoff(k) + 1)
         b = itet(itetoff(k) + 2)
         if (o%x(a) == o%x(b) .and. o%y(a) == o%y(b)) cycle
         o%ns = o%ns + 1
         o%cell(o%ns) = k
         ! the smaller material on the right: turn it round if it is not
         if (ic0(k) <= ic1(k)) then
            o%sg(:, o%ns) = [a, b]
            o%c0(o%ns) = ic0(k)
            o%c1(o%ns) = ic1(k)
         else
            o%sg(:, o%ns) = [b, a]
            o%c0(o%ns) = ic1(k)
            o%c1(o%ns) = ic0(k)
         end if
         o%hmean = o%hmean + sqrt((o%x(a) - o%x(b))**2 + &
                                  (o%y(a) - o%y(b))**2)
      end do
      if (o%ns == 0) then
         call fail(trim(mo_plc)//' has no lines')
         return
      end if
      o%hmean = o%hmean/dble(o%ns)
      o%sg = o%sg(:, 1:o%ns)
      o%c0 = o%c0(1:o%ns)
      o%c1 = o%c1(1:o%ns)
      ier = 0
   end subroutine read_lines

   ! The lines must close around every material: an even number of its
   ! lines at every vertex.
   subroutine outline_ok(ier)
      integer, intent(out) :: ier
      integer, allocatable :: odd(:)
      integer :: k, m, n
      ier = 1
      top = max(maxval(o%c0), maxval(o%c1))
      if (top == 0) then
         call fail(trim(mo_plc)//' has no material')
         return
      end if
      allocate (odd(o%nn))
      do m = 1, top
         odd = 0
         do k = 1, o%ns
            if (o%c0(k) == o%c1(k)) cycle
            if (o%c0(k) /= m .and. o%c1(k) /= m) cycle
            odd(o%sg(:, k)) = 1 - odd(o%sg(:, k))
         end do
         n = sum(odd)
         if (n == 0) cycle
         write (ln, '(a,i0,a,i0,a)') 'material ', m, &
            ' is not closed (', n, ' open ends)'
         call fail(trim(ln))
         do k = 1, o%nn
            if (odd(k) == 0) cycle
            write (ln, '(a,2es14.6)') '  one is at', o%x(k), o%y(k)
            call to_writloga(ln)
            exit
         end do
         return
      end do
      call find_materials(o%c0, o%c1, ier)
   end subroutine outline_ok

   ! the box around the triangles or lines
   subroutine box(lo, hi)
      real(c_double), intent(out) :: lo(3), hi(3)
      integer :: i, j, v
      if (flat) then
         lo = o%z
         hi = o%z
         lo(1) = min(minval(o%x(o%sg(1, :))), minval(o%x(o%sg(2, :))))
         hi(1) = max(maxval(o%x(o%sg(1, :))), maxval(o%x(o%sg(2, :))))
         lo(2) = min(minval(o%y(o%sg(1, :))), minval(o%y(o%sg(2, :))))
         hi(2) = max(maxval(o%y(o%sg(1, :))), maxval(o%y(o%sg(2, :))))
         return
      end if
      lo = huge(1.0d0)
      hi = -lo
      do i = 1, s%nf
         do j = 1, 3
            v = s%tri(j, i)
            lo = min(lo, [s%x(v), s%y(v), s%z(v)])
            hi = max(hi, [s%x(v), s%y(v), s%z(v)])
         end do
      end do
   end subroutine box

   ! cells_across: an hfield from the balls that fit between the surfaces.
   ! At a vertex the size is the smaller of the balls on its two sides,
   ! over across; from there it grows by across_grow.
   subroutine make_across(ier)
      integer, intent(out) :: ier
      real*8, allocatable :: t0(:), t1(:), ball(:), x(:, :)
      integer, allocatable :: ev(:, :)
      character(len=32) :: current
      character(len=200) :: task
      pointer (ipb, b)
      real*8 :: b(*)
      integer :: i, ilen
      if (flat) then
         call ball_sizes(mo_plc, o%c0, o%c1, t0, t1, ier)
         ev = o%sg
         allocate (x(3, o%nn))
         x(1, :) = o%x
         x(2, :) = o%y
         x(3, :) = o%z
      else
         call ball_sizes(mo_plc, s%c0, s%c1, t0, t1, ier)
         ev = s%ev
         allocate (x(3, s%nn))
         x(1, :) = s%x
         x(2, :) = s%y
         x(3, :) = s%z
      end if
      if (ier /= 0) then
         call fail('cells_across: compute / medial_axis failed on '// &
                   trim(mo_plc))
         return
      end if
      ball = min(t0, t1)
      if (any(ball < no_ball)) then
         ln = '  the largest balls that fit in the materials: '// &
              trim(num_short(minval(ball), 4))//' to '// &
              trim(num_short(maxval(ball, mask=ball < no_ball), 4))
         call to_writloga(ln)
      else
         call to_writloga('WARNING createpts / conforming_voronoi: '// &
                          'cells_across: no ball at any')
         call to_writloga('  vertex of '//trim(mo_plc)//': the size '// &
                          'is h_ceiling. Balls are measured at the')
         call to_writloga('  vertices inside its faces: are there any? '// &
                          '(refine, or refine2d)')
      end if
      call ball_spread(ev, x, ball_grow, ball)
      ball = min(ball, across*h)
      call cmo_get_name(current, i)
      call hf_quiet(1_8)
      call hf_quiet(4_8)
      call dotask('cmo/copy/'//trim(across_mo)//'/'//trim(mo_plc)// &
                  ' ; finish', i)
      call dotask('cmo/addatt/'//trim(across_mo)//'/ball_size/VDOUBLE/'// &
                  'scalar/nnodes/linear/permanent//0.0 ; finish', i)
      call mmfindbk('ball_size', across_mo, ipb, ilen, ier)
      if (ier == 0) b(1:size(ball)) = ball
      write (task, '(3a,es22.15,a,es22.15,a,f6.3,a)') 'hfield/create/', &
         trim(across_hf), '/h_floor,', min(tmin/across, h), &
         '/h_ceiling,', h, '/h_growth,', across_grow, ' ; finish'
      call dotask(trim(task), i)
      if (ier == 0) ier = i
      write (task, '(5a,es22.15,a)') 'hfield/add/', trim(across_hf), &
         '/near,', trim(across_mo), '/h_attribute,ball_size/h_factor,', &
         1.0d0/across, ' ; finish'
      call dotask(trim(task), i)
      if (ier == 0) ier = i
      call dotask('cmo/select/'//trim(current)//' ; finish', i)
      call hf_quiet(5_8)
      call hf_quiet(0_8)
      if (ier == 0) then
         field = across_hf
         call read_field(ier)
      else
         call fail('cells_across: the hfield could not be made')
      end if
      if (ier /= 0) call drop_across()
   end subroutine make_across

   ! what make_across made is not needed after the octree is there
   subroutine drop_across()
      character(len=32) :: current
      integer :: i
      call cmo_get_name(current, i)
      call hf_quiet(1_8)
      call hf_quiet(4_8)
      call dotask('hfield/delete/'//trim(across_hf)//' ; finish', i)
      call dotask('cmo/delete/'//trim(across_mo)//' ; finish', i)
      call dotask('cmo/select/'//trim(current)//' ; finish', i)
      call hf_quiet(5_8)
      call hf_quiet(0_8)
   end subroutine drop_across

   ! the hfield on an octree
   subroutine make_octree(ier)
      integer, intent(out) :: ier
      real(c_double) :: lo(3), hi(3), b(6), h1, h2
      character(kind=c_char) :: name(33), msg(80)
      integer(c_long) :: leaves
      integer :: k
      call box(lo, hi)
      b = [lo(1), hi(1), lo(2), hi(2), lo(3), hi(3)]
      name = achar(0)
      do k = 1, len_trim(field)
         name(k) = field(k:k)
      end do
      call poi_use_hfield(0.0d0)
      call tell_step('putting the size of the cells on an octree', &
                     'points')
      hushed = .true.
      call hf_quiet(1_8)
      ier = int(cvor_octree_build(b, hlow, name, h1, h2, leaves, msg))
      call hf_quiet(0_8)
      hushed = .false.
      if (ier /= 0) then
         why = ' '
         do k = 1, 80
            if (msg(k) == achar(0)) exit
            why(k:k) = msg(k)
         end do
         call fail('the octree for the hfield could not be made:')
         call to_writloga('  '//trim(why))
         return
      end if
      if (across > 0.0d0) then
         ln = '  size of the cells, '//trim(num_short(across, 3))// &
              ' across a material: '
      else
         ln = '  size of the cells, from hfield '//trim(field)//': '
      end if
      ln = trim(ln)//' '//trim(num_short(h1, 4))//' to '// &
           trim(num_short(h2, 4))
      call to_writloga(ln)
      write (ln, '(a,i0,a)') '  (on an octree of ', leaves, ' leaves)'
      call log_detail(ln)
   end subroutine make_octree

   ! So many balls, or such a small one, that something must be wrong:
   ! what, and where?
   subroutine too_many()
      character(len=12) :: what
      character(len=60) :: two
      what = 'triangles'
      if (flat) what = 'line cells'
      write (two, '(a,1x,i0,a,i0)') trim(what), t%pair(1), ' and ', &
         t%pair(2)
      if (t%small == 2 .and. t%cross) then
         call fail('stopped: two parts of '//trim(mo_plc))
         if (t%ncommon == 0) then
            call to_writloga('  touch or cross without a common vertex: '// &
                             trim(two))
         else
            call to_writloga('  cross or lie on each other: '//trim(two))
         end if
      else if (t%small == 2) then
         call fail('stopped: a place in '//trim(mo_plc))
         call to_writloga('  is too narrow: a cell there would be '// &
                          'smaller than 1e-7 of the model.')
         call to_writloga('  It is between the '//trim(two))
      else if (t%small == 1) then
         call fail('stopped: a cell would be too small')
         write (ln, '(a,es9.2,a)') '  its radius is', t%rmin, &
            ', less than 1e-7 of the model. Try a larger size.'
         call to_writloga(ln)
      else
         write (ln, '(a,i0,a)') 'more than ', max_balls, &
            ' balls: stopped'
         call fail(trim(ln))
         write (ln, '(a,es10.3)') '  the smallest one has the radius', &
            t%rmin
         call to_writloga(ln)
      end if
      write (ln, '(a,3es14.6)') '  at', t%xmin
      call to_writloga(ln)
      if (t%small == 2 .and. .not. t%cross) then
         write (ln, '(a,es9.2,a)') '  They are', t%apart, &
            ' apart there, and have '
         select case (t%ncommon)
         case (0)
            ln = trim(ln)//' no common vertex.'
         case (1)
            ln = trim(ln)//' a common vertex.'
         case default
            ln = trim(ln)//' a common edge.'
         end select
         call to_writloga(ln)
      end if
      if (t%cross) call to_writloga('  The model must be mended there.')
      if (flat .or. t%small == 1) return
      if (t%cross) then
         call to_writloga('  compute / plc_check / '//trim(mo_plc)// &
                          ' finds all such places.')
         return
      end if
      call to_writloga('  compute / plc_check / '//trim(mo_plc)// &
                       ' / t_min, distance shows places')
      call to_writloga('  that are thin or close. condition / '// &
                       'thin_units takes thin parts away.')
   end subroutine too_many

   ! xf, mf: well-spaced seeds inside the materials, away from the balls
   subroutine fill()
      real(c_double) :: lo(3), hi(3)
      real(c_double), allocatable :: c(:, :), all(:, :)
      integer(c_int), allocatable :: m(:)
      character(kind=c_char), allocatable :: k(:)
      integer(c_long) :: n, j
      integer :: i
      call box(lo, hi)
      call tell_step('filling the inside, 1 of 3: possible places', 'places')
      n = cvor_cand(lo, hi, 1.0d0, hgrow, 1.0d0, 3_c_int)
      allocate (all(4, n), m(n))
      call cvor_getcand(all)
      call tell_step('filling the inside, 2 of 3: their materials', &
                     'places')
      call cvor_material(n, all, 4_c_int, hmean, m)
      j = count(m /= 0)
      allocate (c(4, j), k(j))
      j = 0
      do i = 1, int(n)
         if (m(i) == 0) cycle
         j = j + 1
         c(:, j) = all(:, i)
         m(j) = m(i)
      end do
      deallocate (all)
      call tell_step('filling the inside, 3 of 3: vertices', 'vertices')
      nfill = int(cvor_poisson(int(t%n, c_long), t%x, j, c, gap, k))
      call tell_end(nfill)
      allocate (xf(3, nfill), mf(nfill))
      nfill = 0
      do i = 1, int(j)
         if (ichar(k(i)) == 0) cycle
         nfill = nfill + 1
         xf(:, nfill) = c(1:3, i)
         mf(nfill) = m(i)
      end do
   end subroutine fill

   subroutine report()
      integer :: m, k, inside
      call report_details()
      write (ln, '(a)') '  smallest ball: radius '// &
         trim(num_short(t%rmin, 4))//', at  '// &
         trim(num_short(t%xmin(1), 8))//'  '// &
         trim(num_short(t%xmin(2), 8))
      if (flat) then
         ln = '  smallest disk'//ln(16:)
      else
         ln = trim(ln)//'  '//trim(num_short(t%xmin(3), 8))
      end if
      call to_writloga(ln)
      if (hfloor > 0.0d0) then
         write (ln, '(a,i0,a,i0,a)') '  ', t%nfloor, ' of ', sum(t%nball), &
            merge(' disks', ' balls', flat)// &
            ' are at h_floor: finer details are followed roughly'
         call to_writloga(ln)
      end if
      if (flat) then
         write (ln, '(a,i0,a,i0)') '  vertices at the lines: ', t%n, &
            ', inside: ', nfill
      else
         write (ln, '(a,i0,a,i0)') '  vertices at the surfaces: ', t%n, &
            ', inside: ', nfill
      end if
      call to_writloga(ln)
      if (t%nlone > 0) then
         write (ln, '(a,i0,a,i0,a)') '  ', t%nlone, ' of ', t%n, &
            ' have no partner on the other side'
         if (.not. flat) ln = trim(ln)//' (cv_check shows the effect)'
         call to_writloga(ln)
      end if
      call to_writloga('    material       cells     share')
      inside = count(t%m /= 0) + nfill
      do k = 1, size(mats)
         m = mats(k)
         i = count(t%m == m) + count(mf == m)
         write (ln, '(i12,i12,f9.1,a)') m, i, &
            100.0d0*dble(i)/dble(max(inside, 1)), '%'
         call to_writloga(ln)
      end do
      write (ln, '(a12,i12)') 'Total', inside
      call to_writloga(ln)
      write (ln, '(a12,i12,a,i0,a)') 'ghosts', count(t%m == 0), &
         '            (imt ', ghost, ', outside the model)'
      call to_writloga(ln)
      ! on a coarse curved surface a few pairs are both on one side; many:
      ! the materials are wrong
      if (t%nsame > 0) then
         write (ln, '(a,i0)') '  pairs with the same material on both '// &
            'sides: ', t%nsame
         call to_writloga(ln)
      end if
      if (200*t%nsame > t%n .and. hfloor > 0.0d0) then
         call to_writloga('      (there the surface has details smaller '// &
                          'than h_floor)')
      else if (200*t%nsame > t%n) then
         call to_writloga('WARNING createpts / conforming_voronoi: that '// &
                          'is over 1%:')
         call to_writloga('  surfaces cross, or are inside out (compute '// &
                          '/ plc_check finds out)')
      end if
   end subroutine report

   ! What only mode / verbose / on shows: lines and corners, how many
   ! balls on each kind of place, rounds of repair, pairs half covered.
   subroutine report_details()
      if (flat) then
         write (ln, '(a,i0,a,i0)') '  lines: ', t%nline, &
            ', corners: ', t%ncorner
         call log_detail(ln)
         write (ln, '(a,i0,a,i0)') '  disks on corners: ', &
            t%nball(0), ', on lines: ', t%nball(1)
      else
         write (ln, '(a,i0,a,i0,a,i0)') '  patches: ', s%npatch, &
            ', feature lines: ', t%nline, ', corners: ', t%ncorner
         call log_detail(ln)
         write (ln, '(a,i0,a,i0,a,i0)') '  balls on corners: ', &
            t%nball(0), ', on lines: ', t%nball(1), ', on surfaces: ', &
            t%nball(2)
      end if
      call log_detail(ln)
      write (ln, '(a,es10.3,a,3es14.6)') '  smallest radius', t%rmin, &
         ', at', t%xmin
      call log_detail(ln)
      write (ln, '(a,es10.3,a,i0)') '  largest radius ', t%rmax, &
         ', rounds of repair: ', t%nround
      call log_detail(ln)
      write (ln, '(a,i0,a,i0,a,i0)') '  seeds at the surfaces: ', t%n, &
         ', without a partner: ', t%nlone, ', pairs half covered: ', &
         t%nhalf
      call log_detail(ln)
      write (ln, '(a,i0)') '  seeds inside: ', nfill
      call log_detail(ln)
   end subroutine report_details

   ! The new mesh object; it becomes the current one.
   subroutine make_out()
      pointer (ipx, xic), (ipy, yic), (ipz, zic), (ipi, imt)
      real*8 :: xic(*), yic(*), zic(*)
      integer :: imt(*)
      integer :: ilen, ityp, n
      call hf_quiet(1_8)
      call cmo_exist(mo_seeds, e)
      if (e == 0) call dotask('cmo/delete/'//trim(mo_seeds)// &
                              ' ; finish', e)
      if (flat) then
         call dotask('cmo/create/'//trim(mo_seeds)// &
                     '///triplane ; finish', e)
      else
         call dotask('cmo/create/'//trim(mo_seeds)//'///tet ; finish', e)
      end if
      n = t%n + nfill
      call cmo_set_info('nnodes', mo_seeds, n, 1, 1, e)
      call cmo_newlen(mo_seeds, e)
      call cmo_get_info('xic', mo_seeds, ipx, ilen, ityp, e)
      call cmo_get_info('yic', mo_seeds, ipy, ilen, ityp, e)
      call cmo_get_info('zic', mo_seeds, ipz, ilen, ityp, e)
      call cmo_get_info('imt1', mo_seeds, ipi, ilen, ityp, e)
      do i = 1, t%n
         xic(i) = t%x(1, i)
         yic(i) = t%x(2, i)
         zic(i) = t%x(3, i)
         imt(i) = t%m(i)
         if (imt(i) == 0) imt(i) = ghost
      end do
      do i = 1, nfill
         xic(t%n + i) = xf(1, i)
         yic(t%n + i) = xf(2, i)
         zic(t%n + i) = xf(3, i)
         imt(t%n + i) = mf(i)
      end do
      call hf_quiet(0_8)
      write (ln, '(a,i0,a)') '  '//trim(mo_seeds)//': ', n, &
         ' vertices; now the current mesh object'
      call to_writloga(ln)
   end subroutine make_out

end subroutine createpts_cvor
