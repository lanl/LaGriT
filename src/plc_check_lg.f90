!-----------------------------------------------------------------------
! plc_check: the LaGriT command
!
!   compute / plc_check / mo_plc
!           [/ lines, mo_lines] [/ corners, mo_corners]
!           [/ patch, patch_name] [/ sharp_angle, angle]
!           [/ t_min, distance] [/ thin, mo_thin]
!           [/ h_ceiling, size] [/ h_floor, size]
!           [/ ball_size, size_name]
!
! Checks a triangle surface with materials on its two sides (a PLC)
! before anyone meshes from it, and finds its smooth patches, feature
! lines and corners. The keywords can come in any order.
!
! mo_plc     triangles that share their vertices, with the cell
!            attributes itetclr0 (the material on the side the normal
!            points to) and itetclr1 (the other side), 0 outside, as
!            extract / surfmesh or compute / plc_labels makes them.
!            Without them the materials are not checked.
!
! What is checked
!   1. Closed: around every material, an even number of its triangles
!      meets at every edge. Without materials: no edge is on one
!      triangle only.
!   2. Materials: going around an edge, two neighboring triangles have
!      the same material between them; and no material is turned inside
!      out (a negative volume). Without materials: two triangles that
!      share an edge are turned the same way.
!   3. Geometry: triangles of zero area, the same triangle twice,
!      separate vertices at the same place, vertices on no triangle.
!   4. Triangles that cross or touch: two triangles may have only whole
!      vertices or a whole edge in common. Any other point that they have
!      in common is a mistake. Decided exactly (lg_tri_cross.c). Only
!      triangles whose boxes touch are tested.
!
!   The smallest angle between two triangles at an edge. Under 10 degrees
!   it gets a NOTE: cells there get very small. That is no PROBLEM: units
!   can end that sharply. But it can also be a fold, a mistake.
!
!   Without a problem: how thick each material is (ball_size_lg.f90), the
!   largest ball that fits at the places of its surface: the smallest and
!   the largest, and what 5%, 50% and 95% of the surface have or less.
!
! What is found
!   feature edge  an edge that is not on exactly two triangles, or
!                 where the pair of materials changes, or where the
!                 surface turns by more than angle (default 30 degrees)
!   patch         triangles joined across the other edges
!   corner        a vertex on feature edges that does not simply go on
!                 along one line: one, or three or more feature edges
!                 meet there, or two that lie between other patches, or
!                 that bend by more than corner_bend (30 degrees)
!   feature line  feature edges joined from corner to corner
!
! mo_lines    the feature edges as line cells, with the attributes
!               nfacets    how many triangles meet there
!               id_line    the number of its feature line
!               min_angle  the smallest angle between two neighboring
!                          triangles there, degrees (360: one triangle)
! mo_corners  the corners as points, with the attribute
!               nlines     how many feature edges meet there
! patch       the cell attribute patch_name of mo_plc: the number of
!             each triangle's patch. Without it mo_plc is not changed.
!
! t_min       is anything thinner, closer or shorter than distance? The
!             rule and the test are in plc_thin_lg.f90. It ends with
!             "Fit to mesh" or "NOT fit to mesh"; that is no PROBLEM,
!             and never an ERROR.
! thin        (with t_min) the points that are too close, with
!               gap        the distance to what is too near
!               opens_at   the angle there, degrees; -1: no angle, the
!                          two do not touch near it
!               surf_area  the area of surface the point stands for
!               id_place   the number of the place it belongs to; 0: the
!                          point is on a feature line that is too short
!                          (gap: its length)
!
! h_ceiling   how small do the cells have to be? The balls that
!             createpts / conforming_voronoi puts on these surfaces with
!             this h_ceiling (and its sharp_angle, 25 degrees if none is
!             given): its own first round, without the repair and the
!             vertices. How many, their radii, and the places where many
!             of them are close together, each with the two triangles that
!             are near each other there. A place gets a NOTE, no PROBLEM.
!             A PROBLEM: createpts would stop there. Only for a surface
!             with materials and without another PROBLEM.
!             If cells far smaller than h_ceiling are needed: also how many
!             balls there would be with an h_floor of 1/100, 1/30 and 1/10
!             of h_ceiling.
! h_floor     (with h_ceiling) as in createpts: no ball is smaller
! ball_size   (with h_ceiling) the cell attribute size_name of mo_plc: the
!             radius of the smallest ball on each triangle
!
! Edges, patches and volumes: plc_surface_lg.f90, as for cv_check.
!-----------------------------------------------------------------------
subroutine plc_check(imsgin, xmsgin, cmsgin, msgtype, nwds, ierror)
   use plc_surface_lg, only: surface_t, surface_read, surface_edges, &
                             surface_features, surface_volumes, root, &
                             number_roots
   use cv_check_lg, only: tree_t, tree_make, tree_near, tree_free
   use plc_thin_lg, only: thin_t, thin_find
   use ball_size_lg, only: ball_sizes, no_ball
   use cvor_sample_lg, only: sample_t, sample_surface, need_t, max_balls, &
                             place_wide, turn
   use cvor_c_lg, only: cvor_free
   use plc_cross_lg, only: crossing_triangles
   use cvor_tell_lg, only: tell_start
   use dump_control_volume_lg, only: to_writloga, num_short, &
                                     clock_now, done_line
   use log_hold_lg, only: hold_begin, hold_speak, hold_quiet, hold_end, &
                          is_verbose
   use cv_report_lg, only: line_ok
   use run_summary_lg, only: summary_add
   implicit none
   integer :: nwds, ierror
   integer :: imsgin(nwds), msgtype(nwds)
   real*8 :: xmsgin(nwds)
   character(len=*) :: cmsgin(nwds)

   ! a feature line that bends by more than this has a corner there
   real*8, parameter :: corner_bend = 30.0d0
   ! two vertices closer than this x the mean edge length are at the
   ! same place
   real*8, parameter :: same_place = 1.0d-6
   ! a triangle has no area if its height is under this x its longest
   ! side
   real*8, parameter :: flat = 1.0d-10
   ! a smaller angle between two triangles than this, degrees: a NOTE
   real*8, parameter :: sharp_note = 10.0d0
   ! sharp_angle for the balls, if none is given: as in createpts
   real*8, parameter :: ball_angle = 25.0d0
   ! the report says so if half of the balls are under this x h_ceiling
   real*8, parameter :: far_smaller = 0.1d0
   ! how many places of each kind of problem are printed
   integer, parameter :: nshow = 3
   ! how many places that are too close, and lines that are too short
   integer, parameter :: nworst = 8

   type(surface_t) :: s
   type(thin_t) :: th
   character(len=32) :: plc, lines, corners, patch, thin, current
   character(len=32) :: size_name
   character(len=132) :: ln, why
   ! hceil: h_ceiling, 0: not given; bangle: sharp_angle for the balls
   ! hfloor: h_floor, 0: not given
   real*8 :: angle, tmin, pi, t0, hceil, bangle, hfloor
   ! for the short report: problems of the triangles, of open edges, of
   ! the materials and of crossing; ncross: how many pairs cross; per
   ! material: volume, is it there, and its least, median and largest
   ! thickness (-1: no ball)
   integer :: nbad(4), ncross
   real*8, allocatable :: volm(:), thk(:, :)
   logical, allocatable :: havem(:)
   ! per triangle: it has no area
   logical, allocatable :: noarea(:)
   ! per feature edge: the smallest angle there, the number of its
   ! line; per corner: its vertex, how many feature edges meet there
   real*8, allocatable :: amin(:)
   integer, allocatable :: line(:), cvert(:), cnum(:)
   integer :: nline, ncorner, nprob, i, ierr
   ! the smallest angle of all, degrees (360: there is none), at which
   ! edge, between which two triangles; how many edges under sharp_note
   real*8 :: least
   integer :: least_edge, least_tri(2), nsharp
   logical :: quads
   ! t_min: places too thin were found
   logical :: notfit
   ! the balls that the surface needs; how it was for createpts, which
   ! stopped early if full. have_need: they were counted
   type(need_t) :: need
   type(sample_t) :: smp
   logical :: full, have_need
   ! the balls with an h_floor of hceil/floors(k): that floor, how many
   ! balls (0: not counted)
   real*8, parameter :: floors(3) = [100.0d0, 30.0d0, 10.0d0]
   real*8 :: fsize(3)
   integer :: fball(3)
   ! the kinds of problem found, nprob of them (each check adds its own)
   character(len=48) :: problems(10)

   ierror = 1
   pi = acos(-1.0d0)

   call read_command(ierr)
   if (ierr /= 0) return
   call surface_read(plc, s, why, quads)
   if (why /= ' ') then
      call fail(trim(why))
      if (quads) call to_writloga('  quads: grid2grid / quadtotri2 first')
      return
   end if
   call surface_edges(s)
   call surface_features(s, angle)

   ! the report, one part after another
   ! (held back; the short report comes first)
   nprob = 0
   t0 = clock_now()
   call to_writloga(' ')
   call to_writloga('plc_check (Piecewise Linear Complex)')
   write (ln, '(a,i0,a,i0,a)') 'plc_check: the surface '//trim(plc)// &
      ', ', s%nf, ' triangles, ', s%nn, ' vertices'
   call to_writloga(ln)
   call hold_begin()
   call to_writloga(' ')
   call to_writloga('plc_check: the surface '//trim(plc))
   write (ln, '(a,i0,a,i0,a,es10.3)') '  triangles: ', s%nf, &
      ', vertices: ', s%nn, ', mean edge length', s%hmean
   call to_writloga(ln)
   call check_geometry()
   nbad(1) = nprob
   call check_closed()
   nbad(2) = nprob - nbad(1)
   call check_materials()
   nbad(3) = nprob - nbad(1) - nbad(2)
   call check_crossing()
   nbad(4) = nprob - nbad(1) - nbad(2) - nbad(3)
   if (s%labels .and. nprob == 0) call report_thickness()
   call find_lines()
   call find_least()
   call report_features()
   notfit = .false.
   if (tmin > 0.0d0) then
      call thin_find(s, line, nline, tmin, th, ierr)
      if (ierr /= 0) then
         call fail('t_min: the search tree could not be made')
         return
      end if
      call report_thin()
   end if
   ! (its progress lines are not held back)
   have_need = .false.
   if (hceil > 0.0d0 .and. s%labels .and. nprob == 0) then
      call hold_speak()
      call count_balls()
      call hold_quiet()
   end if
   if (nprob == 0 .and. notfit) then
      call to_writloga('  no problem in the surfaces themselves, but they '// &
                       'are NOT fit to mesh')
      call to_writloga('  (above: places thinner than t_min)')
   else if (nprob == 0) then
      call to_writloga('  no problem found')
   end if
   do i = 1, nprob
      call to_writloga('  PROBLEM: '//trim(problems(i)))
   end do

   call hold_speak()
   call short_report()
   if (lines /= ' ') call make_lines()
   if (corners /= ' ') call make_corners()
   if (patch /= ' ') call make_patch()
   if (size_name /= ' ' .and. have_need) call make_size()
   if (thin /= ' ') call make_thin()
   call done_line('COMPUTE plc_check', t0)
   if ((nprob > 0 .or. notfit) .and. .not. is_verbose()) &
      call to_writloga('All the numbers of the checks:')
   call hold_end(nprob > 0 .or. notfit)
   call summary_add('plc_check', nprob == 0 .and. .not. notfit)
   ierror = 0

contains

   subroutine fail(text)
      character(len=*), intent(in) :: text
      call hold_speak()
      call hold_end(.true.)
      call to_writloga('ERROR compute / plc_check: '//text)
   end subroutine fail

   ! The command's words into plc, lines, corners, patch, thin (blank if
   ! not given), angle and tmin (0 if not given).
   subroutine read_command(ier)
      integer, intent(out) :: ier
      integer :: k, e
      real*8 :: v
      character(len=32) :: key, name
      ier = 1
      lines = ' '
      corners = ' '
      patch = ' '
      thin = ' '
      size_name = ' '
      tmin = 0.0d0
      hceil = 0.0d0
      hfloor = 0.0d0
      angle = 30.0d0
      bangle = ball_angle
      if (nwds < 3) then
         call fail('mo_plc is needed:')
         call to_writloga('  compute / plc_check / mo_plc '// &
                          '[/ lines, mo_lines]')
         call to_writloga('          [/ corners, mo_corners] '// &
                          '[/ patch, patch_name]')
         call to_writloga('          [/ sharp_angle, angle] '// &
                          '[/ t_min, distance [/ thin, mo_thin]]')
         call to_writloga('          [/ h_ceiling, size '// &
                          '[/ h_floor, size]')
         call to_writloga('                              '// &
                          '[/ ball_size, size_name]]')
         return
      end if
      if (msgtype(3) /= 3) then
         call fail('mo_plc must be a mesh object name')
         return
      end if
      call cmo_get_name(current, e)
      plc = cmsgin(3)
      k = 4
      do while (k <= nwds)
         if (msgtype(k) /= 3) then
            call fail('a number where a keyword should be')
            return
         end if
         key = cmsgin(k)
         select case (key)
         case ('lines', 'corners', 'patch', 'thin', 'ball_size')
            ! a name follows
            name = ' '
            if (k < nwds) then
               if (msgtype(k + 1) == 3) name = cmsgin(k + 1)
            end if
            if (name == ' ') then
               call fail(trim(key)//' needs a name')
               return
            end if
            if (key == 'lines') lines = name
            if (key == 'corners') corners = name
            if (key == 'patch') patch = name
            if (key == 'thin') thin = name
            if (key == 'ball_size') size_name = name
         case ('sharp_angle', 't_min', 'h_ceiling', 'h_floor')
            ! a number follows
            v = 0.0d0
            if (k < nwds) then
               if (msgtype(k + 1) == 1) v = dble(imsgin(k + 1))
               if (msgtype(k + 1) == 2) v = xmsgin(k + 1)
            end if
            if (key == 't_min') then
               tmin = v
               if (tmin <= 0.0d0) then
                  call fail('t_min needs a distance, over 0')
                  return
               end if
               k = k + 2
               cycle
            end if
            if (key == 'h_ceiling') then
               hceil = v
               if (hceil <= 0.0d0) then
                  call fail('h_ceiling needs a size, over 0')
                  return
               end if
               k = k + 2
               cycle
            end if
            if (key == 'h_floor') then
               hfloor = v
               if (hfloor <= 0.0d0) then
                  call fail('h_floor needs a size, over 0')
                  return
               end if
               k = k + 2
               cycle
            end if
            angle = v
            bangle = v
            if (angle <= 0.0d0 .or. angle >= 180.0d0) then
               call fail('sharp_angle needs degrees, over 0 and under 180')
               return
            end if
         case default
            call fail('not an option: '//trim(key))
            return
         end select
         k = k + 2
      end do
      call cmo_exist(plc, e)
      if (e /= 0) then
         call fail('no mesh object '//trim(plc))
         return
      end if
      if (lines == plc .or. corners == plc) then
         call fail('lines or corners would replace '//trim(plc))
         return
      end if
      if (lines /= ' ' .and. lines == corners) then
         call fail('lines and corners need two names')
         return
      end if
      if (thin /= ' ' .and. tmin <= 0.0d0) then
         call fail('thin needs t_min')
         return
      end if
      if (thin /= ' ' .and. (thin == plc .or. thin == lines .or. &
                             thin == corners)) then
         call fail('thin needs a name of its own')
         return
      end if
      if (hceil > 0.0d0 .and. bangle > turn) then
         call fail('with h_ceiling, sharp_angle can be up to 50 degrees')
         return
      end if
      if (hfloor > 0.0d0 .and. hfloor >= hceil) then
         call fail('h_floor needs h_ceiling, and must be under it')
         return
      end if
      if (size_name /= ' ' .and. hceil <= 0.0d0) then
         call fail('ball_size needs h_ceiling')
         return
      end if
      if (size_name /= ' ' .and. size_name == patch) then
         call fail('patch and ball_size need two names')
         return
      end if
      if (patch /= ' ') then
         call att_name_ok('patch', patch, 'VINT', 'whole numbers', e)
         if (e /= 0) return
      end if
      if (size_name /= ' ') then
         call att_name_ok('ball_size', size_name, 'VDOUBLE', 'numbers', e)
         if (e /= 0) return
      end if
      ier = 0
   end subroutine read_command

   ! name, for the keyword key, may be a new attribute of mo_plc, or one of
   ! this type per cell that is there already (kind: the type in words),
   ! but not one the mesh object needs.
   subroutine att_name_ok(key, name, atype, kind, ier)
      character(len=*), intent(in) :: key, name, atype, kind
      integer, intent(out) :: ier
      integer :: ind, e
      character(len=32) :: ctype, crank, clen, cinter, cpers, cio
      ier = 1
      select case (name)
      case ('itettyp', 'itetoff', 'jtetoff', 'itet', 'jtet', &
            'itetclr0', 'itetclr1')
         call fail(key//' would write over '//trim(name))
         return
      end select
      call cmo_get_attparam(name, plc, ind, ctype, crank, clen, &
                            cinter, cpers, cio, e)
      if (e == 0) then
         if (ctype /= atype .or. crank /= 'scalar' .or. &
             clen /= 'nelements') then
            call fail(trim(name)//' is there already, and is not '// &
                      kind//' per cell')
            return
         end if
      end if
      ier = 0
   end subroutine att_name_ok

   ! ---- the parts of the report

   ! One more kind of problem, for the end of the report.
   ! The short report: each check with OK or LOOK, the materials, the
   ! feature lines. The numbers and places follow only if a check is not
   ! OK (or with mode / verbose / on).
   subroutine short_report()
      integer :: m, k, no, nnote
      character(len=24) :: w(3)
      character(len=16) :: note
      logical :: thick
      no = count(s%eopen)
      call verdict('  no flat or double triangles, no loose or double '// &
                   'vertices', nbad(1))
      if (s%labels) then
         write (ln, '(a,i0,a)') '  closed around every material: ', no, &
            ' open edges'
      else
         write (ln, '(a,i0,a)') '  closed: ', no, ' open edges'
      end if
      call verdict(ln, nbad(2))
      if (s%labels) then
         call verdict('  the materials on both sides of the triangles '// &
                      'agree', nbad(3))
      else
         call verdict('  the triangles are turned the same way', nbad(3))
      end if
      write (ln, '(a,i0,a)') '  triangles that cross or touch: ', ncross, &
         ' pairs'
      call verdict(ln, nbad(4))
      nnote = 0
      if (least_edge > 0) then
         ln = '  smallest angle between two triangles: '// &
              trim(num_short(least, 3))//' degrees'
         if (least >= sharp_note) then
            call line_ok(trim(ln), 'OK')
         else
            call line_ok(trim(ln), 'NOTE')
            nnote = nnote + 1
            call place(middle(least_edge), 'triangles', least_tri(1), &
                       least_tri(2))
            call to_writloga('      (a sharp wedge, or a fold: cells '// &
                             'get very small there)')
         end if
      end if
      if (tmin > 0.0d0) then
         k = 0
         if (notfit) k = 1
         call verdict('  condition: nothing is thinner, closer, or '// &
                      'shorter than t_min, '//trim(num_short(tmin, 6)), k)
      end if
      if (hceil > 0.0d0) call report_balls(nnote)
      note = ' '
      if (nnote > 0) write (note, '(a,i0,a)') ', with ', nnote, ' note'
      if (nnote > 1) note = trim(note)//'s'
      if (.not. s%labels) then
         call to_writloga('  '//trim(plc)//' has no itetclr0 and '// &
                          'itetclr1: the materials are not checked')
         if (nbad(1) + nbad(2) == 0) &
            call to_writloga('  Try: compute / plc_labels / '// &
                             trim(plc)//' sets them')
      else
         thick = allocated(thk)
         if (thick) call to_writloga(repeat(' ', 31)// &
                                 'thickness (the largest ball that fits)')
         ln = '    material          volume'
         if (thick) ln(29:) = '       least      median     largest'
         call to_writloga(ln)
         do m = 1, ubound(volm, 1)
            if (.not. havem(m)) cycle
            if (s%nopen(m) > 0) then
               write (ln, '(i12,a16)') m, 'not closed'
            else
               write (ln, '(i12,es16.6)') m, volm(m)
               if (volm(m) < 0.0d0) ln = trim(ln)//'  inside out'
            end if
            if (thick) then
               w = '-'
               if (thk(1, m) >= 0.0d0) &
                  w = [(num_short(thk(k, m), 4), k=1, 3)]
               write (ln(29:), '(3a12)') (adjustr(w(k)(1:12)), k=1, 3)
            end if
            call to_writloga(ln)
         end do
      end if
      write (ln, '(a,i0,a,i0,a)') '  turns of more than '// &
         trim(num_short(angle, 4))//' degrees: ', nline, &
         ' feature lines, ', ncorner, ' corners'
      call to_writloga(ln)
      call to_writloga(' ')
      if (nprob == 0 .and. .not. notfit) then
         if (tmin > 0.0d0) then
            call to_writloga('  RESULT: GOOD, fit to mesh'//trim(note))
         else
            call to_writloga('  RESULT: GOOD, no problem found'// &
                             trim(note))
         end if
         return
      end if
      ln = ' '
      do k = 1, nprob
         if (k > 1) ln = trim(ln)//','
         ln = trim(ln)//' '//trim(problems(k))
      end do
      if (notfit) then
         if (nprob > 0) ln = trim(ln)//','
         ln = trim(ln)//' thin or close places'
      end if
      call to_writloga('  RESULT: NOT fit to mesh:'//trim(ln))
      if (nprob == 0) then
         call to_writloga('  Try: condition / thin_units with this '// &
                          't_min on the model, or a smaller t_min')
      end if
   end subroutine short_report

   ! h_ceiling: the first round of createpts / conforming_voronoi. The
   ! surface is read again, for its sharp_angle can be another one. If
   ! createpts would stop, that is a problem.
   subroutine count_balls()
      type(surface_t) :: sb
      type(need_t) :: nd
      type(sample_t) :: sp
      logical :: fl
      integer :: k, p
      real*8 :: r
      fball = 0
      call surface_read(plc, sb, why, quads)
      call surface_edges(sb)
      call surface_features(sb, bangle)
      call tell_start()
      call sample_surface(sb, hceil, .false., hfloor, 1_8, smp, full, need)
      call cvor_free()
      have_need = .true.
      ! what a floor would save, if there is something to save: the largest
      ! floor first, for it is the quickest. Not if things touch
      if (hfloor <= 0.0d0 .and. smp%small == 0 .and. (full .or. &
          need%nplace > 0 .or. need%rmed < far_smaller*hceil)) then
         do k = size(floors), 1, -1
            ! two digits are enough for a floor
            r = hceil/floors(k)
            p = floor(log10(r)) - 1
            fsize(k) = nint(r/10.0d0**p)*10.0d0**p
            call sample_surface(sb, hceil, .false., fsize(k), 1_8, sp, fl, &
                                nd)
            call cvor_free()
            if (fl) exit
            fball(k) = nd%nball
         end do
      end if
      if (.not. full) return
      call problem('createpts would stop')
   end subroutine count_balls

   ! The balls in the short report; nnote: one more, if there are places
   ! where many of them are.
   subroutine report_balls(nnote)
      integer, intent(inout) :: nnote
      integer :: k
      if (.not. have_need) then
         call to_writloga('  balls for the cells: not counted; they need '// &
                          'a surface with materials')
         call to_writloga('      and without a problem')
         return
      end if
      ln = '  balls for cells of h_ceiling '//trim(num_short(hceil, 6))
      if (hfloor > 0.0d0) &
         ln = trim(ln)//', h_floor '//trim(num_short(hfloor, 6))
      write (ln, '(a,i0)') trim(ln)//': ', need%nball
      if (full) then
         call line_ok(trim(ln), 'LOOK')
      else if (need%nplace > 0) then
         call line_ok(trim(ln), 'NOTE')
         nnote = nnote + 1
      else
         call line_ok(trim(ln), 'OK')
      end if
      call to_writloga('      radius: largest '// &
                       trim(num_short(need%rmax, 3))//', half are under '// &
                       trim(num_short(need%rmed, 3))//', smallest '// &
                       trim(num_short(need%rmin, 3)))
      if (need%nplace == 0 .and. need%rmed < far_smaller*hceil .and. &
          .not. full) call to_writloga('      (thin parts, bends, or '// &
                           'edges ask for far smaller cells than that)')
      do k = 1, need%nplace
         write (ln, '(i9,a,3es14.6)') &
            nint(100.0d0*dble(need%n(k))/dble(need%nball)), &
            '% of them are at', need%x(:, k)
         call to_writloga(ln)
         if (need%pair(1, k) > 0) call to_writloga('           '// &
            trim(near_text(need%pair(:, k), need%apart(k))))
      end do
      do k = 1, size(floors)
         if (fball(k) == 0) cycle
         write (ln, '(a,a12,i12,a)') '      with h_floor ', &
            num_short(fsize(k), 2), fball(k), ' balls'
         call to_writloga(ln)
      end do
      if (.not. full) return
      if (smp%small == 0) then
         write (ln, '(a,i0,a)') '      more than ', max_balls, &
            ' balls: createpts stops there'
         call to_writloga(ln)
      else
         write (ln, '(a,3es14.6)') '      createpts stops at', smp%xmin
         call to_writloga(ln)
         if (smp%small == 2) call to_writloga('      '// &
            trim(near_text(smp%pair, smp%apart)))
      end if
   end subroutine report_balls

   ! How near the two triangles are to each other: the angle between them
   ! at a common edge; if they have none, the distance d.
   function near_text(pair, d) result(text)
      integer, intent(in) :: pair(2)
      real*8, intent(in) :: d
      character(len=100) :: text
      integer :: j, k, m, v(3), n
      real*8 :: e(3), a(3), b(3)
      n = 0
      do j = 1, 3
         if (.not. any(s%tri(:, pair(2)) == s%tri(j, pair(1)))) cycle
         n = n + 1
         v(n) = s%tri(j, pair(1))
      end do
      write (text, '(a,i0,a,i0)') 'triangles ', pair(1), ' and ', pair(2)
      if (n < 2) then
         text = trim(text)//' are '//trim(num_short(d, 3))//' apart'
         if (n == 1) text = trim(text)//', near their common vertex'
         return
      end if
      ! both third vertices, seen along the common edge
      k = sum(s%tri(:, pair(1))) - v(1) - v(2)
      m = sum(s%tri(:, pair(2))) - v(1) - v(2)
      e = point(v(2)) - point(v(1))
      e = e/norm2(e)
      a = cross(e, point(k) - point(v(1)))
      b = cross(e, point(m) - point(v(1)))
      text = trim(text)//' have '// &
             trim(num_short(atan2(norm2(cross(a, b)), &
                                  dot_product(a, b))*180.0d0/pi, 3))// &
             ' degrees between them'
   end function near_text

   subroutine verdict(text, bad)
      character(len=*), intent(in) :: text
      integer, intent(in) :: bad
      if (bad == 0) then
         call line_ok(text, 'OK')
      else
         call line_ok(text, 'LOOK')
      end if
   end subroutine verdict

   subroutine problem(text)
      character(len=*), intent(in) :: text
      nprob = nprob + 1
      problems(nprob) = text
   end subroutine problem

   ! "  text: n"
   subroutine count_line(text, n)
      character(len=*), intent(in) :: text
      integer, intent(in) :: n
      write (ln, '(4x,a,a,i0)') text, ': ', n
      call to_writloga(ln)
   end subroutine count_line

   ! "      at x y z, text a b": one place
   subroutine place(p, text, a, b)
      real*8, intent(in) :: p(3)
      character(len=*), intent(in) :: text
      integer, intent(in) :: a, b
      if (b > 0) then
         write (ln, '(6x,a,3es14.6,a,i0,a,i0)') 'at', p, ', '//text// &
            ' ', a, ' and ', b
      else
         write (ln, '(6x,a,3es14.6,a,i0)') 'at', p, ', '//text//' ', a
      end if
      call to_writloga(ln)
   end subroutine place

   ! the middle of edge k
   function middle(k) result(p)
      integer, intent(in) :: k
      real*8 :: p(3)
      p = 0.5d0*(point(s%ev(1, k)) + point(s%ev(2, k)))
   end function middle

   ! vertex v
   function point(v) result(p)
      integer, intent(in) :: v
      real*8 :: p(3)
      p = [s%x(v), s%y(v), s%z(v)]
   end function point

   ! 3. Triangles of zero area (noarea), the same triangle twice,
   ! vertices at the same place, vertices on no triangle.
   subroutine check_geometry()
      integer :: j, k, q, r, n, t, w, nz, nd, ns, nu, bad(nshow)
      integer :: other(nshow)
      real*8 :: a(3), b(3), c(3), side, d
      logical, allocatable :: used(:)
      integer, allocatable :: vtx(:, :), id(:), skip(:)
      type(tree_t) :: t1
      call to_writloga('  geometry')

      ! the height over the longest side against that side
      allocate (noarea(s%nf))
      nz = 0
      do j = 1, s%nf
         a = point(s%tri(2, j)) - point(s%tri(1, j))
         b = point(s%tri(3, j)) - point(s%tri(1, j))
         c = b - a
         side = max(sum(a*a), sum(b*b), sum(c*c))
         noarea(j) = norm2(cross(a, b)) <= flat*side
         if (.not. noarea(j)) cycle
         nz = nz + 1
         if (nz <= nshow) bad(nz) = j
      end do
      call count_line('triangles of zero area', nz)
      do j = 1, min(nz, nshow)
         call place(point(s%tri(1, bad(j))), 'triangle', bad(j), 0)
      end do
      if (nz > 0) call problem('triangles of zero area')

      ! the same three vertices again: found at the edge of the two
      ! smaller ones, where the third is the same
      nd = 0
      do k = 1, s%ne
         do q = s%eoff(k) + 2, s%eoff(k + 1)
            w = third(k, s%etri(q))
            if (w <= s%ev(2, k)) cycle
            do r = s%eoff(k) + 1, q - 1
               t = s%etri(r)
               if (third(k, t) /= w .or. t == s%etri(q)) cycle
               nd = nd + 1
               if (nd <= nshow) then
                  bad(nd) = t
                  other(nd) = s%etri(q)
               end if
               exit
            end do
         end do
      end do
      call count_line('triangles that are there twice', nd)
      do j = 1, min(nd, nshow)
         call place(point(s%tri(1, bad(j))), 'triangles', bad(j), &
                    other(j))
      end do
      if (nd > 0) call problem('triangles that are there twice')

      ! vertices on a triangle, and those on none
      allocate (used(s%nn))
      used = .false.
      do j = 1, s%nf
         used(s%tri(:, j)) = .true.
      end do

      ! the nearest other vertex of every used vertex, if it is at the
      ! same place (a k-D tree of the vertices, its own left out)
      allocate (vtx(3, s%nn), id(s%nn), skip(s%nn))
      n = 0
      do j = 1, s%nn
         if (.not. used(j)) cycle
         n = n + 1
         vtx(:, n) = j
         id(n) = n
      end do
      call tree_make(s%x, s%y, s%z, vtx(:, 1:n), id(1:n), t1, ierr)
      skip = 0
      ns = 0
      do j = 1, n
         skip(j) = j
         call tree_near(t1, point(vtx(1, j)), skip, j, &
                        same_place*s%hmean, d, t)
         if (t == 0) cycle
         ns = ns + 1
         if (ns > nshow) cycle
         bad(ns) = vtx(1, j)
         other(ns) = vtx(1, t)
      end do
      call tree_free(t1)
      call count_line('vertices at the same place as another', ns)
      do j = 1, min(ns, nshow)
         call place(point(bad(j)), 'vertices', bad(j), other(j))
      end do
      if (ns > 0) call problem('separate vertices at the same place')

      nu = count(.not. used)
      call count_line('vertices on no triangle', nu)
      if (nu > 0) call problem('vertices on no triangle')
   end subroutine check_geometry

   ! the vertex of triangle t that is not on edge k
   integer function third(k, t)
      integer, intent(in) :: k, t
      third = sum(s%tri(:, t)) - s%ev(1, k) - s%ev(2, k)
   end function third

   function cross(u, v) result(w)
      real*8, intent(in) :: u(3), v(3)
      real*8 :: w(3)
      w = [u(2)*v(3) - u(3)*v(2), u(3)*v(1) - u(1)*v(3), &
           u(1)*v(2) - u(2)*v(1)]
   end function cross

   ! 1. How many triangles meet at the edges, and where the triangles
   ! around a material (without materials: the surface) do not close.
   subroutine check_closed()
      integer :: k, m, n1, n2, n3, no
      n1 = 0
      n2 = 0
      n3 = 0
      do k = 1, s%ne
         m = s%eoff(k + 1) - s%eoff(k)
         if (m == 1) n1 = n1 + 1
         if (m == 2) n2 = n2 + 1
         if (m > 2) n3 = n3 + 1
      end do
      call to_writloga('  edges')
      write (ln, '(4x,a,i0,a,i0,a,i0)') 'on two triangles: ', n2, &
         ', on one: ', n1, ', on three or more: ', n3
      call to_writloga(ln)
      no = count(s%eopen)
      call count_line('open edges', no)
      m = 0
      do k = 1, s%ne
         if (m == nshow) exit
         if (.not. s%eopen(k)) cycle
         m = m + 1
         call place(middle(k), 'vertices', s%ev(1, k), s%ev(2, k))
      end do
      if (no > 0) call problem('open edges')
   end subroutine check_closed

   ! 2. The materials around every closed edge, and the volumes; without
   ! materials, whether the triangles are turned the same way.
   subroutine check_materials()
      integer :: k, m, n, q, mx, bad(nshow)
      real*8 :: small
      logical :: ok
      logical, allocatable :: there(:)
      real*8, allocatable :: vol(:)
      n = 0
      if (.not. s%labels) then
         call to_writloga('  materials: '//trim(plc)//' has no '// &
                          'itetclr0 and itetclr1: not checked')
         do k = 1, s%ne
            q = s%eoff(k)
            if (s%eoff(k + 1) - q /= 2) cycle
            if (s%edir(q + 1) /= s%edir(q + 2)) cycle
            n = n + 1
            if (n <= nshow) bad(n) = k
         end do
         call count_line('edges whose two triangles are turned '// &
                         'against each other', n)
         do m = 1, min(n, nshow)
            call place(middle(bad(m)), 'vertices', s%ev(1, bad(m)), &
                       s%ev(2, bad(m)))
         end do
         if (n > 0) call problem('triangles turned both ways')
         return
      end if

      call to_writloga('  materials')
      do k = 1, s%ne
         if (s%eopen(k) .or. s%eoff(k + 1) - s%eoff(k) < 2) cycle
         call around(k, small, ok)
         if (ok) cycle
         n = n + 1
         if (n <= nshow) bad(n) = k
      end do
      call count_line('edges where the materials do not agree', n)
      do m = 1, min(n, nshow)
         call place(middle(bad(m)), 'vertices', s%ev(1, bad(m)), &
                    s%ev(2, bad(m)))
      end do
      if (n > 0) call problem('materials that do not agree')

      mx = ubound(s%nopen, 1)
      allocate (vol(0:mx), there(0:mx))
      call surface_volumes(s, vol)
      there = .false.
      do k = 1, s%nf
         if (s%c0(k) > 0) there(s%c0(k)) = .true.
         if (s%c1(k) > 0) there(s%c1(k)) = .true.
      end do
      call to_writloga('    material   volume            open edges')
      n = 0
      volm = vol
      havem = there
      do m = 1, mx
         if (.not. there(m)) cycle
         if (s%nopen(m) > 0) then
            write (ln, '(i12,3x,a,i12)') m, 'not closed    ', s%nopen(m)
         else if (vol(m) < 0.0d0) then
            write (ln, '(i12,2x,es15.8,i12,a)') m, vol(m), 0, &
               '   inside out'
            n = n + 1
         else
            write (ln, '(i12,2x,es15.8,i12)') m, vol(m), 0
         end if
         call to_writloga(ln)
      end do
      if (n > 0) call problem('materials turned inside out')
   end subroutine check_materials

   ! 4. The pairs of triangles that have more in common than whole
   ! vertices or a whole edge. Triangles of zero area are left out; they
   ! are a problem already.
   subroutine check_crossing()
      real*8 :: at(3, nshow)
      integer :: m, pair(2, nshow)
      call crossing_triangles(s%x, s%y, s%z, s%tri, noarea, ncross, pair, &
                              at, ierr)
      if (ierr /= 0) then
         call fail('the search tree could not be made: crossing '// &
                   'triangles are not looked for')
         return
      end if
      call to_writloga('  crossing')
      call count_line('pairs of triangles that cross or touch', ncross)
      do m = 1, min(ncross, nshow)
         call place(at(:, m), 'triangles', pair(1, m), pair(2, m))
      end do
      if (ncross > 0) call problem('triangles that cross or touch')
   end subroutine check_crossing

   ! The thickness of each material. Every vertex with a ball in the
   ! material counts with a third of the area of the material's triangles
   ! at it.
   subroutine report_thickness()
      real*8, allocatable :: t0(:), t1(:), t(:), w(:), val(:), wt(:)
      real*8 :: u(3), v(3), a, tot, q(3), part
      real*8, parameter :: share(3) = [0.05d0, 0.5d0, 0.95d0]
      integer, allocatable :: at(:)
      integer :: k, m, n, j, e, mx
      logical, allocatable :: there(:)
      call ball_sizes(plc, s%c0, s%c1, t0, t1, e)
      if (e /= 0) return
      mx = max(maxval(s%c0), maxval(s%c1))
      allocate (t(s%nn), w(s%nn), there(0:mx))
      allocate (thk(3, mx))
      thk = -1.0d0
      there = .false.
      there(s%c0) = .true.
      there(s%c1) = .true.
      call to_writloga('  thickness of the materials (the largest ball '// &
                       'that fits)')
      call to_writloga('    material      least         5%     median'// &
                       '        95%    largest')
      do m = 1, mx
         if (.not. there(m)) cycle
         t = no_ball
         w = 0.0d0
         do k = 1, s%nf
            if (s%c0(k) == s%c1(k)) cycle
            if (s%c0(k) /= m .and. s%c1(k) /= m) cycle
            u = point(s%tri(2, k)) - point(s%tri(1, k))
            v = point(s%tri(3, k)) - point(s%tri(1, k))
            a = norm2([u(2)*v(3) - u(3)*v(2), u(3)*v(1) - u(1)*v(3), &
                       u(1)*v(2) - u(2)*v(1)])/6.0d0
            do j = 1, 3
               n = s%tri(j, k)
               w(n) = w(n) + a
               ! t0 is on the side of the smaller material
               if (min(s%c0(k), s%c1(k)) == m) then
                  t(n) = t0(n)
               else
                  t(n) = t1(n)
               end if
            end do
         end do
         val = pack(t, t < no_ball .and. w > 0.0d0)
         wt = pack(w, t < no_ball .and. w > 0.0d0)
         n = size(val)
         if (n == 0) then
            write (ln, '(i12,a)') m, '   no ball: too few vertices'
            call to_writloga(ln)
            cycle
         end if
         at = [(j, j=1, n)]
         call by_size(val, at)
         tot = sum(wt)
         part = 0.0d0
         q = val(at(n))
         k = 1
         do j = 1, n
            part = part + wt(at(j))
            do while (k <= 3)
               if (part < share(k)*tot) exit
               q(k) = val(at(j))
               k = k + 1
            end do
         end do
         write (ln, '(i12,5es11.3)') m, val(at(1)), q, val(at(n))
         call to_writloga(ln)
         thk(:, m) = [val(at(1)), q(2), val(at(n))]
      end do
   end subroutine report_thickness

   ! The numbers at in the order of v(at), the smallest first. (A merge
   ! sort.)
   recursive subroutine by_size(v, at)
      real*8, intent(in) :: v(:)
      integer, intent(inout) :: at(:)
      integer, allocatable :: a(:), b(:)
      integer :: i, j, k, m
      m = size(at)/2
      if (m == 0) return
      a = at(1:m)
      b = at(m + 1:)
      call by_size(v, a)
      call by_size(v, b)
      i = 1
      j = 1
      do k = 1, size(at)
         if (i > size(a)) then
            at(k) = b(j)
            j = j + 1
         else if (j > size(b)) then
            at(k) = a(i)
            i = i + 1
         else if (v(b(j)) < v(a(i))) then
            at(k) = b(j)
            j = j + 1
         else
            at(k) = a(i)
            i = i + 1
         end if
      end do
   end subroutine by_size

   ! Around edge k, from its first vertex to its second: the triangles
   ! sorted by their angle. small: the smallest angle between two
   ! neighbors, degrees (360 for one triangle). ok: neighbors agree on
   ! the material between them (true where that cannot be said: a
   ! triangle of zero area, or two on top of each other).
   ! pair: the two triangles with the smallest angle.
   subroutine around(k, small, ok, pair)
      integer, intent(in) :: k
      real*8, intent(out) :: small
      logical, intent(out) :: ok
      integer, intent(out), optional :: pair(2)
      real*8 :: d(3), x(3), y(3), r(3), t(3), o(3), gap, an
      real*8, allocatable :: ang(:)
      integer, allocatable :: ahead(:), behind(:), who(:)
      integer :: n, j, q, i1, m1, m2
      logical :: known
      n = s%eoff(k + 1) - s%eoff(k)
      allocate (ang(n), ahead(n), behind(n), who(n))
      ! axes across the edge: x, y and the edge's direction d are
      ! right-handed, so angles grow counterclockwise around d
      o = point(s%ev(1, k))
      d = point(s%ev(2, k)) - o
      d = d/max(norm2(d), tiny(1.0d0))
      t = [1.0d0, 0.0d0, 0.0d0]
      if (abs(d(1)) >= 0.9d0) t = [0.0d0, 1.0d0, 0.0d0]
      x = cross(d, t)
      x = x/max(norm2(x), tiny(1.0d0))
      y = cross(d, x)
      known = .true.
      do j = 1, n
         q = s%eoff(k) + j
         if (noarea(s%etri(q))) known = .false.
         r = point(third(k, s%etri(q))) - o
         an = atan2(dot_product(r, y), dot_product(r, x))
         ! a triangle that runs along the edge has its normal ahead,
         ! counterclockwise; one that runs backward, behind
         m1 = s%c0(s%etri(q))
         m2 = s%c1(s%etri(q))
         if (s%edir(q) < 0) then
            m1 = s%c1(s%etri(q))
            m2 = s%c0(s%etri(q))
         end if
         ! into its place in the sorted list
         i1 = j
         do while (i1 > 1)
            if (ang(i1 - 1) <= an) exit
            ang(i1) = ang(i1 - 1)
            ahead(i1) = ahead(i1 - 1)
            behind(i1) = behind(i1 - 1)
            who(i1) = who(i1 - 1)
            i1 = i1 - 1
         end do
         ang(i1) = an
         ahead(i1) = m1
         behind(i1) = m2
         who(i1) = s%etri(q)
      end do
      small = 360.0d0
      if (present(pair)) pair = who(1)
      ok = .true.
      do j = 1, n
         i1 = mod(j, n) + 1
         gap = ang(i1) - ang(j)
         if (j == n) gap = gap + 2.0d0*pi
         if (present(pair) .and. gap*180.0d0/pi < small) &
            pair = [who(j), who(i1)]
         small = min(small, gap*180.0d0/pi)
         if (gap < 1.0d-9) known = .false.
         if (n > 1 .and. ahead(j) /= behind(i1)) ok = .false.
      end do
      if (.not. known) ok = .true.
   end subroutine around

   ! line, nline, cvert, cnum, ncorner, amin: the feature edges at each
   ! vertex; two that go on between the same patches without a sharp
   ! bend are one line; every other vertex on a feature edge is a
   ! corner.
   subroutine find_lines()
      integer, allocatable :: off(:), at(:), lst(:), pa(:)
      integer :: n, e, a, v, m, r1, r2
      real*8 :: cb
      logical :: ok
      n = s%nedge
      cb = cos(corner_bend*pi/180.0d0) - 1.0d-10
      allocate (amin(n), line(n), pa(n), off(s%nn + 1), lst(2*n), &
                cvert(2*n), cnum(2*n))
      off = 0
      do e = 1, n
         pa(e) = e
         call around(s%fedge(e), amin(e), ok)
         do a = 1, 2
            v = s%edge(a, e)
            off(v + 1) = off(v + 1) + 1
         end do
      end do
      do v = 1, s%nn
         off(v + 1) = off(v + 1) + off(v)
      end do
      at = off
      do e = 1, n
         do a = 1, 2
            v = s%edge(a, e)
            at(v) = at(v) + 1
            lst(at(v)) = e
         end do
      end do
      ncorner = 0
      do v = 1, s%nn
         m = off(v + 1) - off(v)
         if (m == 0) cycle
         ok = m == 2
         if (ok) ok = goes_on(lst(off(v) + 1), lst(off(v) + 2), v, cb)
         if (ok) then
            r1 = root(pa, lst(off(v) + 1))
            r2 = root(pa, lst(off(v) + 2))
            if (r1 /= r2) pa(r1) = r2
         else
            ncorner = ncorner + 1
            cvert(ncorner) = v
            cnum(ncorner) = m
         end if
      end do
      call number_roots(pa, line, nline)
   end subroutine find_lines

   ! The feature edges e and f go on as one line at vertex v: about the
   ! same direction (cb: the cosine of the largest bend), and the same
   ! patches on both.
   logical function goes_on(e, f, v, cb)
      integer, intent(in) :: e, f, v
      real*8, intent(in) :: cb
      real*8 :: a(3), b(3)
      a = point(v) - point(sum(s%edge(:, e)) - v)
      b = point(sum(s%edge(:, f)) - v) - point(v)
      goes_on = dot_product(a, b) >= cb*norm2(a)*norm2(b)
      if (goes_on) goes_on = same_patches(s%fedge(e), s%fedge(f))
   end function goes_on

   ! Edges j and k lie between the same patches, each as many times.
   logical function same_patches(j, k)
      integer, intent(in) :: j, k
      integer :: n, q, p
      n = s%eoff(j + 1) - s%eoff(j)
      same_patches = s%eoff(k + 1) - s%eoff(k) == n
      if (.not. same_patches) return
      do q = 1, n
         p = s%patch(s%etri(s%eoff(j) + q))
         if (count(s%patch(s%etri(s%eoff(j) + 1:s%eoff(j) + n)) == p) &
             /= count(s%patch(s%etri(s%eoff(k) + 1:s%eoff(k) + n)) &
                      == p)) same_patches = .false.
      end do
   end function same_patches

   ! least and what goes with it. Where the surface turns by less than
   ! sharp_angle there is no feature edge, and the angle is large: only if
   ! sharp_angle is very large the other edges must be looked at, too.
   ! Triangles of zero area have no angle; they are a problem already.
   subroutine find_least()
      integer :: e, k
      real*8 :: a
      logical :: ok, all_edges
      least = 360.0d0
      least_edge = 0
      nsharp = 0
      all_edges = angle > 180.0d0 - sharp_note
      do e = 1, merge(s%ne, s%nedge, all_edges)
         k = e
         if (.not. all_edges) then
            k = s%fedge(e)
            if (amin(e) >= max(least, sharp_note)) cycle
         end if
         if (any(noarea(s%etri(s%eoff(k) + 1:s%eoff(k + 1))))) cycle
         if (all_edges) then
            call around(k, a, ok)
         else
            a = amin(e)
         end if
         if (a < sharp_note) nsharp = nsharp + 1
         if (a >= least) cycle
         least = a
         least_edge = k
      end do
      if (least_edge > 0) call around(least_edge, least, ok, least_tri)
   end subroutine find_least

   ! How many patches, lines and corners, and the smallest angle.
   subroutine report_features()
      integer :: k
      write (ln, '(a,f7.2,a)') '  features, turns of more than', angle, &
         ' degrees'
      call to_writloga(ln)
      write (ln, '(4x,a,i0,a,i0,a,i0,a,i0)') 'patches: ', s%npatch, &
         ', feature lines: ', nline, ' (', s%nedge, &
         ' edges), corners: ', ncorner
      call to_writloga(ln)
      if (s%nedge == 0) return
      k = minloc(amin, 1)
      write (ln, '(4x,a,f7.2,a)') 'smallest angle between triangles '// &
         'at a feature line:', amin(k), ' degrees'
      call to_writloga(ln)
      call place(middle(s%fedge(k)), 'vertices', s%edge(1, k), &
                 s%edge(2, k))
      if (nsharp == 0) return
      write (ln, '(4x,a,i0)') 'edges with an angle under 10 degrees: ', &
         nsharp
      call to_writloga(ln)
   end subroutine report_features

   ! What is too close or too short: the worst places, and "Fit to mesh"
   ! or not.
   subroutine report_thin()
      integer :: j, k, l, ns
      logical, allocatable :: done(:)
      character(len=40) :: a, b
      write (ln, '(a,es11.4)') '  is anything thinner, closer or '// &
         'shorter than', tmin
      call to_writloga(ln)
      write (ln, '(4x,a,i0,a,f8.3,a)') 'places that are too close: ', &
         th%np, ',', 100.0d0*th%share, ' % of the surface'
      call to_writloga(ln)
      ! the largest first, and of the same size the smallest gap
      allocate (done(max(th%np, nline)))
      done = .false.
      do j = 1, min(th%np, nworst)
         l = 0
         do k = 1, th%np
            if (done(k)) cycle
            if (l == 0) l = k
            if (th%parea(k) > th%parea(l)) l = k
            if (th%parea(k) == th%parea(l) .and. &
                th%gap(th%pmin(k)) < th%gap(th%pmin(l))) l = k
         end do
         done(l) = .true.
         k = th%pmin(l)
         call around_group(th%pair(1, k), a)
         call around_group(th%pair(2, k), b)
         write (ln, '(6x,a,3es14.6,a,es9.2)') 'at', th%x(:, k), &
            ', gap', th%gap(k)
         call to_writloga(ln)
         write (ln, '(8x,4a,es9.2)') trim(a), ' to ', trim(b), &
            ', area', th%parea(l)
         if (th%popen(l) >= 0.0d0) &
            write (ln, '(8x,4a,es9.2,a,f6.2,a)') trim(a), ' to ', &
            trim(b), ', area', th%parea(l), ', open at', th%popen(l), &
            ' deg'
         call to_writloga(ln)
      end do
      ns = count(th%length < tmin)
      call count_line('feature lines that are too short', ns)
      done = .false.
      do j = 1, min(ns, nworst)
         l = 0
         do k = 1, nline
            if (done(k)) cycle
            if (l == 0) l = k
            if (th%length(k) < th%length(l)) l = k
         end do
         done(l) = .true.
         call around_group(s%npatch + l, a)
         write (ln, '(6x,a,3es14.6,a,es9.2)') 'at', th%mid(:, l), &
            ', length', th%length(l)
         call to_writloga(ln)
         call to_writloga('        '//trim(a))
      end do
      if (th%np + ns == 0) then
         call to_writloga('  Fit to mesh.')
      else
         call to_writloga('  NOT fit to mesh.')
         notfit = .true.
      end if
   end subroutine report_thin

   ! "surface 1|2" or "line 0|1|2": what group g is (a patch, then the
   ! lines), and the materials there, up to six
   subroutine around_group(g, text)
      integer, intent(in) :: g
      character(len=*), intent(out) :: text
      character(len=12) :: one
      integer :: mats(6), n, k, q, m, i1, q1, q2
      text = 'surface'
      if (g > s%npatch) text = 'line'
      if (.not. s%labels) return
      ! the triangles to ask: one of the patch, or those on an edge of
      ! the line
      if (g <= s%npatch) then
         k = findloc(s%patch, g, 1)
         q1 = k
         q2 = k
      else
         k = s%fedge(findloc(line, g - s%npatch, 1))
         q1 = s%eoff(k) + 1
         q2 = s%eoff(k + 1)
      end if
      n = 0
      do q = 2*q1, 2*q2 + 1
         k = q/2
         if (g > s%npatch) k = s%etri(k)
         m = s%c0(k)
         if (mod(q, 2) == 1) m = s%c1(k)
         if (n == 6 .or. any(mats(1:n) == m)) cycle
         ! into its place in the sorted list
         i1 = n + 1
         do while (i1 > 1)
            if (mats(i1 - 1) < m) exit
            mats(i1) = mats(i1 - 1)
            i1 = i1 - 1
         end do
         mats(i1) = m
         n = n + 1
      end do
      do k = 1, n
         write (one, '(i0)') mats(k)
         if (k == 1) text = trim(text)//' '//one
         if (k > 1) text = trim(text)//'|'//one
      end do
   end subroutine around_group

   ! ---- the mesh objects

   ! A new mesh object of nv vertices and nc cells (replaced if there),
   ! of LaGriT's cell type kind; it becomes the current one.
   subroutine new_object(name, kind, nv, nc)
      character(len=*), intent(in) :: name, kind
      integer, intent(in) :: nv, nc
      integer :: e
      call cmo_exist(name, e)
      if (e == 0) call dotask('cmo/delete/'//trim(name)//' ; finish', e)
      call dotask('cmo/create/'//trim(name)//'///'//kind// &
                  ' ; finish', e)
      call cmo_set_info('nnodes', name, nv, 1, 1, e)
      call cmo_set_info('nelements', name, nc, 1, 1, e)
      call cmo_newlen(name, e)
   end subroutine new_object

   ! an attribute for the mesh object name
   subroutine add(name, what, kind, length)
      character(len=*), intent(in) :: name, what, kind, length
      integer :: e
      call dotask('cmo/addatt/'//trim(name)//'/'//trim(what)//'/'// &
                  kind//'/scalar/'//length// &
                  '/linear/permanent/ /0 ; finish', e)
   end subroutine add

   ! the mesh object that was current before is again
   subroutine put_back()
      integer :: e
      call dotask('cmo/select/'//trim(current)//' ; finish', e)
   end subroutine put_back

   ! mo_lines: the feature edges as line cells; only their vertices
   subroutine make_lines()
      pointer (ipx, xl), (ipy, yl), (ipz, zl), (ipi, imtl)
      pointer (ipt, itet), (ipo, itetoff), (ipj, jtetoff)
      pointer (ipk, itettyp), (ipc, itetclr)
      pointer (ipn, nfacets), (ipl, idline), (ipa, angl)
      real*8 :: xl(*), yl(*), zl(*), angl(*)
      integer :: imtl(*), itet(*), itetoff(*), jtetoff(*), itettyp(*), &
                 itetclr(*), nfacets(*), idline(*)
      integer, allocatable :: new(:)
      integer :: e, a, v, nv, ilen, ityp, ier
      ! the vertices on feature edges, numbered in mo_plc's order
      allocate (new(s%nn))
      new = 0
      do e = 1, s%nedge
         new(s%edge(:, e)) = 1
      end do
      nv = 0
      do v = 1, s%nn
         if (new(v) == 0) cycle
         nv = nv + 1
         new(v) = nv
      end do
      call hf_quiet(1_8)
      call new_object(lines, 'line', nv, s%nedge)
      call add(lines, 'nfacets', 'VINT', 'nelements')
      call add(lines, 'id_line', 'VINT', 'nelements')
      call add(lines, 'min_angle', 'VDOUBLE', 'nelements')
      ! the pointers after every addatt (attributes may move memory)
      call cmo_get_info('xic', lines, ipx, ilen, ityp, ier)
      call cmo_get_info('yic', lines, ipy, ilen, ityp, ier)
      call cmo_get_info('zic', lines, ipz, ilen, ityp, ier)
      call cmo_get_info('imt1', lines, ipi, ilen, ityp, ier)
      call cmo_get_info('itet', lines, ipt, ilen, ityp, ier)
      call cmo_get_info('itetoff', lines, ipo, ilen, ityp, ier)
      call cmo_get_info('jtetoff', lines, ipj, ilen, ityp, ier)
      call cmo_get_info('itettyp', lines, ipk, ilen, ityp, ier)
      call cmo_get_info('itetclr', lines, ipc, ilen, ityp, ier)
      call cmo_get_info('nfacets', lines, ipn, ilen, ityp, ier)
      call cmo_get_info('id_line', lines, ipl, ilen, ityp, ier)
      call cmo_get_info('min_angle', lines, ipa, ilen, ityp, ier)
      do v = 1, s%nn
         if (new(v) == 0) cycle
         xl(new(v)) = s%x(v)
         yl(new(v)) = s%y(v)
         zl(new(v)) = s%z(v)
         imtl(new(v)) = 1
      end do
      do e = 1, s%nedge
         ! cell type 2 is a line (local_element.h, ifelmlin)
         itettyp(e) = 2
         itetoff(e) = 2*(e - 1)
         jtetoff(e) = 2*(e - 1)
         do a = 1, 2
            itet(2*(e - 1) + a) = new(s%edge(a, e))
         end do
         itetclr(e) = 1
         v = s%fedge(e)
         nfacets(e) = s%eoff(v + 1) - s%eoff(v)
         idline(e) = line(e)
         angl(e) = amin(e)
      end do
      if (s%nedge > 0) call geniee_cmo(lines)
      call put_back()
      call hf_quiet(0_8)
      write (ln, '(a,i0,a)') '  '//trim(lines)//': ', s%nedge, &
         ' line cells, the feature edges'
      call to_writloga(ln)
   end subroutine make_lines

   ! mo_corners: the corners as points
   subroutine make_corners()
      pointer (ipx, xc), (ipy, yc), (ipz, zc), (ipi, imtc), (ipn, nl)
      real*8 :: xc(*), yc(*), zc(*)
      integer :: imtc(*), nl(*)
      integer :: j, ilen, ityp, ier
      call hf_quiet(1_8)
      call new_object(corners, 'tet', ncorner, 0)
      call add(corners, 'nlines', 'VINT', 'nnodes')
      call cmo_get_info('xic', corners, ipx, ilen, ityp, ier)
      call cmo_get_info('yic', corners, ipy, ilen, ityp, ier)
      call cmo_get_info('zic', corners, ipz, ilen, ityp, ier)
      call cmo_get_info('imt1', corners, ipi, ilen, ityp, ier)
      call cmo_get_info('nlines', corners, ipn, ilen, ityp, ier)
      do j = 1, ncorner
         xc(j) = s%x(cvert(j))
         yc(j) = s%y(cvert(j))
         zc(j) = s%z(cvert(j))
         imtc(j) = 1
         nl(j) = cnum(j)
      end do
      call put_back()
      call hf_quiet(0_8)
      write (ln, '(a,i0,a)') '  '//trim(corners)//': ', ncorner, &
         ' points, the corners'
      call to_writloga(ln)
   end subroutine make_corners

   ! mo_thin: the points that are too close, then one for each feature
   ! line that is too short (no attribute "area": that is a keyword of
   ! cmo / addatt)
   subroutine make_thin()
      pointer (ipx, xt), (ipy, yt), (ipz, zt), (ipi, imtt)
      pointer (ipg, gap), (ipo, opens), (ipa, area), (ipl, idp)
      real*8 :: xt(*), yt(*), zt(*), gap(*), opens(*), area(*)
      integer :: imtt(*), idp(*)
      integer :: j, k, ilen, ityp, ier
      call hf_quiet(1_8)
      call new_object(thin, 'tet', th%n + count(th%length < tmin), 0)
      call add(thin, 'gap', 'VDOUBLE', 'nnodes')
      call add(thin, 'opens_at', 'VDOUBLE', 'nnodes')
      call add(thin, 'surf_area', 'VDOUBLE', 'nnodes')
      call add(thin, 'id_place', 'VINT', 'nnodes')
      call cmo_get_info('xic', thin, ipx, ilen, ityp, ier)
      call cmo_get_info('yic', thin, ipy, ilen, ityp, ier)
      call cmo_get_info('zic', thin, ipz, ilen, ityp, ier)
      call cmo_get_info('imt1', thin, ipi, ilen, ityp, ier)
      call cmo_get_info('gap', thin, ipg, ilen, ityp, ier)
      call cmo_get_info('opens_at', thin, ipo, ilen, ityp, ier)
      call cmo_get_info('surf_area', thin, ipa, ilen, ityp, ier)
      call cmo_get_info('id_place', thin, ipl, ilen, ityp, ier)
      do j = 1, th%n
         xt(j) = th%x(1, j)
         yt(j) = th%x(2, j)
         zt(j) = th%x(3, j)
         imtt(j) = 1
         gap(j) = th%gap(j)
         opens(j) = th%open(j)
         area(j) = th%area(j)
         idp(j) = th%place(j)
      end do
      j = th%n
      do k = 1, nline
         if (th%length(k) >= tmin) cycle
         j = j + 1
         xt(j) = th%mid(1, k)
         yt(j) = th%mid(2, k)
         zt(j) = th%mid(3, k)
         imtt(j) = 1
         gap(j) = th%length(k)
         opens(j) = -1.0d0
         area(j) = 0.0d0
         idp(j) = 0
      end do
      call put_back()
      call hf_quiet(0_8)
      write (ln, '(a,i0,a)') '  '//trim(thin)//': ', j, &
         ' points, where it is too close or too short'
      call to_writloga(ln)
   end subroutine make_thin

   ! the cell attribute patch of mo_plc
   subroutine make_patch()
      pointer (ipp, idp)
      integer :: idp(*)
      integer :: ilen, ityp, ind, ier
      character(len=32) :: ctype, crank, clen, cinter, cpers, cio
      call hf_quiet(1_8)
      call cmo_get_attparam(patch, plc, ind, ctype, crank, clen, &
                            cinter, cpers, cio, ier)
      if (ier /= 0) call add(plc, patch, 'VINT', 'nelements')
      call put_back()
      call hf_quiet(0_8)
      call cmo_get_info(patch, plc, ipp, ilen, ityp, ier)
      do i = 1, s%nf
         idp(i) = s%patch(i)
      end do
      write (ln, '(a,i0,a)') '  '//trim(plc)//' '//trim(patch)//': ', &
         s%npatch, ' patches'
      call to_writloga(ln)
   end subroutine make_patch

   ! the radius of the smallest ball on each triangle as the cell
   ! attribute size_name of mo_plc
   subroutine make_size()
      pointer (ipr, rad)
      real*8 :: rad(*)
      integer :: ilen, ityp, ind, ier
      character(len=32) :: ctype, crank, clen, cinter, cpers, cio
      call hf_quiet(1_8)
      call cmo_get_attparam(size_name, plc, ind, ctype, crank, clen, &
                            cinter, cpers, cio, ier)
      if (ier /= 0) call add(plc, size_name, 'VDOUBLE', 'nelements')
      call put_back()
      call hf_quiet(0_8)
      call cmo_get_info(size_name, plc, ipr, ilen, ityp, ier)
      rad(1:s%nf) = need%size
      call to_writloga('  '//trim(plc)//' '//trim(size_name)// &
                       ': the radius of the smallest ball on each triangle')
   end subroutine make_size

end subroutine plc_check
