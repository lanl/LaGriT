!-----------------------------------------------------------------------
! cv_dual_options: the run options, as keyword / value pairs.
!
! One keyword set for every front end. The standalone program passes
! its command line with the leading '-' removed; the LaGriT command
! will pass its tokens. Pairs may come in any order; the last one
! given wins (outputs add up). Written in LaGriT decks as
!
!   cv_dual / stor, out.stor / zero_area, keep / compress, off
!
! keyword    value              default   meaning
! stor       file               (*)       FEHM .stor
! uge        file                         PFLOTRAN .uge
! tough      file                         TOUGH MESH (tough2: the
!                                         same)
! zero_area  remove | keep      remove    remove: zero-area connections
!                                         are left out of every file;
!                                         keep: the matrix has one
!                                         connection per mesh edge
! zero_tol   number >= 0        1e-12     a connection is zero-area if
!                                         |A| <= zero_tol d^2 (tets),
!                                         |A| <= zero_tol d (triangles)
! compress   on | off           on        .stor: each distinct A/d
!                                         value written once
! cv         voronoi | median | voronoi   where each cell's dual
!            blend | hybrid                points go (cv_dual_policy):
!                                         circumcenters; centroids;
!                                         one alpha everywhere; per
!                                         cell, toward the centroid
!                                         only as far as needed
! alpha      number in [0, 1]             cv blend: 1 = Voronoi,
!                                         0 = median (required there,
!                                         refused with other cv)
! hybrid_tol number >= 0        0         how negative a coefficient
!                                         may stay, relative to the
!                                         sum of |its pieces|
! alpha_min  number in [0, 1]   0         the lowest alpha the hybrid
!                                         may give a cell
! hybrid_iter integer >= 1      100       limit on stage B passes
!            (hybrid_tol, alpha_min, hybrid_iter: cv hybrid only)
! paraview   root                         ParaView files: ROOT.pvd,
!                                         ROOT_mesh.vtu, ROOT_cells.vtu,
!                                         ROOT_negative.vtu (if any),
!                                         ROOT_faces.vtu (if asked)
! paraview_mesh on | off        on        off: no ROOT_mesh.vtu (the
!                                         triangles or tets)
! paraview_faces on | off       off       write ROOT_faces.vtu (tets)
! paraview_subset all | boundary | flagged | material N |
!            box x1 y1 z1 x2 y2 z2   all  the vertices that get a cell
!                                         (flagged: a negative
!                                         coefficient, or a cell with
!                                         alpha < 1)
! vtu_format binary | ascii     binary    appended raw data or text
! vtu_layout new | legacy       new       VTK's polyhedron layout:
!                                         new (ParaView 6), legacy
!                                         (ParaView 5, older readers)
! matrix     file                         ParaView file of the matrix:
!                                         a point per .stor entry at
!                                         (j, -i) (cv_dual_matrix)
! matrix_bins integer >= 1                 also an N x N image of the
!                                         matrix, FILE.vti (matrix only)
! alpha_file file                         ParaView file of the mesh
!                                         with alpha and stage per
!                                         cell (cv_dual_write_vtu)
! exclude    N [N ...]                    the materials (imt1) whose
!                                         vertices are not written in
!                                         the stor, uge and tough files
!                                         (the ghost generators of a
!                                         conforming Voronoi mesh): the
!                                         coefficients are computed on
!                                         the whole mesh, then those
!                                         vertices and every connection
!                                         to them are left out; the
!                                         others keep their order,
!                                         numbered 1, 2, ...
! outside_area file                       each boundary vertex's
!                                         vector area: the boundary
!                                         part of its control volume
!                                         (cv_dual_boundary)
! delaunay_tol number >= 0      1e-10     a facet violates Delaunay
!                                         when delta/L < -delaunay_tol
!                                         (cv_dual_delaunay)
! delaunay_fatal number >= 0    1e-2      slightly not Delaunay
!                                         (-delaunay_fatal <= delta/L
!                                         < -delaunay_tol) is a
!                                         warning; beyond it, fatal
!                                         (raised to delaunay_tol if
!                                         below it)
! violations file               violations.vtu  the flagged facets,
!                                         written when there are any
! check_only on | off           off       on: check the mesh and stop;
!                                         no coefficient files
! report     file                         a copy of the screen summary
! timing     on | off           off       development only: the time
!                                         of each step and peak memory
!                                         (cv_dual_timing)
!
! (*) with no output keyword (nor outside_area): stor voronoi.stor.
!
! lanl/voronoi's options are also accepted, as before:
!   type fehm|pflotran|tough (or tough2), o FILE (one output),
!   compress with no
!   value (= on).
!-----------------------------------------------------------------------
module cv_dual_options
   use cv_dual_kinds, only: rk
   use cv_dual_log, only: errmsg
   implicit none
   private
   public :: options_t, parse_options, option_keywords, lowercase, &
             bins_name, all_settings, policy_word, is_keyword

   integer, parameter :: lpath = 1024
   integer, parameter :: maxout = 16

   type :: options_t
      character(len=lpath) :: mesh = ' '
      integer :: nout = 0
      character(len=8) :: out_type(maxout) = ' '
      character(len=lpath) :: out_file(maxout) = ' '
      logical :: zero_keep = .false.
      real(rk) :: zero_tol = 1.0e-12_rk
      logical :: compress = .true.
      character(len=16) :: cv = 'voronoi'
      real(rk) :: alpha = -1.0_rk          ! < 0: not given
      real(rk) :: hybrid_tol = 0.0_rk
      real(rk) :: alpha_min = 0.0_rk
      integer :: hybrid_iter = 100
      character(len=lpath) :: alpha_file = ' '
      character(len=lpath) :: outside_area = ' '
      logical :: default_out = .false.     ! voronoi.stor, none named
      character(len=lpath) :: matrix = ' '
      integer :: matrix_bins = 0           ! 0: no image
      character(len=lpath) :: paraview = ' '
      logical :: paraview_faces = .false.
      logical :: paraview_mesh = .true.
      character(len=16) :: subset = 'all'
      integer :: subset_mat = 0
      real(rk) :: subset_box(6) = 0.0_rk
      logical :: vtu_binary = .true.
      logical :: vtu_legacy = .false.
      real(rk) :: delaunay_tol = 1.0e-10_rk
      real(rk) :: delaunay_fatal = 1.0e-2_rk
      character(len=lpath) :: violations = 'violations.vtu'
      logical :: check_only = .false.
      character(len=lpath) :: report = ' '
      logical :: timing = .false.
      integer :: nexclude = 0
      integer :: exclude(64) = 0
      ! exclude_force: write even when kept vertices are on the
      ! outside of the mesh (the excluded materials do not surround
      ! the model)
      logical :: exclude_force = .false.
   end type options_t

   character(len=*), parameter :: option_keywords = &
      'avs stor uge tough zero_area zero_tol compress cv '// &
      'delaunay_tol delaunay_fatal violations check_only report '// &
      'timing alpha hybrid_tol alpha_min hybrid_iter alpha_file '// &
      'paraview paraview_mesh paraview_faces paraview_subset '// &
      'vtu_format '// &
      'vtu_layout matrix matrix_bins outside_area exclude exclude_force '// &
      'type o tough2'

contains

   ! Parse tokens(1:n). ierr = 0 on success; otherwise errmsg names
   ! the token and nothing should be written.
   subroutine parse_options(tokens, n, opt, ierr)
      character(len=*), intent(in) :: tokens(:)
      integer, intent(in) :: n
      type(options_t), intent(inout) :: opt
      integer, intent(out) :: ierr

      character(len=lpath) :: key, val, legacy_type, legacy_file
      integer :: i, ios, j
      real(rk) :: x
      character(len=16) :: hyb_key
      integer :: ipt

      ierr = 0
      legacy_type = ' '
      legacy_file = ' '
      hyb_key = ' '
      i = 1
      do while (i <= n)
         key = lowercase(adjustl(tokens(i)))
         select case (trim(key))
         case ('paraview_subset')
            ! one to seven tokens: all, boundary, flagged,
            ! material N, box x1 y1 z1 x2 y2 z2
            if (i == n) then
               call bad('keyword paraview_subset needs a value')
               return
            end if
            val = lowercase(adjustl(tokens(i + 1)))
            select case (trim(val))
            case ('all', 'boundary', 'flagged')
               opt%subset = trim(val)
               i = i + 2
            case ('material')
               read (tokens(min(i + 2, n)), *, iostat=ios) j
               if (i + 2 > n .or. ios /= 0) then
                  call bad('paraview_subset material needs a '// &
                           'material number')
                  return
               end if
               opt%subset = 'material'
               opt%subset_mat = j
               i = i + 3
            case ('box')
               if (i + 7 > n) then
                  call bad('paraview_subset box needs 6 numbers: '// &
                           'x1 y1 z1 x2 y2 z2')
                  return
               end if
               do j = 1, 6
                  read (tokens(i + 1 + j), *, iostat=ios) &
                     opt%subset_box(j)
                  if (ios /= 0) then
                     call bad('paraview_subset box: '// &
                              trim(tokens(i + 1 + j))// &
                              ' is not a number')
                     return
                  end if
               end do
               opt%subset = 'box'
               i = i + 8
            case default
               call bad('paraview_subset '//trim(val)//': must be '// &
                        'all, boundary, flagged, material N or box')
               return
            end select
            cycle
         case ('exclude')
            ! one or more material numbers, up to the next keyword
            j = 0
            do while (i + j + 1 <= n)
               if (is_keyword(lowercase(adjustl(tokens(i + j + 1))))) &
                  exit
               read (tokens(i + j + 1), *, iostat=ios) ipt
               if (ios /= 0) then
                  call bad('exclude: '//trim(tokens(i + j + 1))// &
                           ' is not a material number')
                  return
               end if
               if (opt%nexclude >= size(opt%exclude)) then
                  call bad('exclude: more than 64 materials')
                  return
               end if
               opt%nexclude = opt%nexclude + 1
               opt%exclude(opt%nexclude) = ipt
               j = j + 1
            end do
            if (j == 0) then
               call bad('keyword exclude needs one or more material '// &
                        'numbers')
               return
            end if
            i = i + j + 1
            cycle
         case ('exclude_force')
            ! no value
            opt%exclude_force = .true.
            i = i + 1
            cycle
         case ('compress')
            ! value optional, for lanl/voronoi's bare -compress
            opt%compress = .true.
            if (i < n) then
               val = lowercase(adjustl(tokens(i + 1)))
               if (trim(val) == 'on') then
                  i = i + 1
               else if (trim(val) == 'off') then
                  opt%compress = .false.
                  i = i + 1
               end if
            end if
            i = i + 1
            cycle
         case ('avs', 'stor', 'uge', 'tough', 'tough2', 'zero_area', &
               'zero_tol', 'cv', 'type', 'o', 'delaunay_tol', &
               'violations', 'check_only', 'report', 'timing', &
               'delaunay_fatal', 'alpha', 'hybrid_tol', 'alpha_min', &
               'hybrid_iter', 'alpha_file', 'paraview', &
               'paraview_mesh', 'paraview_faces', 'vtu_format', &
               'vtu_layout', &
               'matrix', 'matrix_bins', 'outside_area')
            if (i == n) then
               call bad('keyword '//trim(key)//' needs a value')
               return
            end if
            val = adjustl(tokens(i + 1))
         case default
            call bad('unknown keyword '//trim(tokens(i)))
            return
         end select

         select case (trim(key))
         case ('avs')
            opt%mesh = val
         case ('stor', 'uge')
            call add_output(opt, trim(key), val, ierr)
            if (ierr /= 0) return
         case ('tough', 'tough2')
            ! tough2: the name before Nov 2026, still taken
            call add_output(opt, 'tough', val, ierr)
            if (ierr /= 0) return
         case ('zero_area')
            select case (trim(lowercase(val)))
            case ('remove')
               opt%zero_keep = .false.
            case ('keep')
               opt%zero_keep = .true.
            case default
               call bad('zero_area '//trim(val)// &
                        ': must be remove or keep')
               return
            end select
         case ('zero_tol')
            read (val, *, iostat=ios) x
            if (ios /= 0 .or. x < 0.0_rk) then
               call bad('zero_tol '//trim(val)// &
                        ': must be a number >= 0')
               return
            end if
            opt%zero_tol = x
         case ('delaunay_tol')
            read (val, *, iostat=ios) x
            if (ios /= 0 .or. x < 0.0_rk) then
               call bad('delaunay_tol '//trim(val)// &
                        ': must be a number >= 0')
               return
            end if
            opt%delaunay_tol = x
         case ('delaunay_fatal')
            read (val, *, iostat=ios) x
            if (ios /= 0 .or. x < 0.0_rk) then
               call bad('delaunay_fatal '//trim(val)// &
                        ': must be a number >= 0')
               return
            end if
            opt%delaunay_fatal = x
         case ('violations')
            opt%violations = val
         case ('report')
            opt%report = val
         case ('check_only')
            select case (trim(lowercase(val)))
            case ('on')
               opt%check_only = .true.
            case ('off')
               opt%check_only = .false.
            case default
               call bad('check_only '//trim(val)// &
                        ': must be on or off')
               return
            end select
         case ('timing')
            select case (trim(lowercase(val)))
            case ('on')
               opt%timing = .true.
            case ('off')
               opt%timing = .false.
            case default
               call bad('timing '//trim(val)//': must be on or off')
               return
            end select
         case ('cv')
            select case (trim(lowercase(val)))
            case ('voronoi', 'median', 'blend', 'hybrid')
               opt%cv = trim(lowercase(val))
            case default
               call bad('cv '//trim(val)// &
                        ': must be voronoi, median, blend or hybrid')
               return
            end select
         case ('alpha')
            read (val, *, iostat=ios) x
            if (ios /= 0 .or. x < 0.0_rk .or. x > 1.0_rk) then
               call bad('alpha '//trim(val)// &
                        ': must be a number from 0 to 1')
               return
            end if
            opt%alpha = x
         case ('hybrid_tol')
            hyb_key = 'hybrid_tol'
            read (val, *, iostat=ios) x
            if (ios /= 0 .or. x < 0.0_rk) then
               call bad('hybrid_tol '//trim(val)// &
                        ': must be a number >= 0')
               return
            end if
            opt%hybrid_tol = x
         case ('alpha_min')
            hyb_key = 'alpha_min'
            read (val, *, iostat=ios) x
            if (ios /= 0 .or. x < 0.0_rk .or. x > 1.0_rk) then
               call bad('alpha_min '//trim(val)// &
                        ': must be a number from 0 to 1')
               return
            end if
            opt%alpha_min = x
         case ('hybrid_iter')
            hyb_key = 'hybrid_iter'
            read (val, *, iostat=ios) j
            if (ios /= 0 .or. j < 1 .or. &
                verify(trim(val), '0123456789') /= 0) then
               call bad('hybrid_iter '//trim(val)// &
                        ': must be a whole number >= 1')
               return
            end if
            opt%hybrid_iter = j
         case ('alpha_file')
            opt%alpha_file = val
         case ('outside_area')
            opt%outside_area = val
         case ('matrix')
            opt%matrix = val
         case ('matrix_bins')
            read (val, *, iostat=ios) j
            if (ios /= 0 .or. j < 1 .or. &
                verify(trim(val), '0123456789') /= 0) then
               call bad('matrix_bins '//trim(val)// &
                        ': must be a whole number >= 1')
               return
            end if
            opt%matrix_bins = j
         case ('paraview')
            opt%paraview = val
         case ('paraview_mesh')
            select case (trim(lowercase(val)))
            case ('on')
               opt%paraview_mesh = .true.
            case ('off')
               opt%paraview_mesh = .false.
            case default
               call bad('paraview_mesh '//trim(val)// &
                        ': must be on or off')
               return
            end select
         case ('paraview_faces')
            select case (trim(lowercase(val)))
            case ('on')
               opt%paraview_faces = .true.
            case ('off')
               opt%paraview_faces = .false.
            case default
               call bad('paraview_faces '//trim(val)// &
                        ': must be on or off')
               return
            end select
         case ('vtu_format')
            select case (trim(lowercase(val)))
            case ('binary')
               opt%vtu_binary = .true.
            case ('ascii')
               opt%vtu_binary = .false.
            case default
               call bad('vtu_format '//trim(val)// &
                        ': must be binary or ascii')
               return
            end select
         case ('vtu_layout')
            select case (trim(lowercase(val)))
            case ('new')
               opt%vtu_legacy = .false.
            case ('legacy')
               opt%vtu_legacy = .true.
            case default
               call bad('vtu_layout '//trim(val)// &
                        ': must be new or legacy')
               return
            end select
         case ('type')
            select case (lowercase(val(1:4)))
            case ('fehm')
               legacy_type = 'stor'
            case ('pflo')
               legacy_type = 'uge'
            case ('toug')
               legacy_type = 'tough'
            case default
               call bad('type '//trim(val)// &
                        ': must be fehm, pflotran or tough')
               return
            end select
         case ('o')
            legacy_file = val
         end select
         i = i + 2
      end do

      ! lanl/voronoi style: -type T -o FILE (either may be left out)
      if (len_trim(legacy_type) > 0 .or. len_trim(legacy_file) > 0) &
         then
         if (len_trim(legacy_type) == 0) legacy_type = 'stor'
         if (len_trim(legacy_file) == 0) then
            select case (trim(legacy_type))
            case ('stor')
               legacy_file = 'voronoi.stor'
            case ('uge')
               legacy_file = 'pflotran.uge'
            case ('tough')
               legacy_file = 'MESH_VORONOI'
            end select
         end if
         call add_output(opt, trim(legacy_type), legacy_file, ierr)
         if (ierr /= 0) return
      end if

      ! alpha belongs to cv blend, and cv blend needs it
      if (trim(opt%cv) == 'blend' .and. opt%alpha < 0.0_rk) then
         call bad('cv blend needs alpha (a number from 0 to 1)')
         return
      end if
      if (trim(opt%cv) /= 'blend' .and. opt%alpha >= 0.0_rk) then
         call bad('alpha is for cv blend (here cv is '// &
                  trim(opt%cv)//')')
         return
      end if

      if (trim(opt%cv) /= 'hybrid' .and. len_trim(hyb_key) > 0) then
         call bad(trim(hyb_key)//' is for cv hybrid (here cv is '// &
                  trim(opt%cv)//')')
         return
      end if

      if (opt%matrix_bins > 0 .and. len_trim(opt%matrix) == 0) then
         call bad('matrix_bins needs matrix (the matrix file)')
         return
      end if

      ! no output named (outside_area is one): voronoi.stor
      if (opt%nout == 0 .and. len_trim(opt%outside_area) == 0) then
         call add_output(opt, 'stor', 'voronoi.stor', ierr)
         opt%default_out = .true.
      end if
      if (ierr /= 0) return
      ! a delaunay_fatal below delaunay_tol is raised to it
      ! (cv_dual_delaunay), so raising delaunay_tol alone is enough
      call check_names(opt, ierr)

   contains

      subroutine bad(why)
         character(len=*), intent(in) :: why
         ierr = 1
         errmsg = 'cv_dual: '//why
      end subroutine bad

   end subroutine parse_options

   subroutine add_output(opt, otype, ofile, ierr)
      type(options_t), intent(inout) :: opt
      character(len=*), intent(in) :: otype, ofile
      integer, intent(out) :: ierr
      integer :: k
      ierr = 0
      do k = 1, opt%nout
         if (trim(opt%out_file(k)) == trim(ofile)) then
            ierr = 1
            errmsg = 'cv_dual: output file '//trim(ofile)// &
                     ' given twice'
            return
         end if
      end do
      if (opt%nout == maxout) then
         ierr = 1
         errmsg = 'cv_dual: too many output files'
         return
      end if
      opt%nout = opt%nout + 1
      opt%out_type(opt%nout) = otype
      opt%out_file(opt%nout) = ofile
   end subroutine add_output

   subroutine check_names(opt, ierr)
!     Every file cv_dual writes (outputs, report, violations file)
!     differs from the others and from the mesh.
      type(options_t), intent(in) :: opt
      integer, intent(out) :: ierr
      character(len=lpath) :: f(maxout+12)
      integer :: n, k, j
      ierr = 0
      n = opt%nout
      f(1:n) = opt%out_file(1:n)
      n = n + 1
      f(n) = opt%violations
      if (len_trim(opt%report) > 0) then
         n = n + 1
         f(n) = opt%report
      end if
      if (len_trim(opt%alpha_file) > 0) then
         n = n + 1
         f(n) = opt%alpha_file
      end if
      if (len_trim(opt%outside_area) > 0) then
         n = n + 1
         f(n) = opt%outside_area
      end if
      if (len_trim(opt%matrix) > 0) then
         n = n + 1
         f(n) = opt%matrix
         if (opt%matrix_bins > 0) then
            n = n + 1
            f(n) = bins_name(opt%matrix)
         end if
      end if
      if (len_trim(opt%paraview) > 0) then
         f(n + 1) = trim(opt%paraview)//'.pvd'
         f(n + 2) = trim(opt%paraview)//'_cells.vtu'
         f(n + 3) = trim(opt%paraview)//'_negative.vtu'
         f(n + 4) = trim(opt%paraview)//'_faces.vtu'
         n = n + 4
         if (opt%paraview_mesh) then
            n = n + 1
            f(n) = trim(opt%paraview)//'_mesh.vtu'
         end if
      end if
      do k = 1, n
         if (trim(f(k)) == trim(opt%mesh)) then
            ierr = 1
            errmsg = 'cv_dual: '//trim(f(k))// &
                     ' is the mesh; it would be overwritten'
            return
         end if
         do j = 1, k - 1
            if (trim(f(j)) == trim(f(k))) then
               ierr = 1
               errmsg = 'cv_dual: output file '//trim(f(k))// &
                        ' given twice'
               return
            end if
         end do
      end do
   end subroutine check_names

   ! The matrix image's name: the matrix file's with .vti for .vtu
   ! (matrix.vtu -> matrix.vti), else .vti added.
   function bins_name(f) result(b)
      character(len=*), intent(in) :: f
      character(len=lpath) :: b
      integer :: n
      n = len_trim(f)
      if (n > 4) then
         if (lowercase(f(n - 3:n)) == '.vtu') then
            b = f(1:n - 1)//'i'
            return
         end if
      end if
      b = f(1:n)//'.vti'
   end function bins_name

   ! cv and its parameters, zero_area, zero_tol, compress.
   function cv_settings(opt) result(t)
      type(options_t), intent(in) :: opt
      character(len=:), allocatable :: t
      t = 'cv='//trim(opt%cv)
      select case (trim(opt%cv))
      case ('blend')
         t = t//' alpha='//num(opt%alpha)
      case ('hybrid')
         t = t//' hybrid_tol='//num(opt%hybrid_tol)//' alpha_min='// &
             num(opt%alpha_min)//' hybrid_iter='//inum(opt%hybrid_iter)
      end select
      t = t//' zero_area='//merge('keep  ', 'remove', opt%zero_keep)
      t = trim(t)//' zero_tol='//num(opt%zero_tol)//' compress='// &
          trim(merge('on ', 'off', opt%compress))
   end function cv_settings

   ! Every option of the run, keyword=value (the report's options
   ! line): the mesh, the outputs, cv_settings' and the rest.
   function all_settings(opt) result(t)
      type(options_t), intent(in) :: opt
      character(len=:), allocatable :: t
      integer :: k
      ! (no mesh file when the mesh comes from LaGriT)
      t = ''
      if (len_trim(opt%mesh) > 0) t = 'avs='//trim(opt%mesh)//' '
      do k = 1, opt%nout
         t = t//trim(opt%out_type(k))//'='//trim(opt%out_file(k))//' '
      end do
      t = t//cv_settings(opt)
      t = t//' delaunay_tol='//num(opt%delaunay_tol)// &
          ' delaunay_fatal='//num(opt%delaunay_fatal)// &
          ' violations='//trim(opt%violations)
      if (len_trim(opt%alpha_file) > 0) &
         t = t//' alpha_file='//trim(opt%alpha_file)
      if (len_trim(opt%outside_area) > 0) &
         t = t//' outside_area='//trim(opt%outside_area)
      if (len_trim(opt%paraview) > 0) then
         t = t//' paraview='//trim(opt%paraview)//' paraview_faces='// &
             trim(merge('on ', 'off', opt%paraview_faces))// &
             ' paraview_subset='//trim(opt%subset)
         if (.not. opt%paraview_mesh) t = t//' paraview_mesh=off'
         if (trim(opt%subset) == 'material') &
            t = t//' '//inum(opt%subset_mat)
         if (trim(opt%subset) == 'box') t = t//' '// &
            num(opt%subset_box(1))//' '//num(opt%subset_box(2))//' '// &
            num(opt%subset_box(3))//' '//num(opt%subset_box(4))//' '// &
            num(opt%subset_box(5))//' '//num(opt%subset_box(6))
      end if
      if (len_trim(opt%paraview) > 0 .or. len_trim(opt%matrix) > 0 &
          .or. len_trim(opt%alpha_file) > 0) &
         t = t//' vtu_format='// &
             trim(merge('binary', 'ascii ', opt%vtu_binary))// &
             ' vtu_layout='//trim(merge('legacy', 'new   ', &
                                        opt%vtu_legacy))
      if (len_trim(opt%matrix) > 0) then
         t = t//' matrix='//trim(opt%matrix)
         if (opt%matrix_bins > 0) &
            t = t//' matrix_bins='//inum(opt%matrix_bins)
      end if
      if (opt%nexclude > 0) then
         t = t//' exclude='
         do k = 1, opt%nexclude
            t = t//inum(opt%exclude(k))
            if (k < opt%nexclude) t = t//','
         end do
      end if
      if (opt%exclude_force) t = t//' exclude_force=on'
      t = t//' check_only='//trim(merge('on ', 'off', opt%check_only))
      if (len_trim(opt%report) > 0) t = t//' report='//trim(opt%report)
      if (opt%timing) t = t//' timing=on'
   end function all_settings

   ! Is s (written without its dash) a keyword? A value may start
   ! with '-' (a negative number, a file name): only keywords lose it.
   logical function is_keyword(s)
      character(len=*), intent(in) :: s
      select case (trim(s))
      case ('avs', 'stor', 'uge', 'tough', 'tough2', 'zero_area', &
            'zero_tol', &
            'compress', 'cv', 'type', 'o', 'delaunay_tol', &
            'violations', 'check_only', 'report', 'timing', &
            'delaunay_fatal', 'alpha', 'hybrid_tol', 'alpha_min', &
            'hybrid_iter', 'alpha_file', 'paraview', 'paraview_mesh', &
            'paraview_faces', &
            'paraview_subset', 'vtu_format', 'vtu_layout', 'matrix', &
            'matrix_bins', 'outside_area', 'exclude', 'exclude_force')
         is_keyword = .true.
      case default
         is_keyword = .false.
      end select
   end function is_keyword

   ! The policy's name for the .stor's first line.
   function policy_word(cv) result(w)
      character(len=*), intent(in) :: cv
      character(len=8) :: w
      select case (trim(cv))
      case ('median')
         w = 'Median'
      case ('blend')
         w = 'Blend'
      case ('hybrid')
         w = 'Hybrid'
      case default
         w = 'Voronoi'
      end select
   end function policy_word

   ! The shortest es form that reads back to x (1.0E-12, 2.5E-01).
   function num(x) result(t)
      real(rk), intent(in) :: x
      character(len=:), allocatable :: t
      character(len=40) :: s, fm
      real(rk) :: y
      integer :: d, ie
      do d = 1, 16
         write (fm, '(a,i0,a)') '(es40.', d, 'e3)'
         write (s, fm) x
         read (s, *) y
         if (y == x) exit
      end do
      s = adjustl(s)
      ! exponent: E-012 -> E-12, E+000 -> E+00
      ie = index(s, 'E')
      if (ie > 0) then
         if (s(ie + 2:ie + 2) == '0') s = s(1:ie + 1)//s(ie + 3:)
      end if
      t = trim(s)
   end function num

   function inum(n) result(t)
      integer, intent(in) :: n
      character(len=:), allocatable :: t
      character(len=24) :: s
      write (s, '(i0)') n
      t = trim(s)
   end function inum

   function lowercase(s) result(t)
      character(len=*), intent(in) :: s
      character(len=len(s)) :: t
      integer :: i, ic
      t = s
      do i = 1, len(s)
         ic = iachar(s(i:i))
         if (ic >= 65 .and. ic <= 90) t(i:i) = achar(ic + 32)
      end do
   end function lowercase

end module cv_dual_options
