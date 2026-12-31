!-----------------------------------------------------------------------
! cv_dual_report: the run summary, printed through log_line.
!
! Volume balance: the control volumes must add up to the mesh volume
! (area in 2D) whatever the dual points, so the relative difference is
! a check on the whole calculation. Volumes are never changed by the
! zero-area filter.
!
! Zero-area connections are those marked by zero_area_mask
! (|A| <= zero_tol d^2 for tets, zero_tol d for triangles). Negative
! coefficients are the other connections with A(ij) < 0.
! (lanl/voronoi counted A/d > 0, the positive ones, by mistake.)
!-----------------------------------------------------------------------
module cv_dual_report
   use cv_dual_kinds, only: ik, rk
   use cv_dual_assemble, only: assembly_stats_t, neumaier, local_zero_tol
   use cv_dual_log, only: log_line
   use cv_dual_delaunay, only: delaunay_t, nhist, hist_edges, &
                               sliver_ratio
   implicit none
   private
   public :: report_run, report_delaunay, report_policy, report_model, &
             model_t

   ! What the last block of a run says (report_model): the mesh without
   ! the ghosts, if there are any. -1: not known, no line.
   type :: model_t
      integer(ik) :: nghost = 0, nkept = 0
      real(rk) :: volume = 0.0_rk
      integer(ik) :: nzero = 0, nlost = 0
      integer(ik) :: nnegv = 0, nnegv_out = 0, nneg = 0, nneg_out = 0
      integer(ik) :: nviol = -1, nfatal = 0
      integer(ik) :: npiece = -1, nopen = 0
      ! vertices in no cell of the whole mesh (check_validity)
      integer(ik) :: nunused = 0
      logical :: asked = .false., zero_keep = .false., files = .true.
      character(len=80) :: asked_for = ' '
   end type model_t

contains

   subroutine report_run(ndim, nnodes, nelements, xic, yic, zic, &
                         iedge_off, jedge, area, vol, stats, zero, &
                         zero_keep, zero_tol, nghost, ghosts)
      integer, intent(in) :: ndim
      ! how many vertices exclude leaves out, and their materials: then
      ! the header says that the numbers are not the model's
      integer(ik), intent(in) :: nghost
      character(len=*), intent(in) :: ghosts
      integer(ik), intent(in) :: nnodes, nelements
      real(rk), intent(in) :: xic(nnodes), yic(nnodes), zic(nnodes)
      integer(ik), intent(in) :: iedge_off(nnodes + 1), jedge(*)
      real(rk), intent(in) :: area(:), vol(nnodes)
      type(assembly_stats_t), intent(in) :: stats
      logical, intent(in) :: zero(:), zero_keep
      real(rk), intent(in) :: zero_tol

      character(len=80) :: s
      integer(ik) :: nedges, i, k, nneg, nzero, kmin, inegv
      real(rk) :: cmin, c, sumv, sumc, rel
      character(len=6) :: vname

      nedges = iedge_off(nnodes + 1) - 1
      vname = 'volume'
      if (ndim == 2) vname = 'area'

      call log_line(' ')
      if (nghost > 0) then
         call log_line(repeat('=', 70))
         call log_line(' WHOLE MESH, WITH GHOSTS'//repeat(' ', 30)// &
                       'FOR INFORMATION')
         call log_line(' Negative volumes and negative A(ij) are OK '// &
                       'at this step.')
         call log_line(repeat('=', 70))
      end if
      call log_line('cv_dual summary')
      write (s, '(a,i14)') '  vertices           ', nnodes
      if (nghost > 0) write (s(36:), '(a,i0,a)') '   (', nghost, &
         ' of them ghosts, imt '//trim(ghosts)//')'
      call log_line(s)
      if (ndim == 2) then
         write (s, '(a,i14)') '  triangles          ', nelements
      else
         write (s, '(a,i14)') '  tets               ', nelements
      end if
      call log_line(s)
      write (s, '(a,i14)') '  edges              ', nedges
      call log_line(s)
      if (ndim == 3) then
         write (s, '(a,i14)') '  positive tets      ', &
            stats%npositive
         call log_line(s)
         write (s, '(a,i14)') '  negative tets      ', &
            stats%nnegative
         call log_line(s)
      end if
      if (stats%ndegenerate > 0) then
         write (s, '(a,i14)') '  degenerate cells   ', &
            stats%ndegenerate
         call log_line(s)
         call log_line('  (no circumcenter; left out of the sums)')
      end if

      ! compensated, as the mesh volume (cv_dual_assemble)
      sumv = 0.0_rk
      sumc = 0.0_rk
      do i = 1, nnodes
         call neumaier(sumv, sumc, vol(i))
      end do
      sumv = sumv + sumc
      rel = 0.0_rk
      if (stats%cell_measure > 0.0_rk) &
         rel = (sumv - stats%cell_measure)/stats%cell_measure
      write (s, '(a,a6,1x,1pe20.12)') '  mesh ', vname, &
         stats%cell_measure
      call log_line(s)
      write (s, '(a,a6,1x,1pe20.12)') '  sum of control ', vname, sumv
      call log_line(s)
      write (s, '(a,1pe10.2)') '  relative difference', rel
      call log_line(s)
      inegv = count(vol < 0.0_rk)
      write (s, '(a,i14)') '  negative volumes   ', inegv
      call log_line(s)

      nneg = 0
      nzero = count(zero(1:nedges))
      cmin = huge(1.0_rk)
      kmin = 0
      do i = 1, nnodes
         do k = iedge_off(i), iedge_off(i + 1) - 1
            if (zero(k)) cycle
            c = area(k)/norm2([xic(jedge(k)) - xic(i), &
                               yic(jedge(k)) - yic(i), &
                               zic(jedge(k)) - zic(i)])
            if (area(k) < 0.0_rk) nneg = nneg + 1
            if (c < cmin) then
               cmin = c
               kmin = k
            end if
         end do
      end do
      write (s, '(a,i14,a,1pe8.1,a,1pe8.1,a)') '  zero-area edges    ', &
         nzero, '  (zero_tol', zero_tol, ', local', local_zero_tol, ')'
      call log_line(s)
      if (zero_keep) then
         call log_line('  zero_area keep: written, one connection '// &
                       'per edge')
      else
         call log_line('  zero_area remove: left out of the '// &
                       'output files')
      end if
      write (s, '(a,i14)') '  negative A(ij)     ', nneg
      call log_line(s)
      if (kmin > 0) then
         write (s, '(a,1pe20.12)') '  minimum A(ij)/d(ij)', cmin
         call log_line(s)
      end if
      call log_line(' ')
   end subroutine report_run

   ! The last block of a run: the numbers that matter, each with a
   ! verdict, and one line for all of them.
   subroutine report_model(ndim, t)
      integer, intent(in) :: ndim
      type(model_t), intent(in) :: t
      character(len=80) :: s
      character(len=12) :: verdict
      character(len=160) :: look
      integer :: nchecks, nbad
      nchecks = 0
      nbad = 0
      look = ' '
      call log_line(' ')
      call log_line(repeat('=', 70))
      if (t%nghost > 0) then
         call log_line(' COMPUTATIONAL MESH, WITHOUT GHOSTS'// &
                       repeat(' ', 14)//'THIS IS WHAT MATTERS')
      else
         call log_line(' COMPUTATIONAL MESH'//repeat(' ', 30)// &
                       'THIS IS WHAT MATTERS')
      end if
      if (.not. t%files) then
         call log_line(' (This command writes no files of it.)')
      else if (t%nghost > 0) then
         call log_line(' Only this is written to the files.')
      end if
      call log_line(repeat('=', 70))
      write (s, '(a,t25,i14)') '  vertices', t%nkept
      call log_line(s)
      if (ndim == 2) then
         write (s, '(a,t25,1pe14.6)') '  area', t%volume
      else
         write (s, '(a,t25,1pe14.6)') '  volume', t%volume
      end if
      call log_line(s)
      if (t%zero_keep) then
         write (s, '(a,t37,i11,t62,a)') &
            '  zero-area Voronoi faces, kept', t%nzero, '(normal)'
      else
         write (s, '(a,t37,i11,t62,a)') &
            '  zero-area Voronoi faces removed', t%nzero, '(normal)'
      end if
      call log_line(s)
      if (t%nghost > 0) then
         write (s, '(a,t37,a,i11,t62,a)') '  connections to ghosts', &
            'excluded', t%nlost, '(normal)'
         call log_line(s)
      end if
      if (t%asked .and. t%nghost == 0) then
         call check(.false., 'exclude')
         write (s, '(a,t62,a)') '  exclude, '//trim(t%asked_for)// &
            ': no vertex has this imt', verdict
         call log_line(s)
      end if
      call check(t%nnegv == 0, 'negative volumes')
      call counts('  negative volumes', t%nnegv, t%nnegv_out)
      call check(t%nneg == 0, 'negative A(ij)')
      call counts('  negative A(ij)', t%nneg, t%nneg_out)
      if (t%nviol >= 0) then
         call check(t%nfatal == 0, 'Delaunay violations')
         if (t%nfatal > 0) then
            write (s, '(a,t37,i11,t62,a)') '  Delaunay violations', &
               t%nfatal, verdict
         else if (t%nviol > 0) then
            write (s, '(a,t37,i11,a,t62,a)') '  Delaunay violations', &
               t%nviol, ' tiny', verdict
         else
            write (s, '(a,t37,i11,t62,a)') '  Delaunay violations', &
               t%nviol, verdict
         end if
         call log_line(s)
      end if
      if (t%npiece >= 0) then
         call check(t%nopen == 0, 'boundary of the model')
         if (t%nopen == 0) then
            write (s, '(a,t37,i11,a,t62,a)') '  boundary of the model', &
               t%npiece, ' closed', verdict
         else
            write (s, '(a,t37,i11,a,t62,a)') '  boundary of the model', &
               t%nopen, ' NOT closed', verdict
         end if
         call log_line(s)
      end if
      call log_line(' ')
      if (nbad == 0) then
         write (s, '(a,i0,a)') '  RESULT: GOOD, all ', nchecks, &
            ' checks passed'
         call log_line(s)
      else
         write (s, '(a,i0,a,i0,a)') '  RESULT: ', nbad, ' of ', &
            nchecks, ' checks to look at:'
         call log_line(s)
         call log_line('    '//trim(look))
      end if
      call log_line(repeat('=', 70))

   contains

      subroutine check(good, what)
         logical, intent(in) :: good
         character(len=*), intent(in) :: what
         nchecks = nchecks + 1
         verdict = 'OK'
         if (good) return
         verdict = 'LOOK AT THIS'
         nbad = nbad + 1
         if (nbad == 1) then
            look = what
         else
            look = trim(look)//', '//what
         end if
      end subroutine check

      ! a line: how many are in the files, how many are left out
      subroutine counts(what, n, nout)
         character(len=*), intent(in) :: what
         integer(ik), intent(in) :: n, nout
         if (t%nghost > 0) then
            write (s, '(a,t24,a,i7,a,i8,t62,a)') what, 'written', n, &
               ', excluded', nout, verdict
         else
            write (s, '(a,t37,i11,t62,a)') what, n, verdict
         end if
         call log_line(s)
      end subroutine counts
   end subroutine report_model

   ! The control-volume policy (cv other than voronoi): negative
   ! coefficients at each step (cv_dual_hybrid's is_negative: below
   ! -hybrid_tol times the sum of |pieces|, and not zero-area), alpha,
   ! and the
   ! non-orthogonality traded for positivity: the angle between each
   ! dual face's vector area and its edge (0 for Voronoi).
   subroutine report_policy(cv, nstep, step, nb, ni, rmin, alpha, &
                            stage, alpha_min, nstage_a, nstage_b, &
                            npass, stuck, limit, angmax, angmean)
      character(len=*), intent(in) :: cv
      integer, intent(in) :: nstep
      character(len=*), intent(in) :: step(:)
      integer(ik), intent(in) :: nb(:), ni(:)
      real(rk), intent(in) :: rmin(:), alpha(:), alpha_min
      integer, intent(in) :: stage(:)
      integer(ik), intent(in) :: nstage_a, nstage_b
      integer, intent(in) :: npass
      logical, intent(in) :: stuck, limit
      real(rk), intent(in) :: angmax, angmean
      character(len=80) :: s
      integer :: j
      integer(ik) :: n1, n0
      call log_line('cv_dual control volumes: '//trim(cv))
      call log_line('  negative coefficients    boundary  interior'// &
                    '   smallest A/sum|A|')
      do j = 1, nstep
         write (s, '(2x,a22,i10,i10,3x,1pe10.2)') step(j), nb(j), &
            ni(j), rmin(j)
         call log_line(s)
      end do
      n1 = count(alpha >= 1.0_rk)
      n0 = count(alpha <= 0.0_rk)
      write (s, '(a,i12,a,i12,a,i12)') '  alpha: 1 in', n1, &
         ', 0 in', n0, ', between in', size(alpha, kind=ik) - n1 - n0
      call log_line(s)
      write (s, '(a,f12.9)') '  smallest alpha      ', minval(alpha)
      call log_line(s)
      if (trim(cv) == 'hybrid') then
         write (s, '(a,i12,a,i12,a)') '  cells lowered: stage A', &
            nstage_a, ', stage B', nstage_b
         call log_line(s)
         write (s, '(a,i6,a,f6.3)') '  stage B passes      ', npass, &
            '    alpha_min ', alpha_min
         call log_line(s)
         if (count(stage > 0 .and. alpha <= alpha_min) > 0) then
            write (s, '(a,i12)') '  cells at alpha_min  ', &
               count(stage > 0 .and. alpha <= alpha_min)
            call log_line(s)
         end if
         if (stuck) call log_line('  WARNING: edges still negative'// &
            ' with every cell around them at alpha_min')
         if (limit) call log_line('  WARNING: stopped at '// &
            'hybrid_iter passes with edges still negative')
      end if
      write (s, '(a,f7.2,a,f7.3,a)') '  non-orthogonality: max', &
         angmax, ' deg, area-weighted mean', angmean, ' deg'
      call log_line(s)
      call log_line(' ')
   end subroutine report_policy

   ! The Delaunay check: counts, the worst facet, a histogram of
   ! delta/L, boundary circumcenters, slivers. Returns fatal = .true.
   ! when a facet violates Delaunay beyond the tolerance.
   subroutine report_delaunay(nen, d, itetclr, fatal)
      integer(ik), intent(in) :: nen
      type(delaunay_t), intent(in) :: d
      integer(ik), intent(in) :: itetclr(:)
      logical, intent(out) :: fatal
      character(len=80) :: s
      character(len=12) :: lo, hi
      character(len=8) :: fname
      integer :: b

      fname = 'faces'
      if (nen == 3) fname = 'edges'
      fatal = sum(d%nfatal) > 0
      call log_line(' ')
      write (s, '(a,1pe8.1,a,1pe8.1,a)') 'cv_dual Delaunay check '// &
         '(delaunay_tol', d%tol, ', delaunay_fatal', d%fatal_tol, ')'
      call log_line(s)
      write (s, '(a,t33,i12)') '  interior '//trim(fname)//' checked', &
         d%nchecked(1)
      call log_line(s)
      if (d%nchecked(2) > 0) then
         write (s, '(a,t33,i12)') '  interface '//trim(fname)// &
            ' checked', d%nchecked(2)
         call log_line(s)
      end if
      write (s, '(a,t33,i12)') '  ties (|delta/L| <= tol)', d%nties
      call log_line(s)
      if (d%nflat > 0) then
         write (s, '(a,t33,i12)') '    of them, facets of flat tets', &
            d%nflat
         call log_line(s)
      end if
      write (s, '(a,t33,i12)') '  violations                   ', &
         sum(d%nviol)
      call log_line(s)
      if (d%nviol(2) > 0) then
         write (s, '(a,t33,i12)') '    across material interfaces ', &
            d%nviol(2)
         call log_line(s)
      end if
      write (s, '(a,t33,i12)') '    beyond delaunay_fatal      ', &
         sum(d%nfatal)
      call log_line(s)
      if (d%worst_cell(1) > 0) then
         write (s, '(a,1pe12.4,a,i10,a,i10)') '  smallest delta/L', &
            d%worst, '  cells', d%worst_cell(1), ' and', &
            d%worst_cell(2)
         call log_line(s)
         write (s, '(a,3(1pe14.6),a,i6)') '    at', d%worst_x, &
            '  itetclr', itetclr(d%worst_cell(1))
         call log_line(s)
      end if
      call log_line('  delta/L histogram')
      do b = 1, nhist
         lo = edge_label(b - 1)
         hi = edge_label(b)
         write (s, '(a,a9,a,a9,t33,i12)') '    ', lo, ' to ', hi, &
            d%hist(b)
         call log_line(s)
      end do
      write (s, '(a,t33,i12)') '  boundary '//trim(fname)//' checked', &
         d%nbound
      call log_line(s)
      write (s, '(a,t33,i12)') '  boundary circumcenter outside', &
         d%nbound_out
      call log_line(s)
      if (d%nbound_out > 0) then
         write (s, '(a,1pe12.4,a,i10)') '    farthest outside, /L', &
            d%bound_worst, '  cell', d%bound_worst_cell
         call log_line(s)
         call log_line('    (negative boundary coefficients are '// &
                       'likely there; reported, not fatal)')
      end if
      write (s, '(a,i0,a,t33,i12)') '  slivers (R/shortest edge > ', &
         nint(sliver_ratio), ')', d%nsliver
      call log_line(s)
      write (s, '(a,t33,1pe12.4)') '  largest R / shortest edge    ', &
         d%max_ratio
      call log_line(s)
      if (fatal) then
         call log_line('  Delaunay check FAILED: the mesh is not '// &
                       'Delaunay beyond delaunay_fatal;')
         call log_line('  no Voronoi coefficients are written. See '// &
                       'the violations file.')
      else if (sum(d%nviol) > 0) then
         write (s, '(a,i0,a,a,1pe8.1,a)') '  WARNING: ', &
            sum(d%nviol), ' '//trim(fname)//' slightly not ', &
            'Delaunay (delta/L >= ', -d%fatal_tol, '):'
         call log_line(s)
         call log_line('    nearly co-circular / co-spherical; the '// &
                       'coefficients there are')
         call log_line('    accurate to about |delta/L| of a '// &
                       'typical coefficient (violations file)')
         call log_line('  Delaunay check passed (with the warning '// &
                       'above)')
      else
         call log_line('  Delaunay check passed')
      end if
   contains

      ! label of histogram edge k: -inf before the first, +inf after
      ! the last
      function edge_label(k) result(t)
         integer, intent(in) :: k
         character(len=12) :: t
         if (k < 1) then
            t = '     -inf'
         else if (k > nhist - 1) then
            t = '     +inf'
         else
            write (t, '(es9.1)') &
               hist_edges(min(max(k, 1), nhist - 1))
         end if
      end function edge_label

   end subroutine report_delaunay

end module cv_dual_report
