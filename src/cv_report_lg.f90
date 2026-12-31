!-----------------------------------------------------------------------
! cv_report_lg: the short reports of compute / cv_check, dump / fehm,
! stor, pflotran and dump / control_volume, on the screen and in
! lagrit.out.
!
! cv_dual's own lines (cv_dual_report) are held back while it runs
! (log_hold_lg) and come below the short report only if a check is not
! OK, or all of them with mode / verbose / on. The numbers here are
! cv_dual_run's last_model.
!
! dump_material_list, dump_multi_mat_con and dump_outside_list hand
! over their counts with dump_count and dump_count_face (below).
!-----------------------------------------------------------------------
module cv_report_lg
   use dump_control_volume_lg, only: to_writloga, cv_file, cv_nfile, &
                                     clock_now, done_line
   use cv_dual_run, only: last_model
   implicit none
   private
   public :: cv_header, cv_checks, cv_checks_line, cv_tables, &
             cv_files, cv_add_file, cv_result, line_ok, clock_now, &
             done_line, counts_clear, count_ghosts, cv_first_files, &
             cv_advice, cv_advice_stop, cv_summary
   public :: nmat, mat_id, mat_n, ncon, con_id, con_n, nside, &
             side_name, side_n, maxmat

   ! the rows of the tables of dump / fehm, in arrays of a fixed size
   integer, parameter :: maxmat = 20000, maxside = 12
   integer, save :: nmat = 0, ncon = 0, nside = 0
   integer, save :: mat_id(maxmat), mat_n(maxmat)
   integer, save :: con_id(maxmat), con_n(maxmat)
   character(len=12), save :: side_name(maxside)
   integer, save :: side_n(maxside)
   ! the column of OK and NOTE
   integer, parameter :: vcol = 69

contains

   subroutine counts_clear()
      nmat = 0
      ncon = 0
      nside = 0
   end subroutine counts_clear

   ! the vertices of mo whose material is in gx: how many, and the
   ! materials as text
   subroutine count_ghosts(mo, gx, nghost, text)
      character(len=*), intent(in) :: mo
      integer, intent(in) :: gx(:)
      integer, intent(out) :: nghost
      character(len=*), intent(out) :: text
      pointer (ip, imt1)
      integer :: imt1(*)
      integer :: i, nn, ilen, ityp, ierr
      nghost = 0
      text = ' '
      if (size(gx) == 0) return
      do i = 1, size(gx)
         if (i > 1) text = trim(text)//','
         write (text(len_trim(text) + 2:), '(i0)') gx(i)
      end do
      text = adjustl(text)
      call cmo_get_info('nnodes', mo, nn, ilen, ityp, ierr)
      if (ierr /= 0) return
      call cmo_get_info('imt1', mo, ip, ilen, ityp, ierr)
      if (ierr /= 0) return
      do i = 1, nn
         if (any(gx == imt1(i))) nghost = nghost + 1
      end do
   end subroutine count_ghosts

   ! a line with OK, NOTE or LOOK in the last column
   subroutine line_ok(text, word)
      character(len=*), intent(in) :: text, word
      character(len=80) :: ln
      if (len_trim(text) < vcol - 1) then
         ln = text
         ln(vcol:) = word
      else
         ln = trim(text)//'  '//word
      end if
      call to_writloga(ln)
   end subroutine line_ok

   ! What the command is about to do. nen 3: triangles. files: what
   ! kinds of files. pol: voronoi, median, hybrid.
   subroutine cv_header(cmd, mo, nghost, ghosts, code, files, nen, pol)
      character(len=*), intent(in) :: cmd, mo, ghosts, code, files, pol
      integer, intent(in) :: nghost, nen
      character(len=132) :: ln
      character(len=8) :: w
      call to_writloga(' ')
      if (nghost > 0) then
         write (ln, '(a,i0,a)') cmd//': '//trim(mo)// &
            ', without its ', nghost, ' ghosts (imt '//trim(ghosts)//')'
      else
         ln = cmd//': '//trim(mo)
      end if
      call to_writloga(ln)
      if (len_trim(files) > 0) &
         call to_writloga(trim(adjustl(trim(code)//' OUTPUT: '//files)))
      select case (pol(1:3))
      case ('med')
         w = 'median'
      case ('hyb')
         w = 'hybrid'
      case default
         w = 'Voronoi'
      end select
      if (len_trim(code) > 0) then
         call to_writloga('Compute '//trim(code)//' geometric '// &
                          'coefficients V(i), A(ij)/d(ij)')
      else
         call to_writloga('Compute the geometric coefficients V(i), '// &
                          'A(ij)/d(ij)')
      end if
      if (nen == 3) then
         call to_writloga('V(i):  area of the '//trim(w)// &
                          ' cell around vertex i')
         call to_writloga('A(ij): length of the '//trim(w)// &
                          ' edge between vertices i and j')
         call to_writloga('d(ij): distance between vertices i and j '// &
                          '(triangle edge length)')
      else
         call to_writloga('V(i):  volume of the '//trim(w)// &
                          ' cell around vertex i')
         call to_writloga('A(ij): area of the '//trim(w)// &
                          ' face between vertices i and j')
         call to_writloga('d(ij): distance between vertices i and j '// &
                          '(tet edge length)')
      end if
      call to_writloga(' ')
   end subroutine cv_header

   ! The checks of the last run that decide: nchecks of them, nbad not
   ! good, their names in look; words: the names of all.
   subroutine cv_checks(nchecks, nbad, look, words)
      integer, intent(out) :: nchecks, nbad
      character(len=*), intent(out) :: look, words
      nchecks = 0
      nbad = 0
      look = ' '
      words = ' '
      if (last_model%nviol >= 0) &
         call one(last_model%nfatal == 0, 'Delaunay violations', &
                  'Delaunay')
      call one(last_model%nnegv == 0, 'negative volumes', 'volumes')
      call one(last_model%nneg == 0, 'negative A(ij)', 'coefficients')
      if (last_model%nunused > 0) &
         call one(.false., 'vertices in no cell', 'all vertices')
      if (last_model%npiece >= 0) &
         call one(last_model%nopen == 0, 'boundary of the model', &
                  'closed boundary')
      if (last_model%asked .and. last_model%nghost == 0) &
         call one(.false., 'exclude, '//trim(last_model%asked_for)// &
                  ': no vertex has this imt', 'exclude')
   contains
      subroutine one(good, what, short)
         logical, intent(in) :: good
         character(len=*), intent(in) :: what, short
         nchecks = nchecks + 1
         if (len_trim(words) > 0) words = trim(words)//','
         words = adjustl(trim(words)//' '//short)
         if (good) return
         nbad = nbad + 1
         if (nbad > 1) look = trim(look)//','
         look = adjustl(trim(look)//' '//what)
      end subroutine one
   end subroutine cv_checks

   ! for the summary at the end of the run: this mesh, this check
   subroutine cv_summary(mo, nghost, nen, what, good)
      use run_summary_lg, only: summary_add, summary_mesh
      character(len=*), intent(in) :: mo, what
      integer, intent(in) :: nghost, nen
      logical, intent(in) :: good
      character(len=120) :: ln
      integer :: ne, ilen, ityp, e
      call cmo_get_info('nelements', mo, ne, ilen, ityp, e)
      write (ln, '(a,i0,a)') trim(mo)//': ', last_model%nkept, ' cells'
      if (nghost > 0) write (ln(len_trim(ln) + 1:), '(a,i0,a)') ', ', &
         nghost, ' ghosts'
      write (ln(len_trim(ln) + 1:), '(a,i0,a)') ', ', ne, &
         merge(' triangles', ' tets     ', nen == 3)
      call summary_mesh(trim(ln))
      call summary_add(what, good)
   end subroutine cv_summary

   ! the number of cells, and one line for all checks
   subroutine cv_checks_line(nchecks, nbad, look)
      integer, intent(out) :: nchecks, nbad
      character(len=*), intent(out) :: look
      character(len=160) :: words
      character(len=80) :: ln
      write (ln, '(a,t31,i12)') '  cells', last_model%nkept
      call to_writloga(ln)
      call cv_checks(nchecks, nbad, look, words)
      if (nbad == 0) then
         call line_ok('  '//trim(words), 'OK')
      else
         call line_ok('  '//trim(words), 'LOOK')
      end if
   end subroutine cv_checks_line

   ! dump / fehm: the cells of each material and of each outside face
   subroutine cv_tables()
      character(len=132) :: ln
      integer :: i, k, m, total
      if (nmat > 0) then
         total = sum(mat_n(1:min(nmat, maxmat)))
         ln = '    material       cells     share'
         if (ncon > 0) ln = trim(ln)//'   connections to other materials'
         call to_writloga(ln)
         k = 1
         do i = 1, min(nmat, maxmat)
            write (ln, '(i12,i12,f9.1,a)') mat_id(i), mat_n(i), &
               100.0d0*dble(mat_n(i))/dble(max(total, 1)), '%'
            ! both lists go up by material; a material may have none
            m = 0
            do while (k <= min(ncon, maxmat))
               if (con_id(k) >= mat_id(i)) exit
               k = k + 1
            end do
            if (k <= min(ncon, maxmat)) then
               if (con_id(k) == mat_id(i)) m = con_n(k)
            end if
            if (ncon > 0) write (ln(35:), '(i14)') m
            call to_writloga(ln)
         end do
         if (nmat > maxmat) then
            write (ln, '(a,i0,a)') '    ... and ', nmat - maxmat, &
               ' more materials'
            call to_writloga(ln)
         end if
      end if
      if (nside > 0) then
         call to_writloga('    outside        cells')
         do i = 1, nside
            write (ln, '(4x,a10,i10)') side_name(i), side_n(i)
            call to_writloga(ln)
         end do
      end if
   end subroutine cv_tables

   ! a file for the list, if it exists
   subroutine cv_add_file(name)
      character(len=*), intent(in) :: name
      logical :: there
      integer :: i
      inquire (file=name, exist=there)
      if (.not. there) return
      do i = 1, min(cv_nfile, size(cv_file))
         if (cv_file(i) == name) return
      end do
      if (cv_nfile >= size(cv_file)) return
      cv_nfile = cv_nfile + 1
      cv_file(cv_nfile) = name
   end subroutine cv_add_file

   ! these files first in the list, in this order, those that exist;
   ! the others stay behind them
   subroutine cv_first_files(names)
      character(len=*), intent(in) :: names(:)
      character(len=256) :: old(size(cv_file))
      integer :: i, n
      n = cv_nfile
      old = cv_file
      cv_nfile = 0
      do i = 1, size(names)
         call cv_add_file(trim(names(i)))
      end do
      do i = 1, n
         call cv_add_file(trim(old(i)))
      end do
   end subroutine cv_first_files

   ! A check is not OK, and the numbers point to the reason: what to
   ! try. Nothing is said where the reason is not known.
   subroutine cv_advice(mo, nghost)
      character(len=*), intent(in) :: mo
      integer, intent(in) :: nghost
      pointer (ip, imt1)
      integer :: imt1(*)
      character(len=80) :: ln
      integer :: nn, ilen, ityp, ierr
      if (last_model%nunused > 0) then
         write (ln, '(a,i0,a)') '  ', last_model%nunused, &
            ' vertices are in no cell: connect left them out. Its lines'
         call to_writloga(ln)
         call to_writloga('  say where. Try: larger cells there, or '// &
                          'rmpoint / compress if they were dudded')
      end if
      if (last_model%asked .and. nghost == 0) then
         ! exclude names a material that is not there
         call cmo_get_info('nnodes', mo, nn, ilen, ityp, ierr)
         call cmo_get_info('imt1', mo, ip, ilen, ityp, ierr)
         if (ierr /= 0) return
         write (ln, '(a,i0,a,i0)') '  Try: exclude with a material '// &
            'of '//trim(mo)//'. They go from ', minval(imt1(1:nn)), &
            ' to ', maxval(imt1(1:nn))
         call to_writloga(ln)
      else if (last_model%nghost == 0 .and. &
               (last_model%nneg > 0 .or. last_model%nnegv > 0) .and. &
               last_model%nviol == 0) then
         ! Delaunay, so they are at the outside of the mesh
         call to_writloga('  They are at the outside of the mesh: '// &
                          'cells reach out of it there.')
         call to_writloga('  Try: createpts / conforming_voronoi '// &
                          'with imt_id_ghost, n and here exclude, n')
         call to_writloga('       or the word hybrid (other cells '// &
                          'at the outside)')
      end if
   end subroutine cv_advice

   ! The run stopped, and cv_dual's message says that the cells are not
   ! those of a Delaunay mesh of these vertices.
   subroutine cv_advice_stop(nen)
      use cv_dual_log, only: errmsg
      integer, intent(in) :: nen
      if (index(errmsg, 'not Delaunay') == 0 .and. &
          index(errmsg, 'failed its checks') == 0) return
      if (nen == 3) then
         call to_writloga('  Try: connect / noadd after the last '// &
                          'command that moves vertices')
      else
         call to_writloga('  Try: connect / exact / noadd after the '// &
                          'last command that moves vertices')
      end if
   end subroutine cv_advice_stop

   ! the files written, their sizes and what is in them: first the
   ! code's (FEHM), then ParaView's
   subroutine cv_files(code, nen)
      character(len=*), intent(in) :: code
      integer, intent(in) :: nen
      integer :: i, k, pass, nshown
      character(len=256) :: root
      root = ' '
      do i = 1, cv_nfile
         if (ends(cv_file(i), '.pvd')) root = cv_file(i)
      end do
      ! the .pvd before the files it opens
      if (len_trim(root) > 0) then
         k = findloc(cv_file(1:cv_nfile), root, 1)
         cv_file(2:k) = cv_file(1:k - 1)
         cv_file(1) = root
      end if
      do pass = 1, 2
         nshown = 0
         do i = 1, cv_nfile
            if (merge(2, 1, is_view(cv_file(i))) /= pass) cycle
            nshown = nshown + 1
            if (nshown == 1 .and. pass == 1) then
               if (len_trim(code) > 0) then
                  call to_writloga('  files for '//trim(code))
               else
                  call to_writloga('  files')
               end if
            else if (nshown == 1 .and. len_trim(root) > 0) then
               call to_writloga('  files for ParaView (open '// &
                                trim(root)//')')
            else if (nshown == 1) then
               call to_writloga('  files for ParaView')
            end if
            call file_line(trim(cv_file(i)), nen)
         end do
      end do
   end subroutine cv_files

   logical function ends(name, tail)
      character(len=*), intent(in) :: name, tail
      integer :: n, m
      n = len_trim(name)
      m = len(tail)
      ends = .false.
      if (n >= m) ends = name(n - m + 1:n) == tail
   end function ends

   logical function is_view(name)
      character(len=*), intent(in) :: name
      is_view = ends(name, '.vtu') .or. ends(name, '.pvd') .or. &
                ends(name, '.vti')
   end function is_view

   subroutine file_line(name, nen)
      character(len=*), intent(in) :: name
      integer, intent(in) :: nen
      character(len=60) :: what
      character(len=320) :: ln
      character(len=12) :: sz
      integer*8 :: nb
      integer :: n
      inquire (file=name, size=nb)
      if (nb >= 50000) then
         write (sz, '(f7.1,a)') dble(nb)/1.0d6, ' MB'
      else
         write (sz, '(f7.1,a)') dble(nb)/1.0d3, ' KB'
      end if
      what = ' '
      if (nb == 0) then
         what = 'empty'
      else if (ends(name, '.fehmn')) then
         what = 'the mesh'
      else if (ends(name, '.stor') .or. ends(name, '.uge')) then
         what = 'volumes and coefficients'
      else if (ends(name, '_material.zone')) then
         what = 'the cells of each material'
      else if (ends(name, '_multi_mat.zone')) then
         what = 'connections between materials'
      else if (ends(name, '_interface.zone')) then
         what = 'the interface vertices'
      else if (ends(name, '_outside.zone')) then
         what = 'the cells at each outside face'
      else if (ends(name, '.area')) then
         what = 'their areas'
      else if (ends(name, '_parent_child.list')) then
         what = 'the parent and child vertices'
      else if (ends(name, '.pvd')) then
         what = 'opens both'
         if (count(index(cv_file(1:cv_nfile), '.vtu') > 0) /= 2) &
            what = 'opens them'
      else if (ends(name, '_cells.vtu')) then
         what = 'the cells of the vertices'
         if (last_model%nghost >= 0) what = 'the Voronoi cells'
      else if (ends(name, '_mesh.vtu')) then
         what = 'the tets'
         if (last_model%nghost > 0) &
            what = 'the tets (with ghost vertices included)'
         if (nen == 3) what = 'the triangles'
         if (nen == 3 .and. last_model%nghost > 0) &
            what = 'the triangles (with ghost vertices)'
      else if (ends(name, '_faces.vtu')) then
         what = 'the faces of the cells'
      else if (ends(name, '_negative.vtu')) then
         what = 'the negative coefficients'
      else if (ends(name, 'violations.vtu')) then
         what = 'where to look: facets the checks flag'
      end if
      n = max(24, len(name))
      ln = '    '//name
      ln(5 + n:) = sz(1:10)//'   '//what
      call to_writloga(ln)
   end subroutine file_line

   ! the last line of the checks. nnote: numbers worth a look that do
   ! not make the mesh wrong. good: what is good, e.g. all files written
   subroutine cv_result(nchecks, nbad, look, nnote, good)
      integer, intent(in) :: nchecks, nbad, nnote
      character(len=*), intent(in) :: look, good
      character(len=132) :: ln
      call to_writloga(' ')
      if (nbad > 0) then
         write (ln, '(a,i0,a,i0,a)') '  RESULT: ', nbad, ' of ', &
            nchecks, ' checks to look at:'
         call to_writloga(ln)
         call to_writloga('    '//trim(look))
      else if (nnote == 1) then
         call to_writloga('  RESULT: GOOD, '//good//', with 1 note')
      else if (nnote > 1) then
         write (ln, '(a,i0,a)') '  RESULT: GOOD, '//good//', with ', &
            nnote, ' notes'
         call to_writloga(ln)
      else
         call to_writloga('  RESULT: GOOD, '//good)
      end if
   end subroutine cv_result

end module cv_report_lg

!-----------------------------------------------------------------------
! For the fixed-form files: a row of the tables. kind 1: the cells of
! material id; 2: its connections to other materials.
!-----------------------------------------------------------------------
subroutine dump_count(kind, id, n)
   use cv_report_lg, only: nmat, mat_id, mat_n, ncon, con_id, con_n, &
                           maxmat
   implicit none
   integer :: kind, id, n
   if (kind == 1) then
      nmat = nmat + 1
      if (nmat > maxmat) return
      mat_id(nmat) = id
      mat_n(nmat) = n
   else
      ncon = ncon + 1
      if (ncon > maxmat) return
      con_id(ncon) = id
      con_n(ncon) = n
   end if
end subroutine dump_count

! the cells of an outside face (top, bottom, ...)
subroutine dump_count_face(name, n)
   use cv_report_lg, only: nside, side_name, side_n
   implicit none
   character(len=*) :: name
   integer :: n
   if (nside >= size(side_n)) return
   nside = nside + 1
   side_name(nside) = name
   side_n(nside) = n
end subroutine dump_count_face
