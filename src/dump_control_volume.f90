!-----------------------------------------------------------------------
! dump_control_volume: the LaGriT command
!
!   dump / control_volume / mo_name / keyword, value / ...
!
! Control volumes and their geometric coefficients (Voronoi, median or
! hybrid) of a mesh object of triangles or tets, by cv_dual
! (src/cv_dual; docs/pages/docs/commands/dump/DUMP_CONTROL_VOLUME.md).
! Called by writedump. The keywords and values are cv_dual's (the
! program's names, defaults and messages), but not avs; one more,
! LaGriT's own:
!
!   attribute_cv_volume [, name]   the control volumes into the
!                                  vertex attribute name (default
!                                  cv_volume; a real per vertex; made
!                                  if missing)
!
! and ten more, each the vertex attribute of its own name (or name):
! per vertex, over its connections that are not zero-area (A(ij) the
! connection's dual face area, d(ij) its length):
!
!   ccoef_area_min, ccoef_area_max              smallest, largest A
!   ccoef_ij_area_min, ccoef_ij_area_max        the other vertex of
!                                               those (integers)
!   ccoef_areabydist_min, ccoef_areabydist_max  smallest, largest A/d
!   ccoef_ij_areabydist_min, ..._max            the other vertex of
!                                               those (integers)
!   ccoef_distance_min, ccoef_distance_max      shortest, longest d
!
! (cv_dual_run's vertex_stats; 0 at a vertex with no such connection)
!
! The mesh object's arrays are used in place (never copied, never
! changed). cv_dual's lines go to LaGriT's log (writloga). The .stor's
! second line ends with (cv_dual dump / control_volume / mo_name /
! ...), the command. An error gives cv_dual's message, an ERROR line
! and ierror_return 1; nothing is written and the session goes on.
!-----------------------------------------------------------------------
subroutine dump_control_volume(imsgin, xmsgin, cmsgin, msgtype, nwds, &
                               ierror_return)
   use dump_control_volume_lg, only: to_writloga, num_text, say, &
                                     cv_sink, cv_nfile
   use log_hold_lg, only: hold_begin, hold_speak, hold_end, is_verbose
   use cv_report_lg, only: cv_header, cv_checks_line, cv_files, &
                           cv_result, cv_advice, cv_advice_stop, count_ghosts, &
                           clock_now, done_line, cv_summary
   use cv_dual_log, only: log_set_sink
   use cv_dual_options, only: is_keyword
   use cv_dual_run, only: want_vertex_stats, vertex_stats
   implicit none
   integer :: nwds, ierror_return
   integer :: imsgin(nwds), msgtype(nwds)
   real*8 :: xmsgin(nwds)
   character(len=*) :: cmsgin(nwds)

   external cv_dual_lagrit_entry
   integer :: icharlnf
   external icharlnf

   ! the mesh object's arrays (LaGriT's memory manager)
   pointer (ipxic, xic)
   pointer (ipyic, yic)
   pointer (ipzic, zic)
   pointer (ipitettyp, itettyp)
   pointer (ipitetoff, itetoff)
   pointer (ipitet, itet)
   pointer (ipitetclr, itetclr)
   pointer (ipimt1, imt1)
   pointer (ipitp1, itp1)
   pointer (ipisn1, isn1)
   pointer (ipvatt, vatt)
   pointer (ipiatt, iatt)
   real*8 :: xic(*), yic(*), zic(*), vatt(*)
   integer :: iatt(*)
   integer :: itettyp(*), itetoff(*), itet(*), itetclr(*)
   integer :: imt1(*), itp1(*), isn1(*)

   character(len=32) :: mo, aname, ctype, crank, clen, cinter, cpers
   character(len=32) :: cio
   character(len=4096) :: options, command, word
   character(len=256) :: cbuf
   character(len=132) :: logmess
   real*8, allocatable :: vol(:)
   real*8 :: dummy(3)
   integer :: nnodes, nelements, nen, ilen, ityp, ierr, k, ind
   logical :: want_att, in_group, have_att
   real*8, parameter :: unset = -huge(1.0d0)
   ! the ccoef_* keywords: vertex_stats row s of keyword s
   character(len=32), parameter :: skw(10) = [character(len=32) :: &
      'ccoef_area_min', 'ccoef_area_max', 'ccoef_ij_area_min', &
      'ccoef_ij_area_max', 'ccoef_areabydist_min', &
      'ccoef_areabydist_max', 'ccoef_ij_areabydist_min', &
      'ccoef_ij_areabydist_max', 'ccoef_distance_min', &
      'ccoef_distance_max']
   logical :: swant(10), shave(10), sint(10)
   character(len=32) :: sname(10)
   integer :: ks
   ! the short report
   logical :: quiet
   integer :: gx(64), ngx, nghost, nchecks, nbad
   character(len=200) :: look
   character(len=8), parameter :: polname(2) = &
      [character(len=8) :: 'voronoi', 'median']
   real*8 :: t0

   ierror_return = 0
   want_att = .false.
   aname = 'cv_volume'
   swant = .false.
   shave = .false.
   sname = skw
   do ks = 1, 10
      sint(ks) = index(skw(ks), '_ij_') > 0
   end do

   ! the mesh object (required)
   if (nwds < 3) then
      call fail('dump/control_volume: a mesh object name is needed '// &
                '(dump / control_volume / mo_name / ...)')
      return
   end if
   if (msgtype(3) /= 3) then
      call fail('dump/control_volume: token 3 must be a mesh '// &
                'object name')
      return
   end if
   mo = cmsgin(3)
   call cmo_exist(mo, ierr)
   if (ierr /= 0) then
      call fail('dump/control_volume: no mesh object '// &
                mo(1:icharlnf(mo)))
      return
   end if

   ! the options (cv_dual's keywords, attribute_cv_volume taken out)
   ! and the command as typed, for the .stor's second line
   options = ' '
   command = 'cv_dual dump / control_volume / '//mo(1:icharlnf(mo))
   in_group = .false.
   k = 4
   do while (k <= nwds)
      word = token(k)
      if (msgtype(k) == 3 .and. trim(word) == 'attribute_cv_volume') &
         then
         want_att = .true.
         command = trim(command)//' / attribute_cv_volume'
         in_group = .true.
         if (k + 1 <= nwds) then
            if (msgtype(k + 1) == 3 .and. &
                .not. our_word(cmsgin(k + 1))) then
               aname = cmsgin(k + 1)
               command = trim(command)//', '//trim(aname)
               k = k + 1
            end if
         end if
         in_group = .false.
         k = k + 1
         cycle
      end if
      ks = 0
      if (msgtype(k) == 3) ks = findloc(skw, trim(word), 1)
      if (ks > 0) then
         swant(ks) = .true.
         command = trim(command)//' / '//trim(skw(ks))
         if (k + 1 <= nwds) then
            if (msgtype(k + 1) == 3 .and. &
                .not. our_word(cmsgin(k + 1))) then
               sname(ks) = cmsgin(k + 1)
               command = trim(command)//', '//trim(sname(ks))
               k = k + 1
            end if
         end if
         k = k + 1
         cycle
      end if
      options = trim(options)//' '//trim(word)
      if (msgtype(k) == 3 .and. is_keyword(word)) then
         command = trim(command)//' / '//trim(word)
         in_group = .true.
      else if (in_group) then
         command = trim(command)//', '//trim(word)
         in_group = .false.
      else
         command = trim(command)//' '//trim(word)
      end if
      k = k + 1
   end do

   ! the mesh object's arrays, in place
   call cmo_get_info('nnodes', mo, nnodes, ilen, ityp, ierr)
   call cmo_get_info('nelements', mo, nelements, ilen, ityp, ierr)
   call cmo_get_info('nodes_per_element', mo, nen, ilen, ityp, ierr)
   if (nnodes < 1 .or. nelements < 1) then
      call fail('dump/control_volume: mesh object '// &
                mo(1:icharlnf(mo))//' has no vertices or no cells')
      return
   end if
   call cmo_get_info('xic', mo, ipxic, ilen, ityp, ierr)
   call cmo_get_info('yic', mo, ipyic, ilen, ityp, ierr)
   call cmo_get_info('zic', mo, ipzic, ilen, ityp, ierr)
   call cmo_get_info('itettyp', mo, ipitettyp, ilen, ityp, ierr)
   call cmo_get_info('itetoff', mo, ipitetoff, ilen, ityp, ierr)
   call cmo_get_info('itet', mo, ipitet, ilen, ityp, ierr)
   call cmo_get_info('itetclr', mo, ipitetclr, ilen, ityp, ierr)
   call cmo_get_info('imt1', mo, ipimt1, ilen, ityp, ierr)
   call cmo_get_info('itp1', mo, ipitp1, ilen, ityp, ierr)
   call cmo_get_info('isn1', mo, ipisn1, ilen, ityp, ierr)

   ! an attribute of that name, if there is one, must be a real per
   ! vertex: checked before the run, so nothing is written if not
   have_att = .false.
   if (want_att) then
      call cmo_get_attparam(aname, mo, ind, ctype, crank, clen, &
                            cinter, cpers, cio, ierr)
      if (ierr == 0) then
         if (ctype(1:7) /= 'VDOUBLE' .or. crank(1:6) /= 'scalar' &
             .or. clen(1:6) /= 'nnodes') then
            call fail('dump/control_volume: attribute '// &
                      aname(1:icharlnf(aname))//' exists and is not '// &
                      'a real vertex attribute (VDOUBLE, scalar, '// &
                      'nnodes); nothing written')
            return
         end if
         have_att = .true.
      end if
   end if

   ! the ccoef_* attributes likewise: real ones VDOUBLE, the vertex
   ! numbers VINT, scalar, one per vertex
   do ks = 1, 10
      if (.not. swant(ks)) cycle
      call cmo_get_attparam(sname(ks), mo, ind, ctype, crank, clen, &
                            cinter, cpers, cio, ierr)
      if (ierr /= 0) cycle
      if ((sint(ks) .and. ctype(1:4) /= 'VINT') .or. &
          (.not. sint(ks) .and. ctype(1:7) /= 'VDOUBLE') .or. &
          crank(1:6) /= 'scalar' .or. clen(1:6) /= 'nnodes') then
         if (sint(ks)) then
            call fail('dump/control_volume: attribute '// &
                      trim(sname(ks))//' exists and is not an '// &
                      'integer vertex attribute (VINT, scalar, '// &
                      'nnodes); nothing written')
         else
            call fail('dump/control_volume: attribute '// &
                      trim(sname(ks))//' exists and is not a real '// &
                      'vertex attribute (VDOUBLE, scalar, nnodes); '// &
                      'nothing written')
         end if
         return
      end if
      shave(ks) = .true.
   end do

   ! the run, its lines to LaGriT's log
   allocate (vol(nnodes))
   vol = unset
   want_vertex_stats = any(swant)
   ! the short report (cv_report_lg), its details held back. Not with
   ! options whose own lines are wanted
   quiet = index(options, 'hybrid') == 0 .and. &
           index(options, 'blend') == 0 .and. &
           index(options, 'timing') == 0 .and. &
           index(options, 'check_only') == 0 .and. &
           index(options, 'matrix') == 0
   t0 = clock_now()
   ngx = 0
   do k = 1, nwds
      if (msgtype(k) /= 3) cycle
      if (trim(cmsgin(k)) /= 'exclude') cycle
      do ks = k + 1, nwds
         if (msgtype(ks) /= 1 .or. ngx == size(gx)) exit
         ngx = ngx + 1
         gx(ngx) = imsgin(ks)
      end do
   end do
   call count_ghosts(mo, gx(1:ngx), nghost, word)
   if (quiet) then
      k = 1
      if (index(options, 'median') > 0) k = 2
      call cv_header('dump / control_volume', mo, nghost, trim(word), &
                     ' ', ' ', nen, polname(k))
      call hold_begin()
   end if
   cv_nfile = 0
   call log_set_sink(cv_sink)
   call cv_dual_lagrit_entry(nnodes, nelements, nen, xic, yic, zic, &
                             itettyp, itetoff, itet, itetclr, imt1, &
                             itp1, isn1, trim(adjustl(options)), &
                             trim(command), vol, 0, dummy, ierr)
   call log_set_sink()
   want_vertex_stats = .false.
   if (quiet) then
      call hold_speak()
      nbad = 0
      if (ierr == 0) then
         call cv_checks_line(nchecks, nbad, look)
         if (cv_nfile > 0) call cv_files(' ', nen)
         call cv_result(nchecks, nbad, look, 0, 'all checks passed')
         if (nbad > 0) call cv_advice(mo, nghost)
         call done_line('DUMP control_volume', t0)
         if (nbad > 0 .and. .not. is_verbose()) &
            call to_writloga('All the numbers of the checks:')
         call cv_summary(mo, nghost, nen, 'dump / control_volume', &
                         nbad == 0)
      end if
      call hold_end(ierr /= 0 .or. nbad > 0)
   end if
   if (ierr /= 0) then
      if (allocated(vertex_stats)) deallocate (vertex_stats)
      call cv_advice_stop(nen)
      call fail('dump/control_volume: cv_dual stopped (see above); '// &
                'nothing written')
      return
   end if

   ! the ccoef_* attributes, if asked for
   if (any(swant)) then
      if (.not. allocated(vertex_stats)) then
         call say('dump/control_volume: check_only on: no '// &
                  'coefficients, the ccoef_* attributes not set')
      else
         do ks = 1, 10
            if (.not. swant(ks)) cycle
            if (.not. shave(ks)) then
               if (sint(ks)) then
                  cbuf = 'cmo/addatt/'//mo(1:icharlnf(mo))//'/'// &
                         trim(sname(ks))//'/VINT/scalar/nnodes/'// &
                         'linear/permanent/agfx/0 ; finish'
               else
                  cbuf = 'cmo/addatt/'//mo(1:icharlnf(mo))//'/'// &
                         trim(sname(ks))//'/VDOUBLE/scalar/nnodes/'// &
                         'linear/permanent/agfx/0.0 ; finish'
               end if
               call dotaskx3d(cbuf, ierr)
               if (ierr /= 0) then
                  deallocate (vertex_stats)
                  call fail('dump/control_volume: cannot make '// &
                            'attribute '//trim(sname(ks)))
                  return
               end if
            end if
            if (sint(ks)) then
               call cmo_get_info(sname(ks), mo, ipiatt, ilen, ityp, &
                                 ierr)
            else
               call cmo_get_info(sname(ks), mo, ipvatt, ilen, ityp, &
                                 ierr)
            end if
            if (ierr /= 0 .or. ilen < nnodes) then
               deallocate (vertex_stats)
               call fail('dump/control_volume: cannot reach '// &
                         'attribute '//trim(sname(ks)))
               return
            end if
            if (sint(ks)) then
               iatt(1:nnodes) = nint(vertex_stats(ks, 1:nnodes))
            else
               vatt(1:nnodes) = vertex_stats(ks, 1:nnodes)
            end if
            call say('dump/control_volume: '//trim(skw(ks))// &
                     ' in attribute '//trim(sname(ks)))
         end do
         deallocate (vertex_stats)
      end if
   end if

   ! the control volumes into a vertex attribute, if asked for
   if (want_att) then
      if (vol(1) == unset) then
         call say('dump/control_volume: check_only on: no control '// &
                  'volumes, attribute '//aname(1:icharlnf(aname))// &
                  ' not set')
         return
      end if
      if (.not. have_att) then
         cbuf = 'cmo/addatt/'//mo(1:icharlnf(mo))//'/'// &
                aname(1:icharlnf(aname))// &
                '/VDOUBLE/scalar/nnodes/linear/permanent/agfx/0.0'// &
                ' ; finish'
         call dotaskx3d(cbuf, ierr)
         if (ierr /= 0) then
            call fail('dump/control_volume: cannot make attribute '// &
                      aname(1:icharlnf(aname)))
            return
         end if
      end if
      call cmo_get_info(aname, mo, ipvatt, ilen, ityp, ierr)
      if (ierr /= 0 .or. ilen < nnodes) then
         call fail('dump/control_volume: cannot reach attribute '// &
                   aname(1:icharlnf(aname)))
         return
      end if
      vatt(1:nnodes) = vol
      write (logmess, '(a,a,a,i0,a)') 'dump/control_volume: control '// &
         'volumes in attribute ', aname(1:icharlnf(aname)), ' (', &
         nnodes, ' vertices)'
      call to_writloga(trim(logmess))
   end if

contains

   ! Token k as text: a word as it is (in full, up to 132 characters,
   ! for a file name), a number with every digit.
   function token(k) result(t)
      integer, intent(in) :: k
      character(len=132) :: t
      integer :: lt
      select case (msgtype(k))
      case (1)
         write (t, '(i0)') imsgin(k)
      case (2)
         t = num_text(xmsgin(k))
      case default
         call token_full_lg(k, cmsgin(k), t, lt)
      end select
   end function token

   ! A word that is not an attribute name: one of cv_dual's keywords,
   ! attribute_cv_volume or a ccoef_* keyword.
   logical function our_word(w)
      character(len=*), intent(in) :: w
      our_word = is_keyword(w) .or. trim(w) == 'attribute_cv_volume' &
                 .or. findloc(skw, trim(w), 1) > 0
   end function our_word

   ! LaGriT's ERROR line, ierror_return 1.
   subroutine fail(why)
      character(len=*), intent(in) :: why
      call say('ERROR: '//why)
      ierror_return = 1
   end subroutine fail

end subroutine dump_control_volume
