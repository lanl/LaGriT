!-----------------------------------------------------------------------
! What connect says to the user (msgtty.f, delaunay.f, delaunay2d_lg.f).
!
! connect_type_ok     can connect work in this mesh object?
! connect_progress    a few lines while a large mesh is made
! hextotet_report     the new mesh object of hextotet
! connect_begin, connect_left, connect_flat, connect_report
!                     what came out of it
!-----------------------------------------------------------------------

! connect makes tets (3D) or triangles (2D) in the mesh object itself, so
! this must be one for tets or triangles. In one for other cells (hexes,
! quads, ...) the arrays for the cells have another layout, whether there
! are cells or not: connect wrote a wrong mesh there, or LaGriT stopped.
! Cells of the right kind may be there: they are replaced.
! In:  cmo      the mesh object
!      ntopo    3: tets wanted, 2: triangles
! Out: ierror   0, or 1 after an ERROR. Nothing is changed.
subroutine connect_type_ok(cmo, ntopo, ierror)
   use dump_control_volume_lg, only: to_writloga
   implicit none
   character(len=*), intent(in) :: cmo
   integer, intent(in) :: ntopo
   integer, intent(out) :: ierror
   integer :: nen, ncell, ilen, ityp, e
   character(len=8) :: want, kind
   character(len=80) :: ln
   ierror = 0
   call cmo_get_info('nodes_per_element', cmo, nen, ilen, ityp, e)
   if (e /= 0) return
   if (ntopo == 3 .and. nen == 4) return
   if (ntopo == 2 .and. nen == 3) return
   ierror = 1
   want = 'tets'
   kind = 'tet'
   if (ntopo == 2) then
      want = 'triangles'
      kind = 'triplane'
   end if
   call cmo_get_info('nelements', cmo, ncell, ilen, ityp, e)
   call to_writloga('ERROR connect: '//trim(cmo)//' is not a mesh '// &
                    'object for '//merge('triangles', 'tets     ', &
                                         ntopo == 2))
   write (ln, '(a,i0,a,i0,a)') '  Its cells have up to ', nen, &
      ' vertices (', ncell, ' cells now). Nothing is changed.'
   call to_writloga(ln)
   call to_writloga('  Copy the vertices to a new mesh object first:')
   call to_writloga('    cmo / create / mo_new / / / '//trim(kind))
   call to_writloga('    copypts / mo_new / '//trim(cmo))
   call to_writloga('    cmo / select / mo_new')
end subroutine connect_type_ok

! A line at each 5% of the vertices, but not sooner than 3 seconds after
! the last line: at most 20, none for a small mesh. For the vertices that
! connect adds between materials it begins at 0% again.
!    connect:  65% done    1950000 vertices   13162878 tets, 1 for later
! Vertices that could not be put in are tried again when the others are
! done, some of them many times. How long that takes is not known, so
! these lines have no percentage, and each waits twice as long as the
! last one (3, 6, 12, ... seconds): 10 lines in 50 minutes.
!    connect: tried again      37626 of      75252 vertices, 1561822 tets
! In:  done     vertices done in this pass, 0: the pass begins
!      all      vertices in this pass
!      ncell    cells so far
!      nfail    vertices left for the next pass
!      ntopo    3: the cells are tets, 2: triangles
! Called for every vertex; it looks at the clock only at each 5%.
subroutine connect_progress(done, all, ncell, nfail, ntopo)
   use dump_control_volume_lg, only: to_writloga
   implicit none
   integer, intent(in) :: done, all, ncell, nfail, ntopo
   integer, save :: next = 1        ! the next 5% step (1 to 20)
   integer, save :: before = 0      ! the clock at the last line
   integer, save :: left = 0        ! nfail at the end of the last pass
   integer, save :: wait = 3        ! seconds between two lines
   logical, save :: again = .false. ! a pass over vertices that failed
   integer :: now, rate
   character(len=160) :: ln
   character(len=9) :: what
   if (done == 0) then
      next = 1
      if (left > 0 .and. all == left) then
         again = .true.
      else
         again = .false.
         wait = 3
         call system_clock(before)
      end if
      left = 0
      return
   end if
   if (done == all) left = nfail
   if (20*done < next*all) return
   next = (20*done)/all + 1
   call system_clock(now, rate)
   if (now - before < wait*rate) return
   before = now
   what = 'tets'
   if (ntopo == 2) what = 'triangles'
   if (again) then
      wait = 2*wait
      write (ln, '(a,i11,a,i11,a,i0,1x,a)') ' connect: tried again', &
         done, ' of', all, ' vertices, ', ncell, trim(what)
   else
      write (ln, '(a,i4,a,i11,a,i11,1x,a)') ' connect:', &
         (100*done)/all, '% done', done, ' vertices', ncell, trim(what)
      if (nfail > 0) write (ln(len_trim(ln) + 1:), '(a,i0,a)') &
         ', ', nfail, ' for later'
   end if
   call to_writloga(trim(ln(1:80)))
   flush (6)
end subroutine connect_progress

!-----------------------------------------------------------------------
! The end of connect: how many cells and vertices, the vertices left out,
! the flat tets that are left, and the time. connect_begin: before it.
! connect_left(n): n vertices could not be connected. connect_flat(n): n
! flat tets are left (connect / exact / desliver).
!-----------------------------------------------------------------------
module connect_report_lg
   implicit none
   real*8, save :: t0 = 0.0d0
   integer, save :: nleft = 0, nflat = 0
end module connect_report_lg

subroutine connect_begin()
   use connect_report_lg, only: t0, nleft, nflat
   use dump_control_volume_lg, only: clock_now
   implicit none
   t0 = clock_now()
   nleft = 0
   nflat = 0
end subroutine connect_begin

subroutine connect_left(n)
   use connect_report_lg, only: nleft
   implicit none
   integer :: n
   nleft = n
end subroutine connect_left

subroutine connect_flat(n)
   use connect_report_lg, only: nflat
   implicit none
   integer :: n
   nflat = n
end subroutine connect_flat

! ntopo 3: tets, 2: triangles. msgtype(nwds): the kinds of the words of
! the command; a number in it: only some of the vertices
subroutine connect_report(ntopo, msgtype, nwds)
   use connect_report_lg, only: t0, nleft, nflat
   use dump_control_volume_lg, only: to_writloga, clock_now
   implicit none
   integer :: ntopo, nwds
   integer :: msgtype(nwds)
   character(len=32) :: cmo
   character(len=132) :: ln
   character(len=10) :: kind
   integer :: nn, ne, ilen, ityp, e
   real*8 :: t
   call cmo_get_name(cmo, e)
   call cmo_get_info('nnodes', cmo, nn, ilen, ityp, e)
   call cmo_get_info('nelements', cmo, ne, ilen, ityp, e)
   kind = 'tets'
   if (ntopo == 2) kind = 'triangles'
   if (nleft > 0) then
      write (ln, '(a,i0,a,i0,a,i0,a)') '  '//trim(cmo)//': ', ne, &
         ' '//trim(kind)//'; ', nleft, ' of ', nn, &
         ' vertices are NOT connected'
   else if (any(msgtype(2:nwds) == 1)) then
      write (ln, '(a,i0,a,i0,a)') '  '//trim(cmo)//': ', ne, &
         ' '//trim(kind)//', ', nn, ' vertices'
   else
      write (ln, '(a,i0,a,i0,a)') '  '//trim(cmo)//': ', ne, &
         ' '//trim(kind)//', all ', nn, ' vertices connected'
   end if
   call to_writloga(ln)
   if (nflat > 0) then
      write (ln, '(a,i0,a)') '  ', nflat, ' flat tets are left; '// &
         'they do not change the Voronoi cells (normal)'
      call to_writloga(ln)
   end if
   t = clock_now() - t0
   if (t < 1.0d0) then
      ln = 'LaGriT FINISH: connect'
   else
      write (ln, '(a,f0.1,a)') 'LaGriT FINISH: connect, ', t, ' s'
   end if
   call to_writloga(ln)
   call to_writloga(' ')
end subroutine connect_report

!-----------------------------------------------------------------------
! hextotet: the new mesh object cmo has nc cells with nen vertices each,
! and nn vertices. nflat of the cells have no volume; idone 1: they are
! already taken out.
!-----------------------------------------------------------------------
subroutine hextotet_report(cmo, nc, nn, nen, nflat, idone)
   use dump_control_volume_lg, only: to_writloga
   implicit none
   character(len=*) :: cmo
   integer :: nc, nn, nen, nflat, idone
   character(len=132) :: ln
   character(len=10) :: kind, size
   kind = 'tets'
   size = 'volume'
   if (nen == 3) kind = 'triangles'
   if (nen == 3) size = 'area'
   write (ln, '(a,i0,a,i0,a)') '  '//trim(cmo)//': ', nc, ' '// &
      trim(kind)//', ', nn, ' vertices'
   call to_writloga(ln)
   if (nflat > 0 .and. idone /= 1 .and. nen == 4) then
      write (ln, '(a,i0,a)') '  ', nflat, ' of the '//trim(kind)// &
         ' have no '//trim(size)//': use filter and rmpoint / '// &
         'zero_volume (normal'
      call to_writloga(ln)
      call to_writloga('  where a unit has no thickness)')
   end if
end subroutine hextotet_report

! stack / layers: a line of the table of the surfaces
subroutine stack_line(name, layer, imat, z)
   use dump_control_volume_lg, only: to_writloga, num_short
   implicit none
   character(len=*) :: name
   integer :: layer, imat
   real*8 :: z
   character(len=80) :: ln
   character(len=24) :: t
   t = num_short(z, 8)
   write (ln, '(2x,a21,i7,i10,a28)') name, layer, imat, adjustr(t)
   call to_writloga(ln)
end subroutine stack_line

! extract / surfmesh: the new mesh object
subroutine surfmesh_report(cmo)
   use dump_control_volume_lg, only: to_writloga
   implicit none
   character(len=*) :: cmo
   character(len=132) :: ln
   character(len=10) :: kind
   integer :: nn, ne, nen, ilen, ityp, e
   call cmo_get_info('nnodes', cmo, nn, ilen, ityp, e)
   call cmo_get_info('nelements', cmo, ne, ilen, ityp, e)
   call cmo_get_info('nodes_per_element', cmo, nen, ilen, ityp, e)
   if (e /= 0) return
   kind = 'cells'
   if (nen == 3) kind = 'triangles'
   if (nen == 2) kind = 'lines'
   write (ln, '(a,i0,a,i0,a)') '  '//trim(cmo)//': ', ne, ' '// &
      trim(kind)//', ', nn, ' vertices'
   call to_writloga(ln)
end subroutine surfmesh_report
