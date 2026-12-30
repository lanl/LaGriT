!-----------------------------------------------------------------------
! What connect says to the user (msgtty.f, delaunay.f, delaunay2d_lg.f).
!
! connect_type_ok     can connect work in this mesh object?
! connect_progress    a few lines while a large mesh is made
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
