!-----------------------------------------------------------------------
! condition: make a model fit to mesh. The LaGriT command
!
!   condition / thin_units / mo_out / mo_in / t_min, distance
!             [/ over, factor] [/ prefer, unit [unit ...]]
!
! thin_units: no unit of the mesh mo_in, tets or triangles, is left
! thinner than distance. Where a unit is thinner, it is cut off and that
! part goes to its neighbors. The surfaces between units do not move; the
! only new ones are the cuts, where a unit is over x distance thick.
!
! mo_out   a new mesh object of the same kind of cells (replaced if it is
!          there), and the current one afterwards: the vertices of mo_in
!          and new ones on the cuts, itetclr the new units, imt1 and itp1
!          to match (at a vertex between units imt1 is the largest of
!          them).
! mo_in    tets; or a model in 2D: triangles, all at the same z. They
!          face the same way in mo_out (if they do not all face one way
!          in mo_in: +z). itetclr
!          is the unit, over 0. It is not changed. Best: stacked layers,
!          where the vertices above and below a thin unit face each other.
! t_min    the smallest thickness that is left
! over     default 1.6, from 1 to 3. Larger: fewer cells in a Voronoi mesh
!          made later, more rock given away
! prefer   units that take a thin part first: the first one on the list
!          that touches a piece along a quarter of its surface gets it
!
! The method: thin_units_lg.f90. Triangles go there as a strip of tets,
! and one side of the strip comes back as mo_out. To see whether the
! result is fit to mesh: extract / surfmesh, then compute / plc_check / t_min.
!-----------------------------------------------------------------------
subroutine condition_lg(imsgin, xmsgin, cmsgin, msgtype, nwds, ierror)
   use thin_units_lg, only: model_t, thin_units, strip, front
   use dump_control_volume_lg, only: to_writloga, num_short, &
                                     clock_now, done_line
   implicit none
   integer :: nwds, ierror
   integer :: imsgin(nwds), msgtype(nwds)
   real*8 :: xmsgin(nwds)
   character(len=*) :: cmsgin(nwds)

   type(model_t) :: m
   ! the model as the command got it, and later as it gives it back: its
   ! cells with nc corners (4: tets, 3: triangles), their units, the units
   ! before, and their volumes or areas
   integer :: nc
   real*8, allocatable :: x(:, :), size_of(:)
   integer, allocatable :: cell(:, :), unit(:), unit0(:)
   real*8 :: z0                    ! triangles: their z, and whether
   logical :: down                 ! they all face -z (right-hand rule)
   integer :: geom                 ! and ndimensions_geom of mo_in
   character(len=32) :: mo_out, mo_in
   character(len=132) :: ln, why
   real*8 :: tmin, over, t00
   ! the number of each unit in the mesh object, smallest first; the
   ! units that take thin parts first, in the command and in m
   integer, allocatable :: id(:), prefer(:), first(:)
   integer :: i, e, ierr, nt0, nv0

   ierror = 1
   t00 = clock_now()
   call read_command(ierr)
   if (ierr /= 0) return
   call read_cells(ierr)
   if (ierr /= 0) return
   allocate (first(0))
   do i = 1, size(prefer)
      e = findloc(id, prefer(i), 1)
      if (e > 0) then
         first = [first, e]
      else
         write (ln, '(a,i0,a)') 'WARNING condition / thin_units: '// &
            'prefer: there is no unit ', prefer(i), ' in '//trim(mo_in)
         call to_writloga(ln)
      end if
   end do
   nt0 = size(cell, 2)
   nv0 = size(x, 2)
   if (nc == 3) then
      call strip(x, cell, unit, size(id), 2.0d0*tmin, m)
   else
      m%nt = nt0
      m%nv = nv0
      m%nu = size(id)
      call move_alloc(x, m%x)
      call move_alloc(cell, m%tet)
      call move_alloc(unit, m%unit)
   end if
   call thin_units(m, tmin, over, first, why)
   if (why /= ' ') then
      call fail(trim(mo_in)//': '//trim(why))
      return
   end if
   if (nc == 3) then
      call front(m, x, cell, unit, unit0)
      size_of = [(twice_area(cell(:, i))/2.0d0, i=1, size(cell, 2))]
      ! they face the way they came
      if (down) cell = cell([1, 3, 2], :)
   else
      x = m%x(:, 1:m%nv)
      cell = m%tet(:, 1:m%nt)
      unit = m%unit(1:m%nt)
      unit0 = m%unit0(1:m%nt)
      size_of = m%vol(1:m%nt)
   end if
   call report()
   call make_out()
   call done_line('CONDITION thin_units', t00)
   ierror = 0

contains

   subroutine fail(text)
      character(len=*), intent(in) :: text
      call to_writloga('ERROR condition / thin_units: '//text)
   end subroutine fail

   subroutine usage()
      call to_writloga('  condition / thin_units / mo_out / mo_in / '// &
                       't_min, distance')
      call to_writloga('            [/ over, factor] '// &
                       '[/ prefer, unit [unit ...]]')
   end subroutine usage

   ! The command's words into mo_out, mo_in, tmin, over and prefer.
   subroutine read_command(ier)
      integer, intent(out) :: ier
      integer :: k, j, e
      real*8 :: v
      character(len=32) :: key
      ier = 1
      tmin = 0.0d0
      over = 1.6d0
      allocate (prefer(0))
      e = 0
      if (nwds >= 2) then
         if (msgtype(2) == 3) then
            if (cmsgin(2) == 'thin_units') e = 1
         end if
      end if
      if (e == 0) then
         call to_writloga('ERROR condition: the second word must be '// &
                          'thin_units:')
         call usage()
         return
      end if
      e = 0
      if (nwds >= 4) then
         if (msgtype(3) == 3 .and. msgtype(4) == 3) e = 1
      end if
      if (e == 0) then
         call fail('mo_out and mo_in are needed:')
         call usage()
         return
      end if
      mo_out = cmsgin(3)
      mo_in = cmsgin(4)
      k = 5
      do while (k <= nwds)
         if (msgtype(k) /= 3) then
            call fail('a number where a keyword should be')
            return
         end if
         key = cmsgin(k)
         select case (key)
         case ('t_min', 'over')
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
            else
               over = v
               if (over < 1.0d0 .or. over > 3.0d0) then
                  call fail('over needs a number from 1 to 3')
                  return
               end if
            end if
            k = k + 2
         case ('prefer')
            j = k + 1
            do while (j <= nwds)
               if (msgtype(j) /= 1) exit
               if (any(prefer == imsgin(j))) then
                  write (ln, '(a,i0,a)') 'prefer: unit ', imsgin(j), &
                     ' is there twice'
                  call fail(trim(ln))
                  return
               end if
               prefer = [prefer, imsgin(j)]
               j = j + 1
            end do
            if (j == k + 1) then
               call fail('prefer needs one or more units, whole numbers')
               return
            end if
            k = j
         case default
            call fail('not an option: '//trim(key))
            return
         end select
      end do
      if (tmin <= 0.0d0) then
         call fail('t_min, distance is needed:')
         call usage()
         return
      end if
      call cmo_exist(mo_in, e)
      if (e /= 0) then
         call fail('no mesh object '//trim(mo_in))
         return
      end if
      if (mo_out == mo_in) then
         call fail('mo_out and mo_in need two names')
         return
      end if
      ier = 0
   end subroutine read_command

   ! mo_in into x, cell, unit and id. A child vertex counts as its
   ! parent, so that the units share their vertices; vertices on no cell
   ! are left out.
   subroutine read_cells(ier)
      integer, intent(out) :: ier
      pointer (ipx, xic), (ipy, yic), (ipz, zic), (ipc, itetclr)
      pointer (ipt, itet), (ipo, itetoff), (ipk, itettyp)
      pointer (ipp, itp1), (ips, isn1)
      real*8 :: xic(*), yic(*), zic(*)
      integer :: itet(*), itetoff(*), itettyp(*), itetclr(*), itp1(*), &
                 isn1(*)
      integer, allocatable :: parent(:), new(:)
      integer :: nn, ne, ilen, ityp, i, j, n, v, big, small
      ier = 1
      call cmo_get_info('nnodes', mo_in, nn, ilen, ityp, e)
      call cmo_get_info('nelements', mo_in, ne, ilen, ityp, e)
      if (nn < 3 .or. ne < 1) then
         call fail(trim(mo_in)//' has no tets or triangles')
         return
      end if
      call cmo_get_info('ndimensions_geom', mo_in, geom, ilen, ityp, e)
      call cmo_get_info('xic', mo_in, ipx, ilen, ityp, e)
      call cmo_get_info('yic', mo_in, ipy, ilen, ityp, e)
      call cmo_get_info('zic', mo_in, ipz, ilen, ityp, e)
      call cmo_get_info('itet', mo_in, ipt, ilen, ityp, e)
      call cmo_get_info('itetoff', mo_in, ipo, ilen, ityp, e)
      call cmo_get_info('itettyp', mo_in, ipk, ilen, ityp, e)
      call cmo_get_info('itetclr', mo_in, ipc, ilen, ityp, e)
      call cmo_get_info('itp1', mo_in, ipp, ilen, ityp, e)
      call cmo_get_info('isn1', mo_in, ips, ilen, ityp, e)
      ! cell types 5 and 3 are tets and triangles (local_element.h,
      ! ifelmtet and ifelmtri)
      if (all(itettyp(1:ne) == 5)) then
         nc = 4
      else if (all(itettyp(1:ne) == 3)) then
         nc = 3
      else
         call fail(trim(mo_in)//' must be tets only, or triangles only')
         call to_writloga('  hexes, prisms: grid2grid or hextotet / 24 '// &
                          'first; quads: grid2grid / quadtotri2')
         return
      end if
      if (any(itetclr(1:ne) < 1)) then
         call fail(trim(mo_in)//': itetclr must be over 0 everywhere')
         return
      end if

      allocate (parent(nn), new(nn), cell(nc, ne), unit(ne))
      call unpackpc(nn, itp1, isn1, parent)
      new = 0
      do i = 1, ne
         do j = 1, nc
            v = parent(itet(itetoff(i) + j))
            cell(j, i) = v
            new(v) = 1
         end do
      end do
      n = 0
      do v = 1, nn
         if (new(v) == 0) cycle
         n = n + 1
         new(v) = n
      end do
      allocate (x(3, n))
      do v = 1, nn
         if (new(v) > 0) x(:, new(v)) = [xic(v), yic(v), zic(v)]
      end do
      do i = 1, ne
         cell(:, i) = new(cell(:, i))
      end do
      call check_shape(e)
      if (e /= 0) return

      ! the units as 1, 2, ..., nu
      allocate (id(0))
      small = minval(itetclr(1:ne))
      big = maxval(itetclr(1:ne))
      do
         id = [id, small]
         if (small == big) exit
         i = small
         small = big
         do n = 1, ne
            if (itetclr(n) > i) small = min(small, itetclr(n))
         end do
      end do
      do i = 1, ne
         unit(i) = findloc(id, itetclr(i), 1)
      end do
      ier = 0
   end subroutine read_cells

   ! No tet may be inside out (LaGriT's order of the vertices). Triangles
   ! must have one z. Here they are all made to face +z; down: all of them
   ! faced -z, so mo_out's will too.
   subroutine check_shape(ier)
      integer, intent(out) :: ier
      real*8 :: a(3), b(3), c(3), vol
      integer :: n
      ier = 1
      if (nc == 3) then
         z0 = x(3, 1)
         if (maxval(abs(x(3, :) - z0)) > 1.0d-9* &
             max(maxval(x(1, :)) - minval(x(1, :)), &
                 maxval(x(2, :)) - minval(x(2, :)))) then
            call fail(trim(mo_in)//': triangles must all have the same z')
            return
         end if
         down = all([(twice_area(cell(:, i)) <= 0.0d0, i=1, size(cell, 2))])
         do i = 1, size(cell, 2)
            if (twice_area(cell(:, i)) < 0.0d0) &
               cell(2:3, i) = cell([3, 2], i)
         end do
         ier = 0
         return
      end if
      n = 0
      do i = 1, size(cell, 2)
         a = x(:, cell(2, i)) - x(:, cell(1, i))
         b = x(:, cell(3, i)) - x(:, cell(1, i))
         c = x(:, cell(4, i)) - x(:, cell(1, i))
         vol = a(1)*(b(2)*c(3) - b(3)*c(2)) &
               + a(2)*(b(3)*c(1) - b(1)*c(3)) &
               + a(3)*(b(1)*c(2) - b(2)*c(1))
         if (vol < -1.0d-10*max(norm2(a), norm2(b), norm2(c))**3) n = n + 1
      end do
      if (n > 0) then
         write (ln, '(a,i0,a)') trim(mo_in)//': ', n, &
            ' tets are inside out'
         call fail(trim(ln))
         return
      end if
      ier = 0
   end subroutine check_shape

   ! Of a triangle with the vertices t; under 0 if they go clockwise.
   real*8 function twice_area(t)
      integer, intent(in) :: t(3)
      twice_area = (x(1, t(2)) - x(1, t(1)))*(x(2, t(3)) - x(2, t(1))) &
                   - (x(1, t(3)) - x(1, t(1)))*(x(2, t(2)) - x(2, t(1)))
   end function twice_area

   ! For each unit its volume (triangles: area) before and after, and
   ! what went where.
   subroutine report()
      real*8, allocatable :: move(:, :)
      real*8 :: v0, v1
      integer :: u, w
      logical :: some
      real*8 :: went(m%nu)
      character(len=60) :: part
      character(len=6) :: what
      character(len=9) :: cells
      what = merge('volume', 'area  ', nc == 4)
      cells = merge('tets     ', 'triangles', nc == 4)
      allocate (move(m%nu, m%nu))
      move = 0.0d0
      do i = 1, size(unit)
         u = unit0(i)
         w = unit(i)
         move(u, w) = move(u, w) + size_of(i)
      end do
      call to_writloga(' ')
      write (ln, '(a,es11.4,a,f6.3)') 'condition / thin_units: '// &
         trim(mo_in)//', t_min', tmin, ', over', over
      call log_detail(ln)
      call to_writloga('condition / thin_units: '//trim(mo_in)// &
                       ', parts thinner than '//trim(num_short(tmin, 6)) &
                       //' go to a neighbor')
      write (ln, '(a,i0,a,i0,a,i0,a,i0)') '  '//trim(cells)//': ', nt0, &
         ' -> ', size(unit), ', vertices: ', nv0, ' -> ', size(x, 2)
      call log_detail(ln)
      some = .false.
      do u = 1, m%nu
         do w = 1, m%nu
            if (w /= u .and. move(u, w) > 0.0d0) some = .true.
         end do
      end do
      if (.not. some) then
         call to_writloga('  nothing to do: no unit is thinner')
         return
      end if
      ! every unit, the ones that did not change too
      call to_writloga('    unit   '//what//' before    '//what// &
                       ' after    change')
      do u = 1, m%nu
         v0 = sum(move(u, :))
         v1 = sum(move(:, u))
         if (v1 > 0.0d0) then
            write (ln, '(i8,es16.6,es16.6,f10.2,a)') id(u), v0, v1, &
               100.0d0*(v1/v0 - 1.0d0), '%'
         else
            write (ln, '(i8,es16.6,es16.6,a)') id(u), v0, v1, &
               '       gone'
         end if
         ! where its thin parts went, the largest part first
         went = move(u, :)
         went(u) = 0.0d0
         part = '(all to'
         do w = 1, 3
            i = maxloc(went, 1)
            if (went(i) <= 0.0d0) exit
            if (w > 1) part = trim(part)//','
            write (part(len_trim(part) + 2:), '(i0)') id(i)
            went(i) = 0.0d0
         end do
         if (w > 1) then
            if (any(went > 0.0d0)) part = trim(part)//', ...'
            if (w > 2 .or. any(went > 0.0d0)) part = '(to'//part(8:)
            ln = trim(ln)//'   '//trim(part)//')'
         end if
         call to_writloga(ln)
      end do
      v0 = 0.0d0
      do u = 1, m%nu
         v0 = v0 + sum(move(u, :)) - move(u, u)
      end do
      call to_writloga('  '//trim(num_short(100.0d0*v0/sum(move), 2))// &
                       '% of the model changed its unit.')
      call log_detail('  What went:')
      do u = 1, m%nu
         do w = 1, m%nu
            if (w == u .or. move(u, w) <= 0.0d0) cycle
            write (ln, '(4x,i0,a,i0,a,es13.6,a,f7.2,a,i0)') id(u), &
               ' -> ', id(w), ': '//trim(what), move(u, w), ',', &
               100.0d0*move(u, w)/sum(move(u, :)), '% of ', id(u)
            call log_detail(ln)
         end do
      end do
   end subroutine report

   ! The new mesh object; it becomes the current one.
   subroutine make_out()
      pointer (ipx, xic), (ipy, yic), (ipz, zic), (ipc, itetclr)
      pointer (ipt, itet), (ipo, itetoff), (ipj, jtetoff), (ipk, itettyp)
      real*8 :: xic(*), yic(*), zic(*)
      integer :: itet(*), itetoff(*), jtetoff(*), itettyp(*), itetclr(*)
      integer :: ilen, ityp, v, ne
      character(len=8) :: kind
      ! triangles can be a mesh object in 2D (triplane) or in space (tri)
      kind = 'tet'
      if (nc == 3) kind = merge('triplane', 'tri     ', geom == 2)
      ne = size(unit)
      call hf_quiet(1_8)
      call cmo_exist(mo_out, e)
      if (e == 0) call dotask('cmo/delete/'//trim(mo_out)// &
                              ' ; finish', e)
      call dotask('cmo/create/'//trim(mo_out)//'///'//trim(kind)// &
                  ' ; finish', e)
      call cmo_set_info('nnodes', mo_out, size(x, 2), 1, 1, e)
      call cmo_set_info('nelements', mo_out, ne, 1, 1, e)
      call cmo_newlen(mo_out, e)
      call cmo_get_info('xic', mo_out, ipx, ilen, ityp, e)
      call cmo_get_info('yic', mo_out, ipy, ilen, ityp, e)
      call cmo_get_info('zic', mo_out, ipz, ilen, ityp, e)
      call cmo_get_info('itet', mo_out, ipt, ilen, ityp, e)
      call cmo_get_info('itetoff', mo_out, ipo, ilen, ityp, e)
      call cmo_get_info('jtetoff', mo_out, ipj, ilen, ityp, e)
      call cmo_get_info('itettyp', mo_out, ipk, ilen, ityp, e)
      call cmo_get_info('itetclr', mo_out, ipc, ilen, ityp, e)
      do v = 1, size(x, 2)
         xic(v) = x(1, v)
         yic(v) = x(2, v)
         zic(v) = z0
         if (nc == 4) zic(v) = x(3, v)
      end do
      do i = 1, ne
         ! ifelmtet, ifelmtri
         itettyp(i) = merge(5, 3, nc == 4)
         itetoff(i) = nc*(i - 1)
         jtetoff(i) = nc*(i - 1)
         itet(nc*(i - 1) + 1:nc*i) = cell(:, i)
         itetclr(i) = id(unit(i))
      end do
      call geniee_cmo(mo_out)
      call dotask('resetpts/cell_color ; finish', e)
      call dotask('resetpts/itp ; finish', e)
      call hf_quiet(0_8)
      write (ln, '(a,i0,a,i0,a)') '  '//trim(mo_out)//': ', ne, &
         trim(merge(' tets     ', ' triangles', nc == 4))//', ', &
         size(x, 2), ' vertices; now the current mesh object'
      call to_writloga(ln)
   end subroutine make_out

end subroutine condition_lg
