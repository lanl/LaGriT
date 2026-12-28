!-----------------------------------------------------------------------
! condition: make a model fit to mesh. The LaGriT command
!
!   condition / thin_units / mo_out / mo_tet / t_min, distance
!             [/ over, factor] [/ prefer, unit [unit ...]]
!
! thin_units: no unit of the tet mesh mo_tet is left thinner than
! distance. Where a unit is thinner, it is cut off and that part goes to
! its neighbors. The surfaces between units do not move; the only new
! ones are the cuts, where a unit is over x distance thick.
!
! mo_out   a new mesh object of tets (replaced if it is there), and the
!          current one afterwards: the vertices of mo_tet and new ones
!          on the cuts, itetclr the new units, imt1 and itp1 to match
!          (at a vertex between units imt1 is the largest of them).
! mo_tet   tets; itetclr is the unit, over 0. It is not changed. Best:
!          stacked layers, where the vertices above and below a thin unit
!          face each other.
! t_min    the smallest thickness that is left
! over     default 1.6, from 1 to 3. Larger: fewer cells in a Voronoi mesh
!          made later, more rock given away
! prefer   units that take a thin part first: the first one on the list
!          that touches a piece along a quarter of its surface gets it
!
! The method: thin_units_lg.f90. To see whether the result is fit to
! mesh: extract / surfmesh, then compute / plc_check / t_min.
!-----------------------------------------------------------------------
subroutine condition_lg(imsgin, xmsgin, cmsgin, msgtype, nwds, ierror)
   use thin_units_lg, only: model_t, thin_units
   use dump_control_volume_lg, only: to_writloga
   implicit none
   integer :: nwds, ierror
   integer :: imsgin(nwds), msgtype(nwds)
   real*8 :: xmsgin(nwds)
   character(len=*) :: cmsgin(nwds)

   type(model_t) :: m
   character(len=32) :: mo_out, mo_tet
   character(len=132) :: ln, why
   real*8 :: tmin, over
   ! the number of each unit in the mesh object, smallest first; the
   ! units that take thin parts first, in the command and in m
   integer, allocatable :: id(:), prefer(:), first(:)
   integer :: i, e, ierr, nt0, nv0

   ierror = 1
   call read_command(ierr)
   if (ierr /= 0) return
   call read_tets(ierr)
   if (ierr /= 0) return
   allocate (first(0))
   do i = 1, size(prefer)
      e = findloc(id, prefer(i), 1)
      if (e > 0) then
         first = [first, e]
      else
         write (ln, '(a,i0,a)') 'WARNING condition / thin_units: '// &
            'prefer: there is no unit ', prefer(i), ' in '//trim(mo_tet)
         call to_writloga(ln)
      end if
   end do
   nt0 = m%nt
   nv0 = m%nv
   call thin_units(m, tmin, over, first, why)
   if (why /= ' ') then
      call fail(trim(mo_tet)//': '//trim(why))
      return
   end if
   call report()
   call make_out()
   call to_writloga('CONDITION thin_units: Done.')
   ierror = 0

contains

   subroutine fail(text)
      character(len=*), intent(in) :: text
      call to_writloga('ERROR condition / thin_units: '//text)
   end subroutine fail

   subroutine usage()
      call to_writloga('  condition / thin_units / mo_out / mo_tet / '// &
                       't_min, distance')
      call to_writloga('            [/ over, factor] '// &
                       '[/ prefer, unit [unit ...]]')
   end subroutine usage

   ! The command's words into mo_out, mo_tet, tmin, over and prefer.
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
         call fail('mo_out and mo_tet are needed:')
         call usage()
         return
      end if
      mo_out = cmsgin(3)
      mo_tet = cmsgin(4)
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
      call cmo_exist(mo_tet, e)
      if (e /= 0) then
         call fail('no mesh object '//trim(mo_tet))
         return
      end if
      if (mo_out == mo_tet) then
         call fail('mo_out and mo_tet need two names')
         return
      end if
      ier = 0
   end subroutine read_command

   ! mo_tet into m and id. A child vertex counts as its parent, so that
   ! the units share their vertices; vertices on no tet are left out.
   subroutine read_tets(ier)
      integer, intent(out) :: ier
      pointer (ipx, xic), (ipy, yic), (ipz, zic), (ipc, itetclr)
      pointer (ipt, itet), (ipo, itetoff), (ipk, itettyp)
      pointer (ipp, itp1), (ips, isn1)
      real*8 :: xic(*), yic(*), zic(*)
      integer :: itet(*), itetoff(*), itettyp(*), itetclr(*), itp1(*), &
                 isn1(*)
      integer, allocatable :: parent(:), new(:)
      integer :: nn, ilen, ityp, i, j, n, v, big, small
      real*8 :: a(3), b(3), c(3), vol
      ier = 1
      call cmo_get_info('nnodes', mo_tet, nn, ilen, ityp, e)
      call cmo_get_info('nelements', mo_tet, m%nt, ilen, ityp, e)
      if (nn < 4 .or. m%nt < 1) then
         call fail(trim(mo_tet)//' has no tets')
         return
      end if
      call cmo_get_info('xic', mo_tet, ipx, ilen, ityp, e)
      call cmo_get_info('yic', mo_tet, ipy, ilen, ityp, e)
      call cmo_get_info('zic', mo_tet, ipz, ilen, ityp, e)
      call cmo_get_info('itet', mo_tet, ipt, ilen, ityp, e)
      call cmo_get_info('itetoff', mo_tet, ipo, ilen, ityp, e)
      call cmo_get_info('itettyp', mo_tet, ipk, ilen, ityp, e)
      call cmo_get_info('itetclr', mo_tet, ipc, ilen, ityp, e)
      call cmo_get_info('itp1', mo_tet, ipp, ilen, ityp, e)
      call cmo_get_info('isn1', mo_tet, ips, ilen, ityp, e)
      ! cell type 5 is a tet (local_element.h, ifelmtet)
      if (any(itettyp(1:m%nt) /= 5)) then
         call fail(trim(mo_tet)//' must be tets only')
         call to_writloga('  hexes, prisms: grid2grid or hextotet / 24 '// &
                          'first')
         return
      end if
      if (any(itetclr(1:m%nt) < 1)) then
         call fail(trim(mo_tet)//': itetclr must be over 0 everywhere')
         return
      end if

      allocate (parent(nn), new(nn), m%tet(4, m%nt), m%unit(m%nt))
      call unpackpc(nn, itp1, isn1, parent)
      new = 0
      do i = 1, m%nt
         do j = 1, 4
            v = parent(itet(itetoff(i) + j))
            m%tet(j, i) = v
            new(v) = 1
         end do
      end do
      n = 0
      do v = 1, nn
         if (new(v) == 0) cycle
         n = n + 1
         new(v) = n
      end do
      m%nv = n
      allocate (m%x(3, n))
      do v = 1, nn
         if (new(v) > 0) m%x(:, new(v)) = [xic(v), yic(v), zic(v)]
      end do
      do i = 1, m%nt
         m%tet(:, i) = new(m%tet(:, i))
      end do

      ! no tet may be inside out (LaGriT's order of the vertices)
      n = 0
      do i = 1, m%nt
         a = m%x(:, m%tet(2, i)) - m%x(:, m%tet(1, i))
         b = m%x(:, m%tet(3, i)) - m%x(:, m%tet(1, i))
         c = m%x(:, m%tet(4, i)) - m%x(:, m%tet(1, i))
         vol = a(1)*(b(2)*c(3) - b(3)*c(2)) &
               + a(2)*(b(3)*c(1) - b(1)*c(3)) &
               + a(3)*(b(1)*c(2) - b(2)*c(1))
         if (vol < -1.0d-10*max(norm2(a), norm2(b), norm2(c))**3) n = n + 1
      end do
      if (n > 0) then
         write (ln, '(a,i0,a)') trim(mo_tet)//': ', n, &
            ' tets are inside out'
         call fail(trim(ln))
         return
      end if

      ! the units as 1, 2, ..., nu
      allocate (id(0))
      small = minval(itetclr(1:m%nt))
      big = maxval(itetclr(1:m%nt))
      do
         id = [id, small]
         if (small == big) exit
         i = small
         small = big
         do n = 1, m%nt
            if (itetclr(n) > i) small = min(small, itetclr(n))
         end do
      end do
      m%nu = size(id)
      do i = 1, m%nt
         m%unit(i) = findloc(id, itetclr(i), 1)
      end do
      ier = 0
   end subroutine read_tets

   ! For each unit its volume before and after, and what went where.
   subroutine report()
      real*8, allocatable :: move(:, :)
      real*8 :: v0, v1
      integer :: u, w
      logical :: some
      allocate (move(m%nu, m%nu))
      move = 0.0d0
      do i = 1, m%nt
         u = m%unit0(i)
         w = m%unit(i)
         move(u, w) = move(u, w) + m%vol(i)
      end do
      call to_writloga(' ')
      write (ln, '(a,es11.4,a,f6.3)') 'condition / thin_units: '// &
         trim(mo_tet)//', t_min', tmin, ', over', over
      call to_writloga(ln)
      write (ln, '(a,i0,a,i0,a,i0,a,i0)') '  tets: ', nt0, ' -> ', m%nt, &
         ', vertices: ', nv0, ' -> ', m%nv
      call to_writloga(ln)
      some = .false.
      do u = 1, m%nu
         v0 = sum(move(u, :))
         v1 = sum(move(:, u))
         if (all(move(u, :) <= 0.0d0 .or. [(w == u, w=1, m%nu)]) .and. &
             all(move(:, u) <= 0.0d0 .or. [(w == u, w=1, m%nu)])) cycle
         if (.not. some) call to_writloga( &
            '      unit   volume before    volume after    change')
         some = .true.
         if (v1 > 0.0d0) then
            write (ln, '(i10,2es16.6,f9.2,a)') id(u), v0, v1, &
               100.0d0*(v1/v0 - 1.0d0), '%'
         else
            write (ln, '(i10,2es16.6,a)') id(u), v0, v1, '     gone'
         end if
         call to_writloga(ln)
      end do
      if (.not. some) then
         call to_writloga('  nothing to do: no unit is thinner')
         return
      end if
      call to_writloga('  the other units are as they were. What went:')
      do u = 1, m%nu
         do w = 1, m%nu
            if (w == u .or. move(u, w) <= 0.0d0) cycle
            write (ln, '(4x,i0,a,i0,a,es13.6,a,f7.2,a,i0)') id(u), &
               ' -> ', id(w), ': volume', move(u, w), ',', &
               100.0d0*move(u, w)/sum(move(u, :)), '% of ', id(u)
            call to_writloga(ln)
         end do
      end do
   end subroutine report

   ! The new mesh object; it becomes the current one.
   subroutine make_out()
      pointer (ipx, xic), (ipy, yic), (ipz, zic), (ipc, itetclr)
      pointer (ipt, itet), (ipo, itetoff), (ipj, jtetoff), (ipk, itettyp)
      real*8 :: xic(*), yic(*), zic(*)
      integer :: itet(*), itetoff(*), jtetoff(*), itettyp(*), itetclr(*)
      integer :: ilen, ityp, v
      call hf_quiet(1_8)
      call cmo_exist(mo_out, e)
      if (e == 0) call dotask('cmo/delete/'//trim(mo_out)// &
                              ' ; finish', e)
      call dotask('cmo/create/'//trim(mo_out)//'///tet ; finish', e)
      call cmo_set_info('nnodes', mo_out, m%nv, 1, 1, e)
      call cmo_set_info('nelements', mo_out, m%nt, 1, 1, e)
      call cmo_newlen(mo_out, e)
      call cmo_get_info('xic', mo_out, ipx, ilen, ityp, e)
      call cmo_get_info('yic', mo_out, ipy, ilen, ityp, e)
      call cmo_get_info('zic', mo_out, ipz, ilen, ityp, e)
      call cmo_get_info('itet', mo_out, ipt, ilen, ityp, e)
      call cmo_get_info('itetoff', mo_out, ipo, ilen, ityp, e)
      call cmo_get_info('jtetoff', mo_out, ipj, ilen, ityp, e)
      call cmo_get_info('itettyp', mo_out, ipk, ilen, ityp, e)
      call cmo_get_info('itetclr', mo_out, ipc, ilen, ityp, e)
      do v = 1, m%nv
         xic(v) = m%x(1, v)
         yic(v) = m%x(2, v)
         zic(v) = m%x(3, v)
      end do
      do i = 1, m%nt
         itettyp(i) = 5
         itetoff(i) = 4*(i - 1)
         jtetoff(i) = 4*(i - 1)
         itet(4*i - 3:4*i) = m%tet(:, i)
         itetclr(i) = id(m%unit(i))
      end do
      call geniee_cmo(mo_out)
      call dotask('resetpts/cell_color ; finish', e)
      call dotask('resetpts/itp ; finish', e)
      call hf_quiet(0_8)
      write (ln, '(a,i0,a,i0,a)') '  '//trim(mo_out)//': ', m%nt, &
         ' tets, ', m%nv, ' vertices; now the current mesh object'
      call to_writloga(ln)
   end subroutine make_out

end subroutine condition_lg
