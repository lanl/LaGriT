!-----------------------------------------------------------------------
! readvtu: the LaGriT command
!
!   read / vtu / file_name / mo_name
!   read / file.vtu / mo_name
!
! Reads a VTK XML unstructured grid (.vtu), as dump / vtu and ParaView
! write it, into a new or empty mesh object. Called by readdump. The
! manual: docs/pages/docs/read_vtu.md.
!
! What is read
!   points       as x y z
!   cells        points, lines, triangles, quads, tets, pyramids,
!                prisms and hexes, in one mesh object (hybrid if they
!                differ), and VTK's pixels and voxels as quads and
!                hexes. The vertices of a cell stand in the file in
!                LaGriT's own order (see dumpvtu.f90). Any other type
!                (polygons, polyhedra, curved cells) is an ERROR.
!   attributes   integers as VINT, reals as VDOUBLE, one value or
!                three (a vector) per vertex or cell. itetclr, imt1,
!                itp1, icr1 and isn1 fill the mesh object's own.
!   left out     the arrays vertex and cell when they are 1, 2, 3, ...
!                (dump / vtu writes them for ParaView)
!   A file of point cells only, one for each vertex in order, and no
!   cell data (dump / vtu of a mesh object with vertices only) gives a
!   mesh object with vertices and no cells.
!
! The ways a .vtu file holds its values; all are read but compressed:
!   ascii      text, between <DataArray ...> and </DataArray>
!   binary     base64 (4 letters for 3 bytes), in the same place
!   appended   at the end of the file, after <AppendedData ...> _ ,
!              as bytes (raw) or as base64; the array's offset says
!              where
!   Before the values of a binary array stands their size in bytes
!   (header_type). Values are in the byte order the file names.
!
! How it works
!   1 scan_mesh walks through the XML tags and notes where the points
!     and the cells are.
!   2 read_mesh reads the cell types first, which give the shape of
!     the mesh object, then everything straight into its arrays. No
!     temporary arrays: only the buffers below.
!   3 scan_attributes walks through the tags again and reads each
!     attribute as it comes.
!   4 avs_finish_mesh (readavs.f) does what read / avs does last.
!   The first problem calls fail, which keeps its message; everything
!   after it returns at once, and readvtu empties the mesh object.
!-----------------------------------------------------------------------
module readvtu_lg
   use, intrinsic :: iso_fortran_env, only: int8, int16, int32, int64, &
                                            real32, real64
   implicit none
   private
   public :: read_vtu_mo

   ! the first problem (blank: none)
   character(len=300) :: problem

   ! the file: its unit and size, and a window on it. cbuf(1:nc) holds
   ! the bytes from place cplace on; cbuf(cp:cp) is the next one.
   integer, parameter :: ncbuf = 65536
   integer :: lu, nc, cp
   integer(int64) :: fsize, cplace
   character(len=ncbuf) :: cbuf

   ! what the first tags say of the whole file
   logical :: swap, compressed, appended64
   integer :: nhead                  ! bytes of the size before a block
   integer(int64) :: append_place    ! the first byte of appended data

   ! an array of the file, from its tag
   type array_t
      logical :: there = .false.
      character(len=256) :: name = ' '
      character(len=8) :: vtype = ' '
      character(len=8) :: form = ' '
      integer :: ncomp = 1
      integer(int64) :: offset = 0   ! in the appended data
      integer(int64) :: place = 0    ! the byte after the tag
   end type array_t

   ! the array being read (open_array): its values wait in ibuf or rbuf
   integer, parameter :: nbuf = 8192
   type(array_t) :: now
   integer(int64) :: nleft           ! values still to come
   logical :: is_int, base64
   integer :: nbyte                  ! bytes of a value
   integer(int64) :: ibuf(nbuf)
   real(real64) :: rbuf(nbuf)
   character(len=8*nbuf) :: bytes
   ! base64 bytes decoded and not used yet
   integer :: nwait, iwait
   character(len=3) :: waiting

   ! the cell types: LaGriT's type and vertices for each VTK type
   integer, parameter :: mxvtk = 100
   integer :: lg_of(0:mxvtk), nvert_of(0:mxvtk)

contains

   ! Reads file fname into mesh object mo, which is empty and current.
   !   out  nnodes, nelements  its vertices and cells
   !        nva, nca           attributes read (vertex, cell)
   !        how                ascii or binary, for the message
   !        why                blank, or what is wrong (then the mesh
   !                           object may hold a part of the file)
   subroutine read_vtu_mo(fname, mo, nnodes, nelements, nva, nca, how, &
                          why)
      character(len=*), intent(in) :: fname, mo
      integer, intent(out) :: nnodes, nelements, nva, nca
      character(len=*), intent(out) :: how, why
      type(array_t) :: points, conn, offs, types
      logical :: cell_data
      integer :: ios, have_imt, have_itp

      problem = ' '
      nnodes = 0
      nelements = 0
      nva = 0
      nca = 0
      have_imt = 0
      have_itp = 0
      how = 'binary'
      open (newunit=lu, file=fname, status='old', access='stream', &
            form='unformatted', action='read', iostat=ios)
      if (ios /= 0) then
         why = 'the file cannot be opened'
         return
      end if
      inquire (unit=lu, size=fsize)
      call set_types()
      call scan_mesh(nnodes, nelements, points, conn, offs, types, &
                     cell_data)
      if (points%form == 'ascii') how = 'ascii'
      if (good()) call read_mesh(mo, nnodes, nelements, points, conn, &
                                 offs, types, cell_data)
      if (good()) call scan_attributes(mo, nnodes, nelements, nva, &
                                       nca, have_imt, have_itp)
      close (lu)
      if (good()) then
         call avs_finish_mesh(mo, nnodes, nelements, have_imt, have_itp)
         call check_volumes(mo, nelements)
      end if
      why = problem
   end subroutine read_vtu_mo

   ! Keeps the first problem.
   subroutine fail(text)
      character(len=*), intent(in) :: text
      if (problem == ' ') problem = text
   end subroutine fail

   logical function good()
      good = problem == ' '
   end function good

   !--------------------------------------------------------------------
   ! The mesh
   !--------------------------------------------------------------------

   ! Fills lg_of and nvert_of: LaGriT's cell type (0: not read) and the
   ! number of vertices of each VTK cell type. LaGriT's types come from
   ! avs_cell_table (avs_cells.f), as in dumpvtu.f90.
   subroutine set_types()
      ! VTK's pt, line, tri, quad, tet, pyr, prism, hex
      integer, parameter :: vtk(8) = [1, 3, 5, 9, 10, 14, 13, 12]
      character(len=8) :: cname
      integer :: k, lname, ityp, nvert, njtet, lperm(8)
      lg_of = 0
      nvert_of = 0
      do k = 1, 8
         call avs_cell_table(k, cname, lname, ityp, nvert, njtet, lperm)
         lg_of(vtk(k)) = ityp
         nvert_of(vtk(k)) = nvert
      end do
      ! VTK's pixel and voxel: a quad and a hex, in another order
      lg_of(8) = lg_of(9)
      nvert_of(8) = 4
      lg_of(11) = lg_of(12)
      nvert_of(11) = 8
   end subroutine set_types

   ! The first walk through the tags: what kind of file it is, the
   ! numbers of vertices and cells, and where the points and the cells
   ! are. cell_data: there is an array in CellData.
   subroutine scan_mesh(nnodes, nelements, points, conn, offs, types, &
                        cell_data)
      integer, intent(out) :: nnodes, nelements
      type(array_t), intent(out) :: points, conn, offs, types
      logical, intent(out) :: cell_data
      character(len=4096) :: tag
      character(len=16) :: section
      character(len=256) :: val
      type(array_t) :: a
      integer :: npiece
      logical :: more, vtk_file, big, big_here

      nnodes = 0
      nelements = 0
      npiece = 0
      cell_data = .false.
      vtk_file = .false.
      append_place = 0
      section = ' '
      call go_to(1_int64)
      do
         call next_tag(tag, more)
         if (.not. more) exit
         if (is_tag(tag, 'VTKFile')) then
            vtk_file = .true.
            val = value_of(tag, 'type')
            if (val /= 'UnstructuredGrid') then
               call fail('it is a VTK file of type '//trim(val)// &
                         '; only UnstructuredGrid is read')
               return
            end if
            nhead = 4
            if (value_of(tag, 'header_type') == 'UInt64') nhead = 8
            compressed = value_of(tag, 'compressor') /= ' '
            ! the bytes are swapped when the file has the other order
            big = value_of(tag, 'byte_order') == 'BigEndian'
            big_here = transfer(1_int64, 1_int8) /= 1_int8
            swap = big .neqv. big_here
         else if (.not. vtk_file) then
            if (tag(1:1) /= '?' .and. tag(1:1) /= '!') exit
         else if (is_tag(tag, 'Piece')) then
            npiece = npiece + 1
            if (npiece > 1) then
               call fail('it has more than one Piece; in ParaView, '// &
                         'save the data with all pieces merged')
               return
            end if
            nnodes = int_of(tag, 'NumberOfPoints', -1_int64)
            nelements = int_of(tag, 'NumberOfCells', -1_int64)
         else if (is_tag(tag, 'DataArray')) then
            call get_array(tag, a)
            if (section == 'Points') points = a
            if (section == 'Cells') then
               if (a%name == 'connectivity') conn = a
               if (a%name == 'offsets') offs = a
               if (a%name == 'types') types = a
            end if
            if (section == 'CellData') cell_data = .true.
         else if (is_tag(tag, 'AppendedData')) then
            ! the data start after the first _ ; the tags end here
            appended64 = value_of(tag, 'encoding') /= 'raw'
            call skip_past('_', more)
            if (more) append_place = here()
            exit
         else
            call follow(tag, section)
         end if
         if (.not. good()) return
      end do

      if (.not. vtk_file) then
         call fail('it is not a VTK XML file (.vtu)')
      else if (npiece == 0 .or. nnodes < 0 .or. nelements < 0) then
         call fail('it has no Piece with its numbers of points '// &
                   'and cells')
      else if (nnodes == 0) then
         call fail('it has no points')
      else if (.not. points%there) then
         call fail('the array of the points is missing')
      else if (points%ncomp /= 3) then
         call fail('the points do not have 3 coordinates')
      else if (nelements > 0 .and. .not. (conn%there .and. &
                                 offs%there .and. types%there)) then
         call fail('an array of the cells is missing '// &
                   '(connectivity, offsets or types)')
      end if
   end subroutine scan_mesh

   ! Which part of the file the tags are in: section is PointData,
   ! CellData, Points or Cells between that tag and its end, else blank.
   subroutine follow(tag, section)
      character(len=*), intent(in) :: tag
      character(len=16), intent(inout) :: section
      integer :: k
      character(len=9), parameter :: names(4) = &
         ['PointData', 'CellData ', 'Points   ', 'Cells    ']
      do k = 1, 4
         if (is_tag(tag, trim(names(k)))) then
            section = names(k)
            ! <PointData/>: nothing in it
            if (index(tag, '/', back=.true.) == len_trim(tag)) &
               section = ' '
         end if
         if (is_tag(tag, '/'//trim(names(k)))) section = ' '
      end do
   end subroutine follow

   ! The points and the cells into mesh object mo. nelements becomes 0
   ! for a file of vertices only.
   subroutine read_mesh(mo, nnodes, nelements, points, conn, offs, &
                        types, cell_data)
      character(len=*), intent(in) :: mo
      integer, intent(in) :: nnodes
      integer, intent(inout) :: nelements
      type(array_t), intent(in) :: points, conn, offs, types
      logical, intent(in) :: cell_data
      integer(int64) :: total
      integer :: ierr, nsdtopo, nen, nef, nee
      logical :: only_points, boxes

      if (nelements > 0) then
         call look_at_types(types, nelements, total, only_points, &
                            boxes, nsdtopo, nen, nef, nee)
         if (.not. good()) return
         if (only_points .and. nelements == nnodes .and. &
             .not. cell_data) then
            if (counts_up(conn, int(nelements, int64), 0)) nelements = 0
            if (.not. good()) return
         end if
      end if

      call cmo_set_info('nnodes', mo, nnodes, 1, 1, ierr)
      call cmo_set_info('nelements', mo, nelements, 1, 1, ierr)
      call cmo_newlen(mo, ierr)
      call read_points(mo, points, nnodes)
      if (nelements == 0 .or. .not. good()) return
      call read_cells(mo, nnodes, nelements, conn, offs, types, total, &
                      boxes, nsdtopo, nen, nef, nee)
   end subroutine read_mesh

   ! The coordinates; the vertices' imt1, itp1, icr1 and isn1 are 0
   ! until the attributes are read.
   subroutine read_points(mo, points, n)
      character(len=*), intent(in) :: mo
      type(array_t), intent(in) :: points
      integer, intent(in) :: n
      character(len=4), parameter :: names(4) = &
         ['imt1', 'itp1', 'icr1', 'isn1']
      pointer (ipxic, xic)
      pointer (ipyic, yic)
      pointer (ipzic, zic)
      pointer (ipival, ival)
      real(real64) :: xic(*), yic(*), zic(*)
      integer :: ival(*)
      integer :: i, j, k, m, ilen, ityp, ierr
      do k = 1, 4
         call cmo_get_info(names(k), mo, ipival, ilen, ityp, ierr)
         do i = 1, n
            ival(i) = 0
         end do
      end do
      call cmo_get_info('xic', mo, ipxic, ilen, ityp, ierr)
      call cmo_get_info('yic', mo, ipyic, ilen, ityp, ierr)
      call cmo_get_info('zic', mo, ipzic, ilen, ityp, ierr)
      call open_array(points, 3*int(n, int64))
      i = 1
      k = 0
      do
         call next_values(m)
         if (m == 0) exit
         do j = 1, m
            k = k + 1
            if (k == 1) xic(i) = rbuf(j)
            if (k == 2) yic(i) = rbuf(j)
            if (k == 3) then
               zic(i) = rbuf(j)
               k = 0
               i = i + 1
            end if
         end do
      end do
   end subroutine read_points

   ! The cell types, looked at before anything is stored:
   !   total        the vertices of all cells together
   !   only_points  every cell is a point
   !   boxes        there are pixels or voxels
   !   nsdtopo      the highest dimension of a cell (points and lines
   !                1, as in read / avs)
   !   nen nef nee  vertices, faces and edges per cell of the mesh
   !                object: the cells' own, or the hybrid type's when
   !                they differ (vtu_cell_shape is in readavs.f)
   subroutine look_at_types(types, n, total, only_points, boxes, &
                            nsdtopo, nen, nef, nee)
      type(array_t), intent(in) :: types
      integer, intent(in) :: n
      integer(int64), intent(out) :: total
      logical, intent(out) :: only_points, boxes
      integer, intent(out) :: nsdtopo, nen, nef, nee
      character(len=200) :: msg
      character(len=40) :: what
      integer :: it, j, m, nv, nf, ne, last
      integer(int64) :: ityp
      total = 0
      only_points = .true.
      boxes = .false.
      nsdtopo = 1
      nen = 0
      nef = 0
      nee = 0
      last = -1
      it = 0
      call open_array(types, int(n, int64))
      do
         call next_values(m)
         if (m == 0) exit
         do j = 1, m
            it = it + 1
            ityp = ibuf(j)
            if (ityp < 0 .or. ityp > mxvtk) ityp = 0
            if (lg_of(ityp) == 0) then
               what = 'of a type'
               if (ibuf(j) == 42) what = 'a polyhedron,'
               if (ibuf(j) == 7) what = 'a polygon,'
               write (msg, '(a,i0,a,i0,a)') 'cell ', it, ' is '// &
                  trim(what)//' LaGriT does not have (VTK type ', &
                  ibuf(j), ')'
               call fail(trim(msg))
               return
            end if
            total = total + nvert_of(ityp)
            if (ityp == last) cycle
            last = int(ityp)
            if (ityp /= 1) only_points = .false.
            if (ityp == 8 .or. ityp == 11) boxes = .true.
            if (ityp >= 10) then
               nsdtopo = 3
            else if (ityp >= 5) then
               nsdtopo = max(nsdtopo, 2)
            end if
            call vtu_cell_shape(lg_of(ityp), nv, nf, ne)
            if (nen == 0) then
               nen = nv
               nef = nf
               nee = ne
            else if (nv /= nen .or. nf /= nef) then
               call vtu_cell_shape(-1, nen, nef, nee)
            end if
         end do
      end do
   end subroutine look_at_types

   ! The cells into mesh object mo. In the file and in itet the
   ! vertices of the cells follow one another the same way: only
   ! VTK counts them from 0.
   subroutine read_cells(mo, nnodes, n, conn, offs, types, total, &
                         boxes, nsdtopo, nen, nef, nee)
      character(len=*), intent(in) :: mo
      integer, intent(in) :: nnodes, n, nsdtopo, nen, nef, nee
      type(array_t), intent(in) :: conn, offs, types
      integer(int64), intent(in) :: total
      logical, intent(in) :: boxes
      pointer (ipitetclr, itetclr)
      pointer (ipitettyp, itettyp)
      pointer (ipitetoff, itetoff)
      pointer (ipjtetoff, jtetoff)
      pointer (ipitet, itet)
      pointer (ipjtet, jtet)
      integer :: itetclr(*), itettyp(*), itetoff(*), jtetoff(*)
      integer :: itet(*), jtet(*)
      character(len=200) :: msg
      integer :: it, j, k, m, ivtk, nv, nf, ne, itoff, jtoff, last, i4

      call avs_cmo_shape(mo, 3, nsdtopo, nen, nef, nee, ipitetclr, &
                         ipitettyp, ipitetoff, ipjtetoff, ipitet, &
                         ipjtet)
      ! types, and the places of each cell in itet and jtet; the
      ! material is 1 until an itetclr is read
      call open_array(types, int(n, int64))
      it = 0
      itoff = 0
      jtoff = 0
      last = -1
      do
         call next_values(m)
         if (m == 0) exit
         do j = 1, m
            it = it + 1
            ivtk = int(ibuf(j))
            if (ivtk /= last) &
               call vtu_cell_shape(lg_of(ivtk), nv, nf, ne)
            last = ivtk
            itettyp(it) = lg_of(ivtk)
            itetclr(it) = 1
            itetoff(it) = itoff
            jtetoff(it) = jtoff
            itoff = itoff + nv
            do k = 1, nf
               jtet(jtoff + k) = -1
            end do
            jtoff = jtoff + nf
         end do
      end do

      ! offsets: where each cell's list ends; they must agree
      call open_array(offs, int(n, int64))
      it = 0
      do
         call next_values(m)
         if (m == 0) exit
         do j = 1, m
            it = it + 1
            k = int(total)
            if (it < n) k = itetoff(it + 1)
            if (ibuf(j) /= k) then
               write (msg, '(a,i0,a)') 'the offset of cell ', it, &
                  ' does not agree with the cell types'
               call fail(trim(msg))
               return
            end if
         end do
      end do

      ! the vertices, each one of the file's points
      call open_array(conn, total)
      k = 0
      do
         call next_values(m)
         if (m == 0) exit
         do j = 1, m
            if (ibuf(j) < 0 .or. ibuf(j) >= nnodes) then
               write (msg, '(a,i0,a,i0,a)') 'a cell has point ', &
                  ibuf(j), '; the points are 0 to ', nnodes - 1, &
                  ' (VTK counts from 0)'
               call fail(trim(msg))
               return
            end if
            itet(k + j) = int(ibuf(j)) + 1
         end do
         k = k + m
      end do
      if (.not. boxes) return

      ! pixels and voxels: vertices 3 and 4 (and 7 and 8) change
      ! places to make a quad and a hex
      call open_array(types, int(n, int64))
      it = 0
      do
         call next_values(m)
         if (m == 0) exit
         do j = 1, m
            it = it + 1
            if (ibuf(j) /= 8 .and. ibuf(j) /= 11) cycle
            k = itetoff(it)
            i4 = itet(k + 3)
            itet(k + 3) = itet(k + 4)
            itet(k + 4) = i4
            if (ibuf(j) == 8) cycle
            i4 = itet(k + 7)
            itet(k + 7) = itet(k + 8)
            itet(k + 8) = i4
         end do
      end do
   end subroutine read_cells

   ! Is integer array a (n values) first, first + 1, first + 2, ...?
   logical function counts_up(a, n, first)
      type(array_t), intent(in) :: a
      integer(int64), intent(in) :: n
      integer, intent(in) :: first
      integer(int64) :: k
      integer :: j, m
      counts_up = .true.
      k = first
      call open_array(a, n)
      do
         call next_values(m)
         if (m == 0) exit
         do j = 1, m
            if (is_int) then
               if (ibuf(j) /= k) counts_up = .false.
            else
               if (rbuf(j) /= k) counts_up = .false.
            end if
            k = k + 1
         end do
         if (.not. counts_up) return
      end do
   end function counts_up

   ! A WARNING for 3D cells of negative volume. A size below round-off
   ! (1e-10 of a cube around the cell) does not count.
   subroutine check_volumes(mo, n)
      use dump_control_volume_lg, only: say
      character(len=*), intent(in) :: mo
      integer, intent(in) :: n
      pointer (ipitettyp, itettyp)
      pointer (ipitetoff, itetoff)
      pointer (ipitet, itet)
      pointer (ipxic, xic)
      pointer (ipyic, yic)
      pointer (ipzic, zic)
      integer :: itettyp(*), itetoff(*), itet(*)
      real(real64) :: xic(*), yic(*), zic(*)
      real(real64) :: x(8), y(8), z(8), vol, h
      character(len=200) :: msg
      integer :: it, j, i1, nv, nf, ne, ilen, ityp, ierr, nbad, nprism
      if (n == 0) return
      call cmo_get_info('itettyp', mo, ipitettyp, ilen, ityp, ierr)
      call cmo_get_info('itetoff', mo, ipitetoff, ilen, ityp, ierr)
      call cmo_get_info('itet', mo, ipitet, ilen, ityp, ierr)
      call cmo_get_info('xic', mo, ipxic, ilen, ityp, ierr)
      call cmo_get_info('yic', mo, ipyic, ilen, ityp, ierr)
      call cmo_get_info('zic', mo, ipzic, ilen, ityp, ierr)
      nbad = 0
      nprism = 0
      do it = 1, n
         if (itettyp(it) < lg_of(10)) cycle       ! tets come first
         call vtu_cell_shape(itettyp(it), nv, nf, ne)
         ! coordinates from the first vertex, for UTM coordinates
         i1 = itet(itetoff(it) + 1)
         h = 0.0d0
         do j = 1, nv
            x(j) = xic(itet(itetoff(it) + j)) - xic(i1)
            y(j) = yic(itet(itetoff(it) + j)) - yic(i1)
            z(j) = zic(itet(itetoff(it) + j)) - zic(i1)
            h = max(h, abs(x(j)), abs(y(j)), abs(z(j)))
         end do
         call volume_element(itettyp(it), x, y, z, vol)
         if (vol < -1.0d-10*h**3) then
            nbad = nbad + 1
            if (itettyp(it) == lg_of(13)) nprism = nprism + 1
         end if
      end do
      if (nbad == 0) return
      write (msg, '(a,i0,a,i0,a)') 'WARNING: read/vtu: ', nbad, &
         ' cells have a negative volume (', nprism, ' of them prisms)'
      call say(trim(msg))
      call say('WARNING: read/vtu: ParaView built with VTK before '// &
         '9.7 takes prisms the other way round; a clip there can '// &
         'write such cells')
   end subroutine check_volumes

   !--------------------------------------------------------------------
   ! The attributes
   !--------------------------------------------------------------------

   ! The second walk through the tags: every array in PointData and
   ! CellData. nva, nca: how many are read. have_imt, have_itp: 1 when
   ! the file gives imt1, itp1.
   subroutine scan_attributes(mo, nnodes, nelements, nva, nca, &
                              have_imt, have_itp)
      character(len=*), intent(in) :: mo
      integer, intent(in) :: nnodes, nelements
      integer, intent(out) :: nva, nca, have_imt, have_itp
      character(len=4096) :: tag
      character(len=16) :: section
      type(array_t) :: a
      integer(int64) :: back
      logical :: more, used
      nva = 0
      nca = 0
      have_imt = 0
      have_itp = 0
      section = ' '
      call go_to(1_int64)
      do while (good())
         call next_tag(tag, more)
         if (.not. more) exit
         if (is_tag(tag, 'AppendedData')) exit
         call follow(tag, section)
         if (section /= 'PointData' .and. section /= 'CellData') cycle
         if (is_tag(tag, 'Array')) then
            call get_array(tag, a)
            call skipped(a%name, 'it is not made of numbers')
         else if (is_tag(tag, 'DataArray')) then
            call get_array(tag, a)
            ! read it, then go on with the tags from here
            back = here()
            if (section == 'PointData') then
               call read_attribute(mo, a, 'nnodes', nnodes, used)
               if (used) then
                  nva = nva + 1
                  if (a%name == 'imt1') have_imt = 1
                  if (a%name == 'itp1') have_itp = 1
               end if
            else if (nelements > 0) then
               call read_attribute(mo, a, 'nelements', nelements, used)
               if (used) nca = nca + 1
            end if
            call go_to(back)
         end if
      end do
   end subroutine scan_attributes

   ! One attribute, array a, n vertices or cells (clen: nnodes or
   ! nelements). The mesh object's own (imt1 ..., itetclr) are filled;
   ! any other is made with cmo / addatt, unless it is there. used: it
   ! was read.
   subroutine read_attribute(mo, a, clen, n, used)
      character(len=*), intent(in) :: mo, clen
      type(array_t), intent(in) :: a
      integer, intent(in) :: n
      logical, intent(out) :: used
      character(len=32) :: name
      character(len=32) :: htype, hrank, hlen, hinter, hpers, hio
      character(len=200) :: cbuff
      character(len=8) :: ctype, crank
      logical :: own
      integer :: ind, ierr
      used = .false.

      ! the numbers dump / vtu writes for ParaView
      if ((a%name == 'vertex' .and. clen == 'nnodes') .or. &
          (a%name == 'cell' .and. clen == 'nelements')) then
         if (a%ncomp == 1 .and. a%vtype /= ' ') then
            if (counts_up(a, int(n, int64), 1)) return
            if (.not. good()) return
         end if
      end if

      if (clen == 'nnodes') then
         own = a%name == 'imt1' .or. a%name == 'itp1' .or. &
               a%name == 'icr1' .or. a%name == 'isn1'
      else
         own = a%name == 'itetclr'
      end if
      if (size_of(a%vtype) == 0) then
         call skipped(a%name, 'its type '//trim(a%vtype)// &
                      ' is not read')
         return
      end if
      if (a%ncomp /= 1 .and. (a%ncomp /= 3 .or. own)) then
         call skipped(a%name, 'it has '//digits(a%ncomp)// &
                      ' values each; 1 or 3 are read')
         return
      end if

      if (own) then
         name = a%name
      else
         ! a new attribute, or one of this name and kind that is there
         ! already (made by the user, or by a read that failed). Its
         ! ioflag must have a: xic, itet and the like do not.
         call lagrit_name(a%name, name)
         ctype = 'VINT'
         if (a%vtype(1:5) == 'Float') ctype = 'VDOUBLE'
         crank = 'scalar'
         if (a%ncomp == 3) crank = 'vector'
         call cmo_get_attparam(name, mo, ind, htype, hrank, hlen, &
                               hinter, hpers, hio, ierr)
         if (ierr /= 0) then
            cbuff = 'cmo/addatt/'//trim(mo)//'/'//trim(name)//'/'// &
                    trim(ctype)//'/'//trim(crank)//'/'//clen// &
                    '/linear/permanent/gxaf/0.0 ; finish '
            call dotaskx3d(cbuff, ierr)
         else if (htype /= ctype .or. hrank /= crank .or. &
                  hlen /= clen .or. index(hio, 'a') == 0) then
            call skipped(a%name, 'the mesh object has another '// &
                         'attribute '//trim(name))
            return
         end if
      end if
      call store(mo, name, a, n, used)
   end subroutine read_attribute

   ! The values of array a into the attribute called name.
   subroutine store(mo, name, a, n, used)
      character(len=*), intent(in) :: mo, name
      type(array_t), intent(in) :: a
      integer, intent(in) :: n
      logical, intent(out) :: used
      pointer (ipval, ival)
      pointer (ipval, rval)
      integer :: ival(*)
      real(real64) :: rval(*)
      integer :: ilen, ityp, ierr, j, k, m
      used = .false.
      call mmfindbk(name, mo, ipval, ilen, ierr)
      if (ierr /= 0 .or. ilen < n*a%ncomp) then
         call fail('the attribute '//trim(name)//' cannot be made')
         return
      end if
      call mmgettyp(ipval, ityp, ierr)
      call open_array(a, int(n, int64)*a%ncomp)
      k = 0
      do
         call next_values(m)
         if (m == 0) exit
         do j = 1, m
            ! ityp 1: integer; a real in imt1 ... is rounded
            if (ityp == 1 .and. is_int) then
               ival(k + j) = ibuf(j)
            else if (ityp == 1) then
               ival(k + j) = nint(rbuf(j))
            else if (is_int) then
               rval(k + j) = real(ibuf(j), real64)
            else
               rval(k + j) = rbuf(j)
            end if
         end do
         k = k + m
      end do
      used = good()
   end subroutine store

   ! A name LaGriT's commands can use: letters, digits, _ . - and +,
   ! starting with a letter, at most 32. Anything else becomes _ .
   subroutine lagrit_name(from, name)
      use dump_control_volume_lg, only: say
      character(len=*), intent(in) :: from
      character(len=32), intent(out) :: name
      character(len=*), parameter :: letters = &
         'abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ'
      character(len=len(from) + 2) :: t
      integer :: i
      t = from
      do i = 1, len_trim(t)
         if (index(letters//'0123456789_.-+', t(i:i)) == 0) t(i:i) = '_'
      end do
      if (index(letters, t(1:1)) == 0) t = 'a_'//t
      if (t == ' ' .or. t == 'a_') t = 'array'
      name = t(1:32)
      if (name /= from) call say('read/vtu: the array "'//trim(from)// &
                                 '" is the attribute '//trim(name))
   end subroutine lagrit_name

   ! The WARNING for an array that is not read.
   subroutine skipped(name, because)
      use dump_control_volume_lg, only: say
      character(len=*), intent(in) :: name, because
      call say('WARNING: read/vtu: the array "'//trim(name)// &
               '" is skipped: '//because)
   end subroutine skipped

   !--------------------------------------------------------------------
   ! The values of an array
   !--------------------------------------------------------------------

   ! Bytes of a value of a VTK type; 0 for a type that is not read.
   integer function size_of(vtype)
      character(len=*), intent(in) :: vtype
      size_of = 0
      select case (vtype)
      case ('Int8', 'UInt8')
         size_of = 1
      case ('Int16', 'UInt16')
         size_of = 2
      case ('Int32', 'UInt32', 'Float32')
         size_of = 4
      case ('Int64', 'UInt64', 'Float64')
         size_of = 8
      end select
   end function size_of

   ! Goes to the n values of array a; next_values then gives them. For
   ! a binary array the size before the values must be theirs.
   subroutine open_array(a, n)
      type(array_t), intent(in) :: a
      integer(int64), intent(in) :: n
      integer(int64) :: isize
      integer :: k, b
      nleft = 0
      if (.not. good() .or. n == 0) return
      now = a
      nbyte = size_of(a%vtype)
      if (nbyte == 0) then
         call fail('the type '//trim(a%vtype)//' of '//trim(a%name)// &
                   ' is not read')
         return
      end if
      is_int = a%vtype(1:5) /= 'Float'
      if (a%form == 'ascii') then
         call go_to(a%place)
         nleft = n
         return
      end if

      if (compressed) then
         call fail('its values are compressed. In ParaView, save '// &
                   'the data again with Compressor Type None')
         return
      end if
      nwait = 0
      if (a%form == 'appended') then
         if (append_place == 0) then
            call fail('the appended data are missing')
            return
         end if
         base64 = appended64
         call go_to(append_place + a%offset)
      else
         base64 = .true.
         call go_to(a%place)
      end if
      ! the size, 4 or 8 bytes
      call next_bytes(nhead)
      if (.not. good()) return
      isize = 0
      do k = 1, nhead
         b = k
         if (.not. swap .eqv. little_here()) b = nhead + 1 - k
         isize = isize*256 + iachar(bytes(b:b))
      end do
      if (isize /= n*nbyte) then
         call fail('the array '//trim(a%name)//' does not have the '// &
                   'size it should have')
         return
      end if
      nleft = n
   end subroutine open_array

   ! Does this computer put the lowest byte first?
   logical function little_here()
      little_here = transfer(1_int64, 1_int8) == 1_int8
   end function little_here

   ! The next m values of the open array, at most nbuf, in ibuf
   ! (is_int) or rbuf. m = 0: that was all, or something is wrong.
   subroutine next_values(m)
      integer, intent(out) :: m
      integer :: j, k
      integer(int16) :: i2(nbuf)
      integer(int32) :: i4(nbuf)
      real(real32) :: r4(nbuf)
      character(len=8) :: t
      m = 0
      if (.not. good() .or. nleft == 0) return
      m = int(min(nleft, int(nbuf, int64)))
      nleft = nleft - m
      if (now%form == 'ascii') then
         call next_text(m)
         if (.not. good()) m = 0
         return
      end if

      call next_bytes(m*nbyte)
      if (.not. good()) then
         m = 0
         return
      end if
      if (swap .and. nbyte > 1) then
         do j = 0, (m - 1)*nbyte, nbyte
            t = bytes(j + 1:j + nbyte)
            do k = 1, nbyte
               bytes(j + k:j + k) = t(nbyte + 1 - k:nbyte + 1 - k)
            end do
         end do
      end if
      ! the bytes as numbers; an unsigned type has no sign bit
      select case (now%vtype)
      case ('Float64')
         rbuf(1:m) = transfer(bytes(1:8*m), rbuf, m)
      case ('Float32')
         r4(1:m) = transfer(bytes(1:4*m), r4, m)
         rbuf(1:m) = r4(1:m)
      case ('Int64', 'UInt64')
         ibuf(1:m) = transfer(bytes(1:8*m), ibuf, m)
      case ('Int32')
         i4(1:m) = transfer(bytes(1:4*m), i4, m)
         ibuf(1:m) = i4(1:m)
      case ('UInt32')
         i4(1:m) = transfer(bytes(1:4*m), i4, m)
         ibuf(1:m) = iand(int(i4(1:m), int64), 4294967295_int64)
      case ('Int16')
         i2(1:m) = transfer(bytes(1:2*m), i2, m)
         ibuf(1:m) = i2(1:m)
      case ('UInt16')
         i2(1:m) = transfer(bytes(1:2*m), i2, m)
         ibuf(1:m) = iand(int(i2(1:m), int64), 65535_int64)
      case ('UInt8', 'Int8')
         do j = 1, m
            ibuf(j) = iachar(bytes(j:j))
            if (now%vtype == 'Int8' .and. ibuf(j) > 127) &
               ibuf(j) = ibuf(j) - 256
         end do
      end select
   end subroutine next_values

   ! The next n bytes of a binary array into bytes(1:n).
   subroutine next_bytes(n)
      integer, intent(in) :: n
      integer :: k, m
      k = 0
      if (base64) then
         do while (k < n)
            if (nwait == 0) then
               call decode()
               if (.not. good()) return
            end if
            k = k + 1
            bytes(k:k) = waiting(iwait:iwait)
            iwait = iwait + 1
            nwait = nwait - 1
         end do
      else
         do while (k < n)
            call have(1)
            if (cp > nc) then
               call ends_early()
               return
            end if
            m = min(n - k, nc - cp + 1)
            bytes(k + 1:k + m) = cbuf(cp:cp + m - 1)
            cp = cp + m
            k = k + m
         end do
      end if
   end subroutine next_bytes

   ! The next 4 letters of base64 into waiting(1:nwait), 3 bytes, or
   ! fewer when they end in = . Blanks and line ends are passed over.
   subroutine decode()
      character(len=*), parameter :: code = 'ABCDEFGHIJKLMNOPQRST'// &
         'UVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/'
      integer, save :: val(0:255) = -2
      integer :: k, v(4), c
      if (val(65) /= 0) then
         val = -1
         do k = 1, 64
            val(iachar(code(k:k))) = k - 1
         end do
      end if
      nwait = 3
      k = 0
      do while (k < 4)
         if (cp > nc) then
            call have(1)
            if (cp > nc) then
               call ends_early()
               return
            end if
         end if
         c = iachar(cbuf(cp:cp))
         if (c == 61) then                        ! =
            k = k + 1
            v(k) = 0
            nwait = nwait - 1
         else if (val(c) >= 0) then
            k = k + 1
            v(k) = val(c)
         else if (c > 32) then                    ! not base64: the end
            call ends_early()
            return
         end if
         cp = cp + 1
      end do
      if (nwait < 1) then
         call ends_early()
         return
      end if
      iwait = 1
      waiting(1:1) = achar(v(1)*4 + v(2)/16)
      waiting(2:2) = achar(mod(v(2), 16)*16 + v(3)/4)
      waiting(3:3) = achar(mod(v(3), 4)*64 + v(4))
   end subroutine decode

   ! The next m numbers of an ascii array into ibuf or rbuf.
   subroutine next_text(m)
      integer, intent(in) :: m
      character(len=64) :: t
      real(real64) :: x(1)
      integer(int64) :: i
      integer :: j, k, n, c, ios, one
      logical :: plain
      do j = 1, m
         ! the word: up to a blank, a line end or a tag
         do
            if (cp > nc) call have(1)
            if (cp > nc) exit
            if (iachar(cbuf(cp:cp)) > 32) exit
            cp = cp + 1
         end do
         call have(64)
         n = 0
         do while (cp + n <= nc .and. n < 64)
            c = iachar(cbuf(cp + n:cp + n))
            if (c <= 32 .or. c == 60) exit        ! 60 is <
            n = n + 1
         end do
         if (n == 0) then
            call ends_early()
            return
         end if
         t = cbuf(cp:cp + n - 1)
         cp = cp + n
         if (is_int) then
            ! digits, with or without a sign
            i = 0
            plain = n <= 18
            do k = 1, n
               c = iachar(t(k:k)) - 48
               if (k == 1 .and. n > 1 .and. (t(1:1) == '-' .or. &
                                             t(1:1) == '+')) cycle
               if (c < 0 .or. c > 9) plain = .false.
               if (.not. plain) exit
               i = i*10 + c
            end do
            if (t(1:1) == '-') i = -i
            ios = 0
            if (.not. plain) read (t(1:n), *, iostat=ios) i
            ibuf(j) = i
         else
            ! avs_fast.c, else (nan, inf, ...) Fortran
            one = 1
            call avs_get_reals(t, n, one, 1, x, ios)
            if (ios /= 0) read (t(1:n), *, iostat=ios) x(1)
            rbuf(j) = x(1)
         end if
         if (ios /= 0) then
            call fail('the array '//trim(now%name)//' has "'// &
                      t(1:n)//'" where a number should be')
            return
         end if
      end do
      if (nleft > 0) return
      ! after the last number: a tag, not another number
      do
         if (cp > nc) call have(1)
         if (cp > nc) return
         if (iachar(cbuf(cp:cp)) > 32) exit
         cp = cp + 1
      end do
      if (cbuf(cp:cp) /= '<') call fail('the array '// &
         trim(now%name)//' has more values than it should have')
   end subroutine next_text

   subroutine ends_early()
      call fail('the array '//trim(now%name)//' ends too early')
   end subroutine ends_early

   !--------------------------------------------------------------------
   ! The file and its tags
   !--------------------------------------------------------------------

   ! Moves the window on the file to start at byte place.
   subroutine go_to(place)
      integer(int64), intent(in) :: place
      integer :: ios
      cplace = place
      cp = 1
      nc = 0
      if (place < 1 .or. place > fsize) return
      nc = int(min(int(ncbuf, int64), fsize - place + 1))
      read (lu, pos=place, iostat=ios) cbuf(1:nc)
      if (ios /= 0) then
         nc = 0
         call fail('the file cannot be read')
      end if
   end subroutine go_to

   ! The place in the file of the next byte.
   integer(int64) function here()
      here = cplace + cp - 1
   end function here

   ! Moves the window so that the next n bytes are in it (fewer at the
   ! end of the file; none: cp > nc).
   subroutine have(n)
      integer, intent(in) :: n
      if (nc - cp + 1 >= n) return
      if (cplace + nc > fsize) return
      call go_to(here())
   end subroutine have

   ! Goes past the next letter c. found: there was one.
   subroutine skip_past(c, found)
      character(len=1), intent(in) :: c
      logical, intent(out) :: found
      integer :: j
      found = .false.
      do
         call have(1)
         if (cp > nc) return
         j = index(cbuf(cp:nc), c)
         if (j > 0) exit
         cp = nc + 1
      end do
      cp = cp + j
      found = .true.
   end subroutine skip_past

   ! The next tag, without its < and >. Comments are passed over. more:
   ! there was one.
   subroutine next_tag(tag, more)
      character(len=*), intent(out) :: tag
      logical, intent(out) :: more
      character(len=1) :: c, quote
      integer :: n
      do
         call skip_past('<', more)
         tag = ' '
         if (.not. more) return
         call have(3)
         if (cp + 2 > nc) exit
         if (cbuf(cp:cp + 2) /= '!--') exit
         ! a comment: to its -->
         do
            call skip_past('>', more)
            if (.not. more) return
            if (cp < 4) exit
            if (cbuf(cp - 3:cp - 1) == '-->') exit
         end do
      end do
      ! to the > that is not between quotes
      n = 0
      quote = ' '
      do
         call have(1)
         if (cp > nc) then
            more = .false.
            return
         end if
         c = cbuf(cp:cp)
         cp = cp + 1
         if (quote == ' ') then
            if (c == '>') exit
            if (c == '"' .or. c == "'") quote = c
         else if (c == quote) then
            quote = ' '
         end if
         if (iachar(c) < 32) c = ' '
         n = n + 1
         if (n <= len(tag)) tag(n:n) = c
      end do
   end subroutine next_tag

   ! Is this the tag <name ...>?
   logical function is_tag(tag, name)
      character(len=*), intent(in) :: tag, name
      character(len=1) :: c
      is_tag = .false.
      if (tag(1:len(name)) /= name) return
      c = tag(len(name) + 1:len(name) + 1)
      is_tag = c == ' ' .or. c == '/'
   end function is_tag

   ! What the tag says for a keyword (name="..."); blank if nothing.
   function value_of(tag, name) result(val)
      character(len=*), intent(in) :: tag, name
      character(len=256) :: val
      integer :: i, j, k
      character(len=1) :: quote
      val = ' '
      i = 1
      ! keyword by keyword: a = between, then a value in quotes
      i = index(tag, ' ')
      do while (i > 0 .and. i < len_trim(tag))
         k = index(tag(i:), '=')
         if (k == 0) return
         k = i + k - 1
         j = verify(tag(k + 1:), ' ')
         if (j == 0) return
         j = k + j
         quote = tag(j:j)
         if (quote /= '"' .and. quote /= "'") return
         i = index(tag(j + 1:), quote)
         if (i == 0) return
         i = j + i                                ! the closing quote
         ! the keyword stands before the =
         if (adjustl(tag(1 + index(tag(1:k - 1), ' ', &
             back=.true.):k - 1)) == name) then
            if (i > j + 1) val = plain_text(tag(j + 1:i - 1))
            return
         end if
         i = i + 1
      end do
   end function value_of

   ! XML's &lt; &gt; &quot; &apos; &amp; as letters.
   function plain_text(s) result(val)
      character(len=*), intent(in) :: s
      character(len=256) :: val
      character(len=6), parameter :: from(5) = &
         ['&lt;  ', '&gt;  ', '&quot;', '&apos;', '&amp; ']
      character(len=5), parameter :: to = '<>"''&'
      integer :: i, k, n
      logical :: found
      val = ' '
      i = 1
      n = 0
      do while (i <= len(s) .and. n < 256)
         n = n + 1
         found = .false.
         do k = 1, 5
            if (index(s(i:), trim(from(k))) == 1) then
               val(n:n) = to(k:k)
               i = i + len_trim(from(k))
               found = .true.
               exit
            end if
         end do
         if (.not. found) then
            val(n:n) = s(i:i)
            i = i + 1
         end if
      end do
   end function plain_text

   ! What the tag says for a keyword, as an integer.
   integer(int64) function int_of(tag, name, default)
      character(len=*), intent(in) :: tag, name
      integer(int64), intent(in) :: default
      character(len=256) :: val
      integer :: ios
      int_of = default
      val = value_of(tag, name)
      if (val == ' ') return
      if (verify(trim(adjustl(val)), '0123456789') /= 0) return
      read (val, *, iostat=ios) int_of
      if (ios /= 0) int_of = default
   end function int_of

   ! An array from its tag; the window is right after the tag.
   subroutine get_array(tag, a)
      character(len=*), intent(in) :: tag
      type(array_t), intent(out) :: a
      character(len=256) :: val
      a%there = .true.
      a%name = value_of(tag, 'Name')
      a%vtype = value_of(tag, 'type')
      val = value_of(tag, 'format')
      a%form = val
      if (val == ' ') a%form = 'ascii'
      a%ncomp = int(int_of(tag, 'NumberOfComponents', 1_int64))
      a%offset = int_of(tag, 'offset', 0_int64)
      a%place = here()
      if (a%form /= 'ascii' .and. a%form /= 'binary' .and. &
          a%form /= 'appended') &
         call fail('the format '//trim(val)//' of '//trim(a%name)// &
                   ' is not read')
   end subroutine get_array

   ! A small integer as text.
   function digits(i) result(s)
      integer, intent(in) :: i
      character(len=:), allocatable :: s
      character(len=20) :: t
      write (t, '(i0)') i
      s = trim(t)
   end function digits

end module readvtu_lg

!-----------------------------------------------------------------------
! readvtu: checks the mesh object and the file, reads it, and says what
! was read.
!   in   ifile    the file name; when there is no such file, the name
!                 with .vtu added (as dump / vtu adds it)
!        mo       the mesh object: new or empty, and the current one
!   out  ierror_return  0, or 1 after an ERROR; then the mesh object is
!                 empty (or, if it was not empty before, unchanged)
!-----------------------------------------------------------------------
subroutine readvtu(ifile, mo, ierror_return)
   use readvtu_lg, only: read_vtu_mo
   use dump_control_volume_lg, only: say
   implicit none
   character(len=*) :: ifile, mo
   integer :: ierror_return

   character(len=len(ifile) + 4) :: fname
   character(len=300) :: msg, why
   character(len=6) :: how
   logical :: there
   integer :: nnodes, nelements, nva, nca, ilen, ityp, ierr

   ierror_return = 1
   call cmo_get_info('nnodes', mo, nnodes, ilen, ityp, ierr)
   call cmo_get_info('nelements', mo, nelements, ilen, ityp, ierr)
   if (nnodes > 0 .or. nelements > 0) then
      call say('ERROR: read/vtu: mesh object '//trim(mo)//' is not '// &
               'empty. Read into a new mesh object; addmesh / '// &
               'append joins meshes. Nothing read.')
      return
   end if

   fname = ifile
   inquire (file=trim(fname), exist=there)
   if (.not. there) then
      inquire (file=trim(ifile)//'.vtu', exist=there)
      if (there) fname = trim(ifile)//'.vtu'
   end if
   if (.not. there) then
      call say('ERROR: read/vtu: the file '//trim(ifile)// &
               ' does not exist. Nothing read.')
      return
   end if

   call read_vtu_mo(trim(fname), mo, nnodes, nelements, nva, nca, how, &
                    why)
   if (why /= ' ') then
      call cmo_set_info('nnodes', mo, 0, 1, 1, ierr)
      call cmo_set_info('nelements', mo, 0, 1, 1, ierr)
      call say('ERROR: read/vtu: '//trim(fname)//': '//trim(why))
      call say('ERROR: read/vtu: nothing read; '//trim(mo)//' is empty')
      return
   end if
   ierror_return = 0

   call say('read/vtu: '//trim(fname)//' ('//trim(how)//')')
   write (msg, '(i0,a,i0,a,i0,a,i0,a)') nnodes, ' vertices, ', &
      nelements, ' cells, ', nva, ' vertex attributes, ', nca, &
      ' cell attributes'
   call say(trim(msg))
end subroutine readvtu
