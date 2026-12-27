!-----------------------------------------------------------------------
! dumpvtu: the LaGriT command
!
!   dump / vtu / file_name / [mo_name] / [vtu_format, binary | ascii]
!        / [vertex_att, on | off] / [cell_att, on | off]
!   dump / file.vtu / [mo_name]
!
! Writes a mesh object as a VTK XML unstructured grid (.vtu), which
! ParaView and VisIt open directly. Called by writedump. The manual:
! docs/pages/docs/commands/DUMP2.md, VTU.
!
! What is in the file
!   points       every vertex, x y z as 8-byte reals
!   cells        every cell; LaGriT's types and VTK's numbers are in
!                set_types below. A mesh object with vertices and no
!                cells gets one point cell per vertex, so that
!                ParaView draws them.
!   vertex data  vertex (1, 2, ..., LaGriT's vertex numbers; ParaView
!                counts from 0), then the vertex attributes
!   cell data    cell (1, 2, ..., LaGriT's cell numbers), itetclr,
!                then the cell attributes
!   The attributes are the ones dump / avs writes: ioflag holds the
!   letter a, type VINT or VDOUBLE (written as Float64), one value
!   or a vector per vertex or cell. An attribute named vertex
!   or cell takes the place of the numbers.
!
! Integers
!   LaGriT's are 8 bytes. An array whose values all fit in 4 bytes is
!   written as Int32, else as Int64 (head_int): most of a mesh file is
!   integers, and this makes it about half the size.
!
! The order of a cell's vertices
!   LaGriT's own (ielmface1 in blockcom.h: every face outward), not
!   the one of AVS files: it is VTK's order for every cell type. VTK
!   before 9.7 took the vertices of a prism the other way round and
!   gave it a negative volume; its picture is the same.
!
! How it is written
!   Straight from the mesh object's arrays through small buffers (no
!   copy of the mesh in memory). A VTU file names every array first,
!   each with its type, name and components (head). In a binary file
!   the values of all of them follow at the end, one block after the
!   other: 8 bytes with the block's size, then the values; head gives
!   the place of the block. In an ascii file the values stand right
!   after each name. So write_vtu walks the arrays twice for binary
!   (names, then values) and once for ascii (both).
!-----------------------------------------------------------------------
module dumpvtu_lg
   use, intrinsic :: iso_fortran_env, only: int8, int32, int64, real64
   implicit none
   private
   public :: write_vtu_mo

   ! the walks through the arrays: names only, values only, both
   integer, parameter :: names = 1, values = 2, both = 3

   ! the file: its unit, ascii or binary, the first write error (0:
   ! none) and the place of the next array in the binary part
   integer :: lu, ioerr
   logical :: ascii
   integer(int64) :: next_place

   ! the cell types (set_types)
   integer, parameter :: mxtype = 20
   integer :: vtk_of(mxtype), nvert_of(mxtype), point_type

   ! values wait here until there are enough to write; text for the
   ! ascii file the same
   integer, parameter :: nbuf = 8192, ntext = 65536
   real(real64) :: rbuf(nbuf)
   integer(int64) :: ibuf(nbuf)
   logical :: wide       ! ibuf is written as Int64 (else Int32)
   integer(int8) :: bbuf(nbuf)
   character(len=ntext) :: text
   integer :: nr, ni, nb, nt

contains

   ! Writes mesh object mo to file fname.
   !   in   nnodes, nelements  its vertices and cells
   !        want_ascii         ascii, else binary
   !        want_vatt, want_catt  the vertex and the cell attributes
   !   out  nva, nca    how many attributes were written
   !        nodraw      cells of a type VTK does not have (written as
   !                    empty cells)
   !        ierr        0, or the system's number of an open or write
   !                    error
   subroutine write_vtu_mo(fname, mo, nnodes, nelements, want_ascii, &
                           want_vatt, want_catt, nva, nca, nodraw, ierr)
      character(len=*), intent(in) :: fname, mo
      integer, intent(in) :: nnodes, nelements
      logical, intent(in) :: want_ascii, want_vatt, want_catt
      integer, intent(out) :: nva, nca, nodraw, ierr
      character(len=12) :: order
      integer :: ncells

      ascii = want_ascii
      next_place = 0
      ioerr = 0
      nt = 0
      nr = 0
      ni = 0
      nb = 0
      call set_types()
      ! vertices only: a point cell for each
      ncells = nelements
      if (nelements == 0) ncells = nnodes

      open (newunit=lu, file=fname, status='replace', access='stream', &
            form='unformatted', action='write', iostat=ierr)
      if (ierr /= 0) return

      ! this computer's byte order (of the binary values)
      order = 'BigEndian'
      if (transfer(1_int64, 1_int8) == 1_int8) order = 'LittleEndian'
      call line('<?xml version="1.0"?>')
      call line('<VTKFile type="UnstructuredGrid" version="1.0" '// &
                'byte_order="'//trim(order)//'" header_type="UInt64">')
      call line('<UnstructuredGrid>')
      call line('<Piece NumberOfPoints="'//itoa(int(nnodes, int64))// &
                '" NumberOfCells="'//itoa(int(ncells, int64))//'">')
      if (ascii) then
         call arrays(both)
      else
         call arrays(names)
      end if
      call line('</Piece>')
      call line('</UnstructuredGrid>')
      if (.not. ascii) then
         ! the values start right after the _
         call line('<AppendedData encoding="raw">')
         call put('_')
         call flush_text()
         call arrays(values)
         call line('')
         call line('</AppendedData>')
      end if
      call line('</VTKFile>')
      call flush_text()
      ierr = ioerr
      close (lu, iostat=ioerr)
      if (ierr == 0) ierr = ioerr

   contains

      ! One walk through every array of the file, always in the same
      ! order (the binary values are found by it).
      subroutine arrays(walk)
         integer, intent(in) :: walk

         call section('<PointData>', walk)
         if (.not. has_att(mo, 'vertex', 'nnodes', want_vatt)) &
            call numbers('vertex', nnodes, walk)
         call attributes(mo, 'nnodes', nnodes, want_vatt, walk, nva)
         call section('</PointData>', walk)

         call section('<CellData>', walk)
         nca = 0
         if (nelements > 0) then
            if (.not. has_att(mo, 'cell', 'nelements', want_catt)) &
               call numbers('cell', nelements, walk)
            call material(mo, nelements, walk)
            call attributes(mo, 'nelements', nelements, want_catt, &
                            walk, nca)
         end if
         call section('</CellData>', walk)

         call section('<Points>', walk)
         call coordinates(mo, nnodes, walk)
         call section('</Points>', walk)

         call section('<Cells>', walk)
         if (nelements > 0) then
            call cells(mo, nnodes, nelements, walk, nodraw)
         else
            nodraw = 0
            call point_cells(nnodes, walk)
         end if
         call section('</Cells>', walk)
      end subroutine arrays

   end subroutine write_vtu_mo

   !--------------------------------------------------------------------
   ! The arrays of the mesh
   !--------------------------------------------------------------------

   ! Fills the table of cell types: vtk_of(ityp) and nvert_of(ityp),
   ! VTK's cell type and the number of vertices of LaGriT's cell type
   ! ityp. LaGriT's types and vertex counts come from avs_cell_table
   ! (avs_cells.f), shared with read / avs and dump / avs; its vertex
   ! orders are AVS's and are not used here. A type VTK does not have
   ! (hybrid, polygon) stays 0, VTK's empty cell, with no vertices: it
   ! keeps the cells after it, and the cell attributes, at their
   ! numbers.
   subroutine set_types()
      ! VTK's pt, line, tri, quad, tet, pyr, prism, hex
      integer, parameter :: vtk(8) = [1, 3, 5, 9, 10, 14, 13, 12]
      character(len=8) :: cname
      integer :: k, lname, ityp, nvert, njtet, lperm(8)
      vtk_of = 0
      nvert_of = 0
      do k = 1, 8
         call avs_cell_table(k, cname, lname, ityp, nvert, njtet, lperm)
         vtk_of(ityp) = vtk(k)
         nvert_of(ityp) = nvert
         if (k == 1) point_type = ityp
      end do
   end subroutine set_types

   ! The two table entries of LaGriT's cell type ityp.
   subroutine vtk_type(ityp, nvtk, nvert)
      integer, intent(in) :: ityp
      integer, intent(out) :: nvtk, nvert
      nvtk = 0
      nvert = 0
      if (ityp < 1 .or. ityp > mxtype) return
      nvtk = vtk_of(ityp)
      nvert = nvert_of(ityp)
   end subroutine vtk_type

   ! x y z of every vertex.
   subroutine coordinates(mo, n, walk)
      character(len=*), intent(in) :: mo
      integer, intent(in) :: n, walk
      pointer (ipxic, xic)
      pointer (ipyic, yic)
      pointer (ipzic, zic)
      real(real64) :: xic(*), yic(*), zic(*)
      integer :: i, ilen, ityp, ierr
      call cmo_get_info('xic', mo, ipxic, ilen, ityp, ierr)
      call cmo_get_info('yic', mo, ipyic, ilen, ityp, ierr)
      call cmo_get_info('zic', mo, ipzic, ilen, ityp, ierr)
      call head('Float64', 'Points', 3, int(n, int64), 8, walk)
      if (walk /= names) then
         do i = 1, n
            call put_real(xic(i))
            call put_real(yic(i))
            call put_real(zic(i))
            if (ascii) call put(achar(10))
         end do
      end if
      call tail(walk)
   end subroutine coordinates

   ! The cells: the vertices of each (counted from 0), where each
   ! cell's list ends, and its VTK type. nodraw: cells of a type VTK
   ! does not have.
   subroutine cells(mo, nnodes, n, walk, nodraw)
      character(len=*), intent(in) :: mo
      integer, intent(in) :: nnodes, n, walk
      integer, intent(out) :: nodraw
      pointer (ipitettyp, itettyp)
      pointer (ipitetoff, itetoff)
      pointer (ipitet, itet)
      integer :: itettyp(*), itetoff(*), itet(*)
      integer :: it, j, nvtk, nvert, ilen, ityp, ierr
      integer(int64) :: total
      call cmo_get_info('itettyp', mo, ipitettyp, ilen, ityp, ierr)
      call cmo_get_info('itetoff', mo, ipitetoff, ilen, ityp, ierr)
      call cmo_get_info('itet', mo, ipitet, ilen, ityp, ierr)

      ! the length of all the lists together
      total = 0
      nodraw = 0
      do it = 1, n
         call vtk_type(itettyp(it), nvtk, nvert)
         total = total + nvert
         if (nvtk == 0) nodraw = nodraw + 1
      end do

      call head_int('connectivity', 1, total, int(nnodes, int64), &
                    walk)
      if (walk /= names) then
         do it = 1, n
            call vtk_type(itettyp(it), nvtk, nvert)
            do j = 1, nvert
               call put_int(int(itet(itetoff(it) + j) - 1, int64))
            end do
            if (ascii) call put(achar(10))
         end do
      end if
      call tail(walk)

      call head_int('offsets', 1, int(n, int64), total, walk)
      if (walk /= names) then
         total = 0
         do it = 1, n
            call vtk_type(itettyp(it), nvtk, nvert)
            total = total + nvert
            call put_int(total)
            call wrap(it, n)
         end do
      end if
      call tail(walk)

      call head('UInt8', 'types', 1, int(n, int64), 1, walk)
      if (walk /= names) then
         do it = 1, n
            call vtk_type(itettyp(it), nvtk, nvert)
            call put_type(nvtk)
            call wrap(it, n)
         end do
      end if
      call tail(walk)
   end subroutine cells

   ! The cells of a mesh object that has vertices only: n point cells,
   ! cell i with vertex i.
   subroutine point_cells(n, walk)
      integer, intent(in) :: n, walk
      integer :: i, nvtk, nvert
      call vtk_type(point_type, nvtk, nvert)
      call head_int('connectivity', 1, int(n, int64), int(n, int64), &
                    walk)
      if (walk /= names) then
         do i = 1, n
            call put_int(int(i - 1, int64))
            call wrap(i, n)
         end do
      end if
      call tail(walk)
      call head_int('offsets', 1, int(n, int64), int(n, int64), walk)
      if (walk /= names) then
         do i = 1, n
            call put_int(int(i, int64))
            call wrap(i, n)
         end do
      end if
      call tail(walk)
      call head('UInt8', 'types', 1, int(n, int64), 1, walk)
      if (walk /= names) then
         do i = 1, n
            call put_type(nvtk)
            call wrap(i, n)
         end do
      end if
      call tail(walk)
   end subroutine point_cells

   ! LaGriT's numbers 1, 2, ..., n, as an array of this name.
   subroutine numbers(name, n, walk)
      character(len=*), intent(in) :: name
      integer, intent(in) :: n, walk
      integer :: i
      call head_int(name, 1, int(n, int64), int(n, int64), walk)
      if (walk /= names) then
         do i = 1, n
            call put_int(int(i, int64))
            call wrap(i, n)
         end do
      end if
      call tail(walk)
   end subroutine numbers

   ! The material of every cell, itetclr.
   subroutine material(mo, n, walk)
      character(len=*), intent(in) :: mo
      integer, intent(in) :: n, walk
      pointer (ipitetclr, itetclr)
      integer :: itetclr(*)
      integer :: i, ilen, ityp, ierr
      call cmo_get_info('itetclr', mo, ipitetclr, ilen, ityp, ierr)
      call head_int('itetclr', 1, int(n, int64), &
                    largest(itetclr, n), walk)
      if (walk /= names) then
         do i = 1, n
            call put_int(int(itetclr(i), int64))
            call wrap(i, n)
         end do
      end if
      call tail(walk)
   end subroutine material

   !--------------------------------------------------------------------
   ! The attributes
   !--------------------------------------------------------------------

   ! Is attribute number iatt of mo written, as one of length clen
   ! (nnodes: vertex, nelements: cell)? If it is: its name, whether it
   ! is real, its values per vertex or cell (ncomp), its interpolation
   ! (a real is written as dump / avs does, through cinterpolate) and
   ! the pointer to its values.
   subroutine get_att(mo, iatt, clen, n, use_it, name, is_real, ncomp, &
                      cinter, ipval)
      character(len=*), intent(in) :: mo, clen
      integer, intent(in) :: iatt, n
      logical, intent(out) :: use_it, is_real
      character(len=32), intent(out) :: name, cinter
      integer, intent(out) :: ncomp
      integer :: ipval
      character(len=32) :: ctype, crank, clength, cpers, cio
      integer :: ind, ilen, ityp, ierr
      use_it = .false.
      is_real = .false.
      ncomp = 1
      call cmo_get_attribute_name(mo, iatt, name, ierr)
      if (ierr /= 0) return
      ! -def- is LaGriT's own; itetclr is written by material
      if (name == '-def-' .or. name == 'itetclr') return
      call cmo_get_attparam(name, mo, ind, ctype, crank, clength, &
                            cinter, cpers, cio, ierr)
      if (ierr /= 0) return
      if (clength /= clen .or. index(cio, 'a') == 0) return
      if (ctype /= 'VINT' .and. ctype /= 'VDOUBLE') return
      is_real = ctype == 'VDOUBLE'
      call cmo_get_info(crank, mo, ncomp, ilen, ityp, ierr)
      if (ierr /= 0 .or. ncomp < 1) return
      call mmfindbk(name, mo, ipval, ilen, ierr)
      if (ierr /= 0 .or. ilen < n*ncomp) return
      use_it = .true.
   end subroutine get_att

   ! Is an attribute with this name written? (want: attributes of this
   ! length are asked for.)
   logical function has_att(mo, which, clen, want)
      character(len=*), intent(in) :: mo, which, clen
      logical, intent(in) :: want
      character(len=32) :: name, cinter
      logical :: use_it, is_real
      integer :: natt, i, ncomp, ilen, ityp, ierr, ipval
      has_att = .false.
      if (.not. want) return
      call cmo_get_info('number_of_attributes', mo, natt, ilen, ityp, &
                        ierr)
      do i = 1, natt
         call get_att(mo, i, clen, 0, use_it, name, is_real, ncomp, &
                      cinter, ipval)
         if (use_it .and. name == which) has_att = .true.
      end do
   end function has_att

   ! Every attribute of length clen (nnodes or nelements; n of them),
   ! if they are asked for (want). nout: how many.
   subroutine attributes(mo, clen, n, want, walk, nout)
      character(len=*), intent(in) :: mo, clen
      integer, intent(in) :: n, walk
      logical, intent(in) :: want
      integer, intent(out) :: nout
      pointer (ipval, ival)
      pointer (ipval, rval)
      integer :: ival(*)
      real(real64) :: rval(*)
      real(real64) :: cinterpolate
      external cinterpolate
      character(len=32) :: name, cinter
      logical :: use_it, is_real, convert
      integer :: natt, iatt, i, k, ncomp, ilen, ityp, ierr
      nout = 0
      if (.not. want) return
      call cmo_get_info('number_of_attributes', mo, natt, ilen, ityp, &
                        ierr)
      do iatt = 1, natt
         call get_att(mo, iatt, clen, n, use_it, name, is_real, ncomp, &
                      cinter, ipval)
         if (.not. use_it) cycle
         nout = nout + 1
         if (is_real) then
            call head('Float64', name, ncomp, int(n, int64), 8, walk)
         else
            call head_int(name, ncomp, int(n, int64), &
                          largest(ival, n*ncomp), walk)
         end if
         if (walk /= names) then
            ! only log and asinh attributes are changed by cinterpolate
            convert = cinter(1:3) == 'log' .or. cinter(1:5) == 'asinh'
            do i = 1, n
               do k = (i - 1)*ncomp + 1, i*ncomp
                  if (.not. is_real) then
                     call put_int(int(ival(k), int64))
                  else if (convert) then
                     call put_real(cinterpolate('function', cinter, &
                                                rval(k)))
                  else
                     call put_real(rval(k))
                  end if
               end do
               ! ascii: a vector to a line, else 4 reals or 10 integers
               if (ncomp > 1) then
                  if (ascii) call put(achar(10))
               else if (is_real) then
                  if (ascii .and. (mod(i, 4) == 0 .or. i == n)) &
                     call put(achar(10))
               else
                  call wrap(i, n)
               end if
            end do
         end if
         call tail(walk)
      end do
   end subroutine attributes

   !--------------------------------------------------------------------
   ! The file
   !--------------------------------------------------------------------

   ! An XML line around the arrays (not in the walk for the values).
   subroutine section(s, walk)
      character(len=*), intent(in) :: s
      integer, intent(in) :: walk
      if (walk /= values) call line(s)
   end subroutine section

   ! The start of an array: its type, name, values per item (ncomp)
   ! and items (n), nbytes bytes a value. In the walk for the names of
   ! a binary file: the line that says where its values are. In the
   ! walk for the values: their size in bytes.
   subroutine head(ctype, name, ncomp, n, nbytes, walk)
      character(len=*), intent(in) :: ctype, name
      integer, intent(in) :: ncomp, nbytes, walk
      integer(int64), intent(in) :: n
      integer(int64) :: nbyte
      nbyte = n*ncomp*nbytes
      if (walk == values) then
         if (ioerr == 0) write (lu, iostat=ioerr) nbyte
         return
      end if
      call put('<DataArray type="'//ctype//'" Name="'//xml(name)//'"')
      if (ncomp > 1) call put(' NumberOfComponents="'// &
                              itoa(int(ncomp, int64))//'"')
      if (ascii) then
         call line(' format="ascii">')
      else
         call line(' format="appended" offset="'//itoa(next_place)// &
                   '"/>')
         next_place = next_place + 8 + nbyte
      end if
   end subroutine head

   ! head for an integer array whose values are at most big in size:
   ! Int32 if they fit in 4 bytes, else Int64.
   subroutine head_int(name, ncomp, n, big, walk)
      character(len=*), intent(in) :: name
      integer, intent(in) :: ncomp, walk
      integer(int64), intent(in) :: n, big
      wide = big > huge(1_int32)
      if (wide) then
         call head('Int64', name, ncomp, n, 8, walk)
      else
         call head('Int32', name, ncomp, n, 4, walk)
      end if
   end subroutine head_int

   ! The largest size (absolute value) in a(1:n).
   function largest(a, n) result(big)
      integer, intent(in) :: n
      integer, intent(in) :: a(*)
      integer(int64) :: big
      integer :: i
      big = 0
      do i = 1, n
         if (int(a(i), int64) > big) big = a(i)
         ! -(a + 1): the smallest integer has no positive
         if (-(int(a(i), int64) + 1) >= big) big = -(a(i) + 1)
      end do
   end function largest

   ! The end of an array: write what still waits in the buffers.
   subroutine tail(walk)
      integer, intent(in) :: walk
      if (ascii) then
         call line('</DataArray>')
      else if (walk == values) then
         call flush_values()
      end if
   end subroutine tail

   ! One real value. Ascii: 17 digits (1pe24.16, by avs_fast.c), so
   ! that it reads back as the same number. Fortran leaves the E out
   ! of an exponent of three digits, which VTK cannot read: those are
   ! written with es24.16e3.
   subroutine put_real(x)
      real(real64), intent(in) :: x
      character(len=32) :: s
      real(real64) :: a, one(1)
      integer :: nout, iok
      if (.not. ascii) then
         nr = nr + 1
         rbuf(nr) = x
         if (nr == nbuf) call flush_values()
         return
      end if
      a = abs(x)
      if (a < 1.0d99 .and. (a > 1.0d-98 .or. a == 0.0d0)) then
         one(1) = x
         call avs_put_row3(0, 0, 1, one, 2, 0, s, nout, iok)
         if (iok == 1) then
            call put(s(1:nout))
            return
         end if
      end if
      if (x /= x) then
         s = ' nan'
      else if (a > huge(a)) then
         s = ' inf'
         if (x < 0.0d0) s = ' -inf'
      else
         write (s, '(1x,es24.16e3)') x
      end if
      call put(trim(s))
   end subroutine put_real

   ! One integer value.
   subroutine put_int(i)
      integer(int64), intent(in) :: i
      if (ascii) then
         call put(' '//itoa(i))
      else
         ni = ni + 1
         ibuf(ni) = i
         if (ni == nbuf) call flush_values()
      end if
   end subroutine put_int

   ! One cell type (a byte).
   subroutine put_type(i)
      integer, intent(in) :: i
      if (ascii) then
         call put(' '//itoa(int(i, int64)))
      else
         nb = nb + 1
         bbuf(nb) = int(i, int8)
         if (nb == nbuf) call flush_values()
      end if
   end subroutine put_type

   ! Ascii: a new line after 10 values and after the last one (n).
   subroutine wrap(i, n)
      integer, intent(in) :: i, n
      if (.not. ascii) return
      if (mod(i, 10) == 0 .or. i == n) call put(achar(10))
   end subroutine wrap

   ! Text to the file, through the buffer text.
   subroutine put(s)
      character(len=*), intent(in) :: s
      if (nt + len(s) > ntext) call flush_text()
      text(nt + 1:nt + len(s)) = s
      nt = nt + len(s)
   end subroutine put

   subroutine line(s)
      character(len=*), intent(in) :: s
      call put(s)
      call put(achar(10))
   end subroutine line

   ! The buffers to the file. After a write error (a full disk) nothing
   ! more is written.
   subroutine flush_text()
      if (nt > 0 .and. ioerr == 0) write (lu, iostat=ioerr) text(1:nt)
      nt = 0
   end subroutine flush_text

   subroutine flush_values()
      if (nr > 0 .and. ioerr == 0) write (lu, iostat=ioerr) rbuf(1:nr)
      if (ni > 0 .and. ioerr == 0) then
         if (wide) then
            write (lu, iostat=ioerr) ibuf(1:ni)
         else
            write (lu, iostat=ioerr) int(ibuf(1:ni), int32)
         end if
      end if
      if (nb > 0 .and. ioerr == 0) write (lu, iostat=ioerr) bbuf(1:nb)
      nr = 0
      ni = 0
      nb = 0
   end subroutine flush_values

   ! An integer as text, no blanks.
   function itoa(i) result(s)
      integer(int64), intent(in) :: i
      character(len=:), allocatable :: s
      character(len=20) :: t
      integer(int64) :: m
      integer :: k
      m = i
      if (m > 0) m = -m      ! negative: the smallest integer has no +
      k = 20
      do
         t(k:k) = achar(48 - int(mod(m, 10_int64)))
         m = m/10
         if (m == 0) exit
         k = k - 1
      end do
      if (i < 0) then
         k = k - 1
         t(k:k) = '-'
      end if
      s = t(k:20)
   end function itoa

   ! A name for an XML file: the four characters XML keeps for itself
   ! replaced.
   function xml(name) result(s)
      character(len=*), intent(in) :: name
      character(len=:), allocatable :: s
      integer :: i
      s = ''
      do i = 1, len_trim(name)
         select case (name(i:i))
         case ('&')
            s = s//'&amp;'
         case ('<')
            s = s//'&lt;'
         case ('>')
            s = s//'&gt;'
         case ('"')
            s = s//'&quot;'
         case default
            s = s//name(i:i)
         end select
      end do
   end function xml

end module dumpvtu_lg

!-----------------------------------------------------------------------
! dumpvtu: reads the tokens of dump / vtu, writes the file and says what
! was written.
!   in   ifile    the file name (.vtu is added when it is not there)
!        mo       the mesh object (it exists)
!        cmsgin, msgtype, nwds  the command's tokens; the keywords
!                 start at token 5
!   out  ierror_return  0, or 1 after an ERROR
! On an error in the tokens no file is written.
!-----------------------------------------------------------------------
subroutine dumpvtu(ifile, mo, cmsgin, msgtype, nwds, ierror_return)
   use dumpvtu_lg, only: write_vtu_mo
   use dump_control_volume_lg, only: say
   implicit none
   character(len=*) :: ifile, mo
   integer :: nwds, ierror_return
   character(len=*) :: cmsgin(nwds)
   integer :: msgtype(nwds)

   character(len=32) :: key, val
   character(len=len(ifile) + 4) :: fname
   character(len=300) :: msg
   character(len=6) :: cform
   logical :: ascii, vatt, catt
   integer :: k, n, nnodes, nelements, nva, nca, nodraw, ilen, ityp
   integer :: ierr

   ierror_return = 0

   ! the options: keyword, value pairs in any order
   ascii = .false.
   vatt = .true.
   catt = .true.
   k = 5
   do while (k <= nwds)
      if (msgtype(k) /= 3) then
         call fail('dump/vtu: a number where a keyword is '// &
                   'expected. The four numbers of dump/avs are '// &
                   'not used here: vertex_att, off and '// &
                   'cell_att, off leave the attributes out')
         return
      end if
      key = cmsgin(k)
      if (key == '-def-' .or. key == ' ') then
         k = k + 1
         cycle
      end if
      val = ' '
      if (k < nwds) then
         if (msgtype(k + 1) == 3) val = cmsgin(k + 1)
      end if
      select case (key)
      case ('vtu_format')
         if (val /= 'ascii' .and. val /= 'binary') then
            call fail('dump/vtu: vtu_format is binary or ascii')
            return
         end if
         ascii = val == 'ascii'
      case ('vertex_att', 'cell_att')
         if (val /= 'on' .and. val /= 'off') then
            call fail('dump/vtu: '//trim(key)//' is on or off')
            return
         end if
         if (key == 'vertex_att') vatt = val == 'on'
         if (key == 'cell_att') catt = val == 'on'
      case default
         call fail('dump/vtu: unknown keyword '//trim(key)// &
                   '. The keywords are vtu_format, vertex_att '// &
                   'and cell_att')
         return
      end select
      k = k + 2
   end do

   ! the file name, with .vtu (ParaView goes by it)
   if (ifile == '-def-' .or. ifile == ' ') then
      call fail('dump/vtu: a file name is needed '// &
                '(dump / vtu / file_name / mo_name)')
      return
   end if
   fname = ifile
   n = len_trim(fname)
   if (n < 5) then
      fname = trim(fname)//'.vtu'
   else if (fname(n - 3:n) /= '.vtu' .and. &
            fname(n - 3:n) /= '.VTU') then
      fname = trim(fname)//'.vtu'
   end if

   ! the mesh
   call cmo_get_info('nnodes', mo, nnodes, ilen, ityp, ierr)
   call cmo_get_info('nelements', mo, nelements, ilen, ityp, ierr)
   if (nnodes < 1) then
      call say('WARNING: dump/vtu: mesh object '//trim(mo)// &
               ' has no vertices. No file written.')
      return
   end if

   call write_vtu_mo(trim(fname), mo, nnodes, nelements, ascii, vatt, &
                     catt, nva, nca, nodraw, ierr)
   if (ierr /= 0) then
      call fail('dump/vtu: cannot write the file '//trim(fname))
      return
   end if

   ! what was written
   cform = 'binary'
   if (ascii) cform = 'ascii'
   call say('dump/vtu: '//trim(fname)//' ('//trim(cform)//')')
   write (msg, '(i0,a,i0,a,i0,a,i0,a)') nnodes, ' vertices, ', &
      nelements, ' cells, ', nva, ' vertex attributes, ', nca, &
      ' cell attributes'
   call say('  '//trim(msg))
   if (nelements < 1) &
      call say('  no cells: a point cell written for every vertex')
   if (nodraw > 0) then
      write (msg, '(a,i0,a)') 'WARNING: dump/vtu: ', nodraw, &
         ' cells of a type VTK does not have are written as empty cells'
      call say(trim(msg))
   end if

contains

   ! An ERROR line; the command returns 1.
   subroutine fail(text)
      character(len=*), intent(in) :: text
      call say('ERROR: '//text)
      ierror_return = 1
   end subroutine fail

end subroutine dumpvtu
