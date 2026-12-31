      subroutine dump_multi_mat_con(ifile)
C
C #####################################################################
C
C     PURPOSE -
C
C        Output lists of nodes for each material that are multi-material 
C        connections.
C        Each list consists of a header followed by list entries.
C        The header consists of the material number followed by
C        "multi-material connections" on the same line, followed by
C        nnum on the next line, followed by the number of entries in
C        the list. (The notation nnum is a holdback from the earlier version
C        of this command, and really should be nedges.)
C        The list entries consist of two nodes. The first node is the one
C        inside the material in question, the second is the node in the other
C        material. The lists are sorted by the first node, then by the
C        second. Each list entry is on its own separate line,
C        and the nodes in each entry are separated by a comma.
C
C        The edges are put into a list for each node, in two passes over
C        the elements, and each short list is sorted: time and memory grow
C        with the size of the mesh. (Until Dec 2026 each connection was
C        inserted into one sorted list for a material: with the square of
C        the size, 25 s for 243,000 nodes.)
C
C     INPUT ARGUMENTS - 
C
C        Character string for naming output file
C
C     OUTPUT ARGUMENTS -
C
C        None
C
C     CHANGE HISTORY -
C
C        $Lognfig/t3d/src/dump_multi_mat_con.f_a $ 
CPVCS    
CPVCS       Rev 1.0   Wed Jul 02 09:19:16 1997   gable
CPVCS    Initial revision.
C
C ######################################################################
C
      implicit none
C
      character*(*) ifile
C
      include 'local_element.h'
      integer icharlnf
      external icharlnf
C
      integer ierror, iunit, n, i, j, k, m, i1, i2, it, ie, ipass
      integer nnodes, nelements, ilen, ityp
      integer min_material, max_material, imaterial, icount
      character log_io*132
      character*32 cmo_name, isubname
C     a file name: the root (up to 32) and an extension
      character*256 ifilename
      character*20 fmt
C
C     attributes of the mesh object
      pointer (ipimt1, imt1)
      integer imt1(*)
      pointer (ipitet, itet1)
      integer itet1(*)
      pointer (ipitettyp, itettyp)
      integer itettyp(*)
      pointer (ipitetoff, itetoff)
      integer itetoff(*)
C
C     The nodes that node n is connected to and that have another material:
C     nbr(ioff(n)+1) to nbr(ioff(n)+num(n)). number(m): how many
C     connections material m has; the nodes of a material are a list:
C     ifirst(m), then next(n), 0 at the end
      integer, allocatable :: ioff(:), num(:), nbr(:), next(:)
      integer, allocatable :: number(:), ifirst(:)
C
C ----------------------------------------------------------------------
C
      isubname = 'dump_mult_mat_con'
C
      write(log_io,100)
  100 format('*********dump_multi_material_list********')
      call writloga('default',0,log_io,0,ierror)
C
      call cmo_get_name(cmo_name,ierror)
      if (ierror .ne. 0) then
         call x3d_error(isubname,'no current mesh object')
         return
      endif
      call cmo_get_info('nnodes',cmo_name,nnodes,ilen,ityp,ierror)
      call cmo_get_info('nelements',cmo_name,nelements,ilen,ityp,
     >                  ierror)
      call cmo_get_info('imt1',cmo_name,ipimt1,ilen,ityp,ierror)
      call cmo_get_info('itet',cmo_name,ipitet,ilen,ityp,ierror)
      call cmo_get_info('itettyp',cmo_name,ipitettyp,ilen,ityp,ierror)
      call cmo_get_info('itetoff',cmo_name,ipitetoff,ilen,ityp,ierror)
      if (ierror .ne. 0) then
         call x3d_error(isubname,'cannot read the mesh object')
         return
      endif
C
      ifilename = ifile(1:icharlnf(ifile)) // '_multi_mat.zone'
      iunit = -1
      call hassign(iunit,ifilename,ierror)
      if (iunit.lt.0 .or. ierror.lt.0) then
         call x3d_error(isubname,'hassign bad file unit')
         return
      endif
C
C     pass 1 counts the connections of each node, pass 2 fills them in (an
C     edge comes once for each element at it)
C
      allocate(ioff(nnodes+1), num(nnodes), next(nnodes))
      num = 0
      do ipass = 1, 2
         do it = 1, nelements
            do ie = 1, nelmnee(itettyp(it))
               i1 = itet1(itetoff(it)+ielmedge1(1,ie,itettyp(it)))
               i2 = itet1(itetoff(it)+ielmedge1(2,ie,itettyp(it)))
               if (imt1(i1) .eq. imt1(i2)) cycle
               num(i1) = num(i1) + 1
               num(i2) = num(i2) + 1
               if (ipass .eq. 2) then
                  nbr(ioff(i1)+num(i1)) = i2
                  nbr(ioff(i2)+num(i2)) = i1
               endif
            enddo
         enddo
         if (ipass .eq. 1) then
            ioff(1) = 0
            do n = 1, nnodes
               ioff(n+1) = ioff(n) + num(n)
            enddo
            allocate(nbr(ioff(nnodes+1)))
            num = 0
         endif
      enddo
C
C     sort each node's list, and keep every connection once
C
      do n = 1, nnodes
         m = 0
         do i = ioff(n)+1, ioff(n)+num(n)
            k = nbr(i)
            j = ioff(n) + m
            do while (j .gt. ioff(n))
               if (nbr(j) .le. k) exit
               j = j - 1
            enddo
            if (j .gt. ioff(n)) then
               if (nbr(j) .eq. k) cycle
            endif
            nbr(j+2:ioff(n)+m+1) = nbr(j+1:ioff(n)+m)
            nbr(j+1) = k
            m = m + 1
         enddo
         num(n) = m
      enddo
C
C     the nodes of each material, in order
C
      min_material = 0
      max_material = -1
      if (nnodes .gt. 0) then
         min_material = minval(imt1(1:nnodes))
         max_material = maxval(imt1(1:nnodes))
      endif
      allocate(number(min_material:max_material))
      allocate(ifirst(min_material:max_material))
      number = 0
      ifirst = 0
      do n = nnodes, 1, -1
         m = imt1(n)
         number(m) = number(m) + num(n)
         next(n) = ifirst(m)
         ifirst(m) = n
      enddo
C
      fmt = '(I7,A,I7)'
      if (nnodes .gt. 9999999) fmt = '(I12,A,I12)'
      do imaterial = min_material, max_material
         icount = number(imaterial)
         if (icount .eq. 0) cycle
         write(log_io,900) imaterial, icount
  900    format
     >   ('Material ',i9, ' has ',i9, ' multi-material connections.')
         call writloga('default',0,log_io,0,ierror)
C        for the short report of dump / fehm (cv_report_lg.f90)
         call dump_count(2,imaterial,icount)
         write(iunit,265) imaterial, ' multi-material connections'
  265    format(i5.5,2x,a)
         write(iunit,270) 'nnum'
  270    format(a4)
         write(iunit,*) icount
         n = ifirst(imaterial)
         do while (n .gt. 0)
            do i = ioff(n)+1, ioff(n)+num(n)
               write(iunit,fmt) n, ',', nbr(i)
            enddo
            n = next(n)
         enddo
      enddo
C
      close(iunit)
      return
      end
