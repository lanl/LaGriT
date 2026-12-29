      subroutine circumradius_lg(ncell,itettyp,itetoff,itet,
     &           xic,yic,zic,value)
C
C #####################################################################
C
C     PURPOSE -
C
C        Fill a cell attribute with the radius of the circle through
C        the vertices of each triangle, or of the sphere through the
C        vertices of each tet, for
C           cmo / addatt / mo / circumradius / att_name
C        Triangles can have any direction in space. An inverted tet
C        has the same radius as the tet it is a mirror image of.
C
C        A triangle of zero area or a tet of zero volume has no such
C        circle or sphere: its value is RFLAT, larger than any real
C        radius, so that a test for large radii finds it too. Cells
C        of other types get 0. A WARNING gives the number of each.
C
C     INPUT ARGUMENTS -
C
C        ncell        - number of cells
C        itettyp      - type of each cell
C        itetoff      - where the vertices of each cell start in itet
C        itet         - the vertices of the cells
C        xic,yic,zic  - vertex coordinates
C
C     OUTPUT ARGUMENTS -
C
C        value        - the circumradius of each cell
C
C #####################################################################
C
      implicit none
      include 'local_element.h'
C
      integer ncell
      integer itettyp(*),itetoff(*),itet(*)
      real*8 xic(*),yic(*),zic(*),value(*)
C
      real*8 RFLAT
      parameter (RFLAT=1.0d30)
C
      integer i,j,i1,j1,nflat,nother,ierr
      real*8 e(3,3),r
      character*132 logmess
C
      nflat = 0
      nother = 0
      do i = 1, ncell
         if(itettyp(i) .eq. ifelmtri .or.
     &      itettyp(i) .eq. ifelmtet) then
C
C           The edges from the first vertex. Everything else uses only
C           these, so large coordinates (UTM) lose no digits.
C
            i1 = itet(itetoff(i)+1)
            do j = 2, nelmnen(itettyp(i))
               j1 = itet(itetoff(i)+j)
               e(1,j-1) = xic(j1) - xic(i1)
               e(2,j-1) = yic(j1) - yic(i1)
               e(3,j-1) = zic(j1) - zic(i1)
            enddo
            if(itettyp(i) .eq. ifelmtri) then
               call circumradius_tri_lg(e(1,1),e(1,2),r)
            else
               call circumradius_tet_lg(e(1,1),e(1,2),e(1,3),r)
            endif
            if(r .lt. 0.0d0) then
               nflat = nflat + 1
               r = RFLAT
            endif
            value(i) = r
         else
            nother = nother + 1
            value(i) = 0.0d0
         endif
      enddo
C
      if(nflat .gt. 0) then
         write(logmess,'(a,i9,a)')
     &   'WARNING: circumradius: cells of zero area or volume: ',
     &   nflat,'  set to 1E30'
         call writloga('default',0,logmess,0,ierr)
      endif
      if(nother .gt. 0) then
         write(logmess,'(a,i9,a)')
     &   'WARNING: circumradius: cells not triangle or tet: ',
     &   nother,'  set to 0'
         call writloga('default',0,logmess,0,ierr)
      endif
C
      return
      end
C
C #####################################################################
C
      subroutine circumradius_tri_lg(a,b,r)
C
C     PURPOSE -
C
C        Circumradius of a triangle: the product of the lengths of its
C        three edges / (4 * area).
C
C     INPUT ARGUMENTS -
C
C        a,b - the edges from the first vertex to the other two
C
C     OUTPUT ARGUMENTS -
C
C        r   - the circumradius; -1 if the area is zero
C
C #####################################################################
C
      implicit none
      real*8 a(3),b(3),r
C
      integer k
      real*8 u(3),v(3),w(3),c(3),big,area2,al,bl,cl,length3_lg
C
C     Scale by the largest component, so that very small or very large
C     triangles do not underflow or overflow
C
      r = -1.0d0
      big = 0.0d0
      do k = 1, 3
         big = max(big,abs(a(k)),abs(b(k)))
      enddo
      if(big .le. 0.0d0) return
      do k = 1, 3
         u(k) = a(k)/big
         v(k) = b(k)/big
         w(k) = (b(k) - a(k))/big
      enddo
      al = length3_lg(u)
      bl = length3_lg(v)
      cl = length3_lg(w)
C
C     Twice the area, from the two shorter edges (either sign): the
C     round-off is smallest
C
      if(al .ge. bl .and. al .ge. cl) then
         call cross3_lg(v,w,c)
         area2 = length3_lg(c)
         if(area2 .le. 16.0d0*epsilon(1.0d0)*bl*cl) return
      elseif(bl .ge. cl) then
         call cross3_lg(u,w,c)
         area2 = length3_lg(c)
         if(area2 .le. 16.0d0*epsilon(1.0d0)*al*cl) return
      else
         call cross3_lg(u,v,c)
         area2 = length3_lg(c)
         if(area2 .le. 16.0d0*epsilon(1.0d0)*al*bl) return
      endif
C
      r = big*(al*bl*cl/(2.0d0*area2))
      return
      end
C
C #####################################################################
C
      subroutine circumradius_tet_lg(a,b,c,r)
C
C     PURPOSE -
C
C        Circumradius of a tet: the distance from its first vertex to
C        the center of the sphere through its vertices, which is
C          (|a|**2 b x c + |b|**2 c x a + |c|**2 a x b) / (2 a.(b x c))
C        from the first vertex.
C
C     INPUT ARGUMENTS -
C
C        a,b,c - the edges from the first vertex to the other three
C
C     OUTPUT ARGUMENTS -
C
C        r     - the circumradius; -1 if the volume is zero
C
C #####################################################################
C
      implicit none
      real*8 a(3),b(3),c(3),r
C
      integer k
      real*8 u(3),v(3),w(3),vw(3),wu(3),uv(3),s(3)
      real*8 big,vol6,ul,vl,wl,length3_lg
C
C     Scale by the largest component, so that very small or very large
C     tets do not underflow or overflow
C
      r = -1.0d0
      big = 0.0d0
      do k = 1, 3
         big = max(big,abs(a(k)),abs(b(k)),abs(c(k)))
      enddo
      if(big .le. 0.0d0) return
      do k = 1, 3
         u(k) = a(k)/big
         v(k) = b(k)/big
         w(k) = c(k)/big
      enddo
      ul = length3_lg(u)
      vl = length3_lg(v)
      wl = length3_lg(w)
      call cross3_lg(v,w,vw)
      call cross3_lg(w,u,wu)
      call cross3_lg(u,v,uv)
C
C     Six times the volume. Zero if it is no larger than the round-off
C
      vol6 = u(1)*vw(1) + u(2)*vw(2) + u(3)*vw(3)
      if(abs(vol6) .le. 16.0d0*epsilon(1.0d0)*ul*vl*wl) return
C
      do k = 1, 3
         s(k) = ul*ul*vw(k) + vl*vl*wu(k) + wl*wl*uv(k)
      enddo
      r = big*(length3_lg(s)/(2.0d0*abs(vol6)))
      return
      end
C
C #####################################################################
C
      subroutine cross3_lg(a,b,c)
C
C     PURPOSE - the cross product c = a x b
C
      implicit none
      real*8 a(3),b(3),c(3)
      c(1) = a(2)*b(3) - a(3)*b(2)
      c(2) = a(3)*b(1) - a(1)*b(3)
      c(3) = a(1)*b(2) - a(2)*b(1)
      return
      end
C
C #####################################################################
C
      real*8 function length3_lg(a)
C
C     PURPOSE - the length of a vector
C
      implicit none
      real*8 a(3)
      length3_lg = sqrt(a(1)*a(1) + a(2)*a(2) + a(3)*a(3))
      return
      end
