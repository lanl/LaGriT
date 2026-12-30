      subroutine dumpstl(ifile,cmonam,ierror)
C
C #####################################################################
C
C     PURPOSE -
C
C        Writes a mesh object of triangles as an ascii STL file
C        (stereolithography):
C
C           solid name
C             facet normal nx ny nz
C               outer loop
C                 vertex x y z          three times, counter-clockwise
C               endloop                 seen from outside
C             endfacet
C           endsolid name
C
C        A facet is a triangle. The normal is a unit vector and follows
C        from the order of the vertices by the right-hand rule. solid
C        must be the first five letters of the file: programs tell an
C        ascii from a binary file by them.
C
C        An STL file describes the outside of a solid. So there is a
C        WARNING if the surface is not closed, if triangles side by side
C        have opposite normals, if more than two triangles meet at an
C        edge, or if the normals point into the solid. The connections
C        are taken from jtet.
C
C     INPUT ARGUMENTS -
C
C        ifile  - name of the file
C        cmonam - name of the mesh object
C
C     OUTPUT ARGUMENTS -
C
C        ierror - 0, or not 0 and no file is written
C
C     CHANGE HISTORY -
C         $Log: dumpstl.f,v $
C         Revision 2.00  2007/11/05 19:45:53  spchu
C         Import to CVS
C
CPVCS    
CPVCS       Rev 1.1   30 Sep 2005 15:40:30   gable
CPVCS    Change floating point number formats from 14.6 to 20.12.
CPVCS    
CPVCS       Rev 1.0   28 Jan 2000 16:35:32   dcg
CPVCS    Initial revision.
CPVCS    
CPVCS       Rev 1.1   Thu Aug 21 14:20:28 1997   gable
CPVCS    Initial Revision
CPVCS    Added option for dump / stl which will output a triangular
CPVCS    sheet CMO in aformat appropriate for Stereo Lithography
CPVCS    as done by Pete Smith (ESA-WMM). Code written by
CPVCS    L. Lundquist.
C
C ######################################################################
C
      implicit none
      include "local_element.h"
C
      character*(*) ifile, cmonam
      integer ierror
C
      pointer (ipitettyp, itettyp)
      pointer (ipitetoff, itetoff)
      pointer (ipjtetoff, jtetoff)
      pointer (ipitet, itet)
      pointer (ipjtet, jtet)
      integer itettyp(*), itetoff(*), jtetoff(*), itet(*), jtet(*)
      pointer (ipxic, xic)
      pointer (ipyic, yic)
      pointer (ipzic, zic)
      real*8 xic(*), yic(*), zic(*)
C
      integer nnodes, nelements, mbndry, ndtopo, ndgeom, nef,
     *        it, jt, i, j, k, l, m, ilen, ityp, ier, iunit,
     *        nother, nbad, nopen, nmany, nflip, nflat, nleft, nout
      real*8 p(3,3), a(3), b(3), c(3), big, small, la, lb, s, vol
      logical same, stl_collapsed
      character*132 logmess
      character*32 title
C
C     STL is read as 4-byte reals by most programs: the largest is
C     3.4e38. Numbers below 1e-99 would need an exponent of 3 digits.
      data big / 3.4d38 /, small / 1.0d-99 /
C
C ######################################################################
C
      ierror=1
      if(ifile.eq.' '.or.ifile(1:min(5,len(ifile))).eq.'-def-') then
         call stl_message('ERROR','no file name',0)
         return
      endif
      call cmo_get_info('nnodes',cmonam,nnodes,ilen,ityp,ier)
      call cmo_get_info('nelements',cmonam,nelements,ilen,ityp,ier)
      call cmo_get_info('mbndry',cmonam,mbndry,ilen,ityp,ier)
      call cmo_get_info('faces_per_element',cmonam,nef,ilen,ityp,ier)
      call cmo_get_info('ndimensions_topo',cmonam,ndtopo,ilen,ityp,ier)
      call cmo_get_info('ndimensions_geom',cmonam,ndgeom,ilen,ityp,ier)
C
C     ------------------------------------------------------------------
C     What STL can not hold: stop before the file is opened.
C
      if(nelements.le.0) then
         call stl_message('ERROR','the mesh object has no triangles',0)
         goto 9000
      endif
      if(ndtopo.eq.3) then
         call stl_message('ERROR',
     *        'STL is for triangles only, see extract / surfmesh',0)
         goto 9000
      endif
      if(ndtopo.ne.2) then
         call stl_message('ERROR','STL is for triangles only',0)
         goto 9000
      endif
      if(ndgeom.ne.3) then
         call stl_message('ERROR',
     *        'ndimensions_geom is not 3, STL needs x, y and z',0)
         goto 9000
      endif
      call cmo_get_info('itettyp',cmonam,ipitettyp,ilen,ityp,ier)
      call cmo_get_info('itetoff',cmonam,ipitetoff,ilen,ityp,ier)
      call cmo_get_info('jtetoff',cmonam,ipjtetoff,ilen,ityp,ier)
      call cmo_get_info('itet',cmonam,ipitet,ilen,ityp,ier)
      call cmo_get_info('jtet',cmonam,ipjtet,ilen,ityp,ier)
      call cmo_get_info('xic',cmonam,ipxic,ilen,ityp,ier)
      call cmo_get_info('yic',cmonam,ipyic,ilen,ityp,ier)
      call cmo_get_info('zic',cmonam,ipzic,ilen,ityp,ier)
      nother=0
      do it=1,nelements
         if(itettyp(it).ne.ifelmtri) nother=nother+1
      enddo
      if(nother.gt.0) then
         call stl_message('ERROR','cells that are not triangles '//
     *        '(quads: see hextotet):',nother)
         goto 9000
      endif
      nbad=0
      do it=1,nelements
         do i=1,3
            k=itet(itetoff(it)+i)
            if(k.lt.1.or.k.gt.nnodes) then
               nbad=nbad+1
            elseif(.not.(abs(xic(k)).lt.big.and.abs(yic(k)).lt.big
     *             .and.abs(zic(k)).lt.big)) then
               nbad=nbad+1
            endif
         enddo
      enddo
      if(nbad.gt.0) then
         call stl_message('ERROR','corners without a number, '//
     *        'or with one too large:',nbad)
         goto 9000
      endif
C
C     ------------------------------------------------------------------
C     Is it the outside of a solid?
C
      nopen=0
      nmany=0
      nflip=0
      nleft=0
      vol=0.0d0
      do it=1,nelements
         call stl_places(it,itetoff,itet,xic,yic,zic,small,p)
         if(stl_collapsed(p)) nleft=nleft+1
C        6 times the volume between the triangle and the first vertex
         do k=1,3
            a(k)=p(k,1)
            b(k)=p(k,2)
            c(k)=p(k,3)
         enddo
         k=itet(itetoff(1)+1)
         do i=1,3
            p(1,i)=p(1,i)-xic(k)
            p(2,i)=p(2,i)-yic(k)
            p(3,i)=p(3,i)-zic(k)
         enddo
         vol=vol+p(1,1)*(p(2,2)*p(3,3)-p(3,2)*p(2,3))
     *          -p(2,1)*(p(1,2)*p(3,3)-p(3,2)*p(1,3))
     *          +p(3,1)*(p(1,2)*p(2,3)-p(2,2)*p(1,3))
         do i=1,3
            l=jtet(jtetoff(it)+i)
            if(l.gt.mbndry) l=l-mbndry
            if(l.le.0.or.l.eq.mbndry.or.l.gt.nef*nelements) then
               nopen=nopen+1
            else
               jt=1+(l-1)/nef
               j=l-nef*(jt-1)
               m=0
               if(j.le.3) m=jtet(jtetoff(jt)+j)
               if(m.gt.mbndry) m=m-mbndry
               if(m.ne.nef*(it-1)+i) then
C                 the neighbor has another neighbor: a third triangle
                  nmany=nmany+1
               else
C                 the edge must go from k to l in one, and from l to
C                 k in the other; places, as a vertex can have two
C                 numbers. An edge without length has no direction.
                  k=itet(itetoff(it)+ielmface1(1,i,ifelmtri))
                  l=itet(itetoff(jt)+ielmface1(1,j,ifelmtri))
                  same=xic(k).eq.xic(l).and.yic(k).eq.yic(l).and.
     *                 zic(k).eq.zic(l)
                  l=itet(itetoff(it)+ielmface1(2,i,ifelmtri))
                  if(xic(k).eq.xic(l).and.yic(k).eq.yic(l).and.
     *               zic(k).eq.zic(l)) same=.false.
                  if(same) nflip=nflip+1
               endif
            endif
         enddo
      enddo
      if(nleft.eq.nelements) then
         call stl_message('ERROR','all triangles have two vertices '//
     *        'at one place',0)
         goto 9000
      endif
C
C     ------------------------------------------------------------------
C     The file.
C
      iunit=-1
      call hassign(iunit,ifile,ier)
      if(iunit.lt.0.or.ier.lt.0) then
         call stl_message('ERROR','the file can not be opened',0)
         goto 9000
      endif
      title=cmonam
      write(iunit,'(a,a)',err=8000) 'solid ',title(1:len_trim(title))
      nflat=0
      nout=0
      do it=1,nelements
         call stl_places(it,itetoff,itet,xic,yic,zic,small,p)
C        a triangle with two vertices at one place is an edge: without
C        it the triangles on its two sides fit together
         if(.not.stl_collapsed(p)) then
C           unit vectors along the two edges at the largest angle, the
C           one opposite to the longest edge: size and shape of the
C           triangle do not matter then
            s=-1.0d0
            do i=1,3
               j=1+mod(i,3)
               m=1+mod(i+1,3)
               la=sqrt((p(1,m)-p(1,j))**2+(p(2,m)-p(2,j))**2+
     *                 (p(3,m)-p(3,j))**2)
               if(la.gt.s) then
                  s=la
                  do k=1,3
                     a(k)=p(k,j)-p(k,i)
                     b(k)=p(k,m)-p(k,i)
                  enddo
               endif
            enddo
            la=sqrt(a(1)**2+a(2)**2+a(3)**2)
            lb=sqrt(b(1)**2+b(2)**2+b(3)**2)
            do k=1,3
               a(k)=a(k)/la
               b(k)=b(k)/lb
            enddo
            c(1)=a(2)*b(3)-a(3)*b(2)
            c(2)=a(3)*b(1)-a(1)*b(3)
            c(3)=a(1)*b(2)-a(2)*b(1)
            s=sqrt(c(1)**2+c(2)**2+c(3)**2)
            if(s.gt.1.0d-14) then
               do k=1,3
                  c(k)=c(k)/s
                  if(abs(c(k)).lt.small) c(k)=0.0d0
               enddo
            else
C              three vertices on a line. It stays, or the triangles
C              beside it would not fit; 0 0 0 is no normal
               nflat=nflat+1
               do k=1,3
                  c(k)=0.0d0
               enddo
            endif
            nout=nout+1
            write(iunit,9030,err=8000) (c(k),k=1,3)
            write(iunit,'(a)',err=8000) '    outer loop'
            do i=1,3
               write(iunit,9040,err=8000) (p(k,i),k=1,3)
            enddo
            write(iunit,'(a)',err=8000) '    endloop'
            write(iunit,'(a)',err=8000) '  endfacet'
         endif
      enddo
 9030 format('  facet normal',1x,3(1pe20.12))
 9040 format('      vertex',1x,3(1pe20.12))
      write(iunit,'(a,a)',err=8000) 'endsolid ',
     *     title(1:len_trim(title))
      close(iunit)
      ierror=0
C
      write(logmess,'(a,i10,a)') 'dump / stl: ',nout,' triangles'
      call writloga('default',0,logmess,0,ier)
      if(nopen.gt.0) call stl_message('WARNING',
     *   'the surface is not closed, edges with one triangle:',nopen)
      if(nmany.gt.0) call stl_message('WARNING',
     *   'triangle edges where more than two triangles meet:',nmany)
      if(nflip.gt.0) call stl_message('WARNING',
     *   'edges between triangles with opposite normals:',nflip/2)
      if(nopen+nmany+nflip.eq.0.and.vol.lt.0.0d0)
     *   call stl_message('WARNING',
     *   'the normals point into the solid, see geniee / 2dnormal',0)
      if(nflat.gt.0) call stl_message('WARNING',
     *   'triangles without area, their normal is 0 0 0:',nflat)
      if(nleft.gt.0) call stl_message('WARNING',
     *   'triangles with two vertices at one place, left out:',nleft)
      return
C
 8000 call stl_message('ERROR','the file can not be written',0)
      close(iunit)
 9000 ierror=1
      return
      end
C
C ######################################################################
C
      logical function stl_collapsed(p)
C
C     PURPOSE - are two vertices of the triangle p at one place?
C
      implicit none
      real*8 p(3,3)
      integer i, j
      stl_collapsed=.false.
      do i=1,3
         j=1+mod(i,3)
         if(p(1,i).eq.p(1,j).and.p(2,i).eq.p(2,j).and.
     *      p(3,i).eq.p(3,j)) stl_collapsed=.true.
      enddo
      return
      end
C
C ######################################################################
C
      subroutine stl_places(it,itetoff,itet,xic,yic,zic,small,p)
C
C     PURPOSE - the vertices p of triangle it; tiny numbers are 0.
C
      implicit none
      integer it, itetoff(*), itet(*), i, k
      real*8 xic(*), yic(*), zic(*), small, p(3,3)
      do i=1,3
         k=itet(itetoff(it)+i)
         p(1,i)=xic(k)
         p(2,i)=yic(k)
         p(3,i)=zic(k)
         do k=1,3
            if(abs(p(k,i)).lt.small) p(k,i)=0.0d0
         enddo
      enddo
      return
      end
C
C ######################################################################
C
      subroutine stl_message(word,text,n)
C
C     PURPOSE - ERROR or WARNING of dump / stl; n is added if not 0.
C
      implicit none
      character*(*) word, text
      integer n, i, ier
      character*20 number
      character*132 logmess
      if(n.ne.0) then
C        (without the blanks in front of the number)
         write(number,'(i20)') n
         i=1
         do while(number(i:i).eq.' ')
            i=i+1
         enddo
         write(logmess,'(a,a,a,a,a)') word,': dump / stl: ',
     *      text,' ',number(i:20)
      else
         write(logmess,'(a,a,a)') word,': dump / stl: ',text
      endif
      call writloga('default',0,logmess,0,ier)
      return
      end
