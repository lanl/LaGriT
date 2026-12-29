*dk,addmesh_merge
      subroutine addmesh_merge(cmoc,cmob,ierror)
C
C ######################################################################
C
C     PURPOSE -
C
C        This routine merges two mesh objects.
C
C     INPUT ARGUMENTS -
C
C        cmoc - The master mesh_object (source1).
C        cmob - The slave mesh_object (source2).
C
C     OUTPUT ARGUMENTS -
C
C        cmoc   - The master mesh_object (sink).
C        ierror - Error flag.
C
C     CHANGE HISTORY -
C
C        $Log: addmesh_merge.f,v $
C        Revision 2.00  2007/11/05 19:45:45  spchu
C        Import to CVS
C
CPVCS    
CPVCS       Rev 1.9   21 Mar 2002 11:19:12   dcg
CPVCS    add addmesh_match and addmesh_match1
CPVCS    
CPVCS       Rev 1.8   Wed Oct 08 12:46:04 1997   gable
CPVCS    Changes from x3d version that allow append vs. merge option
CPVCS    
CPVCS       Rev 1.7   Mon Sep 15 10:13:08 1997   het
CPVCS    Change the definition of _append and _merge
CPVCS    
CPVCS       Rev 1.6   05/30/95 07:52:44   het
CPVCS    Replace mesh_object subroutine parameters by cmo-calls
C
C ######################################################################
C
      implicit real*8 (a-h, o-z)
C
C ######################################################################
C
      include "local_element.h"
C
C ######################################################################
C
      character*(*) cmoc, cmob
      integer ierror
C
C ######################################################################
C
      imat_offset=0
      call addmesh_append(cmoc,cmob,imat_offset,ierror)
C
 9998 continue
      goto 9999
 9999 continue
      return
      end
cC
C ######################################################################
C
      subroutine addmesh_match_points(imsgin,xmsgin,msgtype,nwds,
     *                                cmoa,cmob,pa,pb,ierror)
C
C     PURPOSE - read the three points of mesh1 and of mesh2 that match
C               must bring together
C
C        addmesh/match/mesh3/mesh1/mesh2/ i1 i2 i3 / i4 i5 i6
C        addmesh/match/mesh3/mesh1/mesh2/ x1 y1 z1 / ... / x6 y6 z6
C
C     INPUT   - imsgin,xmsgin,msgtype,nwds: the words of the command
C               cmoa,cmob: names of mesh1 and mesh2
C     OUTPUT  - pa(3,3),pb(3,3): x,y,z of points 1 to 3 of mesh1, mesh2
C               ierror: 0, or -3 after an ERROR
C
C     18 numbers are coordinates, whole numbers too; 6 whole numbers are
C     numbers of vertices. Anything else is an ERROR.
C
      implicit none
      integer nwds,imsgin(nwds),msgtype(nwds),ierror
      real*8 xmsgin(nwds),pa(3,3),pb(3,3)
      character*(*) cmoa,cmob
C
      integer i,j,k,n,nint6,na,nb,ilen,ityp,ierr
      real*8 val(18),pab(3,6)
      logical lbad,addmesh_flat
      external addmesh_flat
      character*132 logmess
      pointer (ipxa,xa),(ipya,ya),(ipza,za)
      pointer (ipxb,xb),(ipyb,yb),(ipzb,zb)
      real*8 xa(*),ya(*),za(*),xb(*),yb(*),zb(*)
C
      ierror=0
C     count the numbers that follow the three names
      n=0
      nint6=0
      do i=6,min(nwds,23)
         if(msgtype(i).ne.1.and.msgtype(i).ne.2) goto 10
         n=n+1
         if(msgtype(i).eq.1) then
            val(n)=dble(imsgin(i))
            if(n.le.6) nint6=nint6+1
         else
            val(n)=xmsgin(i)
         endif
      enddo
 10   continue
C
      if(n.eq.18) then
         do i=1,6
            do k=1,3
               pab(k,i)=val(3*(i-1)+k)
            enddo
         enddo
      elseif(n.eq.6.and.nint6.eq.6) then
         call cmo_get_info('nnodes',cmoa,na,ilen,ityp,ierr)
         call cmo_get_info('nnodes',cmob,nb,ilen,ityp,ierr)
         call cmo_get_info('xic',cmoa,ipxa,ilen,ityp,ierr)
         call cmo_get_info('yic',cmoa,ipya,ilen,ityp,ierr)
         call cmo_get_info('zic',cmoa,ipza,ilen,ityp,ierr)
         call cmo_get_info('xic',cmob,ipxb,ilen,ityp,ierr)
         call cmo_get_info('yic',cmob,ipyb,ilen,ityp,ierr)
         call cmo_get_info('zic',cmob,ipzb,ilen,ityp,ierr)
         do i=1,6
            j=imsgin(5+i)
            lbad=j.lt.1
            if(i.le.3.and.j.gt.na) lbad=.true.
            if(i.gt.3.and.j.gt.nb) lbad=.true.
            if(lbad) then
               write(logmess,'(a,i12)')
     *         'ERROR ADDMESH: match: there is no vertex number',j
               call writloga('default',0,logmess,1,ierr)
               ierror=-3
               return
            endif
            if(i.le.3) then
               pab(1,i)=xa(j)
               pab(2,i)=ya(j)
               pab(3,i)=za(j)
            else
               pab(1,i)=xb(j)
               pab(2,i)=yb(j)
               pab(3,i)=zb(j)
            endif
         enddo
      else
         write(logmess,'(a)')
     *   'ERROR ADDMESH: match needs 6 vertex numbers or 18 coordinates'
         call writloga('default',0,logmess,1,ierr)
         ierror=-3
         return
      endif
C
      do i=1,3
         do k=1,3
            pa(k,i)=pab(k,i)
            pb(k,i)=pab(k,i+3)
         enddo
      enddo
      if(addmesh_flat(pa).or.addmesh_flat(pb)) then
         write(logmess,'(a)')
     *   'ERROR ADDMESH: match: the three points must not be on a line'
         call writloga('default',0,logmess,1,ierr)
         ierror=-3
      endif
      return
      end
C
C ######################################################################
C
      logical function addmesh_flat(p)
C
C     PURPOSE - .true. when the points p(,1), p(,2), p(,3) are on a line
C               or two of them are the same
C
      implicit none
      real*8 p(3,3),u(3),v(3),c(3),uu,vv
      integer k
      do k=1,3
         u(k)=p(k,2)-p(k,1)
         v(k)=p(k,3)-p(k,1)
      enddo
      c(1)=u(2)*v(3)-u(3)*v(2)
      c(2)=u(3)*v(1)-u(1)*v(3)
      c(3)=u(1)*v(2)-u(2)*v(1)
      uu=sqrt(u(1)**2+u(2)**2+u(3)**2)
      vv=sqrt(v(1)**2+v(2)**2+v(3)**2)
      addmesh_flat=
     *   sqrt(c(1)**2+c(2)**2+c(3)**2).le.1.d-10*uu*vv
      return
      end
C
C ######################################################################
C
      subroutine addmesh_match(cmo,pa,pb)
C
C     PURPOSE - move, turn and scale a mesh as a rigid body, so that
C               the points pb of it come to the points pa
C
C     INPUT   - cmo: name of the mesh object that is moved
C               pa(3,3), pb(3,3): x,y,z of three points; not on a line
C
C     STEPS   - 1. Make three axes at right angles for each triangle:
C                  a1 from point 1 to point 2, a3 normal to the
C                  triangle, a2 = a3 x a1.
C               2. For every vertex: its place along the three axes of
C                  pb, seen from pb point 1.
C               3. Multiply by s = |pa2-pa1| / |pb2-pb1| and go the same
C                  distances along the axes of pa, from pa point 1.
C               The first two points come together exactly. The third
C               does too when the triangles have the same shape;
C               otherwise it comes into the plane of the triangle pa,
C               and a WARNING says how far it is from its point.
C
      implicit none
      character*(*) cmo
      real*8 pa(3,3),pb(3,3)
      real*8 a(3,3),b(3,3),d(3),q(3),s,sa,sb,dist
      integer i,j,k,n,ilen,ityp,ierr
      character*132 logmess
      pointer (ipx,xic),(ipy,yic),(ipz,zic)
      real*8 xic(*),yic(*),zic(*)
C
      call addmesh_axes(pa,a,sa)
      call addmesh_axes(pb,b,sb)
      s=sa/sb
C
      call cmo_get_info('nnodes',cmo,n,ilen,ityp,ierr)
      call cmo_get_info('xic',cmo,ipx,ilen,ityp,ierr)
      call cmo_get_info('yic',cmo,ipy,ilen,ityp,ierr)
      call cmo_get_info('zic',cmo,ipz,ilen,ityp,ierr)
C     i=0 is the third point, to see where it goes
      do i=0,n
         if(i.eq.0) then
            q(1)=pb(1,3)
            q(2)=pb(2,3)
            q(3)=pb(3,3)
         else
            q(1)=xic(i)
            q(2)=yic(i)
            q(3)=zic(i)
         endif
         do j=1,3
            d(j)=0.d0
            do k=1,3
               d(j)=d(j)+(q(k)-pb(k,1))*b(k,j)
            enddo
         enddo
         do k=1,3
            q(k)=pa(k,1)+s*(d(1)*a(k,1)+d(2)*a(k,2)+d(3)*a(k,3))
         enddo
         if(i.eq.0) then
            dist=sqrt((q(1)-pa(1,3))**2+(q(2)-pa(2,3))**2
     *               +(q(3)-pa(3,3))**2)
         else
            xic(i)=q(1)
            yic(i)=q(2)
            zic(i)=q(3)
         endif
      enddo
      if(dist.gt.1.d-6*sa) then
         write(logmess,'(a,1pe12.4,a)')
     *   'WARNING: ADDMESH match: the third points are',dist,' apart'
         call writloga('default',0,logmess,1,ierr)
      endif
      return
      end
C
C ######################################################################
C
      subroutine addmesh_axes(p,a,s)
C
C     PURPOSE - three axes of length 1 at right angles for a triangle
C     INPUT   - p(3,3): x,y,z of its three points
C     OUTPUT  - a(,1): from point 1 to point 2; a(,3): the normal;
C               a(,2) = a(,3) x a(,1); s: distance of points 1 and 2
C
      implicit none
      real*8 p(3,3),a(3,3),s,v(3),r
      integer k
      s=sqrt((p(1,2)-p(1,1))**2+(p(2,2)-p(2,1))**2+(p(3,2)-p(3,1))**2)
      do k=1,3
         a(k,1)=(p(k,2)-p(k,1))/s
         v(k)=p(k,3)-p(k,1)
      enddo
      a(1,3)=a(2,1)*v(3)-a(3,1)*v(2)
      a(2,3)=a(3,1)*v(1)-a(1,1)*v(3)
      a(3,3)=a(1,1)*v(2)-a(2,1)*v(1)
      r=sqrt(a(1,3)**2+a(2,3)**2+a(3,3)**2)
      do k=1,3
         a(k,3)=a(k,3)/r
      enddo
      a(1,2)=a(2,3)*a(3,1)-a(3,3)*a(2,1)
      a(2,2)=a(3,3)*a(1,1)-a(1,3)*a(3,1)
      a(3,2)=a(1,3)*a(2,1)-a(2,3)*a(1,1)
      return
      end
