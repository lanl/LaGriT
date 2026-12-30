      subroutine addmesh_delete_overlap(cmoc,cmob,ipitet_delete,
     *                                  ipindex,ipxkey,ierror)
C
C ######################################################################
C
C     PURPOSE -
C
C        addmesh / delete: finds the elements of cmoc that overlap cmob
C        and that addmesh_overlap did not find. That routine looks for
C        vertices of one mesh inside elements of the other, and follows
C        the edges of cmob. It misses an element of cmoc if only its
C        edges or faces cut through cmob.
C
C        An element that has no vertex inside cmob, and has no vertex of
C        cmob inside, can only overlap cmob if it cuts through its
C        outside. So the elements of cmob with a face on the outside are
C        enough. They are sorted by their smallest x, and each element
C        of cmoc is compared with those that have a common range of x.
C
C     INPUT ARGUMENTS -
C
C        cmoc          - The mesh object that loses elements.
C        cmob          - The mesh object it is compared with.
C        ipitet_delete - For each element of cmoc: not 0 if it is known
C                        to overlap.
C        ipindex       - Work array, an integer for each element of cmob.
C        ipxkey        - Work array, a real for each element of cmob.
C
C     OUTPUT ARGUMENTS -
C
C        ipitet_delete - The elements found here have the value it.
C        ierror        - Error flag, 0 is no error.
C
C ######################################################################
C
      implicit none
      include 'local_element.h'
C
      character*(*) cmoc, cmob
      integer ierror
C
      pointer (ipitet_delete, itet_delete)
      integer itet_delete(*)
      pointer (ipindex, index)
      integer index(*)
      pointer (ipxkey, xkey)
      real*8 xkey(*)
C
      pointer (ipxic1, xic1)
      pointer (ipyic1, yic1)
      pointer (ipzic1, zic1)
      real*8 xic1(*), yic1(*), zic1(*)
      pointer (ipxic2, xic2)
      pointer (ipyic2, yic2)
      pointer (ipzic2, zic2)
      real*8 xic2(*), yic2(*), zic2(*)
      pointer (ipitettyp1, itettyp1)
      pointer (ipitetoff1, itetoff1)
      pointer (ipitet1, itet1)
      integer itettyp1(*), itetoff1(*), itet1(*)
      pointer (ipitettyp2, itettyp2)
      pointer (ipitetoff2, itetoff2)
      pointer (ipjtetoff2, jtetoff2)
      pointer (ipitet2, itet2)
      pointer (ipjtet2, jtet2)
      integer itettyp2(*), itetoff2(*), jtetoff2(*), itet2(*), jtet2(*)
C
      integer ne1, ne2, mbndry2, nout, it, jt, i, k, l, n1, n2,
     *        lo, hi, mid, len, ityp, ier
      real*8 p(3,8), q(3,8), pmin(3), pmax(3), qmin(3), qmax(3),
     *       bmin(3), bmax(3), width, ascend
      logical outside, elements_overlap
C
C ######################################################################
C
      ierror=0
      call cmo_get_info('nelements',cmoc,ne1,len,ityp,ier)
      call cmo_get_info('nelements',cmob,ne2,len,ityp,ier)
      if(ne1.le.0.or.ne2.le.0) goto 9999
      call cmo_get_info('mbndry',cmob,mbndry2,len,ityp,ier)
      call cmo_get_info('xic',cmoc,ipxic1,len,ityp,ier)
      call cmo_get_info('yic',cmoc,ipyic1,len,ityp,ier)
      call cmo_get_info('zic',cmoc,ipzic1,len,ityp,ier)
      call cmo_get_info('itettyp',cmoc,ipitettyp1,len,ityp,ier)
      call cmo_get_info('itetoff',cmoc,ipitetoff1,len,ityp,ier)
      call cmo_get_info('itet',cmoc,ipitet1,len,ityp,ier)
      call cmo_get_info('xic',cmob,ipxic2,len,ityp,ier)
      call cmo_get_info('yic',cmob,ipyic2,len,ityp,ier)
      call cmo_get_info('zic',cmob,ipzic2,len,ityp,ier)
      call cmo_get_info('itettyp',cmob,ipitettyp2,len,ityp,ier)
      call cmo_get_info('itetoff',cmob,ipitetoff2,len,ityp,ier)
      call cmo_get_info('jtetoff',cmob,ipjtetoff2,len,ityp,ier)
      call cmo_get_info('itet',cmob,ipitet2,len,ityp,ier)
      call cmo_get_info('jtet',cmob,ipjtet2,len,ityp,ier)
      ierror=ier
      if(ierror.ne.0) goto 9999
C
C     The elements of cmob on its outside. All elements of a surface
C     are: other elements lie on both sides of it.
C
      nout=0
      width=0.0d0
      do k=1,3
         bmin(k)= 1.0d99
         bmax(k)=-1.0d99
      enddo
      do jt=1,ne2
         ityp=itettyp2(jt)
         outside=ityp.eq.ifelmtri.or.ityp.eq.ifelmqud
         do i=1,nelmnef(ityp)
            l=jtet2(jtetoff2(jt)+i)
            if(l.le.0.or.l.ge.mbndry2) outside=.true.
         enddo
         if(outside.and.nelmnen(ityp).ge.3) then
            nout=nout+1
            index(nout)=jt
            call element_places(jt,itettyp2,itetoff2,itet2,
     *           xic2,yic2,zic2,n2,q,qmin,qmax)
            width=max(width,qmax(1)-qmin(1))
            do k=1,3
               bmin(k)=min(bmin(k),qmin(k))
               bmax(k)=max(bmax(k),qmax(k))
            enddo
            xkey(jt)=qmin(1)
         endif
      enddo
      if(nout.eq.0) goto 9999
C
      ascend=1.0d0
      call hpsort1(nout,xkey,ascend,index)
C
      do it=1,ne1
         if(itet_delete(it).ne.0) goto 100
         if(nelmnen(itettyp1(it)).lt.3) goto 100
         call element_places(it,itettyp1,itetoff1,itet1,
     *        xic1,yic1,zic1,n1,p,pmin,pmax)
         do k=1,3
            if(pmax(k).le.bmin(k).or.pmin(k).ge.bmax(k)) goto 100
         enddo
C        the first one that can reach from its smallest x to this one
         lo=1
         hi=nout+1
 50      if(lo.lt.hi) then
            mid=(lo+hi)/2
            if(xkey(index(mid)).lt.pmin(1)-width) then
               lo=mid+1
            else
               hi=mid
            endif
            goto 50
         endif
         do l=lo,nout
            jt=index(l)
            if(xkey(jt).ge.pmax(1)) goto 100
            call element_places(jt,itettyp2,itetoff2,itet2,
     *           xic2,yic2,zic2,n2,q,qmin,qmax)
            do k=1,3
               if(pmax(k).le.qmin(k).or.pmin(k).ge.qmax(k)) goto 90
            enddo
            if(elements_overlap(itettyp1(it),n1,p,
     *                          itettyp2(jt),n2,q)) then
               itet_delete(it)=it
               goto 100
            endif
 90         continue
         enddo
 100     continue
      enddo
C
 9999 continue
      return
      end
C
C ######################################################################
C
      subroutine element_places(it,itettyp,itetoff,itet,xic,yic,zic,
     *                          n,p,pmin,pmax)
C
C     PURPOSE - the n vertices p of element it, and its box.
C
      implicit none
      include 'local_element.h'
      integer it, itettyp(*), itetoff(*), itet(*), n, i, k
      real*8 xic(*), yic(*), zic(*), p(3,8), pmin(3), pmax(3)
C
      n=min(8,nelmnen(itettyp(it)))
      do i=1,n
         k=itet(itetoff(it)+i)
         p(1,i)=xic(k)
         p(2,i)=yic(k)
         p(3,i)=zic(k)
      enddo
      do k=1,3
         pmin(k)=p(k,1)
         pmax(k)=p(k,1)
         do i=2,n
            pmin(k)=min(pmin(k),p(k,i))
            pmax(k)=max(pmax(k),p(k,i))
         enddo
      enddo
      return
      end
C
C ######################################################################
C
      logical function elements_overlap(itypp,np,p,itypq,nq,q)
C
C     PURPOSE - do two convex elements overlap, by more than round-off?
C
C        They do not if there is a direction in which one lies before
C        the other. It is enough to look along the normals of all faces
C        and along the cross products of an edge of one and an edge of
C        the other. For a triangle or quad the normals of its edges in
C        its plane count, too: they are the cross products of the edges
C        with its normal. Elements that only touch do not overlap.
C
      implicit none
      include 'local_element.h'
      integer itypp, np, itypq, nq
      real*8 p(3,8), q(3,8)
C
      integer nap, naq, nep, neq, i, j, k
      real*8 ap(3,24), aq(3,24), ep(3,12), eq(3,12), a(3), s,
     *       size, tol, u, pmin, pmax, qmin, qmax
C
      elements_overlap=.false.
      call element_directions(itypp,p,nap,ap,nep,ep)
      call element_directions(itypq,q,naq,aq,neq,eq)
      size=0.0d0
      do i=2,np
         do k=1,3
            size=max(size,abs(p(k,i)-p(k,1)))
         enddo
      enddo
      s=0.0d0
      do i=2,nq
         do k=1,3
            s=max(s,abs(q(k,i)-q(k,1)))
         enddo
      enddo
      tol=1.0d-9*min(size,s)
C
      do i=1,nap+naq+nep*neq
         if(i.le.nap) then
            do k=1,3
               a(k)=ap(k,i)
            enddo
         elseif(i.le.nap+naq) then
            do k=1,3
               a(k)=aq(k,i-nap)
            enddo
         else
            j=i-nap-naq-1
            call unit_cross(ep(1,1+j/neq),eq(1,1+mod(j,neq)),a)
         endif
C        parallel edges give no direction
         if(a(1).eq.0.0d0.and.a(2).eq.0.0d0.and.a(3).eq.0.0d0) goto 10
         pmin= 1.0d99
         pmax=-1.0d99
         do j=1,np
            u=a(1)*(p(1,j)-p(1,1))+a(2)*(p(2,j)-p(2,1))
     *       +a(3)*(p(3,j)-p(3,1))
            pmin=min(pmin,u)
            pmax=max(pmax,u)
         enddo
         qmin= 1.0d99
         qmax=-1.0d99
         do j=1,nq
            u=a(1)*(q(1,j)-p(1,1))+a(2)*(q(2,j)-p(2,1))
     *       +a(3)*(q(3,j)-p(3,1))
            qmin=min(qmin,u)
            qmax=max(qmax,u)
         enddo
         if(pmax.le.qmin+tol.or.qmax.le.pmin+tol) return
 10      continue
      enddo
      elements_overlap=.true.
      return
      end
C
C ######################################################################
C
      subroutine element_directions(ityp,p,na,a,ne,e)
C
C     PURPOSE - unit normals a of the faces, and unit vectors e along
C        the edges of an element. A face with four vertices has the
C        normals of the two triangles of each of its diagonals, as it
C        can be bent.
C
      implicit none
      include 'local_element.h'
      integer ityp, na, ne
      real*8 p(3,8), a(3,24), e(3,12)
      integer i, j, k, m, nv, iv(4), nf
      real*8 u(3), v(3), s
C
      ne=nelmnee(ityp)
      do i=1,ne
         s=0.0d0
         do k=1,3
            e(k,i)=p(k,ielmedge1(2,i,ityp))-p(k,ielmedge1(1,i,ityp))
            s=s+e(k,i)**2
         enddo
         s=sqrt(s)
         do k=1,3
            if(s.gt.0.0d0) e(k,i)=e(k,i)/s
         enddo
      enddo
C
      na=0
      nf=nelmnef(ityp)
      if(ityp.eq.ifelmtri.or.ityp.eq.ifelmqud) nf=1
      do i=1,nf
         if(ityp.eq.ifelmtri.or.ityp.eq.ifelmqud) then
            nv=nelmnen(ityp)
            do j=1,nv
               iv(j)=j
            enddo
         else
            nv=ielmface0(i,ityp)
            do j=1,nv
               iv(j)=ielmface1(j,i,ityp)
            enddo
         endif
         m=1
         if(nv.eq.4) m=4
         do j=1,m
            do k=1,3
               u(k)=p(k,iv(1+mod(j,nv)))-p(k,iv(j))
               v(k)=p(k,iv(1+mod(j+1,nv)))-p(k,iv(j))
            enddo
            na=na+1
            call unit_cross(u,v,a(1,na))
         enddo
      enddo
C     a triangle or quad: the normals of its edges in its plane
      if(ityp.eq.ifelmtri.or.ityp.eq.ifelmqud) then
         do i=1,ne
            na=na+1
            call unit_cross(e(1,i),a(1,1),a(1,na))
         enddo
      endif
      return
      end
C
C ######################################################################
C
      subroutine unit_cross(u,v,w)
C
C     PURPOSE - w is the unit vector normal to u and v, or 0 if u and v
C        are parallel.
C
      implicit none
      real*8 u(3), v(3), w(3), s
      w(1)=u(2)*v(3)-u(3)*v(2)
      w(2)=u(3)*v(1)-u(1)*v(3)
      w(3)=u(1)*v(2)-u(2)*v(1)
      s=sqrt(w(1)**2+w(2)**2+w(3)**2)
      if(s.le.1.0d-12*sqrt((u(1)**2+u(2)**2+u(3)**2)
     *                    *(v(1)**2+v(2)**2+v(3)**2))) then
         w(1)=0.0d0
         w(2)=0.0d0
         w(3)=0.0d0
      else
         w(1)=w(1)/s
         w(2)=w(2)/s
         w(3)=w(3)/s
      endif
      return
      end
