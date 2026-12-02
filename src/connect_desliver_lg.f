      subroutine connect_desliver_lg(tol,nsliver0,n32,n44,nleft)
C #####################################################################
C     PURPOSE -
C        connect / exact / desliver [, tol] (the default with exact):
C        remove the slivers that are there only because of near ties.
C
C        connect / exact makes the exact Delaunay mesh of the points as
C        stored. Where four points lie on a circle to round-off (two
C        pairs of mirror images always do: the seeds of a conforming
C        Voronoi mesh) it makes slivers: tets about 1e-17 of their
C        size, Delaunay only because round-off moved the points a hair
C        off the circle. The other diagonal of the same four points is
C        Delaunay for points moved by about tol x the edge length, so
C        swapping to it costs nothing real and removes the sliver.
C
C        A sliver here is a tet whose volume is at most tol x L**3 (L
C        its longest edge, 6 V = det) and whose four vertices lie on a
C        circle within tol x its radius. For each, an edge shared by
C        exactly three tets (the sliver and two that share an apex on
C        the other side) is flipped 3 to 2 (find3to2, flip3to2, as
C        recon2 does), but only when both new tets are positive in the
C        exact orientation test (lg_orient3d, lg_predicates3d.c), every
C        face they touch is Delaunay within tol (delta/L >= -tol, as
C        cv_dual measures it), and only across interior faces (jtet
C        below mbndry: not on the outside, and not a face connect
C        marked between three interface points). Otherwise an edge in
C        exactly four tets is tried: the octahedron around it re-cut
C        along one of its other two diagonals (find4to4, flip4to4),
C        with the same tests and no new sliver. Passes repeat until no flip is made;
C        the holes are filled (filholes) and itetclr is set again as
C        connect sets it.
C        A genuine thin tet (its vertices not on a circle) is left: it
C        is the true Delaunay tet.
C
C     INPUT ARGUMENTS -
C        tol      - the relative tolerance (default 1e-10, cv_dual's
C                   delaunay_tol)
C     OUTPUT ARGUMENTS -
C        nsliver0 - slivers found
C        n32      - 3-to-2 flips made (each removes one sliver)
C        n44      - 4-to-4 flips made (each removes one sliver)
C        nleft    - slivers left
C
C     Written for LaGriT, Dec 2026.
C #####################################################################
      implicit none
      include 'cmo.h'
      include 'chydro.h'
      include 'neibor.h'
C
      real*8 tol
      integer nsliver0,n32,n44,nleft
C
      integer it,it2,it3,ip,k1,k2,iflag,ipass,nfl,icmosave,ione,izero
      integer id(12),jd(12),io1,io2,nholes,ier,ilen,itype
      integer npoints,ntets,k,jt,iofs,ipos2,ipos3,it4,i5,i6
      integer i1,i2,i3,i4,iop,ierflg,id4(16,2),jd4(16,2)
      logical lsliv4
      logical lsliver
      real*8 desliver_dl
      character*132 logmess
C
      icmosave=icmoget
      ione=1
      izero=0
      n32=0
      n44=0
      call cmo_get_name(cmo,ier)
      call desliver_ptrs()
C     the flip routines take the pointers from the common blocks
      icmoget=0
C     the flip work arrays (made as initnbr makes them for recon)
      call mflip(izero,ione,'ivacnt')
      call mflip(ione,max(ntets,100),'ivacnt')
      call mflip(ione,max(ntets,100),'iopen')
      nvacnt=0
C
      nsliver0=0
      do it=1,ntets
         if (lsliver(it,tol)) nsliver0=nsliver0+1
      enddo
C
      do ipass=1,20
         nfl=0
         do it=1,ntets
            if (itet(1,it).le.0) go to 100
            if (.not. lsliver(it,tol)) go to 100
            do ip=1,6
C              the two faces of the tet that hold edge ip
               k1=ielist(4*ip-1)
               k2=ielist(4*ip)
               if (jtet(k1,it).ge.mbndry .or.
     *             jtet(k2,it).ge.mbndry) go to 50
C              exactly three tets around the edge: the tets across
C              those two faces have the same apex
               if (itet1(jtet(k1,it)).ne.itet1(jtet(k2,it)))
     *            go to 50
               call find3to2(it,ip,it2,it3,id,jd,iflag,npoints,ntets)
               if (iflag.ne.1) go to 50
               if (itet(1,it2).le.0 .or. itet(1,it3).le.0) go to 50
               call lg_orient3d(xic(id(1)),yic(id(1)),zic(id(1)),
     *            xic(id(2)),yic(id(2)),zic(id(2)),
     *            xic(id(3)),yic(id(3)),zic(id(3)),
     *            xic(id(4)),yic(id(4)),zic(id(4)),io1)
               call lg_orient3d(xic(id(5)),yic(id(5)),zic(id(5)),
     *            xic(id(6)),yic(id(6)),zic(id(6)),
     *            xic(id(7)),yic(id(7)),zic(id(7)),
     *            xic(id(8)),yic(id(8)),zic(id(8)),io2)
C              LaGriT's positive tets are -1 in lg_orient3d's sign
               if (io1.ne.-1 .or. io2.ne.-1) go to 50
C              Delaunay within tol after the flip (delta/L as cv_dual
C              measures it, >= -tol): the face between the two new
C              tets, and each of their faces to a tet that is not
C              itself a sliver (whose circumcenter is round-off)
               if (dfl(id(1),id(5)).lt.-tol) go to 50
               do k=1,8
                  if (jd(k).lt.mbndry .and. jd(k).gt.0) then
                     jt=1+(jd(k)-1)/4
                     if (jt.ne.it .and. jt.ne.it2 .and. jt.ne.it3) then
                        if (.not. lsliver(jt,1.0d-6)) then
                           if (k.le.4) then
                              if (dfl(id(1),itet(1,jt)).lt.-tol)
     *                           go to 50
                           else
                              if (dfl(id(5),itet(1,jt)).lt.-tol)
     *                           go to 50
                           endif
                        endif
                     endif
                  endif
               enddo
               call flip3to2(it,it2,it3,id,jd,npoints,ntets)
               n32=n32+1
               nfl=nfl+1
               go to 100
 50            continue
            enddo
C           no 3-to-2 flip: an edge in exactly four tets, the
C           octahedron around it re-cut along one of its other two
C           diagonals (find4to4, flip4to4, as try4to4x does)
            do ip=1,6
               iofs=4*(ip-1)
               if (jtet(ielist(iofs+3),it).ge.mbndry .or.
     *             jtet(ielist(iofs+4),it).ge.mbndry) go to 70
               it2=1+(jtet(ielist(iofs+3),it)-1)/4
               it3=1+(jtet(ielist(iofs+4),it)-1)/4
               i1=itet(ielist(iofs+1),it)
               i2=itet(ielist(iofs+2),it)
               i3=itet(ielist(iofs+3),it)
               i4=itet(ielist(iofs+4),it)
               i5=itet1(jtet(ielist(iofs+3),it))
               i6=itet1(jtet(ielist(iofs+4),it))
               if (itet(1,it2).le.0 .or. itet(1,it3).le.0) go to 70
               ipos2=4
               do k=1,3
                  if (itet(k,it2).eq.i4) ipos2=k
               enddo
               ipos3=4
               do k=1,3
                  if (itet(k,it3).eq.i3) ipos3=k
               enddo
               if (jtet(ipos2,it2).ge.mbndry .or.
     *             jtet(ipos3,it3).ge.mbndry) go to 70
               it4=1+(jtet(ipos2,it2)-1)/4
               if (it4.ne.1+(jtet(ipos3,it3)-1)/4) go to 70
               if (itet(1,it4).le.0) go to 70
               call find4to4(it,ip,it2,it3,it4,i1,i2,i3,i4,i5,i6,
     *            0,id4(1,1),jd4(1,1),id4(1,2),jd4(1,2),
     *            npoints,ntets,ierflg)
               if (ierflg.ne.0) go to 70
               do iop=1,2
                  if (ok44(iop)) then
                     call flip4to4(it,it2,it3,it4,id4(1,iop),
     *                  jd4(1,iop),npoints,ntets)
                     n44=n44+1
                     nfl=nfl+1
                     go to 100
                  endif
               enddo
 70            continue
            enddo
 100        continue
         enddo
         if (nfl.eq.0) go to 200
      enddo
 200  continue
C
C     fill the holes the 3-to-2 flips left
      nholes=0
      do it=1,ntets
         if (itet(1,it).le.0) then
            nholes=nholes+1
            ivacnt(nholes)=it
         endif
      enddo
      if (nholes.gt.0) then
         call filholes(ipivacnt,nholes,ipiopen,npoints,ntets)
         call cmo_set_info('nelements',cmo,ntets,1,1,ier)
         call desliver_ptrs()
      endif
      nvacnt=0
C     itetclr as connect sets it (the material of the first vertex)
      do it=1,ntets
         itetclr(it)=imt1(itet(1,it))
      enddo
C
      nleft=0
      do it=1,ntets
         if (lsliver(it,tol)) nleft=nleft+1
      enddo
      icmoget=icmosave
      return
C
      contains
C
      logical function ok44(iop)
C     configuration iop of find4to4: its four new tets positive in the
C     exact test, none a near-tie sliver itself, and every face of
C     them Delaunay within tol (the faces among them, and those to
C     tets outside that are not slivers)
      integer iop,m,mm,io,jt4
      ok44=.false.
      do m=1,4
         call lg_orient3d(
     *      xic(id4(4*m-3,iop)),yic(id4(4*m-3,iop)),zic(id4(4*m-3,iop)),
     *      xic(id4(4*m-2,iop)),yic(id4(4*m-2,iop)),zic(id4(4*m-2,iop)),
     *      xic(id4(4*m-1,iop)),yic(id4(4*m-1,iop)),zic(id4(4*m-1,iop)),
     *      xic(id4(4*m,iop)),yic(id4(4*m,iop)),zic(id4(4*m,iop)),io)
         if (io.ne.-1) return
         if (lsliv4(id4(4*m-3,iop),tol)) return
      enddo
      do m=1,3
         do mm=m+1,4
            if (dfl(id4(4*m-3,iop),id4(4*mm-3,iop)).lt.-tol) return
         enddo
      enddo
      do m=1,16
         if (jd4(m,iop).lt.mbndry .and. jd4(m,iop).gt.0) then
            jt4=1+(jd4(m,iop)-1)/4
            if (jt4.ne.it .and. jt4.ne.it2 .and. jt4.ne.it3 .and.
     *          jt4.ne.it4) then
               if (.not. lsliver(jt4,1.0d-6)) then
                  if (dfl(id4(4*((m-1)/4)+1,iop),itet(1,jt4))
     *                .lt.-tol) return
               endif
            endif
         endif
      enddo
      ok44=.true.
      end function ok44
C
      real*8 function dfl(ia,ib)
C     delta/L of the face between the tets whose 4 vertices are at
C     ia (in id, or itet) and ib: see desliver_dl
      integer ia(4),ib(4)
      dfl=desliver_dl(ia,ib)
      end function dfl
C
      subroutine desliver_ptrs()
      call cmo_get_info('nnodes',cmo,npoints,ilen,itype,ier)
      call cmo_get_info('nelements',cmo,ntets,ilen,itype,ier)
      call cmo_get_info('mbndry',cmo,mbndry,ilen,itype,ier)
      call cmo_get_info('imt1',cmo,ipimt1,ilen,itype,ier)
      call cmo_get_info('itp1',cmo,ipitp1,ilen,itype,ier)
      call cmo_get_info('icr1',cmo,ipicr1,ilen,itype,ier)
      call cmo_get_info('xic',cmo,ipxic,ilen,itype,ier)
      call cmo_get_info('yic',cmo,ipyic,ilen,itype,ier)
      call cmo_get_info('zic',cmo,ipzic,ilen,itype,ier)
      call cmo_get_info('itetclr',cmo,ipitetclr,ilen,itype,ier)
      call cmo_get_info('itet',cmo,ipitet,ilen,itype,ier)
      call cmo_get_info('jtet',cmo,ipjtet,ilen,itype,ier)
      end subroutine desliver_ptrs
C
      end
C
C #####################################################################
      logical function lsliver(it,tol)
C #####################################################################
C     PURPOSE -
C        Is tet it a sliver from a near tie? (lsliv4)
C #####################################################################
      implicit none
      include 'cmo.h'
      integer it
      real*8 tol
      logical lsliv4
      lsliver=lsliv4(itet(1,it),tol)
      return
      end
C
C #####################################################################
      logical function lsliv4(iv,tol)
C #####################################################################
C     PURPOSE -
C        Is the tet with vertices iv(4) a sliver from a near tie:
C        |det| <= tol x L**3 (L its longest edge) and its four vertices
C        on a circle within tol x the radius (the circle of its largest
C        face)?
C #####################################################################
      implicit none
      include 'cmo.h'
      integer iv(4)
      real*8 tol
      integer j,k,kb,f(3),m
      real*8 p(3,4),u(3),v(3),w(3),c(3),det,el,ar,best,r,d
      integer ifc(3,4)
      data ifc / 2,3,4, 1,3,4, 1,2,4, 1,2,3 /
      lsliv4=.false.
      do j=1,4
         if (iv(j).le.0) return
         p(1,j)=xic(iv(j))
         p(2,j)=yic(iv(j))
         p(3,j)=zic(iv(j))
      enddo
      el=0.0d0
      do j=1,3
         do k=j+1,4
            d=(p(1,k)-p(1,j))**2+(p(2,k)-p(2,j))**2+
     *        (p(3,k)-p(3,j))**2
            el=max(el,d)
         enddo
      enddo
      el=sqrt(el)
      if (el.le.0.0d0) return
      do m=1,3
         u(m)=p(m,2)-p(m,1)
         v(m)=p(m,3)-p(m,1)
         w(m)=p(m,4)-p(m,1)
      enddo
      det=u(1)*(v(2)*w(3)-v(3)*w(2))-u(2)*(v(1)*w(3)-v(3)*w(1))+
     *    u(3)*(v(1)*w(2)-v(2)*w(1))
      if (abs(det).gt.tol*el**3) return
C     the largest face and the circle through it
      best=-1.0d0
      kb=1
      do k=1,4
         do m=1,3
            u(m)=p(m,ifc(2,k))-p(m,ifc(1,k))
            v(m)=p(m,ifc(3,k))-p(m,ifc(1,k))
         enddo
         w(1)=u(2)*v(3)-u(3)*v(2)
         w(2)=u(3)*v(1)-u(1)*v(3)
         w(3)=u(1)*v(2)-u(2)*v(1)
         ar=w(1)**2+w(2)**2+w(3)**2
         if (ar.gt.best) then
            best=ar
            kb=k
         endif
      enddo
      if (.not.(best.gt.0.0d0)) return
      do j=1,3
         f(j)=ifc(j,kb)
      enddo
      do m=1,3
         u(m)=p(m,f(2))-p(m,f(1))
         v(m)=p(m,f(3))-p(m,f(1))
      enddo
      w(1)=u(2)*v(3)-u(3)*v(2)
      w(2)=u(3)*v(1)-u(1)*v(3)
      w(3)=u(1)*v(2)-u(2)*v(1)
C     center = p1 + (|u|^2 (v x w) + |v|^2 (w x u)) / (2 |w|^2)
      ar=u(1)**2+u(2)**2+u(3)**2
      d=v(1)**2+v(2)**2+v(3)**2
      c(1)=p(1,f(1))+(ar*(v(2)*w(3)-v(3)*w(2))+
     *     d*(w(2)*u(3)-w(3)*u(2)))/(2.0d0*best)
      c(2)=p(2,f(1))+(ar*(v(3)*w(1)-v(1)*w(3))+
     *     d*(w(3)*u(1)-w(1)*u(3)))/(2.0d0*best)
      c(3)=p(3,f(1))+(ar*(v(1)*w(2)-v(2)*w(1))+
     *     d*(w(1)*u(2)-w(2)*u(1)))/(2.0d0*best)
      r=sqrt((p(1,f(1))-c(1))**2+(p(2,f(1))-c(2))**2+
     *       (p(3,f(1))-c(3))**2)
      d=sqrt((p(1,kb)-c(1))**2+(p(2,kb)-c(2))**2+
     *       (p(3,kb)-c(3))**2)
      lsliv4=abs(d-r).le.tol*r
      return
      end
C
C #####################################################################
      real*8 function desliver_dl(ia,ib)
C #####################################################################
C     PURPOSE -
C        delta / L of the face shared by tets ia and ib (each 4 vertex
C        numbers), as cv_dual's Delaunay check measures it: delta =
C        (cb - ca) . n, ca and cb the circumcenters, n the unit normal
C        of the face pointing away from ia's own vertex, L the mean
C        edge of the face. >= 0: locally Delaunay; near 0: a tie. A
C        large positive value if the two do not share a face.
C #####################################################################
      implicit none
      include 'cmo.h'
      integer ia(4),ib(4)
      integer j,k,ns,is(3),ioa,iob,m
      real*8 r0(3),ca(3),cb(3),u(3),v(3),w(3),en,el
      logical inb
      desliver_dl=1.0d30
      ns=0
      ioa=0
      do j=1,4
         inb=.false.
         do k=1,4
            if (ia(j).eq.ib(k)) inb=.true.
         enddo
         if (inb) then
            ns=ns+1
            if (ns.le.3) is(ns)=ia(j)
         else
            ioa=ia(j)
         endif
      enddo
      if (ns.ne.3 .or. ioa.eq.0) return
      iob=0
      do k=1,4
         if (ib(k).ne.is(1).and.ib(k).ne.is(2).and.ib(k).ne.is(3))
     *      iob=ib(k)
      enddo
      if (iob.eq.0) return
      r0(1)=xic(is(1))
      r0(2)=yic(is(1))
      r0(3)=zic(is(1))
      call desliver_cc(ia,r0,ca)
      call desliver_cc(ib,r0,cb)
      do m=1,3
         u(m)=xyz(is(2),m)-r0(m)
         v(m)=xyz(is(3),m)-r0(m)
      enddo
      w(1)=u(2)*v(3)-u(3)*v(2)
      w(2)=u(3)*v(1)-u(1)*v(3)
      w(3)=u(1)*v(2)-u(2)*v(1)
      en=sqrt(w(1)**2+w(2)**2+w(3)**2)
      if (.not.(en.gt.0.0d0)) return
C     away from ia's own vertex
      if (w(1)*(xyz(ioa,1)-r0(1))+w(2)*(xyz(ioa,2)-r0(2))+
     *    w(3)*(xyz(ioa,3)-r0(3)).gt.0.0d0) en=-en
      el=(sqrt(u(1)**2+u(2)**2+u(3)**2)+sqrt(v(1)**2+v(2)**2+v(3)**2)
     *   +sqrt((u(1)-v(1))**2+(u(2)-v(2))**2+(u(3)-v(3))**2))/3.0d0
      desliver_dl=((cb(1)-ca(1))*w(1)+(cb(2)-ca(2))*w(2)+
     *             (cb(3)-ca(3))*w(3))/en/el
      return
      contains
      real*8 function xyz(i,m)
      integer i,m
      if (m.eq.1) xyz=xic(i)
      if (m.eq.2) xyz=yic(i)
      if (m.eq.3) xyz=zic(i)
      end function xyz
      end
C
C #####################################################################
      subroutine desliver_cc(iv,r0,c)
C #####################################################################
C     the circumcenter of the tet with vertices iv, relative to r0
C #####################################################################
      implicit none
      include 'cmo.h'
      integer iv(4)
      real*8 r0(3),c(3)
      real*8 p(3,4),a(3),b(3),d(3),bxd(3),dxa(3),axb(3),den
      integer j
      do j=1,4
         p(1,j)=xic(iv(j))-r0(1)
         p(2,j)=yic(iv(j))-r0(2)
         p(3,j)=zic(iv(j))-r0(3)
      enddo
      do j=1,3
         a(j)=p(j,2)-p(j,1)
         b(j)=p(j,3)-p(j,1)
         d(j)=p(j,4)-p(j,1)
      enddo
      bxd(1)=b(2)*d(3)-b(3)*d(2)
      bxd(2)=b(3)*d(1)-b(1)*d(3)
      bxd(3)=b(1)*d(2)-b(2)*d(1)
      dxa(1)=d(2)*a(3)-d(3)*a(2)
      dxa(2)=d(3)*a(1)-d(1)*a(3)
      dxa(3)=d(1)*a(2)-d(2)*a(1)
      axb(1)=a(2)*b(3)-a(3)*b(2)
      axb(2)=a(3)*b(1)-a(1)*b(3)
      axb(3)=a(1)*b(2)-a(2)*b(1)
      den=2.0d0*(a(1)*bxd(1)+a(2)*bxd(2)+a(3)*bxd(3))
      do j=1,3
         c(j)=p(j,1)+((a(1)**2+a(2)**2+a(3)**2)*bxd(j)+
     *        (b(1)**2+b(2)**2+b(3)**2)*dxa(j)+
     *        (d(1)**2+d(2)**2+d(3)**2)*axb(j))/den
      enddo
      return
      end
