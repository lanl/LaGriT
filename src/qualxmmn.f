*dk,qualxmmn
      subroutine qualxmmn(cgeom,mpary,mpno,npts,xic,yic,zic,
     *                    xmn,ymn,zmn,xmx,ymx,zmx,
     *                    xcen,ycen,zcen,xscl,yscl,zscl,
     *                    nmaspnt,maspnt,ierr)
C
C ######################################################################
C
C        $Log: qualxmmn.f,v $
C        Revision 2.00  2007/11/09 20:03:58  spchu
C        Import to CVS
C
C
CPVCS
CPVCS       Rev 1.21   02 Oct 2007 12:40:28   spchu
CPVCS    original version
C
C#######################################################################
C
C
      implicit real*8 (a-h, o-z)
C
      character*132 logmess
C
C
C#######################################################################
C
C     PURPOSE -
C
C
C        Finds the vertices in a box (xyz), a part of a cylinder (rtz)
C        or a part of a sphere (rtp). Used by rm.
C
C        Vertices on the faces are in. eps and epsa keep round-off from
C        deciding: a vertex that is outside by less is in too. (Until
C        Dec 2026 a box did not have the vertices on its faces.)
C
C     INPUT ARGUMENTS -
C
C        cgeom            xyz, rtz or rtp
C        mpary, mpno      the vertices to look at, and how many
C        npts             number of vertices in the mesh
C        xic, yic, zic    coordinates
C        xmn ... zmx      limits; angles in radians
C        xcen,ycen,zcen   the center
C        xscl,yscl,zscl   factors for the limits, normally 1
C
C     OUTPUT ARGUMENTS -
C
C        nmaspnt, maspnt  how many vertices are in, and their numbers
C
C
C     HISTORY -
C
C        HT0103AA-91
C
C#######################################################################
C
      include 'consts.h'
      character*32 cgeom
      dimension xic(*), yic(*), zic(*), mpary(*)
      dimension maspnt(*)
C
C#######################################################################
C
C     eps: 1e-10 of the size of the mesh; epsa: for angles
      size=0.0d0
      do ii=1,mpno
         i1=mpary(ii)
         i2=mpary(1)
         size=max(size,abs(xic(i1)-xic(i2)),abs(yic(i1)-yic(i2)),
     *            abs(zic(i1)-zic(i2)))
      enddo
      eps=1.0d-10*size
      epsa=1.0d-10
C
      do 50 i1=1,npts
         maspnt(i1)=0
 50   continue
      if(cgeom(1:3).eq.'xyz') then
         xscale=xscl
         yscale=yscl
         zscale=zscl
         xmn1=xscale*(xmn-xcen)+xcen
         ymn1=yscale*(ymn-ycen)+ycen
         zmn1=zscale*(zmn-zcen)+zcen
         xmx1=xscale*(xmx-xcen)+xcen
         ymx1=yscale*(ymx-ycen)+ycen
         zmx1=zscale*(zmx-zcen)+zcen
         do 100 ii=1,mpno
            i1=mpary(ii)
            if(xic(i1).ge.xmn1-eps.and.xic(i1).le.xmx1+eps.and.
     *         yic(i1).ge.ymn1-eps.and.yic(i1).le.ymx1+eps.and.
     *         zic(i1).ge.zmn1-eps.and.zic(i1).le.zmx1+eps)
     *         maspnt(i1)=i1
 100     continue
      endif
      if(cgeom(1:3).eq.'rtz') then
         rscale=xscl
         tscale=yscl
         zscale=zscl
         radmin=rscale*xmn
         radmax=rscale*xmx
         thimin=tscale*ymn
         thimax=tscale*ymx
         zmn1=zscale*(zmn-zcen)+zcen
         zmx1=zscale*(zmx-zcen)+zcen
         do 200 ii=1,mpno
            i1=mpary(ii)
            xp=xic(i1)-xcen
            yp=yic(i1)-ycen
            zp=zic(i1)
            radius=sqrt(xp**2+yp**2)
            call angle3v(zero,zero,zero,xp,yp,zp,thi,dummy)
            maspnt(i1)=0
            if(radius.ge.radmin-eps.and.
     *         radius.le.radmax+eps) then
               if(thi.ge.thimin-epsa.and.
     *            thi.le.thimax+epsa) then
                  if(zp.ge.zmn1-eps.and.zp.le.zmx1+eps) then
                     maspnt(i1)=i1
                  endif
               endif
            endif
 200     continue
      endif
      if(cgeom(1:3).eq.'rtp') then
         rscale=xscl
         tscale=yscl
         pscale=zscl
         radmin=rscale*xmn
         radmax=rscale*xmx
         thimin=tscale*ymn
         thimax=tscale*ymx
         phimin=pscale*zmn
         phimax=pscale*zmx
         do 300 ii=1,mpno
         i1=mpary(ii)
         xp=xic(i1)-xcen
         yp=yic(i1)-ycen
         zp=zic(i1)-zcen
         radius=sqrt(xp**2+yp**2+zp**2)
         call angle3v(zero,zero,zero,xp,yp,zp,phi,thi)
         maspnt(i1)=0
         if(radius.ge.radmin-eps.and.
     *         radius.le.radmax+eps) then
            if(phi.ge.phimin-epsa.and.
     *            phi.le.phimax+epsa) then
               if(thi.ge.thimin-epsa.and.
     *            thi.le.thimax+epsa) then
                  maspnt(i1)=i1
               endif
            endif
         endif
 300     continue
      endif
      n=npts
      call kmprsn(n,maspnt,1,maspnt,1,maspnt,1,nmaspnt)
C
C
      goto 9999
 9999 continue
      return
      end
