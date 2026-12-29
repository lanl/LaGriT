      subroutine isosurface(ipfield,value,npoints,ntets,
     *                              cmoin,cmoout,ierr1)
C
C #####################################################################
C
C     PURPOSE -
C
C        Extracts the surface field = value from a 3D mesh of tets,
C        pyramids, prisms or hexes, or a mix of them.
C
C     HOW IT WORKS -
C
C        1. Every cell is cut into polygons (iso_cell_lg). The first
C           time they are only counted, so that the arrays fit.
C        2. Corners on the same edge of the mesh are the same vertex
C           (hash table), and so are corners closer than epsilone (k-D
C           tree): the two sides of a material interface have vertices
C           of their own.
C        3. A polygon with 4 corners is a quad, others are cut into
C           triangles. Cells found twice are made once.
C        The time grows with the number of cells, and with n log n of
C        the vertices of the surface. (Until Dec 2026 a table of cases
C        was used, and every vertex was compared with all others.)
C
C        The normals point to the higher values of the field.
C
C     INPUT ARGUMENTS -
C
C        ipfield   - POINTER TO FIELD TO BE ISOSURFACED
C        value     - VALUE OF FIELD ON ISOSURFACE
C        npoints   - NUMBER OF POINTS
C        ntets     - NUMBER OF TETS
C        cmoin     - NAME OF THE EXISTING MESH OBJECT
C        cmoout    - NAME OF THE NEW MESH OBJECT
C
C     OUTPUT ARGUMENTS -
C
C        ierr1   - ERROR RETURNED (ZERO IF NO ERRORS)
C
C     CHANGE HISTORY -
C  $Log: isosurface.f,v $
C  Revision 2.00  2007/11/05 19:45:59  spchu
C  Import to CVS
C
CPVCS    
CPVCS       Rev 1.30   03 Mar 2006 09:16:22   gable
CPVCS    Fixed problem with the case where no elements were created. For
CPVCS    example in the case where a plane is extracted from a 3D object
CPVCS    but the plane does not intersect the 3D object anywhere. In that
CPVCS    case a new mesh object was created that was 2*nnodes and 2*nelements
CPVCS    of the input mesh object but there was nothing in the output mesh
CPVCS    object. Now the output mesh object is created but nnodes=nelements=0.
CPVCS    
CPVCS       Rev 1.29   27 Jul 2001 10:19:24   dcg
CPVCS    set edges_per_element
CPVCS    make code implicit none
C
C
C ######################################################################
C
      implicit none
      real*8 value
      integer npoints,ntets,ierr1
C
      include "local_element.h"
      include "chydro.h"
C
      integer nplen
      parameter (nplen=1000000)
C
C   Definitions for incoming (existing) cmo
C
      pointer (ipfield,field)
      real*8 field(nplen)
      pointer (ipitp1, itp1)
      integer itp1(nplen)
      pointer (ipxic, xic)
      pointer (ipyic, yic)
      pointer (ipzic, zic)
      real*8 xic(nplen), yic(nplen), zic(nplen)
      pointer (ipitetclr, itetclr)
      pointer (ipitettyp, itettyp)
      pointer (ipitetoff, itetoff)
      pointer (ipjtetoff, jtetoff)
      pointer (ipitet1, itet1)
      pointer (ipjtet1, jtet1)
      integer itetclr(nplen), itettyp(nplen),
     *     itetoff(nplen), jtetoff(nplen)
      integer itet1(nplen) , jtet1(nplen)
C
C   Definitions for cmo that is to be created
C
      pointer (ipimt1a, imt1a)
      pointer (ipitp1a, itp1a)
      pointer (ipicr1a, icr1a)
      pointer (ipisn1a, isn1a)
      integer imt1a(nplen), itp1a(nplen),
     *        icr1a(nplen), isn1a(nplen)
      pointer (ipxica, xica)
      pointer (ipyica, yica)
      pointer (ipzica, zica)
      real*8 xica(nplen), yica(nplen), zica(nplen)
      pointer (ipitetclra, itetclra)
      pointer (ipitettypa, itettypa)
      pointer (ipitetoffa, itetoffa)
      pointer (ipjtetoffa, jtetoffa)
      pointer (ipiteta1, iteta1)
      pointer (ipjteta1, jteta1)
      integer itetclra(nplen), itettypa(nplen),
     *      itetoffa(nplen), jtetoffa(nplen)
      integer iteta1(nplen) , jteta1(nplen)
C
      pointer (ipint1a, int1a)
      integer int1a(nplen)
C
      pointer (ipidone, idone)
      integer idone(nplen)
C
C   Temporary arrays.
C   The polygons, all corners one after another:
C     ica, icb   the vertices of the mesh a corner is between
C     icu        its number in the list of different corners
C     npst, ipcell   corners before polygon i; the cell it comes from
      pointer (ipica, ica)
      pointer (ipicb, icb)
      pointer (ipicu, icu)
      pointer (ipnpst, npst)
      pointer (ipipcell, ipcell)
      integer ica(nplen),icb(nplen),icu(nplen),npst(nplen),
     *        ipcell(nplen)
C   The different corners:
C     ihash      hash table of them
C     iua, iub   the vertices of the mesh they are between
C     xu, yu, zu, wu   their place, and the weight of iub
C     iuv        the vertex of the surface they become
      pointer (ipihash, ihash)
      pointer (ipiua, iua)
      pointer (ipiub, iub)
      pointer (ipiuv, iuv)
      integer ihash(nplen),iua(nplen),iub(nplen),iuv(nplen)
      pointer (ipxu, xu)
      pointer (ipyu, yu)
      pointer (ipzu, zu)
      pointer (ipwu, wu)
      real*8 xu(nplen),yu(nplen),zu(nplen),wu(nplen)
C   k-D tree and what it finds
      pointer (iplinkt, linkt)
      pointer (ipsbox, sbox)
      pointer (ipifound, ifound)
      integer linkt(nplen),ifound(nplen)
      real*8 sbox(nplen)
C   The cells of the surface: vertices (0 last for a triangle), the
C   key to find them again, the cell of the mesh; and lists by the
C   largest vertex
      pointer (ipielv, ielv)
      pointer (ipielk, ielk)
      pointer (ipielc, ielc)
      pointer (ipiefirst, iefirst)
      pointer (ipienext, ienext)
      integer ielv(4,nplen),ielk(4,nplen),ielc(nplen),
     *        iefirst(nplen),ienext(nplen)
C   lists to pass to cmo_interpolate
      pointer(iplist,list)
      pointer(ipilist,ilist)
      pointer(ipxweight,xweight)
      integer list(nplen), ilist(2,nplen)
      real*8 xweight(2,nplen)
C
      character*132 logmess
      character*(*) cmoin, cmoout
      character*32 isubname
C
C   one cell: at most 12 corners; 6 faces that touch, of 4 corners
      real*8 fv(maxnen),xcell(maxnen),ycell(maxnen),zcell(maxnen)
      integer nside(12),kface(12),iva(24),ivb(24),ipn(12),itmp(4)
C
      real*8 xmax,ymax,zmax,xmin,ymin,zmin,epsilone,epsf,fmin,fmax,
     * volelm,t
      integer npoly,ipass,npolys,ncorner,ncut,nfan,nhash,ih,iu,nu,
     * iv,ic,i2,ks,ke,m,mp,mq,nv,ne,ip,jnbr,ncode,nfound,ncheck
      integer i,j,k,it,in,index,jf,jt,node1,j1,
     * icscode,leni,idelete,nefout,nenout,neeout,mbndry,length,
     * icmotype,ierror,nef,nsdtopo,ntetsn,npointsn,nvalue,nlist,
     * i1,icount,ierrdum,ityp,ilen,ier,numtris,numquads
      logical use,onmesh,again,iso_too_big_lg
C
C  initialize
      nvalue=2
      isubname = 'isosurface'
      ierr1 = 0
      npointsn = 0
      ntetsn = 0
C
      call cmo_get_info('ndimensions_topo',cmoin,nsdtopo,leni,
     * 			icmotype,ierror)
      if(nsdtopo.ne.3) then
         ierr1=1
         write(logmess,'(a)') 'ERROR extract: the input must be a'//
     *      ' 3D mesh (tets, pyramids, prisms, hexes)'
         call writloga('default',0,logmess,0,ierror)
         goto 9999
      endif
      if(cmoin.eq.cmoout) then
         ierr1=1
         write(logmess,'(a)') 'ERROR extract: the output mesh object'//
     *      ' must have another name than the input'
         call writloga('default',0,logmess,0,ierror)
         goto 9999
      endif
C
C   Get the existing cmo
C
      call cmo_get_info('mbndry',cmoin,mbndry,leni,icmotype,
     *			ierror)
      call cmo_get_info('faces_per_element',cmoin,nef,leni,
     * 			icmotype,ierror)
      call cmo_get_info('itp1',cmoin,ipitp1,leni,icmotype,ierror)
      call cmo_get_info('xic',cmoin,ipxic,leni,icmotype,ierror)
      call cmo_get_info('yic',cmoin,ipyic,leni,icmotype,ierror)
      call cmo_get_info('zic',cmoin,ipzic,leni,icmotype,ierror)
      call cmo_get_info('itetclr',cmoin,ipitetclr,leni,icmotype,
     *			ierror)
      call cmo_get_info('itettyp',cmoin,ipitettyp,leni,icmotype,
     *			ierror)
      call cmo_get_info('itetoff',cmoin,ipitetoff,leni,icmotype,
     *			ierror)
      call cmo_get_info('jtetoff',cmoin,ipjtetoff,leni,icmotype,
     *			ierror)
      call cmo_get_info('itet',cmoin,ipitet1,leni,icmotype,
     *			ierror)
      call cmo_get_info('jtet',cmoin,ipjtet1,leni,icmotype,
     *			ierror)
C
C   The size of the mesh and the range of the field. Corners closer
C   than epsilone are one vertex; a field value closer than epsf to
C   value counts as value.
C
      do i=1,npoints
         if(i.eq.1.or.xic(i).lt.xmin) xmin=xic(i)
         if(i.eq.1.or.xic(i).gt.xmax) xmax=xic(i)
         if(i.eq.1.or.yic(i).lt.ymin) ymin=yic(i)
         if(i.eq.1.or.yic(i).gt.ymax) ymax=yic(i)
         if(i.eq.1.or.zic(i).lt.zmin) zmin=zic(i)
         if(i.eq.1.or.zic(i).gt.zmax) zmax=zic(i)
         if(i.eq.1.or.field(i).lt.fmin) fmin=field(i)
         if(i.eq.1.or.field(i).gt.fmax) fmax=field(i)
      enddo
      epsilone = 1.0d-6*sqrt((xmax-xmin)**2 + (ymax-ymin)**2 +
     *                       (zmax-zmin)**2)
      epsf = 1.0d-10*(fmax-fmin)
C
C   1. The polygons: count them (ipass 1), then keep them (ipass 2).
C
      do ipass=1,2
         npoly=0
         ncut=0
         nfan=0
         do it=1,ntets
            ityp=itettyp(it)
            if((ityp.eq.ifelmtet.or.ityp.eq.ifelmpyr.or.
     *          ityp.eq.ifelmpri.or.ityp.eq.ifelmhex).and.
     *          itet1(itetoff(it)+1).gt.0) then
               do in=1,nelmnen(ityp)
                  fv(in)=field(itet1(itetoff(it)+in))
                  if(abs(fv(in)-value).le.epsf) fv(in)=value
               enddo
               call iso_cell_lg(ityp,fv,value,npolys,nside,kface,
     *            iva,ivb)
               ks=0
               do ip=1,npolys
                  use=.true.
                  if(kface(ip).gt.0) then
C                    The surface touches this face and the cell is
C                    above it. If the cell on the other side has a
C                    vertex below, it makes this face. If it is above
C                    too, the first of the two cells makes it.
                     ncode=jtet1(jtetoff(it)+kface(ip))
                     if(ncode.gt.mbndry) ncode=ncode-mbndry
                     if(ncode.eq.mbndry) ncode=0
                     if(ncode.gt.0) then
                        jnbr=1+(ncode-1)/nef
                        do in=1,nelmnen(itettyp(jnbr))
                           t=field(itet1(itetoff(jnbr)+in))-value
                           if(t.lt.-epsf) use=.false.
                           if(t.gt.epsf.and.jnbr.lt.it) use=.false.
                        enddo
                     endif
                  endif
                  if(use) then
                     npoly=npoly+1
                     nfan=nfan+max(1,nside(ip)-2)
                     if(ipass.eq.2) then
                        npst(npoly)=ncut
                        ipcell(npoly)=it
C                       a cell inside out: turn the polygon around
                        do in=1,nelmnen(ityp)
                           xcell(in)=xic(itet1(itetoff(it)+in))
                           ycell(in)=yic(itet1(itetoff(it)+in))
                           zcell(in)=zic(itet1(itetoff(it)+in))
                        enddo
                        call volume_element(ityp,xcell,ycell,zcell,
     *                     volelm)
                        do j=1,nside(ip)
                           k=ks+j
                           if(volelm.lt.0.0d0) k=ks+1+nside(ip)-j
                           ica(ncut+j)=itet1(itetoff(it)+iva(k))
                           icb(ncut+j)=itet1(itetoff(it)+ivb(k))
                        enddo
                     endif
                     ncut=ncut+nside(ip)
                  endif
                  ks=ks+nside(ip)
               enddo
            endif
         enddo
         if(ipass.eq.1.and.npoly.gt.0) then
            nhash=2*ncut+1
            if(iso_too_big_lg(9.0d0*dble(ncut)+2.0d0*dble(npoly)))
     *         then
               ierr1=1
               goto 9999
            endif
            call mmgetblk('ica',isubname,ipica,ncut,1,icscode)
            call mmgetblk('icb',isubname,ipicb,ncut,1,icscode)
            call mmgetblk('icu',isubname,ipicu,ncut,1,icscode)
            call mmgetblk('npst',isubname,ipnpst,npoly+1,1,icscode)
            call mmgetblk('ipcell',isubname,ipipcell,npoly,1,icscode)
         endif
         if(npoly.eq.0) goto 100
      enddo
      npst(npoly+1)=ncut
C
C   2. Corners on the same edge of the mesh are the same.
C
      call mmgetblk('ihash',isubname,ipihash,nhash,1,icscode)
      call mmgetblk('iua',isubname,ipiua,ncut,1,icscode)
      call mmgetblk('iub',isubname,ipiub,ncut,1,icscode)
      do i=1,nhash
         ihash(i)=0
      enddo
      nu=0
      do ic=1,ncut
         i1=min(ica(ic),icb(ic))
         i2=max(ica(ic),icb(ic))
         ih=1+mod(i1*1000003+i2,nhash)
         again=.true.
         do while (again)
            iu=ihash(ih)
            if(iu.eq.0) then
               nu=nu+1
               ihash(ih)=nu
               iua(nu)=ica(ic)
               iub(nu)=icb(ic)
               iu=nu
               again=.false.
            elseif(min(iua(iu),iub(iu)).eq.i1.and.
     *             max(iua(iu),iub(iu)).eq.i2) then
               again=.false.
            else
               ih=ih+1
               if(ih.gt.nhash) ih=1
            endif
         enddo
         icu(ic)=iu
      enddo
      call mmrelblk('ihash',isubname,ipihash,icscode)
      if(iso_too_big_lg(5.0d0*dble(ncut)+2.0d0*dble(npoly)+
     *   26.0d0*dble(nu)+11.0d0*dble(nfan))) then
         ierr1=1
         goto 9999
      endif
C
C   Their places.
C
      call mmgetblk('xu',isubname,ipxu,nu,2,icscode)
      call mmgetblk('yu',isubname,ipyu,nu,2,icscode)
      call mmgetblk('zu',isubname,ipzu,nu,2,icscode)
      call mmgetblk('wu',isubname,ipwu,nu,2,icscode)
      call mmgetblk('iuv',isubname,ipiuv,nu,1,icscode)
      do iu=1,nu
         i1=iua(iu)
         i2=iub(iu)
         t=0.0d0
         if(i1.ne.i2) t=(value-field(i1))/(field(i2)-field(i1))
         wu(iu)=t
         xu(iu)=xic(i1)+t*(xic(i2)-xic(i1))
         yu(iu)=yic(i1)+t*(yic(i2)-yic(i1))
         zu(iu)=zic(i1)+t*(zic(i2)-zic(i1))
         iuv(iu)=0
      enddo
C
C   Corners at the same place are the same vertex: the first one.
C
      call mmgetblk('linkt',isubname,iplinkt,2*nu,1,icscode)
      call mmgetblk('sbox',isubname,ipsbox,12*nu,2,icscode)
      call mmgetblk('ifound',isubname,ipifound,nu,1,icscode)
      ierror=0
      if(nu.gt.1) call kdtree0(xu,yu,zu,nu,linkt,sbox,ierror)
      nv=0
      do iu=1,nu
         if(iuv(iu).eq.0) then
            nv=nv+1
            iuv(iu)=nv
            nfound=0
            if(nu.gt.1) call retrieve_within_eps(xu(iu),yu(iu),zu(iu),
     *         linkt,sbox,epsilone,nfound,ifound,ierror)
            do k=1,nfound
               i=ifound(k)
               if(iuv(i).eq.0.and.
     *            abs(xu(i)-xu(iu)).lt.epsilone.and.
     *            abs(yu(i)-yu(iu)).lt.epsilone.and.
     *            abs(zu(i)-zu(iu)).lt.epsilone) iuv(i)=nv
            enddo
         endif
      enddo
      call mmrelblk('linkt',isubname,iplinkt,icscode)
      call mmrelblk('sbox',isubname,ipsbox,icscode)
      call mmrelblk('ifound',isubname,ipifound,icscode)
C
C   3. The cells of the surface.
C
      call mmgetblk('ielv',isubname,ipielv,4*nfan,1,icscode)
      call mmgetblk('ielk',isubname,ipielk,4*nfan,1,icscode)
      call mmgetblk('ielc',isubname,ipielc,nfan,1,icscode)
      call mmgetblk('ienext',isubname,ipienext,nfan,1,icscode)
      call mmgetblk('iefirst',isubname,ipiefirst,nv,1,icscode)
      do iv=1,nv
         iefirst(iv)=0
      enddo
      ne=0
      numtris=0
      numquads=0
      do ip=1,npoly
C        the corners, without the same one twice in a row;
C        onmesh: all are vertices of the mesh
         onmesh=.true.
         m=0
         do ic=npst(ip)+1,npst(ip+1)
            iv=iuv(icu(ic))
            if(ica(ic).ne.icb(ic)) onmesh=.false.
            if(m.eq.0) then
               m=1
               ipn(1)=iv
            elseif(ipn(m).ne.iv) then
               m=m+1
               ipn(m)=iv
            endif
         enddo
         if(m.gt.1.and.ipn(1).eq.ipn(max(1,m))) m=m-1
C        4 different ones: a quad (mq=1); else m-2 triangles
         mq=0
         if(m.eq.4) then
            if(ipn(1).ne.ipn(3).and.ipn(2).ne.ipn(4)) mq=1
         endif
         mp=m-2
         if(mq.eq.1) mp=1
         do k=1,mp
            itmp(1)=ipn(1)
            itmp(2)=ipn(k+1)
            itmp(3)=ipn(k+2)
            itmp(4)=0
            if(mq.eq.1) itmp(4)=ipn(4)
            use=itmp(1).ne.itmp(2).and.itmp(2).ne.itmp(3).and.
     *          itmp(1).ne.itmp(3)
            if(use) then
               do j=1,4
                  ielv(j,ne+1)=itmp(j)
               enddo
C              A key for this cell: its vertices from the largest
C              one on, in order; a cell and one turned around are not
C              the same. But a face of the mesh is made once, also if
C              both sides have it (the field has a ridge there): its
C              key is sorted, largest first.
               if(onmesh) then
                  do i=1,3
                     do j=1,4-i
                        if(itmp(j).lt.itmp(j+1)) then
                           ks=itmp(j)
                           itmp(j)=itmp(j+1)
                           itmp(j+1)=ks
                        endif
                     enddo
                  enddo
               else
                  do while (itmp(1).lt.max(itmp(2),itmp(3),itmp(4)))
                     ks=itmp(1)
                     itmp(1)=itmp(2)
                     itmp(2)=itmp(3)
                     itmp(3)=ks
                     if(mq.eq.1) then
                        itmp(3)=itmp(4)
                        itmp(4)=ks
                     endif
                  enddo
               endif
C              already there?
               ke=iefirst(itmp(1))
               do while (ke.gt.0)
                  if(ielk(1,ke).eq.itmp(1).and.ielk(2,ke).eq.itmp(2)
     *               .and.ielk(3,ke).eq.itmp(3).and.
     *               ielk(4,ke).eq.itmp(4)) then
                     use=.false.
                     ke=0
                  else
                     ke=ienext(ke)
                  endif
               enddo
            endif
            if(use) then
               ne=ne+1
               do j=1,4
                  ielk(j,ne)=itmp(j)
               enddo
               ielc(ne)=ipcell(ip)
               ienext(ne)=iefirst(itmp(1))
               iefirst(itmp(1))=ne
               if(mq.eq.1) then
                  numquads=numquads+1
               else
                  numtris=numtris+1
               endif
            endif
         enddo
      enddo
      npointsn=nv
      ntetsn=ne
C
C   The new mesh object: triangles, quads, or both (hybrid).
C
 100  continue
      call cmo_exist(cmoout,ierror)
      if(ierror.eq.0) call cmo_release(cmoout,idelete)
      call cmo_derive(cmoout,cmoin,ierror)
      ityp=ifelmhyb
      if(ntetsn.eq.0.or.numquads.eq.0) then
         ityp=ifelmtri
      elseif(numtris.eq.0) then
         ityp=ifelmqud
      endif
      nenout=nelmnen(ityp)
      nefout=nelmnef(ityp)
      neeout=nelmnee(ityp)
C     a surface with no cells has no vertices
      if(ntetsn.eq.0) npointsn=0
      call cmo_set_info('nnodes',cmoout,npointsn,1,1,ierror)
      call cmo_set_info('nelements',cmoout,ntetsn,1,1,ierror)
      call cmo_set_info('ndimensions_topo',cmoout,2,1,1,ierror)
      call cmo_set_info('ndimensions_geom',cmoout,3,1,1,ierror)
      call cmo_set_info('nodes_per_element',cmoout,nenout,1,1,ierror)
      call cmo_set_info('faces_per_element',cmoout,nefout,1,1,ierror)
      call cmo_set_info('edges_per_element',cmoout,neeout,1,1,ierror)
      call cmo_newlen(cmoout,ierror)
C
C       If nothing is found cmoout exists but it
C       is empty, nnodes = 0, nelements = 0.
C
      if(ntetsn.eq.0) then
        ierr1 = 1
        write(logmess,'(a)')
     *     'ISOSURFACE: Nothing found for new mesh object.'
        call writloga('default',0,logmess,0,ierror)
        goto 9999
      endif
C
      call cmo_get_info('imt1',cmoout,ipimt1a,leni,icmotype,ierror)
      call cmo_get_info('itp1',cmoout,ipitp1a,leni,icmotype,ierror)
      call cmo_get_info('icr1',cmoout,ipicr1a,leni,icmotype,ierror)
      call cmo_get_info('isn1',cmoout,ipisn1a,leni,icmotype,ierror)
      call cmo_get_info('xic',cmoout,ipxica,leni,icmotype,ierror)
      call cmo_get_info('yic',cmoout,ipyica,leni,icmotype,ierror)
      call cmo_get_info('zic',cmoout,ipzica,leni,icmotype,ierror)
      call cmo_get_info('itetclr',cmoout,ipitetclra,leni,
     *			icmotype,ierror)
      call cmo_get_info('itettyp',cmoout,ipitettypa,leni,
     *			icmotype,ierror)
      call cmo_get_info('itetoff',cmoout,ipitetoffa,leni,
     *			icmotype,ierror)
      call cmo_get_info('jtetoff',cmoout,ipjtetoffa,leni,
     *			icmotype,ierror)
      call cmo_get_info('itet',cmoout,ipiteta1,leni,icmotype,
     *			ierror)
C
C   Vertices, and the two vertices of the mesh each is between, with
C   their weights, for cmo_interpolate.
C
      call mmgetblk('list',isubname,iplist,npointsn,1,icscode)
      call mmgetblk('ilist',isubname,ipilist,2*npointsn,1,icscode)
      call mmgetblk('xweight',isubname,ipxweight,2*npointsn,2,icscode)
      nlist=0
      do iu=1,nu
         if(iuv(iu).gt.nlist) then
            nlist=iuv(iu)
            list(nlist)=nlist
            ilist(1,nlist)=iua(iu)
            ilist(2,nlist)=iub(iu)
            xweight(1,nlist)=1.0d0-wu(iu)
            xweight(2,nlist)=wu(iu)
            xica(nlist)=xu(iu)
            yica(nlist)=yu(iu)
            zica(nlist)=zu(iu)
            imt1a(nlist)=0
            itp1a(nlist)=max(itp1(iua(iu)),itp1(iub(iu)))
            icr1a(nlist)=0
            isn1a(nlist)=0
         endif
      enddo
C
      ks=0
      ke=0
      do i=1,ntetsn
         itettypa(i)=ifelmtri
         if(ielv(4,i).gt.0) itettypa(i)=ifelmqud
         itetclra(i)=itetclr(ielc(i))
         itetoffa(i)=ks
         jtetoffa(i)=ke
         do j=1,nelmnen(itettypa(i))
            iteta1(ks+j)=ielv(j,i)
         enddo
         ks=ks+nelmnen(itettypa(i))
         ke=ke+nefout
      enddo
C
C   Figure out the new jtet array.
C
      call geniee_cmo(cmoout)
 
C  Use cmo_interpolate to fill output cmo
      call cmo_interpolate(cmoout,cmoin,'nnodes',nlist,nvalue,
     x     list,ilist,xweight,ierror)
      if(ierror.ne.0) call x3d_error(isubname,'cmo_interpolate')
C
C
C     ...............................................................
C     SET THE EXTERNAL BOUNDARY NODE TYPE BASED ON BOUNDARY FACES.
C
C
      call cmo_get_info('nnodes',cmoout,npointsn,length,icmotype,ier)
      call cmo_get_info('nelements',cmoout,ntetsn,length,icmotype,ier)
      call cmo_get_info('mbndry',cmoout,mbndry,length,icmotype,ier)
      call cmo_get_info('itp1',cmoout,ipitp1a,ilen,ityp,ier)
      call cmo_get_info('icr1',cmoout,ipicr1a,ilen,ityp,ier)
      call cmo_get_info('itetclr',cmoout,ipitetclra,ilen,ityp,ier)
      call cmo_get_info('itettyp',cmoout,ipitettypa,ilen,ityp,ier)
      call cmo_get_info('itetoff',cmoout,ipitetoffa,ilen,ityp,ier)
      call cmo_get_info('jtetoff',cmoout,ipjtetoffa,ilen,ityp,ier)
      call cmo_get_info('itet',cmoout,ipiteta1,ilen,ityp,ier)
      call cmo_get_info('jtet',cmoout,ipjteta1,ilen,ityp,ier)
C
      length=npointsn
      call mmgetblk('idone',isubname,ipidone,length,2,icscode)
C
      do i=1,npointsn
         idone(i)=0
         itp1a(i)=0
      enddo
C
      do it=1,ntetsn
         do i=1,nelmnef(itettypa(it))
            if (jteta1(jtetoffa(it)+i).ge.mbndry) then
               do j=1,ielmface0(i,itettypa(it))
                  node1 = iteta1(itetoffa(it)+
     *                           ielmface1(j,i,itettypa(it)))
                  itp1a(node1)=ifitprfl
               enddo
            endif
         enddo
      enddo
C
      do it=1,ntetsn
         do i=1,nelmnef(itettypa(it))
            if (jteta1(jtetoffa(it)+i).gt.0.and.
     *          jteta1(jtetoffa(it)+i).lt.mbndry) then
               jt=1+(jteta1(jtetoffa(it)+i)-1)/nefout
               jf=jteta1(jtetoffa(it)+i)-nefout*(it-1)
               if(itetclra(it).ne.itetclra(jt)) then
                  do j=1,ielmface0(i,itettypa(it))
                     node1=iteta1(itetoffa(it)+
     *                            ielmface1(j,i,itettypa(it)))
                     if(idone(node1).eq.0) then
                        idone(node1)=1
                        if(itp1a(node1).eq.ifitprfl) then
                           itp1a(node1)=ifitpinb
                        else
                           itp1a(node1)=ifitpini
                        endif
                     endif
                  enddo
               endif
            endif
         enddo
      enddo
C
      do i=1,npointsn
         if(itp1a(i).eq.ifitpint.or.itp1a(i).eq.ifitpini) icr1a(i)=0
      enddo
C
C
C     ******************************************************************
C     Set the mbndry flag at interface faces.
C
      do it=1,ntetsn
         index=nelmnef(itettypa(it))*(it-1)
         do i=1,nelmnef(itettypa(it))
            index=jtetoffa(it)+i
            if(jteta1(index).gt.0.and.jteta1(index).lt.mbndry) then
               jt=1+(jteta1(index)-1)/nefout
               jf=jteta1(index)-nefout*(jt-1)
               if(itetclra(it).ne.itetclra(jt)) then
                  jteta1(index)=mbndry+nefout*(jt-1)+jf
                  jteta1(jtetoffa(jt)+jf)=nefout*(it-1)+i+mbndry
               endif
            endif
         enddo
      enddo
C
C
      call cmo_get_info('nnodes',cmoout,npointsn,length,icmotype,ier)
      call cmo_get_info('nelements',cmoout,ntetsn,length,icmotype,ier)
      call cmo_get_info('itp1',cmoout,ipitp1a,ilen,ityp,ier)
C
C     ******************************************************************
C     SET UP AN ARRARY THAT IDENTIFIES THE INTERFACE NODES.
C          INT1 = 1  -> Interface Node.
C          INT1 = 0  -> Interior Node.
C
      length=npointsn
      call mmgetblk('int1a',isubname,ipint1a,length,2,icscode)
      call unpacktp('intrface','set',npointsn,ipitp1a,ipint1a,ierrdum)
      if(ierrdum.ne.0) call x3d_error(isubname,'unpacktp')
C
      icount=0
      do i1=1,npointsn
         if(int1a(i1).eq.1) icount=icount+1
      enddo
      if(icount.gt.0) then
         call dotaskx3d('settets/parents ; finish',ierror)
         call cmo_get_info('nnodes',cmoout,npointsn,length,icmotype,ier)
         call cmo_get_info('nelements',cmoout,
     *                     ntetsn,length,icmotype,ier)
      endif
C
      goto 9999
 9999 continue
C
      call mmrelprt(isubname,icscode)
C
      return
      end

      subroutine iso_cell_lg(ityp,fv,value,npoly,nside,kface,iva,ivb)
C
C#######################################################################
C
C     PURPOSE -
C
C        Cuts one cell (tet, pyramid, prism or hex) with the surface
C        field = value. Used by isosurface, so by extract / isosurf and
C        extract / plane.
C
C     HOW IT WORKS -
C
C        A vertex is "above" if its field value is at least value. An
C        edge with one end above and one below is cut once. On every
C        face of the cell the cuts are joined two by two by a line
C        across the face; followed from face to face these lines close
C        into polygons. The same rule is used on every face, from the
C        values of that face alone, so the two cells that share a face
C        get the same lines on it and the surface has no holes.
C
C        A face with 4 cuts (its vertices are above, below, above,
C        below) can be joined in two ways: the mean of its 4 values
C        says if the middle of the face is above.
C
C        If no vertex is below, a face whose vertices are all at value
C        is returned too: the surface touches the cell there. The caller
C        decides if it is used.
C
C     INPUT -
C        ityp        type of the cell (ifelmtet ...)
C        fv          field at its vertices; a value close to value must
C                    have been set to value
C        value       the value of the surface
C     OUTPUT -
C        npoly       number of polygons
C        nside       corners of each polygon
C        kface       0, or the face of the cell this polygon is
C        iva, ivb    for each corner, all polygons one after another, the
C                    two vertices of the cell it is between, the lower
C                    and the upper one; the same vertex twice if the
C                    surface goes through it
C        Seen from above (higher values) the corners go around
C        counterclockwise. A polygon with more than 4 corners will be
C        cut into triangles from its first corner: iso_first_lg
C        chooses which corner that is.
C
C#######################################################################
C
      implicit none
      include "local_element.h"
C
      integer ityp,npoly,nside(*),kface(*),iva(*),ivb(*)
      real*8 fv(*),value
C
C     next(i,j): the edge from vertex i to vertex j is cut, and the
C     line that ends there goes on to the cut on the edge
C     nexta, nextb (stored from below to above)
      integer nexta(maxnen,maxnen),nextb(maxnen,maxnen)
      integer i,j,k,m,n,nf,nchange,ncorner,na,nb,i1,j1,ia,ib
      integer ka(4),kb(4)
      logical up(maxnen),upmid,entering(4),anybelow,anyabove,touch
      real*8 fmid
C
      npoly=0
      n=nelmnen(ityp)
      anybelow=.false.
      anyabove=.false.
      do i=1,n
         up(i)=fv(i).ge.value
         if(.not.up(i)) anybelow=.true.
         if(fv(i).gt.value) anyabove=.true.
      enddo
      ncorner=0
C
C     Nothing below: only faces the surface touches. (All vertices at
C     value: a flat piece of the field, no surface.)
      if(.not.anybelow) then
         if(.not.anyabove) return
         do k=1,nelmnef(ityp)
            nf=ielmface0(k,ityp)
            touch=.true.
            do j=1,nf
               if(fv(ielmface1(j,k,ityp)).ne.value) touch=.false.
            enddo
            if(touch) then
               npoly=npoly+1
               nside(npoly)=nf
               kface(npoly)=k
C              the face goes around seen from outside the cell, which
C              is below: turn it around
               do j=nf,1,-1
                  ncorner=ncorner+1
                  iva(ncorner)=ielmface1(j,k,ityp)
                  ivb(ncorner)=iva(ncorner)
               enddo
            endif
         enddo
         return
      endif
C
      do i=1,n
         do j=1,n
            nexta(i,j)=0
         enddo
      enddo
C
C     The lines on each face. Going around the face, cuts where the
C     walk enters the part above and where it leaves it take turns.
      do k=1,nelmnef(ityp)
         nf=ielmface0(k,ityp)
         nchange=0
         fmid=0.0d0
         do j=1,nf
            i1=ielmface1(j,k,ityp)
            j1=ielmface1(1+mod(j,nf),k,ityp)
            fmid=fmid+fv(i1)/dble(nf)
            if(up(i1).neqv.up(j1)) then
               nchange=nchange+1
               entering(nchange)=up(j1)
               if(up(j1)) then
                  ka(nchange)=i1
                  kb(nchange)=j1
               else
                  ka(nchange)=j1
                  kb(nchange)=i1
               endif
            endif
         enddo
         upmid=fmid.ge.value
         do m=1,nchange
            if(.not.entering(m)) then
C              the line starts where the walk leaves and ends where it
C              entered: around the corner above; or, with 4 cuts and
C              the middle above, at the next one: around the corner
C              below
               j=m-1
               if(j.eq.0) j=nchange
               if(nchange.eq.4.and.upmid) j=1+mod(m,nchange)
               nexta(ka(m),kb(m))=ka(j)
               nextb(ka(m),kb(m))=kb(j)
            endif
         enddo
      enddo
C
C     Follow the lines until they close.
      do i=1,n
         do j=1,n
            if(nexta(i,j).gt.0) then
               npoly=npoly+1
               kface(npoly)=0
               nside(npoly)=0
               na=i
               nb=j
               do while (nexta(na,nb).gt.0)
                  nside(npoly)=nside(npoly)+1
                  ncorner=ncorner+1
                  iva(ncorner)=na
                  ivb(ncorner)=nb
                  if(fv(nb).eq.value) iva(ncorner)=nb
                  ia=nexta(na,nb)
                  ib=nextb(na,nb)
                  nexta(na,nb)=0
                  na=ia
                  nb=ib
               enddo
               m=ncorner-nside(npoly)
               if(nside(npoly).gt.4) call iso_first_lg(ityp,
     *            nside(npoly),iva(m+1),ivb(m+1))
            endif
         enddo
      enddo
      return
      end
C
C#######################################################################
C
      subroutine iso_first_lg(ityp,n,iva,ivb)
C
C     Turns the corners of a polygon around so that the lines from the
C     first corner to the others, which cut it into triangles, do not
C     lie in a face of the cell if that can be avoided: the cell on the
C     other side could have the same line, and the two surfaces would
C     touch there. (Only a rough field makes such polygons.)
C
C     ityp      type of the cell
C     n         number of corners (at most 12)
C     iva, ivb  the vertices of the cell each corner is between;
C               changed: the same corners, another one first
C
      implicit none
      include "local_element.h"
      integer ityp,n,iva(n),ivb(n)
      integer ja(12),jb(12),i,j,k,l,nbad,nbest,ibest
      logical inface,oni,onj
C
C     oni: corner i is on face k (both its vertices are)
      nbest=n+1
      ibest=1
      do i=1,n
         nbad=0
         do l=2,n-2
            j=1+mod(i+l-1,n)
            inface=.false.
            do k=1,nelmnef(ityp)
               call iso_onface_lg(ityp,k,iva(i),ivb(i),oni)
               call iso_onface_lg(ityp,k,iva(j),ivb(j),onj)
               if(oni.and.onj) inface=.true.
            enddo
            if(inface) nbad=nbad+1
         enddo
         if(nbad.lt.nbest) then
            nbest=nbad
            ibest=i
         endif
      enddo
      do i=1,n
         ja(i)=iva(1+mod(ibest+i-2,n))
         jb(i)=ivb(1+mod(ibest+i-2,n))
      enddo
      do i=1,n
         iva(i)=ja(i)
         ivb(i)=jb(i)
      enddo
      return
      end
C
      subroutine iso_onface_lg(ityp,k,i1,i2,on)
C
C     on = true if vertices i1 and i2 of a cell of type ityp are both
C     vertices of its face k.
C
      implicit none
      include "local_element.h"
      integer ityp,k,i1,i2,j
      logical on,on1,on2
      on1=.false.
      on2=.false.
      do j=1,ielmface0(k,ityp)
         if(ielmface1(j,k,ityp).eq.i1) on1=.true.
         if(ielmface1(j,k,ityp).eq.i2) on2=.true.
      enddo
      on=on1.and.on2
      return
      end
C
C#######################################################################
C
      logical function iso_too_big_lg(words)
C
C     True, with an ERROR, if the temporary arrays of isosurface, words
C     numbers of 8 bytes in all, would need more than MAXGB.
C
      implicit none
      real*8 words,gb,maxgb
      parameter (maxgb=4.0d0)
      integer ierr
      character*132 logmess
      gb=8.0d0*words/1.0d9
      iso_too_big_lg = gb.gt.maxgb
      if(iso_too_big_lg) then
         write(logmess,'(a,f10.1,a)')
     *      'ERROR extract: the surface needs',gb,
     *      ' GB of temporary memory;'
         call writloga('default',0,logmess,0,ierr)
         write(logmess,'(a,f4.1,a)') '  the limit is',maxgb,
     *      ' GB (a field that goes up and down in every cell?)'
         call writloga('default',0,logmess,0,ierr)
      endif
      return
      end
