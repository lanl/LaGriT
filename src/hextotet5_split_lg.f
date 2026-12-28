      subroutine hextotet5_split_lg(numhex,nefhex,mbndry,ihextyp,
     *   ihexoff,jhexoff,ihexnn,jhexnn,x,y,z,tol,isplit,nbad)
C
C#######################################################################
C
C     PURPOSE -
C
C        hextotet / 5: chooses how each hex is cut into 5 tets, so that
C        the tets of neighboring hexes match across the face they share.
C
C        There are two ways to cut a hex (table ihex5tet in
C        hextotet_hybrid.f). Each has one tet in the middle, on every
C        other vertex of the hex, and one at each of the 4 others:
C           split 1: middle tet on vertices 2 4 5 7 of the hex
C           split 2: middle tet on vertices 1 3 6 8
C        Every face of the hex is cut along the diagonal between its
C        two vertices of the middle tet. So the tets of two neighbors
C        match when both have their middle tet on the same two
C        vertices of the shared face.
C
C     HOW IT WORKS -
C
C        Start at hex 1 with split 1. Each neighbor of a hex that has
C        its split takes the one that matches across their face; then
C        it is the neighbors' turn (list iqueue). Every hex is visited
C        once. A hex that is not reached (the mesh is in separate
C        pieces) starts again with split 1.
C
C        In a mesh whose hexes all number their vertices the same way
C        (createpts / brick) neighbors get opposite splits. In others
C        that rule does not hold, and is not used.
C
C        No choice fits everywhere if an odd number of hexes makes a
C        closed ring around a hole. nbad counts the faces that do not
C        match.
C
C        With tol > 0 (keyword rmvolume) the vertices closer than tol
C        will be merged later. Faces on the outside of the mesh whose
C        4 vertices are that close to those of another one are treated
C        as shared. They are found with a k-D tree of the centers of
C        the outside faces.
C
C     INPUT -
C        numhex     number of hexes
C        nefhex     faces per element of the hex mesh object (jtet)
C        mbndry     the mesh object's mbndry (jtet)
C        ihextyp, ihexoff, jhexoff, ihexnn, jhexnn
C                   itettyp, itetoff, jtetoff, itet, jtet of the hexes
C        x, y, z    coordinates of the vertices
C        tol        distance at which vertices will be merged;
C                   0 or less: they will not be
C     OUTPUT -
C        isplit     1 or 2 for each hex
C        nbad       number of shared faces where the tets do not match
C
C     Temporary arrays (mmgetblk) are released at the end.
C
C#######################################################################
C
      implicit none
      include "local_element.h"
C
      integer numhex,nefhex,mbndry,nbad
      integer ihextyp(*),ihexoff(*),jhexoff(*),ihexnn(*),jhexnn(*),
     *        isplit(*)
      real*8 x(*),y(*),z(*),tol
C
C     iqueue: hexes that have their split, in the order they got it
C     mate:   for face i of hex ih, at jhexoff(ih)+i, the outside face
C             on the same place, numbered as in jtet; 0 if none
      pointer (ipiqueue, iqueue)
      integer iqueue(*)
      pointer (ipmate, mate)
      integer mate(*)
C
      character*32 isubname
      integer ics,ierr,length,ih,jh,i,jf,iseed,ifirst,ilast,iwant,ncode
      logical domate
      integer hex5_match
C
      isubname='hextotet5_split_lg'
      nbad=0
      if(numhex.le.0) return
      call mmgetblk('iqueue',isubname,ipiqueue,numhex,1,ics)
      do ih=1,numhex
         isplit(ih)=0
      enddo
C
C     Outside faces that will become shared.
      domate = tol.gt.0.0d0
      if(domate) then
         length=nefhex*numhex
         call mmgetblk('mate',isubname,ipmate,length,1,ics)
         call hextotet5_mates(numhex,nefhex,mbndry,ihextyp,ihexoff,
     *      jhexoff,ihexnn,jhexnn,x,y,z,tol,mate)
      endif
C
C     Piece by piece: iseed is the first hex of a piece.
      do iseed=1,numhex
         if(isplit(iseed).eq.0) then
            isplit(iseed)=1
            iqueue(1)=iseed
            ifirst=1
            ilast=1
            do while (ifirst.le.ilast)
               ih=iqueue(ifirst)
               ifirst=ifirst+1
               do i=1,nelmnef(ihextyp(ih))
C                 The neighbor jh across face i, and its face jf
                  ncode=jhexnn(jhexoff(ih)+i)
                  if(ncode.gt.mbndry) ncode=ncode-mbndry
                  if(ncode.eq.mbndry) ncode=0
                  if(ncode.le.0 .and. domate) ncode=mate(jhexoff(ih)+i)
                  if(ncode.gt.0) then
                     jh=1+(ncode-1)/nefhex
                     jf=ncode-nefhex*(jh-1)
                     if(jh.le.numhex .and. jh.ne.ih) then
                        iwant=hex5_match(ih,i,isplit(ih),jh,jf,
     *                     ihextyp,ihexoff,ihexnn,x,y,z)
                        if(isplit(jh).eq.0) then
                           isplit(jh)=iwant
                           ilast=ilast+1
                           iqueue(ilast)=jh
                        elseif(isplit(jh).ne.iwant .and. ih.lt.jh) then
C                          (ih < jh: count a face once)
                           nbad=nbad+1
                        endif
                     endif
                  endif
               enddo
            enddo
         endif
      enddo
C
      call mmrelprt(isubname,ierr)
      return
      end
C
C#######################################################################
C
      integer function hex5_match(ih,i,ksplit,jh,jf,ihextyp,ihexoff,
     *   ihexnn,x,y,z)
C
C     The split of hex jh that matches hex ih, which has split ksplit,
C     across the face they share: face i of ih, face jf of jh.
C
C     One vertex of the middle tet of ih on the face is looked for
C     among the vertices of jh's face; the split of jh that has its
C     middle tet there is the answer. It is found by its number; or by
C     its place, if the two hexes have vertices of their own there (not
C     merged, or parent and child points). A vertex that stands more
C     than once in jh's face (a hex with an edge of length zero) says
C     nothing: then the other vertex is tried, and last the opposite
C     split is taken.
C
      implicit none
      include "local_element.h"
      integer ih,i,ksplit,jh,jf
      integer ihextyp(*),ihexoff(*),ihexnn(*)
      real*8 x(*),y(*),z(*)
      integer j,k,kv,kbest,n,iv,jv
      real*8 d,dbest
C
C     middle(k): the split whose middle tet is on vertex k of the hex
      integer middle(8)
      data middle / 2,1,2,1,1,2,1,2 /
C
      hex5_match=3-ksplit
      do j=1,4
         kv=ielmface1(j,i,ihextyp(ih))
         if(middle(kv).eq.ksplit) then
            iv=ihexnn(ihexoff(ih)+kv)
            n=0
            kbest=0
            do k=1,4
               jv=ihexnn(ihexoff(jh)+ielmface1(k,jf,ihextyp(jh)))
               if(jv.eq.iv) then
                  n=n+1
                  kbest=k
               endif
            enddo
            if(n.eq.0) then
               do k=1,4
                  jv=ihexnn(ihexoff(jh)+ielmface1(k,jf,ihextyp(jh)))
                  d=(x(jv)-x(iv))**2+(y(jv)-y(iv))**2+(z(jv)-z(iv))**2
                  if(kbest.eq.0 .or. d.lt.dbest) then
                     dbest=d
                     kbest=k
                  endif
               enddo
               n=1
            endif
            if(n.eq.1) then
               hex5_match=middle(ielmface1(kbest,jf,ihextyp(jh)))
               return
            endif
         endif
      enddo
      return
      end
C
C#######################################################################
C
      subroutine hextotet5_mates(numhex,nefhex,mbndry,ihextyp,ihexoff,
     *   jhexoff,ihexnn,jhexnn,x,y,z,tol,mate)
C
C     Finds the outside faces that lie on one another: each of the 4
C     vertices of one is within tol of a vertex of the other. mate gets
C     the other face for both (see hextotet5_split_lg), 0 for all else.
C
C     The centers of such faces are within tol too, so only the faces
C     that kdtree0 and retrieve_within_eps give near a center are
C     compared.
C
      implicit none
      include "local_element.h"
      integer numhex,nefhex,mbndry
      integer ihextyp(*),ihexoff(*),jhexoff(*),ihexnn(*),jhexnn(*),
     *        mate(*)
      real*8 x(*),y(*),z(*),tol
C
C     the outside faces: number as in jtet, and center
      pointer (ipiface, iface)
      integer iface(*)
      pointer (ipxf, xf)
      pointer (ipyf, yf)
      pointer (ipzf, zf)
      real*8 xf(*),yf(*),zf(*)
C     the k-D tree, and the faces it finds
      pointer (iplinkt, linkt)
      integer linkt(*)
      pointer (ipsbox, sbox)
      real*8 sbox(*)
      pointer (ipifound, ifound)
      integer ifound(*)
C
      character*32 isubname
      integer ics,ierr,length,nout,nfound,ih,jh,i,jf,j,k,m,n,iv,jv
      integer ncode
      real*8 d
      logical near,same
C
      isubname='hextotet5_mates'
C
C     Count the outside faces, then list them.
      nout=0
      do ih=1,numhex
         do i=1,nelmnef(ihextyp(ih))
            mate(jhexoff(ih)+i)=0
            ncode=jhexnn(jhexoff(ih)+i)
            if(ncode.le.0.or.ncode.eq.mbndry) nout=nout+1
         enddo
      enddo
      if(nout.lt.2) return
      call mmgetblk('iface',isubname,ipiface,nout,1,ics)
      call mmgetblk('xf',isubname,ipxf,nout,2,ics)
      call mmgetblk('yf',isubname,ipyf,nout,2,ics)
      call mmgetblk('zf',isubname,ipzf,nout,2,ics)
      n=0
      do ih=1,numhex
         do i=1,nelmnef(ihextyp(ih))
            ncode=jhexnn(jhexoff(ih)+i)
            if(ncode.le.0.or.ncode.eq.mbndry) then
               n=n+1
               iface(n)=nefhex*(ih-1)+i
               xf(n)=0.0d0
               yf(n)=0.0d0
               zf(n)=0.0d0
               do j=1,4
                  iv=ihexnn(ihexoff(ih)+ielmface1(j,i,ihextyp(ih)))
                  xf(n)=xf(n)+0.25d0*x(iv)
                  yf(n)=yf(n)+0.25d0*y(iv)
                  zf(n)=zf(n)+0.25d0*z(iv)
               enddo
            endif
         enddo
      enddo
C
      length=2*nout
      call mmgetblk('linkt',isubname,iplinkt,length,1,ics)
      length=12*nout
      call mmgetblk('sbox',isubname,ipsbox,length,2,ics)
      call mmgetblk('ifound',isubname,ipifound,nout,1,ics)
      ierr=0
      call kdtree0(xf,yf,zf,nout,linkt,sbox,ierr)
C
C     Each face without a mate, against the ones near it.
      do n=1,nout
         ih=1+(iface(n)-1)/nefhex
         i=iface(n)-nefhex*(ih-1)
         if(mate(jhexoff(ih)+i).eq.0) then
            call retrieve_within_eps(xf(n),yf(n),zf(n),linkt,sbox,
     *         1.001d0*tol,nfound,ifound,ierr)
            do m=1,nfound
               jh=1+(iface(ifound(m))-1)/nefhex
               jf=iface(ifound(m))-nefhex*(jh-1)
               same = jh.ne.ih .and. mate(jhexoff(jh)+jf).eq.0 .and.
     *                mate(jhexoff(ih)+i).eq.0
C              every vertex of face i near one of face jf?
               do j=1,4
                  if(same) then
                     iv=ihexnn(ihexoff(ih)+ielmface1(j,i,ihextyp(ih)))
                     near=.false.
                     do k=1,4
                        jv=ihexnn(ihexoff(jh)+
     *                            ielmface1(k,jf,ihextyp(jh)))
                        d=(x(jv)-x(iv))**2+(y(jv)-y(iv))**2+
     *                    (z(jv)-z(iv))**2
                        if(sqrt(d).le.tol) near=.true.
                     enddo
                     same=near
                  endif
               enddo
               if(same) then
                  mate(jhexoff(ih)+i)=iface(ifound(m))
                  mate(jhexoff(jh)+jf)=iface(n)
               endif
            enddo
         endif
      enddo
C
      call mmrelprt(isubname,ierr)
      return
      end
