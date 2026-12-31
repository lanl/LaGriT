      subroutine delaunay2d_lg(ntetmx,ntets)
C
C#######################################################################
C
C     PURPOSE -
C
C       Add points in lstptl to existing mesh using the point insertion
C       algorithm.
C
C     INPUT ARGUMENTS -
C
C        ntetmx  estimate of max number of tetrahedra
C
C     OUTPUT ARGUMENTS _
C
C
C     CHANGE HISTORY -
C
C        $Log: delaunay2d_lg.f,v $
C        Revision 2.00  2007/11/05 19:45:51  spchu
C        Import to CVS
C
CPVCS    
CPVCS       Rev 1.10   02 Apr 2004 13:36:28   gable
CPVCS    Get rid of loop which zeros out the ioff array.
CPVCS    
CPVCS       Rev 1.9   11 Apr 2001 16:42:50   dcg
CPVCS    use itemp1 and integer ismax
CPVCS
CPVCS       Rev 1.8   10 Jan 2001 14:31:44   dcg
CPVCS    remove duplicate and unused declarations
CPVCS
CPVCS       Rev 1.7   07 Dec 2000 13:39:20   dcg
CPVCS    correct error in not setting nnodes after adding nodes to
CPVCS    fix small elements
CPVCS    change tests for 'inside' for 2d connect
CPVCS
CPVCS       Rev 1.6   28 Nov 2000 15:10:24   dcg
CPVCS     clear mark_path if error exit
CPVCS
CPVCS       Rev 1.5   26 Oct 2000 11:35:20   dcg
CPVCS    change test for 'inside of circumsphere'
CPVCS
CPVCS       Rev 1.4   05 May 2000 15:10:36   dcg
CPVCS    refresh mbndry value after cmo_newlen
CPVCS
CPVCS       Rev 1.3   Thu Oct 07 16:51:22 1999   dcg
CPVCS    replace expensive inner loop with more efficient one.
CPVCS
CPVCS       Rev 1.2   Mon Aug 30 15:14:34 1999   dcg
CPVCS    remove calls to ssort routines replace with hpsort
CPVCS
CPVCS       Rev 1.1   Thu Apr 29 11:38:14 1999   dcg
CPVCS    fix incircle test
CPVCS
CPVCS       Rev 1.0   Fri Mar 19 13:14:44 1999   dcg
CPVCS    Initial revision.
 
      implicit none
 
C
 
      real*8 alargenumber,asmallnumber,atolerance
      parameter (alargenumber=1.d+30, asmallnumber=1.d-10)
      parameter (atolerance=1.d+8)

      include 'chydro.h'
      include 'cmerge.h'
      include 'search.h'
      include 'consts.h'
C
C#######################################################################
C
 
      integer   ismaxi, ismin
      integer icharlnf

      integer lpath,itetuse,idx,ivertex,mpnt,markmin,
     *  nit,itetest,itetmin,npath,nstack,ntemp,lentemp,itemp11,
     *  icscode,itetnoo,nblocks,itethih,itetlow,jj,jk,iposo,ii,
     *  it,nlstmov,ip1,ip2,ip3,iface,imove,
     *  minp,maxp,next,last,
     *  leni,icmotype,ierror,ilstpt,i1,jtetlcl,n,ierr

      integer  itetdata(2,3)

      real*8 cvmgm, cvmgt, cvmgz
      real*8 rtestmin,vololdt,d,ssum,volnewt,epsilonv,epsilona,
     * xn,xx,yn,yx,zn,zx
C
C#######################################################################
      pointer (iplstptl,lstptl(*))
      pointer (iplstold,lstold(*)    )
      pointer (ipitetol,itetold(3,*) )
      pointer (ipitetol,itetold1(*)  )
      pointer (ipjtetol,jtetold(3,*) )
      pointer (ipjtetol,jtetold1(*)  )
      pointer (ipifacol,ifacold(*)   )
      pointer (ipifacne,ifacnew(*)   )
      pointer (ipifacou,ifacout(*)   )
      pointer (ipvolold,volold(*)    )
      pointer (iplstmov,lstmov(*)    )
C        *** POINTERS RELATED TO OLD TETRAHEDRA IN INSERTION POLYHEDRON.
      pointer (ipitetne,itetnew(3,*) )
      pointer (ipitetne,itetnew1(*)  )
      pointer (ipjtetne,jtetnew(3,*) )
      pointer (ipjtetne,jtetnew1(*)  )
      pointer (ipvolnew,volnew(*)    )
      pointer (ipxvorne,xvornew(*)   )
      pointer (ipyvorne,yvornew(*)   )
      pointer (ipzvorne,zvornew(*)   )
c pointers for linked list
      pointer (ipioff,ioff)
      pointer (ipifacelst,ifacelst)
      integer ioff(*), ifacelst(6,*)
 
C        *** POINTERS RELATED TO NEW TETRAHEDRA IN INSERTION POLYHEDRON.
 
      pointer (iprtest,rtest(*)     )
      pointer (ipmark_path,mark_path(*) )
      pointer (ipipath,ipath(*) )
      integer ipath,mark_path,lstptl,lstold,itetold,itetold1,jtetold,
     *  jtetold1,ifacold,ifacnew,ifacout,lstmov,itetnew,itetnew1,
     *  jtetnew, jtetnew1,i,j,npoints,ntets,ntetmx,ntetsm,leno,iranidx,
     *  mbndry,nfailc
      real*8 volold,volnew,xvornew,yvornew,zvornew,rtest,
     *  test1
C     iplane: the plane of the points, for the exact in-circle test
C     (lg_incircle2d): 3 = xy, 2 = xz, 1 = yz; 0 = a tilted plane,
C     where the old test with tolerances is used. isgn: its answer.
      integer iplane,isgn,isgnold,igood
      integer iold_order,nclear,lenfl,lenvol,lenxic,lenioff
      real*8 rr2
C        *** POINTERS RELATED TO WALKING ALGORITHM
C

      pointer (ipitet,itet),(ipjtet,jtet)
      pointer (ipitet,itet1),(ipjtet,jtet1)
      integer itet(3,*),jtet(3,*),itet1(*),jtet1(*)
      pointer (ipitp1,itp1)
      integer itp1(*)

      pointer (ipxic,xic),(ipyic,yic),(ipzic,zic)
      real*8 xic(*),yic(*),zic(*)
      data itetdata/2,3, 3,1, 1,2/

      character*32 isubname,cmo
      character*132 logmess
C
C#######################################################################
C
C     MACROS.
C
 
C#######################################################################
C     Access the mesh object.
C
C     ntetmx and ntets are passed in as arguments
C     nls... variables are defined in search.h
 
      isubname='delaunay2d'
C
      call cmo_get_name(cmo,ierror)
      if (ierror.ne.0) then
         write(logmess,'(a,a,a)')'Error: ',
     *   isubname(1:icharlnf(isubname)),
     *   '     > can not get cmo name.'
         call writloga('default',0,logmess,1,icscode)
         ierror = 1
         goto 9999
      endif


C     Do some error checking
C     exit here instead of seg fault during remainder of code

      if (ntetmx.le.0) then
         write(logmess,'(a,a)')'ERROR: ',
     *   isubname(1:icharlnf(isubname))
         call writloga('default',0,logmess,0,icscode)

        write(logmess,'(a,i10)') 
     *  '     > invalid number for element estimate: ',ntetmx
        call writloga('default',0,logmess,0,icscode)
        ierror = 1
        go to 9999
      endif

      if (ntets.le.0) then
        write(logmess,'(a,a)')'ERROR: ',
     *  isubname(1:icharlnf(isubname))
        call writloga('default',0,logmess,0,icscode)

        write(logmess,'(a,i10)')
     *  '     > invalid number of elements for insertion: ',ntets
        call writloga('default',0,logmess,0,icscode)
        ierror = 1
        go to 9999
      endif

      call cmo_get_info('nnodes',cmo,npoints,leni,icmotype,ierror)

      if (ierror.ne.0) then
        write(logmess,'(a,a)')'ERROR: ',
     *  isubname(1:icharlnf(isubname))
        call writloga('default',0,logmess,0,icscode)

        write(logmess,'(a,a)') 
     * '     > can not get node info from cmo: ',
     *  cmo(1:icharlnf(cmo))
        call writloga('default',0,logmess,0,icscode)
        go to 9999
      endif

      if (npoints.le.0) then
        write(logmess,'(a,a)')'ERROR: ',
     *  isubname(1:icharlnf(isubname))
        call writloga('default',0,logmess,0,icscode)

        write(logmess,'(a,i10)')
     *  '     > invalid number of nodes for mesh: ',npoints
        call writloga('default',0,logmess,0,icscode)
        ierror = 1
        go to 9999
      endif

      if (npoints.eq.1) then
        write(logmess,'(a,a)')'WARNING: ',
     *  isubname(1:icharlnf(isubname))
        call writloga('default',0,logmess,0,icscode)

        write(logmess,'(a)')
     *  '     > only 1 node in mesh'
        call writloga('default',0,logmess,0,icscode)
        ierror = 1
        go to 9999
      endif


      call cmo_get_info('nelements',cmo,ntetsm,leni,icmotype,ierror)
      call cmo_get_info('mbndry',cmo,mbndry,leni,icmotype,ierror)
      call cmo_get_info('itp1',cmo,ipitp1,leni,icmotype,ierror)
      call cmo_get_info('xic',cmo,ipxic,leni,icmotype,ierror)
      call cmo_get_info('yic',cmo,ipyic,leni,icmotype,ierror)
      call cmo_get_info('zic',cmo,ipzic,leni,icmotype,ierror)
      call cmo_get_info('itet',cmo,ipitet,leni,icmotype,ierror)
      call cmo_get_info('jtet',cmo,ipjtet,leni,icmotype,ierror)
      call getsize(xn,xx,yn,yx,zn,zx,epsilona,epsilonv)
      if (boxsizez.eq.0.0d0) then
         iplane=3
      elseif (boxsizey.eq.0.0d0) then
         iplane=2
      elseif (boxsizex.eq.0.0d0) then
         iplane=1
      else
         iplane=0
      endif
C
C    Some temporary memory for walking algorithm
C    ******************************************************************

      call mmgetblk('rtest',isubname,iprtest,ntetmx,2,icscode)
      if (icscode.ne.0) call x3d_warn(isubname,'mmgetblk rtest') 
      call mmgetblk('ipath',isubname,ipipath,ntetmx,1,icscode)
      if (icscode.ne.0) call x3d_warn(isubname,'mmgetblk ipath')
      call mmgetblk('mark_path',isubname,ipmark_path,ntetmx,1,icscode)
      if (icscode.ne.0) call x3d_warn(isubname,'mmgetblk mark_path')
C
C     GET MEMORY RELATED TO OLD TETRAHEDRA IN A POLYHEDRON.
C
      lenold=lenblk
      call mmgetblk('lstold',isubname,iplstold,lenold,1,icscode)
      if (icscode.ne.0) call x3d_warn(isubname,'mmgetblk lstold') 
      call mmgetblk('itetold',isubname,ipitetol,3*lenold,1,icscode)
      if (icscode.ne.0) call x3d_warn(isubname,'mmgetblk itetold')
      call mmgetblk('jtetold',isubname,ipjtetol,3*lenold,1,icscode)
      if (icscode.ne.0) call x3d_warn(isubname,'mmgetblk jtetold')
      call mmgetblk('ifacold',isubname,ipifacol,3*lenold,1,icscode)
      if (icscode.ne.0) call x3d_warn(isubname,'mmgetblk ifacold')
      call mmgetblk('ifacnew',isubname,ipifacne,3*lenold,1,icscode)
      if (icscode.ne.0) call x3d_warn(isubname,'mmgetblk ifacnew')
      call mmgetblk('ifacout',isubname,ipifacou,3*lenold,1,icscode)
      if (icscode.ne.0) call x3d_warn(isubname,'mmgetblk ifacout')
      call mmgetblk('volold',isubname,ipvolold,lenold,2,icscode)
      if (icscode.ne.0) call x3d_warn(isubname,'mmgetblk volold')
      call mmgetblk('lstmov',isubname,iplstmov,lenold,1,icscode)
      if (icscode.ne.0) call x3d_warn(isubname,'mmgetblk lstmov')
C
C     GET MEMORY RELATED TO NEW TETRAHEDRA IN A POLYHEDRON.
C
      lennew=3*lenold
      call mmgetblk('itetnew',isubname,ipitetne,3*lennew,1,icscode)
      if (icscode.ne.0) call x3d_warn(isubname,'mmgetblk itetnew')
      call mmgetblk('jtetnew',isubname,ipjtetne,3*lennew,1,icscode)
      if (icscode.ne.0) call x3d_warn(isubname,'mmgetblk jtetnew')
      call mmgetblk('volnew',isubname,ipvolnew,lennew,2,icscode)
      if (icscode.ne.0) call x3d_warn(isubname,'mmgetblk volnew')
      call mmgetblk('xvornew',isubname,ipxvorne,lennew,2,icscode)
      if (icscode.ne.0) call x3d_warn(isubname,'mmgetblk xvornew')
      call mmgetblk('yvornew',isubname,ipyvorne,lennew,2,icscode)
      if (icscode.ne.0) call x3d_warn(isubname,'mmgetblk yvornew')
      call mmgetblk('zvornew',isubname,ipzvorne,lennew,2,icscode)
      if (icscode.ne.0) call x3d_warn(isubname,'mmgetblk zvornew')
      call mmgetblk('temp',isubname,iptemp,6*lennew,2,icscode)
      if (icscode.ne.0) call x3d_warn(isubname,'mmgetblk temp')
C     ioff is indexed by vertex number. Points added by fix_small_tets
C     (or fix_small_triangles_lg) and the enclosing vertices can be
C     numbered above nnodes, so size it by the coordinate arrays'
C     length, which holds every vertex number in use.
      call cmo_get_info('xic',cmo,ipxic,lenxic,icmotype,ierror)
      lenioff = max(npoints,lenxic)
      call mmgetblk('ioff',isubname,ipioff,lenioff,1,icscode)
      leni = 6000
      call mmgetblk('ifacelst',isubname,ipifacelst,leni,1,icscode)
C
C     Refresh pointers
C
      call mmfindbk('ibint',nname,ipibint,lennew,icscode)
      call mmfindbk('lstptl',nname,iplstptl,lennew,icscode)
      call mmfindbk('xvor',nname,ipxvor,lennew,icscode)
      call mmfindbk('yvor',nname,ipyvor,lennew,icscode)
      call mmfindbk('zvor',nname,ipzvor,lennew,icscode)
      call mmfindbk('lstcns1',nname,iplstcns1,lennew,icscode)
      call mmfindbk('lstcns2',nname,iplstcns2,lennew,icscode)
      call mmfindbk('lsttts',nname,iplsttts,lennew,icscode)
      call mmfindbk('vol',nname,ipvol,lennew,icscode)
      call mmfindbk('lstfail',nname,iplstfal,lennew,icscode)
      ifailv=0
      ifailr=0
      if (npoints.le.0) call x3d_warn(isubname,'npoints is 0')
      do i=1,lenioff
         ioff(i)=0
      enddo
C
C    Main loop to insert points one at a time - access nodes in
C    a random order
C
      if(istep.eq.1) then
         test1=10.*smalarea
      elseif (istep.eq.2) then
         test1=min(smalarea/100.,epsilona)
      else
         test1=0.0
      endif
      if (nlstptl.le.0) call x3d_warn(isubname,'nlstptl is 0')
C     More than 100 points: insert them in a BRIO order (random rounds,
C     each along a Morton curve; lg_brio_order.c), so that each search
C     starts near the new point. connect / old_order keeps the order
C     of LaGriT V3.3.3 and earlier (a fixed prime stride).
      call mmfindbk('ifacelst',isubname,ipifacelst,lenfl,icscode)
      call mmfindbk('vol',nname,ipvol,lenvol,icscode)
      call lg_connect_order_get(iold_order)
      if (nlstptl.gt.100 .and. iold_order.eq.0)
     *   call lg_brio_order(nlstptl,lstptl,xic,yic,zic)
      call connect_progress(0,nlstptl,0,0,2)
      do 5000 ilstpt=1,nlstptl
         if (nlstptl.gt.100 .and. iold_order.ne.0) then
            call primestep(nlstptl,iranidx)
            mpnt=lstptl(iranidx)
         else
            iranidx=ilstpt
            mpnt=lstptl(ilstpt)
         endif
         ifail=0
         nfailc=0
C
C        ...............................................................
C        DEFINE AN ARRAY rtest, WHICH, WHEN POSITIVE, INDICATES THAT THE
C        MASS POINT LIES WITHIN THE CIRCUMBALL OF THE TETRAHEDRON.
C
C        NOTE: IF ANY ABSOLUTE VALUE OF rtest IS BELOW A THRESHOLD, WE
C              HAVE A DEGENERACY.  IF IT IS STEP 1, ADD THIS MASS POINT
C              TO THE FAIL LIST AND GO TO THE NEXT MASS POINT.
C              OTHERWISE, DECIDE WHAT DEGENERATE TETRAHEDRA SHOULD BE
C              INCLUDED IN THE LIST.
C
C  Find a tet whose circumball contains the query point, mpnt
C  Start with last tet added
C  use jtet array to walk along path from test tet to query point.

            lpath=0
            itetuse = ntets
            idx=ibint(itetuse)
            ivertex=min(itet(1,idx),itet(2,idx),itet(3,idx))
            rtest(itetuse)=(xic(ivertex)-xvor(idx))**2+
     *                     (yic(ivertex)-yvor(idx))**2+
     *                     (zic(ivertex)-zvor(idx))**2-
     *                     (xic(mpnt)-xvor(idx))**2-
     *                     (yic(mpnt)-yvor(idx))**2-
     *                     (zic(mpnt)-zvor(idx))**2
            if (iplane.gt.0) then
               call delaunay2d_incirc(itet(1,idx),itet(2,idx),
     *            itet(3,idx),mpnt,iplane,xic,yic,zic,isgn)
               if (isgn.gt.0) go to 110
               go to 102
            endif
            if (rtest(itetuse).ge.smalarea) go to 110
            if((istep.eq.2.and.rtest(itetuse).gt.smalarea/100.0).or.
     *         (istep.eq.3.and.rtest(itetuse).gt.0.0)  ) go to 110
C
C  Get neighbors of itetuse
C  Choose next tet on path by finding the neighbor that has been
C  visited the fewest times (min of mark) that has the closest rtest.
C
 102        lpath=lpath+1
 	    if(lpath.gt.ntets .and. iplane.gt.0) then
C              The walk went by all of them: the quick test below can be
C              wrong for a triangle with almost no area, whose center is
C              not accurate. Ask every triangle, exactly.
               lpath=lpath-1
               do it=1,ntets
                  idx=ibint(it)
                  call delaunay2d_incirc(itet(1,idx),itet(2,idx),
     *               itet(3,idx),mpnt,iplane,xic,yic,zic,isgn)
                  if (isgn.gt.0) then
                     itetuse=it
                     go to 110
                  endif
               enddo
               lpath=lpath+1
            endif
 	    if(lpath.gt.ntets) then
 	        write(logmess,104) mpnt
 104            format('path longer that ntets for point ',i10)
C               (one for each vertex and each time it is tried: only
C               with mode / verbose / on. connect says how many are left)
 	        call log_detail(logmess)
                do npath=1,lpath-1
                   mark_path(ipath(npath))=0
                enddo
                ifailc=ifailc+1
                ifail=1
                go to 4980
 	     endif
             mark_path(itetuse)=mark_path(itetuse)+1
             ipath(lpath)=itetuse
             markmin=1000000
             do nit=1,3
                if(jtet(nit,itetuse).ne.mbndry.and.
     *                jtet(nit,itetuse).ne.0) then
                   if(jtet(nit,itetuse).gt.mbndry) then
                      itetest=1+(jtet(nit,itetuse)-mbndry-1)/3
                   else
                      itetest=1+(jtet(nit,itetuse)-1)/3
                   endif
                   if(mark_path(itetest).le.markmin) then
                      if(mark_path(itetest).lt.markmin)
     *                   rtestmin=alargenumber
                      markmin=mark_path(itetest)
                      idx=ibint(itetest)
                      ivertex=min(itet(1,idx),itet(2,idx),
     * 			                  itet(3,idx))
                      rr2=(xic(ivertex)-xvor(idx))**2+
     *                     (yic(ivertex)-yvor(idx))**2+
     *                     (zic(ivertex)-zvor(idx))**2
                      rtest(itetest)=rr2-
     *                     (xic(mpnt)-xvor(idx))**2-
     *                     (yic(mpnt)-yvor(idx))**2-
     *                     (zic(mpnt)-zvor(idx))**2
C                     (a triangle with no center: not a number)
                      if (rtest(itetest).ne.rtest(itetest))
     *                   rtest(itetest)=0.5d0*alargenumber
                      if (iplane.gt.0) then
C                        the walk only needs some cell whose circle
C                        holds mpnt: skip the exact test where the
C                        quick one says clearly outside
                         isgn=-1
                         if (.not.(rtest(itetest).le.-1.0d-6*rr2))
     *                      call delaunay2d_incirc(itet(1,idx),
     *                      itet(2,idx),itet(3,idx),mpnt,iplane,
     *                      xic,yic,zic,isgn)
                         if (isgn.gt.0) then
                            itetuse=itetest
                            go to 110
                         endif
                      elseif(rtest(itetest).ge.test1) then
                         itetuse=itetest
                         go to 110
                      endif
                      if (iplane.eq.0 .and.
     *                    rtest(itetest).ge.asmallnumber) then
                        nfailc=nfailc+1
                        if((istep.eq.1.and.nfailc.gt.20).or.
     *                     (istep.eq.2.and.nfailc.gt.100).or.
     *                     (istep.eq.3.and.nfailc.gt.1000)) then
                           do n=1,lpath
                             mark_path(ipath(n))=0
                           enddo
                           ifailc=ifailc+1
                           ifail=1
                           go to 4980
                        endif
                      endif
                      if(abs(rtest(itetest)).lt.rtestmin) then
                         rtestmin=abs(rtest(itetest))
                         itetmin=itetest
                      endif
                   endif
                endif
             enddo
             itetuse=itetmin
             go to 102
C
C  We have found a tet whose circumball contains or nearly contains the
C  query point.
C  Place tets in the cavity list (lsttts) if a tighter criterion is met
C
 110         do npath=1,lpath
                mark_path(ipath(npath))=0
             enddo
             nlstold=0
             if(istep.eq.1) then
                addeps=0
             else
                addeps= float(mod(istep+1,3)-1)*smalarea
             endif
C
C  Always check selected tri and its  neighbors
C  Add to cavity list if meets criterion
C  If no test is satisfied add point to fail list
C  Create a stack and push potential tets on stack with their neighbors
C  Pop tets off stack one at a time and quit when stack is empty
C  Initialize stack
             nstack=1
             ntemp=1
             itemp1(ntemp)=itetuse
             ipath(nstack)=itetuse
             mark_path(itetuse)=1
C
C  Pop a tet off the stack
C
             call mmgetlen(iptemp,lentemp,icscode)
 112         itetuse=ipath(nstack)
             nstack=nstack-1
             rtest(itetuse)=rtest(itetuse)+addeps
C            exact test: every cell on the stack holds mpnt strictly
C            inside its circle; no degeneracy to report
             if (iplane.gt.0) then
                continue
             elseif(istep.eq.1) then
               if(abs(rtest(itetuse)).lt.smalarea) then
                   do n=1,ntemp
                      mark_path(itemp1(n))=0
                   enddo
                   ifail=1
                   go to 4980
               endif
             elseif(istep.gt.1) then
                if(abs(rtest(itetuse)).lt.0.0) then
                   do n=1,ntemp
                      mark_path(itemp1(n))=0
                   enddo
                   ifail=1
                   go to 4980
                endif
             endif
             nlstold=nlstold+1
             lsttts(nlstold)=itetuse
 
C
C  Check all neighbors of popped tet
C  put on stack if pass test and if not already on stack
C
             do nit=1,3
                if(jtet(nit,itetuse).ne.mbndry.and.
     *             jtet(nit,itetuse).ne.0) then
                   if(jtet(nit,itetuse).gt.mbndry) then
                      itetest=1+(jtet(nit,itetuse)-mbndry-1)/3
                   else
                      itetest=1+(jtet(nit,itetuse)-1)/3
                   endif
                   if(mark_path(itetest).eq.0) then
                      mark_path(itetest)=1
C                     (one 8-byte integer in each word; for two 4-byte
C                     ones the test was 2*lentemp-1, and a cavity of
C                     more than 1152 triangles was written past the end)
                      if((ntemp+1).gt.lentemp) then
                         lentemp=ntemp+10000
                         call mmnewlen('temp',isubname,iptemp,
     *                                 lentemp,icscode)
                      endif
                      ntemp=ntemp+1
                      itemp1(ntemp)=itetest
                      idx=ibint(itetest)
                      ivertex=min(itet(1,idx),itet(2,idx),
     * 			                  itet(3,idx))
                      rtest(itetest)=(xvor(idx)-xic(ivertex))**2
     *                    +(yvor(idx)-yic(ivertex))**2
     *                    +(zvor(idx)-zic(ivertex))**2
     *                    -(xvor(idx)-xic(mpnt))**2
     *                    -(yvor(idx)-yic(mpnt))**2
     *                    -(zvor(idx)-zic(mpnt))**2
                      if (iplane.gt.0) then
                         call delaunay2d_incirc(itet(1,idx),
     *                      itet(2,idx),itet(3,idx),mpnt,iplane,
     *                      xic,yic,zic,isgn)
                         if (isgn.gt.0) then
                            nstack=nstack+1
                            ipath(nstack)=itetest
                         endif
                      elseif(rtest(itetest).ge.test1) then
                         nstack=nstack+1
                         ipath(nstack)=itetest
                      endif
                    endif
                endif
             enddo
             if (nstack.ne.0) go to 112
             do n=1,ntemp
                mark_path(itemp1(n))=0
             enddo
             if (nlstold.eq.0) then
                 ifail=1
                 go to 4980
             endif                              	
             if(nlstold.gt.0)call hpsorti(nlstold,lsttts(1))
C        ...............................................................
C        INCREASE MEMORY, IF NECESSARY.
C
C          lenold, lenfl and lenvol track the block lengths (every
C          resize is done here), so the blocks need not be looked up
C          by name for every point
           icscode=0
           if (icscode.ne.0 ) then
C     GET MEMORY RELATED TO OLD TETRAHEDRA IN A POLYHEDRON.
           lenold=lenblk
           call mmgetblk('lstold',isubname,iplstold,lenold,1,icscode)
           call mmgetblk('itetold',isubname,ipitetol,3*lenold,1,icscode)
           call mmgetblk('jtetold',isubname,ipjtetol,3*lenold,1,icscode)
           call mmgetblk('ifacold',isubname,ipifacol,3*lenold,1,icscode)
           call mmgetblk('ifacnew',isubname,ipifacne,3*lenold,1,icscode)
           call mmgetblk('ifacout',isubname,ipifacou,3*lenold,1,icscode)
           call mmgetblk('volold',isubname,ipvolold,lenold,2,icscode)
           call mmgetblk('lstmov',isubname,iplstmov,lenold,1,icscode)
C
C     __________________________________________________________________
C
         else
            if(nlstold.gt.lenold) then
               leno=nlstold+lenblk
               call mmnewlen('lstold',isubname,iplstold,leno,icscode)
               call mmnewlen('itetold',isubname,ipitetol,3*leno,
     *                    icscode)
               call mmnewlen('jtetold',isubname,ipjtetol,3*leno,
     *                    icscode)
               call mmnewlen('ifacold',isubname,ipifacol,3*leno,
     *                    icscode)
               call mmnewlen('ifacnew',isubname,ipifacne,3*leno,
     *                    icscode)
               call mmnewlen('ifacout',isubname,ipifacou,3*leno,
     *                    icscode)
               call mmnewlen('volold',isubname,ipvolold,leno,icscode)
               call mmnewlen('lstmov',isubname,iplstmov,leno,icscode)
            endif
         endif
C     GET MEMORY RELATED TO NEW TETRAHEDRA IN A POLYHEDRON
         icscode=0
         if (icscode.ne.0 ) then
            lennew=3*lenblk
            call mmgetblk('itetnew',isubname,ipitetne,3*lennew,1,
     *            icscode)
            call mmgetblk('jtetnew',isubname,ipjtetne,3*lennew,1,
     *            icscode)
            call mmgetblk('volnew',isubname,ipvolnew,lennew,2,icscode)
            call mmgetblk('xvornew',isubname,ipxvorne,lennew,2,icscode)
            call mmgetblk('yvornew',isubname,ipyvorne,lennew,2,icscode)
            call mmgetblk('zvornew',isubname,ipzvorne,lennew,2,icscode)
            call mmgetblk('temp',isubname,iptemp,6*lennew,2,icscode)
         else
            if(nlstold.gt.lenold) then
               lennew=3*(nlstold+lenblk)
               lenold=nlstold+lenblk
               call mmnewlen('itetnew',isubname,ipitetne,3*lennew,
     *               icscode)
               call mmnewlen('jtetnew',isubname,ipjtetne,3*lennew,
     *               icscode)
               call mmnewlen('volnew',isubname,ipvolnew,lennew,icscode)
               call mmnewlen('xvornew',isubname,ipxvorne,lennew,icscode)
               call mmnewlen('yvornew',isubname,ipyvorne,lennew,icscode)
               call mmnewlen('zvornew',isubname,ipzvorne,lennew,icscode)
               call mmnewlen('temp',isubname,iptemp,6*lennew,icscode)
            endif
         endif
C
C        ...............................................................
C        COPY THE TETRAHEDRON LIST INTO ARRAY lstold.
C
         if (nlstold.le.0) call x3d_warn(isubname,'nlstold is 0')
         do 300 ii=1,nlstold
            lstold(ii)=lsttts(ii)
  300    continue
C
C
C        _______________________________________________________________
C        COPY itet AND jtet FOR THE OLD TETRAHEDRA INSIDE THE INSERTION
C        POLYHEDRON FROM THE itet AND jtet ARRAYS INTO LOCAL ARRAYS.
C        ALSO, SET itet TO A NEGATIVE VALUE FOR THESE TETRAHEDRA.
C        ALSO, COPY vol INTO THE LOCAL ARRAY volold.
C
 
         if (nlstold.le.0) call x3d_warn(isubname,'nlstold is 0')
         do ii=1,nlstold
            itetold(1,ii)=itet(1,lstold(ii))
            itetold(2,ii)=itet(2,lstold(ii))
            itetold(3,ii)=itet(3,lstold(ii))
            jtetold(1,ii)=cvmgt(jtet(1,lstold(ii)),
     $                          jtet(1,lstold(ii))-mbndry,
     $                          jtet(1,lstold(ii)).lt.mbndry
     $                         )
            jtetold(1,ii)=max(jtetold(1,ii),0)
            jtetold(2,ii)=cvmgt(jtet(2,lstold(ii)),
     $                          jtet(2,lstold(ii))-mbndry,
     $                          jtet(2,lstold(ii)).lt.mbndry
     $                         )
            jtetold(2,ii)=max(jtetold(2,ii),0)
            jtetold(3,ii)=cvmgt(jtet(3,lstold(ii)),
     $                          jtet(3,lstold(ii))-mbndry,
     $                          jtet(3,lstold(ii)).lt.mbndry
     $                         )
            jtetold(3,ii)=max(jtetold(3,ii),0)
            itet(1,lstold(ii))=-itet(1,lstold(ii))
            itet(2,lstold(ii))=-itet(2,lstold(ii))
            itet(3,lstold(ii))=-itet(3,lstold(ii))
            volold(ii)=vol(lstold(ii))
         enddo
C
C        _______________________________________________________________
C        CREATE A LIST OF THE SURFACE TRIANGLES OF THE INSERTION
C        POLYHEDRON IN RELATION TO THE OLD TETRAHEDRA (WITH SINGLE-
C        SUBSCRIPTED REFERENCES) INSIDE THE POLYHEDRON.
C        ...............................................................
C        SET UP THE SURFACE-TRIANGLE ARRAY, AND A DEBUG ARRAY.
C
         if (nlstold.le.0) call x3d_warn(isubname,'nlstold is 0')
         do  ii=1,nlstold
            ifacold(3*ii-2)=cvmgt(lstold(ii)*3-2,0,
     $                            jtetold(1,ii).eq.0.or.
     $                            itet1(jtetold(1,ii)).gt.0
     $                           )
            ifacold(3*ii-1)=cvmgt(lstold(ii)*3-1,0,
     $                            jtetold(2,ii).eq.0.or.
     $                            itet1(jtetold(2,ii)).gt.0
     $                           )
            ifacold(3*ii  )=cvmgt(lstold(ii)*3,0,
     $                            jtetold(3,ii).eq.0.or.
     $                            itet1(jtetold(3,ii)).gt.0
     $                           )
 
            itemp11=cvmgz(0,1,
     $                      min(ifacold(3*ii-2),ifacold(3*ii-1),
     $                           ifacold(3*ii  )))
            itemp1(ii)=itemp11
C              *** NONZERO temp1 INDICATES THAT ALL FOUR TETRAHEDRON
C              *** FACES ARE SURFACE TRIANGLES.
         enddo
C
C        ...............................................................
C        CHECK TO MAKE SURE THAT AT LEAST ONE FACE OF EACH TETRAHEDRON
C        IS AN INTERIOR FACE.  THIS CONDITION CAN BE VIOLATED ONLY IF A
C        TETRAHEDRON DOES NOT BELONG TO THE CURRENT POLYHEDRON.  IT CAN
C        HAPPEN IN CASE OF A THIN TETRAHEDRON WHOSE CIRCUMRADIUS IS
C        LARGE.
C                    SET A FLAG, iabort.  IF IT EVER HAPPENS, THE VOLUME
C                    TESTS (TO BE APPLIED LATER) SHOULD CATCH THIS, AND
C                    ADD THE POINT TO THE FAIL LIST.  THE CODE WILL BE
C                    ABORTED IF iabort IS NONZERO AND THE VOLUME TESTS
C                    DO NOT FAIL.
 
         iabort=0
         if(itemp1(ismaxi(nlstold,itemp1(1),1)).ne.0.0.and.nlstold.gt.1)
     $      iabort=1
 
C        ...............................................................
C        COMPRESS THE SURFACE-TRIANGLE ARRAY.
C
         call kmprsn(3*nlstold,ifacold(1),1,ifacold(1),1,ifacold(1),1,
     $               nfacold)
C
C        ...............................................................
C        DEFINE THE REMAINING COUNTERS ASSOCIATED WITH THE INSERTION
C        POLYHEDRON FACES.  ALSO, RETURN TO THIS SECTION IF WE ARE
C        UNABLE TO MERGE THE POINT BEING ADDED.
C
         nfacnew=nfacold
C           *** NUMBER OF INSERTION POLYHEDRON FACES EXCLUDING THOSE
C           *** TOUCHING THE MERGER POINT [POINT INTO WHICH THE POINT
C           *** BEING ADDED (mpnt) IS MERGED].  THE MERGER POINT WILL
C           *** BE DESIGNATED AS mpntmrg.
         nfacout=0
C           *** NUMBER OF FACES OF THE INSERTION POLYHEDRON TOUCHING
C           *** THE MERGER POINT.
         nlstnew=nfacnew
C           *** NUMBER OF NEW TETRAHEDRA.
C
C        _______________________________________________________________
C
C   DEFINE itet FOR NEW TETRAHEDRA.
C
         if (nlstnew.le.0) call x3d_warn(isubname,'nlstnew is 0')
         do  ii=1,nlstnew
            ifacnew(ii)=ifacold(ii)
            itetnoo=(ifacold(ii)+2)/3
            itetnew(1,ii)=iabs(itet(1,itetnoo))
            itetnew(2,ii)=iabs(itet(2,itetnoo))
            itetnew(3,ii)=iabs(itet(3,itetnoo))
            itetnew(ifacold(ii)-3*(itetnoo-1),ii)=mpnt
         enddo
C   _______________________________________________________________
C
C        COMPUTE NEW TETRAHEDRON VOLUMES AND VORONOI POINTS.  IN DOING
C        SO, LOOP OVER TETRAHEDRA IN BLOCKS OF SIZE "LENBLK."
C
         nblocks=min(1+(nlstnew-1)/lenblk,nlstnew)
         do 2000 n=1,nblocks
            itetlow=(n-1)*lenblk+1
            itethih=min(n*lenblk,nlstnew)
C           ............................................................
C           COMPUTE triangle VOLUMES AND VORONOI POINTS.
C
            do  it=1,itethih-itetlow+1
C              triangle jk of the new ones (it alone gave every block the
C              areas and centers of the first one)
               jk=itetlow+it-1
               ip1=itetnew(1,jk)
               ip2=itetnew(2,jk)
               ip3=itetnew(3,jk)
               call volume_tri(xic(ip1),yic(ip1),zic(ip1),
     *            xic(ip2),yic(ip2),zic(ip2),
     *            xic(ip3),yic(ip3),zic(ip3),voltet(it))
               call voronoi_center_2d(xic(ip1),yic(ip1),zic(ip1),
     *            xic(ip2),yic(ip2),zic(ip2),
     *            xic(ip3),yic(ip3),zic(ip3),rl(1,it),rl(2,it),rl(3,it))
               volnew(jk)=voltet(it)
               xvornew(jk)=rl(1,it)
               yvornew(jk)=rl(2,it)
               zvornew(jk)=rl(3,it)
            enddo
C
C           ............................................................
C
 2000    continue
C
C        _______________________________________________________________
C
C        CHECK IF THE FOLLOWING TWO CONDITIONS ARE SATISFIED.  IF NOT,
C        ADD THIS MASS POINT TO THE FAIL LIST AND GO TO THE NEXT POINT.
C
C        1. NONE OF THE NEW TETRAHEDRON VOLUMES IS BELOW A THRESHOLD
C           VALUE. This threshold is much smaller if a vertex of the
c           insertion cavity if one of the 'bigtet' nodes.
C
C        2. THE SUM OF THE NEW TETRAHEDRON VOLUMES IS EQUAL TO THE
C           INSERTION POLYHEDRON VOLUME.
C
         vololdt=ssum(nlstold,volold(1),1)
         jj=ismin(nlstnew,volnew(1),1)
         igood=0
C        In a coordinate plane both conditions can be decided exactly:
C        every new triangle must be turned like the old ones. The limits
C        below come from the size of the whole mesh: they refused good
C        triangles where the vertices are very close together (thin
C        parts at angles under about 1 degree), and connect left those
C        vertices out.
         if (iplane.gt.0 .and. iabort.eq.0) then
            igood=1
            call delaunay2d_orient(iabs(itetold(1,1)),
     *         iabs(itetold(2,1)),iabs(itetold(3,1)),iplane,
     *         xic,yic,zic,isgnold)
            do ii=1,nlstnew
               call delaunay2d_orient(itetnew(1,ii),itetnew(2,ii),
     *            itetnew(3,ii),iplane,xic,yic,zic,isgn)
               if (isgn.eq.0 .or. isgn.ne.isgnold) igood=0
            enddo
         endif
         if (igood.eq.1) go to 2110
         if(volnew(jj).le.epsilona) then
            do ii=1,nlstold
               do jk=1,3
                 if(iabs(itetold(jk,ii)).ge.ibigtet.and.
     *                  ibigtet.gt.0) then
                    d=volnew(jj)
                    if(d.gt.epsilona*asmallnumber) go to 2099
                 endif
               enddo
            enddo
            ifail=1
            ifailv=ifailv+1
            do  ii=1,nlstold
               itet(1,lstold(ii))=-itet(1,lstold(ii))
               itet(2,lstold(ii))=-itet(2,lstold(ii))
               itet(3,lstold(ii))=-itet(3,lstold(ii))
            enddo
C              *** RESET itetS BACK TO POSITIVE.
            goto 4980
         endif
 2099    continue
         volnewt=ssum(nlstnew,volnew(1),1)
         if(abs((volnewt-vololdt)/vololdt).gt.epsilonr*atolerance) then
            ifail=1
            ifailr=ifailr+1
            do  ii=1,nlstold
               itet(1,lstold(ii))=-itet(1,lstold(ii))
               itet(2,lstold(ii))=-itet(2,lstold(ii))
               itet(3,lstold(ii))=-itet(3,lstold(ii))
            enddo
C              *** RESET itetS BACK TO POSITIVE.
            goto 4980
         endif
 2110    continue
C
C        _______________________________________________________________
C        AT THIS STAGE, IF ALL FOUR FACES OF ANY TETRAHEDRON WERE
C        POLYHEDRON FACES, THE POINT SHOULD HAVE GONE INTO THE FAIL
C        LIST. IF IT DID NOT HAPPEN, ABORT THE CODE.
C
         if(iabort.ne.0) call killcode(
     $    'NN3D: All four tetrahedron faces are surface triangles.')
C
C        _______________________________________________________________
C        SET THE jtet VALUES OPPOSITE POLYHEDRON FACES FOR NEW
C        TETRAHEDRA, AND SET THE REMAINING jtet VALUES TO AN UNREALISTIC
C        VALUE FOR THE TIME BEING.  ALSO, CORRECT THE jtet VALUES OF THE
C        TETRAHEDRA SURROUNDING THE INSERTION POLYHEDRON.
C
         if (nlstnew.le.0) call x3d_warn(isubname,'nlstnew is 0')
         do ii=1,nlstnew
            itetnoo=(ifacnew(ii)+2)/3
            iposo=ifacnew(ii)-3*(itetnoo-1)
            jtetnew(1,ii)=-1
            jtetnew(2,ii)=-1
            jtetnew(3,ii)=-1
            jtetnew(iposo,ii)=cvmgt(jtet(iposo,itetnoo),
     $                              jtet(iposo,itetnoo)-mbndry,
     $                              jtet(iposo,itetnoo).lt.mbndry
     $                             )
            jtet1(jtetnew(iposo,ii))
     $       =cvmgt(jtet1(jtetnew(iposo,ii)),3*(ntets+ii-1)+iposo,
     $              jtetnew(iposo,ii).le.0)
         enddo
C        _______________________________________________________________
C        COMPUTE jtet VALUES FOR THE INTERIOR FACES OF NEW TETRAHEDRA.
C
         if(lenfl.lt.nlstnew*24)  then
            leni=24*(nlstnew+50)
            call mmincblk('ifacelst',isubname,ipifacelst,leni,icscode)
            call mmfindbk('ifacelst',isubname,ipifacelst,lenfl,icscode)
         endif
         leni=lenfl
C        only the entries this insertion can use (3 per new
C        triangle) need clearing, not the whole list
         nclear=min(leni/6,3*nlstnew+1)
         do i=1,nclear
            do j=1,6
               ifacelst(j,i)=0
            enddo
         enddo
         next=1
         do it=1,nlstnew
            do iface=1,3
               if(jtetnew(iface,it).eq.-1) then
                  ip1=itetnew(itetdata(1,iface),it)
                  ip2=itetnew(itetdata(2,iface),it)
                  minp=min(ip1,ip2)
                  maxp=max(ip1,ip2)
 
C  look for this face in the linked list
C  the list ifacelst has ifacelst(1,j)  the minimum vertex number
c  that is not the insertion node,ifacelst(2,j) the max vertex
c  number that is not the insertion node and ifacelst(3,j) the
c  insertion node, ifacelst(4,j) is the tet the face belongs to
c  ifacelst(5,j) is the local face number
c  ifacelst(6,j) is the pointer to the next entry in the linked
c  list where entries occur in increasing vertex number.
c  if ifacelst(6,j) = 0 then this is the last entry for a
c  given initial vertex value.
c  ioff(node)  is a pointer to the first entry in ifacelst
c  for each initial vertex.
                  if(ioff(minp).eq.0) then
c  add this vertex set to the list - no existing entries for
c  the initial vertex.
                     ioff(minp) = next
                     ifacelst(1,next)=minp
                     ifacelst(2,next)=maxp
                     ifacelst(3,next)=it
                     ifacelst(4,next)=iface
                     ifacelst(5,next)=0
                     next=next+1
                  else
                     idx=ioff(minp)
                     last=0
                     if (ifacelst(5,idx).eq.0) then
c  only one item in list see if insert before or after
c  last=-1 says insert after last item; last=0 says insert before
c  first item
                        if (maxp.gt.ifacelst(2,idx)) last=-1
                     else
                        do while((minp.eq.ifacelst(1,idx)).and.
     *                     (ifacelst(5,idx).ne.0).and.
     *                     (maxp.gt.ifacelst(2,idx)))
                               last=idx
                               idx=ifacelst(5,idx)
                        enddo
                        if (ifacelst(5,idx).eq.0.and.
     *                      maxp.gt.ifacelst(2,idx)) last=-1
                     endif
C  look for matching face already in list or insert this face in list
                     if((minp.eq.ifacelst(1,idx)).and.
     *                  (maxp.eq.ifacelst(2,idx))) then
                        jtetnew(iface,it)=3*(ifacelst(3,idx)+ntets-1)+
     *                           ifacelst(4,idx)
                        jtetnew(ifacelst(4,idx),ifacelst(3,idx))=
     *                           3*(it+ntets-1)+iface
                     else
                         ifacelst(1,next)=minp
                         ifacelst(2,next)=maxp
                         ifacelst(3,next)=it
                         ifacelst(4,next)=iface
                         ifacelst(5,next)=idx
c  insert after last item in list
                         if(last.eq.-1) then
                            ifacelst(5,idx)=next
                            ifacelst(5,next)=0
c  this is new first entry for minp
                         elseif(last.eq.0) then
                            ioff(minp)=next
c  insert this entry between last and idx
                         else
                            ifacelst(5,last)=next
                         endif
                         next=next+1
                     endif
                  endif
               endif
            enddo
         enddo
c         do it=1,npoints
c            ioff(it)=0
c         enddo
         do it=1,nlstnew
            do j=1,3
               ioff(itetnew(j,it))=0
            enddo
         enddo
C
C        _______________________________________________________________
C        INCREASE MEMORY RELATED TO THE TOTAL NUMBER OF TETRAHEDRA, IF
C        NECESSARY.
C
         if(ntets+nlstnew.gt.ntetmx.or.
     *      ntets+nlstnew.gt.lenvol) then
            ntetmx=max(ntetmx,ntets+nlstnew+500)
            call cmo_set_info('nelements',cmo,ntetmx,1,1,ierr)
            call cmo_newlen(cmo,ierr)
            call cmo_get_intinfo('mbndry',cmo,mbndry,leni,icmotype,
     *        ierror)
            call cmo_get_info('itp1',cmo,ipitp1,leni,icmotype,ierr)
            call cmo_get_info('xic',cmo,ipxic,leni,icmotype,ierr)
            call cmo_get_info('yic',cmo,ipyic,leni,icmotype,ierr)
            call cmo_get_info('zic',cmo,ipzic,leni,icmotype,ierr)
            call cmo_get_info('itet',cmo,ipitet,leni,icmotype,ierr)
            call cmo_get_info('jtet',cmo,ipjtet,leni,icmotype,ierr)
            ntetmaxl=ntetmx-ntetexcl
            call mmnewlen('vol',nname,ipvol,ntetmx,icscode)
            call mmfindbk('vol',nname,ipvol,lenvol,icscode)
            call mmnewlen('xvor',nname,ipxvor,ntetmx,icscode)
            call mmnewlen('yvor',nname,ipyvor,ntetmx,icscode)
            call mmnewlen('zvor',nname,ipzvor,ntetmx,icscode)
            call mmnewlen('ibint',nname,ipibint,ntetmx,icscode)
            call mmnewlen('rtest',isubname,iprtest,ntetmx,icscode)
            call mmnewlen('lsttts',nname,iplsttts,ntetmx,icscode)
            call mmnewlen('ipath',isubname,ipipath,ntetmx,icscode)
            call mmnewlen('mark_path',isubname,ipmark_path,ntetmx,ierr)
         endif
C
C        _______________________________________________________________
C        APPEND NEW TETRAHEDRA TO THE CURRENT LIST.
C
         do it=1,nlstnew
            itet(1,ntets+it)=itetnew(1,it)
            itet(2,ntets+it)=itetnew(2,it)
            itet(3,ntets+it)=itetnew(3,it)
            jtet(1,ntets+it)=jtetnew(1,it)
            jtet(2,ntets+it)=jtetnew(2,it)
            jtet(3,ntets+it)=jtetnew(3,it)
            vol(ntets+it)=volnew(it)
            xvor(ntets+it)=xvornew(it)
            yvor(ntets+it)=yvornew(it)
            zvor(ntets+it)=zvornew(it)
            ibint(ntets+it)=ntets+it
         enddo
C
C        _______________________________________________________________
C        MAKE A LIST OF TETRAHEDRA THAT WILL BE MOVED TO FILL HOLES
C        CREATED BY OLD TETRAHEDRA.  THE PROCESS OF FILLING HOLES IS TO
C        BE ACCOMPLISHED BY STARTING WITH THE LAST TETRAHEDRON AND
C        MOVING IT TO LOCATION lstold(1), THEN MOVING THE LAST BUT 1
C        TETRAHEDRON TO LOCATION lstold(2), AND SO ON AND SO FORTH.
C
         imove=ntets+nlstnew+1
         do  it=ntets+nlstnew,ntets+nlstnew-nlstold+1,-1
            lstmov(imove-it)=cvmgm(0,it,itet(1,it))
         enddo
         call kmprsn(nlstold,lstmov(1),1,lstmov(1),1,lstmov(1),1,
     $               nlstmov)
C
C        _______________________________________________________________
C
C        MOVE NEW TETRAHEDRA TO FILL HOLES CREATED BY OLD TETRAHEDRA.
C        ...............................................................
C        UPDATE THE itet AND jtet VALUES IN SCALAR MODE.
C
         do ii=1,nlstmov
            itet(1,lstold(ii))=itet(1,lstmov(ii))
            itet(2,lstold(ii))=itet(2,lstmov(ii))
            itet(3,lstold(ii))=itet(3,lstmov(ii))
            jtet(1,lstold(ii))=jtet(1,lstmov(ii))
            jtet(2,lstold(ii))=jtet(2,lstmov(ii))
            jtet(3,lstold(ii))=jtet(3,lstmov(ii))
            jtetlcl=cvmgt(jtet(1,lstold(ii)),
     $                    jtet(1,lstold(ii))-mbndry,
     $                    jtet(1,lstold(ii)).lt.mbndry)
            if(jtetlcl.gt.0) jtet1(jtetlcl)=3*lstold(ii)-2
            jtetlcl=cvmgt(jtet(2,lstold(ii)),
     $                    jtet(2,lstold(ii))-mbndry,
     $                    jtet(2,lstold(ii)).lt.mbndry)
            if(jtetlcl.gt.0) jtet1(jtetlcl)=3*lstold(ii)-1
            jtetlcl=cvmgt(jtet(3,lstold(ii)),
     $                    jtet(3,lstold(ii))-mbndry,
     $                    jtet(3,lstold(ii)).lt.mbndry)
            if(jtetlcl.gt.0) jtet1(jtetlcl)=3*lstold(ii)
          enddo
C
C        ...............................................................
C        SET THE REMAINING TETRAHEDRON-RELATED QUANTITIES IN THE NEW
C        LOCATIONS.
C
         do  ii=1,nlstmov
            vol(lstold(ii))=vol(lstmov(ii))
            xvor(lstold(ii))=xvor(lstmov(ii))
            yvor(lstold(ii))=yvor(lstmov(ii))
            zvor(lstold(ii))=zvor(lstmov(ii))
         enddo
C
C        _______________________________________________________________
C
C        INCREMENT/DECREMENT ntets.
C
         ntets=ntets+nlstnew-nlstold
C
C        _______________________________________________________________
C
C        ADD THE CURRENT MASS POINT TO THE FAIL LIST IF IT COULD NOT BE
C        CONNECTED; EITHER BECAUSE OF DEGENERACIES, OR BECAUSE OF SOME
C        RESULTING NEGATIVE-VOLUME OR WAFER-THIN TETRAHEDRA.
C
 4980    continue
         if(ifail.ne.0) then
            nlstfail=nlstfail+1
            lstfail(nlstfail)=mpnt
            if(idelaun.eq.0) then
               lstcns1(nlstfail)=lstcns1(iranidx)
               lstcns2(nlstfail)=lstcns2(iranidx)
            endif
C              *** COMPRESSED CONNECTION NUMBERS WHERE MASS POINTS COULD
C              *** NOT BE ADDED DURING THE STEP.
         endif
C
C        _______________________________________________________________
C
C        How far is it (connect_messages_lg.f90)
C
         call connect_progress(ilstpt,nlstptl,ntets,nlstfail,2)
C
C        _______________________________________________________________
C
 5000 continue
C
 9998 call mmrelprt(isubname,icscode)

 9999 continue

      if (icscode.ne.0) then
        write(logmess,'(a,a)') 'WARNING: ',
     *   isubname(1:icharlnf(isubname))
        call writloga('default',0,logmess,0,icscode)

        write(logmess,'(a,i5)') 
     *  '     > non-terminating error with icscode: ',icscode
        call writloga('default',0,logmess,1,icscode)
      endif

      if (ierror.ne.0) then
        write(logmess,'(a,i5)') 
     *  '     > exiting with error num: ',ierror
        call writloga('default',0,logmess,1,icscode)

        write(logmess,'(a,a)') 
     *  'ERROR END: ',isubname(1:icharlnf(isubname)) 
        call writloga('default',0,logmess,1,icscode)
      endif

      return
      end
 
C#######################################################################
      subroutine delaunay2d_incirc(i1,i2,i3,ip,iplane,xic,yic,zic,isgn)
C
C     Is vertex ip inside the circle through vertices i1, i2, i3?
C     isgn = 1 inside, 0 on the circle (or i1, i2, i3 collinear),
C     -1 outside, from lg_incircle2d (lg_predicates2d.c), using the
C     two coordinates of the plane iplane (3 = xy, 2 = xz, 1 = yz).
C
      implicit none
      integer i1,i2,i3,ip,iplane,isgn
      real*8 xic(*),yic(*),zic(*)
      if (iplane.eq.3) then
         call lg_incircle2d(xic(i1),yic(i1),xic(i2),yic(i2),
     *      xic(i3),yic(i3),xic(ip),yic(ip),isgn)
      elseif (iplane.eq.2) then
         call lg_incircle2d(xic(i1),zic(i1),xic(i2),zic(i2),
     *      xic(i3),zic(i3),xic(ip),zic(ip),isgn)
      else
         call lg_incircle2d(yic(i1),zic(i1),yic(i2),zic(i2),
     *      yic(i3),zic(i3),yic(ip),zic(ip),isgn)
      endif
      return
      end
 
C#######################################################################
      subroutine delaunay2d_orient(i1,i2,i3,iplane,xic,yic,zic,isgn)
C
C     Which way is the triangle i1, i2, i3 turned? isgn = 1
C     counterclockwise, -1 clockwise, 0 no area, exactly (lg_orient2d,
C     lg_predicates2d.c), in the plane iplane as in delaunay2d_incirc.
C
      implicit none
      integer i1,i2,i3,iplane,isgn
      real*8 xic(*),yic(*),zic(*)
      if (iplane.eq.3) then
         call lg_orient2d(xic(i1),yic(i1),xic(i2),yic(i2),
     *      xic(i3),yic(i3),isgn)
      elseif (iplane.eq.2) then
         call lg_orient2d(xic(i1),zic(i1),xic(i2),zic(i2),
     *      xic(i3),zic(i3),isgn)
      else
         call lg_orient2d(yic(i1),zic(i1),yic(i2),zic(i2),
     *      yic(i3),zic(i3),isgn)
      endif
      return
      end
