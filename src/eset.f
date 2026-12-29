      subroutine eset(imsgin,xmsgin,cmsgin,msgtype,nwds,ierror)
      implicit none
C
      integer nplen,ntlen
      parameter (nplen=1000000,ntlen=1000000)
C
      character*128 file_name
      integer lenf_tok
      character*132 logmess
C
      pointer (ipisetwd, isetwd)
      pointer (ipimt1, imt1)
      pointer (ipitp1, itp1)
      pointer (ipicr1, icr1)
      pointer (ipisn1, isn1)
      pointer (ipxic, xic)
      pointer (ipyic, yic)
      pointer (ipzic, zic)
      pointer(ipattribute,attribute)
      pointer(ipattribute,iattribute)
      pointer (ipxtetwd, xtetwd)
      integer isetwd(nplen)
      integer imt1(nplen), itp1(nplen),
     *        icr1(nplen), isn1(nplen)
      real*8 xic(nplen), yic(nplen), zic(nplen)
      integer xtetwd(nplen)
      pointer(ipxcntr1,xcntr1)
      pointer(ipycntr1,ycntr1)
      pointer(ipzcntr1,zcntr1)
      real*8 attribute(ntlen),xcntr1(ntlen),ycntr1(ntlen),zcntr1(ntlen)
      integer iattribute(ntlen)
      pointer (ipitetclr, itetclr(ntlen))
      pointer (ipitettyp, itettyp(ntlen))
      pointer (ipitetoff, itetoff(ntlen))
      pointer (ipitet, itet(ntlen))
      integer itetclr,itettyp,itetoff,itet
C
C ######################################################################
C
C     PURPOSE -
C
C        This routine builds element sets in a specified manner.
C
C     FORMAT: ELTSET/name/attribute_name/operation/value
C                      /UNION/set1/set2/...
C                      /INTER/
C                      /LIST /
C                      /DELETE/
C                      /INCLUSIVE|EXCLUSIVE|FACE/pset_name
C                      /VOLUME/operation/value
C                      /ASPECT/operation/value
C            attribute_name is any element attribute
C            operation is ge, le, gt, lt, eq, neq
C            value is value to test against attribute_name values
C               e.g itetclr/eq/4
C                   itetclr/eq/mreg1  value will be retrieved for the
C                                     material region mreg1
C
C            use assign/// idebug=1 to print element sets
C
C     INPUT ARGUMENTS -
C
C        imsgin()  - Integer array of command input tokens
C        xmsgin()  - Real array of command input tokens
C        cmsgin()  - Character array of command input tokens
C        msgtype() - Integer array of command input token types
C        nwds      - Number of command input tokens
C
C     OUTPUT ARGUMENTS -
C
C        ierror - Error Return Code (==0 ==> OK, <>0 ==> Error)
C
C     CHANGE HISTORY -
C
C$Log: eset.f,v $
CRevision 2.00  2007/11/05 19:45:54  spchu
CImport to CVS
C
CPVCS    
CPVCS       Rev 1.17   01 Oct 2007 08:18:44   gable
CPVCS    Modified to give warning and continue instead of crash when the MO
CPVCS    does not exist or is empty.
CPVCS    
CPVCS       Rev 1.16   31 Aug 2006 13:50:04   gable
CPVCS    Add FACE option.
CPVCS    
CPVCS       Rev 1.15   08 Feb 2006 14:35:30   dcg
CPVCS    "enforce lower case - add external statements for shift routines
CPVCS    these changes needed to compile with absoft pro fortran"
CPVCS    
CPVCS       Rev 1.14   06 Oct 2004 15:37:46   gable
CPVCS    Added error checking. A warning will be issued if
CPVCS    token element_attribute_name has length different
CPVCS    than number of elements. The warning will be issued
CPVCS    but the eltset action will continue.
CPVCS    
CPVCS       Rev 1.13   04 Oct 2004 17:21:22   dcg
CPVCS    use ior and iand in place of .and. and .or. for integer variables
CPVCS    
CPVCS       Rev 1.12   05 Feb 2003 09:47:18   gable
CPVCS    Bug in exclusive/pset get p_remove . Bug resulted in
CPVCS    incorrect result except in the case of tet's or quads.
CPVCS    Fixed for all element types now.
CPVCS    
CPVCS       Rev 1.11   06 Dec 2001 16:06:26   gable
CPVCS    Fixed multiple calls to eltset so that it behaves like pset.
CPVCS    Made some changes to format statements so that entire
CPVCS    eltset name is printed. Old version truncated names a 8 char.
CPVCS    
CPVCS       Rev 1.10   27 Jun 2001 07:18:12   gable
CPVCS     Changed list output to 8 entries per line from 10 per line.
CPVCS    
CPVCS       Rev 1.9   03 Oct 2000 09:47:20   dcg
CPVCS    remove unused references to ialias
CPVCS    
CPVCS       Rev 1.8   03 Sep 2000 11:46:46   gable
CPVCS      Changed format 6011 so element numbers gt 999999
CPVCS      do not run together.
CPVCS    
CPVCS       Rev 1.7   28 Mar 2000 14:09:14   dcg
CPVCS    remove include 'machine.h'
CPVCS    
CPVCS       Rev 1.6   Tue Mar 07 10:28:16 2000   dcg
CPVCS    change call to tstreg from getreg for region option
CPVCS    this allows an element to be in more than one region
CPVCS    
CPVCS       Rev 1.5   Fri Feb 04 16:35:34 2000   dcg
CPVCS    
CPVCS       Rev 1.4   Thu Feb 03 08:40:16 2000   dcg
CPVCS    
CPVCS       Rev 1.3   Mon Jan 31 17:30:06 2000   dcg
CPVCS    
CPVCS       Rev 1.2   28 Jan 2000 12:07:12   dcg
CPVCS    
CPVCS       Rev 1.1   13 Jan 2000 14:47:52   dcg
CPVCS    
CPVCS       Rev 1.0   05 Jan 2000 17:32:32   dcg
CPVCS     
CPVCS       Rev 1.15   Mon Dec 13 14:22:36 1999   dcg
CPVCS    change format to allow for more nodes
CPVCS
CPVCS       Rev 1.14   Wed Nov 10 09:35:28 1999   dcg
CPVCS    remove test on miscellaneous storage block
CPVCS
CPVCS       Rev 1.13   Mon Mar 15 20:17:22 1999   tam
CPVCS    don't print eset members unless idebug >=1
CPVCS
CPVCS       Rev 1.12   Fri Aug 28 14:24:46 1998   dcg
CPVCS    remove single precision constants
CPVCS
CPVCS       Rev 1.11   Mon Mar 16 16:40:52 1998   dcg
CPVCS    test lengths of names when comparing
CPVCS
CPVCS       Rev 1.10   Thu Feb 26 12:13:32 1998   dcg
CPVCS    remove
CPVCS    calls to 'loc'
CPVCS    change some printing formats to use eltset
CPVCS
CPVCS       Rev 1.9   Mon Jan 12 14:09:42 1998   dcg
CPVCS    more fixes for inclusive, exclusive options
CPVCS
CPVCS       Rev 1.8   Fri Jan 09 16:40:44 1998   dcg
CPVCS    fix region, mregion options
CPVCS
CPVCS       Rev 1.7   Fri Jan 09 09:23:12 1998   dcg
CPVCS    correct length for temporary storage
CPVCS
CPVCS       Rev 1.6   Mon Nov 24 16:32:30 1997   dcg
CPVCS    use geom.h and calls to get_regions, get_mregions, get_surfaces
CPVCS    to access geometry data - start to isolate integer*8 dependencies
CPVCS
CPVCS       Rev 1.5   Fri Oct 17 09:57:42 1997   dcg
CPVCS    fix length on memory get for itmpwd (should be
CPVCS    number of element not number of nodes)
CPVCS
CPVCS       Rev 1.4   Tue Sep 09 16:31:34 1997   dcg
CPVCS    add volume and aspect options
CPVCS    change to implicit none
CPVCS
CPVCS       Rev 1.3   Thu Jul 31 16:43:48 1997   dcg
CPVCS    fix typo 'ge' should have been 'gt'
CPVCS
CPVCS       Rev 1.2   Mon Apr 14 16:44:48 1997   pvcs
CPVCS    No change.
CPVCS
CPVCS       Rev 1.1   Mon Mar 04 11:11:02 1996   dcg
CPVCS    remove icn1, int1 unused in this routine
CPVCS
CPVCS       Rev 1.0   Tue Jan 30 14:24:36 1996   dcg
CPVCS    Initial revision.
C
C ######################################################################
C
      include 'local_element.h'
      include 'geom_lg.h'
      include 'cmo_lg.h'
C
C ######################################################################
C
      integer nwds, imsgin(nwds), msgtype(nwds)
      REAL*8 xmsgin(nwds)
      character*(*) cmsgin(nwds)
C
C
      character*32 isubname,name,mode,iregnam,geom_name
C
      integer nbitsmax
C     one bit of the 64-bit integer xtetwd for every set
      parameter (nbitsmax=64)
 
      character*32  names(nbitsmax)
C
      character*32 cpt1, cpt2, cpt3,operation
      character*32  cpset
      character*32 cmo
      character*10 elemtyp_name(nelmtypes)

C
      integer itest(nbitsmax),ibpos(nbitsmax+1)

C     lset  = .true. once this command has begun to make the set: when
C             it then stops early the set is left empty
      logical lset
      integer iop,iattr,irank,ivaltyp,ivaltypa,l
      integer icmpop_lg
      logical lcmpnum_lg,lhit
      external icmpop_lg,lcmpnum_lg
      character*32 cattyp,catrank,catlen,catint,catper,catio
 
      integer emask

      integer nextlun, iunit
C
      external shiftr,shiftl,compl
      integer shiftr,shiftl,compl
      pointer( ipmpary1 ,  mpary1(1000000) )
      pointer( ipmpary1 , xmpary1(1000000) )
      pointer( ipmpary4 ,  mpary4(1000000) )
      pointer( ipmpary4 , xmpary4(1000000) )
      pointer(iptmpwd, itmpwd(1000000))
      integer mpary1,mpary4,itmpwd
      real*8 xmpary1,xmpary4
      pointer (ipeltsetnames,eltsetnames)
      character*32 eltsetnames(*)
C
      pointer(ipiregno,iregno)
      pointer(ipisurfno,isurfno)
      integer iregno(ntlen),isurfno(ntlen)
C
       real*8 xv(10),yv(10),zv(10),volelm,eps,srchval,value,
     * xfac,xxlarge,xxsmall,xsmall,
     * xcntr,ycntr,zcntr
      integer ityp,ierror,npoints,length,icmotype,ipointi,ipointj,
     * icscode,i,j,it,ie,icnt,isetchg,len1,len2,ibitpos,ir,len3,
     * iprint,lenname,index,
     * ierr,ndup,nsetcnt,mask,imask,nmask,ict,k,
     * iunion,ipt1,iregck,npts,mask2,nmask2,
     * ilen,ivalue,lenop,number_of_eltsets,iotype
      integer nwd1,nwd2,ipos1,ipos2,iintrfce,nsets,iout,lout,itype,
     * lenmode,mpno,ierrw,nen,nef,nnf,inode,i1,
     * idebug, n_entry_per_line,
     * ntets
      integer ielm_invalid, nelm_invalid
      pointer(ipout,out)
      real*8 out(*),rout
      integer icharlnf
      real*8 alargenumber
      parameter (alargenumber=1.d+20)
C
C
C ######################################################################
C
C
      imask(i)=2**(i-1)
 
C
C ######################################################################
C
C
 
      isubname='esetnames'
      elemtyp_name(ifelmtet) = 'tets'
      elemtyp_name(ifelmpyr) = 'pyramids'
      elemtyp_name(ifelmpri) = 'prisms'
      elemtyp_name(ifelmhex) = 'hexes'
      elemtyp_name(ifelmhyb) = 'hybrids'
      elemtyp_name(ifelmply) = 'polygons'
      elemtyp_name(ifelmtri) = 'triangles'
      elemtyp_name(ifelmqud) = 'quads'

 
C
      ierror = 0
      lset=.false.
C
C     ******************************************************************
C
C  get mesh object
C
      call cmo_get_name(cmo,ierror)
      call cmo_get_attinfo('geom_name',cmo,iout,rout,geom_name,
     *                        ipout,lout,itype,ierror)
      call cmo_get_info('idebug',cmo,idebug,length,icmotype,ierror)
      call cmo_get_info('nnodes',cmo,
     *                  npoints,length,icmotype,ierror)
      call cmo_get_info('nelements',cmo,
     *                  ntets,length,icmotype,ierror)
      call cmo_get_info('isetwd',cmo,
     *                  ipisetwd,length,icmotype,ierror)
      call cmo_get_info('imt1',cmo,ipimt1,length,icmotype,ierror)
      call cmo_get_info('itp1',cmo,ipitp1,length,icmotype,ierror)
      call cmo_get_info('icr1',cmo,ipicr1,length,icmotype,ierror)
      call cmo_get_info('isn1',cmo,ipisn1,length,icmotype,ierror)
      call cmo_get_info('xic',cmo,ipxic,length,icmotype,ierror)
      call cmo_get_info('yic',cmo,ipyic,length,icmotype,ierror)
      call cmo_get_info('zic',cmo,ipzic,length,icmotype,ierror)
      call cmo_get_info('xtetwd',cmo,ipxtetwd,length,icmotype,ierror)
      call cmo_get_info('itetclr',cmo,
     *                  ipitetclr,length,icmotype,ierror)
      call cmo_get_info('itettyp',cmo,
     *                  ipitettyp,length,icmotype,ierror)
      call cmo_get_info('itetoff',cmo,
     *                  ipitetoff,length,icmotype,ierror)
      call cmo_get_info('itet',cmo,ipitet,length,icmotype,ierror)
      call cmo_get_info('ipointi',cmo,ipointi,length,icmotype,icscode)
      call cmo_get_info('ipointj',cmo,ipointj,length,icmotype,icscode)
      call cmo_get_info('number_of_eltsets',cmo,number_of_eltsets,
     *    length,icmotype,icscode)
C
C
      iprint=0
C
C     ALLOCATE SOME LOCAL MEMORY FOR THIS ROUTINE.
C
      length=max(npoints,ntets)
C
      if(length .le. 0)then
         write(logmess,'(a)')'WARNING: NO NODES, NO ELEMENTS'
         call writloga('default',0,logmess,0,ierr)
         write(logmess,'(a)')'WARNING: NO ACTION'
         call writloga('default',0,logmess,0,ierr)
         write(logmess,'(a)')'RETURN'
         call writloga('default',0,logmess,0,ierr)
         goto 9998
      endif
C      
      call mmgetblk('xmpary1',isubname,ipmpary1,length,2,icscode)
      call mmgetblk('xmpary4',isubname,ipmpary4,length,2,icscode)
      length=ntets
      call mmgetblk('itmpwd',isubname,iptmpwd,length,2,icscode)
C
C     ******************************************************************
C
C     SET CONSTANTS, NAME AND MODE
C
      xxlarge=alargenumber
      xxsmall=1.0e-20
      xsmall=1.0e-20
      ielm_invalid = 0
      nelm_invalid = 0
C
      name=cmsgin(2)
      lenname=icharlnf(name)
      if(nwds.lt.3) then
         write(logmess,9100) name(1:lenname)
         call writloga('default',1,logmess,1,ierr)
         ierror=1
         goto 9998
      endif
      mode=cmsgin(3)
      lenmode=icharlnf(mode)
      if ((name(1:lenname).eq.'0' .or. name(1:lenname).eq. ' ') .and.
     &    (mode(1:lenmode).eq.'0' .or. mode(1:lenmode).eq. ' ')) then
         mode='list'
      endif
C
C     ******************************************************************
C
      isetchg=0
      index=0
      call mmfindbk('eltsetnames',cmo,ipeltsetnames,ilen,icscode)
      do i=1,nbitsmax
        if(eltsetnames(i).eq.name) then
          index=i
          go to 12
        endif
      enddo
 
C     ******************************************************************
C
C     PROCESS THE 'LIST' and 'WRITE' MODE
C
  12  if ((mode(1:lenmode) .eq. 'list') .or.
     $    (mode(1:lenmode) .eq. 'write')) then
          if (mode(1:lenmode) .eq. 'write') then
             if ((msgtype(2).eq.3.and.cmsgin(2)(1:5).eq.'-def-') .or.
     *           (msgtype(2).eq.3.and.cmsgin(2)(1:5).eq.'-all-') .or.
     *           (msgtype(2).eq.3.and.cmsgin(2).eq.' ')) then
                  name = '-all-'
             endif
          endif
C
C        ---------------------------------------------------------------
C        IF NO NAME ENTERED, DISPLAY LIST OF ELTSET NAMES
C
         if ((msgtype(2).eq.1.and.imsgin(2).eq.0) .or.
     *       (msgtype(2).eq.3.and.cmsgin(2)(1:5).eq.'-def-') .or.
     *       (msgtype(2).eq.3.and.cmsgin(2).eq.' ') .or.
     *       (mode(1:lenmode) .eq. 'write')) then
            ierror=0
            icnt=0
            do 1 i=1,nbitsmax
               if (eltsetnames(i) .ne.' '.and.
     *             eltsetnames(i)(1:5).ne.'-def-')
     *                 icnt=i
    1       continue
            write(logmess,6000) icnt
 6000       format(' THERE ARE ',i2,' ELTSETS DEFINED')
            call writloga('default',1,logmess,0,ierr)
            if (icnt .eq. 0) go to 9998
            do 2 i=1,icnt,2
               write(logmess,6001) (eltsetnames(j),j=i,min0(i+1,icnt))
 6001          format(2(2x,a32))
               call writloga('default',0,logmess,0,ierr)
    2       continue
            if(mode(1:lenmode) .eq. 'list') then
               go to 9998
            elseif(mode(1:lenmode) .eq. 'write') then
C              Make sure that the element set actually exists
               icnt=0
               do 3 i=1,nbitsmax
                  len2=icharlnf(eltsetnames(i))
                  len1=max(lenname,len2)
                  if (name(1:len1) .eq. eltsetnames(i)(1:len1)) icnt=i
    3          continue
               if (name(1:5) .eq. '-all-') then
                   go to 9997
               elseif (icnt .eq. 0) then
                   write(logmess, 1005) name
                   call writloga('default',1,logmess,1,ierr)
                   go to 9998
               else
                   go to 9997
               endif
            endif
C
C        ---------------------------------------------------------------
C        IF NAME ENTERED, CHECK THAT IT EXISTS
C
         else
            icnt=0
            do 5 i=1,nbitsmax
               len2=icharlnf(eltsetnames(i))
               len1=max(lenname,len2)
               if (name(1:len1) .eq. eltsetnames(i)(1:len1)) icnt=i
    5       continue
            if (icnt .eq. 0) then
               write(logmess,1005) name
               call writloga('default',1,logmess,1,ierr)
               go to 9998
            else
               iprint=1
               ierror=0
               go to 9997
            endif
         endif
      endif
C
C     ******************************************************************
C
C     CHECK TO SEE IF THE NAME HAS ALREADY BEEN USED AND SET THE
C     BIT POSITION.
C
      if(msgtype(2).ne.3.or.msgtype(3).ne.3) then
         write(logmess,9101)
         call writloga('default',1,logmess,1,ierr)
         ierror=1
         goto 9998
      endif
      do i=1,nbitsmax
         len2=icharlnf(eltsetnames(i))
         len1=max(lenname,len2)
         itest(i)=0
         if(name(1:len1).eq.eltsetnames(i)(1:len1)) itest(i)=i
      enddo
      call kmprsn(nbitsmax,itest,1,itest,1,itest,1,ndup)
      nsetcnt=0
      if(ndup.eq.0) then
C        a set that does not exist can not be deleted; stop here, so
C        that its name does not take one of the places
         if(mode(1:lenmode).eq.'delete') then
            write(logmess,1005) name
            call writloga('default',1,logmess,1,ierr)
            ierror=1
            goto 9998
         endif
         do 15 i=1,nbitsmax
            if(eltsetnames(i).eq.' '.or.eltsetnames(i)(1:5).eq.'-def-')
     *       then
               nsetcnt=i
               goto 16
            endif
 15      continue
 16      continue
         ibitpos=nsetcnt
C        nsetcnt is still 0 when no place is free
         if(nsetcnt.gt.nbitsmax.or.nsetcnt.le.0) then
            write(logmess,1000) nbitsmax
            call writloga('default',1,logmess,0,ierr)
            write(logmess,1004) name(1:icharlnf(name))
            call writloga('default',0,logmess,0,ierr)
            write(logmess,1006)
            call writloga('default',0,logmess,1,ierr)
            ierror=1
            goto 9998
         endif
         if(nsetcnt.le.0) nsetcnt=1
         isetchg=isetchg+1
         eltsetnames(nsetcnt)=name(1:lenname)
         number_of_eltsets=number_of_eltsets+1
      else
         ibitpos=itest(1)
      endif
      mask=imask(ibitpos)
      nmask=not(mask)
C
C     ******************************************************************
C
C     SAVE OLD DATA AND ZERO OUT THE ELEMENT SET.
C     itmpwd holds the bits of all the other sets, and the bit of this
C     set is 0 at every cell: the new set is always made from nothing.
C     xtetwd keeps the old members until the end, because the set can be
C     used in its own definition (eltset/e/union/e f). So every option
C     below adds the cells it finds to itmpwd and goes to 9996.
C
      do 30 i=1,ntets
         itmpwd(i)=iand(xtetwd(i),nmask)
 30   continue
      lset=.true.
C     PROCESS THE 'UNION' AND 'INTER' (OR INTERSECTION) MODE.
C
      if(mode(1:lenmode).eq.'union' .or.
     *   mode(1:lenmode).eq.'inter' .or.
     *   mode(1:lenmode).eq.'not') then
         nsets=nwds-3
         if(nsets.le.0.or.nsets.gt.nbitsmax) then
            write(logmess,9102) mode(1:lenmode),nbitsmax
            call writloga('default',1,logmess,1,ierr)
            ierror=1
            goto 9998
         endif
C
C        ...............................................................
C        READ IN THE NAMES OF THE SETS TO BE UNIONED AND CHECK TO
C        SEE IF ANY OF THESE MATCH THE NEW SET'S NAME.
C
         ict=0
         do 50 i=1,nsets
            ict=ict+1
            names(ict)=cmsgin(ict+3)
 50      continue
C
C        ...............................................................
C        FIND THE BIT POSITIONS OF THE SETS TO BE OPERATED ON.
C
         do 70 i=1,nsets
            do 60 j=1,nbitsmax
               len1=icharlnf(eltsetnames(j))
               len2=icharlnf(names(i))
               len1=max(len1,len2)
               itest(j)=0
               if(eltsetnames(j)(1:len1).eq.names(i)(1:len1)) itest(j)=j
 60         continue
            call kmprsn(nbitsmax,itest,1,itest,1,itest,1,ndup)
            if(ndup.eq.0) then
               write(logmess,1005) names(i)
               call writloga('default',1,logmess,1,ierr)
               ierror=1
               goto 9998
            endif
            ibpos(i)=itest(1)
            ibpos(i+1)=itest(1)
 70      continue
C
C        ,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,
C        Perform the 'union' operation.
C
         if(mode(1:lenmode).eq.'union') then
            ipos1=ibpos(1)
            ipos2=ibpos(2)
            do 80 j=1,ntets
               nwd1=shiftr(iand(xtetwd(j),imask(ipos1)),ipos1-1)
               nwd2=shiftr(iand(xtetwd(j),imask(ipos2)),ipos2-1)
               iunion=shiftl(ior(nwd1,nwd2),ibitpos-1)
               itmpwd(j)=ior(iand(xtetwd(j),nmask),iunion)
 80         continue
            ipos1=ibitpos
            do 100 i=3,nsets
               ipos2=ibpos(i)
               do 90 j=1,ntets
                  nwd1=shiftr(iand(itmpwd(j),imask(ipos1)),ipos1-1)
                  nwd2=shiftr(iand(xtetwd(j),imask(ipos2)),ipos2-1)
                  iunion=shiftl(ior(nwd1,nwd2),ibitpos-1)
                  itmpwd(j)=ior(iand(itmpwd(j),nmask),iunion)
 90            continue
 100        continue
C
C        ,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,
C        Perform the 'intersection' operation.
C
         elseif(mode(1:lenmode).eq.'inter') then
            ipos1=ibpos(1)
            ipos2=ibpos(2)
            do 110 j=1,ntets
               nwd1=shiftr(iand(xtetwd(j),imask(ipos1)),ipos1-1)
               nwd2=shiftr(iand(xtetwd(j),imask(ipos2)),ipos2-1)
               iintrfce=shiftl(iand(nwd1,nwd2),ibitpos-1)
               itmpwd(j)=ior(iand(xtetwd(j),nmask),iintrfce)
 110        continue
            ipos1=ibitpos
            do 130 i=3,nsets
               ipos2=ibpos(i)
               do 120 j=1,ntets
                  nwd1=shiftr(iand(itmpwd(j),imask(ipos1)),ipos1-1)
                  nwd2=shiftr(iand(xtetwd(j),imask(ipos2)),ipos2-1)
  
                  iintrfce=shiftl(iand(nwd1,nwd2),ibitpos-1)
                  itmpwd(j)=ior(iand(itmpwd(j),nmask),iintrfce)
 120           continue
 130        continue
C
C        ,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,
C        Perform the 'not' operation.
C
         elseif(mode(1:lenmode).eq.'not') then
            if(nsets.eq.1) then
               ipos1=ibpos(1)
               do 145 j=1,ntets
                  nwd1=shiftr(iand(xtetwd(j),imask(ipos1)),ipos1-1)
C                 iand( ,1) keeps one bit: without it not() also sets
C                 the bits of all the sets made after this one
                  iintrfce=shiftl(iand(not(nwd1),1),ibitpos-1)
                  itmpwd(j)=ior(iand(xtetwd(j),nmask),iintrfce)
  145          continue
            elseif(nsets.gt.1) then
               ipos1=ibpos(1)
               ipos2=ibpos(2)
               do 140 j=1,ntets
                  nwd1=shiftr(iand(xtetwd(j),imask(ipos1)),ipos1-1)
                  nwd2=shiftr(iand(xtetwd(j),imask(ipos2)),ipos2-1)
                  iintrfce=shiftl(iand(nwd1,not(nwd2)),ibitpos-1)
                  itmpwd(j)=ior(iand(xtetwd(j),nmask),iintrfce)
 140           continue
               ipos1=ibitpos
               do 160 i=3,nsets
                  ipos2=ibpos(i)
                  do 150 j=1,ntets
                     nwd1=shiftr(iand(itmpwd(j),imask(ipos1)),ipos1-1)
                     nwd2=shiftr(iand(xtetwd(j),imask(ipos2)),ipos2-1)
                     iintrfce=shiftl(iand(nwd1,not(nwd2)),ibitpos-1)
                     itmpwd(j)=ior(iand(itmpwd(j),nmask),iintrfce)
 150              continue
 160           continue
            endif
         else
            goto 9998
         endif
         ierror=0
         goto 9996
      endif
C
C     __________________________________________________________________
C
C     PROCESS THE 'EXCLUSIVE/INCLUSIVE/FACE' MODE.
C
      if(mode(1:lenmode).eq.'inclusive'   .or.
     *   mode(1:lenmode).eq.'face'        .or.
     *   mode(1:lenmode).eq.'exclusive' ) then
         if(nwds.lt.6) then
            write(logmess,"('Error in eltset command - no point set')")
            call writloga('default',1,logmess,1,ierrw)
            ierror=1
            go to 9998
         endif
         if(msgtype(6).eq.3) then
            cpset=cmsgin(6)
            call pntlimc('pset','get',cpset,ipmpary4,mpno,
     *                   npoints,isetwd,itp1)
      elseif (msgtype(6).eq.1) then
         call pntlimn(imsgin(4),imsgin(5),imsgin(6),ipmpary4,mpno,
     *                 npoints,isetwd,itp1)
      else
         write(logmess,"('Error in eltset command - no point set')")
         call writloga('default',1,logmess,1,ierrw)
         ierror=1
         go to 9998
      endif
C        no vertices: the set of cells is empty
         if (mpno .le. 0) goto 9996
         do i=1,npoints
           mpary1(i)=0
         enddo
         do i=1,mpno
           mpary1(mpary4(i))=1
         enddo
C loop through tets looking for nodes that belong to pset
      if(mode(1:lenmode).eq.'inclusive'    .or.
     *   mode(1:lenmode).eq.'exclusive' ) then
         do i=1,ntets
            nen=nelmnen(itettyp(i))
            emask=0
            do j=1,nen
               inode=itet(itetoff(i)+j)
               if(mpary1(inode).eq.1) then
                  if(mode(1:lenmode).eq.'inclusive')
     *                itmpwd(i)=ior(itmpwd(i),mask)
                  if(mode(1:lenmode).eq.'exclusive') then
                     if(j.eq.1) emask=1
                     if(j.gt.1.and.j.lt.nen) emask=emask+1
                     if(j.eq.nen.and.emask.eq.nen-1)
     *                     itmpwd(i)=ior(itmpwd(i),mask)
                  endif
               endif
            enddo
         enddo
      elseif(mode(1:lenmode).eq.'face') then
C
C     To loop through all the nodes, k, of all elements in the mesh by faces
C     looking for elements that have all nodes of a face members of the pset.
C
      do ie=1,ntets
        nef = nelmnef(itettyp(ie))
        do i=1,nef
          nnf = ielmface0(i,itettyp(ie))
          emask=0
          do j=1,nnf
            inode=itet(itetoff(ie) + ielmface1(j,i,itettyp(ie)))
            if(mpary1(inode).eq.1) then
                if(j.eq.1) emask=1
                if(j.gt.1.and.j.lt.nnf) emask=emask+1
                if(j.eq.nnf.and.emask.eq.nnf-1)
     *                     itmpwd(ie)=ior(itmpwd(ie),mask)
            endif
          enddo
        enddo
      enddo
      endif
      go to 9996
      endif
C     __________________________________________________________________
C
C     PROCESS 'DELETE' MODE
C
      if (mode(1:lenmode) .eq. 'delete') then
C
C        ...............................................................
C        SEE IF THE SET EXISTS
C
         if (ndup .eq. 0) then
            write(logmess,1005) name
            call writloga('default',1,logmess,1,ierr)
            goto 9998
         endif
C
C        ...............................................................
C        FIND LAST SET
C
         icnt=0
         do 410 i=1,nbitsmax
            if (eltsetnames(i)(1:1).ne.' '.and.
     *          eltsetnames(i)(1:5).ne.'-def-')
     *                  icnt=i
  410    continue
C
C        ...............................................................
C        GET THE LIST OF POINTS FOR THE LAST SET
C
         cpt1='esetnames'
         cpt2='get'
         cpt3=eltsetnames(icnt)
         mpno=ntets
         call eltlimc(cpt1,cpt2,cpt3,ipmpary1,mpno,
     *                ntets,xtetwd)
 
C
C        ...............................................................
C        SET POINTS FOR LAST SET TO CURRENT SET
C
         do 420 i=1,mpno
            i1=mpary1(i)
            itmpwd(i1)=ior(itmpwd(i1),mask)
 420     continue
         isetchg=isetchg+1
         eltsetnames(ibitpos)=eltsetnames(icnt)
C
C        ...............................................................
C        ZERO OUT LAST POINT SET
C
         mask2=imask(icnt)
         nmask2=not(mask2)
         do 430 i=1,ntets
            xtetwd(i)=iand(itmpwd(i),nmask2)
 430     continue
         isetchg=isetchg+1
         eltsetnames(icnt)='-def-'
C
         write(logmess,6020) name
 6020    format(' ELTSET ',a32,' DELETED')
         call writloga('default',1,logmess,1,ierrw)
         ierror=0
C        the set is gone, there is nothing to empty at 9998
         lset=.false.
         go to 9998
      endif
C     _______________________________________________________________
C   PROCESS MREGION ELTSET COMMAND
C
      if(mode(1:lenmode).eq.'mregion') then
         iregnam=cmsgin(4)
C
C   GET REGION INFORMATION
C
         call mmfindbk('cmregs',geom_name,ipcmregs,length,ierror)
C        ...............................................................
C        CHECK THAT THIS REGION EXISTS
C
         do ir=1,nmregs
            len1=icharlnf(iregnam)
            len2=icharlnf(cmregs(ir))
            len3=max(len1,len2)
            if (cmregs(ir)(1:len3).eq.iregnam(1:len3).and.
     *             len1.eq.len2) then
               iregck=ir
               go to 405
            endif
         enddo
         ierror=1
         write(logmess,9001) iregnam(1:icharlnf(iregnam))
 9001    format('  ERROR - MREGION ',a,' DOES NOT EXIST')
         call writloga('default',1,logmess,1,ierr)
         go to 9998
C        ...............................................................
C        GET THE SEARCH RANGE.
C
 405     call get_epsilon('epsilonl', srchval)
C           ............................................................
C           MREGION DATA AVAILABLE TO SET TETRAHEDRAL MATERIAL INDEX.
C
         length=6*ntets
         call mmgetblk('xcntr1',isubname,ipxcntr1,length,2,icscode)
         call mmgetblk('ycntr1',isubname,ipycntr1,length,2,icscode)
         call mmgetblk('zcntr1',isubname,ipzcntr1,length,2,icscode)
         call mmgetblk('iregno',isubname,ipiregno,length,2,icscode)
         call mmgetblk('isurfno',isubname,ipisurfno,length,2,icscode)
C
         npts=0
         do it = 1,ntets
C
                  xcntr=0.0
                  ycntr=0.0
                  zcntr=0.0
                  nen=nelmnen(itettyp(it))
                  do j=1,nelmnen(itettyp(it))
                     i1=itet(itetoff(it)+j)
                     xcntr=xcntr+xic(i1)
                     ycntr=ycntr+yic(i1)
                     zcntr=zcntr+zic(i1)
                  enddo
                  xfac=1.0/real(nen)
                  npts=npts+1
                  xcntr1(npts)=xfac*xcntr
                  ycntr1(npts)=xfac*ycntr
                  zcntr1(npts)=xfac*zcntr
C
         enddo
C        ...............................................................
C        CALL getregv TO FIND THE REGIONS THE POINTS LIE IN
C
         call getregv1(xcntr1,ycntr1,zcntr1,itp1,npts,srchval,
     &                'mregion',0,cmo,
     &                iregno,isurfno,
     &                ierr)
C
         do it=1,ntets
            if(iregno(it).eq.iregck) itmpwd(it)=
     *              ior(itmpwd(it),mask)
         enddo
         go to 9996
      endif
C   PROCESS REGION ELTSET COMMAND
      if(mode(1:lenmode).eq.'region') then
         iregnam=cmsgin(4)
         call mmfindbk('cregs',geom_name,ipcregs,length,ierror)
C
C        ...............................................................
C        CHECK THAT THIS REGION EXISTS
C
         do ir=1,nregs
            len1=icharlnf(iregnam)
            len2=icharlnf(cregs(ir))
            len3=max(len1,len2)
            if (cregs(ir)(1:len3).eq.iregnam(1:len3).and.
     *             len1.eq.len2) then
               iregck=ir
               go to 305
            endif
         enddo
         ierror=1
         write(logmess,9000) iregnam(1:icharlnf(iregnam))
 9000    format('  ERROR - REGION ',a,' DOES NOT EXIST')
         call writloga('default',1,logmess,1,ierr)
         go to 9998
C        ...............................................................
C        GET THE SEARCH RANGE.
C
 305     call get_epsilon('epsilonl', srchval)
c
c  get temporary memory
c
         length=6*ntets
         call mmgetblk('xcntr1',isubname,ipxcntr1,length,2,icscode)
         call mmgetblk('ycntr1',isubname,ipycntr1,length,2,icscode)
         call mmgetblk('zcntr1',isubname,ipzcntr1,length,2,icscode)
         call mmgetblk('iregno',isubname,ipiregno,length,2,icscode)
         call mmgetblk('isurfno',isubname,ipisurfno,length,2,icscode)
C
         npts=0
         do it = 1,ntets
C
                  xcntr=0.0
                  ycntr=0.0
                  zcntr=0.0
                  nen=nelmnen(itettyp(it))
                  do j=1,nelmnen(itettyp(it))
                     i1=itet(itetoff(it)+j)
                     xcntr=xcntr+xic(i1)
                     ycntr=ycntr+yic(i1)
                     zcntr=zcntr+zic(i1)
                  enddo
                  xfac=1.0/real(nen)
                  npts=npts+1
                  xcntr1(npts)=xfac*xcntr
                  ycntr1(npts)=xfac*ycntr
                  zcntr1(npts)=xfac*zcntr
C
         enddo
C
C        ...............................................................
C        CALL getregv TO FIND THE REGIONS THE POINTS LIE IN
C
         call tstregv(xcntr1,ycntr1,zcntr1,npts,srchval,
     &                    iregnam,iregno,
     &                    ierr)
C
         do it=1,ntets
            if(iregno(it).eq.1) itmpwd(it)=
     *              ior(itmpwd(it),mask)
         enddo
         go to 9996
 
      endif
C
C     READ THE TEST AND THE VALUE of the options volume, aspect and
C     attribute name:
C     iop     = number of the test (eq, ne, lt, le, gt, ge = 1 to 6)
C     ivaltyp = 1 value is the integer ivalue, 2 the real value,
C               3 the name of a region (attribute itetclr)
C
      iop=0
      operation=' '
      if(nwds.ge.4) then
         if(msgtype(4).eq.3) operation=cmsgin(4)
         iop=icmpop_lg(operation)
      endif
      lenop=icharlnf(operation)
      ivalue=0
      value=0.d0
      ivaltyp=0
      if(nwds.ge.5) ivaltyp=msgtype(5)
      if(ivaltyp.eq.1) then
         ivalue=imsgin(5)
         value=dble(ivalue)
      elseif(ivaltyp.eq.2) then
         value=xmsgin(5)
      endif
      if(mode(1:lenmode).eq.'volume'.or.
     *   mode(1:lenmode).eq.'aspect') then
         if(iop.eq.0) then
            write(logmess,9104) operation(1:lenop)
            call writloga('default',1,logmess,1,ierrw)
            ierror=1
            go to 9998
         endif
         if(ivaltyp.ne.1.and.ivaltyp.ne.2) then
            write(logmess,9109) mode(1:lenmode)
            call writloga('default',1,logmess,1,ierrw)
            ierror=1
            go to 9998
         endif
      endif
C
C   PROCESS VOLUME ELTSET COMMAND
C
      if(mode(1:lenmode).eq.'volume') then
         do it=1,ntets
            ityp=itettyp(it)
            do j=1,nelmnen(ityp)
               xv(j)=xic(itet(itetoff(it)+j))
               yv(j)=yic(itet(itetoff(it)+j))
               zv(j)=zic(itet(itetoff(it)+j))
            enddo
            call volume_element(ityp,xv,yv,zv,volelm)
            if (lcmpnum_lg(iop,2,0,volelm,2,0,value))
     *         itmpwd(it)=ior(itmpwd(it),mask)
         enddo
         go to 9996
      endif
C
C   PROCESS ASPECT ELTSET COMMAND
C
      if(mode(1:lenmode).eq.'aspect') then
         ict=0
         do it=1,ntets
            ityp=itettyp(it)
            do j=1,nelmnen(ityp)
               xv(j)=xic(itet(itetoff(it)+j))
               yv(j)=yic(itet(itetoff(it)+j))
               zv(j)=zic(itet(itetoff(it)+j))
            enddo

C           protect the routine against invalid element types
            if (ityp.eq.ifelmtet .or. ityp.eq.ifelmtri .or.
     *       ityp.eq.ifelmhex .or. ityp.eq.ifelmqud ) then

              call aratio_element(ityp,xv,yv,zv,volelm,eps)

              if (lcmpnum_lg(iop,2,0,volelm,2,0,value))
     *           itmpwd(it)=ior(itmpwd(it),mask)

            else
                volelm = -1. 
                nelm_invalid = nelm_invalid + 1
                ielm_invalid = ityp
            endif
         enddo

         if (nelm_invalid .gt. 0) then
            write (logmess ,'(a,a)')
     >       "Warning: No aspect ratio for invalid element type: ",
     >      elemtyp_name(ielm_invalid)
            call writloga('default',0,logmess ,0,ierrw)

            write(logmess ,'(a,i14)')
     >      "Warning: Number of invalid elements: ", nelm_invalid
            call writloga('default',0,logmess ,0,ierrw)
         endif
         go to 9996
      endif
 
C
C     PROCESS THE attribute name MODE.
C
C     The word must be the name of an attribute with a value for every
C     cell.
C
      call cmo_get_attparam(mode,cmo,iattr,cattyp,catrank,
     *   catlen,catint,catper,catio,ierr)
      if(ierr.ne.0) then
         write(logmess,9108) mode(1:lenmode)
         call writloga('default',1,logmess,1,ierrw)
         ierror=1
         go to 9998
      endif
      call cmo_get_length(mode,cmo,ilen,irank,ierr)
      if(ilen.lt.ntets.or.catlen(1:6).eq.'nnodes') then
         write(logmess,9106) mode(1:lenmode),catlen(1:icharlnf(catlen))
         call writloga('default',1,logmess,1,ierrw)
         ierror=1
         go to 9998
      endif
      if(iop.eq.0) then
         write(logmess,9104) operation(1:lenop)
         call writloga('default',1,logmess,1,ierrw)
         ierror=1
         go to 9998
      endif
      call mmgetpr(mode,cmo,ipattribute,icscode)
      call mmgettyp(ipattribute,ivaltypa,icscode)
C
C     Test for case where attribute is longer than nelements.
C     This would be non-standard but not an automatic error.
C     Test and issue a warning.
C
      if(ilen.ne.ntets) then
         write(logmess,"('WARNING ELTSET: Attribute ',a)")
     *      mode(1:lenmode)
         call writloga('default',0,logmess,0,ierrw)
         write(logmess,"('WARNING ELTSET: length= ',i10)")ilen
         call writloga('default',0,logmess,0,ierrw)
         write(logmess,"('WARNING ELTSET: NELEMENTS = ',i10)") ntets
         call writloga('default',0,logmess,0,ierrw)
         write(logmess,"('WARNING ELTSET: eltset will still be created')
     *           ") 
         call writloga('default',0,logmess,1,ierrw)
      endif
C
C     The value is a name: use the material number of the mregion with
C     this name, or else of the region with this name.
C
      if(ivaltyp.eq.3) then
         iregnam=cmsgin(5)
         iregck=0
         call mmfindbk('matregs',geom_name,ipmatregs,length,ierr)
         call mmfindbk('cmregs',geom_name,ipcmregs,length,ierr)
         do ir=1,nmregs
            if(iregck.eq.0.and.cmregs(ir).eq.iregnam) iregck=ir
         enddo
         if(iregck.eq.0) then
            call mmfindbk('cregs',geom_name,ipcregs,length,ierr)
            do ir=1,min(nregs,nmregs)
               if(iregck.eq.0.and.cregs(ir).eq.iregnam) iregck=ir
            enddo
         endif
         if(iregck.eq.0) then
            write(logmess,9110) iregnam(1:icharlnf(iregnam))
            call writloga('default',1,logmess,1,ierrw)
            ierror=1
            go to 9998
         endif
         ivalue=matregs(iregck)
         ivaltyp=1
      endif
      if((ivaltyp.ne.1.and.ivaltyp.ne.2).or.
     *   (ivaltypa.ne.1.and.ivaltypa.ne.2)) then
         write(logmess,9109) mode(1:lenmode)
         call writloga('default',1,logmess,1,ierrw)
         ierror=1
         go to 9998
      endif
C
C     A cell is in the set when the test is true for its value, or for
C     at least one of the values of an attribute of rank > 1.
C     The attribute is read as what it is, integer or real; the value can
C     be written either way (3 or 3.0).
C
      do it=1,ntets
         do l=1,irank
            i=(it-1)*irank+l
            if(ivaltypa.eq.1) then
               lhit=lcmpnum_lg(iop,ivaltypa,iattribute(i),0.d0,
     *                             ivaltyp,ivalue,value)
            else
               lhit=lcmpnum_lg(iop,ivaltypa,0,attribute(i),
     *                             ivaltyp,ivalue,value)
            endif
            if(lhit) itmpwd(it)=ior(itmpwd(it),mask)
         enddo
      enddo
      go to 9996
C
C     ******************************************************************
C
C     PLACE TEMP. DATA INTO SETWORD.
C
 9996 do 490 i=1,ntets
         xtetwd(i)=itmpwd(i)
  490 continue
      lset=.false.
C
C     ******************************************************************
C
C     PRINT OUT ELTSET INFO.
C
 9997 continue

      if(mode(1:lenmode) .ne. 'write') then
      cpt1='esetnames'
      cpt2='get'
      cpt3=name
      mpno=ntets
      call eltlimc(cpt1,cpt2,cpt3,ipmpary1,mpno,
     *             ntets,xtetwd)
 
      write(logmess,6010) name,mpno
 6010 format(' THE ELTSET ',a32,' HAS ',i10,' ELEMENTS')
      call writloga('default',1,logmess,0,ierr)
      if(idebug.ge.1.or.iprint.eq.1) then
      n_entry_per_line = 8
        do 500 i=1,mpno,n_entry_per_line
           write(logmess,6011)
     *     (mpary1(j),j=i,min0(i-1+n_entry_per_line,mpno))
 6011      format(2x,8(i8,1x))
           if (iprint .eq. 0)
     *       call writloga('bat',0,logmess,0,ierr)
           if (iprint .eq. 1)
     *       call writloga('default',0,logmess,0,ierr)
  500   continue
      endif
C     ******************************************************************
C     Write eltset info to a file.
C
      elseif(mode(1:lenmode) .eq. 'write') then
      icnt = 1
 
C
C     Output eltset lists
C
      do j=1,nbitsmax
        if((name(1:5) .eq. '-all-') .and.
     *     (eltsetnames(j) .ne.' ')   .and.
     *     (eltsetnames(j)(1:5) .ne. '-def-'))then
           index = j
           iprint = 1
        elseif(eltsetnames(j).eq.name) then
          index=j
          iprint = 1
        else
          iprint = 0
       endif

      if(iprint .eq. 1)then
         call token_full_lg(4,cmsgin(4),file_name,lenf_tok)
         if (name(1:5) .eq. '-all-') then
             file_name = file_name(1:icharlnf(file_name)) // '_' //
     *          eltsetnames(j)(1:icharlnf(eltsetnames(j)))
         endif
         lenname = icharlnf(file_name)

         lenname = icharlnf(file_name)
         if(file_name(lenname-7:lenname) .ne. '.cellset') then
             file_name = file_name(1:lenname) // '.cellset'
             lenname = lenname + 8
             write(logmess,'(a)')
     *           'ELTSET: Appended .cellset to the file name'
             call writloga('default',0,logmess,0,ierr)
         endif
C    
C        Open file for eltset output.
C    
         iunit = nextlun()

         write(logmess,7007)name(1:icharlnf(name)),icnt
 7007    format('ELTSET: OUTPUT ',a,'  ',i3,' ELTSETS TO FILE ')
         call writloga('default',0,logmess,0,ierr)
         if ((msgtype(5).eq.3.and.cmsgin(5)(1:5).eq.'ascii') .or.
     *        (msgtype(5).eq.3.and.cmsgin(5)(1:5).eq.'-def-') .or.
     *        (nwds .eq. 4)                                   .or.
     *        (msgtype(5).eq.3.and.cmsgin(5).eq.' ')) then
            open(unit=iunit, file = file_name, form = 'formatted')
            iotype = 1
         elseif(msgtype(5).eq.3.and.cmsgin(5)(1:6).eq.'binary') then
            open(unit=iunit, file = file_name, form = 'unformatted')
            iotype = 0
         endif

      if(iotype .eq. 1)then
      write(iunit,7005) 'eltset ascii',icnt
 7005 format(a,i10)
      elseif(iotype .eq. 0)then
      write(iunit) 'eltset unformatted',icnt
      endif
      
      cpt1='esetnames'
      cpt2='get'
      cpt3=eltsetnames(index)
      mpno=ntets
      call eltlimc(cpt1,cpt2,cpt3,ipmpary1,mpno,
     *             ntets,xtetwd)
 
      if(iotype .eq. 1)then
         write(iunit,7010) 
     1      eltsetnames(index)(1:icharlnf(eltsetnames(index))),
     2      index,mpno
 7010    format(a,i5,1x,i10)
         n_entry_per_line = 10
         do  i=1,mpno,n_entry_per_line
          write(iunit,7011)
     *     (mpary1(k),k=i,min0(i-1+n_entry_per_line,mpno))
 7011      format(10(i10,1x))
        enddo
      elseif(iotype .eq. 0)then
         write(iunit) eltsetnames(index)(1:32),index,mpno
         write(iunit) ( mpary1(k),k=1,mpno )
      endif
 
      close(iunit)
      endif
      enddo
      endif

C
C     ******************************************************************
C
C     RELEASE THE LOCAL MEMORY ALLOCATED FOR THIS ROUTINE.
C
 9998 continue
C
C     The command stopped before the new set was made (ERROR): the set is
C     empty, its old members are not kept.
C
      if(lset) then
         do i=1,ntets
            xtetwd(i)=iand(xtetwd(i),nmask)
         enddo
      endif
C     ******************************************************************
C
      call mmrelprt(isubname,icscode)
C
C     ******************************************************************
C
 1000 format ('ERROR - THE NUMBER OF ELTSETS EXCEEDS ',i4)
 1004 format('ERROR - the eltset ',a,' is not made.')
 1005 format(' ERROR - THE NAME ',2x,a32,2x,' DOES NOT EXIST !')
 1006 format('Remove a set no longer needed with: eltset/name/delete')
 9100 format('ERROR ELTSET: no option after the name ',a)
 9101 format('ERROR ELTSET: the name and the option must be words')
 9102 format('ERROR ELTSET: ',a,' needs from 1 to',i3,' names of sets')
 9104 format('ERROR ELTSET: unknown test ',a,
     *       ': use eq, ne, lt, le, gt or ge')
 9106 format('ERROR ELTSET: ',a,' is not a cell attribute, length ',a)
 9108 format('ERROR ELTSET: no option and no attribute ',a)
 9109 format('ERROR ELTSET: ',a,' needs a number to compare with')
 9110 format('ERROR ELTSET: there is no mregion or region ',a)
C
C
C     ******************************************************************
C
C     SET UP THE CFT IMMUNE STATEMENT FOR DDT.
C
      goto 9999
 9999 continue
C
      return
      end
C
C#######################################################################
C
      integer function icmpop_lg(word)
C
C     PURPOSE - number of the test that a word stands for
C     INPUT   - word: eq, ne (or neq), lt, le, gt or ge, small letters
C                     or capitals
C     OUTPUT  - 1, 2, 3, 4, 5, 6 in that order; 0 for any other word
C     Used by pset and eltset.
C
      implicit none
      character*(*) word
      icmpop_lg=0
      if(word.eq.'eq'.or.word.eq.'EQ') icmpop_lg=1
      if(word.eq.'ne'.or.word.eq.'NE') icmpop_lg=2
      if(word.eq.'neq'.or.word.eq.'NEQ') icmpop_lg=2
      if(word.eq.'lt'.or.word.eq.'LT') icmpop_lg=3
      if(word.eq.'le'.or.word.eq.'LE') icmpop_lg=4
      if(word.eq.'gt'.or.word.eq.'GT') icmpop_lg=5
      if(word.eq.'ge'.or.word.eq.'GE') icmpop_lg=6
      return
      end
C
C#######################################################################
C
      logical function lcmpnum_lg(iop,itya,ia,ra,ityv,iv,rv)
C
C     PURPOSE - compare the value of an attribute with a given value
C     INPUT   - iop:  number of the test, from icmpop_lg
C               itya: 1 the attribute is the integer ia, 2 the real ra
C               ityv: 1 the value is the integer iv, 2 the real rv
C     OUTPUT  - .true. when  attribute test value  is true
C     Two integers are compared as integers, anything else as reals, so
C     3 and 3.0 give the same answer. Used by pset and eltset.
C
      implicit none
      integer iop,itya,ia,ityv,iv
      real*8 ra,rv,a,v
      logical llt,leq,lgt
      if(itya.eq.1.and.ityv.eq.1) then
         llt=ia.lt.iv
         leq=ia.eq.iv
         lgt=ia.gt.iv
      else
         a=ra
         if(itya.eq.1) a=dble(ia)
         v=rv
         if(ityv.eq.1) v=dble(iv)
         llt=a.lt.v
         leq=a.eq.v
         lgt=a.gt.v
      endif
      lcmpnum_lg=.false.
      if(iop.eq.1) lcmpnum_lg=leq
      if(iop.eq.2) lcmpnum_lg=.not.leq
      if(iop.eq.3) lcmpnum_lg=llt
      if(iop.eq.4) lcmpnum_lg=llt.or.leq
      if(iop.eq.5) lcmpnum_lg=lgt
      if(iop.eq.6) lcmpnum_lg=lgt.or.leq
      return
      end
