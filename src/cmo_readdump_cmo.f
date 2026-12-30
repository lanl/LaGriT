      subroutine cmo_readdump_cmo(cmo_name,iunit,iomode,ierror)
      implicit none
c
c#######################################################################
c
c     purpose -
c
c        this routine reads a mesh object from iunit - is activated
c        by the read/lagrit command
c
c             ..........................................................
c
c     input arguments -
c
C        cmoname - name of mesh object
C        iunit   - unit number of file to read
C
c     output arguments -
c
C        ierror - Error Return Code (==0 ==> OK, <>0 ==> Error)
c
c     change history -
C
C   $Log: cmo_readdump_cmo.f,v $
C   Revision 2.00  2007/11/05 19:45:49  spchu
C   Import to CVS
C
CPVCS    
CPVCS       Rev 1.6   07 Oct 2003 16:05:30   dcg
CPVCS    define cfield as a character*32 field
CPVCS
CPVCS       Rev 1.5   28 Mar 2000 14:09:02   dcg
CPVCS    No change.
CPVCS
CPVCS       Rev 1.4   Mon Mar 13 15:58:18 2000   dcg
CPVCS    really  get rid of length in call to cmo_set_attinfo
CPVCS
CPVCS       Rev 1.3   Thu Feb 17 15:14:36 2000   dcg
CPVCS    get rid of length in call to cmo_set_attinfo (probably a compiler bug)
CPVCS
CPVCS       Rev 1.2   07 Feb 2000 16:53:34   dcg
CPVCS
CPVCS       Rev 1.4   Fri Nov 05 13:27:02 1999   dcg
CPVCS    remove dictionary dependencies
CPVCS
CPVCS       Rev 1.3   Thu Aug 05 16:40:18 1999   dcg
CPVCS    allow for zero length attributes
CPVCS
CPVCS       Rev 1.2   Tue May 11 16:50:40 1999   dcg
CPVCS    allow for binary or ascii lagrit dumps
CPVCS
CPVCS       Rev 1.1   Tue Mar 23 14:23:48 1999   dcg
CPVCS    use '-def-' for default attribute name
CPVCS
CPVCS       Rev 1.0   Tue Mar 09 15:01:48 1999   dcg
CPVCS    Initial revision.
c
c#######################################################################
c
      integer iunit,j
      character *(*) iomode
C
      pointer(ipxfield,xfield)
      real*8 xfield(*)
      pointer(ipxfield,ifield)
      integer ifield(*)
      pointer(ipxfield,cfield)
      character*32 cfield(*)
C
      integer  ierror
      integer   iend, ii,iout,lout,itype
      integer ier2,lentype,index,ierror_return,
     * len,ier,attlen,mmlength,icscode,
     * irank,
     * length
      pointer(ipout,out)
      real*8 out(*),rout
      character*300 cbuf
      integer icharlnf
c
      character*32  cname, cinterp,cpersis,cioflag
      character*32 isubname,cout,fmtx,fmtv,fmti
      integer maxdef,nattdef,iwid
      parameter (maxdef=1000)
      logical seen(maxdef)
      character*32  cmo_name, crank, ctype,clen
 
C
c#######################################################################
c
      isubname  = 'cmo_readdump_cmo'
c
c  files of 2026 and older have 13 digits
c
      fmtx = '(5e20.13)'
      fmtv = '(i10,e20.13,a32,2i10)'
      if(iomode.eq.'ascii17') then
         fmtx = '(5es25.16e3)'
         fmtv = '(i21,es25.16e3,a32,2i12)'
      endif
c
c  if mesh object does not exist -create it
c
      call cmo_exist(cmo_name,ierror)
      if(ierror.ne.0) call cmo_create(cmo_name,ierror)
      call cmo_select(cmo_name,ierror)
c
c   attributes that the new mesh object has already
c
      call cmo_get_info('number_of_attributes',cmo_name,nattdef,
     *   lout,itype,ier)
      nattdef=min(nattdef,maxdef)
      do ii=1,nattdef
         seen(ii)=.false.
      enddo
c
c   loop through attributes one at a time
c
      if(iomode(1:5).eq.'ascii') then
         read(iunit,'(i5)',err=9998,end=9998) iend
      else
         read(iunit,err=9998,end=9998) iend
      endif
      do ii=1,iend
C
c  read name get type=attyp, length=ilength and rank=irank
c  interpolation, persistence, ioflag and default
c  set values of these fields in the mesh object
c
      if(iomode(1:5).eq.'ascii') then
        read(iunit,10,err=9998,end=9998) cname,ctype,crank,clen,cinterp,
     *   cpersis,cioflag,attlen,irank,iwid
      else
        read(iunit,err=9998,end=9998) cname,ctype,crank,clen,cinterp,
     *   cpersis,cioflag,attlen,irank
      endif
  10    format(a32/3a32/3a32/3i10)
      len=icharlnf(cname)
c
C  Check if this a new Attribute.
C
      call cmo_get_attinfo(cname,cmo_name,iout,rout,
     *  cout,ipout,lout,itype,icscode)
C
      if(icscode.eq.0) then
C
C...     Existing Attribute.
C
      call cmo_set_attparam(cname,cmo_name,index,ctype,crank,
     *    clen,cinterp,cpersis,cioflag,ierror_return)
      do j=1,nattdef
         if(.not.seen(j)) then
            call cmo_get_attribute_name(cmo_name,j,cout,ier)
            if(cout.eq.cname) seen(j)=.true.
         endif
      enddo
 
      else
C
C....    This is a new attribute.
C
         cbuf='cmo/addatt/'//cmo_name//'/'//cname//'/'//
     *      ctype//'/'//crank//'/'//clen//'/'//
     *      cinterp//'/'//cpersis//'/'//cioflag//
     *      ' ; finish'
         call dotask(cbuf,ierror)
 
         if(cname(1:9).eq.'nelements')
     *      call cmo_newlen(cmo_name,icscode)
      endif
C
C....    Set up the Memory Managed Arrays for the Attribute.
C
      lentype=icharlnf(ctype)
      if(ctype(1:lentype).eq.'VINT'.or.
     *   cname(1:len).eq.'isetwd'.or.
     *   cname(1:len).eq.'xtetwd') then
C
         mmlength=max(1,irank*attlen)
c
c  see if block exists if so fix length
c  otherwise create it
c
         call mmfindbk(cname(1:len),cmo_name,
     *                    ipxfield,length,ier)
         if(ier.ne.0) then
            call mmgetblk(cname(1:len),cmo_name,
     *                    ipxfield,mmlength,1,ier)
         else
            if(length.lt.mmlength) call mmnewlen(
     *        cname(1:len),cmo_name,ipxfield,mmlength,ier)
         endif
         if(ier.ne.0) then
            call cmo_mm_error('cmo_readdump_cmo')
         else
            if(iomode(1:5).eq.'ascii') then
               fmti = '(5i15)'
               if(iwid.eq.21) fmti = '(5i21)'
               read(iunit,fmti,err=9998,end=9998)
     *            (ifield(j),j=1,mmlength)
            else
               read(iunit,err=9998,end=9998) (ifield(j),j=1,mmlength)
            endif
         endif
C
      elseif(ctype(1:lentype).eq.'VDOUBLE') then
C
         mmlength=max(1,irank*attlen)
         call mmfindbk(cname(1:len),cmo_name,
     *                    ipxfield,length,ier)
         if(ier.ne.0) then
            call mmgetblk(cname(1:len),cmo_name,
     *                    ipxfield,mmlength,2,ier)
         else
            if(length.lt.mmlength) call mmnewlen(
     *        cname(1:len),cmo_name,ipxfield,mmlength,ier)
         endif
C
         if(ier.ne.0) then
            call cmo_mm_error('cmo_addatt_cmo')
         else
            if(iomode(1:5).eq.'ascii') then
               read(iunit,fmtx,err=9998,end=9998)
     *            (xfield(j),j=1,mmlength)
            else
               read(iunit,err=9998,end=9998) (xfield(j),j=1,mmlength)
            endif
         endif
      elseif(ctype(1:lentype).eq.'VCHAR') then
C
         mmlength=max(1,irank*attlen)
         call mmfindbk(cname(1:len),cmo_name,
     *                    ipxfield,length,ier)
         if(ier.ne.0) then
            call mmgetblk(cname(1:len),cmo_name,
     *                    ipxfield,mmlength,3,ier)
         else
            if(length.lt.mmlength) call mmnewlen(
     *        cname(1:len),cmo_name,ipxfield,mmlength,ier)
         endif
C
         if(ier.ne.0) then
            call cmo_mm_error('cmo_readdump_cmo')
         else
            if(iomode(1:5).eq.'ascii') then
               read(iunit,22,err=9998,end=9998) (cfield(j),j=1,mmlength)
  22           format(4a32)
            else
               read(iunit,err=9998,end=9998) (cfield(j),j=1,mmlength)
            endif
         endif
      endif
      if(iomode(1:5).eq.'ascii') then
            read(iunit,fmtv,err=9998,end=9998)
     *         iout,rout,cout,lout,itype
      else
            read(iunit,err=9998,end=9998) iout,rout,cout,lout,itype
      endif
      call cmo_set_attinfo(cname,cmo_name,iout,rout,
     *                        cout,itype,ier2)
      enddo
C
c
c   an attribute that is not in the file (the mesh object did not have
c   it) still has the length of an empty mesh: set length and values
c
      do ii=1,nattdef
        if(.not.seen(ii)) then
          call cmo_get_attribute_name(cmo_name,ii,cname,ier)
          call cmo_get_attparam(cname,cmo_name,index,ctype,crank,
     *       clen,cinterp,cpersis,cioflag,ier)
          call cmo_get_length(cname,cmo_name,length,irank,ier)
          mmlength=max(1,irank*length)
          len=icharlnf(cname)
          if(ctype.eq.'VINT'.or.ctype.eq.'VDOUBLE') then
            call cmo_get_attinfo(cname,cmo_name,iout,rout,
     *         cout,ipout,lout,itype,icscode)
            call mmnewlen(cname(1:len),cmo_name,ipxfield,mmlength,ier)
            if(ier.eq.0) then
              do j=1,mmlength
                if(ctype.eq.'VDOUBLE'.and.cname.ne.'isetwd'
     *             .and.cname.ne.'xtetwd') then
                  xfield(j)=rout
                else
                  ifield(j)=0
                endif
              enddo
            endif
          endif
        endif
      enddo
 
c
 
c
      ierror=0
      go to 9999
c     the file ends too early or has other data
 9998 ierror=1
 9999 continue
      call mmrelprt(isubname,icscode)
c
      return
      end
