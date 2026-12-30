      subroutine read_globals_lg(iunit,ifile,iomode,ierror)
C
C#######################################################################
C
C     PURPOSE -
C
C        This routine dumps global information to a file
C
C     INPUT ARGUMENTS -
C
C        iunit   - file number.
C        ifile   - file name
c        iomode  - ascii or binary
C
C     OUTPUT ARGUMENTS -
C
C        ierror  - Error Return Code (==0 ==> OK, <>0 ==> Error).
C
C     CHANGE HISTORY -
C
C        $Log: read_globals_lg.f,v $
C        Revision 2.00  2007/11/09 20:03:59  spchu
C        Import to CVS
C
CPVCS    
CPVCS       Rev 1.4   05 May 2000 08:55:04   dcg
CPVCS    extend test for ascii/binary reads
CPVCS    
CPVCS       Rev 1.3   Mon Feb 14 17:43:22 2000   dcg
CPVCS    set ascii or binary automatically
CPVCS
CPVCS       Rev 1.2   07 Feb 2000 16:47:48   dcg
C#######################################################################
C
      implicit none
C
C#######################################################################
C
      include 'global_lg.h'
C
C#######################################################################
C
      integer  iunit
      character*(*) iomode,ifile
C
      integer ierror
C
C#######################################################################
C
C     LOCAL VARIABLE DEFINITION
C
C     The values are set by name: a file of another version of LaGriT
C     can have fewer or more of them. Those not in the file keep their
C     value.
C
      integer maxg
      parameter (maxg=200)
      character*32 name(maxg),cval(2,maxg)
      integer itype(maxg),ind(maxg),ival(2,maxg)
      real*8 rval(2,maxg)
      integer i, j, k, n, len, icscode, numint,numreal,numchar
      integer ios
      character*132 logmess
      character*32 partname,fmti,fmtr
C
C#######################################################################
C
      ierror=1
      partname='global_lg'
      call mmfindbk('global_name',partname,ipglobal_name,len,icscode)
c
c  files of 2026 and older have 14 digits after the point
c
      fmti='(10i10)'
      fmtr='(5f22.14)'
      if(iomode.eq.'ascii17') then
         fmti='(5i21)'
         fmtr='(5es25.16e3)'
      endif
c
c... read number of globals, names, types and indices
c... then the values and defaults of each type
c
      if(iomode(1:5).eq.'ascii') then
         read(iunit,'(i10)',err=9999,end=9999) n
         if(n.lt.1.or.n.gt.maxg) go to 9999
         read(iunit,40,err=9999,end=9999) (name(i),i=1,n)
         read(iunit,fmti,err=9999,end=9999) (itype(i),i=1,n)
         read(iunit,fmti,err=9999,end=9999) (ind(i),i=1,n)
         read(iunit,fmti,err=9999,end=9999) numint,numreal,numchar
      else
         read(iunit,err=9999,end=9999) n
         if(n.lt.1.or.n.gt.maxg) go to 9999
         read(iunit,err=9999,end=9999)
     *      (name(i),itype(i),ind(i),i=1,n)
         read(iunit,err=9999,end=9999) numint,numreal,numchar
      endif
      if(min(numint,numreal,numchar).lt.0) go to 9999
      if(max(numint,numreal,numchar).gt.maxg) go to 9999
      if(iomode(1:5).eq.'ascii') then
         if(numint.ne.0) read(iunit,fmti,err=9999,end=9999)
     *      (ival(1,j),ival(2,j),j=1,numint)
         if(numreal.ne.0) then
            read(iunit,fmtr,iostat=ios)
     *         (rval(1,j),rval(2,j),j=1,numreal)
c           old files have **** for a time of ten million or more
            if(ios.gt.0.and.iomode.ne.'ascii17'
     *         .and.numreal.eq.1) then
               rval(1,1)=0.
               rval(2,1)=0.
               write(logmess,'(a)') 'WARNING: read / lagrit: '//
     *           'the time in the file is not readable, 0 is used'
               call writloga('default',0,logmess,0,icscode)
            elseif(ios.ne.0) then
               go to 9999
            endif
         endif
         if(numchar.ne.0) read(iunit,40,err=9999,end=9999)
     *      (cval(1,j),cval(2,j),j=1,numchar)
      else
         if(numint.ne.0) read(iunit,err=9999,end=9999)
     *      (ival(1,j),ival(2,j),j=1,numint)
         if(numreal.ne.0) read(iunit,err=9999,end=9999)
     *      (rval(1,j),rval(2,j),j=1,numreal)
         if(numchar.ne.0) read(iunit,err=9999,end=9999)
     *      (cval(1,j),cval(2,j),j=1,numchar)
      endif
c
c... set the values that this LaGriT has, too
c
      do i=1,n
         k=ind(i)
         if(itype(i).lt.1.or.itype(i).gt.3) go to 9999
         if(k.lt.1.or.k.gt.maxg) go to 9999
         do j=1,number_of_globals
            if(global_name(j).eq.name(i))
     *         call set_global(name(i),ival(1,k),rval(1,k),cval(1,k),
     *            itype(i),icscode)
         enddo
      enddo
      ierror=0
 40   format(4a32)
 9999 return
      end
