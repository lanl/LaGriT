      subroutine read_lagrit(ifile,cmoread,iomode,ierror_return)
C
C
C#######################################################################
C
C     PURPOSE -
C
C    This routine reads the geometry information, surfaces,
C    regions and mregions from a file.  It also reads cmo info
C    from the file
C
C
C     INPUT ARGUMENTS -
C
C     iunit  unit number of file
C
C     OUTPUT ARGUMENTS -
C
C
C
C     CHANGE HISTORY -
C
C        $Log: read_lagrit.f,v $
C        Revision 2.00  2007/11/09 20:03:59  spchu
C        Import to CVS
C
CPVCS    
CPVCS       Rev 1.4   10 Apr 2001 11:04:26   dcg
CPVCS    shorten too long name
CPVCS
CPVCS       Rev 1.3   21 Mar 2000 12:59:40   dcg
CPVCS    if mesh objects already exist, add to list don't replace
CPVCS
CPVCS       Rev 1.2   Mon Feb 14 17:43:12 2000   dcg
CPVCS    set ascii or binary automatically
CPVCS
CPVCS       Rev 1.1   07 Feb 2000 16:50:54   dcg
CPVCS
CPVCS       Rev 1.4   Wed Jul 14 15:10:46 1999   dcg
CPVCS    Detect if ascii or binary file - look for errors on input and
CPVCS    allow for some mistakes
CPVCS
CPVCS       Rev 1.3   Tue May 11 16:50:52 1999   dcg
CPVCS    allow for binary or ascii lagrit dumps
CPVCS
CPVCS       Rev 1.2   Wed Mar 31 14:54:44 1999   dcg
CPVCS    close file when finished reading
CPVCS
CPVCS       Rev 1.1   Tue Mar 09 15:05:28 1999   dcg
CPVCS     read in cmo and pset, eset info for lagrit dumps
CPVCS
CPVCS       Rev 1.0   Fri Mar 05 11:15:20 1999   dcg
CPVCS    Initial revision.
C
C#######################################################################
C
C
C    12/2026 all mesh objects of the file are read, whatever the name in
C            the command; the type of the file is found from the file;
C            ERROR for a file that is not a lagrit file or not complete
C
C#######################################################################
C
C     PURPOSE -
C        Reads a file written by dump / lagrit: the global values, the
C        geometry and all mesh objects.
C
C     INPUT ARGUMENTS -
C        ifile    name of the file
C        cmoread  not used
C
C     OUTPUT ARGUMENTS -
C        iomode   'ascii' or 'binary', as the file is
C        ierror_return  0, or 1 after an ERROR
C
C#######################################################################
C
      implicit none
      include 'global_lg.h'
      include 'geom_lg.h'

      character ifile*(*)
      character*(*) cmoread
      character*(*) iomode
      integer ierror_return

      character*32 partname,cmo_name,isubname,name1
      character*132 logmess
      character*32 line1
      character*8 mode
      pointer (ipout,out)
      real*8 out(*),rout
      integer i,j,n,iunit,ierror,icscode,len,nmo,idum(4),ios,nread
C
C#######################################################################
C
      ierror_return=1
      isubname = "read_lagrit"
      nread = 0

C     the name of the first global value is in the head of each file
      partname='global_lg'
      call mmfindbk('global_name',partname,ipglobal_name,len,icscode)
      name1 = global_name(1)

C     find out if the file is ascii or binary, or no lagrit file at all
      iunit=-1
      call fexist(ifile,i)
      if (i.eq.0) then
         write(logmess,'(a,a)') 'ERROR: read / lagrit: no file ',
     *     ifile
         call writloga('default',1,logmess,1,icscode)
         goto 9999
      endif
      call hassign(iunit,ifile,ierror)
      if (iunit.lt.0 .or. ierror.lt.0) then
         write(logmess,'(a,a)') 'ERROR: read / lagrit: can not open ',
     *     ifile
         call writloga('default',1,logmess,1,icscode)
         goto 9999
      endif
      iomode = ' '
      line1 = ' '
      do i = 1, 2
         close (iunit)
         cmo_name = ' '
         n = 0
         if (i.eq.1) then
            open (iunit,file=ifile,form='formatted',status='old',
     *            iostat=ios)
            if (ios.eq.0) read(iunit,'(i10,a)',iostat=ios) n,line1
            if (ios.eq.0) read(iunit,'(a32)',iostat=ios) cmo_name
         else
            open (iunit,file=ifile,form='unformatted',status='old',
     *            iostat=ios)
            if (ios.eq.0) read(iunit,iostat=ios) n
            if (ios.eq.0) read(iunit,iostat=ios) cmo_name
         endif
         if (ios.eq.0 .and. n.gt.0 .and. cmo_name.eq.name1) then
            if (i.eq.1) iomode = 'ascii'
            if (i.eq.2) iomode = 'binary'
            exit
         endif
      enddo
      if (iomode.eq.' ') then
         write(logmess,'(a,a)') 'ERROR: read / lagrit: this is not a '//
     *     'file of dump / lagrit: ',ifile(1:min(20,len_trim(ifile)))
         call writloga('default',1,logmess,1,icscode)
         goto 9999
      endif
      rewind (iunit)
C     how wide the numbers of an ascii file are: see dump_globals_lg
      mode = iomode
      if (iomode.eq.'ascii' .and. index(line1,'ascii17').gt.0)
     *   mode = 'ascii17'

C     global values and geometry
      call read_globals_lg(iunit,ifile,mode,ierror)
      if (ierror.ne.0) goto 9998
      call read_geometries_lg(iunit,mode,ierror)
      if (ierror.ne.0) goto 9998

C     mesh objects: nmo is 1 for a file with one, else one more than
C     the number of mesh objects, for -default-. The other values
C     belong to the run that wrote the file.
      if (iomode(1:5).eq.'ascii') then
         read(iunit,'(10i10)',err=9998,end=9998) nmo,(idum(j),j=1,4)
      else
         read(iunit,err=9998,end=9998) nmo,(idum(j),j=1,4)
      endif
      do i=1,max(1,nmo-1)
         if(iomode(1:5).eq.'ascii') then
            read(iunit,'(a32)',err=9998,end=9997) cmo_name
         else
            read(iunit,err=9998,end=9997) cmo_name
         endif
C        a mesh object with this name is replaced
         call cmo_exist(cmo_name,ierror)
         if (ierror.eq.0) call cmo_release(cmo_name,ierror)
         call cmo_readdump_cmo(cmo_name,iunit,mode,ierror)
         if(ierror.ne.0) then
C           do not leave a part of a mesh object
            call cmo_release(cmo_name,icscode)
            go to 9998
         endif
         nread = nread+1
      enddo

 9997 ierror_return=0
C     the current geometry is that of the current mesh object
      if (nread.gt.0) then
         call cmo_get_attinfo('geom_name',cmo_name,i,rout,name1,
     *      ipout,len,j,icscode)
         if (icscode.eq.0) then
            partname='geom_lg'
            call mmfindbk('geom_names',partname,ipgeom_names,len,
     *         icscode)
            do i=1,number_of_geometries
               if (geom_names(i).eq.name1 .and.
     *             name1.ne.current_geom_name)
     *            call cmo_geometry(cmo_name,name1,icscode)
            enddo
         endif
      endif
      write(logmess,'(a,i5,a)') 'read / lagrit: ',nread,
     *   ' mesh objects, '//iomode(1:len_trim(iomode))//' file'
      call writloga('default',0,logmess,0,icscode)
      go to 9999

 9998 write(logmess,'(a,a)') 'ERROR: read / lagrit: the file is not '//
     *   'complete or damaged: ',ifile(1:min(24,len_trim(ifile)))
      call writloga('default',1,logmess,1,icscode)
 9999 continue
      if (iunit.gt.0) close(iunit)
      return
      end