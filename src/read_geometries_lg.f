      subroutine read_geometries_lg(iunit,iomode,ierror)
C
C
C#######################################################################
C
C     PURPOSE -
C
C    This routine writes the geometry information, surfaces,
C    regions and mregions to a file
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
C        $Log: read_geometries_lg.f,v $
C        Revision 2.00  2007/11/09 20:03:59  spchu
C        Import to CVS
C
CPVCS    
CPVCS       Rev 1.5   15 May 2002 11:01:26   dcg
CPVCS    read a blank record if number of surfaces is zero
CPVCS    this matches the blank write of dump_geometries when type = binary
CPVCS
CPVCS       Rev 1.4   22 Mar 2002 16:42:16   dcg
CPVCS    allow for a mesh object with no geometry
CPVCS
CPVCS       Rev 1.3   Fri Apr 07 16:27:08 2000   dcg
CPVCS    allow for files with no geometry
CPVCS
CPVCS       Rev 1.0   Fri Apr 07 14:18:30 2000   dcg
CPVCS    Initial revision.
CPVCS
CPVCS       Rev 1.2   Mon Feb 14 08:47:36 2000   dcg
CPVCS    use number of mregions in mmgetblk calls where needed
CPVCS
CPVCS       Rev 1.1   07 Feb 2000 16:54:12   dcg
 
C#######################################################################
C
      implicit none
c
      include 'geom_lg.h'
c
      integer iunit,i,j,ns,nr,nm,ls,lr,lm,len,ierror,length,
     *   icscode,lrlen,lmlen,nmlen,nrlen,nslen,lslen
      character *(*) iomode
      character*32 isubname,partname
      logical gone
      integer last(8),n
      character*32 fmtx
 
C
      isubname='dumplggm'
      gone=.false.
c     files of 2026 and older have 13 digits
      fmtx='(6e20.13)'
      if(iomode.eq.'ascii17') fmtx='(6es25.16e3)'
      ierror=0
c
c  read in active info then list of geometry names
c  and general info for each geom
c
      partname='geom_lg'
c
c  the counts of the last geometry are in the first line of the file,
c  those of the others in geom_info
c
      if(iomode(1:5).eq.'ascii') then
         read(iunit,10,err=9998,end=9998) n,(last(j),j=1,8)
      else
         read(iunit,err=9998,end=9998) n,(last(j),j=1,8)
         backspace(iunit,err=9998)
      endif
      if(n.lt.0.or.n.gt.10000) go to 9998
c
c  the arrays of this run can be too small for the file: release them
c
      call mmfindbk('geom_names',partname,ipgeom_names,len,ierror)
      if(ierror.eq.0) then
         do i=1,number_of_geometries
            call release_geom_arrays(geom_names(i))
         enddo
         call mmrelblk('geom_names',partname,ipgeom_names,ierror)
         call mmrelblk('geom_info',partname,ipgeom_info,ierror)
      endif
      gone=.true.
      number_of_geometries=0
      nsurf=0
      nregs=0
      nmregs=0
      maxdef=0
      maxmdef=0
      lastregdef=0
      lastmregdef=0
      lastsparam=0
      call mmgetblk('geom_names',partname,ipgeom_names,n+10,3,ierror)
      call mmgetblk('geom_info',partname,ipgeom_info,8*(n+10),1,
     *   ierror)
      do i=1,n
         geom_names(i)=' '
      enddo
      if(iomode(1:5).eq.'ascii') then
         read(iunit,12,err=9998,end=9998)
     *   (geom_names(i),i=1,n)
         do i=1,n
           read(iunit,10,err=9998,end=9998) (geom_info(j,i),j=1,8)
         enddo
 10      format(9i10)
 12      format(4a32)
 
      else
         read(iunit,err=9998,end=9998) n,(last(j),j=1,8),
     *   (geom_names(i),i=1,n),
     *   ((geom_info(j,i),j=1,8),
     *     i=1,n)
      endif
c
c  loop through the geometries
c
      do j=1,8
         if(n.gt.0) geom_info(j,n)=last(j)
      enddo
      do i=1,n
      partname=geom_names(i)
      ns=geom_info(1,i)
      nr=geom_info(2,i)
      nm=geom_info(3,i)
      lr=geom_info(6,i)
      lm=geom_info(7,i)
      ls=geom_info(8,i)
      if(min(ns,nr,nm,lr,lm,ls).lt.0) go to 9998
c
c  a mesh object with the name of this geometry shares its memory, and
c  would take the geometry along when it is replaced: release it first
c
      call cmo_exist(partname,ierror)
      if(ierror.eq.0) call cmo_release(partname,ierror)
      nslen=ns+100
      nrlen=nr+100
      nmlen=nm+100
      lmlen=lm+1000
      lrlen=lr+1000
      lslen=ls+2000
c
c surface info for this geom - name, type, boundary type,
c definition, offset to definition
c
      call mmfindbk('csall',partname,ipcsall,length,ierror)
      if(ierror.ne.0) call mmgetblk('csall',partname,
     *  ipcsall,nslen,3,ierror)
      call mmfindbk('istype',partname,ipistype,length,ierror)
      if(ierror.ne.0) call mmgetblk('istype',partname,
     *  ipistype,nslen,3,ierror)
      call mmfindbk('ibtype',partname,ipibtype,length,ierror)
      if(ierror.ne.0) call mmgetblk('ibtype',partname,
     *  ipibtype,nslen,3,ierror)
      call mmfindbk('sheetnm',partname,ipsheetnm,length,ierror)
      if(ierror.ne.0) call mmgetblk('sheetnm',partname,
     *  ipsheetnm,nslen,3,ierror)
      call mmfindbk('surfparam',partname,ipsurfparam,length,ierror)
      if(ierror.ne.0) call mmgetblk('surfparam',partname,
     *  ipsurfparam,lslen,2,ierror)
      call mmfindbk('offsparam',partname,ipoffsparam,length,ierror)
      if(ierror.ne.0) call mmgetblk('offsparam',partname,
     *  ipoffsparam,nslen,1,ierror)
c
      if(iomode(1:5).eq.'ascii') then
         if(ns.ne.0) then
            read(iunit,12,err=9998,end=9998) (csall(j),j=1,ns)
            read(iunit,12,err=9998,end=9998) (istype(j),j=1,ns)
            read(iunit,12,err=9998,end=9998) (ibtype(j),j=1,ns)
            read(iunit,12,err=9998,end=9998) (sheetnm(j),j=1,ns)
            read(iunit,fmtx,err=9998,end=9998) (surfparam(j),j=1,ls)
            read(iunit,10,err=9998,end=9998) (offsparam(j),j=1,ns)
        endif
      else
         if(ns.ne.0) then
            read(iunit,err=9998,end=9998)
     *   (csall(j),j=1,ns),(istype(j),j=1,ns),
     *     (ibtype(j),j=1,ns), (sheetnm(j),j=1,ns),
     *     (surfparam(j),j=1,ls),(offsparam(j),j=1,ns)
         else
            read(iunit,err=9998,end=9998)
         endif
      endif
 
 
C
C  write region storage blocks - name , offset to definition,
c  length of definition, definitions
c
      call mmfindbk('cregs',partname,ipcregs,length,ierror)
      if(ierror.ne.0) call mmgetblk('cregs',partname,
     *  ipcregs,nrlen,3,ierror)
      call mmfindbk('offregdef',partname,ipoffregdef,length,ierror)
      if(ierror.ne.0) call mmgetblk('offregdef',partname,
     *  ipoffregdef,nrlen,1,ierror)
      call mmfindbk('ndefregs',partname,ipndefregs,length,ierror)
      if(ierror.ne.0) call mmgetblk('ndefregs',partname,
     *  ipndefregs,nrlen,1,ierror)
      call mmfindbk('regdef',partname,ipregdef,length,ierror)
      if(ierror.ne.0) call mmgetblk('regdef',partname,
     *  ipregdef,lrlen,3,ierror)
      if(iomode(1:5).eq.'ascii') then
         if(nr.ne.0) then
            read(iunit,12,err=9998,end=9998) (cregs(j),j=1,nr)
            read(iunit,10,err=9998,end=9998) (offregdef(j),j=1,nr)
            read(iunit,10,err=9998,end=9998) (ndefregs(j),j=1,nr)
            read(iunit,12,err=9998,end=9998) (regdef(j),j=1,lr)
         endif
      else
c        dump / lagrit writes this record when there are surfaces
         if(ns.gt.0)
     *     read(iunit,err=9998,end=9998)
     *   (cregs(j),j=1,nr),(offregdef(j),j=1,nr),
     *     (ndefregs(j),j=1,nr), (regdef(j),j=1,lr)
      endif
 
C
C  write mregion storage blocks
      call mmfindbk('cmregs',partname,ipcmregs,length,ierror)
      if(ierror.ne.0) call mmgetblk('cmregs',partname,
     *  ipcmregs,nmlen,3,ierror)
      call mmfindbk('offmregdef',partname,ipoffmregdef,length,ierror)
      if(ierror.ne.0) call mmgetblk('offmregdef',partname,
     * ipoffmregdef ,nmlen,1,ierror)
      call mmfindbk('ndefmregs',partname,ipndefmregs,length,ierror)
      if(ierror.ne.0) call mmgetblk('ndefmregs',partname,
     *  ipndefmregs,nmlen,1,ierror)
      call mmfindbk('mregdef',partname,ipmregdef,length,ierror)
      if(ierror.ne.0) call mmgetblk('mregdef',partname,
     *  ipmregdef,lmlen,3,ierror)
      call mmfindbk('matregs',partname,ipmatregs,length,ierror)
      if(ierror.ne.0) call mmgetblk('matregs',partname,
     *  ipmatregs,nmlen,1,ierror)
      if(iomode(1:5).eq.'ascii') then
         if(nm.ne.0) then
            read(iunit,12,err=9998,end=9998) (cmregs(j),j=1,nm)
            read(iunit,10,err=9998,end=9998) (offmregdef(j),j=1,nm)
            read(iunit,10,err=9998,end=9998) (ndefmregs(j),j=1,nm)
            read(iunit,12,err=9998,end=9998) (mregdef(j),j=1,lm)
            read(iunit,10,err=9998,end=9998) (matregs(j),j=1,nm)
         endif
      else
         if(nm.ne.0)
     *     read(iunit,err=9998,end=9998)
     *   (cmregs(j),j=1,nm),(offmregdef(j),j=1,nm),
     *    (ndefmregs(j),j=1,nm), (mregdef(j),j=1,lm),
     *    (matregs(j),j=1,nm)
      endif
      enddo
 
C
c
c  the last geometry is the current one until read_lagrit takes the one
c  of the current mesh object
c
      number_of_geometries=n
      if(n.gt.0) then
         current_geom_name=geom_names(n)
         nsurf=last(1)
         nregs=last(2)
         nmregs=last(3)
         maxdef=last(4)
         maxmdef=last(5)
         lastregdef=last(6)
         lastmregdef=last(7)
         lastsparam=last(8)
      endif
      ierror=0
      go to 9999
c     the file ends too early or has other data
 9998 ierror=1
c     the geometry of the run is gone: start with an empty one
      if(gone) then
         do j=1,n
            call release_geom_arrays(geom_names(j))
         enddo
         number_of_geometries=1
         geom_names(1)='-defaultgeom-'
         current_geom_name=geom_names(1)
         do j=1,8
            geom_info(j,1)=0
         enddo
      endif
 9999 call mmrelprt(isubname,icscode)
      return
      end

C     ------------------------------------------------------------------
      subroutine release_geom_arrays(geom)
C
C     PURPOSE -
C        Releases the arrays of a geometry. mmrelprt would also release
C        a mesh object with the same name as the geometry.
C
      implicit none
      character*32 geom
      character*10 name(16)
      integer i,len,ierr
      pointer (ip,iarray)
      integer iarray(*)
      data name /'csall','istype','ibtype','sheetnm','surfparam',
     *   'offsparam','cregs','offregdef','ndefregs','regdef',
     *   'cmregs','offmregdef','ndefmregs','mregdef','matregs',' '/
      do i=1,15
         call mmfindbk(name(i)(1:len_trim(name(i))),geom,ip,len,ierr)
         if(ierr.eq.0) call mmrelblk(name(i)(1:len_trim(name(i))),geom,
     *      ip,ierr)
      enddo
      return
      end
