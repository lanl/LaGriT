      subroutine hfield_lg(imsgin,xmsgin,cmsgin,msgtype,nwds,ierror)
C
C #####################################################################
C
C     PURPOSE -
C
C     hfield: a named description of the spacing h, built from a few
C     sources, for createpts / poisson_disk (keyword hfield, NAME) or
C     for any mesh object (hfield / eval).
C
C     hfield / create / hf_name / h_floor, F / h_ceiling, C
C                                              [/ h_growth, G]
C     hfield / add / hf_name / near, mo_src [/ h_value, H |
C              h_attribute, ATT [/ h_factor, A]] [/ h_band, B]
C              [/ h_growth, G]
C     hfield / add / hf_name / inside, surface / mo_surf
C              [/ h_value, H] [/ h_band, B] [/ h_growth, G]
C     hfield / list / hf_name
C     hfield / eval / hf_name / mo / att
C     hfield / dump / hf_name / file.inp [/ n]
C     hfield / delete / hf_name
C
C     For each source i, with d_i the distance to it (0 inside the
C     surface for inside):
C
C        h_i = H_i + h_growth_i * max(0, d_i - h_band_i)
C        h   = min(h_ceiling, max(h_floor, smallest h_i))
C
C     With h_attribute H changes over the source: linear along its
C     lines, barycentric over its triangles.  Then h_i is the
C     smallest value over all points p of the source (hf_graded):
C
C        h_i(x) = min over p of
C                 H(p) + h_growth_i * max(0, |x-p| - h_band_i)
C
C     so h never grows faster than h_growth, and does not depend on
C     how the source is cut into triangles.
C
C     Storage (mmgetblk, partition hfield_lg), per hfield NAME:
C
C        hfr_NAME  real*8:   1 number of sources, 2 h_floor,
C                            3 h_ceiling, 4 h_growth (the default);
C                            then 8 per source, from 4+8*(k-1):
C                            +1 kind (1 near, 2 inside)
C                            +2 h_value
C                            +3 how H is set (0 h_floor, 1 h_value,
C                               2 h_attribute)
C                            +4 h_factor  +5 h_band  +6 h_growth
C                            +7, +8 not used
C        hfc_NAME  char*32:  2 per source: mesh object, attribute
C
C     So an hfield name has at most 28 characters.
C
C     INPUT ARGUMENTS - the parsed command (imsgin, xmsgin, cmsgin,
C                       msgtype, nwds)
C     OUTPUT ARGUMENTS - ierror (0 = ok)
C
C #####################################################################
C
      implicit none
      integer nwds,imsgin(nwds),msgtype(nwds),ierror
      real*8 xmsgin(nwds)
      character*(*) cmsgin(nwds)
C
      integer MAXTOK
      parameter (MAXTOK=40)
      character*32 ctok(MAXTOK),cact,hname,cmo,catt
      real*8 rtok(MAXTOK)
      integer ityp(MAXTOK),ntok,i,n,lenh
      character*132 cmess
C
C     The tokens are copied first: every dotask below parses into the
C     same arrays that came in.
C
      ierror=0
      if(nwds.gt.MAXTOK)then
         write(cmess,'(a,i4)') 'too many words, at most',MAXTOK
         call hf_err(cmess)
         ierror=1
         return
      endif
      ntok=nwds
      do i=1,ntok
         ityp(i)=msgtype(i)
         ctok(i)=' '
         rtok(i)=0.0d0
         if(msgtype(i).eq.1) rtok(i)=dble(imsgin(i))
         if(msgtype(i).eq.2) rtok(i)=xmsgin(i)
         if(msgtype(i).eq.3) ctok(i)=cmsgin(i)
      enddo
C
      if(ntok.lt.3 .or. ityp(2).ne.3 .or. ityp(3).ne.3)then
         call hf_err('usage: hfield / create|add|list|eval|dump|'//
     &      'delete / hf_name / ...')
         ierror=1
         return
      endif
      cact=ctok(2)
      hname=ctok(3)
      lenh=len_trim(hname)
      if(lenh.gt.28)then
         call hf_err('an hfield name has at most 28 characters: '//
     &      hname(1:lenh))
         ierror=1
         return
      endif
C
      if(cact.eq.'create')then
         call hf_create(hname,ctok,rtok,ityp,ntok,ierror)
      elseif(cact.eq.'add')then
         call hf_add(hname,ctok,rtok,ityp,ntok,ierror)
      elseif(cact.eq.'list')then
         call hf_list(hname,ierror)
      elseif(cact.eq.'eval')then
         if(ntok.ne.5 .or. ityp(4).ne.3 .or. ityp(5).ne.3)then
            call hf_err('usage: hfield / eval / hf_name / mo / att')
            ierror=1
            return
         endif
         cmo=ctok(4)
         catt=ctok(5)
         call hfield_eval(hname,cmo,catt,0.0d0,1,ierror)
      elseif(cact.eq.'dump')then
         n=21
         if(ntok.lt.4 .or. ntok.gt.5 .or. ityp(4).ne.3)then
            call hf_err('usage: hfield / dump / hf_name / '//
     &         'file.inp [/ n]')
            ierror=1
            return
         endif
         if(ntok.eq.5)then
            if(ityp(5).ne.1)then
               call hf_err('dump: n must be an integer')
               ierror=1
               return
            endif
            n=nint(rtok(5))
         endif
         call hf_dump(hname,ctok(4),n,ierror)
      elseif(cact.eq.'delete')then
         call hf_delete(hname,ierror)
      else
         call hf_err('unknown action '//cact(1:len_trim(cact))//
     &      '; the actions are create, add, list, eval, dump, delete')
         ierror=1
      endif
      return
      end
C
C SUBROUTINE BEGIN ####################################################
      subroutine hf_err(ctext)
C     An ERROR, wrapped at spaces so no line is longer than 80.
      implicit none
      character*(*) ctext
      character*132 cmess
      integer ier,n,i,j,k,lmax
      call hf_quiet(2)
      n=len_trim(ctext)
      i=1
      lmax=66
      cmess='ERROR hfield:'
      do while(i.le.n)
         j=min(n,i+lmax-1)
         if(j.lt.n)then
            k=j+1
            do while(k.gt.i .and. ctext(k:k).ne.' ')
               k=k-1
            enddo
            if(k.gt.i) j=k-1
         endif
         if(i.eq.1)then
            cmess='ERROR hfield: '//ctext(i:j)
         else
            cmess='   '//ctext(i:j)
         endif
         call writloga('default',0,cmess,0,ier)
         i=j+1
         do while(i.le.n .and. ctext(i:i).eq.' ')
            i=i+1
         enddo
         lmax=77
      enddo
      call hf_quiet(3)
      return
      end
C
C SUBROUTINE BEGIN ####################################################
      subroutine hf_say(ctext)
C     One line of output.
      implicit none
      character*(*) ctext
      character*132 cmess
      integer ier
      cmess=ctext
      call hf_quiet(2)
      call writloga('default',0,cmess,0,ier)
      call hf_quiet(3)
      return
      end
C
C SUBROUTINE BEGIN ####################################################
      subroutine hf_quiet(mode)
C
C     The commands hfield runs inside (compute / distance_field,
C     interpolate, hextotet, cmo / addatt, ...) write nothing, and
C     hfield's own lines (hf_err, hf_say) still print.
C
C     The logs (tty, batch) are hidden by renaming their types: some of
C     those commands turn the tty log back on by its type (writset /
C     stat / tty / on in kdtree_cmo.f, intrp_gtg.f), which would undo
C     a log turned off; a log with another type is not found.
C
C     mode 1: begin quiet (nested: only the outermost begin saves)
C          0: end quiet (the outermost end puts every log back)
C          2: speak: the logs as they were, for one of hfield's lines
C          3: quiet again after 2
C          4: hfield's own lines are hidden too, until 5 (for a command
C             that makes an hfield of its own; it reports the errors)
C
      implicit none
      include 'logcom1.h'
      integer mode,i,idepth,imute
      character*4 csave(nlogs)
      save idepth,csave,imute
      data idepth,imute /0,0/
      if(mode.eq.1)then
         if(idepth.eq.0)then
            do i=1,numlogs
               csave(i)=logtype(i)
               logtype(i)='hfq '
            enddo
         endif
         idepth=idepth+1
      elseif(mode.eq.0)then
         if(idepth.eq.0) return
         idepth=idepth-1
         if(idepth.eq.0)then
            do i=1,numlogs
               logtype(i)=csave(i)
            enddo
         endif
      elseif(mode.eq.2)then
         if(idepth.eq.0 .or. imute.eq.1) return
         do i=1,numlogs
            logtype(i)=csave(i)
         enddo
      elseif(mode.eq.3)then
         if(idepth.eq.0 .or. imute.eq.1) return
         do i=1,numlogs
            logtype(i)='hfq '
         enddo
      elseif(mode.eq.4)then
         imute=1
      elseif(mode.eq.5)then
         imute=0
      endif
      return
      end
C
C SUBROUTINE BEGIN ####################################################
      subroutine hf_get(hname,ipr,ipc,nsrc,ierror)
C     The blocks of hfield hname, or an ERROR if it was not created.
      implicit none
      character*(*) hname
      pointer (ipr,hr),(ipc,hc)
      real*8 hr(*)
      character*32 hc(*)
      integer nsrc,ierror,ilen,ier,lenh
      lenh=len_trim(hname)
      call mmfindbk('hfr_'//hname(1:lenh),'hfield_lg',ipr,ilen,ier)
      if(ier.ne.0)then
         call hf_err('no hfield named '//hname(1:lenh)//
     &      ' (hfield / create makes one)')
         ierror=1
         nsrc=0
         return
      endif
      call mmfindbk('hfc_'//hname(1:lenh),'hfield_lg',ipc,ilen,ier)
      nsrc=nint(hr(1))
      ierror=0
      return
      end
C
C SUBROUTINE BEGIN ####################################################
      subroutine hfield_get_floor(hname,hfloor,ierror)
C     h_floor of hfield hname (for createpts / poisson_disk).
      implicit none
      character*(*) hname
      real*8 hfloor
      integer ierror,ilen
      pointer (ipr,hr)
      real*8 hr(*)
C     Quiet: the caller reports a missing hfield.
      hfloor=0.0d0
      call mmfindbk('hfr_'//hname(1:len_trim(hname)),'hfield_lg',
     &   ipr,ilen,ierror)
      if(ierror.eq.0) hfloor=hr(2)
      return
      end
C
C SUBROUTINE BEGIN ####################################################
      subroutine hf_create(hname,ctok,rtok,ityp,ntok,ierror)
      implicit none
      character*(*) hname
      integer ntok,ityp(ntok),ierror
      character*32 ctok(ntok),key
      real*8 rtok(ntok)
      pointer (ipr,hr),(ipc,hc)
      real*8 hr(*)
      character*32 hc(*)
      real*8 hfl,hce,hgr
      logical lfl,lce
      integer i,ilen,ier,lenh
      character*132 cmess
C
      ierror=0
      lenh=len_trim(hname)
      call mmfindbk('hfr_'//hname(1:lenh),'hfield_lg',ipr,ilen,ier)
      if(ier.eq.0)then
         call hf_err('hfield '//hname(1:lenh)//' already exists '//
     &      '(hfield / delete / '//hname(1:lenh)//' first)')
         ierror=1
         return
      endif
      lfl=.false.
      lce=.false.
      hgr=0.2d0
      i=4
      do while(i.le.ntok)
         if(ityp(i).ne.3)then
            write(cmess,'(a,i3,a)') 'create: word',i,
     &         ' should be h_floor, h_ceiling or h_growth'
            call hf_err(cmess)
            ierror=1
            return
         endif
         key=ctok(i)
         if(i+1.gt.ntok .or. ityp(min(i+1,ntok)).eq.3)then
            call hf_err('create: a number must follow '//
     &         key(1:len_trim(key)))
            ierror=1
            return
         endif
         if(key.eq.'h_floor')then
            hfl=rtok(i+1)
            lfl=.true.
         elseif(key.eq.'h_ceiling')then
            hce=rtok(i+1)
            lce=.true.
         elseif(key.eq.'h_growth')then
            hgr=rtok(i+1)
         else
            call hf_err('create: unknown keyword '//
     &         key(1:len_trim(key))//
     &         '; the keywords are h_floor, h_ceiling, h_growth')
            ierror=1
            return
         endif
         i=i+2
      enddo
      if(.not.lfl .or. .not.lce)then
         call hf_err('create: h_floor and h_ceiling are required')
         ierror=1
         return
      endif
      if(hfl.le.0.0d0)then
         call hf_err('create: h_floor must be greater than 0')
         ierror=1
      endif
      if(hce.lt.hfl)then
         call hf_err('create: h_ceiling must not be less than h_floor')
         ierror=1
      endif
      if(hgr.le.0.0d0)then
         call hf_err('create: h_growth must be greater than 0')
         ierror=1
      endif
      if(ierror.ne.0) return
C
      call mmgetblk('hfr_'//hname(1:lenh),'hfield_lg',ipr,4,2,ier)
      call mmgetblk('hfc_'//hname(1:lenh),'hfield_lg',ipc,2,3,ier)
      if(ier.ne.0)then
         call hf_err('create: no memory')
         ierror=1
         return
      endif
      hr(1)=0.0d0
      hr(2)=hfl
      hr(3)=hce
      hr(4)=hgr
      write(cmess,'(a,a,a,1pe10.3,a,1pe10.3,a,1pe10.3)')
     &   'hfield ',hname(1:lenh),': h_floor',hfl,'  h_ceiling',hce,
     &   '  h_growth',hgr
      call hf_say(cmess)
      return
      end
C
C SUBROUTINE BEGIN ####################################################
      subroutine hf_add(hname,ctok,rtok,ityp,ntok,ierror)
      implicit none
      character*(*) hname
      integer ntok,ityp(ntok),ierror
      character*32 ctok(ntok),key,csrc,catt
      real*8 rtok(ntok)
      pointer (ipr,hr),(ipc,hc)
      real*8 hr(*)
      character*32 hc(*)
      integer nsrc,kind,ihow,i,ier,lenh,ibase
      logical lval,latt,lfac
      real*8 hval,hfac,hband,hgr
      character*132 cmess
C
      call hf_get(hname,ipr,ipc,nsrc,ierror)
      if(ierror.ne.0) return
      lenh=len_trim(hname)
C
      kind=0
      if(ntok.ge.5 .and. ctok(4).eq.'near' .and. ityp(5).eq.3)then
         kind=1
         csrc=ctok(5)
         i=6
      elseif(ntok.ge.6 .and. ctok(4).eq.'inside' .and.
     &       ctok(5).eq.'surface' .and. ityp(6).eq.3)then
         kind=2
         csrc=ctok(6)
         i=7
      endif
      if(kind.eq.0)then
         call hf_err('add: a source is near, mo_src  or  '//
     &      'inside, surface / mo_surf')
         ierror=1
         return
      endif
C
      lval=.false.
      latt=.false.
      lfac=.false.
      hval=hr(2)
      hfac=1.0d0
      hband=0.0d0
      hgr=hr(4)
      catt=' '
      do while(i.le.ntok)
         key=ctok(i)
         if(ityp(i).ne.3 .or. i+1.gt.ntok)then
            write(cmess,'(a,i3,a)') 'add: word',i,
     &         ' should be a keyword followed by its value'
            call hf_err(cmess)
            ierror=1
            return
         endif
         if(key.eq.'h_attribute')then
            if(ityp(i+1).ne.3)then
               call hf_err('add: an attribute name must follow '//
     &            'h_attribute')
               ierror=1
               return
            endif
            catt=ctok(i+1)
            latt=.true.
         else
            if(ityp(i+1).eq.3)then
               call hf_err('add: a number must follow '//
     &            key(1:len_trim(key)))
               ierror=1
               return
            endif
            if(key.eq.'h_value')then
               hval=rtok(i+1)
               lval=.true.
            elseif(key.eq.'h_factor')then
               hfac=rtok(i+1)
               lfac=.true.
            elseif(key.eq.'h_band')then
               hband=rtok(i+1)
            elseif(key.eq.'h_growth')then
               hgr=rtok(i+1)
            else
               call hf_err('add: unknown keyword '//
     &            key(1:len_trim(key))//'; the keywords are '//
     &            'h_value, h_attribute, h_factor, h_band, h_growth')
               ierror=1
               return
            endif
         endif
         i=i+2
      enddo
C
      if(lval .and. latt)then
         call hf_err('add: give h_value or h_attribute, not both')
         ierror=1
      endif
      if(latt .and. kind.eq.2)then
         call hf_err('add: h_attribute is for near sources only')
         ierror=1
      endif
      if(lfac .and. .not.latt)then
         call hf_err('add: h_factor goes with h_attribute')
         ierror=1
      endif
      if(lval .and. hval.le.0.0d0)then
         call hf_err('add: h_value must be greater than 0')
         ierror=1
      endif
      if(lfac .and. hfac.le.0.0d0)then
         call hf_err('add: h_factor must be greater than 0')
         ierror=1
      endif
      if(hband.lt.0.0d0)then
         call hf_err('add: h_band must not be negative')
         ierror=1
      endif
      if(hgr.le.0.0d0)then
         call hf_err('add: h_growth must be greater than 0')
         ierror=1
      endif
      if(ierror.ne.0) return
      call hf_checksrc(kind,csrc,catt,latt,ierror)
      if(ierror.ne.0) return
C
      ihow=0
      if(lval) ihow=1
      if(latt) ihow=2
      call mmnewlen('hfr_'//hname(1:lenh),'hfield_lg',ipr,
     &   4+8*(nsrc+1),ier)
      call mmnewlen('hfc_'//hname(1:lenh),'hfield_lg',ipc,
     &   2*(nsrc+1),ier)
      if(ier.ne.0)then
         call hf_err('add: no memory')
         ierror=1
         return
      endif
      nsrc=nsrc+1
      hr(1)=dble(nsrc)
      ibase=4+8*(nsrc-1)
      hr(ibase+1)=dble(kind)
      hr(ibase+2)=hval
      hr(ibase+3)=dble(ihow)
      hr(ibase+4)=hfac
      hr(ibase+5)=hband
      hr(ibase+6)=hgr
      hr(ibase+7)=0.0d0
      hr(ibase+8)=0.0d0
      hc(2*nsrc-1)=csrc
      hc(2*nsrc)=catt
      call hf_srcline(hr,hc,nsrc,cmess)
      call hf_say('hfield '//hname(1:lenh)//' add:')
      call hf_say(cmess)
      return
      end
C
C SUBROUTINE BEGIN ####################################################
      subroutine hf_checksrc(kind,csrc,catt,latt,ierror)
C
C     A source must exist and have vertices. near: no cells, or only
C     triangles and lines, or only quads (as compute / distance_field
C     / facet). inside: a closed surface (hf_surf). h_attribute: a
C     VDOUBLE vertex attribute of the source.
C
      implicit none
      include 'local_element.h'
      integer kind,ierror
      character*(*) csrc,catt
      logical latt
      pointer (ipitettyp,itettyp)
      integer itettyp(*)
      integer nn,ne,ilen,ity,ier,it,ntri,nlin,nqud,noth,nvf,nf,ns,
     &   index,ls
      character*32 ctype,crank,clen,cinter,cpers,cio
C
      ierror=0
      ls=len_trim(csrc)
      call cmo_exist(csrc,ier)
      if(ier.ne.0)then
         call hf_err('mesh object '//csrc(1:ls)//' does not exist')
         ierror=1
         return
      endif
      call cmo_get_info('nnodes',csrc,nn,ilen,ity,ier)
      call cmo_get_info('nelements',csrc,ne,ilen,ity,ier)
      if(nn.le.0)then
         call hf_err('mesh object '//csrc(1:ls)//' has no vertices')
         ierror=1
         return
      endif
      if(kind.eq.1 .and. ne.gt.0)then
         call cmo_get_info('itettyp',csrc,ipitettyp,ilen,ity,ier)
         ntri=0
         nlin=0
         nqud=0
         noth=0
         do it=1,ne
            if(itettyp(it).eq.ifelmtri)then
               ntri=ntri+1
            elseif(itettyp(it).eq.ifelmlin)then
               nlin=nlin+1
            elseif(itettyp(it).eq.ifelmqud)then
               nqud=nqud+1
            else
               noth=noth+1
            endif
         enddo
         if(noth.gt.0 .or. (nqud.gt.0 .and. ntri+nlin.gt.0))then
            call hf_err('near: '//csrc(1:ls)//' must have no cells, '//
     &         'or triangles and lines only, or quads only')
            ierror=1
            return
         endif
      endif
      if(kind.eq.2)then
         call hf_surf(csrc,0,nvf,nf,ns,ierror)
         if(ierror.ne.0) return
      endif
      if(latt)then
         call cmo_get_attparam(catt,csrc,index,ctype,crank,clen,
     &      cinter,cpers,cio,ier)
         if(ier.ne.0 .or. ctype(1:7).ne.'VDOUBLE' .or.
     &      clen(1:6).ne.'nnodes' .or. crank(1:6).ne.'scalar')then
            call hf_err('h_attribute '//catt(1:len_trim(catt))//
     &         ' is not a VDOUBLE scalar vertex attribute of '//
     &         csrc(1:ls))
            ierror=1
            return
         endif
      endif
      return
      end
C
C SUBROUTINE BEGIN ####################################################
      subroutine hf_srcline(hr,hc,k,cline)
C     One source in words.
      implicit none
      real*8 hr(*)
      character*32 hc(*)
      integer k
      character*(*) cline
      integer ibase,kind,ihow,ls,la
      character*40 chow
      character*16 ckind
      ibase=4+8*(k-1)
      kind=nint(hr(ibase+1))
      ihow=nint(hr(ibase+3))
      ls=len_trim(hc(2*k-1))
      ckind='near'
      if(kind.eq.2) ckind='inside surface'
      if(ihow.eq.0)then
         chow='h_floor'
      elseif(ihow.eq.1)then
         write(chow,'(1pe10.3)') hr(ibase+2)
      else
         la=len_trim(hc(2*k))
         write(chow,'(1pe10.3,a,a)') hr(ibase+4),' * ',hc(2*k)(1:la)
      endif
      write(cline,'(i3,1x,a,1x,a,a,a,a,1pe10.3,a,1pe10.3)') k,
     &   ckind(1:len_trim(ckind)),hc(2*k-1)(1:ls),': H ',
     &   chow(1:len_trim(chow)),'  band',hr(ibase+5),
     &   '  growth',hr(ibase+6)
      return
      end
C
C SUBROUTINE BEGIN ####################################################
      subroutine hf_list(hname,ierror)
      implicit none
      character*(*) hname
      integer ierror
      pointer (ipr,hr),(ipc,hc)
      real*8 hr(*)
      character*32 hc(*)
      integer nsrc,k,lenh
      character*132 cmess
      call hf_get(hname,ipr,ipc,nsrc,ierror)
      if(ierror.ne.0) return
      lenh=len_trim(hname)
      write(cmess,'(a,a,a,1pe10.3,a,1pe10.3,a,1pe10.3)')
     &   'hfield ',hname(1:lenh),': h_floor',hr(2),'  h_ceiling',hr(3),
     &   '  h_growth',hr(4)
      call hf_say(cmess)
      write(cmess,'(a,i3,a)') '   h = min(h_ceiling, max(h_floor, '//
     &   'smallest h_i)), over',nsrc,' sources:'
      call hf_say(cmess)
      call hf_say('   h_i = H + growth * max(0, distance - band)')
      do k=1,nsrc
         call hf_srcline(hr,hc,k,cmess)
         call hf_say(cmess)
      enddo
      do k=1,nsrc
         if(nint(hr(4+8*(k-1)+3)).eq.2)then
            call hf_say('   (h_attribute: H changes over the '//
     &         'source; h_i is the smallest over')
            call hf_say('   all its points)')
            goto 10
         endif
      enddo
   10 continue
      if(nsrc.eq.0) call hf_say('   (no sources: h is h_ceiling '//
     &   'everywhere)')
      return
      end
C
C SUBROUTINE BEGIN ####################################################
      subroutine hf_delete(hname,ierror)
      implicit none
      character*(*) hname
      integer ierror,nsrc,ier,lenh
      pointer (ipr,hr),(ipc,hc)
      real*8 hr(*)
      character*32 hc(*)
      call hf_get(hname,ipr,ipc,nsrc,ierror)
      if(ierror.ne.0) return
      lenh=len_trim(hname)
      call mmrelblk('hfr_'//hname(1:lenh),'hfield_lg',ipr,ier)
      call mmrelblk('hfc_'//hname(1:lenh),'hfield_lg',ipc,ier)
      call hf_say('hfield '//hname(1:lenh)//' deleted')
      return
      end
C
C SUBROUTINE BEGIN ####################################################
      subroutine hf_delatt(cmo,catt)
C     Delete attribute catt of cmo if it is there.
      implicit none
      character*(*) cmo,catt
      integer index,ier
      character*32 ctype,crank,clen,cinter,cpers,cio
      character*256 cbuf
      call cmo_get_attparam(catt,cmo,index,ctype,crank,clen,
     &   cinter,cpers,cio,ier)
      if(ier.eq.0)then
         cbuf='cmo/DELATT/'//cmo(1:len_trim(cmo))//'/'//
     &      catt(1:len_trim(catt))//' ; finish'
         call dotask(cbuf,ier)
      endif
      return
      end
C
C SUBROUTINE BEGIN ####################################################
      subroutine hfield_eval(hname,cmo,catt,hlow,iverb,ierror)
C
C     h of hfield hname at the vertices of cmo, into the VDOUBLE
C     attribute catt (made if it is not there). hlow raises the floor
C     (createpts / poisson_disk passes its h_spacing_scalar; the eval
C     action passes 0). iverb 1: one line with the range of h.
C
      implicit none
      character*(*) hname,cmo,catt
      real*8 hlow
      integer iverb,ierror
C
      pointer (ipr,hr),(ipc,hc)
      real*8 hr(*)
      character*32 hc(*)
      pointer (iphm,hmin),(ipd,dist),(ipho,hout)
      pointer (ipx,xic),(ipy,yic),(ipz,zic)
      real*8 hmin(*),dist(*),hout(*),xic(*),yic(*),zic(*)
      integer nsrc,nn,ne,ilen,ity,ier,k,i,ibase,kind,ihow,lc,ls,
     &   lenh,index
      real*8 hfl,hce,hh,hfac,hband,hgr,hi,dd,hlo,hhi
      character*32 csrc,csatt,ccur,ctype,crank,clen,cinter,cpers,cio,
     &   cnow
      character*256 cbuf
      character*132 cmess
C
      call hf_get(hname,ipr,ipc,nsrc,ierror)
      if(ierror.ne.0) return
      lenh=len_trim(hname)
      lc=len_trim(cmo)
      call cmo_exist(cmo,ier)
      if(ier.ne.0)then
         call hf_err('eval: mesh object '//cmo(1:lc)//
     &      ' does not exist')
         ierror=1
         return
      endif
      call cmo_get_info('nnodes',cmo,nn,ilen,ity,ier)
      if(nn.le.0)then
         call hf_err('eval: mesh object '//cmo(1:lc)//
     &      ' has no vertices')
         ierror=1
         return
      endif
      call cmo_get_attparam(catt,cmo,index,ctype,crank,clen,
     &   cinter,cpers,cio,ier)
      if(ier.eq.0)then
         if(ctype(1:7).ne.'VDOUBLE' .or. clen(1:6).ne.'nnodes' .or.
     &      crank(1:6).ne.'scalar')then
            call hf_err('eval: '//catt(1:len_trim(catt))//
     &         ' is not a VDOUBLE scalar vertex attribute of '//
     &         cmo(1:lc))
            ierror=1
            return
         endif
      endif
C
      hfl=max(hr(2),hlow)
      hce=max(hr(3),hfl)
      call cmo_get_name(ccur,ier)
      call mmgetblk('hf_hmin','hfield_lg_w',iphm,nn,2,ier)
      if(ier.ne.0)then
         call hf_err('eval: no memory')
         ierror=1
         return
      endif
      do i=1,nn
         hmin(i)=hce
      enddo
C
C     The commands below write nothing (hf_quiet); hfield's own lines
C     still print.
C
      call hf_quiet(1)
      do k=1,nsrc
         ibase=4+8*(k-1)
         kind=nint(hr(ibase+1))
         hh=hr(ibase+2)
         ihow=nint(hr(ibase+3))
         hfac=hr(ibase+4)
         hband=hr(ibase+5)
         hgr=hr(ibase+6)
         csrc=hc(2*k-1)
         csatt=hc(2*k)
         ls=len_trim(csrc)
         call cmo_exist(csrc,ier)
         if(ier.ne.0)then
            call hf_err('eval: source '//csrc(1:ls)//
     &         ' no longer exists')
            ierror=1
            goto 900
         endif
         call cmo_get_info('nnodes',csrc,i,ilen,ity,ier)
         if(i.le.0)then
            call hf_err('eval: source '//csrc(1:ls)//
     &         ' has no vertices')
            ierror=1
            goto 900
         endif
         call cmo_get_info('nelements',csrc,ne,ilen,ity,ier)
C
C        h_attribute: the smallest value over the source's points.
C
         if(ihow.eq.2)then
            call cmo_get_info('xic',cmo,ipx,ilen,ity,ier)
            call cmo_get_info('yic',cmo,ipy,ilen,ity,ier)
            call cmo_get_info('zic',cmo,ipz,ilen,ity,ier)
            call mmfindbk('hf_hmin','hfield_lg_w',iphm,ilen,ier)
            call hf_graded(csrc,csatt,hfac,hband,hgr,nn,xic,yic,zic,
     &         hmin,ierror)
            if(ierror.ne.0) goto 900
            goto 70
         endif
C
C        A polygon of vertices (inside, no cells): hf_inside measures
C        the distance as well.
C
         if(kind.eq.2 .and. ne.le.0)then
            call mmgetblk('hf_d','hfield_lg_w',ipd,nn,2,ier)
            call cmo_get_info('xic',cmo,ipx,ilen,ity,ier)
            call cmo_get_info('yic',cmo,ipy,ilen,ity,ier)
            call cmo_get_info('zic',cmo,ipz,ilen,ity,ier)
            call hf_inside(csrc,nn,xic,yic,zic,dist,1,ierror)
            if(ierror.ne.0) goto 900
            goto 60
         endif
C
C        The distance to the source: its cells when it has any.
C
         call hf_delatt(cmo,'hf_tmp_dist')
         cbuf='compute/distance_field/'//cmo(1:lc)//'/'//
     &      csrc(1:ls)//'/hf_tmp_dist'
         if(ne.gt.0) cbuf=cbuf(1:len_trim(cbuf))//'/facet'
         cbuf=cbuf(1:len_trim(cbuf))//' ; finish'
         call dotask(cbuf,ier)
         call cmo_get_info('hf_tmp_dist',cmo,ipd,ilen,ity,ier)
         if(ier.ne.0)then
            call hf_err('eval: the distance to '//csrc(1:ls)//
     &         ' could not be computed')
            ierror=1
            goto 900
         endif
C
         call cmo_get_info('hf_tmp_dist',cmo,ipd,ilen,ity,ier)
C
         if(kind.eq.2)then
            call cmo_get_info('xic',cmo,ipx,ilen,ity,ier)
            call cmo_get_info('yic',cmo,ipy,ilen,ity,ier)
            call cmo_get_info('zic',cmo,ipz,ilen,ity,ier)
            call hf_inside(csrc,nn,xic,yic,zic,dist,0,ierror)
            if(ierror.ne.0) goto 900
         endif
C
   60    continue
         call mmfindbk('hf_hmin','hfield_lg_w',iphm,ilen,ier)
         do i=1,nn
            if(ihow.eq.0)then
               hi=hr(2)
            else
               hi=hh
            endif
            dd=max(0.0d0,dist(i)-hband)
            hi=hi+hgr*dd
            if(hi.lt.hmin(i)) hmin(i)=hi
         enddo
         if(kind.eq.2 .and. ne.le.0)then
            call mmrelblk('hf_d','hfield_lg_w',ipd,ier)
         else
            call hf_delatt(cmo,'hf_tmp_dist')
         endif
   70    continue
      enddo
C
      call cmo_get_attparam(catt,cmo,index,ctype,crank,clen,
     &   cinter,cpers,cio,ier)
      if(ier.ne.0)then
         cbuf='cmo/addatt/'//cmo(1:lc)//'/'//catt(1:len_trim(catt))//
     &      '/VDOUBLE/scalar/nnodes ; finish'
         call dotask(cbuf,ier)
      endif
      call cmo_get_info(catt,cmo,ipho,ilen,ity,ier)
      if(ier.ne.0)then
         call hf_err('eval: could not make '//catt(1:len_trim(catt)))
         ierror=1
         goto 900
      endif
      call mmfindbk('hf_hmin','hfield_lg_w',iphm,ilen,ier)
      hlo=hce
      hhi=hfl
      do i=1,nn
         hout(i)=min(hce,max(hfl,hmin(i)))
         hlo=min(hlo,hout(i))
         hhi=max(hhi,hout(i))
      enddo
      if(iverb.ne.0)then
         write(cmess,'(7a,i0,a,1pe10.3,a,1pe10.3)')
     &      'hfield ',hname(1:lenh),' eval ',cmo(1:lc),'/',
     &      catt(1:len_trim(catt)),': ',nn,' vertices, h',hlo,' to',
     &      hhi
         if(len_trim(cmess).le.79)then
            call hf_say(cmess)
         else
C           Long names: two lines, so none is longer than 80.
            write(cmess,'(7a,i0,a)')
     &         'hfield ',hname(1:lenh),' eval ',cmo(1:lc),'/',
     &         catt(1:len_trim(catt)),': ',nn,' vertices,'
            call hf_say(cmess)
            write(cmess,'(a,1pe10.3,a,1pe10.3)') '   h',hlo,' to',hhi
            call hf_say(cmess)
         endif
      endif
C
  900 continue
      call mmrelprt('hfield_lg_w',ier)
C     Select the mesh object that was current, if it changed (no
C     command run when nothing did: an ERROR then names the
C     user's command, not the last one run inside).
      call cmo_get_name(cnow,ier)
      if(ccur.ne.' ' .and. cnow.ne.ccur)then
         cbuf='cmo/select/'//ccur(1:len_trim(ccur))//' ; finish'
         call dotask(cbuf,ier)
      endif
      call hf_quiet(0)
      return
      end
C
C SUBROUTINE BEGIN ####################################################
      subroutine hf_graded(csrc,catt,hfac,hband,hgr,nq,xq,yq,zq,hq,
     &   ierror)
C
C #####################################################################
C
C     PURPOSE -
C
C     The h_attribute term of an hfield at NQ query vertices.  Every
C     point p of the source limits h everywhere: at the distance
C     |x-p| from p, h is at most
C
C        H(p) + hgr * max(0, |x-p| - hband)
C
C     and HQ is lowered to the smallest of these limits.  H is
C     hfac times the attribute CATT, given at the source's vertices:
C     linear along its lines, barycentric over its triangles.  Quads
C     are cut into 4 triangles at their center with hextotet / 4 (as
C     compute / distance_field / facet does), which gives the center
C     the mean of the 4 vertices' attribute.  A source with no cells
C     has only its vertices.
C
C     HOW -
C
C     1. The list of triangles.  A line (a,b) is the triangle (a,b,b),
C        a vertex (a,a,a).
C     2. The k-D tree of kdtree.f over them, and HNODE: the smallest
C        H below each node.
C     3. For each query vertex a walk down the tree, the nearer child
C        first.  A node is skipped when even its smallest H at the
C        distance of its box is no lower than the best so far.  The
C        triangle that won for the query vertex before is tried
C        first: neighbors mostly have the same one.
C        hf_facetmin gives the exact smallest limit of one triangle.
C
C     INPUT  - csrc,catt      source mesh object, its attribute
C              hfac           h_factor
C              hband,hgr      h_band, h_growth of this source
C              nq,xq,yq,zq    the query vertices
C     IN/OUT - hq             the smallest h so far at each of them
C     OUTPUT - ierror         0 = ok
C
C #####################################################################
C
      implicit none
      include 'local_element.h'
      character*(*) csrc,catt
      integer nq,ierror
      real*8 hfac,hband,hgr,xq(*),yq(*),zq(*),hq(*)
C
      pointer (ipxs,xs),(ipys,ys),(ipzs,zs),(ipat,atts)
      pointer (ipitet,itet),(ipitoff,itetoff),(ipityp,itettyp)
      pointer (iphf,hf),(ipitri,itri),(iplink,linkt),(ipsbox,sbox),
     &   (iphn,hnode)
      real*8 xs(*),ys(*),zs(*),atts(*),hf(*),sbox(2,3,*),hnode(*)
      integer itet(*),itetoff(*),itettyp(*),itri(3,*),linkt(*)
C
      integer nn,ne,nt,ilen,ity,ier,i,k,it,ioff,node,ic,last,itop,
     &   istack(200),n1,n2
      real*8 best,h,b1,b2,rstack(200),hf_boxmin
      logical ltmp
      character*32 isub,cmo
      character*256 cbuf
C
      isub='hf_graded'
      ierror=0
      cmo=csrc
      ltmp=.false.
      call cmo_get_info(catt,csrc,ipat,ilen,ity,ier)
      if(ier.ne.0)then
         call hf_err('eval: '//csrc(1:len_trim(csrc))//
     &      ' no longer has the attribute '//catt(1:len_trim(catt)))
         ierror=1
         return
      endif
C
C     Quads: the source is a copy cut into triangles.
C
      call cmo_get_info('nelements',csrc,ne,ilen,ity,ier)
      if(ne.gt.0)then
         call cmo_get_info('itettyp',csrc,ipityp,ilen,ity,ier)
         ltmp=itettyp(1).eq.ifelmqud
      endif
      if(ltmp)then
         cmo='hfield_graded_tmp'
         call cmo_exist(cmo,ier)
         if(ier.eq.0) call dotask('cmo/delete/hfield_graded_tmp ; '//
     &      'finish',ier)
         cbuf='hextotet/4/hfield_graded_tmp/'//
     &      csrc(1:len_trim(csrc))//' ; finish'
         call dotask(cbuf,ier)
         call cmo_exist(cmo,ier)
         if(ier.ne.0)then
            call hf_err('eval: hextotet / 4 of '//
     &         csrc(1:len_trim(csrc))//' failed')
            ierror=1
            return
         endif
      endif
C
C     1. The triangles.
C
      call cmo_get_info('nnodes',cmo,nn,ilen,ity,ier)
      call cmo_get_info('nelements',cmo,ne,ilen,ity,ier)
      call cmo_get_info('xic',cmo,ipxs,ilen,ity,ier)
      call cmo_get_info('yic',cmo,ipys,ilen,ity,ier)
      call cmo_get_info('zic',cmo,ipzs,ilen,ity,ier)
      call cmo_get_info(catt,cmo,ipat,ilen,ity,ier)
      nt=nn
      if(ne.gt.0) nt=ne
      call mmgetblk('hf',isub,iphf,nn,2,ier)
      call mmgetblk('itri',isub,ipitri,3*nt,1,ier)
      call mmgetblk('linkt',isub,iplink,2*nt,1,ier)
      call mmgetblk('sbox',isub,ipsbox,12*nt,2,ier)
      call mmgetblk('hnode',isub,iphn,2*nt,2,ier)
      if(ier.ne.0)then
         call hf_err('eval: no memory')
         ierror=1
         goto 9000
      endif
      do i=1,nn
         hf(i)=hfac*atts(i)
      enddo
      if(ne.le.0)then
         do i=1,nn
            itri(1,i)=i
            itri(2,i)=i
            itri(3,i)=i
         enddo
      else
         call cmo_get_info('itet',cmo,ipitet,ilen,ity,ier)
         call cmo_get_info('itetoff',cmo,ipitoff,ilen,ity,ier)
         call cmo_get_info('itettyp',cmo,ipityp,ilen,ity,ier)
         do it=1,ne
            ioff=itetoff(it)
            itri(1,it)=itet(ioff+1)
            itri(2,it)=itet(ioff+2)
            itri(3,it)=itet(ioff+2)
            if(itettyp(it).eq.ifelmtri) itri(3,it)=itet(ioff+3)
         enddo
      endif
C
C     2. The tree.  A node's children come after it in LINKT, so one
C     pass from the last node to the first fills HNODE.
C
      call kdtree(xs,ys,zs,itri,nt,linkt,sbox,ier)
      if(ier.ne.0)then
         call hf_err('eval: no k-D tree for '//
     &      csrc(1:len_trim(csrc)))
         ierror=1
         goto 9000
      endif
      do node=2*nt-1,1,-1
         k=linkt(node)
         if(k.lt.0)then
            hnode(node)=min(hf(itri(1,-k)),hf(itri(2,-k)),
     &         hf(itri(3,-k)))
         else
            hnode(node)=min(hnode(k),hnode(k+1))
         endif
      enddo
C
C     3. The query vertices.  ISTACK, RSTACK: the nodes still to look
C     at, and the lowest value each could give.
C
      last=0
      do i=1,nq
         best=hq(i)
         if(last.gt.0)then
            call hf_facetmin(xq(i),yq(i),zq(i),xs,ys,zs,hf,
     &         itri(1,last),hgr,hband,h)
            best=min(best,h)
         endif
         itop=1
         istack(1)=1
         rstack(1)=hf_boxmin(xq(i),yq(i),zq(i),sbox(1,1,1),hnode(1),
     &      hgr,hband)
         do while (itop.gt.0)
            node=istack(itop)
            b1=rstack(itop)
            itop=itop-1
            if(b1.lt.best)then
               ic=linkt(node)
               if(ic.lt.0)then
                  call hf_facetmin(xq(i),yq(i),zq(i),xs,ys,zs,hf,
     &               itri(1,-ic),hgr,hband,h)
                  if(h.lt.best)then
                     best=h
                     last=-ic
                  endif
               else
C                 Both children; the one that can be lower on top.
                  n1=ic
                  n2=ic+1
                  b1=hf_boxmin(xq(i),yq(i),zq(i),sbox(1,1,n1),
     &               hnode(n1),hgr,hband)
                  b2=hf_boxmin(xq(i),yq(i),zq(i),sbox(1,1,n2),
     &               hnode(n2),hgr,hband)
                  if(b1.lt.b2)then
                     n1=ic+1
                     n2=ic
                     h=b1
                     b1=b2
                     b2=h
                  endif
                  if(b1.lt.best)then
                     itop=itop+1
                     istack(itop)=n1
                     rstack(itop)=b1
                  endif
                  if(b2.lt.best)then
                     itop=itop+1
                     istack(itop)=n2
                     rstack(itop)=b2
                  endif
               endif
            endif
         enddo
         hq(i)=best
      enddo
C
 9000 continue
      call mmrelprt(isub,ier)
      if(ltmp) call dotask('cmo/delete/hfield_graded_tmp ; finish',
     &   ier)
      return
      end
C
C SUBROUTINE BEGIN ####################################################
      real*8 function hf_boxmin(px,py,pz,box,hlow,g,band)
C
C     PURPOSE -
C
C     The lowest value anything in a tree node's BOX could give at the
C     point P: the smallest H below the node (HLOW), as if it were at
C     the nearest point of the box.  G: h_growth, BAND: h_band.
C
C     The box is taken larger by the round-off of its coordinates, so
C     that a triangle that wins by a hair is not skipped.
C
      implicit none
      real*8 px,py,pz,box(2,3),hlow,g,band
      real*8 dx,dy,dz,e
      dx=max(0.0d0,box(1,1)-px,px-box(2,1))
      dy=max(0.0d0,box(1,2)-py,py-box(2,2))
      dz=max(0.0d0,box(1,3)-pz,pz-box(2,3))
      e=1.0d-14*(abs(px)+abs(py)+abs(pz))
      hf_boxmin=hlow+g*max(0.0d0,sqrt(dx*dx+dy*dy+dz*dz)*
     &   (1.0d0-1.0d-14)-e-band)
      return
      end
C
C SUBROUTINE BEGIN ####################################################
      subroutine hf_facetmin(px,py,pz,x,y,z,h,iv,g,band,hmin)
C
C #####################################################################
C
C     PURPOSE -
C
C     The smallest value over all points q of one triangle of
C
C        F(q) = H(q) + g * max(0, |P-q| - band)
C
C     with H barycentric (linear) from the triangle's vertices.
C     Exact: a formula, no sampling.
C
C     HOW -
C
C     F is convex, so its smallest value is where it stops going
C     down.  In the triangle's plane, start at the foot of P (P
C     projected on the plane, at the distance d).  Moving a length s
C     down the slope S of H lowers H by S*s, and lengthens the
C     distance to sqrt(d*d+s*s).
C
C     - S < g: the two balance at s = d*S/sqrt(g*g-S*S).  Within
C       BAND distance costs nothing, so s is at least
C       sqrt(band*band-d*d).  If that point is in the triangle it is
C       the answer.
C     - Otherwise (the point is outside, or S >= g) the smallest
C       value is on an edge: hf_segmin for the three edges.
C
C     Coordinates are taken relative to P, so nothing is lost at UTM
C     coordinates.  Lines (a,b,b), vertices (a,a,a) and triangles
C     with no area have edges only.
C
C     INPUT  - px,py,pz    the point P
C              x,y,z,h     coordinates and H of the source's vertices
C              iv          the triangle's three vertices
C              g,band      h_growth (> 0), h_band (>= 0)
C     OUTPUT - hmin        the smallest value
C
C #####################################################################
C
      implicit none
      real*8 px,py,pz,x(*),y(*),z(*),h(*),g,band,hmin
      integer iv(3)
      real*8 a(3),b(3),c(3),u(3),v(3),n(3),gr(3),ha,hb,hc,nn,
     &   d2,dn,ss,s,t,wv,ww,gv,gw,r
      integer k
C
      a(1)=x(iv(1))-px
      a(2)=y(iv(1))-py
      a(3)=z(iv(1))-pz
      b(1)=x(iv(2))-px
      b(2)=y(iv(2))-py
      b(3)=z(iv(2))-pz
      c(1)=x(iv(3))-px
      c(2)=y(iv(3))-py
      c(3)=z(iv(3))-pz
      ha=h(iv(1))
      hb=h(iv(2))
      hc=h(iv(3))
      if(iv(2).eq.iv(3))then
         call hf_segmin(a,b,ha,hb,g,band,hmin)
         return
      endif
C
C     u, v: two edges from a; n: their cross product, the normal.
C
      do k=1,3
         u(k)=b(k)-a(k)
         v(k)=c(k)-a(k)
      enddo
      n(1)=u(2)*v(3)-u(3)*v(2)
      n(2)=u(3)*v(1)-u(1)*v(3)
      n(3)=u(1)*v(2)-u(2)*v(1)
      nn=n(1)*n(1)+n(2)*n(2)+n(3)*n(3)
      if(nn.le.1.0d-20*(u(1)**2+u(2)**2+u(3)**2)*
     &   (v(1)**2+v(2)**2+v(3)**2)) goto 100
C
C     gr: the slope of H in the plane, a vector.  ss: its length
C     squared.
C
      gr(1)=((hb-ha)*(v(2)*n(3)-v(3)*n(2))+
     &   (hc-ha)*(n(2)*u(3)-n(3)*u(2)))/nn
      gr(2)=((hb-ha)*(v(3)*n(1)-v(1)*n(3))+
     &   (hc-ha)*(n(3)*u(1)-n(1)*u(3)))/nn
      gr(3)=((hb-ha)*(v(1)*n(2)-v(2)*n(1))+
     &   (hc-ha)*(n(1)*u(2)-n(2)*u(1)))/nn
      ss=gr(1)*gr(1)+gr(2)*gr(2)+gr(3)*gr(3)
      if(ss.ge.g*g) goto 100
C
C     The foot of P: its distance (d2, squared) and its barycentric
C     weights wv, ww at b and c.  gv, gw: the same for the slope.
C
      dn=a(1)*n(1)+a(2)*n(2)+a(3)*n(3)
      d2=dn*dn/nn
      call hf_bary(-a(1),-a(2),-a(3),u,v,n,nn,wv,ww)
      s=0.0d0
      if(ss.gt.0.0d0)then
         call hf_bary(gr(1),gr(2),gr(3),u,v,n,nn,gv,gw)
         r=sqrt(ss)
         s=max(sqrt(d2)*r/sqrt(g*g-ss),
     &      sqrt(max(0.0d0,band*band-d2)))
         t=s/r
         wv=wv-t*gv
         ww=ww-t*gw
      endif
      if(wv.ge.0.0d0 .and. ww.ge.0.0d0 .and. wv+ww.le.1.0d0)then
         hmin=ha+wv*(hb-ha)+ww*(hc-ha)+
     &      g*max(0.0d0,sqrt(d2+s*s)-band)
         return
      endif
C
C     The edges.
C
  100 continue
      call hf_segmin(a,b,ha,hb,g,band,hmin)
      call hf_segmin(b,c,hb,hc,g,band,r)
      hmin=min(hmin,r)
      call hf_segmin(c,a,hc,ha,g,band,r)
      hmin=min(hmin,r)
      return
      end
C
C SUBROUTINE BEGIN ####################################################
      subroutine hf_bary(wx,wy,wz,u,v,n,nn,wv,ww)
C
C     PURPOSE -
C
C     The vector W in the plane of the edges U and V as W = wv*U +
C     ww*V (a part of W out of the plane is ignored).  N = U x V, NN
C     its length squared.
C
      implicit none
      real*8 wx,wy,wz,u(3),v(3),n(3),nn,wv,ww
      wv=((wy*v(3)-wz*v(2))*n(1)+(wz*v(1)-wx*v(3))*n(2)+
     &   (wx*v(2)-wy*v(1))*n(3))/nn
      ww=((u(2)*wz-u(3)*wy)*n(1)+(u(3)*wx-u(1)*wz)*n(2)+
     &   (u(1)*wy-u(2)*wx)*n(3))/nn
      return
      end
C
C SUBROUTINE BEGIN ####################################################
      subroutine hf_segmin(a,b,ha,hb,g,band,hmin)
C
C     PURPOSE -
C
C     hf_facetmin's smallest value over one line segment a-b, with H
C     linear from ha to hb.  a and b are relative to the point P.
C
C     HOW -  The same balance along the line: from the foot of P (at
C     t0 along the segment, the distance d from P) a length s toward
C     the lower end.  F is convex along the line, so if that point is
C     past an end of the segment, the end is the answer; so is the
C     lower end when H falls faster than g.
C
      implicit none
      real*8 a(3),b(3),ha,hb,g,band,hmin
      real*8 e(3),q(3),el2,el,t0,d2,s,sl,t,w
      integer k
C
      el2=0.0d0
      t0=0.0d0
      do k=1,3
         e(k)=b(k)-a(k)
         el2=el2+e(k)*e(k)
         t0=t0-a(k)*e(k)
      enddo
      t=0.0d0
      if(el2.gt.0.0d0)then
         el=sqrt(el2)
         t0=t0/el
         d2=0.0d0
         do k=1,3
            d2=d2+(a(k)+t0*(e(k)/el))**2
         enddo
C        sl: how fast H falls toward the lower end.
         sl=abs(hb-ha)/el
         if(sl.ge.g)then
            s=2.0d0*el+abs(t0)
         elseif(sl.gt.0.0d0)then
            s=max(sqrt(d2)*sl/sqrt(g*g-sl*sl),
     &         sqrt(max(0.0d0,band*band-d2)))
         else
            s=0.0d0
         endif
         if(hb.gt.ha) s=-s
         t=min(1.0d0,max(0.0d0,(t0+s)/el))
      endif
C     The value at the weight t on b.
      w=0.0d0
      do k=1,3
         q(k)=a(k)+t*e(k)
         w=w+q(k)*q(k)
      enddo
      hmin=ha+t*(hb-ha)+g*max(0.0d0,sqrt(w)-band)
      return
      end
C
C SUBROUTINE BEGIN ####################################################
      subroutine hf_dump(hname,cfile,n,ierror)
C
C     h on an n x n x n lattice (n x n when the sources are flat in
C     z) over the bounding box of the sources' vertices, written with
C     dump / avs.
C
      implicit none
      character*(*) hname,cfile
      integer n,ierror
      pointer (ipr,hr),(ipc,hc)
      real*8 hr(*)
      character*32 hc(*)
      pointer (ipx,xic),(ipy,yic),(ipz,zic)
      real*8 xic(*),yic(*),zic(*)
      integer nsrc,k,i,nn,ilen,ity,ier,nx,ny,nz
      real*8 bmin(3),bmax(3),diag,tol
      character*32 ccur,ctmp,cs,cnow
      character*512 cbuf
C
      call hf_get(hname,ipr,ipc,nsrc,ierror)
      if(ierror.ne.0) return
      if(n.lt.2)then
         call hf_err('dump: n must be at least 2')
         ierror=1
         return
      endif
      if(nsrc.eq.0)then
         call hf_err('dump: the hfield has no sources, so no '//
     &      'bounding box')
         ierror=1
         return
      endif
      do i=1,3
         bmin(i)=1.0d99
         bmax(i)=-1.0d99
      enddo
      do k=1,nsrc
         cs=hc(2*k-1)
         call cmo_exist(cs,ier)
         if(ier.ne.0)then
            call hf_err('dump: source '//cs(1:len_trim(cs))//
     &         ' no longer exists')
            ierror=1
            return
         endif
         call cmo_get_info('nnodes',cs,nn,ilen,ity,ier)
         call cmo_get_info('xic',cs,ipx,ilen,ity,ier)
         call cmo_get_info('yic',cs,ipy,ilen,ity,ier)
         call cmo_get_info('zic',cs,ipz,ilen,ity,ier)
         do i=1,nn
            bmin(1)=min(bmin(1),xic(i))
            bmax(1)=max(bmax(1),xic(i))
            bmin(2)=min(bmin(2),yic(i))
            bmax(2)=max(bmax(2),yic(i))
            bmin(3)=min(bmin(3),zic(i))
            bmax(3)=max(bmax(3),zic(i))
         enddo
      enddo
      diag=sqrt((bmax(1)-bmin(1))**2+(bmax(2)-bmin(2))**2+
     &   (bmax(3)-bmin(3))**2)
      tol=1.0d-9*max(diag,1.0d0)
      nx=n
      ny=n
      nz=n
      if(bmax(1)-bmin(1).le.tol) nx=1
      if(bmax(2)-bmin(2).le.tol) ny=1
      if(bmax(3)-bmin(3).le.tol) nz=1
      if(nx+ny+nz.lt.2*n)then
         call hf_err('dump: the sources lie on a line or a point; '//
     &      'no lattice to make')
         ierror=1
         return
      endif
C
      call cmo_get_name(ccur,ier)
      call hf_quiet(1)
      ctmp='hfield_dump_tmp'
      call cmo_exist(ctmp,ier)
      if(ier.eq.0) call dotask('cmo/delete/hfield_dump_tmp ; finish',
     &   ier)
      call dotask('cmo/create/hfield_dump_tmp ; finish',ier)
      write(cbuf,'(a,3(i6,a),3(1pe22.14,a),3(1pe22.14,a),a)')
     &   'createpts/brick/xyz/',nx,',',ny,',',nz,'/',
     &   bmin(1),',',bmin(2),',',bmin(3),'/',
     &   bmax(1),',',bmax(2),',',bmax(3),'/',' 1,1,1 ; finish'
      call dotask(cbuf,ier)
      call hfield_eval(hname,ctmp,'h_field',0.0d0,1,ierror)
      if(ierror.eq.0)then
         cbuf='dump/avs/'//cfile(1:len_trim(cfile))//
     &      '/hfield_dump_tmp ; finish'
         call dotask(cbuf,ier)
      endif
      call dotask('cmo/delete/hfield_dump_tmp ; finish',ier)
C     Select the mesh object that was current, if it changed (no
C     command run when nothing did: an ERROR then names the
C     user's command, not the last one run inside).
      call cmo_get_name(cnow,ier)
      if(ccur.ne.' ' .and. ccur.ne.ctmp .and. cnow.ne.ccur)then
         cbuf='cmo/select/'//ccur(1:len_trim(ccur))//' ; finish'
         call dotask(cbuf,ier)
      endif
      call hf_quiet(0)
      return
      end
C
C SUBROUTINE BEGIN ####################################################
      subroutine hf_inside(csrc,nq,xq,yq,zq,dist,idist,ierror)
C
C     dist(i) = 0 for the query vertices inside csrc. 3D (triangles or
C     quads): hf_sheet_inside, against the normals. 2D (lines, or a
C     polygon of vertices): the winding number of the consistently
C     oriented lines (hf_surf), with the even-odd rule, so a loop
C     inside a loop has its hole outside. Coordinates relative to the
C     source's first vertex. idist 1 (a polygon of vertices, which
C     has no cells for compute / distance_field): dist is first set
C     here, to the distance to the polygon's sides.
C
      implicit none
      character*(*) csrc
      integer nq,idist,ierror
      real*8 xq(*),yq(*),zq(*),dist(*)
      pointer (ipfv,ifv),(ipsx,sx),(ipsy,sy),(ipsz,sz)
      integer ifv(*)
      real*8 sx(*),sy(*),sz(*)
      integer nvf,nf,ns,ilen,ier,i,j,i1,i2,iw
      real*8 x0,y0,z0,px,py,pz,ax,ay,az,bx,by,bz,
     &   wsum,pi,tol,bmin(3),bmax(3),t,d2,dmin2
C
      call hf_surf(csrc,1,nvf,nf,ns,ierror)
      if(ierror.ne.0) return
      call mmfindbk('hf_fv','hfield_lg_s',ipfv,ilen,ier)
      call mmfindbk('hf_sx','hfield_lg_s',ipsx,ilen,ier)
      call mmfindbk('hf_sy','hfield_lg_s',ipsy,ilen,ier)
      call mmfindbk('hf_sz','hfield_lg_s',ipsz,ilen,ier)
      pi=4.0d0*atan(1.0d0)
      x0=sx(1)
      y0=sy(1)
      z0=sz(1)
      do j=1,3
         bmin(j)=1.0d99
         bmax(j)=-1.0d99
      enddo
      do i=1,ns
         sx(i)=sx(i)-x0
         sy(i)=sy(i)-y0
         sz(i)=sz(i)-z0
         bmin(1)=min(bmin(1),sx(i))
         bmax(1)=max(bmax(1),sx(i))
         bmin(2)=min(bmin(2),sy(i))
         bmax(2)=max(bmax(2),sy(i))
         bmin(3)=min(bmin(3),sz(i))
         bmax(3)=max(bmax(3),sz(i))
      enddo
      tol=1.0d-9*max(1.0d0,bmax(1)-bmin(1),bmax(2)-bmin(2),
     &   bmax(3)-bmin(3))
C
      if(idist.eq.1)then
         do i=1,nq
            px=xq(i)-x0
            py=yq(i)-y0
            pz=zq(i)-z0
            dmin2=1.0d99
            do j=1,nf
               i1=ifv(2*j-1)
               i2=ifv(2*j)
               bx=sx(i2)-sx(i1)
               by=sy(i2)-sy(i1)
               bz=sz(i2)-sz(i1)
               ax=px-sx(i1)
               ay=py-sy(i1)
               az=pz-sz(i1)
               t=bx*bx+by*by+bz*bz
               if(t.gt.0.0d0) t=max(0.0d0,min(1.0d0,
     &            (ax*bx+ay*by+az*bz)/t))
               d2=(ax-t*bx)**2+(ay-t*by)**2+(az-t*bz)**2
               dmin2=min(dmin2,d2)
            enddo
            dist(i)=sqrt(dmin2)
         enddo
      endif
C
C
C     3D: LaGriT's sheet test (shttstv: the k-D tree of the triangles,
C     then the normal of the nearest triangle, edge or vertex): inside
C     is lt, the side against the normals, as for region / lt.
C
      if(nvf.eq.3)then
         call mmrelprt('hfield_lg_s',ier)
         call hf_sheet_inside(csrc,nq,xq,yq,zq,dist,ierror)
         return
      endif
C
      do i=1,nq
         if(dist(i).le.0.0d0) goto 50
         px=xq(i)-x0
         py=yq(i)-y0
         pz=zq(i)-z0
         if(px.lt.bmin(1)-tol .or. px.gt.bmax(1)+tol .or.
     &      py.lt.bmin(2)-tol .or. py.gt.bmax(2)+tol) goto 50
         wsum=0.0d0
         do j=1,nf
            i1=ifv(2*j-1)
            i2=ifv(2*j)
            ax=sx(i1)-px
            ay=sy(i1)-py
            bx=sx(i2)-px
            by=sy(i2)-py
            wsum=wsum+atan2(ax*by-ay*bx,ax*bx+ay*by)
         enddo
         iw=nint(abs(wsum)/(2.0d0*pi))
         if(mod(iw,2).eq.1) dist(i)=0.0d0
   50    continue
      enddo
      call mmrelprt('hfield_lg_s',ier)
      return
      end
C
C SUBROUTINE BEGIN ####################################################
      subroutine hf_surf(csrc,ikeep,nvf,nf,ns,ierror)
C
C     Check that csrc is closed, and orient its cells consistently.
C
C     Cells: only triangles or only quads (a surface, 3D), or only
C     lines (a loop, 2D). A ridge is an edge of a triangle or quad,
C     or an end vertex of a line. Closed: every ridge is shared by
C     exactly two cells. Two cells agree in orientation when they go
C     along their shared edge in opposite directions (a line: one
C     starts where the other ends). Surfaces (3D) must agree
C     everywhere (an ERROR if not: inside is decided from the user's
C     normals); loops (2D) are flipped as needed, one connected piece
C     at a time.
C
C     ikeep 1: the oriented facets are left in partition hfield_lg_s:
C        hf_fv  (nvf*nf) vertex numbers; nvf 3 triangles, 2 lines;
C               each quad is 4 triangles to its center
C        hf_sx, hf_sy, hf_sz (ns) the coordinates: the vertices of
C               csrc, then the quad centers
C     The caller releases the partition. ikeep 0: check only.
C
      implicit none
      include 'local_element.h'
      character*(*) csrc
      integer ikeep,nvf,nf,ns,ierror
      pointer (ipitet,itet),(ipitetoff,itetoff),(ipitettyp,itettyp)
      integer itet(*),itetoff(*),itettyp(*)
      pointer (ipx,xic),(ipy,yic),(ipz,zic)
      real*8 xic(*),yic(*),zic(*)
      pointer (ipkey,ikey),(ipsg,isg),(ipperm,iperm),(ippart,ipart),
     &   (ipflip,iflip),(ipque,ique),(ipfv,ifv)
      integer ikey(*),isg(*),iperm(*),ipart(*),iflip(*),ique(*),
     &   ifv(*)
      pointer (ipsx,sx),(ipsy,sy),(ipsz,sz)
      real*8 sx(*),sy(*),sz(*)
      integer nn,ne,ilen,ity,ier,it,ntri,nlin,nqud,noth,nvc,nrc,nr,
     &   ic,ir,jr,ia,ib,i,j,nbad,ihead,itail,ic1,ic2,iwant,ioff,
     &   iq,ls
      character*132 cmess
C
      ierror=0
      ls=len_trim(csrc)
      call cmo_get_info('nnodes',csrc,nn,ilen,ity,ier)
      call cmo_get_info('nelements',csrc,ne,ilen,ity,ier)
      if(ne.le.0)then
C
C        No cells: the vertices in order are a closed polygon (as for
C        createpts / poisson_disk / 2d_polygon).
C
         if(nn.lt.3)then
            call hf_err('inside: '//csrc(1:ls)//' has no cells and '//
     &         'fewer than 3 vertices, so it is not a polygon')
            ierror=1
            return
         endif
         nvf=2
         nf=nn
         ns=nn
         if(ikeep.eq.0) return
         call cmo_get_info('xic',csrc,ipx,ilen,ity,ier)
         call cmo_get_info('yic',csrc,ipy,ilen,ity,ier)
         call cmo_get_info('zic',csrc,ipz,ilen,ity,ier)
         call mmgetblk('hf_fv','hfield_lg_s',ipfv,2*nf,1,ier)
         call mmgetblk('hf_sx','hfield_lg_s',ipsx,ns,2,ier)
         call mmgetblk('hf_sy','hfield_lg_s',ipsy,ns,2,ier)
         call mmgetblk('hf_sz','hfield_lg_s',ipsz,ns,2,ier)
         do i=1,nn
            sx(i)=xic(i)
            sy(i)=yic(i)
            sz(i)=zic(i)
            ifv(2*i-1)=i
            ifv(2*i)=mod(i,nn)+1
         enddo
         return
      endif
      call cmo_get_info('itet',csrc,ipitet,ilen,ity,ier)
      call cmo_get_info('itetoff',csrc,ipitetoff,ilen,ity,ier)
      call cmo_get_info('itettyp',csrc,ipitettyp,ilen,ity,ier)
      ntri=0
      nlin=0
      nqud=0
      noth=0
      do it=1,ne
         if(itettyp(it).eq.ifelmtri)then
            ntri=ntri+1
         elseif(itettyp(it).eq.ifelmlin)then
            nlin=nlin+1
         elseif(itettyp(it).eq.ifelmqud)then
            nqud=nqud+1
         else
            noth=noth+1
         endif
      enddo
      if(noth.gt.0 .or. ntri.ne.ne .and. nqud.ne.ne .and.
     &   nlin.ne.ne)then
         call hf_err('inside: '//csrc(1:ls)//' must have only '//
     &      'triangles, only quads, or only lines')
         ierror=1
         return
      endif
      if(ntri.eq.ne)then
         nvc=3
         nrc=3
      elseif(nqud.eq.ne)then
         nvc=4
         nrc=4
      else
         nvc=2
         nrc=2
      endif
      nr=ne*nrc
      call mmgetblk('hf_key','hfield_lg_s',ipkey,nr,1,ier)
      call mmgetblk('hf_sg','hfield_lg_s',ipsg,nr,1,ier)
      call mmgetblk('hf_perm','hfield_lg_s',ipperm,nr,1,ier)
      call mmgetblk('hf_part','hfield_lg_s',ippart,nr,1,ier)
      call mmgetblk('hf_flip','hfield_lg_s',ipflip,ne,1,ier)
      call mmgetblk('hf_que','hfield_lg_s',ipque,ne,1,ier)
      if(ier.ne.0)then
         call hf_err('inside: no memory')
         ierror=1
         goto 900
      endif
C
C     The ridges, with +1 or -1 for the direction the cell takes.
C
      do ic=1,ne
         ioff=itetoff(ic)
         do j=1,nrc
            ir=(ic-1)*nrc+j
            if(nvc.eq.2)then
               ikey(ir)=itet(ioff+j)
               isg(ir)=3-2*j
            else
               ia=itet(ioff+j)
               ib=itet(ioff+mod(j,nvc)+1)
               ikey(ir)=min(ia,ib)*(nn+1)+max(ia,ib)
               isg(ir)=1
               if(ia.gt.ib) isg(ir)=-1
            endif
            iperm(ir)=ir
            ipart(ir)=0
         enddo
      enddo
      call hf_hsort(nr,ikey,iperm)
      nbad=0
      i=1
      do while(i.le.nr)
         j=i
         do while(j.lt.nr)
            if(ikey(iperm(j+1)).ne.ikey(iperm(i))) goto 20
            j=j+1
         enddo
   20    continue
         if(j-i+1.eq.2)then
            ipart(iperm(i))=iperm(j)
            ipart(iperm(j))=iperm(i)
         else
            nbad=nbad+1
         endif
         i=j+1
      enddo
      if(nbad.gt.0)then
         if(nvc.eq.2)then
            write(cmess,'(a,a,a,i10,a)') 'inside: ',csrc(1:ls),
     &      ' is not a closed loop:',nbad,
     &      ' vertices are not on exactly two lines'
         else
            write(cmess,'(a,a,a,i10,a)') 'inside: ',csrc(1:ls),
     &      ' is not a closed surface:',nbad,
     &      ' edges are not shared by exactly two cells'
         endif
         call hf_err(cmess)
         ierror=1
         goto 900
      endif
C
C     Orient, one connected piece at a time.
C
      do ic=1,ne
         iflip(ic)=-1
      enddo
      do ic=1,ne
         if(iflip(ic).ge.0) goto 40
         iflip(ic)=0
         ihead=1
         itail=1
         ique(1)=ic
         do while(ihead.le.itail)
            ic1=ique(ihead)
            ihead=ihead+1
            do j=1,nrc
               ir=(ic1-1)*nrc+j
               jr=ipart(ir)
               ic2=(jr-1)/nrc+1
               iwant=iflip(ic1)
               if(isg(ir).eq.isg(jr)) iwant=1-iwant
               if(iflip(ic2).lt.0)then
                  iflip(ic2)=iwant
                  itail=itail+1
                  ique(itail)=ic2
               elseif(iflip(ic2).ne.iwant)then
                  call hf_err('inside: '//csrc(1:ls)//' cannot be '//
     &               'oriented (a one-sided surface)')
                  ierror=1
                  goto 900
               endif
            enddo
         enddo
   40    continue
      enddo
C
C     3D: the user's orientation is used as given (inside is the lt
C     side, against the normals), so every piece must already be
C     oriented one way. 2D loops are oriented here.
C
      if(nvc.ne.2)then
         nbad=0
         do ic=1,ne
            if(iflip(ic).eq.1) nbad=nbad+1
         enddo
         if(nbad.gt.0)then
            write(cmess,'(a,a,a,i10,a)') 'inside: ',csrc(1:ls),
     &         ' is not oriented the same way everywhere:',
     &         min(nbad,ne-nbad),' cells are turned over'
            call hf_err(cmess)
            ierror=1
            goto 900
         endif
      endif
      if(ikeep.eq.0) goto 900
C
C     The oriented facets.
C
      call cmo_get_info('xic',csrc,ipx,ilen,ity,ier)
      call cmo_get_info('yic',csrc,ipy,ilen,ity,ier)
      call cmo_get_info('zic',csrc,ipz,ilen,ity,ier)
      ns=nn
      nf=ne
      nvf=3
      if(nvc.eq.2) nvf=2
      if(nvc.eq.4)then
         ns=nn+ne
         nf=4*ne
      endif
      call mmgetblk('hf_fv','hfield_lg_s',ipfv,nvf*nf,1,ier)
      call mmgetblk('hf_sx','hfield_lg_s',ipsx,ns,2,ier)
      call mmgetblk('hf_sy','hfield_lg_s',ipsy,ns,2,ier)
      call mmgetblk('hf_sz','hfield_lg_s',ipsz,ns,2,ier)
      if(ier.ne.0)then
         call hf_err('inside: no memory')
         ierror=1
         goto 900
      endif
      do i=1,nn
         sx(i)=xic(i)
         sy(i)=yic(i)
         sz(i)=zic(i)
      enddo
      do ic=1,ne
         ioff=itetoff(ic)
         if(nvc.eq.3)then
            ifv(3*ic-2)=itet(ioff+1)
            ifv(3*ic-1)=itet(ioff+2)
            ifv(3*ic)=itet(ioff+3)
            if(iflip(ic).eq.1)then
               ifv(3*ic-1)=itet(ioff+3)
               ifv(3*ic)=itet(ioff+2)
            endif
         elseif(nvc.eq.2)then
            ifv(2*ic-1)=itet(ioff+1)
            ifv(2*ic)=itet(ioff+2)
            if(iflip(ic).eq.1)then
               ifv(2*ic-1)=itet(ioff+2)
               ifv(2*ic)=itet(ioff+1)
            endif
         else
            iq=nn+ic
            sx(iq)=0.0d0
            sy(iq)=0.0d0
            sz(iq)=0.0d0
            do j=1,4
               ia=itet(ioff+j)
               sx(iq)=sx(iq)+0.25d0*xic(ia)
               sy(iq)=sy(iq)+0.25d0*yic(ia)
               sz(iq)=sz(iq)+0.25d0*zic(ia)
            enddo
            do j=1,4
               ia=itet(ioff+j)
               ib=itet(ioff+mod(j,4)+1)
               ir=4*(ic-1)+j
               ifv(3*ir-2)=iq
               ifv(3*ir-1)=ia
               ifv(3*ir)=ib
               if(iflip(ic).eq.1)then
                  ifv(3*ir-1)=ib
                  ifv(3*ir)=ia
               endif
            enddo
         endif
      enddo
      call mmrelblk('hf_key','hfield_lg_s',ipkey,ier)
      call mmrelblk('hf_sg','hfield_lg_s',ipsg,ier)
      call mmrelblk('hf_perm','hfield_lg_s',ipperm,ier)
      call mmrelblk('hf_part','hfield_lg_s',ippart,ier)
      call mmrelblk('hf_flip','hfield_lg_s',ipflip,ier)
      call mmrelblk('hf_que','hfield_lg_s',ipque,ier)
      return
C
  900 continue
      call mmrelprt('hfield_lg_s',ier)
      return
      end
C
C SUBROUTINE BEGIN ####################################################
      subroutine hf_hsort(n,ikey,iperm)
C     Heap sort of iperm(1..n) by ikey(iperm(i)).
      implicit none
      integer n,ikey(*),iperm(*)
      integer i,ir,j,l,itmp
      if(n.lt.2) return
      l=n/2+1
      ir=n
   10 continue
      if(l.gt.1)then
         l=l-1
         itmp=iperm(l)
      else
         itmp=iperm(ir)
         iperm(ir)=iperm(1)
         ir=ir-1
         if(ir.eq.1)then
            iperm(1)=itmp
            return
         endif
      endif
      i=l
      j=l+l
   20 if(j.le.ir)then
         if(j.lt.ir)then
            if(ikey(iperm(j)).lt.ikey(iperm(j+1))) j=j+1
         endif
         if(ikey(itmp).lt.ikey(iperm(j)))then
            iperm(i)=iperm(j)
            i=j
            j=j+j
         else
            j=ir+1
         endif
         goto 20
      endif
      iperm(i)=itmp
      goto 10
      end
C
C SUBROUTINE BEGIN ####################################################
      subroutine hf_sheet_inside(csrc,nq,xq,yq,zq,dist,ierror)
C
C     dist(i) = 0 for the query vertices (with dist(i) > 0) that are lt
C     (against the normals of) the triangle or quad surface csrc, by
C     shttstv, the test of surface / sheet and region / lt. csrc is
C     copied to the temporary triangle mesh object hfield_sheet_tmp
C     (quads: hextotet / 4, a center vertex per quad, so no diagonal
C     makes it a ridge or a valley), with jtet and the k-D tree arrays linkt
C     and sbox that shttstv needs, and deleted after.
C
      implicit none
      include 'local_element.h'
      character*(*) csrc
      integer nq,ierror
      real*8 xq(*),yq(*),zq(*),dist(*)
      pointer (ipx,xic),(ipy,yic),(ipz,zic),(ipitet,itet),
     &   (iplinkt,linkt),(ipsbox,sbox),(ipitettyp,itettyp)
      real*8 xic(*),yic(*),zic(*),sbox(*)
      integer itet(*),linkt(*),itettyp(*)
      pointer (ipqx,qx),(ipqy,qy),(ipqz,qz),(ipiq,iq),(ipit,itst)
      real*8 qx(*),qy(*),qz(*)
      integer iq(*),itst(*)
      integer ne,ilen,ity,ier,i,m,ls
      real*8 epsln
      character*32 csheet,ccur,cnow
      character*256 cbuf
C
      ierror=0
      ls=len_trim(csrc)
      csheet='hfield_sheet_tmp'
      m=0
      do i=1,nq
         if(dist(i).gt.0.0d0) m=m+1
      enddo
      if(m.eq.0) return
      call cmo_get_name(ccur,ier)
      call cmo_exist(csheet,ier)
      if(ier.eq.0) call dotask('cmo/delete/hfield_sheet_tmp ; finish',
     &   ier)
      call cmo_get_info('itettyp',csrc,ipitettyp,ilen,ity,ier)
      if(itettyp(1).eq.ifelmqud)then
         cbuf='hextotet/4/hfield_sheet_tmp/'//csrc(1:ls)//' ; finish'
      else
         cbuf='cmo/copy/hfield_sheet_tmp/'//csrc(1:ls)//' ; finish'
      endif
      call dotask(cbuf,ier)
      call cmo_exist(csheet,ier)
      if(ier.ne.0)then
         call hf_err('inside: could not copy '//csrc(1:ls))
         ierror=1
         goto 900
      endif
      call dotask('cmo/addatt/hfield_sheet_tmp/v2/INT/scalar/'//
     &   'scalar/constant/permanent//2.0 ; finish',ier)
      call dotask('cmo/addatt/hfield_sheet_tmp/linkt/VINT/v2/'//
     &   'nelements//permanent/x/0.0 ; finish',ier)
      call dotask('cmo/addatt/hfield_sheet_tmp/v12/INT/scalar/'//
     &   'scalar/constant/permanent//12.0 ; finish',ier)
      call dotask('cmo/addatt/hfield_sheet_tmp/sbox/VDOUBLE/v12/'//
     &   'nelements/linear/permanent/x/0.0 ; finish',ier)
      call geniee_cmo(csheet)
      call cmo_get_info('nelements',csheet,ne,ilen,ity,ier)
      call cmo_get_info('xic',csheet,ipx,ilen,ity,ier)
      call cmo_get_info('yic',csheet,ipy,ilen,ity,ier)
      call cmo_get_info('zic',csheet,ipz,ilen,ity,ier)
      call cmo_get_info('itet',csheet,ipitet,ilen,ity,ier)
      call cmo_get_info('linkt',csheet,iplinkt,ilen,ity,ier)
      call cmo_get_info('sbox',csheet,ipsbox,ilen,ity,ier)
      if(ier.ne.0)then
         call hf_err('inside: no k-D tree arrays for '//csrc(1:ls))
         ierror=1
         goto 900
      endif
      call kdtree(xic,yic,zic,itet,ne,linkt,sbox,ier)
C
      call mmgetblk('hf_qx','hfield_lg_q',ipqx,m,2,ier)
      call mmgetblk('hf_qy','hfield_lg_q',ipqy,m,2,ier)
      call mmgetblk('hf_qz','hfield_lg_q',ipqz,m,2,ier)
      call mmgetblk('hf_iq','hfield_lg_q',ipiq,m,1,ier)
      call mmgetblk('hf_it','hfield_lg_q',ipit,m,1,ier)
      if(ier.ne.0)then
         call hf_err('inside: no memory')
         ierror=1
         goto 900
      endif
      m=0
      do i=1,nq
         if(dist(i).gt.0.0d0)then
            m=m+1
            qx(m)=xq(i)
            qy(m)=yq(i)
            qz(m)=zq(i)
            iq(m)=i
         endif
      enddo
      call get_epsilon('epsilonl',epsln)
      call shttstv(qx,qy,qz,m,epsln,csheet,'lt',itst)
      do i=1,m
         if(itst(i).eq.1) dist(iq(i))=0.0d0
      enddo
C
  900 continue
      call mmrelprt('hfield_lg_q',ier)
      call cmo_exist(csheet,ier)
      if(ier.eq.0) call dotask('cmo/delete/hfield_sheet_tmp ; finish',
     &   ier)
C     Select the mesh object that was current, if it changed (no
C     command run when nothing did: an ERROR then names the
C     user's command, not the last one run inside).
      call cmo_get_name(cnow,ier)
      if(ccur.ne.' ' .and. ccur.ne.csheet .and. cnow.ne.ccur)then
         cbuf='cmo/select/'//ccur(1:len_trim(ccur))//' ; finish'
         call dotask(cbuf,ier)
      endif
      return
      end
