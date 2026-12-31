C**********************************************************************
C HDR
C   NAME:
         subroutine stack_layers(
     >               imsgin,xmsgin,cmsgin,msgtype,nwds,ierr)
C
C   PURPOSE
C       stack / layers: reads surfaces from files, from the bottom to
C       the top, and stacks them in the current mesh object.
C       The lower elevation of each layer truncates the upper.
C       With trunc a surface, commonly the topography, truncates all
C       surfaces below it.
C
C       Attributes added to the mesh object:
C         nlayers     number of layers (surfaces)
C         nnperlayer  number of vertices in each layer
C         neperlayer  number of cells in each layer
C         layertyp    for each vertex the type of its layer:
C            -1   bottom surface
C            -2   top    surface
C             0   the other surfaces that were read (interfaces)
C             1   buffer layer next to an interface
C             2   refinement layer
C
C     FORMAT:
C
C     STACK/LAYERS/
C                      [AVS | GMV]/[minx,miny, maxx,maxy] &
C                      filename(1) [matno] &
C                      filename(i) [matno, refine] &
C                      filename(n) [matno, refine] &
C                      [ FLIP ]
C                      [ BUFFER xdistance ]   &
C                      [ PINCH [xthick]   ]   &
C                      [ TRUNC [ifile]    ]   &
C                      [ DPINCH xvalue ] [ DMIN xvalue ] [ MOVE i ]
C
C     avs | gmv      - file type, default avs
C     minx, miny,
C     maxx, maxy     - use only the cells in this box
C     filename(1),
C     ...filename(n) - the surfaces, bottom first. All must have the
C                      same x and y and the same cells
C     matno          - material (itetclr) of the unit above the surface
C     refine         - number of layers between this surface and the
C                      one below it
C     flip           - turn the cells so that their normals point up
C     pinch xthick   - a layer less than xthick above the one below is
C                      put on it. Default 0: layers that cross
C     trunc ifile    - surface ifile truncates all below it. Default:
C                      the last
C     buffer         - layers at xdistance below and above each
C                      interface, not at the bottom and top surface
C     dpinch xvalue  - when all is stacked, column by column:
C                      intervals <= dpinch become 0
C     dmin xvalue    - other intervals < dmin become dmin
C     move i         - the length comes from, or goes to, the interval
C                      1 above and below, 2 above, 3 below (default)
C
C     An error is reported with the reason, and the current mesh object
C     does not change.
C
C   EXAMPLES:
C
C      stack / layers / avs / s1.inp 1 s2.inp 2 s3.inp 3 topo.inp 3 &
C            / flip / trunc 4 / buffer 3. / dpinch 1. / dmin 3.
C      stack / fill / mo_prism / mo_stack
C
C   INPUT/OUTPUT
C         ierr   - INTEGER ERROR FLAG (==0 ==> OK, <>0 ==> AN ERROR)
C
C   COMMENTS
C         The surfaces are read 2 at a time, and the layers between them
C   are made from them. The stack grows layer by layer in the internal
C   mesh object -stk_new-, which replaces the current one at the end.
C   dpinch and dmin work column by column on the finished stack.
C
C   CHANGE HISTORY
C         t.cherry 7/96  - initial version
C         $Lognfig/t3d/src/read_trilayers.f_a
CPVCS
CPVCS       Rev 1.10   Thu Apr 06 13:42:16 2000   dcg
CPVCS    replace get_info_i call
C         12/2026 - words read strictly, input checked, work in internal
C                   mesh objects; words refine, layerclr and nointerface,
C                   which did not work, removed
C
C**********************************************************************

      implicit none
c
c ARGS
      integer nwds
      integer imsgin(nwds), msgtype(nwds)
      real*8 xmsgin(nwds)
      character*(*) cmsgin(nwds)
      integer ierr
c
c LOCAL VARS
      integer      nfiletrunc, ltrunc
      integer      filetype
      integer      flip
      integer      gobeads
      integer      iopt_move
      integer      iopt_trunc
      integer      iopt_buff
      integer      ierr1,ierrw,ics,icscode,iwarn1

      character*512 cbuf
      character*132 logmess
      character*82  errmsg
      character*132 why, word
      character*32  cmostak, cmo, cmo_type
      character*32  mnew, mlow, mtop, mnext, mprev
      character*32  isubname
      logical       usrclr, ltty

      integer       icharlnf, stack_option
      logical       stack_number

      integer
     >        i,ii,idx,j,jcol,jclr,ncmo,icmo,iopt,lw
     >,       itrunc, isubset, laytyp, low, iup
     >,       nelm, ntri, npoints, nnode, nfile
     >,       nlayer, nlayer_tot, nbeads
     >,       ilen, ityp, ibad, idebug

C     flist and layerlist have 132 characters for each name
      character*132 layerlist(*)
      character*132 flist(*)
      pointer (ipflist, flist)
      pointer (iplayerlist, layerlist)

      integer ltyplist(*)
      pointer (ipltyplist,ltyplist)
      integer iclr(*)
      pointer (ipiclr, iclr)
      integer irefine(*)
      pointer (ipirefine, irefine)
      integer layertyp(*)
      pointer (iplayertyp, layertyp)

      real*8 xbox(4)
      real*8 x, xthick, xvalue, distbuf, dmin, dpinch
      real*8  zin(*)
      real*8  zout(*)
      real*8  d_pinch(*)
      real*8  d_min(*)
      integer id_move(*)
      pointer (ipd_pinch, d_pinch)
      pointer (ipd_min, d_min)
      pointer (ipid_move, id_move)
      pointer (ipzin, zin)
      pointer (ipzout, zout)

c CMO
      integer ltype_sav(*)
      pointer (ipltype_sav, ltype_sav)
      integer itetclr_sav(*)
      pointer (ipitetclr_sav, itetclr_sav)
      integer itetclr(*)
      pointer (ipitetclr, itetclr)

      real*8 xic(*)
      pointer (ipxic, xic)
      real*8 yic(*)
      pointer (ipyic, yic)
      real*8 zic(*)
      pointer (ipzic, zic)
      real*8 zic2(*)
      pointer (ipzic2, zic2)
      real*8 z_trunc(*)
      pointer (ipz_trunc, z_trunc)

C     the internal mesh objects: the stack, the lower and the upper
C     surface of a unit, the next layer and the one before it
      data mnew,mlow,mtop,mnext,mprev / '-stk_new-','-stk_low-',
     >     '-stk_top-','-stk_next-','-stk_prev-' /
C
C#######################################################################
c BEGIN

C-----INIT LOCAL VARS
      isubname='stack_layers'
      ierr = 0
      why = ' '
      ltty = .true.
      usrclr = .false.
      filetype = 1
      flip = 0
      gobeads = 0
      iopt_trunc = 0
      nfiletrunc = 0
      ltrunc = 0
      iopt_buff = 0
      isubset = 0
      nfile = 0
      distbuf = 0.
      xthick = 0.
      dpinch = 0.
      dmin = 0.
      iopt_move = 3
      idebug = 0

C     get mesh object name
      call cmo_get_name(cmostak,ics)
      if (ics.eq.0) call cmo_exist(cmostak,ics)
      if (ics.ne.0) then
         why = 'no current mesh object, use cmo / create first'
         goto 999
      endif
      call cmo_get_intinfo('idebug',cmostak,idebug,ilen,ityp,ics)
      if (ics.ne.0) idebug = 0

C------ALLOCATE memory for the names and numbers of the command
      call mmgetblk("flist", isubname, ipflist, 132*nwds, 1, ierr)
      if (ierr.ne.0) goto 990
      call mmgetblk("iclr", isubname, ipiclr, nwds, 1, ierr)
      if (ierr.ne.0) goto 990
      call mmgetblk("irefine", isubname, ipirefine, nwds, 1, ierr)
      if (ierr.ne.0) goto 990

C------READ THE COMMAND, word by word, i is the next word.
C      All words are read before any other command is given, because
C      that writes over imsgin, xmsgin, cmsgin and msgtype.
       i = 3
       if (cmsgin(1)(1:icharlnf(cmsgin(1))).eq.'stack_layers') i=2

C      file type
       if (i.le.nwds) then
         if (msgtype(i).eq.3) then
           if (cmsgin(i)(1:icharlnf(cmsgin(i))).eq.'avs') then
             i = i+1
           elseif (cmsgin(i)(1:icharlnf(cmsgin(i))).eq.'gmv') then
             filetype = 2
             i = i+1
           endif
         endif
       endif

C      box: 4 numbers
       if (stack_number(i,nwds,imsgin,xmsgin,msgtype,x)) then
         isubset = 1
         do j = 1, 4
           if (.not.stack_number(i,nwds,imsgin,xmsgin,msgtype,x)) then
             why = 'the box needs 4 numbers: minx, miny, maxx, maxy'
             goto 999
           endif
           xbox(j) = x
           i = i+1
         enddo
         if (xbox(1).ge.xbox(3) .or. xbox(2).ge.xbox(4)) then
           why = 'the box is minx, miny, maxx, maxy: min < max'
           goto 999
         endif
       endif

C      files, each with a material number and a refinement number
       dowhile (i.le.nwds)
         if (msgtype(i).ne.3) then
           why = 'a number without a file name: at most a material '//
     >           'and a refinement number after each file'
           goto 999
         endif
         call token_full_lg(i,cmsgin(i),word,lw)
         if (stack_option(word).ne.0) exit
         i = i+1
         if (word(1:5).ne.'-def-') then
           nfile = nfile+1
           flist(nfile) = word
           iclr(nfile) = nfile
           irefine(nfile) = 0
           do j = 1, 2
             if (stack_number(i,nwds,imsgin,xmsgin,msgtype,x)) then
               if (msgtype(i).ne.1) then
                 why = 'not an option, and the numbers after a file '//
     >                 'must be integers: '//word(1:lw)
                 goto 999
               endif
               if (j.eq.1) then
                 iclr(nfile) = imsgin(i)
                 usrclr = .true.
               elseif (nfile.eq.1) then
                 write(logmess,'(a)')
     >  'WARNING: stack / layers: the refinement number of the first '//
     >  'file is not used.'
                 call writloga('default',0,logmess,0,ierrw)
               else
                 irefine(nfile) = imsgin(i)
                 if (irefine(nfile).lt.0) then
                   why = 'negative refinement number: '//word(1:lw)
                   goto 999
                 endif
               endif
               i = i+1
             endif
           enddo
         endif
       enddo

C      options
       dowhile (i.le.nwds)
         if (msgtype(i).ne.3) then
           why = 'a number where an option was expected'
           goto 999
         endif
         call token_full_lg(i,cmsgin(i),word,lw)
         iopt = stack_option(word)
         i = i+1
         if (word(1:5).eq.'-def-') then
           continue
         elseif (iopt.eq.0) then
           why = 'not an option: '//word(1:lw)//
     >           ' (files come before the options)'
           goto 999
         elseif (iopt.ge.8) then
           why = 'the option is not available: '//word(1:lw)
           if (iopt.eq.8) why = 'no option refine: give the number '//
     >       'of layers after the file and its material'
           goto 999
         elseif (iopt.eq.1) then
           flip = 1
         else
           if (stack_number(i,nwds,imsgin,xmsgin,msgtype,x)) then
             if ((iopt.eq.2 .or. iopt.eq.7).and.msgtype(i).ne.1) then
               why = 'an integer is needed after '//word(1:lw)
               goto 999
             endif
             if (x.lt.0.) then
               why = 'negative number after '//word(1:lw)
               goto 999
             endif
             if (iopt.eq.2) then
               nfiletrunc = nint(x)
               if (nfiletrunc.lt.1 .or. nfiletrunc.gt.nfile) then
                 write(why,'(a,i10,a,i10,a)') 'trunc ',nfiletrunc,
     >             ': there are ',nfile,' surfaces'
                 goto 999
               endif
             endif
             i = i+1
C          trunc and pinch have defaults, the others need a number
           elseif (iopt.ne.2 .and. iopt.ne.3) then
             why = 'a number is needed after '//word(1:lw)
             goto 999
           else
             x = 0.
           endif
           if (iopt.eq.2) then
             iopt_trunc = 1
           elseif (iopt.eq.3) then
             xthick = x
           elseif (iopt.eq.4) then
             iopt_buff = 1
             distbuf = x
             usrclr = .true.
             if (x.le.0.) then
               why = 'the distance after buffer must be > 0'
               goto 999
             endif
           elseif (iopt.eq.5) then
             dpinch = x
             gobeads = 1
           elseif (iopt.eq.6) then
             dmin = x
             gobeads = 1
           elseif (iopt.eq.7) then
             iopt_move = nint(x)
             gobeads = 1
             if (iopt_move.lt.1 .or. iopt_move.gt.3) then
               why = 'move is 1 (both ways), 2 (above) or 3 (below)'
               goto 999
             endif
           endif
         endif
       enddo

C      the words together
       if (nfile.lt.2) then
         why = 'two or more surface files are needed'
         goto 999
       endif
       if (dpinch.gt.dmin) then
         why = 'dpinch must not be larger than dmin'
         goto 999
       endif
       if (iopt_buff.gt.0 .and. xthick.gt.distbuf) then
         why = 'pinch must not be larger than buffer'
         goto 999
       endif
       if (iopt_trunc.ne.0 .and. nfiletrunc.eq.0) nfiletrunc = nfile
       do ii = 1, nfile
         ilen = icharlnf(flist(ii))
         call fexist(flist(ii)(1:ilen),j)
         if (j.eq.0) then
           why = 'no file '//flist(ii)(1:ilen)
           goto 999
         endif
       enddo

C      number of layers: the surfaces, the refinement layers and two
C      buffers for each surface but the bottom and the top
       nlayer_tot = nfile
       do i = 1, nfile
         nlayer_tot = nlayer_tot+irefine(i)
       enddo
       if (iopt_buff.gt.0) nlayer_tot = nlayer_tot + 2*(nfile-2)

       write(logmess,'("Layers to create: ",i10)')nlayer_tot
       call log_detail(logmess)
       write(logmess,'("Reading ",i5," surface files...")')nfile
       call log_detail(logmess)

C......................................................................
C      Begin the stack: a copy of the current mesh object, so that it
C      keeps its attributes
       if(idebug.le.3) call writset('stat','tty','off',ierrw)
       ltty = .false.
       call stack_delete()
       call dotaskx3d('cmo/copy/'//mnew//'/'//
     >      cmostak(1:icharlnf(cmostak))//'/ ; finish',ierr)
       if (ierr.ne.0) goto 990
       call mmgetpr('layertyp',mnew,iplayertyp,ics)
       if (ics.ne.0) then
         call dotaskx3d('cmo/addatt/'//mnew//'/layertyp/VINT/scalar/'//
     >      'nnodes//permanent/agfx ; finish',ierr)
         if (ierr.ne.0) goto 990
       endif

c      Save the elevations of the truncating surface
       if (iopt_trunc .ne. 0 ) then
         call stack_read(mtop,flist(nfiletrunc),filetype,isubset,xbox,
     >        why,ierr)
         if (ierr.ne.0) goto 999
         call cmo_get_info('nnodes',mtop,npoints,ilen,ityp,ierr)
         call cmo_get_info('zic',mtop,ipzic2,ilen,ityp,ierr)
         if (ierr.ne.0) goto 990
         call mmgetblk("z_trunc", isubname,ipz_trunc,npoints,2,ierr)
         if (ierr.ne.0) goto 990
         do i = 1, npoints
           z_trunc(i) = zic2(i)
         enddo
       endif

c      ALLOCATE MEMORY for the list of layers
       call mmgetblk("layerlist",isubname,
     *               iplayerlist,132*nlayer_tot,1,ierr)
       if (ierr.ne.0) goto 990
       call mmgetblk("ltyplist",isubname,
     *               ipltyplist,nlayer_tot,1,ierr)
       if (ierr.ne.0) goto 990

C......................................................................
C      The first surface. Its x, y and cells hold for all layers.
       call stack_read(mlow,flist(1),filetype,isubset,xbox,why,ierr)
       if (ierr.ne.0) goto 999
       call cmo_get_info('nelements',mlow,ntri,ilen,ityp,ierr)
       call cmo_get_info('itetclr',mlow,ipitetclr,ilen,ityp,ierr)
       call cmo_get_info('zic',mlow,ipzic,ilen,ityp,ierr)
       if (ierr.ne.0) goto 990
       if (iopt_trunc.ne.0) then
         call stack_check(mlow,mtop,flist(nfiletrunc),why,ierr)
         if (ierr.ne.0) goto 999
       endif
       call cmo_get_info('nnodes',mlow,npoints,ilen,ityp,ierr)
       call cmo_get_mesh_type(mlow,cmo_type,ityp,ierr)
       call cmo_set_mesh_type(mnew, cmo_type, ierr)
       if (ierr.ne.0) goto 990

c      truncate it
       if (iopt_trunc.ne.0) then
         do i = 1, npoints
           if (z_trunc(i)-zic(i).lt.xthick) zic(i)=z_trunc(i)
         enddo
       endif

c      cells with normals that point down
       call stack_norm(mlow,flip,ibad,ierr)
       if (ierr.ne.0) goto 990

c      colors and layer types of all layers
       call mmgetblk("itetclr_sav", isubname,
     >      ipitetclr_sav, ntri*nlayer_tot,1,ierr)
       if (ierr.ne.0) goto 990
       call mmgetblk("ltype_sav", isubname,
     >      ipltype_sav, npoints*nlayer_tot,1,ierr)
       if (ierr.ne.0) goto 990
       do i = 1, npoints
         ltype_sav(i) = -1
       enddo
       do i = 1, ntri
         itetclr_sav(i) = itetclr(i)
         if (usrclr) itetclr_sav(i) = iclr(1)
       enddo
       nlayer = 1
       layerlist(1) = flist(1)
       ltyplist(1) = -1
       if (nfiletrunc.eq.1) ltrunc = 1
       call cmo_copy(mprev,mlow,ierr)
       if (ierr.ne.0) goto 990

c      nfile  = number of files total to read into a cmo
c      nlayer = number of layers until now
c      ncmo   = number of layers in this unit, with its top surface
c      ntri, npoints = cells and vertices of each layer
C,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,
C------MAIN LOOP over the units: surface ii-1 to surface ii ---------

       do ii = 2, nfile

c      the top surface of the unit before is the lower one of this unit
       if (ii.gt.2) then
         call cmo_copy(mlow,mnext,ierr)
         if (ierr.ne.0) goto 990
       endif

c      read the upper surface, check that it fits to the lower one,
c      truncate it
       call stack_read(mtop,flist(ii),filetype,isubset,xbox,why,ierr)
       if (ierr.ne.0) goto 999
       call stack_check(mlow,mtop,flist(ii),why,ierr)
       if (ierr.ne.0) goto 999
       if (iopt_trunc.ne.0 .and. ii.le.nfiletrunc) then
         call cmo_get_info('zic',mtop,ipzic2,ilen,ityp,ierr)
         if (ierr.ne.0) goto 990
         itrunc = 0
         do i = 1, npoints
           if (z_trunc(i)-zic2(i).lt.xthick) then
             if (zic2(i).ne.z_trunc(i)) itrunc = itrunc+1
             zic2(i)=z_trunc(i)
           endif
         enddo
         if(itrunc.gt.0) then
           lw = icharlnf(flist(ii))
           write(logmess,'(a,i10,a,a)') 'Truncated ',itrunc,
     >     ' vertices of ',flist(ii)(1:lw)
           call writloga('default',0,logmess,0,ierrw)
         endif
       endif

C     .........................................................
C     LOOP THROUGH THE LAYERS OF THE UNIT: a buffer above the lower
C     surface (iup=1), the refinement layers, a buffer below the upper
C     surface (low=1), the upper surface.
C     The bottom and the top surface of the stack have no buffers.
      iup = 0
      low = 0
      if (iopt_buff.ne.0 .and. ii.gt.2) iup = 1
      if (iopt_buff.ne.0 .and. ii.lt.nfile) low = 1
      ncmo = irefine(ii)+iup+low+1

      do icmo = 1, ncmo
      nlayer = nlayer+1
      cmo = mnext
      if (icmo.eq.ncmo) then
        laytyp = 0
      elseif (icmo.eq.1 .and. iup.eq.1) then
        laytyp = 1
        xvalue = distbuf
      elseif (icmo.eq.ncmo-1 .and. low.eq.1) then
        laytyp = 1
        xvalue = -distbuf
      else
        laytyp = 2
        xvalue = dble(icmo-iup)/dble(irefine(ii)+1)
      endif

c-----buffer: at a constant distance, in the middle if the unit is thin
      if (laytyp .eq. 1) then
        write(cbuf,'(a,1pe24.16,a)') 'trilayer/derive/constant/'//
     >    mnext//'/'//mlow//'/'//mtop//'/ ',xvalue,' / ; finish '
        layerlist(nlayer) = 'buffer'
c-----refinement: at a part of the thickness
      elseif (laytyp .eq. 2) then
        write(cbuf,'(a,1pe24.16,a)') 'trilayer/derive/proportional/'//
     >    mnext//'/'//mlow//'/'//mtop//'/ ',xvalue,' / ; finish '
        layerlist(nlayer) = 'refine'
c-----the upper surface
      else
        cbuf = 'cmo/copy/'//mnext//'/'//mtop//'/ ; finish'
        layerlist(nlayer) = flist(ii)
        if (ii.eq.nfiletrunc) ltrunc = nlayer
      endif
      call dotaskx3d(cbuf,ierr)
      if (ierr.ne.0) goto 990
      ltyplist(nlayer) = laytyp
      if (nlayer.eq.nlayer_tot) ltyplist(nlayer) = -2

c-----color and type: a buffer or refinement layer has the color of the
c     surface below it. usrclr: the material numbers of the command
      do i = 1,npoints
         ltype_sav((nlayer-1)*npoints+i) = ltyplist(nlayer)
      enddo
      cmo = mlow
      jclr = iclr(ii-1)
      if (icmo.eq.ncmo) then
        cmo = mtop
        jclr = iclr(ii)
      endif
      call cmo_get_info('itetclr',cmo,ipitetclr,ilen,ityp,ierr)
      if (ierr.ne.0) goto 990
      j = (nlayer-1)*ntri
      do i = 1, ntri
         itetclr_sav(j+i) = itetclr(i)
         if (usrclr) itetclr_sav(j+i) = jclr
      enddo

C-----pinch: vertices less than xthick above the layer before go on it
      ierr1 = idebug
      call cktrilayer_elev(mprev,mnext,1,xthick,ierr1)

C-----add the layer to the stack
      call cmo_copy(mprev,mnext,ierr)
      if (ierr.ne.0) goto 990
      if (nlayer.eq.2) then
        cbuf = 'addmesh/merge/'//mnew//'/'//mlow//'/'//mnext//
     >         '/ ; finish'
      else
        cbuf = 'addmesh/merge/'//mnew//'/'//mnew//'/'//mnext//
     >         '/ ; finish'
      endif
      call dotaskx3d(cbuf,ierr)
      if (ierr.ne.0) goto 990

      enddo
C     .........................................................
C     END layers of the unit

      enddo
C,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,
C     END MAIN LOOP - all layers are in the stack

      cmo = mnew
      call cmo_newlen(cmo,ierr)
      call cmo_get_info('nelements',cmo,nelm,ilen,ityp,ierr)
      call cmo_get_info('nnodes',cmo,nnode,ilen,ityp,ierr)
      if (nelm.ne.nlayer*ntri .or. nnode.ne.nlayer*npoints) goto 990
      call cmo_get_info('itetclr',cmo,ipitetclr,ilen,ityp,ierr)
      if (ierr.ne.0) goto 990
      call cmo_get_info('layertyp',cmo,iplayertyp,ilen,ityp,ierr)
      if (ierr.ne.0) goto 990
      do i = 1, nelm
         itetclr(i) = itetclr_sav(i)
      enddo
      do i = 1, nnode
         layertyp(i)=ltype_sav(i)
      enddo
      call cmo_get_info('xic',cmo,ipxic,ilen,ityp,ierr)
      call cmo_get_info('yic',cmo,ipyic,ilen,ityp,ierr)
      call cmo_get_info('zic',cmo,ipzic,ilen,ityp,ierr)
      if (ierr.ne.0) goto 990

C     dpinch, dmin and move: the vertices of each column are the beads
C     of beads_ona_ring
      nbeads = nlayer
      if (gobeads .gt. 0) then
        ilen = nbeads-1
        call mmgetblk("zin", isubname, ipzin, nbeads, 2, ierr)
        if (ierr.ne.0) goto 990
        call mmgetblk("zout", isubname, ipzout, nbeads, 2, ierr)
        if (ierr.ne.0) goto 990
        call mmgetblk("d_pinch", isubname, ipd_pinch, ilen, 2, ierr)
        if (ierr.ne.0) goto 990
        call mmgetblk("d_min", isubname, ipd_min, ilen, 2, ierr)
        if (ierr.ne.0) goto 990
        call mmgetblk("id_move", isubname, ipid_move, ilen, 1, ierr)
        if (ierr.ne.0) goto 990
        do i = 1, ilen
           d_pinch(i) = dpinch
           d_min(i) =   dmin
           id_move(i) = iopt_move
        enddo

        do jcol = 1, npoints
          do i = 1, nbeads
            zin(i) = zic(jcol+(i-1)*npoints)
          enddo
          x = zin(nbeads)-zin(1)
          if (dmin*ilen .gt. x) then
            write(why,'(a,i10,a,1pe12.5,a,1pe12.5)')
     >        'dmin is too large: the column of vertex ',jcol,
     >        ' is',x,' high, all layers need',dmin*ilen
            goto 999
          endif
          errmsg = ' '
          call beads_ona_ring(errmsg,
     >       zout,zin,d_pinch,d_min,id_move,nbeads,ierr)
          if (ierr.ne.0) then
            write(why,'(a,i10,a)') 'dpinch and dmin, column of vertex ',
     >        jcol,': '//errmsg(1:len_trim(errmsg))
            goto 999
          endif
          do i = 1, nbeads
            zic(jcol+(i-1)*npoints) = zout(i)
          enddo
        enddo
      endif

c     columns without height
      iwarn1 = 0
      do i = 1, npoints
        if (zic(i).ge.zic(i+(nbeads-1)*npoints)) iwarn1 = iwarn1+1
      enddo

C     Set the attributes of the stack
      call cmo_set_info('ipointi',cmo,1,1,1,ierr)
      call cmo_set_info('ipointj',cmo,nnode,1,1,ierr)
      call stack_setint(cmo,'nlayers',nlayer)
      call stack_setint(cmo,'nnperlayer',npoints)
      call stack_setint(cmo,'neperlayer',ntri)

C,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,,
C     Done, screen summary
      call writset('stat','tty','on',ierrw)
      ltty = .true.
C     one line for each surface; the rest with mode / verbose / on
      write(logmess,'(a)') '  surface                layer  material'
     >   //'       z of its first vertex'
      call writloga('default',0,logmess,0,ierrw)
      do i = 1, nlayer
        idx = 1 + ((i-1)*npoints)
        call stack_line(layerlist(i)(1:21),i,itetclr(1+(i-1)*ntri),
     *                  zic(idx))
      enddo
      write(logmess,'(2x,i0,a,i0,a,i0,a)') nlayer,
     >  ' surfaces, each ',ntri,' cells and ',npoints,' vertices'
      call writloga('default',0,logmess,0,ierrw)
      if (iopt_trunc.ne.0) then
         lw = min(80,icharlnf(flist(nfiletrunc)))
         write(logmess,'(a,a,i9)')'  layers truncated by ',
     >   flist(nfiletrunc)(1:lw)//' layer ', ltrunc
         call writloga('default',0,logmess,0,ierrw)
      endif
      if (nlayer.gt.nfile) then
         write(logmess,'(2x,i0,a)') nlayer-nfile,
     >     ' of them made between the files'
         call writloga('default',0,logmess,0,ierrw)
      endif
      write(logmess,"(a)")
     >'................................................................'
      call log_detail(logmess)
      write(logmess,"(a)")
     >'         surface name  layer color type llcorner  zic'
      call log_detail(logmess)
      do i = 1, nlayer
       idx = 1 + ((i-1)*npoints)
       write(logmess,"(a21,1x,i5,i5,i5,1x,i9,a3,1pe13.6)")
     *     layerlist(i)(1:21),i,itetclr(1+(i-1)*ntri),
     *     ltyplist(i), idx ,')  ',zic(idx)
       call log_detail(logmess)
      enddo

      write(logmess,'(a,i10,a,i14)')
     >'Elements per layer: ',ntri,'  stacked total: ',nelm
      call log_detail(logmess)
      write(logmess,'(a,i10,a,i14)')
     >'Nodes    per layer: ',npoints,'  stacked total: ',nnode
      call log_detail(logmess)
      if (iopt_trunc.ne.0) then
         lw = min(80,icharlnf(flist(nfiletrunc)))
         write(logmess,'(a,a,i9)')'Layers truncated by ',
     >   flist(nfiletrunc)(1:lw)//' layer ', ltrunc
         call log_detail(logmess)
      else
         write(logmess,'(a)')'No Truncating layer specified.'
         call log_detail(logmess)
      endif
      write(logmess,'(a,i9,a,i9)')
     >'files read: ',nfile,'  from total: ', nfile
      call log_detail(logmess)
      if (nlayer.gt.nfile) then
         write(logmess,'(a,i9,a,i9)')
     >'layers created: ',nlayer-nfile,'  from total: ',nlayer
         call log_detail(logmess)
      endif
      write(logmess,"(a)")
     >'................................................................'
      call log_detail(logmess)
      if (iwarn1.gt.0) then
        write(logmess,'(a,i10,a)') 'WARNING: stack / layers: ',iwarn1,
     >    ' columns have no height.'
        call writloga('default',0,logmess,0,ierrw)
      endif
      if (ibad.gt.0) then
        write(logmess,'(a,i10,a)') 'WARNING: stack / layers: ',ibad,
     >    ' cells of each surface point down: use flip.'
        call writloga('default',0,logmess,0,ierrw)
      endif

C     the stack takes the place of the current mesh object
      if(idebug.le.3) call writset('stat','tty','off',ierrw)
      call mmrelprt(isubname,icscode)
      lw = icharlnf(cmostak)
      call dotaskx3d('cmo/delete/'//cmostak(1:lw)//'/ ; finish',ierr1)
      call dotaskx3d('cmo/move/'//cmostak(1:lw)//'/'//mnew//
     >     '/ ; finish',ierr1)
      call stack_delete()
      call cmo_select(cmostak,icscode)
      call writset('stat','tty','on',ierrw)
      call writloga('default',0,' ',0,ierrw)
      ierr = 0
      return

C-----ERROR: say why, remove the internal meshes; the current mesh
C     object is as it was
 990  why = 'internal error, no stack is made'
 999  if (.not.ltty) then
        call mmrelprt(isubname,icscode)
        call stack_delete()
        call cmo_select(cmostak,icscode)
        call writset('stat','tty','on',ierrw)
      else
        call mmrelprt(isubname,icscode)
      endif
      write(logmess,'(a)') 'ERROR: stack / layers: no stack is made:'
      call writloga('default',1,logmess,0,ierrw)
C     the reason, without double blanks, in lines of up to 76 characters
      j = 1
      do i = 2, len_trim(why)
        if (why(i:i).ne.' ' .or. why(j:j).ne.' ') then
          j = j+1
          why(j:j) = why(i:i)
        endif
      enddo
      if (j.lt.len(why)) why(j+1:) = ' '
      i = 1
      if (why(1:1).eq.' ') i = 2
      dowhile (i.le.len_trim(why))
        j = min(i+75,len_trim(why))
        if (j.lt.len_trim(why)) then
          dowhile (j.gt.i+20 .and. why(j+1:j+1).ne.' ')
            j = j-1
          enddo
        endif
        write(logmess,'(2x,a)') why(i:j)
        call writloga('default',0,logmess,0,ierrw)
        i = j+1
        if (why(i:i).eq.' ') i = i+1
      enddo
      write(logmess,'(a)') ' '
      call writloga('default',0,logmess,0,ierrw)
      ierr = -1
      return
      end
c     END stack_layers()

C######################################################################
      logical function stack_number(i,nwds,imsgin,xmsgin,msgtype,x)
C     .true. if word i of the command exists and is a number; x is
C     its value
      implicit none
      integer i,nwds,imsgin(nwds),msgtype(nwds)
      real*8 xmsgin(nwds),x

      stack_number = .false.
      x = 0.
      if (i.gt.nwds) return
      if (msgtype(i).eq.1) x = dble(imsgin(i))
      if (msgtype(i).eq.2) x = xmsgin(i)
      stack_number = msgtype(i).eq.1 .or. msgtype(i).eq.2
      return
      end

C######################################################################
      integer function stack_option(word)
C     The number of an option of stack / layers, 0 for any other word,
C     such as a file name:
C     1 flip  2 trunc  3 pinch  4 buffer  5 dpinch  6 dmin  7 move
C     8 refine  9 nointerface  10 layerclr
C     trunc..., buf..., ref... and noint... can be written shorter than
C     the full word
      implicit none
      character*(*) word
      integer icharlnf,l

      l = icharlnf(word)
      stack_option = 0
      if (word(1:l).eq.'flip') stack_option = 1
      if (l.ge.5 .and. l.le.8) then
        if (word(1:l).eq.'truncate'(1:l)) stack_option = 2
      endif
      if (word(1:l).eq.'pinch') stack_option = 3
      if (l.ge.3 .and. l.le.6) then
        if (word(1:l).eq.'buffer'(1:l)) stack_option = 4
      endif
      if (word(1:l).eq.'dpinch') stack_option = 5
      if (word(1:l).eq.'dmin') stack_option = 6
      if (word(1:l).eq.'move') stack_option = 7
      if (l.ge.3 .and. l.le.6) then
        if (word(1:l).eq.'refine'(1:l)) stack_option = 8
      endif
      if (l.ge.5 .and. l.le.11) then
        if (word(1:l).eq.'nointerface'(1:l)) stack_option = 9
      endif
      if (word(1:l).eq.'layerclr') stack_option = 10
      return
      end

C######################################################################
      subroutine stack_delete()
C     Removes the internal mesh objects of stack / layers.
      implicit none
      character*32 name(5)
      integer i,ierr,icscode
      data name / '-stk_new-','-stk_low-','-stk_top-','-stk_next-',
     >            '-stk_prev-' /

      do i = 1, 5
        call cmo_exist(name(i),ierr)
        if (ierr.eq.0) call cmo_release(name(i),icscode)
      enddo
      return
      end

C######################################################################
      subroutine stack_setint(cmo,att,ival)
C     Gives the integer attribute att of mesh object cmo the value ival;
C     makes the attribute if it is not there.
      implicit none
      character*(*) cmo,att
      character*132 cbuf
      integer ival,ierr,icharlnf,i,ilen,ityp

      call cmo_get_info(att,cmo,i,ilen,ityp,ierr)
      if (ierr.ne.0) then
        cbuf = 'cmo/addatt/'//cmo(1:icharlnf(cmo))//'/'//att//
     >         '/INT/scalar/scalar/constant//// ; finish'
        call dotaskx3d(cbuf,ierr)
      endif
      call cmo_set_info(att,cmo,ival,1,1,ierr)
      return
      end

C######################################################################
      subroutine stack_read(cmo,ifile,filetype,isubset,xbox,why,ierr)
C     Reads a surface for stack / layers and checks it.
C
C     INPUT   cmo       name of the mesh object to make
C             ifile     name of the file
C             filetype  1 avs, 2 gmv
C             isubset   1: keep only the cells in xbox
C             xbox      minx, miny, maxx, maxy
C     OUTPUT  why       the reason, if ierr is not 0
C             ierr      0: the mesh object has triangles or quads only
      implicit none
      character*(*) cmo,ifile,why
      integer filetype,isubset,ierr
      real*8 xbox(4)
      include 'local_element.h'
      integer itettyp(*)
      pointer (ipitettyp,itettyp)
      integer i,n,nn,lf,ilen,ityp,icharlnf
      character*512 cbuf

      lf = icharlnf(ifile)
      call cmo_exist(cmo,ierr)
      if (ierr.eq.0) call cmo_release(cmo,ierr)
      if (filetype.eq.1) then
        cbuf = 'read/avs/'//ifile(1:lf)//'/'//cmo//' ; finish '
      else
        cbuf = 'read/gmv/'//ifile(1:lf)//'/'//cmo//' ; finish '
      endif
      call dotaskx3d(cbuf,ierr)
      if (ierr.eq.0) call cmo_exist(cmo,ierr)
      n = 0
      nn = 0
      if (ierr.eq.0) then
        call cmo_get_info('nelements',cmo,n,ilen,ityp,ierr)
        call cmo_get_info('nnodes',cmo,nn,ilen,ityp,ierr)
      endif
      if (ierr.ne.0 .or. n.le.0 .or. nn.le.0) then
        why = 'no surface could be read from '//ifile(1:lf)
        ierr = 1
        return
      endif

      if (isubset.ne.0) then
        call trilayer_subset(cmo,xbox(1),xbox(2),xbox(3),xbox(4),ierr)
        call cmo_get_info('nelements',cmo,n,ilen,ityp,i)
        if (ierr.ne.0 .or. n.le.0) then
          why = 'no cell in the box: '//ifile(1:lf)
          ierr = 1
          return
        endif
      endif

      call cmo_get_info('itettyp',cmo,ipitettyp,ilen,ityp,ierr)
      do i = 1, n
        if (itettyp(i).ne.itettyp(1) .or. (itettyp(i).ne.ifelmtri
     >      .and. itettyp(i).ne.ifelmqud)) then
          why = 'a surface must have triangles only or quads only: '//
     >          ifile(1:lf)
          ierr = 1
          return
        endif
      enddo
      return
      end

C######################################################################
      subroutine stack_check(cmoa,cmob,ifile,why,ierr)
C     Checks that surface cmob, read from ifile, fits to the first
C     surface cmoa: the same number of vertices and cells, the same x
C     and y, and in each cell the same vertices. Then gives cmob the
C     cells of cmoa: the vertices of a cell can begin at another one,
C     or go the other way around, in the file.
C     x and y may differ by 1/10000 of the size of the surface.
C
C     OUTPUT  why    the reason, if ierr is not 0
C             ierr   0: it fits
      implicit none
      character*(*) cmoa,cmob,ifile,why
      integer ierr
      real*8 xa(*),ya(*),xb(*),yb(*)
      pointer (ipxa,xa),(ipya,ya),(ipxb,xb),(ipyb,yb)
      integer ita(*),itb(*),ioa(*),iob(*),itya(*),ityb(*)
      pointer (ipita,ita),(ipitb,itb),(ipioa,ioa),(ipiob,iob)
      pointer (ipitya,itya),(ipityb,ityb)
      integer na,nb,ma,mb,i,j,k,n,lf,ilen,ityp,icharlnf,nbad,ibig
      real*8 xmin,xmax,ymin,ymax,eps,d,dbig
      logical lhit

      lf = icharlnf(ifile)
      call cmo_get_info('nnodes',cmoa,na,ilen,ityp,ierr)
      call cmo_get_info('nnodes',cmob,nb,ilen,ityp,ierr)
      call cmo_get_info('nelements',cmoa,ma,ilen,ityp,ierr)
      call cmo_get_info('nelements',cmob,mb,ilen,ityp,ierr)
      call cmo_get_info('xic',cmoa,ipxa,ilen,ityp,ierr)
      call cmo_get_info('yic',cmoa,ipya,ilen,ityp,ierr)
      call cmo_get_info('xic',cmob,ipxb,ilen,ityp,ierr)
      call cmo_get_info('yic',cmob,ipyb,ilen,ityp,ierr)
      call cmo_get_info('itet',cmoa,ipita,ilen,ityp,ierr)
      call cmo_get_info('itet',cmob,ipitb,ilen,ityp,ierr)
      call cmo_get_info('itetoff',cmoa,ipioa,ilen,ityp,ierr)
      call cmo_get_info('itetoff',cmob,ipiob,ilen,ityp,ierr)
      call cmo_get_info('itettyp',cmoa,ipitya,ilen,ityp,ierr)
      call cmo_get_info('itettyp',cmob,ipityb,ilen,ityp,ierr)
      if (ierr.ne.0) then
        why = 'internal error'
        return
      endif

      ierr = 1
      if (na.ne.nb .or. ma.ne.mb .or. itya(1).ne.ityb(1)) then
        why = 'not the same number and type of vertices and cells '//
     >        'as the other surfaces: '//ifile(1:lf)
        return
      endif

c     x and y
      xmin = xa(1)
      xmax = xa(1)
      ymin = ya(1)
      ymax = ya(1)
      do i = 1, na
        xmin = min(xmin,xa(i))
        xmax = max(xmax,xa(i))
        ymin = min(ymin,ya(i))
        ymax = max(ymax,ya(i))
      enddo
      eps = 1.d-4*sqrt((xmax-xmin)**2+(ymax-ymin)**2)
      nbad = 0
      ibig = 0
      dbig = 0.
      do i = 1, na
        d = sqrt((xa(i)-xb(i))**2+(ya(i)-yb(i))**2)
        if (d.gt.eps) nbad = nbad+1
        if (d.gt.dbig) then
          dbig = d
          ibig = i
        endif
      enddo
      if (nbad.gt.0) then
        write(why,'(i10,a,1pe10.3,a,i10,a)') nbad,
     >    ' vertices have another x, y than below (up to',dbig,
     >    ', vertex',ibig,'): '//ifile(1:lf)
        return
      endif

c     cells
      n = 3
      if (itya(1).eq.4) n = 4
      do i = 1, ma
        do j = 1, n
          lhit = .false.
          do k = 1, n
            if (itb(iob(i)+j).eq.ita(ioa(i)+k)) lhit = .true.
          enddo
          if (.not.lhit) then
            write(why,'(a,i10,a)') 'cell',i,' has other vertices '//
     >        'than in the first surface: '//ifile(1:lf)
            return
          endif
        enddo
      enddo
      do i = 1, ma
        do j = 1, n
          itb(iob(i)+j) = ita(ioa(i)+j)
        enddo
      enddo
      ierr = 0
      return
      end

C######################################################################
      subroutine stack_norm(cmo,flip,ibad,ierr)
C     Counts the cells of surface cmo with a normal that points down.
C     flip 1: turns them around. ibad: the number that still point down.
      implicit none
      character*(*) cmo
      integer flip,ibad,ierr
      real*8 x(*),y(*),a
      pointer (ipx,x),(ipy,y)
      integer it(*),io(*),ity(*)
      pointer (ipit,it),(ipio,io),(ipity,ity)
      integer i,j,k,l,n,m,ilen,ityp

      ibad = 0
      call cmo_get_info('nelements',cmo,m,ilen,ityp,ierr)
      call cmo_get_info('xic',cmo,ipx,ilen,ityp,ierr)
      call cmo_get_info('yic',cmo,ipy,ilen,ityp,ierr)
      call cmo_get_info('itet',cmo,ipit,ilen,ityp,ierr)
      call cmo_get_info('itetoff',cmo,ipio,ilen,ityp,ierr)
      call cmo_get_info('itettyp',cmo,ipity,ilen,ityp,ierr)
      if (ierr.ne.0) return
      do i = 1, m
        n = 3
        if (ity(i).eq.4) n = 4
c       twice the area of the cell seen from above
        a = 0.
        do j = 1, n
          k = it(io(i)+j)
          l = it(io(i)+mod(j,n)+1)
          a = a + (x(k)-x(it(io(i)+1)))*(y(l)-y(it(io(i)+1)))
     >          - (x(l)-x(it(io(i)+1)))*(y(k)-y(it(io(i)+1)))
        enddo
        if (a.lt.0.) then
          if (flip.ne.0) then
c           the last vertex and the second change places
            k = it(io(i)+2)
            it(io(i)+2) = it(io(i)+n)
            it(io(i)+n) = k
          else
            ibad = ibad+1
          endif
        endif
      enddo
      return
      end
