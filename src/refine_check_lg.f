*dk,refine_check_lg
C This file has the parts of refine that decide whether a command can
C be carried out, and say so when nothing is done:
C    refine_check_lg    is this method, refine type and mesh supported?
C    refine_amr_lg      the number after amr
C    refine_field_lg    the field that the criterion looks at
C    refine_nothing_lg  prints the "did nothing" message
C
      subroutine refine_check_lg(cmo,cmethod,ctopo,why)
C
C #####################################################################
C
C     PURPOSE -
C        Checks that refine can do what is asked, before anything is
C        changed. The rules (tri, quad, tet, hex are the mesh types):
C
C        method                   refine types             mesh
C        constant, junction,      element face edge        tri tet
C          maxsize                faceedge tetedge
C                                 element                  quad hex
C        delta                    edge                     tri tet
C        aspect                   element, face            tet
C                                 element                  tri
C        lambda                   element, face, edge      tet
C                                 element, edge            tri
C        rivara (three kinds),    edge                     tri tet
C          cel, roughness,
C          edge_list
C        interface                edge                     tet
C        spawn                    any                      tet
C        addpts                   element face edge        tri tet
C
C        A mesh of another type (lines, prisms, pyramids, hybrid) is
C        refused only by the methods that need a tri or tet mesh.
C
C     INPUT ARGUMENTS -
C        cmo     - name of the mesh object
C        cmethod - the refine method (constant, rivara, ...)
C        ctopo   - the refine type (element, face, edge, ...)
C
C     OUTPUT ARGUMENTS -
C        why     - blank if the command can be carried out, else the
C                  reason it cannot, for refine_nothing_lg
C
C #####################################################################
C
      implicit none
      include 'local_element.h'
C
      character*(*) cmo, cmethod, ctopo, why
C
      integer nen,nef,nsd,ilen,itype,ierr,lm,lt
      integer icharlnf
      logical tri,quad,tet,hex,crit,longest,known,onelement
      character*4 cmesh
C
      why=' '
      lm=min(20,icharlnf(cmethod))
      lt=min(20,icharlnf(ctopo))
C
C     The mesh type, as the calling routine refine finds it.
C
      call cmo_get_info('nodes_per_element',cmo,nen,ilen,itype,ierr)
      call cmo_get_info('faces_per_element',cmo,nef,ilen,itype,ierr)
      call cmo_get_info('ndimensions_topo',cmo,nsd,ilen,itype,ierr)
      tri = nen.eq.nelmnen(ifelmtri).and.nef.eq.nelmnef(ifelmtri)
      quad= nen.eq.nelmnen(ifelmqud).and.nef.eq.nelmnef(ifelmqud)
     *      .and.nsd.eq.2
      tet = nen.eq.nelmnen(ifelmtet).and.nef.eq.nelmnef(ifelmtet)
     *      .and.nsd.eq.3
      hex = nen.eq.nelmnen(ifelmhex).and.nef.eq.nelmnef(ifelmhex)
     *      .and.nsd.eq.3
      cmesh='this'
      if(tri)  cmesh='tri'
      if(quad) cmesh='quad'
      if(tet)  cmesh='tet'
      if(hex)  cmesh='hex'
C
C     The method: crit, a criterion tested on every cell, face or edge;
C     longest, a method with its own routine, which splits edges.
C
      crit = cmethod.eq.'constant'.or.cmethod.eq.'junction'.or.
     *       cmethod.eq.'maxsize' .or.cmethod.eq.'delta'   .or.
     *       cmethod.eq.'aspect'  .or.cmethod.eq.'lambda'
      longest = cmethod.eq.'rivara'          .or.
     *          cmethod.eq.'rivara_boundary' .or.
     *          cmethod.eq.'rivara_truncated'.or.
     *          cmethod.eq.'cel'             .or.
     *          cmethod.eq.'roughness'       .or.
     *          cmethod.eq.'edge_list'       .or.
     *          cmethod.eq.'interface'       .or.
     *          cmethod.eq.'intrface'
      if(cmethod.eq.'minsize' .or.cmethod.eq.'lambdade'.or.
     *   cmethod.eq.'grading' .or.cmethod.eq.'errormax'.or.
     *   cmethod.eq.'testing' .or.cmethod.eq.'rmelements') then
         why=cmethod(1:lm)//' is no longer supported'
         return
      endif
      if(.not.(crit.or.longest.or.cmethod.eq.'addpts'.or.
     *         cmethod.eq.'spawn')) then
         why='no such method: '//cmethod(1:lm)
         if(cmethod.eq.' '.or.cmethod(1:lm).eq.'-def-')
     *      why='no method given'
         return
      endif
C
C     The refine type.
C
      onelement = ctopo.eq.'element'.or.ctopo.eq.'tet'
      known = onelement.or.ctopo.eq.'face'.or.ctopo.eq.'edge'
      if(crit) known = known.or.ctopo.eq.'faceedge'.or.
     *                 ctopo.eq.'tetedge'
      if(cmethod.eq.'addpts') known = known.or.ctopo.eq.'-all-'
      if(.not.known.and.cmethod.ne.'spawn') then
         why='no such refine type: '//ctopo(1:lt)
         if(ctopo(1:lt).eq.'-def-'.or.ctopo.eq.' ')
     *      why='no refine type given'
         return
      endif
      if((longest.or.cmethod.eq.'delta').and.ctopo.ne.'edge') then
         why=cmethod(1:lm)//' works only with edge'
         return
      endif
      if(cmethod.eq.'aspect'.and.tet.and.
     *   .not.(onelement.or.ctopo.eq.'face')) then
         why='aspect works only with element or face'
         return
      endif
      if(cmethod.eq.'aspect'.and.tri.and..not.onelement) then
         why='aspect works only with element on tri meshes'
         return
      endif
      if(cmethod.eq.'lambda'.and.tet.and.
     *   .not.(onelement.or.ctopo.eq.'face'.or.ctopo.eq.'edge')) then
         why='lambda works only with element, face or edge'
         return
      endif
      if(cmethod.eq.'lambda'.and.tri.and.
     *   .not.(onelement.or.ctopo.eq.'edge')) then
         why='lambda works only with element or edge on tri meshes'
         return
      endif
C
C     The mesh type.
C
      if((cmethod.eq.'spawn'.or.cmethod.eq.'interface'.or.
     *    cmethod.eq.'intrface').and..not.tet) then
         why=cmethod(1:lm)//' works only on tet meshes'
         return
      endif
      if((longest.or.cmethod.eq.'delta'.or.cmethod.eq.'aspect'.or.
     *    cmethod.eq.'lambda'.or.cmethod.eq.'addpts').and.
     *   .not.(tri.or.tet)) then
         why=cmethod(1:lm)//' works only on tri and tet meshes'
         return
      endif
      if((quad.or.hex).and..not.onelement) then
         why='only element works on '//cmesh(1:icharlnf(cmesh))//
     *       ' meshes'
         return
      endif
      return
      end
C
C**********************************************************************
      subroutine refine_amr_lg(imsgin,xmsgin,cmsgin,msgtype,nwds,
     *                         iprd,why)
C
C     PURPOSE -
C        Finds "amr prd_choice" in the command: the directions in which
C        a hex or quad is cut.
C
C     INPUT ARGUMENTS -
C        imsgin, xmsgin, cmsgin, msgtype, nwds - the command's tokens
C
C     OUTPUT ARGUMENTS -
C        iprd    - 0 (no amr, or amr 0), 1, 2, 3, 12, 13, 23, or 4 for
C                  amr 123, which refine_hex_prd also takes
C        why     - blank, or why the number after amr cannot be used
C
      implicit none
      integer nwds, imsgin(nwds), msgtype(nwds)
      real*8 xmsgin(nwds)
      character*(*) cmsgin(nwds)
      integer iprd, i
      character*(*) why
C
      iprd=0
      why=' '
      do i=2,nwds-1
         if(msgtype(i).eq.3) then
            if(cmsgin(i)(1:3).eq.'amr') then
               iprd=0
               if(msgtype(i+1).eq.1) then
                  iprd=imsgin(i+1)
               elseif(msgtype(i+1).eq.2) then
C                 a real number counts if it is a whole one: 12.0
                  iprd=-1
                  if(xmsgin(i+1).ge.0.0d+00.and.
     *               xmsgin(i+1).le.123.0d+00) then
                     if(xmsgin(i+1).eq.anint(xmsgin(i+1)))
     *                  iprd=nint(xmsgin(i+1))
                  endif
               endif
               if(iprd.eq.123) iprd=4
               if(iprd.lt.0.or.(iprd.gt.4.and.iprd.ne.12.and.
     *            iprd.ne.13.and.iprd.ne.23)) then
                  why='amr must be 0, 1, 2, 3, 12, 13, 23 or 123'
                  iprd=0
                  return
               endif
            endif
         endif
      enddo
      return
      end
C
C**********************************************************************
      subroutine refine_field_lg(cmo,cfield,cmethod,npoints,
     *                           ipxfield,why)
C
C     PURPOSE -
C        Gets the values at the vertices of the field that the criterion
C        looks at. maxsize and aspect look only at the shape of the
C        mesh: their field is not used, and can be anything or nothing.
C
C     INPUT ARGUMENTS -
C        cmo      - name of the mesh object
C        cfield   - name of the attribute (imt, itp, icr, isn: also
C                   without the 1)
C        cmethod  - the refine method
C        npoints  - number of vertices
C
C     OUTPUT ARGUMENTS -
C        ipxfield - pointer to one real value for each vertex: the
C                   attribute itself if it is VDOUBLE, else memory of
C                   the caller (isubname 'refine', block 'xfield')
C        why      - blank, or why the field cannot be used
C
      implicit none
      character*(*) cmo, cfield, cmethod, why
      integer npoints
      pointer (ipxfield, xfield)
      real*8 xfield(*)
      pointer (ipiarray, iarray)
      integer iarray(*)
C
      integer i,len,lenout,icscode,ics,index
      integer icharlnf
      character*32 cname,ctype,crank,clen,cinter,cpers,cio
C
      why=' '
      if(cmethod.eq.'maxsize'.or.cmethod.eq.'aspect') then
         call mmgetblk('xfield','refine',ipxfield,npoints,2,ics)
         do i=1,npoints
            xfield(i)=0.0d+00
         enddo
         return
      endif
C
      cname=cfield
      if(cname.eq.'itp') cname='itp1'
      if(cname.eq.'imt') cname='imt1'
      if(cname.eq.'icr') cname='icr1'
      if(cname.eq.'isn') cname='isn1'
      len=min(32,icharlnf(cname))
      if(cname.eq.' '.or.cname.eq.'-def-') then
         why=cmethod(1:min(20,icharlnf(cmethod)))//' needs a field'
         return
      endif
C
      call mmfindbk(cname,cmo,ipiarray,lenout,icscode)
      if(icscode.ne.0) then
         why='no such attribute: '//cname(1:len)
         return
      endif
      call cmo_get_attparam(cname,cmo,index,ctype,crank,clen,cinter,
     *                      cpers,cio,icscode)
C
C     The criterion needs one value at each vertex.
C
      if(clen.ne.'nnodes') then
         why=cname(1:len)//' is not a vertex attribute'
         return
      endif
      if(crank.ne.'scalar') then
         why=cname(1:len)//' has more than one value per vertex'
         return
      endif
      if(ctype(1:7).eq.'VDOUBLE') then
         call mmfindbk(cname,cmo,ipxfield,lenout,icscode)
      elseif(ctype(1:4).eq.'VINT') then
         call mmgetblk('xfield','refine',ipxfield,npoints,2,ics)
         do i=1,npoints
            xfield(i)=iarray(i)
         enddo
      else
         why=cname(1:len)//' is not a number'
      endif
      return
      end
C
C**********************************************************************
      subroutine refine_nothing_lg(why,ierror)
C
C     PURPOSE -
C        Prints the one message for a refine command that leaves the
C        mesh as it was:
C           ERROR refine: did nothing, ...   the command cannot be done
C           refine: did nothing, ...         no cell, face or edge asks
C                                            for it
C
C     INPUT ARGUMENTS -
C        why    - the reason
C        ierror - 1 for the first kind, 0 for the second
C
      implicit none
      character*(*) why
      integer ierror,ierrw
      character*132 logmess
C
      if(ierror.eq.0) then
         logmess='refine: did nothing, '//why
      else
         logmess='ERROR refine: did nothing, '//why
      endif
      call writloga('default',0,logmess,0,ierrw)
      return
      end
