        subroutine excavate
     &      (main_mo, surf_mo, ierror_return)
C
C######################################################################
C
C   PURPOSE - 
C
C       This routine takes as input the names of a mesh and a surface.
C       It then automatically excavates the mesh around the surface, and
C       inserts the surface into the mesh, saving the result into a new
C       mesh specified by the user. The surface mesh must be triangular
C       (addmesh gives an ERROR if it is not). It is not changed. The
C       circumcircles of each element of the surface are computed. Then,
C       any point of the mesh that falls within the equivalent
C       circumsphere of an element of the surface is removed (making an
C       area for good tets to be formed).
C
C   NOTES -
C
C       Syntax for this command:
C       addmesh / excavate / sink_name / mesh_name / surface_name
C           / [bfs] / [connect]
C
C       If the optional 'connect' argument is given, the surface will be
C       addmesh/appended into the background mesh, and connect will be
C       called on the resulting point cloud: subroutine addmesh does
C       both after this routine. The word bfs is accepted and changes
C       nothing: the breadth-first search it stood for never found a
C       vertex, and would have found the same ones as the KD-tree.
C
C######################################################################
C
C   CHANGE HISTORY - 
C
C       This is the first version.
C       6 / 23 / 2010
C       agable
C
C       Dec 2026: the search with bfs removed (see above); no attributes
C       are left on the surface, no kdtree on the main mesh.
C
C######################################################################
C
        implicit none
C
C   main_mo - name of the 3D mesh; vertices and cells are removed from it
C   surf_mo - name of the surface, triangles
C   ierror_return - 0: all right
C
        include 'chydro.h'
        include 'local_element.h'
C
        character*(*)   main_mo, surf_mo
        integer         ierror_return
C
        character*32    isubname
        character*256   cmd
        real*8          a(3), b(3), c(3), cen(3), x, y, z
        real*8          aa, bb, cc, rad, dist
        integer         nmelems, nselems, ncelems, i, i2, i3, i4,
     &                  n1, n2, n3, nrem, node, ilen, itype, ierror,
     &                  ierrw, icharlnf
        real*8          bboxx(8), bboxy(8), bboxz(8)
C
C   Surface: connectivity and coordinates
        pointer         (ipitets, itets), (iptetoffs, itetoffs)
        integer         itets(*), itetoffs(*)
        pointer         (ipxics, xics), (ipyics, yics), (ipzics, zics)
        real*8          xics(*), yics(*), zics(*)
C   Main mesh: the same, cell types, point types and its kdtree
        pointer         (ipitetm, itetm), (iptetoffm, itetoffm)
        integer         itetm(*), itetoffm(*)
        pointer         (ipxicm, xicm), (ipyicm, yicm), (ipzicm, zicm)
        real*8          xicm(*), yicm(*), zicm(*)
        pointer         (iptettyp, itettyp), (ipitp1, itp1)
        integer         itettyp(*), itp1(*)
        pointer         (iplinkt, linkt), (ipsbox, sbox)
        integer         linkt(*)
        real*8          sbox(*)
        pointer         (ipfound, elemfound)
        integer         elemfound(*)
C
C######################################################################
C
        isubname = 'excavate'
        ierror_return = 0
C
C   Compute a KD-tree on the main mesh. Intersect it with the
C   circumspheres of the triangles to find candidate cells. Then
C   compute the distances from their vertices to the circumcenters, and
C   dud the vertices whose distance is not more than the circumradius.
C
        cmd = 'cmo/select/' // main_mo(1:icharlnf(main_mo))
     &        // '; finish'
        call dotask(cmd, ierror)
        cmd = 'kdtree/build; finish'
        call dotask(cmd, ierror)

        call cmo_get_info('nelements',surf_mo,nselems,ilen,itype,ierror)
        call cmo_get_info('itet',surf_mo,ipitets,ilen,itype,ierror)
        call cmo_get_info('itetoff',surf_mo,iptetoffs,ilen,itype,ierror)
        call cmo_get_info('xic',surf_mo,ipxics,ilen,itype,ierror)
        call cmo_get_info('yic',surf_mo,ipyics,ilen,itype,ierror)
        call cmo_get_info('zic',surf_mo,ipzics,ilen,itype,ierror)
        call cmo_get_info('nelements',main_mo,nmelems,ilen,itype,ierror)
        call cmo_get_info('itet',main_mo,ipitetm,ilen,itype,ierror)
        call cmo_get_info('itetoff',main_mo,iptetoffm,ilen,itype,ierror)
        call cmo_get_info('itettyp',main_mo,iptettyp,ilen,itype,ierror)
        call cmo_get_info('xic',main_mo,ipxicm,ilen,itype,ierror)
        call cmo_get_info('yic',main_mo,ipyicm,ilen,itype,ierror)
        call cmo_get_info('zic',main_mo,ipzicm,ilen,itype,ierror)
        call cmo_get_info('itp1',main_mo,ipitp1,ilen,itype,ierror)
        call cmo_get_info('linkt',main_mo,iplinkt,ilen,itype,ierror)
        call cmo_get_info('sbox',main_mo,ipsbox,ilen,itype,ierror)
        call mmgetblk('elemfound',isubname,ipfound,nmelems,1,ierror)
C
        nrem = 0
        do i=1,nselems
            n1 = itets(itetoffs(i)+1)
            n2 = itets(itetoffs(i)+2)
            n3 = itets(itetoffs(i)+3)
C
C   Circumcenter: a and b are the sides from vertex 1, c = a x b;
C   center - vertex 1 = ( |a|**2 (b x c) + |b|**2 (c x a) ) / 2|c|**2
C
            a(1) = xics(n2) - xics(n1)
            a(2) = yics(n2) - yics(n1)
            a(3) = zics(n2) - zics(n1)
            b(1) = xics(n3) - xics(n1)
            b(2) = yics(n3) - yics(n1)
            b(3) = zics(n3) - zics(n1)
            c(1) = a(2)*b(3) - a(3)*b(2)
            c(2) = a(3)*b(1) - a(1)*b(3)
            c(3) = a(1)*b(2) - a(2)*b(1)
            aa = a(1)**2 + a(2)**2 + a(3)**2
            bb = b(1)**2 + b(2)**2 + b(3)**2
            cc = c(1)**2 + c(2)**2 + c(3)**2
C   A triangle of area 0 has no circumcircle
            if (cc .gt. 0.d0) then
            cen(1) = (aa*(b(2)*c(3)-b(3)*c(2))
     &              + bb*(c(2)*a(3)-c(3)*a(2)))/(2.d0*cc)
            cen(2) = (aa*(b(3)*c(1)-b(1)*c(3))
     &              + bb*(c(3)*a(1)-c(1)*a(3)))/(2.d0*cc)
            cen(3) = (aa*(b(1)*c(2)-b(2)*c(1))
     &              + bb*(c(1)*a(2)-c(2)*a(1)))/(2.d0*cc)
            rad = sqrt(cen(1)**2 + cen(2)**2 + cen(3)**2)
            x = cen(1) + xics(n1)
            y = cen(2) + yics(n1)
            z = cen(3) + zics(n1)
C
C   The eight corners of the box around the circumsphere
            do i2=1,8
                bboxx(i2) = x + rad
                bboxy(i2) = y + rad
                bboxz(i2) = z + rad
                if (i2 .le. 4) bboxx(i2) = x - rad
                if (mod(i2, 2) .eq. 1) bboxy(i2) = y - rad
                if (i2 .ge. 3 .and. i2 .le. 6) bboxz(i2) = z - rad
            enddo
            call kDtreeselect(8, bboxx, bboxy, bboxz, linkt, sbox,
     &                        ncelems, elemfound, ierror)
C
C   Dud the vertices of these cells that are inside the sphere:
C   21 (ifitpdud) is the value of itp1 for a vertex to be removed
            do i2=1,ncelems
                i4 = elemfound(i2)
                do i3=1,nelmnen(itettyp(i4))
                    node = itetm(itetoffm(i4)+i3)
                    dist = sqrt((x-xicm(node))**2 + (y-yicm(node))**2
     &                        + (z-zicm(node))**2)
                    if (dist .le. rad*(1.d0+1.d-9) .and.
     &                  itp1(node) .ne. ifitpdud) then
                        itp1(node) = ifitpdud
                        nrem = nrem + 1
                    endif
                enddo
            enddo
            endif
        enddo
C
        write(cmd,'(a,i15)')
     &  'EXCAVATE total number of dudded nodes: ',nrem
        call writloga('default',1,cmd(1:80),1,ierrw)
C
        call mmrelprt(isubname,ierror)
C
C   Remove the KD-tree, which is one of the old cells, and all the
C   points we just dudded, with their cells.
        cmd = 'kdtree/release; finish'
        call dotask(cmd, ierror)
        cmd = 'geniee; finish'
        call dotask(cmd, ierror)
        cmd = 'rmpoint/compress; finish'
        call dotask(cmd, ierror)

        return
        end
