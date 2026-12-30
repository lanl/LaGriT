      subroutine addatt_check_lg(cmo_name,keyword,att_name,must_exist,
     &   ctype_want,crank_want,clen_want,ierror)
C
C#######################################################################
C
C     PURPOSE -
C
C        Checks an attribute before a keyword of cmo / addatt reads it
C        or fills it:
C           cmo / addatt / mo / keyword / att_name ...
C        An attribute that is there already keeps its type, rank and
C        length. If these are not the ones the keyword works with, the
C        values would be written past the end of the array (cell values
C        in a vertex attribute of a tet mesh), or be read as another
C        type. So this is an ERROR, and the caller changes nothing.
C
C     INPUT ARGUMENTS -
C
C        cmo_name   - the mesh object
C        keyword    - the keyword, for the message
C        att_name   - the attribute
C        must_exist - .true. if the keyword reads this attribute
C        ctype_want - the type it must have   (VDOUBLE, VINT)
C        crank_want - the rank it must have   (scalar, vector)
C        clen_want  - the length it must have (nnodes, nelements)
C
C     OUTPUT ARGUMENTS -
C
C        ierror     - 0 good, or not there and must_exist is .false.
C                     1 not there, or of another kind
C
C#######################################################################
C
      implicit none
C
      character*(*) cmo_name, keyword, att_name
      character*(*) ctype_want, crank_want, clen_want
      logical must_exist
      integer ierror
C
      character*32 ctype, crank, clength, cinterp, cpers, cioflag
      character*132 logmess
      integer index, ierr
      integer icharlnf
      external icharlnf
C
C#######################################################################
C
      ierror = 0
      call cmo_get_attparam(att_name,cmo_name,index,ctype,crank,
     &   clength,cinterp,cpers,cioflag,ierr)
C
C.... Not there: good if the keyword is going to make it
C
      if(ierr .ne. 0) then
         if(must_exist) then
            ierror = 1
            write(logmess,'(5a)') 'ADDATT error: ',
     &         keyword(1:icharlnf(keyword)),
     &         ' needs an attribute that is not there: ',
     &         att_name(1:icharlnf(att_name))
            call writloga('default',1,logmess,0,ierr)
         endif
         return
      endif
C
C.... There: it must be of the kind the keyword works with
C
      if(ctype .ne. ctype_want .or. crank .ne. crank_want .or.
     &   clength .ne. clen_want) then
         ierror = 1
         write(logmess,'(9a)') 'ADDATT error: ',
     &      keyword(1:icharlnf(keyword)),' needs ',
     &      ctype_want(1:icharlnf(ctype_want)),' / ',
     &      crank_want(1:icharlnf(crank_want)),' / ',
     &      clen_want(1:icharlnf(clen_want))
         call writloga('default',1,logmess,0,ierr)
         write(logmess,'(8a)') '  but attribute ',
     &      att_name(1:icharlnf(att_name)),' is ',
     &      ctype(1:icharlnf(ctype)),' / ',
     &      crank(1:icharlnf(crank)),' / ',
     &      clength(1:icharlnf(clength))
         call writloga('default',0,logmess,0,ierr)
      endif
C
      return
      end
