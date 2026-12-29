      block data blockcom
       implicit none
C
C#######################################################################
C
C     PURPOSE -
C
C        THIS ROUTINE INITIALIZES DATA IN A NUMBER OF COMMON BLOCKS.
C
C
C     INPUT ARGUMENTS -
C
C          NONE
C
C
C     OUTPUT ARGUMENTS -
C
C        NONE
C
C
C     CHANGE HISTORY -
C

C        $Log: blockcom.h,v $
C        Revision 2.00  2007/11/05 19:45:46  spchu
C        Import to CVS
C
CPVCS    
CPVCS       Rev 1.1   20 Jun 2001 15:37:04   kuprat
CPVCS    Propagated Tinka's fix from blockcom_nosb.f:
CPVCS    fixed error in ielmnode0 for pri and hex
CPVCS    
CPVCS       Rev 1.0   Fri Apr 07 10:38:58 2000   dcg
CPVCS    Initial revision.
CPVCS    
CPVCS       Rev 1.2   Wed Apr 05 15:47:30 2000   nnc
CPVCS    Removed the stub routine that was added to force linking of the
CPVCS    block data under the Absoft compiler.  Instead we now include
CPVCS    this file in initlagrit_nosb.f.
CPVCS    
CPVCS       Rev 1.1   Wed Apr 05 13:34:06 2000   nnc
CPVCS    Minor source modifications required by the Absoft compiler.
CPVCS    
CPVCS       Rev 1.0   24 Jan 2000 16:20:52   dcg
CPVCS    Initial revision.
CPVCS    
CPVCS       Rev 1.58   Fri Nov 12 09:07:24 1999   dcg
CPVCS    remove unused variables
CPVCS    
CPVCS       Rev 1.57   Tue Jun 29 14:25:04 1999   jtg
CPVCS    removed the tabs ...
CPVCS
CPVCS       Rev 1.56   Tue Jun 29 13:53:30 1999   jtg
CPVCS    additional local element data structures added (ielmedge2,
CPVCS    ielmface3,ielmface4,ielmnode0,ielmnode1,ielmnode2,ielmnode3)
CPVCS
CPVCS       Rev 1.55   Wed Sep 30 11:59:22 1998   dcg
CPVCS    fix qmbuff common
CPVCS
CPVCS       Rev 1.54   Fri Jun 19 16:51:22 1998   dcg
CPVCS    allow longer dictionary path
CPVCS
CPVCS       Rev 1.53   Wed Nov 26 11:26:58 1997   dcg
CPVCS    ibm change - remove data statement for variable not in common
CPVCS
CPVCS       Rev 1.52   Wed Nov 19 16:46:44 1997   dcg
CPVCS    add save statement
CPVCS    add geometry common block and include file
CPVCS
CPVCS       Rev 1.50   Fri Oct 03 12:07:34 1997   dcg
CPVCS    fix getcmds common blocks - make lengths match
CPVCS    lengths in getcmds.f
CPVCS
CPVCS       Rev 1.49   Wed May 14 15:19:14 1997   dcg
CPVCS    eliminate double initializing of nwrunpar, irunparm(1)
CPVCS    these were equivalenced in a .h file
CPVCS
CPVCS       Rev 1.48   Mon Apr 14 16:39:10 1997   pvcs
CPVCS    No change.
CPVCS
CPVCS       Rev 1.47   Tue Nov 05 10:05:12 1996   dcg
CPVCS    separate integer,real and charater variable in common
CPVCS
CPVCS       Rev 1.46   Wed May 22 10:13:30 1996   dcg
CPVCS    get nconbnd from mesh object
CPVCS
CPVCS       Rev 1.45   Thu May 16 10:21:42 1996   dcg
CPVCS    changes for new interface type 3 and for new icontab, xcontab
CPVCS
CPVCS       Rev 1.43   Fri May 03 10:46:58 1996   dcg
CPVCS    changes for new point type --virtual interfaces
CPVCS
CPVCS       Rev 1.42   Fri Mar 08 09:41:56 1996   jxf
CPVCS    Added marching cubes tables for prisms.
CPVCS
CPVCS       Rev 1.41   Wed Jan 24 12:21:48 1996   jxf
CPVCS    Added common block and data for isosurface marching cubes.
CPVCS
CPVCS       Rev 1.40   11/16/95 17:10:16   het
CPVCS    Modify the inside_hex, inside_tet, inside_quad and inside_tri routines
CPVCS
CPVCS       Rev 1.39   09/13/95 14:34:34   het
CPVCS    Correct an error
CPVCS
CPVCS       Rev 1.38   08/30/95 21:07:34   het
CPVCS    Put cmo table data into the cmoatt storage block
CPVCS
CPVCS       Rev 1.37   08/22/95 06:52:06   het
CPVCS    Split the storage block for CMO variables.
CPVCS
CPVCS       Rev 1.36   07/17/95 16:02:16   dcg
CPVCS    use names for point types
CPVCS
CPVCS       Rev 1.35   06/07/95 16:13:02   het
CPVCS    Change character*32 idsb to character*132 idsb
CPVCS
CPVCS       Rev 1.34   06/05/95 10:37:48   het
CPVCS    Make changes for hybrid_grids
CPVCS
CPVCS       Rev 1.33   05/30/95 07:50:30   het
CPVCS    Replace mesh_object subroutine parameters by cmo-calls
CPVCS
CPVCS       Rev 1.32   05/26/95 13:23:18   het
CPVCS
CPVCS
CPVCS       Rev 1.31   05/23/95 08:55:18   het
CPVCS    Add the include file for blockini.h
CPVCS
CPVCS       Rev 1.30   05/11/95 13:24:18   het
CPVCS    Initialize the nwrunprm variable
CPVCS
CPVCS       Rev 1.29   05/05/95 09:23:56   ejl
CPVCS    Changed name of epsilond to epsilonl.
CPVCS
CPVCS       Rev 1.28   05/04/95 10:16:16   ejl
CPVCS    Added epsilond, epsilona, epsilonv to the dictionary
CPVCS
CPVCS       Rev 1.27   05/02/95 16:46:20   het
CPVCS    Correct an error with nwrunpar in blockcom.f
CPVCS
CPVCS       Rev 1.26   05/01/95 08:35:40   het
CPVCS    Modifiy all the storage block calles for long names
CPVCS
CPVCS       Rev 1.25   03/31/95 12:42:44   dcg
CPVCS    fix psetc common block to match character*32 lengths
CPVCS
CPVCS
CPVCS       Rev 1.22   03/28/95 12:35:14   het
CPVCS    Add the binary dumpx3d/readx3d commands and correct associated mm-errors.
CPVCS
CPVCS       Rev 1.21   03/23/95 22:57:14   het
CPVCS    Add the model routines and add the cmo name into the idsbs
CPVCS
CPVCS       Rev 1.20   03/17/95 21:11:22   het
CPVCS    Add the model and dictionary calles
CPVCS
CPVCS       Rev 1.19   02/16/95 10:37:16   ejl
CPVCS    Changed some of the entries in the Default Mesh Object.
CPVCS
CPVCS       Rev 1.18   02/10/95 09:09:36   ejl
CPVCS    New routines: copy, move, delatt, length, list.
CPVCS    Cleaned up, implicit none.
CPVCS
CPVCS       Rev 1.17   01/31/95 13:20:06   het
CPVCS    Make cmo a common block variable
CPVCS
CPVCS       Rev 1.16   01/31/95 07:02:42   het
CPVCS    Add ign1 to the list of default mesh_object variables
CPVCS
CPVCS       Rev 1.15   01/30/95 06:22:30   het
CPVCS    Fix several cmo errors
CPVCS
CPVCS       Rev 1.14   01/24/95 08:54:42   het
CPVCS    Correct an error initializiing the cmo data.
CPVCS
CPVCS
CPVCS       Rev 1.13   01/23/95 12:41:18   het
CPVCS    Define the default cmo_attribute table.
CPVCS
CPVCS
CPVCS       Rev 1.12   01/19/95 09:51:58   het
CPVCS
CPVCS
CPVCS       Rev 1.11   01/13/95 18:20:10   het
CPVCS
CPVCS
CPVCS       Rev 1.10   01/09/95 17:32:14   het
CPVCS    Unicos changes.
CPVCS
CPVCS
CPVCS       Rev 1.9   01/02/95 15:11:32   het
CPVCS    Correct the common for getcmds.
CPVCS
CPVCS
CPVCS       Rev 1.8   12/24/94 11:10:38   het
CPVCS    Remove the xbb() and coord() arrays to the chydro.h include file.
CPVCS
CPVCS
CPVCS       Rev 1.7   12/11/94 18:35:20   het
CPVCS    Fixed an error for the SGI.
CPVCS
CPVCS
CPVCS       Rev 1.6   12/09/94 22:48:40   het
CPVCS    Make changes to support the new cmo_ routines.
CPVCS
CPVCS
CPVCS       Rev 1.5   12/06/94 19:09:42   het
CPVCS    Add the data definition for the current mesh object definition.
CPVCS
CPVCS
CPVCS       Rev 1.4   12/02/94 16:18:50   dcg
CPVCS     changes required to compile on IBM RS6000
CPVCS
CPVCS       Rev 1.3   11/23/94 10:15:02   dcg
CPVCS     fixed IBM specific compiler errors
CPVCS
CPVCS       Rev 1.2   11/22/94 14:45:28   dcg
CPVCS      change default code version information
CPVCS
CPVCS       Rev 1.1   11/17/94 22:04:52   het
CPVCS    Added block data for the "neibor.h" include file.
CPVCS
C
C#######################################################################
C
      include "chydro.h"
      include "consts.h"
      include "cmerge.h"
      include "local_element.h"
      save

C
C     ******************************************************************
C
C     LOG MESSAGES.
C
      character logmess*132
      common /logmes1/ logmess
C
C#######################################################################
C
C        THIS COMDECK CONTAINS NEIGHBOR RECONNECTION DATA.

C
      include "neibor.h"
C
C
C
C     THESE ARRAYS CONTAIN THE LAST MESSAGE PROCESSED SO THAT IT CAN BE
C     REPEATED.
      integer nd,id
      parameter ( nd=5  )
      common /getcmd1i/  id(nd)

C
      common/kent1/igeom_gwt
      integer igeom_gwt
C
C     THIS COMMON PROVIDES SPACE FOR A CFTLIB MESSAGE BUFFER.
C     NOTE: THIS BUFFER IS 64 WORDS LONG FOLLOWED BY 1 WORD THAT
C           INDICATES HOW MANY CHARACTERS ARE IN THE BUFFER.  IF THE
C           FIRST WORD EQUALS -1, THEN NO MESSAGE IS PRESENT.
C
C
C     ******************************************************************
C
C     INITIALIZE MERGE DATA.
      integer i, j
C
      data(mtable( 0,i),i=0,59)/1,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable( 1,i),i=0,59)/1,1,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable( 2,i),i=0,59)/1,1,1,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable( 3,i),i=0,59)/1,1,1,1,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable( 4,i),i=0,59)/1,1,1,1,1,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable( 5,i),i=0,59)/1,1,1,1,1,1,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable( 6,i),i=0,59)/1,1,1,1,1,1,1,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable( 7,i),i=0,59)/1,1,1,1,1,1,1,1,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable( 8,i),i=0,59)/1,1,1,1,1,1,1,1,1,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable( 9,i),i=0,59)/1,1,1,1,1,1,1,1,1,1,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(10,i),i=0,59)/1,1,1,1,1,1,1,1,1,1,1,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(11,i),i=0,59)/1,1,1,1,1,1,1,1,1,1,0,1,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(12,i),i=0,59)/1,1,1,1,1,1,1,1,1,1,1,1,1,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(13,i),i=0,59)/1,1,1,1,1,1,1,1,1,1,1,1,1,1,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(14,i),i=0,59)/1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(15,i),i=0,59)/1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(16,i),i=0,59)/1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(17,i),i=0,59)/1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(18,i),i=0,59)/1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(19,i),i=0,59)/1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(20,i),i=0,59)/0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(21,i),i=0,59)/0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(22,i),i=0,59)/0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(23,i),i=0,59)/0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(24,i),i=0,59)/0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(25,i),i=0,59)/0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(26,i),i=0,59)/0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(27,i),i=0,59)/0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(28,i),i=0,59)/0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(29,i),i=0,59)/0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(30,i),i=0,59)/0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(31,i),i=0,59)/0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(32,i),i=0,59)/0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(33,i),i=0,59)/0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(34,i),i=0,59)/0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(35,i),i=0,59)/0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(36,i),i=0,59)/0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(37,i),i=0,59)/0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(38,i),i=0,59)/0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(39,i),i=0,59)/0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(40,i),i=0,59)/0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(41,i),i=0,59)/0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(42,i),i=0,59)/0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(43,i),i=0,59)/0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(44,i),i=0,59)/0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(45,i),i=0,59)/0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(46,i),i=0,59)/0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(47,i),i=0,59)/0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(48,i),i=0,59)/0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(49,i),i=0,59)/0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(50,i),i=0,59)/0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(51,i),i=0,59)/0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(52,i),i=0,59)/0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(53,i),i=0,59)/0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(54,i),i=0,59)/0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(55,i),i=0,59)/0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(56,i),i=0,59)/0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(57,i),i=0,59)/0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(58,i),i=0,59)/0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
      data(mtable(59,i),i=0,59)/0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,
     *                          0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0/
C
C     ******************************************************************
C
C
C     TETRAHEDRON DATA
C
c     comment out initialization and let compiler take care of it
c     this causes fits on mac os x compilers
c     because we have 2 instances of pointer sizes
c     see kfix and xfix in neibor.h 
c     data ntetmax/0/
C     ******************************************************************
C
C
C     FITWORD PACKING/UNPACKING DATA FOR TYPE 1 FITWORDS.
C
      data ifitpst1, ifitpen1           /  0,  7     /
      data ifitpint, ifitpini           /  0,  2     /
      data ifitpvrt, ifitpvin           /  3,  4     /
      data ifitpst2, ifitpen2           /  8, 19     /
      data ifitpvif, ifitpalb           /  8,  9     /
      data ifitprfl, ifitpfre, ifitpirb, ifitpifb, ifitprfb, ifitpirf
     *                                  / 10, 11, 12, 13, 14, 15 /
      data ifitpvrb, ifitpvfb, ifitpvrf, ifitpvir
     *                                  / 16, 17, 18, 19         /
      data ifitpinb / 12 /
      data ifitpst3, ifitpen3           / 20, 29     /
      data ifitpmrg, ifitpdud           / 20, 21     /
      data ifitpst4, ifitpen4           / 30, 256    /
      data ifitppin, ifitpcup           / 30, 41     /
C     Point type names
      data inamprfl, inampfre, inampirb, inampifb, inamprfb, inampirf
     *      , inampint, inampdud, inampmrg, inamppar, inampini
     *      /'rfl','fre','irb','ifb','rfb','ifr','int','dud','mrg','par'
     *     ,'ini'/
      data inampvrb, inampvfb, inampvrf, inampvir, inampvif, inampalb
     *      /'vrb','vfb','vrf','vir','vif','alb'/
      data inampvrt, inampvin
     *      /'vrt','vin'/
C
C
C     ******************************************************************
C
C     INITIALIZE NEIGHBOR VARIALBES.
C
c
C     __________________________________________________________________
C

C     SET SOME MERGING COUNTERS.
C
      data npairs, npairs2  / 0, 0 /
C
C     ******************************************************************
C
C     SET COORDINATE SYSTEM ROTATION MATRIX (CURRENT AND SAVED) AND
C     COORDINATE SYSTEM ORIGIN (CURRENT AND SAVED) AND
C     NORMAL COORDINATE SYSTEM FLAGR(0=NORMAL).
C
      data (rotatc(1,i), i=1,3) /1., 0., 0./
      data (rotatc(2,i), i=1,3) /0., 1., 0./
      data (rotatc(3,i), i=1,3) /0., 0., 1./
      data (rotats(1,i), i=1,3) /1., 0., 0./
      data (rotats(2,i), i=1,3) /0., 1., 0./
      data (rotats(3,i), i=1,3) /0., 0., 1./
      data (origc(i), i=1,3) /0., 0., 0./
      data normflgc, normflgs / 0, 0 /
      data (origs(i), i=1,3) /0., 0., 0./

c
C     INITIALIZE BLOCK DATA STATAMENTS IN THE "NEIBOR.H" INCLUDE FILE.
C
C
C
C     ******************************************************************
C
C     "face" DATA
C
      data iflist / 2, 3, 4,
     *              1, 4, 3,
     *              1, 2, 4,
     *              1, 3, 2 /
C
C     ******************************************************************
C
C     "face3ds" DATA
C
      data iflists / 2, 3, 1, 3, 1, 2, 1, 2, 3 /
C
C     ******************************************************************
C
C     "ielist" OR EDGELIST DATA
C
      data ielist  / 1, 2,
     *               3, 4,
     *               1, 3,
     *               4, 2,
     *               1, 4,
     *               2, 3,
     *               2, 3,
     *               1, 4,
     *               2, 4,
     *               3, 1,
     *               3, 4,
     *               1, 2 /
C
C     ******************************************************************
C
C     "ielist2" OR ALTERNATIVE EDGELIST DATA
C
      data ielist2 / 4, 5,
     *               6, 2,
     *               3, 6,
     *               1, 3,
     *               5, 1,
     *               2, 4 /
C
C     ******************************************************************
C
C     "ifliplst" OR FLIP-LIST DATA
C
      data ifliplst / 1, 4,
     *                3, 2,
     *                3, 4,
     *                2, 4,
     *                5, 1,
     *                5, 4,
     *                2, 6,
     *                3, 1,
     *                3, 6,
     *                2, 5,
     *                6, 1,
     *                6, 5 /
C
C     ******************************************************************
C
C     "itpconv" OR POINT TYPE CONVERSION DATA
C
      data itpconv( 0) / 0 /
      data itpconv( 2) / 2 /
      data itpconv(10) / 1 /
      data itpconv(11) / 1 /
      data itpconv(12) / 5 /

C
C     ******************************************************************
C
C     REFLECTED BOUNDARY-POINT INFORMATION.
C
      data nb / 0 /
      data ibbflag / 0 /
      data ib / nbpr*0 /
      data xbb, ybb, zbb / nbpr3*0.0, nbpr3*0.0, nbpr3*0.0 /
      data ubb, vbb, wbb / nbpr3*0.0, nbpr3*0.0, nbpr3*0.0 /
      data xbbnorm, ybbnorm, zbbnorm / nbpr*0, nbpr*0, nbpr*0 /
      data pbb, rbb, ebb,tbb / nbpr*0, nbpr*0, nbpr*0, nbpr*0 /

C
C
C     ******************************************************************
C
C     INITIALIZE THE LOCAL ELEMENT INFO
C
C
      data celmnames / 'pnt',
     *                 'lin',
     *                 'tri',
     *                 'qud',
     *                 'tet',
     *                 'pyr',
     *                 'pri',
     *                 'hex',
     *                 'hyb',
     *                 'ply'
     *               /
C
      data ifelmpnt / 1 /
      data ifelmlin / 2 /
      data ifelmtri / 3 /
      data ifelmqud / 4 /
      data ifelmtet / 5 /
      data ifelmpyr / 6 /
      data ifelmpri / 7 /
      data ifelmhex / 8 /
      data ifelmhyb / 9 /
      data ifelmply / 10 /
C
      data nelmnen / 1, 2, 3, 4, 4, 5, 6,  8, 10, 10 /
      data nelmnef / 0, 2, 3, 4, 4, 5, 5,  6, 10, 10 /
      data nelmnee / 0, 1, 3, 4, 6, 8, 9, 12, 12, 12 /
C
C
C     *****************************************************************
C     Define the number of nodes associated with each element face.
C
C     see also ielmface3
C
      data ielmface0 / 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
     *                 1, 1, 0, 0, 0, 0, 0, 0, 0, 0,
     *                 2, 2, 2, 0, 0, 0, 0, 0, 0, 0,
     *                 2, 2, 2, 2, 0, 0, 0, 0, 0, 0,
     *                 3, 3, 3, 3, 0, 0, 0, 0, 0, 0,
     *                 4, 3, 3, 3, 3, 0, 0, 0, 0, 0,
     *                 3, 3, 4, 4, 4, 0, 0, 0, 0, 0,
     *                 4, 4, 4, 4, 4, 4, 0, 0, 0, 0,
     *                 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
     *                 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
     *               /
C
C
C
C     *****************************************************************
C     Define the list of local nodes associated with each element face.
C
      data ((ielmface1(i,j,1),i=1,maxnee1),j=1,maxnef) / 0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0
     *                                                 /
      data ((ielmface1(i,j,2),i=1,maxnee1),j=1,maxnef) / 1, 0, 0, 0,
     *                                                   2, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0
     *                                                 /
      data ((ielmface1(i,j,3),i=1,maxnee1),j=1,maxnef) / 2, 3, 0, 0,
     *                                                   3, 1, 0, 0,
     *                                                   1, 2, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0
     *                                                 /
      data ((ielmface1(i,j,4),i=1,maxnee1),j=1,maxnef) / 1, 2, 0, 0,
     *                                                   2, 3, 0, 0,
     *                                                   3, 4, 0, 0,
     *                                                   4, 1, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0
     *                                                 /
      data ((ielmface1(i,j,5),i=1,maxnee1),j=1,maxnef) / 2, 3, 4, 0,
     *                                                   1, 4, 3, 0,
     *                                                   1, 2, 4, 0,
     *                                                   1, 3, 2, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0
     *                                                 /
      data ((ielmface1(i,j,6),i=1,maxnee1),j=1,maxnef) / 1, 4, 3, 2,
     *                                                   1, 2, 5, 0,
     *                                                   2, 3, 5, 0,
     *                                                   3, 4, 5, 0,
     *                                                   4, 1, 5, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0
     *                                                 /
      data ((ielmface1(i,j,7),i=1,maxnee1),j=1,maxnef) / 1, 3, 2, 0,
     *                                                   4, 5, 6, 0,
     *                                                   1, 2, 5, 4,
     *                                                   2, 3, 6, 5,
     *                                                   1, 4, 6, 3,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0
     *                                                 /
      data ((ielmface1(i,j,8),i=1,maxnee1),j=1,maxnef) / 1, 4, 3, 2,
     *                                                   5, 6, 7, 8,
     *                                                   1, 2, 6, 5,
     *                                                   2, 3, 7, 6,
     *                                                   3, 4, 8, 7,
     *                                                   1, 5, 8, 4,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0
     *                                                 /
      data ((ielmface1(i,j,9),i=1,maxnee1),j=1,maxnef) / 0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0
     *                                                 /
      data ((ielmface1(i,j,10),i=1,maxnee1),j=1,maxnef) / 0, 0, 0, 0,
     *                                                    0, 0, 0, 0,
     *                                                    0, 0, 0, 0,
     *                                                    0, 0, 0, 0,
     *                                                    0, 0, 0, 0,
     *                                                    0, 0, 0, 0,
     *                                                    0, 0, 0, 0,
     *                                                    0, 0, 0, 0,
     *                                                    0, 0, 0, 0,
     *                                                    0, 0, 0, 0
     *                                                  /
C
C
C     *****************************************************************
C     Define the local edges associated with each face.
C
      data ((ielmface2(i,j,1),i=1,maxnee1),j=1,maxnef) / 0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0
     *                                                 /
      data ((ielmface2(i,j,2),i=1,maxnee1),j=1,maxnef) / 0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0
     *                                                 /
      data ((ielmface2(i,j,3),i=1,maxnee1),j=1,maxnef) / 3, 0, 0, 0,
     *                                                   2, 0, 0, 0,
     *                                                   1, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0
     *                                                 /
      data ((ielmface2(i,j,4),i=1,maxnee1),j=1,maxnef) / 1, 0, 0, 0,
     *                                                   3, 0, 0, 0,
     *                                                   4, 0, 0, 0,
     *                                                   2, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0
     *                                                 /
      data ((ielmface2(i,j,5),i=1,maxnee1),j=1,maxnef) / 6, 5, 4, 0,
     *                                                   6, 2, 3, 0,
     *                                                   5, 3, 1, 0,
     *                                                   4, 1, 2, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0
     *                                                 /
      data ((ielmface2(i,j,6),i=1,maxnee1),j=1,maxnef) / 2, 6, 4, 1,
     *                                                   1, 5, 3, 0,
     *                                                   4, 7, 5, 0,
     *                                                   6, 8, 7, 0,
     *                                                   2, 3, 8, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0
     *                                                 /
      data ((ielmface2(i,j,7),i=1,maxnee1),j=1,maxnef) / 2, 4, 1, 0,
     *                                                   7, 9, 8, 0,
     *                                                   1, 5, 7, 3,
     *                                                   4, 6, 9, 5,
     *                                                   3, 8, 6, 2,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0
     *                                                 /
      data ((ielmface2(i,j,8),i=1,maxnee1),j=1,maxnef) / 2, 6, 4, 1,
     *                                                   9,11,12,10,
     *                                                   1, 5, 9, 3,
     *                                                   4, 7,11, 5,
     *                                                   6, 8,12, 7,
     *                                                   3,10, 8, 2,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0
     *                                                 /
      data ((ielmface2(i,j,9),i=1,maxnee1),j=1,maxnef) / 0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0,
     *                                                   0, 0, 0, 0
     *                                                 /
      data ((ielmface2(i,j,10),i=1,maxnee1),j=1,maxnef) / 0, 0, 0, 0,
     *                                                    0, 0, 0, 0,
     *                                                    0, 0, 0, 0,
     *                                                    0, 0, 0, 0,
     *                                                    0, 0, 0, 0,
     *                                                    0, 0, 0, 0,
     *                                                    0, 0, 0, 0,
     *                                                    0, 0, 0, 0,
     *                                                    0, 0, 0, 0,
     *                                                    0, 0, 0, 0
     *                                                  /
C
C
C     *****************************************************************
C     Define the list of local nodes associated with each edge.
C
      data ((ielmedge1(i,j,1),i=1,2),j=1,maxnee2) / 0, 0,
     *                                              0, 0,
     *                                              0, 0,
     *                                              0, 0,
     *                                              0, 0,
     *                                              0, 0,
     *                                              0, 0,
     *                                              0, 0,
     *                                              0, 0,
     *                                              0, 0,
     *                                              0, 0,
     *                                              0, 0
     *                                            /
      data ((ielmedge1(i,j,2),i=1,2),j=1,maxnee2) / 1, 2,
     *                                              0, 0,
     *                                              0, 0,
     *                                              0, 0,
     *                                              0, 0,
     *                                              0, 0,
     *                                              0, 0,
     *                                              0, 0,
     *                                              0, 0,
     *                                              0, 0,
     *                                              0, 0,
     *                                              0, 0
     *                                            /
      data ((ielmedge1(i,j,3),i=1,2),j=1,maxnee2) / 1, 2,
     *                                              1, 3,
     *                                              2, 3,
     *                                              0, 0,
     *                                              0, 0,
     *                                              0, 0,
     *                                              0, 0,
     *                                              0, 0,
     *                                              0, 0,
     *                                              0, 0,
     *                                              0, 0,
     *                                              0, 0
     *                                            /
      data ((ielmedge1(i,j,4),i=1,2),j=1,maxnee2) / 1, 2,
     *                                              1, 4,
     *                                              2, 3,
     *                                              3, 4,
     *                                              0, 0,
     *                                              0, 0,
     *                                              0, 0,
     *                                              0, 0,
     *                                              0, 0,
     *                                              0, 0,
     *                                              0, 0,
     *                                              0, 0
     *                                            /
      data ((ielmedge1(i,j,5),i=1,2),j=1,maxnee2) / 1, 2,
     *                                              1, 3,
     *                                              1, 4,
     *                                              2, 3,
     *                                              2, 4,
     *                                              3, 4,
     *                                              0, 0,
     *                                              0, 0,
     *                                              0, 0,
     *                                              0, 0,
     *                                              0, 0,
     *                                              0, 0
     *                                            /
      data ((ielmedge1(i,j,6),i=1,2),j=1,maxnee2) / 1, 2,
     *                                              1, 4,
     *                                              1, 5,
     *                                              2, 3,
     *                                              2, 5,
     *                                              3, 4,
     *                                              3, 5,
     *                                              4, 5,
     *                                              0, 0,
     *                                              0, 0,
     *                                              0, 0,
     *                                              0, 0
     *                                            /
      data ((ielmedge1(i,j,7),i=1,2),j=1,maxnee2) / 1, 2,
     *                                              1, 3,
     *                                              1, 4,
     *                                              2, 3,
     *                                              2, 5,
     *                                              3, 6,
     *                                              4, 5,
     *                                              4, 6,
     *                                              5, 6,
     *                                              0, 0,
     *                                              0, 0,
     *                                              0, 0
     *                                            /
      data ((ielmedge1(i,j,8),i=1,2),j=1,maxnee2) / 1, 2,
     *                                              1, 4,
     *                                              1, 5,
     *                                              2, 3,
     *                                              2, 6,
     *                                              3, 4,
     *                                              3, 7,
     *                                              4, 8,
     *                                              5, 6,
     *                                              5, 8,
     *                                              6, 7,
     *                                              7, 8
     *                                            /
      data ((ielmedge1(i,j,9),i=1,2),j=1,maxnee2) / 0, 0,
     *                                              0, 0,
     *                                              0, 0,
     *                                              0, 0,
     *                                              0, 0,
     *                                              0, 0,
     *                                              0, 0,
     *                                              0, 0,
     *                                              0, 0,
     *                                              0, 0,
     *                                              0, 0,
     *                                              0, 0
     *                                            /
      data ((ielmedge1(i,j,10),i=1,2),j=1,maxnee2) / 0, 0,
     *                                               0, 0,
     *                                               0, 0,
     *                                               0, 0,
     *                                               0, 0,
     *                                               0, 0,
     *                                               0, 0,
     *                                               0, 0,
     *                                               0, 0,
     *                                               0, 0,
     *                                               0, 0,
     *                                               0, 0
     *                                             /
C
C
C     *****************************************************************
C
C  Define the list of local faces associated with each edge.
C
C  ielmedge2(1:2,1:nelmnee(itettyp(iel)),1:nelmtypes)
C
C  jface=ielmedge2(i,j,ielmtyp)
C  jface is the i-th face touching the current edge j
C  for the current element type ielmtyp
C
C  order is so that ielmedge2 1->2 consistently ordered
C  with ielmedge1 1->2.
C
C [for tri,qud: it is the i-th face iface
C  (using the face label for the face=edge topological object)
C  around the current node j
C  (the node being the effective "edge" for the 2d object),
C  and is ordered consistently with order of element)
C
      data ((ielmedge2(i,j, 1),i=1,2),j=1,maxnee2)  !pnt
     *        / 0, 0,    0, 0,   0, 0,   0, 0,   0, 0,   0, 0,
     *          0, 0,    0, 0,   0, 0,   0, 0,   0, 0,   0, 0 /
      data ((ielmedge2(i,j, 2),i=1,2),j=1,maxnee2)  !lin
     *        / 0, 0,    0, 0,   0, 0,   0, 0,   0, 0,   0, 0,
     *          0, 0,    0, 0,   0, 0,   0, 0,   0, 0,   0, 0 /
      data ((ielmedge2(i,j, 3),i=1,2),j=1,maxnee2)  !tri
     *        / 3, 2,    1, 3,   2, 1,   0, 0,   0, 0,   0, 0,
     *          0, 0,    0, 0,   0, 0,   0, 0,   0, 0,   0, 0 /
      data ((ielmedge2(i,j, 4),i=1,2),j=1,maxnee2)  !qud
     *        / 1, 4,    2, 1,   3, 2,   4, 3,   0, 0,   0, 0,
     *          0, 0,    0, 0,   0, 0,   0, 0,   0, 0,   0, 0 /
      data ((ielmedge2(i,j, 5),i=1,2),j=1,maxnee2)  !tet
     *        / 4, 3,    2, 4,   3, 2,   4, 1,   1, 3,   2, 1,
     *          0, 0,    0, 0,   0, 0,   0, 0,   0, 0,   0, 0 /
      data ((ielmedge2(i,j, 6),i=1,2),j=1,maxnee2)  !pyr
     *        / 1, 2,    5, 1,   2, 5,   1, 3,   3, 2,   1, 4,
     *          4, 3,    5, 4,   0, 0,   0, 0,   0, 0,   0, 0 /
      data ((ielmedge2(i,j, 7),i=1,2),j=1,maxnee2)  !pri
     *        / 1, 3,    5, 1,   3, 5,   1, 4,   4, 3,   5, 4,
     *          3, 2,    2, 5,   4, 2,   0, 0,   0, 0,   0, 0 /
      data ((ielmedge2(i,j, 8),i=1,2),j=1,maxnee2)  !hex
     *        / 1, 3,    6, 1,   3, 6,   1, 4,   4, 3,   1, 5,
     *          5, 4,    6, 5,   3, 2,   2, 6,   4, 2,   5, 2 /
      data ((ielmedge2(i,j, 9),i=1,2),j=1,maxnee2)  !hyb
     *        / 0, 0,    0, 0,   0, 0,   0, 0,   0, 0,   0, 0,
     *          0, 0,    0, 0,   0, 0,   0, 0,   0, 0,   0, 0 /
      data ((ielmedge2(i,j,10),i=1,2),j=1,maxnee2)  !ply
     *        / 0, 0,    0, 0,   0, 0,   0, 0,   0, 0,   0, 0,
     *          0, 0,    0, 0,   0, 0,   0, 0,   0, 0,   0, 0 /

C
C     *****************************************************************
C
C Define the local face to face element type relation
C
C ielmface3(1:nelmnef(itettyp(iel)),1:nelmtypes)
C
C jelmtyp=ielmface3(i,ielmtyp)
C jelmtyp if the element type for the i-th face of the current element ielmtyp
C
C same as ielmface0 for all current element types, but keep in
C case this changes in the future (eg, using polygon face type "ply")
C
      data ielmface3 / 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
     *                 1, 1, 0, 0, 0, 0, 0, 0, 0, 0,
     *                 2, 2, 2, 0, 0, 0, 0, 0, 0, 0,
     *                 2, 2, 2, 2, 0, 0, 0, 0, 0, 0,
     *                 3, 3, 3, 3, 0, 0, 0, 0, 0, 0,
     *                 4, 3, 3, 3, 3, 0, 0, 0, 0, 0,
     *                 3, 3, 4, 4, 4, 0, 0, 0, 0, 0,
     *                 4, 4, 4, 4, 4, 4, 0, 0, 0, 0,
     *                 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
     *                 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
     *               /
C
C
C
C     *****************************************************************
C
C Define the local face to neighbor local face relation
C
C ielmface4(1:ielmface0(j,itettyp(iel)),1:nelmnef(itettyp(iel)),1:nelmtypes)
C
C jface=ielmface4(i,j,ielmtyp)
C jface is the i-th face across the i-th edge ielmface2(i,j,ielmtyp)
C from the current face j
C
C [for tri,qud: face jface (face=edge topological object using face label)
C   across i-th local node inode=ielmface1(i,j,ielmtyp)]
C
      data ((ielmface4(i,j, 1),i=1,maxnee1),j=1,maxnef)  !pnt
     *        / 0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0    /
      data ((ielmface4(i,j, 2),i=1,maxnee1),j=1,maxnef)  !lin
     *        / 0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0    /
      data ((ielmface4(i,j, 3),i=1,maxnee1),j=1,maxnef)  !tri
     *        / 3, 2, 0, 0,   1, 3, 0, 0,   2, 1, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0    /
      data ((ielmface4(i,j, 4),i=1,maxnee1),j=1,maxnef)  !qud
     *        / 4, 2, 0, 0,   1, 3, 0, 0,   2, 4, 0, 0,
     *          3, 1, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0    /
      data ((ielmface4(i,j, 5),i=1,maxnee1),j=1,maxnef)  !tet
     *        / 2, 3, 4, 0,   1, 4, 3, 0,   1, 2, 4, 0,
     *          1, 3, 2, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0    /
      data ((ielmface4(i,j, 6),i=1,maxnee1),j=1,maxnef)  !pyr
     *        / 5, 4, 3, 2,   1, 3, 5, 0,   1, 4, 2, 0,
     *          1, 5, 3, 0,   1, 2, 4, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0    /
      data ((ielmface4(i,j, 7),i=1,maxnee1),j=1,maxnef)  !pri
     *        / 5, 4, 3, 0,   3, 4, 5, 0,   1, 4, 2, 5,
     *          1, 5, 2, 3,   3, 2, 4, 1,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0    /
      data ((ielmface4(i,j, 8),i=1,maxnee1),j=1,maxnef)  !hex
     *        / 6, 5, 4, 3,   3, 4, 5, 6,   1, 4, 2, 6,
     *          1, 5, 2, 3,   1, 6, 2, 4,   3, 2, 5, 1,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0    /
      data ((ielmface4(i,j, 9),i=1,maxnee1),j=1,maxnef)  !hyb
     *        / 0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0    /
      data ((ielmface4(i,j,10),i=1,maxnee1),j=1,maxnef)  !ply
     *        / 0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0    /

C
C     *****************************************************************
C
C  Define the number of ("opposite nodes",edges,faces) associated  w each node
C
C  ielmnode0(1:nelmnen(itettyp(iel)),1:nelmtypes)
C
C  analogous to ielmface0, this is the max values of the
C  "counter" for the ielmnodeX
C
C  for "opposite node" definition: see ielmnode1
C
      data ielmnode0
     *  / 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
     *    1, 1, 0, 0, 0, 0, 0, 0, 0, 0,
     *    2, 2, 2, 0, 0, 0, 0, 0, 0, 0,
     *    2, 2, 2, 2, 0, 0, 0, 0, 0, 0,
     *    3, 3, 3, 3, 0, 0, 0, 0, 0, 0,
     *    3, 3, 3, 3, 4, 0, 0, 0, 0, 0,
     *    3, 3, 3, 3, 3, 3, 0, 0, 0, 0,
     *    3, 3, 3, 3, 3, 3, 3, 3, 0, 0,
     *    0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
     *    0, 0, 0, 0, 0, 0, 0, 0, 0, 0 /
C
C     *****************************************************************
C
C Define the local node to "opposite" local node relation
C
C ielmnode1(1:ielmnode0(j,itettyp(iel)),1:nelmnen(itettyp(iel)),1:nelmtypes)
C
C jnode=ielmnode1(i,j,ielmtyp)
C jnode is node at other end of the i-th edge ielmnode2(i,j,ielmtyp)
C for the current node j of the current element ielmtyp
C
C order is positive interior angle
C
C "opposite node" means node at opposite end of the adjacent edge of the
C ielmnode2 relation
C
C [for tri,qud: uses edge label for face=edge topological object]
C [for lin: this gives the node on the other side of the element]
C
      data ((ielmnode1(i,j, 1),i=1,maxnee1),j=1,maxnen)  !pnt
     *        / 0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0    /
      data ((ielmnode1(i,j, 2),i=1,maxnee1),j=1,maxnen)  !lin
     *        / 2, 0, 0, 0,   1, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0    /
      data ((ielmnode1(i,j, 3),i=1,maxnee1),j=1,maxnen)  !tri
     *        / 2, 3, 0, 0,   3, 1, 0, 0,   1, 2, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0    /
      data ((ielmnode1(i,j, 4),i=1,maxnee1),j=1,maxnen)  !qud
     *        / 2, 4, 0, 0,   3, 1, 0, 0,   4, 2, 0, 0,
     *          1, 3, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0    /
      data ((ielmnode1(i,j, 5),i=1,maxnee1),j=1,maxnen)  !tet
     *        / 2, 3, 4, 0,   1, 4, 3, 0,   1, 2, 4, 0,
     *          1, 3, 2, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0    /
      data ((ielmnode1(i,j, 6),i=1,maxnee1),j=1,maxnen)  !pyr
     *        / 2, 4, 5, 0,   3, 1, 5, 0,   4, 2, 5, 0,
     *          1, 3, 5, 0,   1, 4, 3, 2,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0    /
      data ((ielmnode1(i,j, 7),i=1,maxnee1),j=1,maxnen)  !pri
     *        / 2, 3, 4, 0,   3, 1, 5, 0,   1, 2, 6, 0,
     *          6, 5, 1, 0,   4, 6, 2, 0,   5, 4, 3, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0    /
      data ((ielmnode1(i,j, 8),i=1,maxnee1),j=1,maxnen)  !hex
     *        / 2, 4, 5, 0,   3, 1, 6, 0,   4, 2, 7, 0,
     *          1, 3, 8, 0,   8, 6, 1, 0,   5, 7, 2, 0,
     *          6, 8, 3, 0,   7, 5, 4, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0    /
      data ((ielmnode1(i,j, 9),i=1,maxnee1),j=1,maxnen)  !hyb
     *        / 0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0    /
      data ((ielmnode1(i,j,10),i=1,maxnee1),j=1,maxnen)  !ply
     *        / 0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0    /

C
C     *****************************************************************
C
C Define the local node to adjacent local edges relation
C
C ielmnode2(1:ielmnode0(j,itettyp(iel)),1:nelmnen(itettyp(iel)),1:nelmtypes)
C
C jedge=ielmnode1(i,j,ielmtyp)
C jedge if the i-th edge connected connected to the current node i
C of the current element type ielmtyp
C
C order is positive interior angle (edge order same order as opp node)
C
C [for tri,qud: this uses the edge label for the face=edge topological object]
C [for lin: this uses the edge label which is topologically the "interior"]
C
      data ((ielmnode2(i,j, 1),i=1,maxnee1),j=1,maxnen)  !pnt
     *        / 0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0    /
      data ((ielmnode2(i,j, 2),i=1,maxnee1),j=1,maxnen)  !lin
     *        / 1, 0, 0, 0,   1, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0    /
      data ((ielmnode2(i,j, 3),i=1,maxnee1),j=1,maxnen)  !tri
     *        / 1, 2, 0, 0,   3, 1, 0, 0,   2, 3, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0    /
      data ((ielmnode2(i,j, 4),i=1,maxnee1),j=1,maxnen)  !qud
     *        / 1, 2, 0, 0,   3, 1, 0, 0,   4, 3, 0, 0,
     *          2, 4, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0    /
      data ((ielmnode2(i,j, 5),i=1,maxnee1),j=1,maxnen)  !tet
     *        / 1, 2, 3, 0,   1, 5, 4, 0,   2, 4, 6, 0,
     *          3, 6, 5, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0    /
      data ((ielmnode2(i,j, 6),i=1,maxnee1),j=1,maxnen)  !pyr
     *        / 1, 2, 3, 0,   4, 1, 5, 0,   6, 4, 7, 0,
     *          2, 6, 8, 0,   3, 8, 7, 5,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0    /
      data ((ielmnode2(i,j, 7),i=1,maxnee1),j=1,maxnen)  !pri
     *        / 1, 2, 3, 0,   4, 1, 5, 0,   2, 4, 6, 0,
     *          8, 7, 3, 0,   7, 9, 5, 0,   9, 8, 6, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0    /
      data ((ielmnode2(i,j, 8),i=1,maxnee1),j=1,maxnen)  !hex
     *        / 1, 2, 3, 0,   4, 1, 5, 0,   6, 4, 7, 0,
     *          2, 6, 8, 0,  10, 9, 3, 0,   9,11, 5, 0,
     *         11,12, 7, 0,  12,10, 8, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0    /
      data ((ielmnode2(i,j, 9),i=1,maxnee1),j=1,maxnen)  !hyb
     *        / 0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0    /
      data ((ielmnode2(i,j,10),i=1,maxnee1),j=1,maxnen)  !ply
     *        / 0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0    /

C
C     *****************************************************************
C
C Define the local node to adjacent local faces relation
C
C ielmnode3(1:ielmnode0(j,itettyp(iel)),1:nelmnen(itettyp(iel)),1:nelmtypes)
C
C jface=ielmnode3(i,j,ielmtyp)
C jface is the face between the i-th and (i+1)-th edges
C ielmnode2 (i,j,ielmtyp), ielmnode2(i+1,j,ielmtyp)
C of adjacent to the current node j of the current element typ ielmtyp
C
C order is positive interior angle (face 1 between opp edge/node 1,2 etc)
C
C [for tri,qud: this uses the face label for the face=edge topological object]
C [for lin:  this gives the edge label which is topologically the "interior"]
C
      data ((ielmnode3(i,j, 1),i=1,maxnee1),j=1,maxnen)  !pnt
     *        / 0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0    /
      data ((ielmnode3(i,j, 2),i=1,maxnee1),j=1,maxnen)  !lin
     *        / 1, 0, 0, 0,   1, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0    /
      data ((ielmnode3(i,j, 3),i=1,maxnee1),j=1,maxnen)  !tri
     *        / 3, 2, 0, 0,   1, 3, 0, 0,   2, 1, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0    /
      data ((ielmnode3(i,j, 4),i=1,maxnee1),j=1,maxnen)  !qud
     *        / 1, 4, 0, 0,   2, 1, 0, 0,   3, 2, 0, 0,
     *          4, 3, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0    /
      data ((ielmnode3(i,j, 5),i=1,maxnee1),j=1,maxnen)  !tet
     *        / 4, 2, 3, 0,   3, 1, 4, 0,   4, 1, 2, 0,
     *          2, 1, 3, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0    /
      data ((ielmnode3(i,j, 6),i=1,maxnee1),j=1,maxnen)  !pyr
     *        / 1, 5, 2, 0,   1, 2, 3, 0,   1, 3, 4, 0,
     *          1, 4, 5, 0,   5, 4, 3, 2,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0    /
      data ((ielmnode3(i,j, 7),i=1,maxnee1),j=1,maxnen)  !pri
     *        / 1, 5, 3, 0,   1, 3, 4, 0,   1, 4, 5, 0,
     *          2, 3, 5, 0,   2, 4, 3, 0,   2, 5, 4, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0    /
      data ((ielmnode3(i,j, 8),i=1,maxnee1),j=1,maxnen)  !hex
     *        / 1, 6, 3, 0,   1, 3, 4, 0,   1, 4, 5, 0,
     *          1, 5, 6, 0,   2, 3, 6, 0,   2, 4, 3, 0,
     *          2, 5, 4, 0,   2, 6, 5, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0    /
      data ((ielmnode3(i,j, 9),i=1,maxnee1),j=1,maxnen)  !hyb
     *        / 0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0    /
      data ((ielmnode3(i,j,10),i=1,maxnee1),j=1,maxnen)  !ply
     *        / 0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0,   0, 0, 0, 0,   0, 0, 0, 0,
     *          0, 0, 0, 0    /
C    *******************************************************************

C
C     Add Kent Smith's geometry factor for the GWT algorithm
C
      data igeom_gwt / 0 /
C
C
      data pie/ 3.141592653589793 /

      end
C    *******************************************************************


