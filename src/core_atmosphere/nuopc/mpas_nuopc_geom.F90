#include "mpas_nuopc_macros.h"

module mpas_nuopc_geom
  use esmf
  use mpas_kind_types, only: RKIND
  use mpas_derived_types, only: domain_type
  use mpas_nuopc_struct, only: struct_class, new_struct
  use mpas_nuopc_parallelinfo, only: parallelinfo_class, new_parallelinfo

  implicit none
  private

  integer, parameter :: OCEAN = 0
  integer, parameter :: LAND = 1

  type :: mesh_class
    type(ESMF_DistGrid) :: esmfdistgrid
    type(ESMF_Mesh) :: esmfmesh
    logical :: on_a_sphere
    integer :: nElem = -1
    integer :: nOwnElem = -1
    integer :: nNodes = -1
    integer :: nRevElem = -1
    integer, allocatable :: elemMask(:)
    logical, allocatable :: landMask(:)
    logical, allocatable :: oceanMask(:)
    contains
      procedure :: destroy => mesh_destroy
      procedure :: print_distgrid => distgrid_print
      procedure :: print_mesh => mesh_print
  end type mesh_class

  interface new_mesh
    module procedure mesh_create
  end interface new_mesh

  public :: mesh_class
  public :: new_mesh

contains

  !-----------------------------------------------------------------------
  ! create a surface mask from a given element mask
  pure function mesh_surfaceMask(elemMask, sfcType) result(sfcTypeMask)
    ! arguments
    integer, intent(in) :: elemMask(:)
    integer, intent(in) :: sfcType
    ! return value
    logical, allocatable :: sfcTypeMask(:)

    allocate(sfcTypeMask(size(elemMask)))
    sfcTypeMask = (elemMask == sfcType)
  end function mesh_surfaceMask

  !-----------------------------------------------------------------------
  ! checks connectivity before building element and node lists
  subroutine mesh_checkConnectivity(nOwnElem, maxEdges, nVertices, &
      nEdgesOnCell, verticesOnCell, rc)
    ! arguments
    integer, intent(in) :: nOwnElem
    integer, intent(in) :: maxEdges
    integer, intent(in) :: nVertices
    integer, intent(in) :: nEdgesOnCell(:)
    integer, intent(in) :: verticesOnCell(:,:)
    integer, intent(out) :: rc
    ! local variables
    integer :: iCell
    integer :: nc
    character(*), parameter :: method = "mesh_checkConnectivity"

    rc = ESMF_SUCCESS

    ! check that the number of edges is between 3 and maxEdges
    if (any(nEdgesOnCell(1:nOwnElem) < 3) .or. &
        any(nEdgesOnCell(1:nOwnElem) > maxEdges)) then
      call ESMF_LogSetError( &
        ESMF_RC_OBJ_INIT, &
        msg="nEdgesOnCell outside [3, maxEdges]", &
        line=__LINE__, file=__FILE__, method=method, &
        rcToReturn=rc &
      )
      return
    end if

    ! check that the vertices is between 1 and nVertices
    do iCell = 1, nOwnElem
      nc = nEdgesOnCell(iCell)
      if (any(verticesOnCell(1:nc, iCell) < 1) .or. &
          any(verticesOnCell(1:nc, iCell) > nVertices)) then
        call ESMF_LogSetError( &
          ESMF_RC_OBJ_INIT, &
          msg="verticesOnCell of an owned cell is not a local vertex", &
          line=__LINE__, file=__FILE__, method=method, &
          rcToReturn=rc &
        )
        return
      end if
    end do
  end subroutine mesh_checkConnectivity

  !-----------------------------------------------------------------------
  ! element connectivity and coordinates for an MPAS mesh on the sphere
  subroutine mesh_element_info_sphere(meshStruct, parallelInfo, &
      nNodes, nodeIds, nodeCoords, nodeOwners, &
      elementIds, elementTypes, elementConn, elementCoords, elementArea, &
      coordSys, nRevElem, rc)
    ! arguments
    type(struct_class), intent(in) :: meshStruct
    type(parallelinfo_class), intent(in) :: parallelInfo
    integer, intent(out) :: nNodes
    integer, allocatable, intent(out) :: nodeIds(:)
    integer, allocatable, intent(out) :: nodeOwners(:)
    real(ESMF_KIND_R8), allocatable, intent(out) :: nodeCoords(:)
    integer, allocatable, intent(out) :: elementIds(:)
    integer, allocatable, intent(out) :: elementTypes(:)
    integer, allocatable, intent(out) :: elementConn(:)
    real(ESMF_KIND_R8), allocatable, intent(out) :: elementCoords(:)
    real(ESMF_KIND_R8), allocatable, intent(out) :: elementArea(:)
    type(ESMF_CoordSys_Flag), intent(out) :: coordSys
    integer, intent(out) :: nRevElem
    integer, intent(out) :: rc
    ! local variables
    real(ESMF_KIND_R8), parameter :: REARTH = 6.37122e6_ESMF_KIND_R8
    integer :: nCells, nCellsOwn
    integer :: maxEdges, nVertices, vertexDegree
    integer, dimension(:), pointer :: indexToCellID
    integer, dimension(:), pointer :: indexToVertexID
    integer, dimension(:), pointer :: nEdgesOnCell
    integer, dimension(:,:), pointer :: verticesOnCell
    integer, dimension(:,:), pointer :: cellsOnVertex
    real(RKIND), dimension(:), pointer :: areaCell
    real(RKIND) :: sphere_radius
    real(RKIND), pointer :: cellLon(:)
    real(RKIND), pointer :: cellLat(:)
    real(RKIND), pointer :: vertLon(:)
    real(RKIND), pointer :: vertLat(:)
    integer, allocatable :: nodeMap(:)
    integer, allocatable :: nodeVert(:)
    integer, allocatable :: nodeIdx(:)
    real(ESMF_KIND_R8) :: winding, radius, rad2deg
    integer :: iCell, iNode, k, v, nc, pos
    character(*), parameter :: method = "mesh_element_info_sphere"

    rc = ESMF_SUCCESS

    coordSys = ESMF_COORDSYS_SPH_DEG

    call meshStruct%getDimCopy('nCells', nCells, rc=rc)
    ESMF_ERR_RETURN(rc)
    call meshStruct%getDimCopy('nCellsSolve', nCellsOwn, rc=rc)
    ESMF_ERR_RETURN(rc)
    call meshStruct%getDimCopy('maxEdges', maxEdges, rc=rc)
    ESMF_ERR_RETURN(rc)
    call meshStruct%getDimCopy('nVertices', nVertices, rc=rc)
    ESMF_ERR_RETURN(rc)
    call meshStruct%getDimCopy('vertexDegree', vertexDegree, rc=rc)
    ESMF_ERR_RETURN(rc)
    call meshStruct%getArrayPtr('indexToCellID', indexToCellID, rc=rc)
    ESMF_ERR_RETURN(rc)
    call meshStruct%getArrayPtr('indexToVertexID', indexToVertexID, rc=rc)
    ESMF_ERR_RETURN(rc)
    call meshStruct%getArrayPtr('nEdgesOnCell', nEdgesOnCell, rc=rc)
    ESMF_ERR_RETURN(rc)
    call meshStruct%getArrayPtr('verticesOnCell', verticesOnCell, rc=rc)
    ESMF_ERR_RETURN(rc)
    call meshStruct%getArrayPtr('cellsOnVertex', cellsOnVertex, rc=rc)
    ESMF_ERR_RETURN(rc)
    call meshStruct%getArrayPtr('areaCell', areaCell, rc=rc)
    ESMF_ERR_RETURN(rc)
    call meshStruct%getArrayPtr('lonCell', cellLon, rc=rc)
    ESMF_ERR_RETURN(rc)
    call meshStruct%getArrayPtr('latCell', cellLat, rc=rc)
    ESMF_ERR_RETURN(rc)
    call meshStruct%getArrayPtr('lonVertex', vertLon, rc=rc)
    ESMF_ERR_RETURN(rc)
    call meshStruct%getArrayPtr('latVertex', vertLat, rc=rc)
    ESMF_ERR_RETURN(rc)
    call meshStruct%getConfigCopy('sphere_radius', sphere_radius, rc=rc)
    ESMF_ERR_RETURN(rc)

    call mesh_checkConnectivity(nCellsOwn, maxEdges, nVertices, &
      nEdgesOnCell, verticesOnCell, rc=rc)
    ESMF_ERR_RETURN(rc)

    ! Assign local nodes: one per vertex used by an owned cell.
    allocate(nodeMap(nVertices))
    allocate(nodeVert(nCellsOwn*maxEdges))
    allocate(elementTypes(nCellsOwn))
    allocate(elementConn(sum(nEdgesOnCell(1:nCellsOwn))))
    allocate(nodeIdx(maxEdges))
    nodeMap = 0
    nNodes = 0
    nRevElem = 0
    pos = 0

    do iCell = 1, nCellsOwn
      nc = nEdgesOnCell(iCell)
      elementTypes(iCell) = nc

      do k = 1, nc
        v = verticesOnCell(k, iCell)
        if (nodeMap(v) == 0) then
          nNodes = nNodes + 1
          nodeMap(v) = nNodes
          nodeVert(nNodes) = v
        end if
        nodeIdx(k) = nodeMap(v)
      end do

      ! ESMF wants element corners counter-clockwise (seen from outside the
      ! sphere). Flip whenever the winding comes out negative rather than
      ! assuming MPAS's convention.
      winding = sphere_winding( &
        real(vertLon(verticesOnCell(1:nc, iCell)), ESMF_KIND_R8), &
        real(vertLat(verticesOnCell(1:nc, iCell)), ESMF_KIND_R8), &
        real(cellLon(iCell), ESMF_KIND_R8), &
        real(cellLat(iCell), ESMF_KIND_R8))
      if (winding < 0.0_ESMF_KIND_R8) then
        do k = 1, nc
          elementConn(pos + k) = nodeIdx(nc + 1 - k)
        end do
        nRevElem = nRevElem + 1
      else
        elementConn(pos+1:pos+nc) = nodeIdx(1:nc)
      end if
      pos = pos + nc
    end do

    ! Node IDs are the MPAS global vertex IDs.
    rad2deg = 180.0_ESMF_KIND_R8 / acos(-1.0_ESMF_KIND_R8)
    allocate(nodeIds(nNodes), nodeCoords(2*nNodes))
    do iNode = 1, nNodes
      v = nodeVert(iNode)
      nodeIds(iNode) = indexToVertexID(v)
      nodeCoords(2*iNode-1) = modulo(vertLon(v)*rad2deg, 360.0_ESMF_KIND_R8)
      nodeCoords(2*iNode)   = vertLat(v)*rad2deg
    end do
    nodeOwners = node_owners(nodeVert(1:nNodes), rc=rc)
    ESMF_ERR_RETURN(rc)

    allocate(elementIds(nCellsOwn))
    elementIds = indexToCellID(1:nCellsOwn)
    allocate(elementCoords(2*nCellsOwn), elementArea(nCellsOwn))
    radius = real(sphere_radius, ESMF_KIND_R8)
    if (radius <= 0.0_ESMF_KIND_R8) radius = REARTH
    do iCell = 1, nCellsOwn
      elementCoords(2*iCell-1) = modulo(cellLon(iCell)*rad2deg, 360.0_ESMF_KIND_R8)
      elementCoords(2*iCell)   = cellLat(iCell)*rad2deg
    end do
    elementArea = real(areaCell(1:nCellsOwn), ESMF_KIND_R8) / (radius*radius)

    contains

    function node_owners(verts, rc) result(owners)
      !> Owner of each node (at vertex verts(i)): the owner of the cell with
      !> the lowest global ID among the cells around the vertex. Those cells
      !> are all owned or in halo layer 1, so every PET that holds the node
      !> picks the same owner, and the owner always has the node in one of
      !> its own elements, as ESMF requires.
      integer, intent(in) :: verts(:)
      integer, intent(out) :: rc
      integer :: owners(size(verts))
      integer, allocatable :: elemOwner(:)
      integer :: i, j, c, vv, best
      character(len=32) :: vid

      rc = ESMF_SUCCESS

      elemOwner = parallelInfo%getElemOwners(nCells, nCellsOwn, rc=rc)
      ESMF_ERR_RETURN(rc)

      do i = 1, size(verts)
        vv = verts(i)
        owners(i) = -1
        best = huge(0)
        do j = 1, vertexDegree
          c = cellsOnVertex(j, vv)
          if (c < 1 .or. c > nCells) cycle
          if (indexToCellID(c) < best) then
            best = indexToCellID(c)
            owners(i) = elemOwner(c)
          end if
        end do
        if (owners(i) < 0) then
          write(vid, '(I0)') indexToVertexID(vv)
          call ESMF_LogSetError( &
            ESMF_RC_OBJ_INIT, &
            msg="No owner found for vertex "//trim(vid), &
            line=__LINE__, file=__FILE__, method=method, &
            rcToReturn=rc &
          )
          return
        end if
      end do
    end function node_owners

    pure function sphere_winding(plon, plat, clon, clat) result(w)
      !> sum of (p_k x p_k+1) . c over the corners of a spherical polygon around
      !> centre c (all lon/lat in radians); positive when the corners run
      !> counter-clockwise seen from outside the sphere
      real(ESMF_KIND_R8), intent(in) :: plon(:), plat(:), clon, clat
      real(ESMF_KIND_R8) :: w
      real(ESMF_KIND_R8) :: c(3), p(3), q(3)
      integer :: kk, nk
      nk = size(plon)
      c = unit_vector(clon, clat)
      w = 0.0_ESMF_KIND_R8
      do kk = 1, nk
        p = unit_vector(plon(kk), plat(kk))
        q = unit_vector(plon(mod(kk, nk) + 1), plat(mod(kk, nk) + 1))
        w = w + c(1)*(p(2)*q(3) - p(3)*q(2)) &
              + c(2)*(p(3)*q(1) - p(1)*q(3)) &
              + c(3)*(p(1)*q(2) - p(2)*q(1))
      end do
    end function sphere_winding

    pure function unit_vector(lon, lat) result(u)
      real(ESMF_KIND_R8), intent(in) :: lon, lat
      real(ESMF_KIND_R8) :: u(3)
      u = (/ cos(lat)*cos(lon), cos(lat)*sin(lon), sin(lat) /)
    end function unit_vector

  end subroutine mesh_element_info_sphere

  !-----------------------------------------------------------------------
  ! create distributed grid for the mesh
  function mesh_distGridCreate(meshStruct, nOwnElem, rc) result(distGrid)
    ! arguments
    type(struct_class), intent(in) :: meshStruct
    integer, intent(in) :: nOwnElem
    integer, intent(out) :: rc
    ! return value
    type(ESMF_DistGrid) :: distGrid
    ! local variables
    integer, allocatable :: seqIndex(:)
    character(*), parameter :: method = "mesh_distGridCreate"

    rc = ESMF_SUCCESS

    call meshStruct%getArrayCopy('indexToCellID', seqIndex, nCopy=nOwnElem, rc=rc)
    ESMF_ERR_RETURN(rc)
    distGrid = ESMF_DistGridCreate(arbSeqIndexList=seqIndex, rc=rc)
    ESMF_ERR_RETURN(rc)
  end function mesh_distGridCreate

  !-----------------------------------------------------------------------
  ! print distributed grid information
  subroutine distgrid_print(self, writePet, rc)
    ! arguments
    class(mesh_class), intent(in) :: self
    integer, intent(in) :: writePet
    integer, intent(out) :: rc
    ! local variables
    logical :: doWrite
    integer :: de_i
    type(ESMF_VM) :: vm
    integer :: localPet
    integer :: deCount
    integer(ESMF_KIND_I8), allocatable :: elementCountPDeI8(:)
    character(*), parameter :: fmt_hdr = "(A10,1(1X,A10))"
    character(*), parameter :: fmt_inf = "(I10,1(1X,I10))"
    character(len=*), parameter :: method = "distgrid_print"

    call ESMF_VMGetCurrent(vm=vm, rc=rc)
    ESMF_ERR_RETURN(rc)
    call ESMF_VMGet(vm, localPet=localPet, rc=rc)
    ESMF_ERR_RETURN(rc)
    doWrite = (localPet == writePet)

    if (doWrite) then
      call ESMF_DistGridGet(distgrid=self%esmfdistgrid, deCount=deCount, rc=rc)
      ESMF_ERR_RETURN(rc)
      allocate(elementCountPDeI8(deCount))
      call ESMF_DistGridGet(distgrid=self%esmfdistgrid, &
        elementCountPDeI8=elementCountPDeI8, rc=rc)
      ESMF_ERR_RETURN(rc)

      write(*, "(A)") "### DistGrid Information"
      write(*, fmt_hdr) "DE", "ElemCount"
      do de_i = 1, deCount
        write(*, fmt_inf) &
          de_i, &
          elementCountPDeI8(de_i)
      end do
      deallocate(elementCountPDeI8)
    end if

  end subroutine distgrid_print

  !-----------------------------------------------------------------------
  ! print mesh information
  subroutine mesh_print(self, writePet, rc)
    class(mesh_class), intent(in) :: self
    integer, intent(in) :: writePet
    integer, intent(out) :: rc
    ! local variables
    integer :: pet_i
    logical :: doWrite
    type(ESMF_VM) :: vm
    integer :: localPet
    integer :: petCount
    integer :: localOwnNde(1)
    integer :: localOwnElm(1)
    integer :: localLndCnt(1)
    integer :: localOcnCnt(1)
    integer :: localRevCnt(1)
    integer, allocatable :: allOwnNde(:)
    integer, allocatable :: allOwnElm(:)
    integer, allocatable :: allLndCnt(:)
    integer, allocatable :: allOcnCnt(:)
    integer, allocatable :: allRevCnt(:)
    character(*), parameter :: fmt_hdr = "(A10,1(1X,A10),5(1X,A10))"
    character(*), parameter :: fmt_inf = "(I10,1(1X,L10),5(1X,I10))"
    character(*), parameter :: fmt_ttl = "(A10,1(1X,L10),5(1X,I10))"
    character(len=*), parameter :: method = "mesh_print"

    rc = ESMF_SUCCESS

    call ESMF_VMGetCurrent(vm=vm, rc=rc)
    ESMF_ERR_RETURN(rc)
    call ESMF_VMGet(vm, localPet=localPet, petCount=petCount, rc=rc)
    ESMF_ERR_RETURN(rc)
    doWrite = (localPet == writePet)

    ! get local mesh information
    call ESMF_MeshGet(self%esmfmesh, &
      numOwnedNodes=localOwnNde(1), rc=rc)
    ESMF_ERR_RETURN(rc)
    localOwnElm(1) = self%nOwnElem
    if (allocated(self%landMask)) then
      localLndCnt = count(self%landMask)
    else
      localLndCnt = 0
    end if
    if (allocated(self%oceanMask)) then
      localOcnCnt = count(self%oceanMask)
    else
      localOcnCnt = 0
    end if
    localRevCnt(1) = max(self%nRevElem, 0)

    if (doWrite) then
      allocate(allOwnNde(0:petCount-1))
      allocate(allOwnElm(0:petCount-1))
      allocate(allLndCnt(0:petCount-1))
      allocate(allOcnCnt(0:petCount-1))
      allocate(allRevCnt(0:petCount-1))
    else
      allocate(allOwnNde(0))
      allocate(allOwnElm(0))
      allocate(allLndCnt(0))
      allocate(allOcnCnt(0))
      allocate(allRevCnt(0))
    end if

    ! gather mesh information from all PETs to the write PET
    call ESMF_VMGather(vm, sendData=localOwnNde, recvData=allOwnNde, &
      count=1, rootPet=writePet, rc=rc)
    ESMF_ERR_RETURN(rc)
    call ESMF_VMGather(vm, sendData=localOwnElm, recvData=allOwnElm, &
      count=1, rootPet=writePet, rc=rc)
    ESMF_ERR_RETURN(rc)
    call ESMF_VMGather(vm, sendData=localLndCnt, recvData=allLndCnt, &
      count=1, rootPet=writePet, rc=rc)
    ESMF_ERR_RETURN(rc)
    call ESMF_VMGather(vm, sendData=localOcnCnt, recvData=allOcnCnt, &
      count=1, rootPet=writePet, rc=rc)
    ESMF_ERR_RETURN(rc)
    call ESMF_VMGather(vm, sendData=localRevCnt, recvData=allRevCnt, &
      count=1, rootPet=writePet, rc=rc)
    ESMF_ERR_RETURN(rc)

    if (doWrite) then
      write(*, "(A)") "### Mesh Information"
      write(*, fmt_hdr) "PET", "onSphere", "ownedNodes", "ownedElems", &
        "landCells", "oceanCells", "revElems"
      do pet_i = 0, petCount-1
        write(*, fmt_inf) &
          pet_i, &
          self%on_a_sphere, &
          allOwnNde(pet_i), &
          allOwnElm(pet_i), &
          allLndCnt(pet_i), &
          allOcnCnt(pet_i), &
          allRevCnt(pet_i)
      end do
      write(*, fmt_ttl) &
        "TOTAL", &
        self%on_a_sphere, &
        sum(allOwnNde), &
        sum(allOwnElm), &
        sum(allLndCnt), &
        sum(allOcnCnt), &
        sum(allRevCnt)
    end if
  end subroutine mesh_print

  !-----------------------------------------------------------------------
  ! destroy mesh and associated resources
  subroutine mesh_destroy(self, rc)
    class(mesh_class), intent(inout) :: self
    integer, intent(out) :: rc
    ! local variables
    logical :: distGridCheck
    logical :: meshCheck

    rc = ESMF_SUCCESS

    meshCheck = ESMF_MeshIsCreated(self%esmfmesh, rc=rc)
    ESMF_ERR_RETURN(rc)
    if (meshCheck) then
      call ESMF_MeshDestroy(self%esmfmesh, rc=rc)
      ESMF_ERR_RETURN(rc)
    end if

    distGridCheck = ESMF_DistGridIsCreated(self%esmfdistgrid, rc=rc)
    ESMF_ERR_RETURN(rc)
    if (distGridCheck) then
      call ESMF_DistGridDestroy(self%esmfdistgrid, rc=rc)
      ESMF_ERR_RETURN(rc)
    end if

    self%nElem = -1
    self%nOwnElem = -1
    self%nNodes = -1
    self%nRevElem = -1

    if (allocated(self%elemMask)) deallocate(self%elemMask)
    if (allocated(self%landMask)) deallocate(self%landMask)
    if (allocated(self%oceanMask)) deallocate(self%oceanMask)

  end subroutine mesh_destroy

  !-----------------------------------------------------------------------
  ! Mesh Constructors
  !-----------------------------------------------------------------------

  !-----------------------------------------------------------------------
  ! Create an ESMF mesh from the MPAS mesh pool
  type(mesh_class) function mesh_create(domain, rc) result(mesh)
    type(domain_type), intent(in) :: domain
    integer, intent(out) :: rc
    ! local variables
    type(parallelinfo_class) :: parallelInfo
    type(struct_class) :: meshStruct
    type(struct_class) :: sfcStruct
    integer, allocatable :: nodeIds(:)
    integer, allocatable :: nodeOwners(:)
    real(ESMF_KIND_R8), allocatable :: nodeCoords(:)
    integer, allocatable :: elementIds(:)
    integer, allocatable :: elementTypes(:)
    integer, allocatable :: elementConn(:)
    real(ESMF_KIND_R8), allocatable :: elementCoords(:)
    real(ESMF_KIND_R8), allocatable :: elementArea(:)
    type(ESMF_CoordSys_Flag) :: coordSys
    character(*), parameter :: method = "mesh_create"

    rc = ESMF_SUCCESS

    parallelInfo = new_parallelinfo(domain, rc=rc)
    ESMF_ERR_RETURN(rc)
    meshStruct = new_struct(domain, 'mesh', rc=rc)
    ESMF_ERR_RETURN(rc)
    sfcStruct = new_struct(domain, 'sfc_input', rc=rc)
    ESMF_ERR_RETURN(rc)

    call meshStruct%getConfigCopy('on_a_sphere', mesh%on_a_sphere, rc=rc)
    ESMF_ERR_RETURN(rc)
    call meshStruct%getDimCopy('nCells', mesh%nElem, rc=rc)
    ESMF_ERR_RETURN(rc)
    call meshStruct%getDimCopy('nCellsSolve', mesh%nOwnElem, rc=rc)
    ESMF_ERR_RETURN(rc)
    call sfcStruct%getArrayCopy('landmask', mesh%elemMask, nCopy=mesh%nOwnElem, rc=rc)
    ESMF_ERR_RETURN(rc)
    mesh%landMask = mesh_surfaceMask(mesh%elemMask, LAND)
    mesh%oceanMask = mesh_surfaceMask(mesh%elemMask, OCEAN)
    mesh%esmfdistgrid = mesh_distGridCreate(meshStruct, mesh%nOwnElem, rc=rc)
    ESMF_ERR_RETURN(rc)

    if (mesh%on_a_sphere) then
      call mesh_element_info_sphere(meshStruct=meshStruct, &
        parallelInfo=parallelInfo, &
        nNodes=mesh%nNodes, nodeIds=nodeIds, &
        nodeCoords=nodeCoords, nodeOwners=nodeOwners, &
        elementIds=elementIds, elementTypes=elementTypes, &
        elementConn=elementConn, elementCoords=elementCoords, &
        elementArea=elementArea, coordSys=coordSys, &
        nRevElem=mesh%nRevElem, rc=rc)
      ESMF_ERR_RETURN(rc)
    else
      call ESMF_LogSetError( &
        ESMF_RC_NOT_IMPL, &
        msg="Mesh not on a sphere has not been implemented", &
        line=__LINE__, file=__FILE__, method=method, &
        rcToReturn=rc &
      )
      return
    end if

    mesh%esmfmesh = ESMF_MeshCreate(parametricDim=2, spatialDim=2, &
      nodeIds=nodeIds, nodeCoords=nodeCoords, nodeOwners=nodeOwners, &
      elementIds=elementIds, elementTypes=elementTypes, &
      elementConn=elementConn, elementMask=mesh%elemMask, &
      elementArea=elementArea, elementCoords=elementCoords, &
      elementDistgrid=mesh%esmfdistgrid, coordSys=coordSys, rc=rc)
    ESMF_ERR_RETURN(rc)

  end function mesh_create

end module mpas_nuopc_geom
