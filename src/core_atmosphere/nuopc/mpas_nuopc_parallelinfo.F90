#include "mpas_nuopc_macros.h"

module mpas_nuopc_parallelinfo
  use esmf
  use mpas_derived_types, only: domain_type
  use mpas_derived_types, only: parallel_info
  use mpas_derived_types, only: mpas_exchange_list

  implicit none
  private

  ! wrapper around the MPAS parallel decomposition in a domain block
  type :: parallelinfo_class
    type(parallel_info), pointer :: ptr => null()
    integer :: my_proc_id = -1
    contains
      procedure :: getElemOwners
  end type parallelinfo_class

  interface new_parallelinfo
    module procedure parallelinfo_create
  end interface new_parallelinfo

  public :: parallelinfo_class
  public :: new_parallelinfo

contains

  !-----------------------------------------------------------------------
  ! check association of the parallel info pointer
  subroutine checkPtrAssociation(self, rc)
    ! arguments
    class(parallelinfo_class), intent(in) :: self
    integer, intent(out) :: rc
    ! local variables
    character(*), parameter :: method = "checkPtrAssociation"

    rc = ESMF_SUCCESS

    if (.not. associated(self%ptr)) then
      call ESMF_LogSetError( &
        ESMF_RC_PTR_BAD, &
        msg="parallelinfo pointer is not associated", &
        line=__LINE__, file=__FILE__, method=method, &
        rcToReturn=rc &
      )
      return
    end if
  end subroutine checkPtrAssociation

  !-----------------------------------------------------------------------
  ! Owning MPI rank of every local element (cell), owned and halo.
  function getElemOwners(self, nElem, nOwnElem, rc) result(elemOwner)
    ! arguments
    class(parallelinfo_class), intent(in) :: self
    integer, intent(in) :: nElem
    integer, intent(in) :: nOwnElem
    integer, intent(out) :: rc
    ! result
    integer :: elemOwner(nElem)
    ! local variables
    type(mpas_exchange_list), pointer :: exchList
    integer :: iHalo, i, iElem
    character(len=*), parameter :: method = "getElemOwners"

    elemOwner = -1

    call checkPtrAssociation(self, rc)
    ESMF_ERR_RETURN(rc)

    if (nOwnElem < 0 .or. nOwnElem > nElem) then
      call ESMF_LogSetError( &
        ESMF_RC_ARG_VALUE, &
        msg="nOwnElem must be in [0, nElem]", &
        line=__LINE__, file=__FILE__, method=method, &
        rcToReturn=rc &
      )
      return
    end if

    elemOwner(1:nOwnElem) = self%my_proc_id

    ! nothing more to do when every local element is owned (e.g. one rank)
    if (nOwnElem == nElem) return

    if (.not. associated(self%ptr%cellsToRecv)) then
      call ESMF_LogSetError( &
        ESMF_RC_PTR_BAD, &
        msg="parallelinfo cellsToRecv is not associated", &
        line=__LINE__, file=__FILE__, method=method, &
        rcToReturn=rc &
      )
      return
    end if
    if (.not. associated(self%ptr%cellsToRecv%halos)) then
      call ESMF_LogSetError( &
        ESMF_RC_PTR_BAD, &
        msg="parallelinfo cellsToRecv halos are not associated", &
        line=__LINE__, file=__FILE__, method=method, &
        rcToReturn=rc &
      )
      return
    end if

    do iHalo = 1, size(self%ptr%cellsToRecv%halos)
      exchList => self%ptr%cellsToRecv%halos(iHalo)%exchList
      do while (associated(exchList))
        do i = 1, exchList%nlist
          iElem = exchList%destList(i)
          if (iElem > nOwnElem .and. iElem <= nElem) then
            elemOwner(iElem) = exchList%endPointID
          end if
        end do
        exchList => exchList%next
      end do
    end do

    if (any(elemOwner == -1)) then
      call ESMF_LogSetError( &
        ESMF_RC_NOT_FOUND, &
        msg="Missing owner for one or more halo elements", &
        line=__LINE__, file=__FILE__, method=method, &
        rcToReturn=rc &
      )
      return
    end if
  end function getElemOwners

  !-----------------------------------------------------------------------
  ! ParallelInfo Constructors
  !-----------------------------------------------------------------------

  !-----------------------------------------------------------------------
  ! create parallelinfo
  type(parallelinfo_class) function parallelinfo_create(domain, rc) result(parallelinfo)
    ! arguments
    type(domain_type), intent(in) :: domain
    integer, intent(out) :: rc
    ! local variables
    character(len=*), parameter :: method = "parallelinfo_create"

    rc = ESMF_SUCCESS

    if (.not. associated(domain%blocklist)) then
      call ESMF_LogSetError( &
        ESMF_RC_PTR_BAD, &
        msg="Domain has no blocklist", &
        line=__LINE__, file=__FILE__, method=method, &
        rcToReturn=rc &
      )
      return
    end if
    if (associated(domain%blocklist%next)) then
      call ESMF_LogSetError( &
        ESMF_RC_OBJ_INIT, &
        msg="More than one MPAS block per rank is not supported", &
        line=__LINE__, file=__FILE__, method=method, &
        rcToReturn=rc &
      )
      return
    end if
    parallelinfo%ptr => domain%blocklist%parinfo
    if (.not. associated(parallelinfo%ptr)) then
      call ESMF_LogSetError( &
        ESMF_RC_NOT_FOUND, &
        msg="Failed to find parinfo in domain", &
        line=__LINE__, file=__FILE__, method=method, &
        rcToReturn=rc &
      )
      return
    end if
    parallelinfo%my_proc_id = domain%dminfo%my_proc_id
  end function parallelinfo_create

end module mpas_nuopc_parallelinfo
