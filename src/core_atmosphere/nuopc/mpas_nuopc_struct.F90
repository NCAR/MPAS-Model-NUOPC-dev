#include "mpas_nuopc_macros.h"

module mpas_nuopc_struct
  use esmf
  use mpas_kind_types, only: RKIND
  use mpas_kind_types, only: StrKIND
  use mpas_derived_types, only: domain_type
  use mpas_derived_types, only: mpas_pool_type
  use mpas_pool_routines, only: mpas_pool_get_subpool
  use mpas_pool_routines, only: mpas_pool_get_config
  use mpas_pool_routines, only: mpas_pool_get_dimension
  use mpas_pool_routines, only: mpas_pool_get_array

  implicit none
  private

  ! wrapper around the MPAS pool for a specified struct
  type :: struct_class
    character(:), allocatable :: name
    type(mpas_pool_type), pointer :: ptr => null()
    contains
      procedure :: getName
      procedure, private :: getConfigCopy_character
      procedure, private :: getConfigCopy_logical
      procedure, private :: getConfigCopy_integer
      procedure, private :: getConfigCopy_real
      generic, public :: getConfigCopy => getConfigCopy_character, &
        getConfigCopy_logical, &
        getConfigCopy_integer, &
        getConfigCopy_real
      procedure, private :: getDimCopy_integer
      generic, public :: getDimCopy => getDimCopy_integer
      procedure, private :: getArrayPtr_integer1D
      procedure, private :: getArrayPtr_integer2D
      procedure, private :: getArrayPtr_real1D
      procedure, private :: getArrayPtr_real2D
      generic, public :: getArrayPtr => getArrayPtr_integer1D, &
        getArrayPtr_integer2D, &
        getArrayPtr_real1D, &
        getArrayPtr_real2D
      procedure, private :: getArrayCopy_integer1D
      procedure, private :: getArrayCopy_real1D
      generic, public :: getArrayCopy => getArrayCopy_integer1D, &
        getArrayCopy_real1D
  end type struct_class

  interface new_struct
    module procedure struct_create
  end interface new_struct

  public :: struct_class
  public :: new_struct

contains

  !-----------------------------------------------------------------------
  ! check association of the pool
  subroutine checkPtrAssociation(self, rc)
    ! arguments
    class(struct_class), intent(in) :: self
    integer, intent(out) :: rc
    ! local variables
    character(*), parameter :: method = "checkPtrAssociation"

    if (.not. associated(self%ptr)) then
      call ESMF_LogSetError( &
        ESMF_RC_PTR_BAD, &
        msg="Pointer is not associated for struct "//self%getName(), &
        line=__LINE__, file=__FILE__, method=method, &
        rcToReturn=rc &
      )
    else
      rc = ESMF_SUCCESS
    end if
  end subroutine checkPtrAssociation

  !-----------------------------------------------------------------------
  ! get name of the struct
  pure function getName(self) result(s)
    ! arguments
    class(struct_class), intent(in) :: self
    character(:), allocatable :: s
    if (allocated(self%name)) then
      s = self%name
    else
      s = "<unnamed>"
    end if
  end function getName

  !-----------------------------------------------------------------------
  ! get configuration value from struct (character)
  subroutine getConfigCopy_character(self, name, cfgValue, rc)
    ! arguments
    class(struct_class), intent(in) :: self
    character(*), intent(in) :: name
    character(:), allocatable, intent(out) :: cfgValue
    integer, intent(out) :: rc
    ! local variables
    character(len=StrKIND), pointer :: cfgPtr
    character(*), parameter :: method = "getConfigCopy_character"

    call checkPtrAssociation(self, rc=rc)
    ESMF_ERR_RETURN(rc)

    nullify(cfgPtr)
    call mpas_pool_get_config(self%ptr, name, cfgPtr)
    if (.not. associated(cfgPtr)) then
      call ESMF_LogSetError( &
        ESMF_RC_NOT_FOUND, &
        msg="Failed to find config "//name//" in struct "//self%getName(), &
        line=__LINE__, file=__FILE__, method=method, &
        rcToReturn=rc &
      )
      return
    end if
    cfgValue = trim(cfgPtr)
  end subroutine getConfigCopy_character

  !-----------------------------------------------------------------------
  ! get configuration value from struct (logical)
  subroutine getConfigCopy_logical(self, name, cfgValue, rc)
    ! arguments
    class(struct_class), intent(in) :: self
    character(*), intent(in) :: name
    logical, intent(out) :: cfgValue
    integer, intent(out) :: rc
    ! local variables
    logical, pointer :: cfgPtr
    character(*), parameter :: method = "getConfigCopy_logical"

    call checkPtrAssociation(self, rc=rc)
    ESMF_ERR_RETURN(rc)

    nullify(cfgPtr)
    call mpas_pool_get_config(self%ptr, name, cfgPtr)
    if (.not. associated(cfgPtr)) then
      call ESMF_LogSetError( &
        ESMF_RC_NOT_FOUND, &
        msg="Failed to find config "//name//" in struct "//self%getName(), &
        line=__LINE__, file=__FILE__, method=method, &
        rcToReturn=rc &
      )
      return
    end if
    cfgValue = cfgPtr
  end subroutine getConfigCopy_logical

  !-----------------------------------------------------------------------
  ! get configuration value from struct (integer)
  subroutine getConfigCopy_integer(self, name, cfgValue, rc)
    ! arguments
    class(struct_class), intent(in) :: self
    character(*), intent(in) :: name
    integer, intent(out) :: cfgValue
    integer, intent(out) :: rc
    ! local variables
    integer, pointer :: cfgPtr
    character(*), parameter :: method = "getConfigCopy_integer"

    call checkPtrAssociation(self, rc=rc)
    ESMF_ERR_RETURN(rc)

    nullify(cfgPtr)
    call mpas_pool_get_config(self%ptr, name, cfgPtr)
    if (.not. associated(cfgPtr)) then
      call ESMF_LogSetError( &
        ESMF_RC_NOT_FOUND, &
        msg="Failed to find config "//name//" in struct "//self%getName(), &
        line=__LINE__, file=__FILE__, method=method, &
        rcToReturn=rc &
      )
      return
    end if
    cfgValue = cfgPtr
  end subroutine getConfigCopy_integer

  !-----------------------------------------------------------------------
  ! get configuration value from struct (real)
  subroutine getConfigCopy_real(self, name, cfgValue, rc)
    ! arguments
    class(struct_class), intent(in) :: self
    character(*), intent(in) :: name
    real(RKIND), intent(out) :: cfgValue
    integer, intent(out) :: rc
    ! local variables
    real(RKIND), pointer :: cfgPtr
    character(*), parameter :: method = "getConfigCopy_real"

    call checkPtrAssociation(self, rc=rc)
    ESMF_ERR_RETURN(rc)

    nullify(cfgPtr)
    call mpas_pool_get_config(self%ptr, name, cfgPtr)
    if (.not. associated(cfgPtr)) then
      call ESMF_LogSetError( &
        ESMF_RC_NOT_FOUND, &
        msg="Failed to find config "//name//" in struct "//self%getName(), &
        line=__LINE__, file=__FILE__, method=method, &
        rcToReturn=rc &
      )
      return
    end if
    cfgValue = cfgPtr
  end subroutine getConfigCopy_real

  !-----------------------------------------------------------------------
  ! get dimension value from struct (integer)
  subroutine getDimCopy_integer(self, name, dimValue, rc)
    ! arguments
    class(struct_class), intent(in) :: self
    character(*), intent(in) :: name
    integer, intent(out) :: dimValue
    integer, intent(out) :: rc
    ! local variables
    integer, pointer :: dimPtr
    character(*), parameter :: method = "getDimCopy_integer"

    call checkPtrAssociation(self, rc=rc)
    ESMF_ERR_RETURN(rc)

    nullify(dimPtr)
    call mpas_pool_get_dimension(self%ptr, name, dimPtr)
    if (.not. associated(dimPtr)) then
      call ESMF_LogSetError( &
        ESMF_RC_NOT_FOUND, &
        msg="Failed to find "//name//" dimension in struct "//self%getName(), &
        line=__LINE__, file=__FILE__, method=method, &
        rcToReturn=rc &
      )
      return
    end if
    dimValue = dimPtr
  end subroutine getDimCopy_integer

  !-----------------------------------------------------------------------
  ! get array pointer from struct (1-dimension integer)
  subroutine getArrayPtr_integer1D(self, name, arrPtr, nPtr, rc)
    class(struct_class), intent(in) :: self
    character(*), intent(in) :: name
    integer, pointer, intent(out) :: arrPtr(:)
    integer, optional, intent(in) :: nPtr
    integer, intent(out) :: rc
    ! local variables
    integer, pointer :: fullPtr(:)
    character(*), parameter :: method = "getArrayPtr_integer1D"

    call checkPtrAssociation(self, rc=rc)
    ESMF_ERR_RETURN(rc)

    nullify(fullPtr)
    call mpas_pool_get_array(self%ptr, name, fullPtr)
    if (.not. associated(fullPtr)) then
      call ESMF_LogSetError( &
        ESMF_RC_NOT_FOUND, &
        msg="Failed to find "//name//" array in struct "//self%getName(), &
        line=__LINE__, file=__FILE__, method=method, &
        rcToReturn=rc &
      )
      return
    end if
    if (present(nPtr)) then
      if (nPtr < 0 .or. nPtr > size(fullPtr)) then
        call ESMF_LogSetError( &
          ESMF_RC_ARG_VALUE, &
          msg="Requested size out of range for array "//name// &
            " in struct "//self%getName(), &
          line=__LINE__, file=__FILE__, method=method, &
          rcToReturn=rc &
        )
        return
      end if
      arrPtr => fullPtr(1:nPtr)
    else
      arrPtr => fullPtr
    end if
  end subroutine getArrayPtr_integer1D

  !-----------------------------------------------------------------------
  ! get array pointer from struct (2-dimension integer)
  ! nPtr limits the size of the second dimension of the array
  subroutine getArrayPtr_integer2D(self, name, arrPtr, nPtr, rc)
    class(struct_class), intent(in) :: self
    character(*), intent(in) :: name
    integer, pointer, intent(out) :: arrPtr(:,:)
    integer, optional, intent(in) :: nPtr
    integer, intent(out) :: rc
    ! local variables
    integer, pointer :: fullPtr(:,:)
    character(*), parameter :: method = "getArrayPtr_integer2D"

    call checkPtrAssociation(self, rc=rc)
    ESMF_ERR_RETURN(rc)

    nullify(fullPtr)
    call mpas_pool_get_array(self%ptr, name, fullPtr)
    if (.not. associated(fullPtr)) then
      call ESMF_LogSetError( &
        ESMF_RC_NOT_FOUND, &
        msg="Failed to find "//name//" array in struct "//self%getName(), &
        line=__LINE__, file=__FILE__, method=method, &
        rcToReturn=rc &
      )
      return
    end if
    if (present(nPtr)) then
      if (nPtr < 0 .or. nPtr > size(fullPtr, 2)) then
        call ESMF_LogSetError( &
          ESMF_RC_ARG_VALUE, &
          msg="Requested size out of range for array "//name// &
            " in struct "//self%getName(), &
          line=__LINE__, file=__FILE__, method=method, &
          rcToReturn=rc &
        )
        return
      end if
      arrPtr => fullPtr(:, 1:nPtr)
    else
      arrPtr => fullPtr
    end if
  end subroutine getArrayPtr_integer2D

  !-----------------------------------------------------------------------
  ! get array pointer from struct (1-dimension real)
  subroutine getArrayPtr_real1D(self, name, arrPtr, nPtr, rc)
    class(struct_class), intent(in) :: self
    character(*), intent(in) :: name
    real(RKIND), pointer, intent(out) :: arrPtr(:)
    integer, optional, intent(in) :: nPtr
    integer, intent(out) :: rc
    ! local variables
    real(RKIND), pointer :: fullPtr(:)
    character(*), parameter :: method = "getArrayPtr_real1D"

    call checkPtrAssociation(self, rc=rc)
    ESMF_ERR_RETURN(rc)

    nullify(fullPtr)
    call mpas_pool_get_array(self%ptr, name, fullPtr)
    if (.not. associated(fullPtr)) then
      call ESMF_LogSetError( &
        ESMF_RC_NOT_FOUND, &
        msg="Failed to find "//name//" array in struct "//self%getName(), &
        line=__LINE__, file=__FILE__, method=method, &
        rcToReturn=rc &
      )
      return
    end if
    if (present(nPtr)) then
      if (nPtr < 0 .or. nPtr > size(fullPtr)) then
        call ESMF_LogSetError( &
          ESMF_RC_ARG_VALUE, &
          msg="Requested size out of range for array "//name// &
            " in struct "//self%getName(), &
          line=__LINE__, file=__FILE__, method=method, &
          rcToReturn=rc &
        )
        return
      end if
      arrPtr => fullPtr(1:nPtr)
    else
      arrPtr => fullPtr
    end if
  end subroutine getArrayPtr_real1D

  !-----------------------------------------------------------------------
  ! get array pointer from struct (2-dimension real)
  ! nPtr limits the size of the second dimension of the array
  subroutine getArrayPtr_real2D(self, name, arrPtr, nPtr, rc)
    class(struct_class), intent(in) :: self
    character(*), intent(in) :: name
    real(RKIND), pointer, intent(out) :: arrPtr(:,:)
    integer, optional, intent(in) :: nPtr
    integer, intent(out) :: rc
    ! local variables
    real(RKIND), pointer :: fullPtr(:,:)
    character(*), parameter :: method = "getArrayPtr_real2D"

    call checkPtrAssociation(self, rc=rc)
    ESMF_ERR_RETURN(rc)

    nullify(fullPtr)
    call mpas_pool_get_array(self%ptr, name, fullPtr)
    if (.not. associated(fullPtr)) then
      call ESMF_LogSetError( &
        ESMF_RC_NOT_FOUND, &
        msg="Failed to find "//name//" array in struct "//self%getName(), &
        line=__LINE__, file=__FILE__, method=method, &
        rcToReturn=rc &
      )
      return
    end if
    if (present(nPtr)) then
      if (nPtr < 0 .or. nPtr > size(fullPtr, 2)) then
        call ESMF_LogSetError( &
          ESMF_RC_ARG_VALUE, &
          msg="Requested size out of range for array "//name// &
            " in struct "//self%getName(), &
          line=__LINE__, file=__FILE__, method=method, &
          rcToReturn=rc &
        )
        return
      end if
      arrPtr => fullPtr(:, 1:nPtr)
    else
      arrPtr => fullPtr
    end if
  end subroutine getArrayPtr_real2D

  !-----------------------------------------------------------------------
  ! get array from struct (1-dimension integer)
  subroutine getArrayCopy_integer1D(self, name, arrCopy, nCopy, rc)
    ! arguments
    class(struct_class), intent(in) :: self
    character(*), intent(in) :: name
    integer, allocatable, intent(out) :: arrCopy(:)
    integer, optional, intent(in) :: nCopy
    integer, intent(out) :: rc
    ! local variables
    integer, pointer :: arrPtr(:)
    character(len=*), parameter :: method = "getArrayCopy_integer1D"

    call self%getArrayPtr(name, arrPtr, nPtr=nCopy, rc=rc)
    ESMF_ERR_RETURN(rc)
    arrCopy = arrPtr
  end subroutine getArrayCopy_integer1D

  !-----------------------------------------------------------------------
  ! get array from struct (1-dimension real)
  subroutine getArrayCopy_real1D(self, name, arrCopy, nCopy, rc)
    ! arguments
    class(struct_class), intent(in) :: self
    character(*), intent(in) :: name
    real(RKIND), allocatable, intent(out) :: arrCopy(:)
    integer, optional, intent(in) :: nCopy
    integer, intent(out) :: rc
    ! local variables
    real(RKIND), pointer :: arrPtr(:)
    character(len=*), parameter :: method = "getArrayCopy_real1D"

    call self%getArrayPtr(name, arrPtr, nPtr=nCopy, rc=rc)
    ESMF_ERR_RETURN(rc)
    arrCopy = arrPtr
  end subroutine getArrayCopy_real1D

  !-----------------------------------------------------------------------
  ! Struct Constructors
  !-----------------------------------------------------------------------

  !-----------------------------------------------------------------------
  ! create struct
  type(struct_class) function struct_create(domain, name, rc) result(struct)
    ! arguments
    type(domain_type), intent(in) :: domain
    character(*), intent(in) :: name
    integer, intent(out) :: rc
    ! local variables
    character(len=*), parameter :: method = "struct_create"

    rc = ESMF_SUCCESS

    struct%name = name

    if (.not. associated(domain%blocklist)) then
      call ESMF_LogSetError( &
        ESMF_RC_PTR_BAD, &
        msg="Domain has no blocks", &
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
    call mpas_pool_get_subpool(domain%blocklist%structs, name, struct%ptr)
    if (.not. associated(struct%ptr)) then
      call ESMF_LogSetError( &
        ESMF_RC_NOT_FOUND, &
        msg="Failed to find pointer to "//name//" in domain structs", &
        line=__LINE__, file=__FILE__, method=method, &
        rcToReturn=rc &
      )
      return
    end if
  end function struct_create

end module mpas_nuopc_struct
