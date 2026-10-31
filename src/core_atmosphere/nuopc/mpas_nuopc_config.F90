#include "mpas_nuopc_macros.h"

module mpas_nuopc_config
  use esmf
  use mpas_kind_types, only: RKIND
  use mpas_kind_types, only: StrKIND
  use mpas_derived_types, only: domain_type
  use mpas_derived_types, only: mpas_pool_type
  use mpas_pool_routines, only: mpas_pool_get_config

  implicit none
  private

  ! wrapper around the MPAS configuration in a domain
  type :: config_class
    type(mpas_pool_type), pointer :: ptr => null()
    contains
      procedure, private :: getPtr_character
      procedure, private :: getPtr_logical
      procedure, private :: getPtr_integer
      procedure, private :: getPtr_real
      generic, public :: getPtr => getPtr_character, &
        getPtr_logical, &
        getPtr_integer, &
        getPtr_real
      procedure, private :: getCopy_character
      procedure, private :: getCopy_logical
      procedure, private :: getCopy_integer
      procedure, private :: getCopy_real
      generic, public :: getCopy => getCopy_character, &
        getCopy_logical, &
        getCopy_integer, &
        getCopy_real
  end type config_class

  interface new_config
    module procedure config_create
  end interface new_config

  public :: config_class
  public :: new_config

contains

  !-----------------------------------------------------------------------
  ! check association of the MPAS pool pointer
  subroutine checkPtrAssociation(self, rc)
    ! arguments
    class(config_class), intent(in) :: self
    integer, intent(out) :: rc
    ! local variables
    character(*), parameter :: method = "checkPtrAssociation"

    if (.not. associated(self%ptr)) then
      call ESMF_LogSetError( &
        ESMF_RC_PTR_BAD, &
        msg="Pool is not associated for config", &
        line=__LINE__, file=__FILE__, method=method, &
        rcToReturn=rc &
      )
    else
      rc = ESMF_SUCCESS
    end if
  end subroutine checkPtrAssociation

  !-----------------------------------------------------------------------
  ! get pointer to config value (character)
  subroutine getPtr_character(self, name, cfgPtr, rc)
    ! arguments
    class(config_class), intent(in) :: self
    character(*), intent(in) :: name
    character(len=StrKIND), pointer, intent(out) :: cfgPtr
    integer, intent(out) :: rc
    ! local variables
    character(*), parameter :: method = "getPtr_character"

    call checkPtrAssociation(self, rc=rc)
    ESMF_ERR_RETURN(rc)

    nullify(cfgPtr)
    call mpas_pool_get_config(self%ptr, name, cfgPtr)
    if (.not. associated(cfgPtr)) then
      call ESMF_LogSetError( &
        ESMF_RC_NOT_FOUND, &
        msg="Failed to find "//name//" in config", &
        line=__LINE__, file=__FILE__, method=method, &
        rcToReturn=rc &
      )
      return
    end if
  end subroutine getPtr_character

  !-----------------------------------------------------------------------
  ! get pointer to config value (logical)
  subroutine getPtr_logical(self, name, cfgPtr, rc)
    ! arguments
    class(config_class), intent(in) :: self
    character(*), intent(in) :: name
    logical, pointer, intent(out) :: cfgPtr
    integer, intent(out) :: rc
    ! local variables
    character(*), parameter :: method = "getPtr_logical"

    call checkPtrAssociation(self, rc)
    ESMF_ERR_RETURN(rc)

    nullify(cfgPtr)
    call mpas_pool_get_config(self%ptr, name, cfgPtr)
    if (.not. associated(cfgPtr)) then
      call ESMF_LogSetError( &
        ESMF_RC_NOT_FOUND, &
        msg="Failed to find "//name//" in config", &
        line=__LINE__, file=__FILE__, method=method, &
        rcToReturn=rc &
      )
      return
    end if
  end subroutine getPtr_logical

  !-----------------------------------------------------------------------
  ! get pointer to config value (integer)
  subroutine getPtr_integer(self, name, cfgPtr, rc)
    ! arguments
    class(config_class), intent(in) :: self
    character(*), intent(in) :: name
    integer, pointer, intent(out) :: cfgPtr
    integer, intent(out) :: rc
    ! local variables
    character(*), parameter :: method = "getPtr_integer"

    call checkPtrAssociation(self, rc=rc)
    ESMF_ERR_RETURN(rc)

    nullify(cfgPtr)
    call mpas_pool_get_config(self%ptr, name, cfgPtr)
    if (.not. associated(cfgPtr)) then
      call ESMF_LogSetError( &
        ESMF_RC_NOT_FOUND, &
        msg="Failed to find "//name//" in config", &
        line=__LINE__, file=__FILE__, method=method, &
        rcToReturn=rc &
      )
      return
    end if
  end subroutine getPtr_integer

  !-----------------------------------------------------------------------
  ! get pointer to config value (real)
  subroutine getPtr_real(self, name, cfgPtr, rc)
    ! arguments
    class(config_class), intent(in) :: self
    character(*), intent(in) :: name
    real(RKIND), pointer, intent(out) :: cfgPtr
    integer, intent(out) :: rc
    ! local variables
    character(*), parameter :: method = "getPtr_real"

    call checkPtrAssociation(self, rc=rc)
    ESMF_ERR_RETURN(rc)

    nullify(cfgPtr)
    call mpas_pool_get_config(self%ptr, name, cfgPtr)
    if (.not. associated(cfgPtr)) then
      call ESMF_LogSetError( &
        ESMF_RC_NOT_FOUND, &
        msg="Failed to find "//name//" in config", &
        line=__LINE__, file=__FILE__, method=method, &
        rcToReturn=rc &
      )
      return
    end if
  end subroutine getPtr_real

  !-----------------------------------------------------------------------
  ! get value from config (character)
  subroutine getCopy_character(self, name, cfgValue, rc)
    ! arguments
    class(config_class), intent(in) :: self
    character(*), intent(in) :: name
    character(:), allocatable, intent(out) :: cfgValue
    integer, intent(out) :: rc
    ! local variables
    character(len=StrKIND), pointer :: cfgPtr
    character(*), parameter :: method = "getCopy_character"

    call self%getPtr(name, cfgPtr, rc=rc)
    ESMF_ERR_RETURN(rc)
    cfgValue = trim(cfgPtr)
  end subroutine getCopy_character

  !-----------------------------------------------------------------------
  ! get value from config (logical)
  subroutine getCopy_logical(self, name, cfgValue, rc)
    ! arguments
    class(config_class), intent(in) :: self
    character(*), intent(in) :: name
    logical, intent(out) :: cfgValue
    integer, intent(out) :: rc
    ! local variables
    logical, pointer :: cfgPtr
    character(*), parameter :: method = "getCopy_logical"

    call self%getPtr(name, cfgPtr, rc=rc)
    ESMF_ERR_RETURN(rc)
    cfgValue = cfgPtr
  end subroutine getCopy_logical

  !-----------------------------------------------------------------------
  ! get value from config (integer)
  subroutine getCopy_integer(self, name, cfgValue, rc)
    ! arguments
    class(config_class), intent(in) :: self
    character(*), intent(in) :: name
    integer, intent(out) :: cfgValue
    integer, intent(out) :: rc
    ! local variables
    integer, pointer :: cfgPtr
    character(*), parameter :: method = "getCopy_integer"

    rc = ESMF_SUCCESS

    call self%getPtr(name, cfgPtr, rc=rc)
    ESMF_ERR_RETURN(rc)
    cfgValue = cfgPtr
  end subroutine getCopy_integer

  !-----------------------------------------------------------------------
  ! get value from config (real)
  subroutine getCopy_real(self, name, cfgValue, rc)
    ! arguments
    class(config_class), intent(in) :: self
    character(*), intent(in) :: name
    real(RKIND), intent(out) :: cfgValue
    integer, intent(out) :: rc
    ! local variables
    real(RKIND), pointer :: cfgPtr
    character(*), parameter :: method = "getCopy_real"

    rc = ESMF_SUCCESS

    call self%getPtr(name, cfgPtr, rc=rc)
    ESMF_ERR_RETURN(rc)
    cfgValue = cfgPtr
  end subroutine getCopy_real

  !-----------------------------------------------------------------------
  ! Config Constructors
  !-----------------------------------------------------------------------

  !-----------------------------------------------------------------------
  ! create config
  type(config_class) function config_create(domain, rc) result(config)
    ! arguments
    type(domain_type), intent(in) :: domain
    integer, intent(out) :: rc
    ! local variables
    character(len=*), parameter :: method = "config_create"

    rc = ESMF_SUCCESS

    config%ptr => domain%configs
    if (.not. associated(config%ptr)) then
      call ESMF_LogSetError( &
        ESMF_RC_NOT_FOUND, &
        msg="Failed to find pointer to configs in domain", &
        line=__LINE__, file=__FILE__, method=method, &
        rcToReturn=rc &
      )
      return
    end if
  end function config_create

end module mpas_nuopc_config
