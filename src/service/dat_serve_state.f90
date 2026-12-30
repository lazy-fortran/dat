module dat_serve_state
    !! What belongs to one running service, and what a page gets.
    use, intrinsic :: iso_c_binding, only: c_null_ptr, c_ptr
    use, intrinsic :: iso_fortran_env, only: int64
    use dat_access, only: who_t
    use dat_accounts, only: accounts_t
    use dat_claims, only: claims_t
    use dat_counters, only: counters_t
    use dat_guard, only: guard_t
    use dat_sealed_vault, only: sealed_vault_t
    use dat_vault, only: vault_t
    use dat_work, only: work_t
    use fortstd_parallel, only: lock_t
    use fortweb_hub, only: exchange_t, web_hub_t
    implicit none
    private

    integer, parameter, public :: STARTING = 1, READY = 2, STOPPING = 3
    integer, parameter, public :: EVENTS_KEPT = 100

    type, public :: visit_t
        !! One request, seen from the service. The request itself and the
        !! answer are in the exchange of fortweb.
        type(service_t), pointer :: service => null()
        type(who_t) :: who                          ! an empty name for everybody without a login
        character(len=:), allocatable :: rest       ! of the path, behind that of the route
        character(len=:), allocatable :: address    ! of the client, also behind a proxy
        character(len=:), allocatable :: token      ! of the session, empty for a key
    end type visit_t

    abstract interface
        subroutine page_work(visit, exchange)
            !! Several threads call it at the same time.
            import :: exchange_t, visit_t
            type(visit_t), intent(inout) :: visit
            type(exchange_t), intent(inout) :: exchange
        end subroutine page_work
    end interface

    type, public :: route_t
        character(len=:), allocatable :: method, path, role
        logical :: is_open_end = .false., in_worker = .false., is_bulk = .false.
        integer(int64) :: most_body = 1048576
        procedure(page_work), pointer, nopass :: page => null(), early => null()
    end type route_t

    type, public :: work_place_t
        type(work_t), pointer :: work => null()
    end type work_place_t

    type, public :: event_t
        integer(int64) :: time = 0                  ! seconds since 1970
        character(len=:), allocatable :: text
    end type event_t

    type, public :: service_t
        !! Has to be a target that stays where it is, best a variable of a
        !! module.
        character(len=:), allocatable :: name, version, data
        type(c_ptr) :: context = c_null_ptr         ! of the program
        type(web_hub_t) :: hub
        type(accounts_t) :: accounts
        type(claims_t) :: claims
        type(counters_t) :: counters
        type(guard_t) :: guard
        ! settings
        character(len=:), allocatable :: origin     ! as in "https://example.org", if it is known
        character(len=:), allocatable :: login_path ! people without a login are sent there
        logical :: is_secure = .false.              ! people come by https
        logical :: has_proxy = .false.              ! which tells the address of the client
        integer(int64) :: late = 50000000           ! nanoseconds for the slowest 1 % of the answers
        integer(int64) :: patience = 10000000000_int64  ! nanoseconds for a clean stop
        ! what it does
        type(lock_t) :: lock                        ! for the state and the events
        integer :: state = STARTING
        logical :: is_ending = .false.
        integer(int64) :: started = 0
        integer :: n_events = 0
        type(event_t) :: events(0:EVENTS_KEPT - 1)
        integer :: n_routes = 0
        type(route_t), allocatable :: routes(:)
        integer :: n_works = 0
        type(work_place_t) :: works(16)
        class(vault_t), pointer :: vault => null()
        type(sealed_vault_t), pointer :: own_vault => null()
        integer :: counts(6) = 0                    ! places of the counters of the hub
    end type service_t

    public :: page_work

end module dat_serve_state
