module dat_vault
    !! Where a service keeps its accounts and other small secrets: named texts,
    !! each replaced as a whole. The service only knows this interface, so the
    !! texts can move to another place without a change of anything else.
    use fortstd_parallel, only: lock_give, lock_t, lock_take
    use fortstd_status, only: status_t
    use fortstd_string, only: string_t
    implicit none
    private

    type, abstract, public :: vault_t
        !! Several threads may call it at the same time.
    contains
        procedure(vault_read), deferred :: read
        procedure(vault_write), deferred :: write
    end type vault_t

    abstract interface
        subroutine vault_read(self, name, text, is_there, status)
            !! A name that nobody has written is no error.
            import :: status_t, vault_t
            class(vault_t), intent(inout) :: self
            character(len=*), intent(in) :: name
            character(len=:), allocatable, intent(out) :: text
            logical, intent(out) :: is_there
            type(status_t), intent(out) :: status
        end subroutine vault_read

        subroutine vault_write(self, name, text, status)
            !! With a good status the new text is there also after a power
            !! failure, else the old one.
            import :: status_t, vault_t
            class(vault_t), intent(inout) :: self
            character(len=*), intent(in) :: name, text
            type(status_t), intent(out) :: status
        end subroutine vault_write
    end interface

    type, extends(vault_t), public :: memory_vault_t
        !! For tests and for services that forget.
        type(lock_t), private :: lock
        integer, private :: n = 0
        type(string_t), private :: names(16), texts(16)
        logical :: is_failing = .false.             ! refuses to write
    contains
        procedure :: read => memory_read
        procedure :: write => memory_write
    end type memory_vault_t

contains

    subroutine memory_read(self, name, text, is_there, status)
        class(memory_vault_t), intent(inout) :: self
        character(len=*), intent(in) :: name
        character(len=:), allocatable, intent(out) :: text
        logical, intent(out) :: is_there
        type(status_t), intent(out) :: status
        integer :: k

        text = ''
        is_there = .false.
        call lock_take(self%lock)
        do k = 1, self%n
            if (self%names(k)%s /= name) cycle
            text = self%texts(k)%s
            is_there = .true.
        end do
        call lock_give(self%lock)
        status%code = 0
    end subroutine memory_read

    subroutine memory_write(self, name, text, status)
        class(memory_vault_t), intent(inout) :: self
        character(len=*), intent(in) :: name, text
        type(status_t), intent(out) :: status
        integer :: k

        call lock_take(self%lock)
        do k = 1, self%n
            if (self%names(k)%s == name) exit
        end do
        if (self%is_failing .or. k > size(self%names)) then
            status%code = 1
            status%message = 'the vault takes no more'
        else
            self%n = max(self%n, k)
            self%names(k)%s = name
            self%texts(k)%s = text
        end if
        call lock_give(self%lock)
    end subroutine memory_write

end module dat_vault
