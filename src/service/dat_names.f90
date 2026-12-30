module dat_names
    !! Names and their places in arrays, for example of accounts or claims.
    !! Strangers choose some of the names, so the hash has a secret, and nobody
    !! can make names that all fall into the same chain.
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_hash, only: fnv1a_string
    use fortstd_status, only: status_t
    use fortstd_string, only: string_t
    use fortstd_system, only: random_name
    implicit none
    private

    public :: name_find, name_add, name_remove

    type, public :: names_t
        integer :: n = 0                            ! places ever used, some may be free
        integer :: count = 0                        ! names
        type(string_t), allocatable :: names(:)     ! by place, not allocated for a free one
        integer, allocatable, private :: heads(:), next(:)
        integer, private :: first_free = 0
        character(len=16), private :: secret = ''
    end type names_t

contains

    integer function chain(names, name)
        type(names_t), intent(in) :: names
        character(len=*), intent(in) :: name
        integer(int64) :: hash

        hash = fnv1a_string(names%secret//name)
        chain = 1 + int(iand(ieor(hash, shiftr(hash, 29)), int(size(names%heads) - 1, int64)))
    end function chain

    integer function name_find(names, name) result(place)
        !! 0 if it is not there.
        type(names_t), intent(in) :: names
        character(len=*), intent(in) :: name

        place = 0
        if (names%count == 0) return
        place = names%heads(chain(names, name))
        do while (place > 0)
            if (len(names%names(place)%s) == len(name)) then
                if (names%names(place)%s == name) return
            end if
            place = names%next(place)
        end do
    end function name_find

    subroutine name_add(names, name, place)
        !! Also gives the place of a name that is there already.
        type(names_t), intent(inout) :: names
        character(len=*), intent(in) :: name
        integer, intent(out) :: place
        integer :: k

        place = name_find(names, name)
        if (place > 0) return
        if (.not. allocated(names%heads)) call begin(names)
        if (names%first_free > 0) then
            place = names%first_free
            names%first_free = names%next(place)
        else
            if (names%n == size(names%names)) call grow(names)
            names%n = names%n + 1
            place = names%n
        end if
        names%names(place)%s = name
        names%count = names%count + 1
        k = chain(names, name)
        names%next(place) = names%heads(k)
        names%heads(k) = place
    end subroutine name_add

    subroutine name_remove(names, place)
        !! The place is used again for the next new name.
        type(names_t), intent(inout) :: names
        integer, intent(in) :: place
        integer :: k, before

        k = chain(names, names%names(place)%s)
        if (names%heads(k) == place) then
            names%heads(k) = names%next(place)
        else
            before = names%heads(k)
            do while (names%next(before) /= place)
                before = names%next(before)
            end do
            names%next(before) = names%next(place)
        end if
        deallocate (names%names(place)%s)
        names%next(place) = names%first_free
        names%first_free = place
        names%count = names%count - 1
    end subroutine name_remove

    subroutine begin(names)
        type(names_t), intent(inout) :: names
        character(len=:), allocatable :: secret
        type(status_t) :: ignored

        call random_name(secret, ignored)
        names%secret = secret
        allocate (names%names(64), names%next(64), names%heads(128))
        names%heads = 0
    end subroutine begin

    subroutine grow(names)
        !! Twice as many places, and the chains stay short.
        type(names_t), intent(inout) :: names
        type(string_t), allocatable :: more(:)
        integer, allocatable :: more_next(:)
        integer :: k, place

        allocate (more(2*names%n), more_next(2*names%n))
        do k = 1, names%n
            call move_alloc(names%names(k)%s, more(k)%s)
        end do
        call move_alloc(more, names%names)
        call move_alloc(more_next, names%next)
        deallocate (names%heads)
        allocate (names%heads(4*names%n))
        names%heads = 0
        do place = 1, names%n
            k = chain(names, names%names(place)%s)
            names%next(place) = names%heads(k)
            names%heads(k) = place
        end do
    end subroutine grow

end module dat_names
