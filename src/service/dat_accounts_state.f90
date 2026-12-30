module dat_accounts_state
    !! Users, their sessions and keys, and invitations: in memory, and as texts
    !! in a vault. Of each token only the SHA-256 is kept, so nobody can log in
    !! with what is stored.
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_hash, only: sha256_string
    use fortstd_parallel, only: lock_give, lock_t, lock_take
    use fortstd_status, only: status_fail, status_t, STD_ERR_FORMAT
    use fortstd_string, only: builder_t
    use fortstd_system, only: time_now
    use dat_names, only: name_add, name_find, name_remove, names_t
    use dat_vault, only: vault_t
    implicit none
    private

    public :: accounts_load, save_people, save_sessions, seconds_now, roles_normal, roles_within, has_role, &
        make_room, hash_of, end_sessions, is_running

    character(len=1), parameter :: TAB = achar(9), LINE_END = achar(10)
    character(len=*), parameter :: PEOPLE = 'accounts', SESSIONS = 'sessions'
    character(len=*), parameter :: PEOPLE_HEAD = 'dat accounts 1', SESSIONS_HEAD = 'dat sessions 1'

    type, public :: user_t
        character(len=:), allocatable :: hash, roles
        logical :: is_disabled = .false.
        integer(int64) :: created = 0               ! seconds since 1970, as all times here
    end type user_t

    type, public :: session_t
        integer :: user = 0
        integer(int64) :: created = 0, seen = 0
    end type session_t

    type, public :: key_t
        integer :: user = 0
        character(len=:), allocatable :: roles, label
        integer(int64) :: created = 0, seen = 0
    end type key_t

    type, public :: invitation_t
        character(len=:), allocatable :: roles
        character(len=:), allocatable :: user       ! who may choose a new password, empty for somebody new
        integer(int64) :: expires = 0
    end type invitation_t

    type, public :: accounts_t
        class(vault_t), pointer :: vault => null()
        type(lock_t) :: lock, save_lock
        ! users by name, all others by the hash of their token
        type(names_t) :: user_names, session_names, key_names, invitation_names
        type(user_t), allocatable :: users(:)
        type(session_t), allocatable :: sessions(:)
        type(key_t), allocatable :: keys(:)
        type(invitation_t), allocatable :: invitations(:)
        logical :: people_changed = .false., sessions_changed = .false.
        integer(int64) :: longest_rest = 30*86400, longest_session = 180*86400
        integer(int64) :: time_ahead = 0            ! for tests of what ends
    end type accounts_t

contains

    integer(int64) function seconds_now(accounts)
        type(accounts_t), intent(in) :: accounts

        seconds_now = time_now()/1000000000 + accounts%time_ahead
    end function seconds_now

    ! roles are words with a blank before and after each

    subroutine roles_normal(roles, normal, is_right)
        !! From words of small letters, digits and hyphens.
        character(len=*), intent(in) :: roles
        character(len=:), allocatable, intent(out) :: normal
        logical, intent(out) :: is_right
        integer :: first, last

        normal = ' '
        is_right = len(roles) <= 500 .and. verify(roles, ' abcdefghijklmnopqrstuvwxyz0123456789-') == 0
        if (.not. is_right) return
        first = 1
        do while (first <= len(roles))
            last = first + index(roles(first:)//' ', ' ') - 2
            if (last >= first) then
                if (.not. has_role(normal, roles(first:last))) normal = normal//roles(first:last)//' '
            end if
            first = last + 2
        end do
    end subroutine roles_normal

    pure logical function has_role(roles, role)
        character(len=*), intent(in) :: roles, role

        has_role = len(role) > 0 .and. index(role, ' ') == 0 .and. index(roles, ' '//role//' ') > 0
    end function has_role

    subroutine roles_within(roles, most, common)
        !! Those of `roles` that are also in `most`.
        character(len=*), intent(in) :: roles, most
        character(len=:), allocatable, intent(out) :: common
        integer :: first, last

        common = ' '
        first = 2
        do while (first < len(roles))
            last = first + index(roles(first:), ' ') - 2
            if (last < first) exit
            if (has_role(most, roles(first:last))) common = common//roles(first:last)//' '
            first = last + 2
        end do
    end subroutine roles_within

    ! into the vault

    subroutine save_people(accounts, status)
        !! Users, keys and invitations. Returns when they are safe.
        type(accounts_t), intent(inout) :: accounts
        type(status_t), intent(out) :: status
        type(builder_t) :: text
        integer :: k

        call lock_take(accounts%save_lock)
        call lock_take(accounts%lock)
        call text%add(PEOPLE_HEAD//LINE_END)
        do k = 1, accounts%user_names%n
            if (.not. allocated(accounts%user_names%names(k)%s)) cycle
            associate (user => accounts%users(k))
                call text%add('user'//TAB//accounts%user_names%names(k)%s//TAB)
                call text%add(merge('off', 'on ', user%is_disabled)//TAB)
                call add_number(text, user%created)
                call text%add(user%roles//TAB//user%hash//LINE_END)
            end associate
        end do
        do k = 1, accounts%key_names%n
            if (.not. allocated(accounts%key_names%names(k)%s)) cycle
            associate (key => accounts%keys(k))
                call text%add('key'//TAB//accounts%key_names%names(k)%s//TAB)
                call text%add(accounts%user_names%names(key%user)%s//TAB)
                call add_number(text, key%created)
                call add_number(text, key%seen)
                call text%add(key%roles//TAB//key%label//LINE_END)
            end associate
        end do
        do k = 1, accounts%invitation_names%n
            if (.not. allocated(accounts%invitation_names%names(k)%s)) cycle
            associate (invitation => accounts%invitations(k))
                call text%add('invitation'//TAB//accounts%invitation_names%names(k)%s//TAB)
                call add_number(text, invitation%expires)
                call text%add(invitation%roles//TAB//invitation%user//LINE_END)
            end associate
        end do
        accounts%people_changed = .false.
        call lock_give(accounts%lock)
        call accounts%vault%write(PEOPLE, text%buf(:text%n), status)
        if (.not. status%ok()) call remember(accounts%lock, accounts%people_changed)
        call lock_give(accounts%save_lock)
    end subroutine save_people

    subroutine save_sessions(accounts, status)
        type(accounts_t), intent(inout) :: accounts
        type(status_t), intent(out) :: status
        type(builder_t) :: text
        integer :: k

        call lock_take(accounts%save_lock)
        call lock_take(accounts%lock)
        call text%add(SESSIONS_HEAD//LINE_END)
        do k = 1, accounts%session_names%n
            if (.not. allocated(accounts%session_names%names(k)%s)) cycle
            associate (session => accounts%sessions(k))
                call text%add('session'//TAB//accounts%session_names%names(k)%s//TAB)
                call add_number(text, session%created)
                call add_number(text, session%seen)
                call text%add(accounts%user_names%names(session%user)%s//LINE_END)
            end associate
        end do
        accounts%sessions_changed = .false.
        call lock_give(accounts%lock)
        call accounts%vault%write(SESSIONS, text%buf(:text%n), status)
        if (.not. status%ok()) call remember(accounts%lock, accounts%sessions_changed)
        call lock_give(accounts%save_lock)
    end subroutine save_sessions

    subroutine remember(lock, has_changed)
        !! So that it is tried again.
        type(lock_t), intent(inout) :: lock
        logical, intent(inout) :: has_changed

        call lock_take(lock)
        has_changed = .true.
        call lock_give(lock)
    end subroutine remember

    subroutine add_number(text, number)
        type(builder_t), intent(inout) :: text
        integer(int64), intent(in) :: number
        character(len=20) :: digits

        write (digits, '(i0)') number
        call text%add(trim(digits)//TAB)
    end subroutine add_number

    ! out of the vault

    subroutine accounts_load(accounts, status)
        type(accounts_t), intent(inout) :: accounts
        type(status_t), intent(out) :: status

        allocate (accounts%users(64), accounts%sessions(64), accounts%keys(64), accounts%invitations(64))
        call load_text(accounts, PEOPLE, PEOPLE_HEAD, status)
        if (status%ok()) call load_text(accounts, SESSIONS, SESSIONS_HEAD, status)
    end subroutine accounts_load

    subroutine load_text(accounts, name, head, status)
        type(accounts_t), intent(inout) :: accounts
        character(len=*), intent(in) :: name, head
        type(status_t), intent(out) :: status
        character(len=:), allocatable :: text
        integer :: first, last
        logical :: is_there, is_right

        call accounts%vault%read(name, text, is_there, status)
        if (.not. status%ok() .or. .not. is_there) return
        is_right = index(text, head//LINE_END) == 1
        first = len(head) + 2
        do while (is_right .and. first <= len(text))
            last = first + index(text(first:), LINE_END) - 2
            is_right = last >= first
            if (is_right) call load_line(accounts, text(first:last), is_right)
            first = last + 2
        end do
        if (.not. is_right) status = status_fail(STD_ERR_FORMAT, 'the text '//name//' of the vault is not understood')
    end subroutine load_text

    subroutine load_line(accounts, line, is_right)
        type(accounts_t), intent(inout) :: accounts
        character(len=*), intent(in) :: line
        logical, intent(out) :: is_right
        integer :: at(7), n, place
        integer(int64) :: first_time, second_time

        call find_fields(line, at, n)
        is_right = .false.
        if (n < 5) return
        select case (line(:at(1) - 1))
        case ('user')
            if (n /= 6 .or. .not. read_number(3, first_time)) return
            call name_add(accounts%user_names, line(at(1) + 1:at(2) - 1), place)
            call make_room(accounts)
            accounts%users(place) = user_t(line(at(5) + 1:at(6) - 1), line(at(4) + 1:at(5) - 1), &
                line(at(2) + 1:at(3) - 1) == 'off', first_time)
        case ('key')
            if (n /= 7 .or. .not. read_number(3, first_time) .or. .not. read_number(4, second_time)) return
            call name_add(accounts%key_names, line(at(1) + 1:at(2) - 1), place)
            call make_room(accounts)
            accounts%keys(place) = key_t(name_find(accounts%user_names, line(at(2) + 1:at(3) - 1)), &
                line(at(5) + 1:at(6) - 1), line(at(6) + 1:at(7) - 1), first_time, second_time)
            if (accounts%keys(place)%user == 0) return
        case ('invitation')
            if (n /= 5 .or. .not. read_number(2, first_time)) return
            call name_add(accounts%invitation_names, line(at(1) + 1:at(2) - 1), place)
            call make_room(accounts)
            accounts%invitations(place) = invitation_t(line(at(3) + 1:at(4) - 1), line(at(4) + 1:at(5) - 1), first_time)
        case ('session')
            if (n /= 5 .or. .not. read_number(2, first_time) .or. .not. read_number(3, second_time)) return
            call name_add(accounts%session_names, line(at(1) + 1:at(2) - 1), place)
            call make_room(accounts)
            accounts%sessions(place) = session_t(name_find(accounts%user_names, line(at(4) + 1:at(5) - 1)), &
                first_time, second_time)
            ! the two texts are written one after the other, so a user may be gone already
            if (accounts%sessions(place)%user == 0) call name_remove(accounts%session_names, place)
        case default
            return
        end select
        is_right = .true.

    contains

        logical function read_number(field, number)
            integer, intent(in) :: field
            integer(int64), intent(out) :: number
            integer :: code

            read (line(at(field) + 1:at(field + 1) - 1), *, iostat=code) number
            read_number = code == 0
        end function read_number
    end subroutine load_line

    pure subroutine find_fields(line, at, n)
        !! Field k ends before at(k).
        character(len=*), intent(in) :: line
        integer, intent(out) :: at(:), n
        integer :: k

        n = 0
        at = 0
        do k = 1, len(line)
            if (line(k:k) /= TAB) cycle
            if (n == size(at)) return
            n = n + 1
            at(n) = k
        end do
        if (n == size(at)) return
        n = n + 1
        at(n) = len(line) + 1
    end subroutine find_fields

    subroutine make_room(accounts)
        !! For all places of the names.
        type(accounts_t), intent(inout) :: accounts
        type(user_t), allocatable :: users(:)
        type(session_t), allocatable :: sessions(:)
        type(key_t), allocatable :: keys(:)
        type(invitation_t), allocatable :: invitations(:)

        if (accounts%user_names%n > size(accounts%users)) then
            allocate (users(2*size(accounts%users)))
            users(:size(accounts%users)) = accounts%users
            call move_alloc(users, accounts%users)
        end if
        if (accounts%session_names%n > size(accounts%sessions)) then
            allocate (sessions(2*size(accounts%sessions)))
            sessions(:size(accounts%sessions)) = accounts%sessions
            call move_alloc(sessions, accounts%sessions)
        end if
        if (accounts%key_names%n > size(accounts%keys)) then
            allocate (keys(2*size(accounts%keys)))
            keys(:size(accounts%keys)) = accounts%keys
            call move_alloc(keys, accounts%keys)
        end if
        if (accounts%invitation_names%n > size(accounts%invitations)) then
            allocate (invitations(2*size(accounts%invitations)))
            invitations(:size(accounts%invitations)) = accounts%invitations
            call move_alloc(invitations, accounts%invitations)
        end if
    end subroutine make_room

    subroutine hash_of(accounts, name, hash)
        !! Empty if nobody can log in with this name.
        type(accounts_t), intent(inout) :: accounts
        character(len=*), intent(in) :: name
        character(len=:), allocatable, intent(out) :: hash
        integer :: user

        hash = ''
        call lock_take(accounts%lock)
        user = name_find(accounts%user_names, name)
        if (user > 0) then
            if (.not. accounts%users(user)%is_disabled) hash = accounts%users(user)%hash
        end if
        call lock_give(accounts%lock)
    end subroutine hash_of

    subroutine end_sessions(accounts, user, but)
        type(accounts_t), intent(inout) :: accounts
        integer, intent(in) :: user
        character(len=*), intent(in) :: but         ! token of a session that goes on
        integer :: k, stays

        stays = 0
        if (len(but) > 0) stays = name_find(accounts%session_names, sha256_string(but))
        do k = 1, accounts%session_names%n
            if (.not. allocated(accounts%session_names%names(k)%s) .or. k == stays) cycle
            if (accounts%sessions(k)%user == user) call name_remove(accounts%session_names, k)
        end do
        accounts%sessions_changed = .true.
    end subroutine end_sessions

    logical function is_running(accounts, place, now)
        type(accounts_t), intent(in) :: accounts
        integer, intent(in) :: place
        integer(int64), intent(in) :: now

        associate (session => accounts%sessions(place))
            is_running = now - session%seen < accounts%longest_rest .and. &
                now - session%created < accounts%longest_session
        end associate
    end function is_running

end module dat_accounts_state
