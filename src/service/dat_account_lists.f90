module dat_account_lists
    !! Users, keys and invitations as JSON for the pages of administrators.
    !! Hashes and tokens are not in it.
    use, intrinsic :: iso_fortran_env, only: int64
    use dat_access, only: ID_LENGTH
    use dat_accounts_state, only: accounts_t
    use dat_names, only: name_find
    use fortstd_json_build, only: json_escape_into
    use fortstd_parallel, only: lock_give, lock_take
    use fortstd_string, only: builder_t
    implicit none
    private

    public :: users_json, keys_json, invitations_json, add_text, add_number

contains

    subroutine add_text(json, name, value)
        !! `"name":"value"`, with a comma where one is needed.
        type(builder_t), intent(inout) :: json
        character(len=*), intent(in) :: name, value
        character(len=:), allocatable :: safe

        call json_escape_into(value, safe)
        call add_comma(json)
        call json%add('"'//name//'":"'//safe//'"')
    end subroutine add_text

    subroutine add_number(json, name, value)
        type(builder_t), intent(inout) :: json
        character(len=*), intent(in) :: name
        integer(int64), intent(in) :: value
        character(len=20) :: digits

        write (digits, '(i0)') value
        call add_comma(json)
        call json%add('"'//name//'":'//trim(digits))
    end subroutine add_number

    subroutine add_comma(json)
        type(builder_t), intent(inout) :: json

        if (json%n == 0) return
        if (scan(json%buf(json%n:json%n), '{[') == 0) call json%add(',')
    end subroutine add_comma

    subroutine users_json(accounts, json)
        !! [{"name":"ann","roles":"admin","disabled":false,"created":1798000000,"sessions":1}]
        type(accounts_t), intent(inout) :: accounts
        character(len=:), allocatable, intent(out) :: json
        type(builder_t) :: text
        integer, allocatable :: n_sessions(:)
        integer :: k

        call lock_take(accounts%lock)
        allocate (n_sessions(accounts%user_names%n))
        n_sessions = 0
        do k = 1, accounts%session_names%n
            if (.not. allocated(accounts%session_names%names(k)%s)) cycle
            n_sessions(accounts%sessions(k)%user) = n_sessions(accounts%sessions(k)%user) + 1
        end do
        call text%add('[')
        do k = 1, accounts%user_names%n
            if (.not. allocated(accounts%user_names%names(k)%s)) cycle
            associate (user => accounts%users(k))
                call add_comma(text)
                call text%add('{')
                call add_text(text, 'name', accounts%user_names%names(k)%s)
                call add_text(text, 'roles', trim(adjustl(user%roles)))
                call text%add(',"disabled":'//trim(merge('true ', 'false', user%is_disabled)))
                call add_number(text, 'created', user%created)
                call add_number(text, 'sessions', int(n_sessions(k), int64))
                call text%add('}')
            end associate
        end do
        call text%add(']')
        call lock_give(accounts%lock)
        json = text%buf(:text%n)
    end subroutine users_json

    subroutine keys_json(accounts, name, json)
        !! Of one user. The id serves to remove a key.
        type(accounts_t), intent(inout) :: accounts
        character(len=*), intent(in) :: name
        character(len=:), allocatable, intent(out) :: json
        type(builder_t) :: text
        integer :: k, user

        call lock_take(accounts%lock)
        user = name_find(accounts%user_names, name)
        call text%add('[')
        do k = 1, accounts%key_names%n
            if (.not. allocated(accounts%key_names%names(k)%s)) cycle
            if (accounts%keys(k)%user /= user) cycle
            associate (key => accounts%keys(k))
                call add_comma(text)
                call text%add('{')
                call add_text(text, 'id', accounts%key_names%names(k)%s(:ID_LENGTH))
                call add_text(text, 'label', key%label)
                call add_text(text, 'roles', trim(adjustl(key%roles)))
                call add_number(text, 'created', key%created)
                call add_number(text, 'seen', key%seen)
                call text%add('}')
            end associate
        end do
        call text%add(']')
        call lock_give(accounts%lock)
        json = text%buf(:text%n)
    end subroutine keys_json

    subroutine invitations_json(accounts, json)
        type(accounts_t), intent(inout) :: accounts
        character(len=:), allocatable, intent(out) :: json
        type(builder_t) :: text
        integer :: k

        call lock_take(accounts%lock)
        call text%add('[')
        do k = 1, accounts%invitation_names%n
            if (.not. allocated(accounts%invitation_names%names(k)%s)) cycle
            associate (invitation => accounts%invitations(k))
                call add_comma(text)
                call text%add('{')
                call add_text(text, 'id', accounts%invitation_names%names(k)%s(:ID_LENGTH))
                call add_text(text, 'roles', trim(adjustl(invitation%roles)))
                call add_text(text, 'user', invitation%user)
                call add_number(text, 'expires', invitation%expires)
                call text%add('}')
            end associate
        end do
        call text%add(']')
        call lock_give(accounts%lock)
        json = text%buf(:text%n)
    end subroutine invitations_json

end module dat_account_lists
