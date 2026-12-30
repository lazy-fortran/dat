module dat_serve_accounts
    !! The addresses below /api that every service has: login, accounts, keys,
    !! counters. A body is JSON or a form, an answer is JSON.
    use, intrinsic :: iso_fortran_env, only: int64
    use dat_access, only: key_make, key_remove, session_begin, session_end
    use dat_account_lists
    use dat_accounts, only: account_accept, account_invite, account_remove, account_set_disabled, account_set_password, &
        account_set_roles
    use dat_counters, only: counter_history_json, counters_json
    use dat_guard, only: guard_allows, guard_forgive
    use dat_secrets, only: TOKEN_LENGTH
    use dat_serve_gate, only: answer_error, set_cookie
    use dat_serve_state
    use fortstd_json_parse, only: json_extract_string
    use fortstd_parallel, only: lock_give, lock_take
    use fortstd_status, only: status_t, STD_ERR_ARGUMENT, STD_ERR_BUSY, STD_ERR_DENIED, STD_ERR_EXISTS, STD_ERR_NOT_FOUND
    use fortstd_string, only: builder_t
    use fortweb_hub, only: exchange_t, form_value
    implicit none
    private

    public :: page_login, page_logout, page_me, page_accept, page_password, page_keys, page_new_key, page_drop_key, &
        page_users, page_change_user, page_drop_user, page_invitations, page_invite, page_counters, page_history, &
        page_live, page_events, field

    integer, parameter :: DAY = 86400

contains

    subroutine field(exchange, name, value)
        !! A text of the body, empty if there is none.
        type(exchange_t), intent(in) :: exchange
        character(len=*), intent(in) :: name
        character(len=:), allocatable, intent(out) :: value
        logical :: found

        if (index(adjustl(exchange%body), '{') == 1) then
            call json_extract_string(exchange%body, name, value, found)
            if (.not. found) value = ''
        else
            call form_value(exchange%body, name, value)
        end if
    end subroutine field

    subroutine answer_json(exchange, json)
        type(exchange_t), intent(inout) :: exchange
        character(len=*), intent(in) :: json

        call exchange%set('Cache-Control', 'no-store')
        call exchange%reply(200, 'application/json', json)
    end subroutine answer_json

    subroutine answer_status(exchange, status)
        !! What went well has no more to say.
        type(exchange_t), intent(inout) :: exchange
        type(status_t), intent(in) :: status

        select case (status%code)
        case (0)
            call answer_json(exchange, '{}')
        case (STD_ERR_ARGUMENT)
            call answer_error(exchange, 422, status%message)
        case (STD_ERR_DENIED)
            call answer_error(exchange, 403, status%message)
        case (STD_ERR_NOT_FOUND)
            call answer_error(exchange, 404, status%message)
        case (STD_ERR_EXISTS)
            call answer_error(exchange, 409, status%message)
        case (STD_ERR_BUSY)
            call exchange%set('Retry-After', '5')
            call answer_error(exchange, 503, status%message)
        case default
            ! the text could tell about files of the service
            call answer_error(exchange, 500, 'the change could not be stored')
        end select
    end subroutine answer_status

    ! login

    subroutine page_login(visit, exchange)
        !! Few attempts from one address, more for one name, since a stranger
        !! must not be able to lock somebody out with a few of them.
        type(visit_t), intent(inout) :: visit
        type(exchange_t), intent(inout) :: exchange
        character(len=:), allocatable :: name, password, goal
        character(len=TOKEN_LENGTH) :: token
        type(status_t) :: status
        logical :: is_allowed

        call field(exchange, 'name', name)
        call field(exchange, 'password', password)
        associate (guard => visit%service%guard)
            is_allowed = guard_allows(guard, 'address '//visit%address, 10, 30.0)
            if (is_allowed) is_allowed = guard_allows(guard, 'name '//name, 100, 60.0)
            if (.not. is_allowed) then
                call exchange%set('Retry-After', '30')
                call answer_error(exchange, 429, 'too many attempts')
                return
            end if
            call session_begin(visit%service%accounts, name, password, token, status)
            if (.not. status%ok()) then
                call answer_status(exchange, status)
                if (status%code == STD_ERR_DENIED) exchange%status = 401
                return
            end if
            call guard_forgive(guard, 'address '//visit%address)
            call guard_forgive(guard, 'name '//name)
        end associate
        call set_cookie(visit%service, exchange, token)
        call field(exchange, 'next', goal)
        if (len(goal) > 0 .and. index(adjustl(exchange%body), '{') /= 1) then
            ! a form without a script, and only to a page of this service
            if (.not. is_own_path(goal)) goal = '/'
            call exchange%set('Location', goal)
            exchange%status = 303
        else
            call answer_json(exchange, '{}')
        end if
    end subroutine page_login

    pure logical function is_own_path(path)
        !! Browsers read "//host" and "/\host" as another site.
        character(len=*), intent(in) :: path

        is_own_path = path(1:1) == '/' .and. scan(path, '\'//achar(9)//achar(10)//achar(13)) == 0
        if (is_own_path .and. len(path) > 1) is_own_path = path(2:2) /= '/'
    end function is_own_path

    subroutine page_logout(visit, exchange)
        type(visit_t), intent(inout) :: visit
        type(exchange_t), intent(inout) :: exchange

        if (len(visit%token) > 0) call session_end(visit%service%accounts, visit%token)
        call set_cookie(visit%service, exchange, '')
        call answer_json(exchange, '{}')
    end subroutine page_logout

    subroutine page_me(visit, exchange)
        !! {"name":"ann","roles":"admin reader"}, with empty texts for nobody.
        type(visit_t), intent(inout) :: visit
        type(exchange_t), intent(inout) :: exchange

        call answer_json(exchange, '{"name":"'//visit%who%name//'","roles":"'//trim(adjustl(visit%who%roles))//'"}')
    end subroutine page_me

    subroutine page_accept(visit, exchange)
        !! With the token of an invitation, a name and a password.
        type(visit_t), intent(inout) :: visit
        type(exchange_t), intent(inout) :: exchange
        character(len=:), allocatable :: token, name, password
        type(status_t) :: status

        if (.not. guard_allows(visit%service%guard, 'address '//visit%address, 10, 30.0)) then
            call answer_error(exchange, 429, 'too many attempts')
            return
        end if
        call field(exchange, 'token', token)
        call field(exchange, 'name', name)
        call field(exchange, 'password', password)
        call account_accept(visit%service%accounts, token, name, password, status)
        if (status%ok()) call guard_forgive(visit%service%guard, 'address '//visit%address)
        call answer_status(exchange, status)
    end subroutine page_accept

    subroutine page_password(visit, exchange)
        type(visit_t), intent(inout) :: visit
        type(exchange_t), intent(inout) :: exchange
        character(len=:), allocatable :: old, new
        type(status_t) :: status

        if (.not. guard_allows(visit%service%guard, 'password '//visit%who%name, 10, 30.0)) then
            call answer_error(exchange, 429, 'too many attempts')
            return
        end if
        call field(exchange, 'old', old)
        call field(exchange, 'new', new)
        call account_set_password(visit%service%accounts, visit%who%name, old, new, visit%token, status)
        call answer_status(exchange, status)
    end subroutine page_password

    ! keys. A key cannot make others, else one that was stolen would live on in them

    subroutine page_keys(visit, exchange)
        type(visit_t), intent(inout) :: visit
        type(exchange_t), intent(inout) :: exchange
        character(len=:), allocatable :: json

        call keys_json(visit%service%accounts, visit%who%name, json)
        call answer_json(exchange, json)
    end subroutine page_keys

    subroutine page_new_key(visit, exchange)
        !! The answer has the key, which nobody can see again.
        type(visit_t), intent(inout) :: visit
        type(exchange_t), intent(inout) :: exchange
        character(len=:), allocatable :: label, roles
        character(len=TOKEN_LENGTH) :: token
        type(status_t) :: status

        if (.not. is_person(visit, exchange)) return
        call field(exchange, 'label', label)
        call field(exchange, 'roles', roles)
        call key_make(visit%service%accounts, visit%who%name, label, roles, token, status)
        call answer_status(exchange, status)
        if (status%ok()) exchange%content = '{"key":"'//token//'"}'
    end subroutine page_new_key

    subroutine page_drop_key(visit, exchange)
        type(visit_t), intent(inout) :: visit
        type(exchange_t), intent(inout) :: exchange
        type(status_t) :: status

        if (.not. is_person(visit, exchange)) return
        call key_remove(visit%service%accounts, visit%who%name, visit%rest, status)
        call answer_status(exchange, status)
    end subroutine page_drop_key

    logical function is_person(visit, exchange)
        type(visit_t), intent(in) :: visit
        type(exchange_t), intent(inout) :: exchange

        is_person = len(visit%token) > 0
        if (.not. is_person) call answer_error(exchange, 403, 'only with a login')
    end function is_person

    ! administration

    subroutine page_users(visit, exchange)
        type(visit_t), intent(inout) :: visit
        type(exchange_t), intent(inout) :: exchange
        character(len=:), allocatable :: json

        call users_json(visit%service%accounts, json)
        call answer_json(exchange, json)
    end subroutine page_users

    subroutine page_change_user(visit, exchange)
        !! /api/users/ann with new roles, or with "disabled" as "yes" or "no".
        type(visit_t), intent(inout) :: visit
        type(exchange_t), intent(inout) :: exchange
        character(len=:), allocatable :: roles, disabled
        type(status_t) :: status

        if (.not. is_person(visit, exchange)) return
        call field(exchange, 'roles', roles)
        call field(exchange, 'disabled', disabled)
        if (disabled == 'yes' .or. disabled == 'no') then
            call account_set_disabled(visit%service%accounts, visit%rest, disabled == 'yes', status)
        else
            call account_set_roles(visit%service%accounts, visit%rest, roles, status)
        end if
        call answer_status(exchange, status)
    end subroutine page_change_user

    subroutine page_drop_user(visit, exchange)
        type(visit_t), intent(inout) :: visit
        type(exchange_t), intent(inout) :: exchange
        type(status_t) :: status

        if (.not. is_person(visit, exchange)) return
        call account_remove(visit%service%accounts, visit%rest, status)
        call answer_status(exchange, status)
    end subroutine page_drop_user

    subroutine page_invitations(visit, exchange)
        type(visit_t), intent(inout) :: visit
        type(exchange_t), intent(inout) :: exchange
        character(len=:), allocatable :: json

        call invitations_json(visit%service%accounts, json)
        call answer_json(exchange, json)
    end subroutine page_invitations

    subroutine page_invite(visit, exchange)
        !! For a week. With "user" it lets this user choose a new password.
        type(visit_t), intent(inout) :: visit
        type(exchange_t), intent(inout) :: exchange
        character(len=:), allocatable :: roles, user
        character(len=TOKEN_LENGTH) :: token
        type(status_t) :: status

        if (.not. is_person(visit, exchange)) return
        call field(exchange, 'roles', roles)
        call field(exchange, 'user', user)
        if (len(user) > 0) then
            call account_invite(visit%service%accounts, '', int(7*DAY, int64), token, status, user=user)
        else
            call account_invite(visit%service%accounts, roles, int(7*DAY, int64), token, status)
        end if
        call answer_status(exchange, status)
        if (status%ok()) exchange%content = '{"token":"'//token//'"}'
    end subroutine page_invite

    ! numbers

    subroutine page_counters(visit, exchange)
        type(visit_t), intent(inout) :: visit
        type(exchange_t), intent(inout) :: exchange
        character(len=:), allocatable :: json

        call counters_json(visit%service%counters, json)
        call answer_json(exchange, json)
    end subroutine page_counters

    subroutine page_history(visit, exchange)
        !! /api/counters/pages, or with ?step=60 the last day by minutes.
        type(visit_t), intent(inout) :: visit
        type(exchange_t), intent(inout) :: exchange
        character(len=:), allocatable :: json, step
        logical :: is_there

        call exchange%query('step', step)
        call counter_history_json(visit%service%counters, visit%rest, step == '60', json, is_there)
        if (is_there) then
            call answer_json(exchange, json)
        else
            call answer_error(exchange, 404, 'no such counter')
        end if
    end subroutine page_history

    subroutine page_live(visit, exchange)
        !! Server-sent events: "counters" once in a second, and "event".
        type(visit_t), intent(inout) :: visit
        type(exchange_t), intent(inout) :: exchange
        character(len=:), allocatable :: json
        character(len=1), parameter :: NL = new_line('a')

        call counters_json(visit%service%counters, json)
        exchange%channel = 'live'
        exchange%content = 'event: counters'//NL//'data: '//json//NL//NL
    end subroutine page_live

    subroutine page_events(visit, exchange)
        !! The last ones, the newest first: [{"time":1798000000,"text":"started"}]
        type(visit_t), intent(inout) :: visit
        type(exchange_t), intent(inout) :: exchange
        type(builder_t) :: text
        integer :: k

        call text%add('[')
        associate (service => visit%service)
            call lock_take(service%lock)
            do k = service%n_events, max(1, service%n_events - EVENTS_KEPT + 1), -1
                associate (event => service%events(modulo(k, EVENTS_KEPT)))
                    if (text%n > 1) call text%add(',')
                    call text%add('{')
                    call add_number(text, 'time', event%time)
                    call add_text(text, 'text', event%text)
                    call text%add('}')
                end associate
            end do
            call lock_give(service%lock)
        end associate
        call text%add(']')
        call answer_json(exchange, text%buf(:text%n))
    end subroutine page_events

end module dat_serve_accounts
