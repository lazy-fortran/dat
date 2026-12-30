module serve_cases
    !! A service in this program, and a client in a thread of its own.
    use, intrinsic :: iso_c_binding, only: c_null_ptr, c_ptr
    use, intrinsic :: iso_fortran_env, only: int64
    use dat_accounts, only: account_accept, account_invite
    use dat_secrets, only: password_cost, TOKEN_LENGTH
    use dat_serve
    use dat_settings, only: settings_read, settings_t
    use dat_vault, only: memory_vault_t
    use fortstd_status, only: status_t
    use fortstd_system, only: file_write_all, folder_create_temporary, folder_remove_tree, time_sleep
    use fortstd_test, only: test_assert, test_suite_exit, test_suite_init, test_suite_summary, test_suite_t
    use fortweb_fetch
    use fortweb_hub, only: hub_numbers, web_delay, web_numbers_t
    implicit none

    integer(int64), parameter :: SECOND = 1000000000
    character(len=*), parameter :: GOOD = 'correct horse battery'
    type(test_suite_t), save :: suite
    type(service_t), target, save :: service
    type(memory_vault_t), target, save :: vault
    type(web_fetcher_t), save :: fetcher
    type(fetch_answer_t), save :: answer
    character(len=:), allocatable, save :: cookie, key, origin, forwarded

contains

    subroutine check(is_right, what)
        logical, intent(in) :: is_right
        character(len=*), intent(in) :: what

        call test_assert(suite, is_right, what)
    end subroutine check

    subroutine ask(method, path, code, body)
        !! With the cookie, the key, the origin and the address that are set.
        character(len=*), intent(in) :: method, path
        integer, intent(out) :: code
        character(len=*), intent(in), optional :: body
        type(fetch_request_t) :: request
        character(len=6) :: port
        logical :: found

        write (port, '(i0)') service%hub%port
        request%url = 'http://127.0.0.1:'//trim(port)//path
        request%method = method
        if (allocated(cookie)) call request%set('Cookie', 'a=b; '//cookie//'; c=d')
        if (allocated(key)) call request%set('Authorization', 'Bearer '//key)
        if (allocated(origin)) call request%set('Origin', origin)
        if (allocated(forwarded)) call request%set('X-Forwarded-For', forwarded)
        if (present(body)) request%body = body
        call fetch_start(fetcher, request)
        call fetch_next(fetcher, answer, found, 10*SECOND)
        code = answer%code
        if (.not. allocated(answer%body)) answer%body = ''
    end subroutine ask

    subroutine login(name, password, code)
        character(len=*), intent(in) :: name, password
        integer, intent(out) :: code
        character(len=:), allocatable :: text

        if (allocated(cookie)) deallocate (cookie)
        call ask('POST', '/api/login', code, '{"name":"'//name//'","password":"'//password//'"}')
        call answer%header('Set-Cookie', text)
        if (code == 200) cookie = text(:index(text, ';') - 1)
        if (code == 200) call check(index(text, '; HttpOnly; SameSite=Lax') > 0, 'no script sees the session')
    end subroutine login

    ! pages of the program

    subroutine page_echo(visit, exchange)
        type(visit_t), intent(inout) :: visit
        type(exchange_t), intent(inout) :: exchange

        call exchange%reply(200, 'text/plain', visit%who%name//' '//visit%rest//' '//visit%address)
    end subroutine page_echo

    subroutine page_slow(visit, exchange)
        type(visit_t), intent(inout) :: visit
        type(exchange_t), intent(inout) :: exchange

        call time_sleep(SECOND)
        call page_echo(visit, exchange)
    end subroutine page_slow

    subroutine open_service()
        type(settings_t) :: settings
        type(status_t) :: status
        character(len=TOKEN_LENGTH) :: token
        character(len=:), allocatable :: folder
        integer :: code

        call folder_create_temporary('dat-serve-', folder, status)
        call file_write_all(folder//'/settings', 'port = 0'//new_line('a')//'proxy = yes'//new_line('a')//'data = '//folder, status)
        call settings_read(settings, folder//'/settings', status)
        call serve_page(service, 'GET', '/echo/*', page_echo)
        call serve_page(service, 'GET', '/echo/reader', page_echo, role='reader')
        call serve_page(service, 'GET', '/slow', page_slow, in_worker=.true.)
        call serve_page(service, 'GET', '/bulk', page_slow, in_worker=.true., is_bulk=.true.)
        call serve_page(service, 'POST', '/upload', page_echo, role='writer', most_body=10000000_int64)
        call serve_open(service, 'test', '1', settings, status, vault=vault)
        call check(status%ok(), 'opened')
        call folder_remove_tree(folder, status)
        call fetch_open(fetcher, status, lookups=1)
        call ask('GET', '/health', code)
        call check(code == 200 .and. index(answer%body, '"status":"starting"') > 0, 'health while it starts')
        call ask('GET', '/ready', code)
        call check(code == 503, 'not ready')
        call ask('GET', '/echo/x', code)
        call check(code == 503, 'and no pages')
        call account_invite(service%accounts, 'admin', 100_int64, token, status)
        call account_accept(service%accounts, token, 'ann', GOOD, status)
    end subroutine open_service

    recursive subroutine client(context)
        type(c_ptr), intent(in) :: context
        integer :: code, k

        associate (unused => context); end associate
        do k = 1, 100
            call ask('GET', '/ready', code)
            if (code == 200) exit
            call time_sleep(SECOND/50)
        end do
        call check(code == 200, 'ready')
        call visitors()
        call people()
        call programs()
        call administration()
        call numbers()
        call guessing()
        call serve_stop(service)
        call ask('GET', '/slow', code)
        call check(code == 200 .and. answer%is_whole, 'who has asked before the end gets the answer')
    end subroutine client

    subroutine visitors()
        integer :: code

        call ask('GET', '/echo/a%20b', code)
        call check(code == 200 .and. answer%body == ' a b 127.0.0.1', 'a page for all')
        call ask('GET', '/nothing', code)
        call check(code == 404, 'no such page')
        call ask('DELETE', '/echo/x', code)
        call check(code == 405, 'no such method')
        call ask('GET', '/echo/reader', code)
        call check(code == 401, 'a page for some')
        call ask('GET', '/api/users', code)
        call check(code == 401, 'accounts are not for all')
        call ask('POST', '/upload', code, repeat('x', 5000000))
        call check(code == 401, 'nor is a long upload')
        forwarded = '1.2.3.4, 5.6.7.8'
        call ask('GET', '/echo/x', code)
        call check(answer%body == ' x 5.6.7.8', 'the address that the proxy tells')
        deallocate (forwarded)
    end subroutine visitors

    subroutine people()
        integer :: code

        call login('ann', 'wrong password', code)
        call check(code == 401, 'wrong password')
        call login('ann', GOOD, code)
        call check(code == 200, 'login')
        call ask('GET', '/api/me', code)
        call check(answer%body == '{"name":"ann","roles":"admin"}', 'who I am')
        call ask('GET', '/echo/reader', code)
        call check(code == 403, 'an administrator is no reader')
        origin = 'https://evil.example'
        call ask('POST', '/api/logout', code, '')
        call check(code == 403, 'another site cannot do anything')
        origin = 'null'
        call ask('POST', '/api/logout', code, '')
        call check(code == 403, 'nor one without a name')
        call ask('GET', '/api/me', code)
        call check(code == 200, 'reading does no harm')
        origin = 'http://127.0.0.1:'//port_text()
        call ask('POST', '/api/logout', code, '')
        call check(code == 200, 'this site may')
        deallocate (origin)
        call ask('GET', '/api/users', code)
        call check(code == 401, 'logged out')
        call ask('POST', '/api/login', code, 'name=ann&password=correct+horse+battery&next=%2F%2Fevil.example')
        call check(code == 303 .and. index(answer%head_text, 'Location: /'//achar(13)) > 0, 'a form leads to no other site')
        call login('ann', GOOD, code)
    end subroutine people

    function port_text()
        character(len=5) :: port_text

        write (port_text, '(i5)') service%hub%port
    end function port_text

    subroutine programs()
        character(len=:), allocatable :: session
        integer :: code

        call ask('POST', '/api/keys', code, '{"label":"a \"crawler\"","roles":"admin reader"}')
        call check(code == 200, 'a key')
        session = cookie
        deallocate (cookie)
        key = answer%body(index(answer%body, ':"') + 2:len(answer%body) - 2)
        call ask('GET', '/api/users', code)
        call check(code == 200, 'opens what its owner may see')
        call ask('GET', '/echo/reader', code)
        call check(code == 403, 'and no more')
        call ask('POST', '/api/keys', code, '{"label":"another","roles":"admin"}')
        call check(code == 403, 'but makes no other keys')
        key = repeat('0', 64)
        call ask('GET', '/api/users', code)
        call check(code == 401, 'a key that nobody has')
        deallocate (key)
        cookie = session
        call ask('GET', '/api/keys', code)
        call check(index(answer%body, '"label":"a \"crawler\""') > 0, 'list of keys')
        call ask('DELETE', '/api/keys/'//answer%body(9:24), code)
        call ask('GET', '/api/keys', code)
        call check(answer%body == '[]', 'removed')
    end subroutine programs

    subroutine administration()
        character(len=:), allocatable :: session, token
        integer :: code

        call ask('POST', '/api/invitations', code, 'roles=reader+writer')
        call check(code == 200, 'an invitation')
        token = answer%body(index(answer%body, ':"') + 2:len(answer%body) - 2)
        call ask('POST', '/api/accept', code, 'token='//token//'&name=bob&password='//'bobs password')
        call check(code == 200, 'accepted')
        session = cookie
        call login('bob', 'bobs password', code)
        call ask('GET', '/echo/reader', code)
        call check(code == 200 .and. answer%body == 'bob  127.0.0.1', 'another user')
        call ask('GET', '/api/users', code)
        call check(code == 403, 'who is no administrator')
        call ask('POST', '/upload', code, repeat('x', 5000000))
        call check(code == 200, 'a long upload')
        call ask('POST', '/upload', code, repeat('x', 10000001))
        call check(code == 413, 'and one that is too long')
        token = cookie
        cookie = session
        call ask('POST', '/api/users/bob', code, '{"disabled":"yes"}')
        call check(code == 200, 'disabled')
        call ask('DELETE', '/api/users/ann', code)
        call check(code == 403, 'the last administrator stays')
        call ask('POST', '/api/users/carl', code, 'roles=x')
        call check(code == 404, 'nobody of this name')
        cookie = token
        call ask('GET', '/echo/reader', code)
        call check(code == 401, 'and out at once')
        cookie = session
        vault%is_failing = .true.
        call ask('POST', '/api/users/bob', code, 'roles=reader')
        call check(code == 500, 'a change that is not stored is told')
        vault%is_failing = .false.
    end subroutine administration

    subroutine numbers()
        integer :: code

        call ask('GET', '/api/counters', code)
        call check(index(answer%body, '"requests":{"value":') > 0, 'counters')
        call ask('GET', '/api/counters/requests', code)
        call check(code == 200 .and. index(answer%body, '{"step":1,"values":[') == 1, 'with their history')
        call serve_event(service, 'something <new>')
        call ask('GET', '/api/events', code)
        call check(index(answer%body, '"text":"something <new>"') > 0, 'events')
        call live()
        call check(slowest_of('/bulk') < SECOND/2, 'a page in bulk makes no delay')
        call check(slowest_of('/slow') >= SECOND, 'another one does')
    end subroutine numbers

    integer(int64) function slowest_of(path)
        !! Nanoseconds, as the work in the background sees it.
        character(len=*), intent(in) :: path
        type(web_numbers_t) :: before, after
        integer :: code

        call hub_numbers(service%hub, before)
        call ask('GET', path, code)
        call check(code == 200, path)
        call time_sleep(SECOND/5)
        call hub_numbers(service%hub, after)
        after%delays = after%delays - before%delays
        slowest_of = web_delay(after, 1.0)
    end function slowest_of

    subroutine live()
        !! The stream has no end, so its beginning has to do.
        type(fetch_request_t) :: request
        type(fetch_answer_t) :: stream
        type(fetch_limits_t) :: limits
        type(web_fetcher_t) :: own
        type(status_t) :: status
        logical :: found

        limits%whole = 5*SECOND/2
        call fetch_open(own, status, limits, lookups=1)
        request%url = 'http://127.0.0.1:'//adjustl(port_text())//'/api/live'
        call request%set('Cookie', cookie)
        call fetch_start(own, request)
        call fetch_next(own, stream, found, 5*SECOND)
        call check(index(stream%body, 'event: counters') == 1, 'live numbers')
        call check(index(stream%body(20:), 'event: counters') > 0, 'that go on')
        call fetch_close(own)
    end subroutine live

    subroutine guessing()
        integer :: code, k

        do k = 1, 12
            call login('ann', 'wrong password', code)
            if (code /= 401) exit
        end do
        call check(code == 429 .and. k > 5, 'an end to guessing')
        forwarded = '9.9.9.9'
        call login('ann', GOOD, code)
        call check(code == 200, 'but the owner comes in from elsewhere')
        deallocate (forwarded)
    end subroutine guessing

end module serve_cases

program test_serve
    use serve_cases
    use fortstd_parallel, only: background_start, background_t, background_wait
    type(background_t) :: thread
    type(status_t) :: status, ignored

    call test_suite_init(suite, 'service')
    call password_cost(1024, 1)
    call open_service()
    call background_start(thread, client, c_null_ptr, ignored)
    call serve_run(service, status)
    call background_wait(thread)
    call check(status%ok(), 'a clean end')
    call fetch_close(fetcher)
    call test_suite_summary(suite)
    call test_suite_exit(suite)
end program test_serve
