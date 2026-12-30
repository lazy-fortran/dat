module part_cases
    !! Guard, claims, counters, background work and settings.
    use, intrinsic :: iso_c_binding, only: c_f_pointer, c_loc, c_ptr
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_parallel, only: background_start, background_t, background_wait
    use fortstd_status, only: status_t
    use fortstd_system, only: file_write_all, folder_create_temporary, folder_remove_tree, time_sleep, time_steady
    use fortstd_test, only: test_assert, test_suite_exit, test_suite_init, test_suite_summary, test_suite_t
    use dat_claims
    use dat_counters
    use dat_guard
    use dat_settings
    use dat_vault, only: memory_vault_t
    use dat_work
    implicit none

    integer(int64), parameter :: SECOND = 1000000000
    type(test_suite_t) :: suite
    type(status_t) :: status

    type :: shared_t
        type(claims_t) :: claims
        type(counters_t) :: counters
        integer :: place = 0
        integer(int64) :: highest(8) = 0
    end type shared_t

    type :: member_t
        type(shared_t), pointer :: shared => null()
        integer :: number = 0
    end type member_t

    type :: busy_t
        integer :: steps = 0
        integer(int64) :: worked = 0
        logical :: has_more = .true.
    end type busy_t

contains

    subroutine check(is_right, what)
        logical, intent(in) :: is_right
        character(len=*), intent(in) :: what

        call test_assert(suite, is_right, what)
    end subroutine check

    subroutine attempts()
        type(guard_t), allocatable :: guard
        integer :: k, n

        allocate (guard)
        n = 0
        do k = 1, 10
            if (guard_allows(guard, 'a', 5, 0.1)) n = n + 1
        end do
        call check(n == 5, 'five attempts and no more')
        call check(guard_allows(guard, 'b', 5, 0.1), 'somebody else is not concerned')
        call time_sleep(SECOND/4)
        call check(guard_allows(guard, 'a', 5, 0.1), 'after a pause one more')
        call check(guard_allows(guard, 'a', 5, 0.1), 'or two')
        call check(.not. guard_allows(guard, 'a', 5, 0.1), 'but not three')
        call guard_forgive(guard, 'a')
        call check(guard_allows(guard, 'a', 5, 0.1), 'a right one does not count')
    end subroutine attempts

    subroutine claims_of_one()
        type(memory_vault_t), target :: vault
        type(claims_t) :: claims, later
        integer(int64) :: first, second_one, other, wait
        logical :: is_held

        call claims_open(claims, vault, status, longest=1)
        call claim_take(claims, 'a.example', 1, first, wait, status)
        call check(first > 0 .and. status%ok(), 'a claim')
        call claim_take(claims, 'a.example', 1, other, wait, status)
        call check(other == 0 .and. wait > 0 .and. wait <= SECOND, 'only one at a time')
        call claim_take(claims, 'b.example', 1, other, wait, status)
        call check(other > first, 'numbers grow')
        call time_sleep(6*SECOND/10)
        call claim_extend(claims, 'a.example', first, 1, is_held)
        call check(is_held, 'extended')
        call time_sleep(6*SECOND/10)
        call check(claim_holds(claims, 'a.example', first) .and. .not. claim_holds(claims, 'b.example', other), &
            'one holds, one has ended')
        call claim_take(claims, 'b.example', 1, second_one, wait, status)
        call check(second_one > other .and. .not. claim_holds(claims, 'b.example', other), 'a late owner is refused')
        call claim_extend(claims, 'b.example', other, 1, is_held)
        call check(.not. is_held, 'and cannot extend')
        call claim_end(claims, 'b.example', other)
        call check(claim_holds(claims, 'b.example', second_one), 'or end that of another')
        call claim_end(claims, 'b.example', second_one)
        call check(.not. claim_holds(claims, 'b.example', second_one), 'given back')
        call claims_open(later, vault, status, longest=1)
        call claim_take(later, 'a.example', 1, other, wait, status)
        call check(other == 0 .and. wait > 0, 'after a start nobody gets a claim that may still be held')
        call time_sleep(11*SECOND/10)
        call claim_take(later, 'a.example', 1, other, wait, status)
        call check(other > second_one, 'and the numbers go on')
        call time_sleep(11*SECOND/10)
        call claims_keep(later)
        call check(claims_held(later) == 0, 'nothing is kept')
        vault%is_failing = .true.
        do wait = 1, 1100000
            call claim_take(later, 'x', 0, other, first, status)
            if (other == 0) exit
        end do
        call check(.not. status%ok() .and. other == 0, 'no number that the vault does not know')
    end subroutine claims_of_one

    subroutine by_threads()
        type(memory_vault_t), target :: vault
        type(shared_t), pointer :: shared
        type(member_t), target :: members(8)
        type(background_t) :: threads(8)
        character(len=:), allocatable :: json
        integer :: k
        logical :: is_there

        allocate (shared)
        call claims_open(shared%claims, vault, status)
        shared%place = counter_new(shared%counters, 'claims', COUNTER)
        k = counter_new(shared%counters, 'height', GAUGE)
        call counter_set(shared%counters, k, 7_int64)
        call counters_tick(shared%counters)
        do k = 1, 8
            members(k)%shared => shared
            members(k)%number = k
            call background_start(threads(k), take_and_give, c_loc(members(k)), status)
        end do
        do k = 1, 8
            call background_wait(threads(k))
        end do
        call check(counter_value(shared%counters, shared%place) == 8000, 'eight threads count')
        call check(maxval(shared%highest) == 8000, 'and no number is given twice')
        call counters_tick(shared%counters)
        call counters_json(shared%counters, json)
        call check(json == '{"claims":{"value":8000,"rate":8000.0},"height":{"value":7}}', 'as JSON '//json)
        call counter_history_json(shared%counters, 'claims', .false., json, is_there)
        call check(json == '{"step":1,"values":[ 0,8000]}' .and. is_there, 'the last seconds '//json)
        call counter_history_json(shared%counters, 'claim', .false., json, is_there)
        call check(.not. is_there, 'no such counter')
        do k = 1, 58
            call counters_tick(shared%counters)
        end do
        call counters_json(shared%counters, json)
        call check(index(json, '"rate":0.0') > 0, 'nothing happens any more '//json)
        call counter_history_json(shared%counters, 'claims', .true., json, is_there)
        call check(json == '{"step":60,"values":[8000]}', 'the last minutes '//json)
        deallocate (shared)
        allocate (shared)
        shared%place = counter_new(shared%counters, 'claims', COUNTER)
        call counter_set(shared%counters, shared%place, 500_int64)
        call counters_tick(shared%counters)
        call counters_json(shared%counters, json)
        call check(json == '{"claims":{"value":500,"rate":0.0}}', 'what was there before the start is no rate '//json)
        deallocate (shared)
    end subroutine by_threads

    recursive subroutine take_and_give(context)
        !! Whoever holds the only name is alone, so nothing else guards
        !! `highest`.
        type(c_ptr), intent(in) :: context
        type(member_t), pointer :: member
        type(status_t) :: own
        integer(int64) :: number, wait
        integer :: n

        call c_f_pointer(context, member)
        associate (shared => member%shared)
            n = 0
            do while (n < 1000)
                call claim_take(shared%claims, 'the only one', 10, number, wait, own)
                if (number == 0) cycle
                if (number <= maxval(shared%highest)) error stop 'a number that is too small'
                shared%highest(member%number) = number
                call claim_end(shared%claims, 'the only one', number)
                call counter_add(shared%counters, shared%place, 1_int64)
                n = n + 1
            end do
        end associate
    end subroutine take_and_give

    subroutine budget()
        !! A fifth of the time, or a tenth under pressure.
        type(work_t), target :: work
        type(busy_t), target :: busy
        integer(int64) :: before

        call work_start(work, be_busy, c_loc(busy), status, share=0.2)
        call time_sleep(SECOND)
        call work_stop(work)
        call check(busy%worked > SECOND/8 .and. busy%worked < SECOND/3, 'a share of the time')
        busy = busy_t(has_more=.false.)
        call work_start(work, be_busy, c_loc(busy), status)
        call time_sleep(SECOND/5)
        call check(busy%steps == 1, 'nothing to do')
        call work_ring(work)
        call time_sleep(SECOND/5)
        call check(busy%steps == 2, 'until it rings')
        before = time_steady()
        call work_stop(work)
        call check(time_steady() - before < SECOND/2, 'a stop does not wait')
    end subroutine budget

    recursive subroutine be_busy(context, thread, has_more)
        type(c_ptr), intent(in) :: context
        integer, intent(in) :: thread
        logical, intent(out) :: has_more
        type(busy_t), pointer :: busy
        integer(int64) :: began

        call c_f_pointer(context, busy)
        began = time_steady()
        if (busy%has_more) call time_sleep(thread*SECOND/200)
        busy%worked = busy%worked + time_steady() - began
        busy%steps = busy%steps + 1
        has_more = busy%has_more
    end subroutine be_busy

    subroutine from_a_file()
        type(settings_t) :: settings
        character(len=:), allocatable :: folder, value
        character(len=1), parameter :: NL = new_line('a')

        call folder_create_temporary('dat-settings-', folder, status)
        call file_write_all(folder//'/a', '# all'//NL//NL//' port= 81 '//achar(13)//NL//'name =a = b'//NL// &
            'proxy = yes'//NL//'port = 82', status)
        call settings_read(settings, folder//'/a', status)
        call check(status%ok() .and. setting_number(settings, 'port', 1_int64, 1_int64, 100_int64) == 82, 'a number')
        call setting_text(settings, 'name', '', value)
        call check(value == 'a = b', 'a text with a sign')
        call check(.not. setting_flag(settings, 'other', .false.), 'the usual value')
        call settings_check(settings, status)
        call check(.not. status%ok() .and. index(status%message, 'proxy') > 0, 'a name that nobody knows')
        call check(setting_flag(settings, 'proxy', .false.), 'a flag')
        call settings_check(settings, status)
        call check(status%ok(), 'all are known')
        call check(setting_number(settings, 'port', 5_int64, 1_int64, 9_int64) == 5, 'too large')
        call settings_check(settings, status)
        call check(.not. status%ok(), 'which is told')
        call file_write_all(folder//'/b', 'x = 1'//NL//'port 81', status)
        call settings_read(settings, folder//'/b', status)
        call check(index(status%message, 'line 2') > 0, 'the line of a mistake')
        call folder_remove_tree(folder, status)
    end subroutine from_a_file

end module part_cases

program test_parts
    use part_cases

    call test_suite_init(suite, 'parts of a service')
    call attempts()
    call claims_of_one()
    call by_threads()
    call budget()
    call from_a_file()
    call test_suite_summary(suite)
    call test_suite_exit(suite)
end program test_parts
