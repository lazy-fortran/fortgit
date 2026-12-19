program test_app
    !! fortgit on a scratch repository, driven by keys through the headless
    !! backend; git itself checks the outcome.
    use fortui
    use fortui_backend_headless, only: headless_backend_t
    use fortui_testing, only: ui_inject_key, ui_inject_text, ui_inject_press, ui_node_text, &
        ui_node_rect
    use fortui_input, only: MOD_CTRL, KEY_NONE
    use fortgit_app
    implicit none
    integer :: fails = 0, stat, code
    real :: x, y, w, h
    character(:), allocatable :: dir, out

    dir = scratch_repo()
    call ui_init(headless_backend_t(), 1200, 800, 'fortgit test', stat=stat)
    call check(app_open(dir), 'the scratch directory is a repository')
    call settle()

    call check(index(ui_node_text('main/p6/status'), ' → main') > 0, &
        '[1] Status shows repository → branch, as lazygit does')
    out = ui_node_text('main/p1/files')
    call check(index(out, ' M a.txt') > 0, 'a modified file is listed unstaged')
    call check(index(out, '?? b.txt') > 0, 'an untracked file is listed')
    call check(index(ui_node_text('main/p5/detail'), '+second') > 0, &
        'the detail shows the diff of the selected file')

    ! The keys dialog lies inside the window although the panels fill it.
    call press('?')
    call settle()
    call check(ui_node_rect('help/close', x, y, w, h), 'the keys dialog opens')
    call check(x > 0.0 .and. y > 0.0 .and. x + w < 1200.0 .and. y + h < 800.0, &
        'the keys dialog lies inside the window')
    call ui_inject_key(KEY_ESCAPE)
    call settle()

    ! Space stages the selected file (a.txt comes first).
    ! c right after Space opens the commit dialog although git add still runs.
    call ui_inject_key(KEY_SPACE)
    call frame()
    call press('c')
    call frame()
    call check(ui_node_rect('commit/message', x, y, w, h), 'c while staging opens the dialog')
    call settle()
    call git([character(16) :: 'diff', '--cached', '--name-only'], out)
    call check(out == 'a.txt' // achar(10), 'Space stages the file')
    call check(index(ui_node_text('main/p1/files'), 'M  a.txt') > 0, 'the list shows it staged')

    ! mod+s (Ctrl+S here) commits the message typed.
    call ui_inject_text('Second line in a')
    call settle()
    call ui_inject_press(KEY_NONE, ichar('s'), MOD_CTRL)
    call settle()
    call git([character(16) :: 'log', '-1', '--format=%s'], out)
    call check(out == 'Second line in a' // achar(10), 'the dialog commits the message')
    call check(index(ui_node_text('main/p3/commits'), 'Second line in a') > 0, &
        'the new commit is listed first')

    ! 3 then n: a new branch from the current one.
    call press('3')
    call settle()
    call press('n')
    call settle()
    call ui_inject_text('topic')
    call settle()
    call ui_inject_key(KEY_ENTER)
    call settle()
    call git([character(16) :: 'branch', '--show-current'], out)
    call check(out == 'topic' // achar(10), 'n creates and checks out a branch')
    call check(index(ui_node_text('main/p2/branches'), '* topic') > 0, 'the list marks it current')

    ! One Escape closes a dialog although its field has the focus.
    call press('n')
    call settle()
    call ui_inject_text('other')
    call settle()
    call ui_inject_key(KEY_ESCAPE)
    call settle()
    call check(.not. ui_node_rect('input/name', x, y, w, h), 'Escape closes the dialog at once')
    call git([character(16) :: 'branch', '--list', 'other'], out)
    call check(len(out) == 0, 'and creates no branch')

    ! A failed command shows all git said, not a line of it.
    call press('P')
    call settle()
    call check(index(ui_node_text('failure/output'), 'push destination') > 0, &
        'a failed push shows its reason')
    call ui_inject_key(KEY_ESCAPE)
    call settle()
    call check(.not. ui_node_rect('failure/output', x, y, w, h), 'Escape closes the report')

    ! 4: the commits; the detail shows the selected one.
    call press('4')
    call settle()
    call check(index(ui_node_text('main/p5/detail'), 'Second line in a') > 0, &
        'the detail shows the selected commit')

    ! / filters the focused list; an empty filter shows all again.
    call press('/')
    call settle()
    call ui_inject_text('second')
    call settle()
    call ui_inject_key(KEY_ENTER)
    call settle()
    out = ui_node_text('main/p3/commits')
    call check(index(out, 'Second line in a') > 0 .and. index(out, 'first') == 0, &
        'a filter keeps the matching commits only')
    call check(index(ui_node_text('main/p5/detail'), 'Second line in a') > 0, &
        'the detail follows the filtered selection')
    call press('/')
    call settle()
    call ui_inject_key(KEY_END)
    call ui_inject_key(KEY_BACKSPACE)
    call ui_inject_key(KEY_BACKSPACE)
    call ui_inject_key(KEY_BACKSPACE)
    call ui_inject_key(KEY_BACKSPACE)
    call ui_inject_key(KEY_BACKSPACE)
    call ui_inject_key(KEY_BACKSPACE)
    call settle()
    call ui_inject_key(KEY_ENTER)
    call settle()
    call check(index(ui_node_text('main/p3/commits'), 'first') > 0, &
        'an empty filter shows every commit again')

    ! d discards a file only the index has: it goes.
    call execute_command_line('cd ' // dir // ' && printf "x\n" > c.txt && git add c.txt')
    call press('2')
    call press('r')
    call settle()
    call press('/')
    call settle()
    call ui_inject_text('c.txt')
    call settle()
    call ui_inject_key(KEY_ENTER)
    call settle()
    call press('d')
    call settle()
    call press('y')
    call settle()
    call git([character(16) :: 'status', '--porcelain', '--', 'c.txt'], out)
    call check(len(out) == 0, 'd discards a new file in the index')

    ! [1] Status as lazygit shows it, against a bare remote.
    call shell('git init -q --bare ' // dir // '.git && git remote add origin ' // dir // &
        '.git && git push -q -u origin topic')
    call check(index(status(), '✓ ') == 1, 'in step with the upstream: a tick')
    call shell('git commit -q --allow-empty -m ahead')
    call check(index(status(), '↑1 ') == 1, 'one commit ahead: ↑1')
    call shell('git push -q origin --delete topic')
    call check(index(status(), '(upstream gone) ') == 1, 'a deleted upstream is gone')
    call shell('git config branch.topic.remote https://example.invalid/x.git')
    call check(index(status(), '? ') == 1, 'a remote git has no ref of: ?')
    call shell('git config --unset branch.topic.remote && git config --unset branch.topic.merge' // &
        ' && git checkout -q -b side && printf "s\n" > s.txt && git add s.txt && git commit -q -m s' // &
        ' && git checkout -q topic && git merge -q --no-commit --no-ff side')
    call check(index(status(), '(merging) ') == 1, 'a merge in progress: (merging)')
    call check(index(status(), ' → topic') > 0, 'then repository → branch')
    call shell('git merge --abort')
    call shell('git checkout -q --detach')
    call check(index(status(), '(HEAD detached at ') > 0, 'a detached HEAD as git describes it')
    call shell('git checkout -q topic')

    call app_close()
    call ui_shutdown()
    call execute_command_line('rm -rf ' // dir, exitstat=code)
    if (fails > 0) error stop 'fortgit app tests failed'
    print '(a)', 'fortgit app tests passed'

contains

    subroutine settle()
        !! Frames until every git command ended, and two more for their results.
        double precision :: t0
        integer :: k
        t0 = ui_time()
        do k = 1, 2000
            call ui_frame_begin()
            call app_frame()
            call ui_present()
            if (.not. app_busy() .and. k > 3) exit
            if (ui_time() - t0 > 20d0) exit
        end do
        do k = 1, 2
            call ui_frame_begin()
            call app_frame()
            call ui_present()
        end do
    end subroutine settle

    subroutine frame()
        call ui_frame_begin()
        call app_frame()
        call ui_present()
    end subroutine frame

    subroutine shell(command)
        !! A command in the scratch repository.
        character(*), intent(in) :: command
        call execute_command_line('cd ' // dir // ' && ' // command, exitstat=code)
        call check(code == 0, 'scratch: ' // command)
    end subroutine shell

    function status() result(line)
        !! [1] Status after a refresh.
        character(:), allocatable :: line
        call press('r')
        call settle()
        line = ui_node_text('main/p6/status')
    end function status

    subroutine press(c)
        character, intent(in) :: c
        call ui_inject_text(c)
    end subroutine press

    subroutine git(args, out)
        character(*), intent(in) :: args(:)
        character(:), allocatable, intent(out) :: out
        integer :: k, code
        character(len=256) :: all(size(args) + 1)
        all(1) = 'git'
        do k = 1, size(args)
            all(k + 1) = args(k)
        end do
        call process_run(all, out, code, cwd=dir)
    end subroutine git

    function scratch_repo() result(path)
        character(:), allocatable :: path
        character(len=256) :: tmp
        integer :: code, n
        call get_environment_variable('TMPDIR', tmp, n)
        if (n == 0) tmp = '/tmp'
        path = trim(tmp) // '/fortgit-test-' // ui_str(int(mod(ui_time() * 1d6, 1d9)))
        call execute_command_line('set -e; mkdir -p ' // path // '; cd ' // path // &
            '; git init -q -b main; git config user.name T; git config user.email t@example.org;' // &
            ' git config core.hooksPath /dev/null; git config commit.gpgsign false;' // &
            ' printf "first\n" > a.txt; git add a.txt; git commit -q -m first;' // &
            ' printf "first\nsecond\n" > a.txt; printf "new\n" > b.txt', exitstat=code)
        call check(code == 0, 'the scratch repository is set up')
    end function scratch_repo

    subroutine check(ok, what)
        logical, intent(in) :: ok
        character(*), intent(in) :: what
        if (.not. ok) then
            fails = fails + 1
            print '(a)', 'FAIL ' // what
        end if
    end subroutine check

end program test_app
