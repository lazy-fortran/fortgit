program test_parse
    !! Parsing of git output as git prints it (formats from git-status(1),
    !! git-for-each-ref(1), git-log(1) and git-stash(1)).
    use fortui, only: UI_TONE_ADDED, UI_TONE_REMOVED, UI_TONE_HUNK, UI_TONE_NORMAL, &
        UI_TONE_STRONG, UI_TONE_ACCENT
    use fortgit_parse
    implicit none
    integer :: fails = 0
    type(status_t) :: st
    type(branch_t), allocatable :: br(:)
    type(commit_t), allocatable :: log(:)
    type(stash_t), allocatable :: stashes(:)
    type(str_t), allocatable :: parts(:)

    parts = split('a' // LF // 'b c' // LF, LF)
    call check(size(parts) == 2 .and. parts(2)%s == 'b c', 'split ends at a trailing separator')
    parts = split('', LF)
    call check(size(parts) == 0, 'nothing splits into no pieces')

    st = parse_status( &
        '# branch.oid 0123456789abcdef0123456789abcdef01234567' // NUL // &
        '# branch.head main' // NUL // &
        '# branch.upstream origin/main' // NUL // &
        '# branch.ab +2 -1' // NUL // &
        '1 M. N... 100644 100644 100644 aaaaaaa bbbbbbb src/a b.f90' // NUL // &
        '1 .M N... 100644 100644 100644 aaaaaaa aaaaaaa README.md' // NUL // &
        '2 R. N... 100644 100644 100644 aaaaaaa aaaaaaa R100 new.f90' // NUL // 'old.f90' // NUL // &
        'u UU N... 100644 100644 100644 100644 aaaaaaa bbbbbbb ccccccc both.c' // NUL // &
        '? notes.txt' // NUL)
    call check(st%head == 'main' .and. st%upstream == 'origin/main', 'branch and upstream')
    call check(st%ahead == 2 .and. st%behind == 1, 'ahead and behind')
    call check(size(st%files) == 5, 'five entries, the rename once')
    call check(st%files(1)%path == 'src/a b.f90' .and. st%files(1)%x == 'M' .and. &
        st%files(1)%y == ' ', 'a staged change with a space in its path')
    call check(staged(st%files(1)) .and. .not. unstaged(st%files(1)), 'staged only')
    call check(unstaged(st%files(2)) .and. .not. staged(st%files(2)), 'unstaged only')
    call check(st%files(3)%path == 'new.f90' .and. st%files(3)%x == 'R', 'a rename has its new path')
    call check(st%files(4)%conflict .and. st%files(4)%path == 'both.c', 'a conflict')
    call check(st%files(5)%x == '?' .and. st%files(5)%path == 'notes.txt', 'an untracked file')
    call check(.not. st%gone, 'an upstream with counts is there')
    st = parse_status('# branch.head topic' // NUL // '# branch.upstream origin/topic' // NUL)
    call check(st%gone .and. st%ahead == 0, 'an upstream without counts is gone')

    br = parse_branches('*' // NUL // 'main' // NUL // 'ahead 2' // NUL // '2 hours ago' // LF // &
        ' ' // NUL // 'topic/x' // NUL // '' // NUL // '3 days ago' // LF)
    call check(size(br) == 2, 'two branches')
    call check(br(1)%current .and. br(1)%name == 'main' .and. br(1)%track == 'ahead 2', &
        'the current branch and its tracking')
    call check(.not. br(2)%current .and. br(2)%track == '' .and. br(2)%date == '3 days ago', &
        'a branch without upstream')

    log = parse_log('a88c887' // NUL // 'Ann' // NUL // '5 minutes ago' // NUL // &
        'Canvas paths' // NUL // 'HEAD -> main, origin/main' // LF // &
        '16a03d2' // NUL // 'Bo' // NUL // '1 day ago' // NUL // 'Runs' // NUL // '' // LF)
    call check(size(log) == 2 .and. log(1)%hash == 'a88c887' .and. &
        log(1)%refs == 'HEAD -> main, origin/main', 'commits with refs')
    call check(log(2)%subject == 'Runs' .and. log(2)%refs == '', 'a commit without refs')

    stashes = parse_stashes('stash@{0}' // NUL // 'WIP on main: a88c887 Canvas' // LF)
    call check(size(stashes) == 1 .and. stashes(1)%ref == 'stash@{0}', 'a stash')

    call check(diff_tone('+added') == UI_TONE_ADDED, 'an added line')
    call check(diff_tone('-removed') == UI_TONE_REMOVED, 'a removed line')
    call check(diff_tone('@@ -1,3 +1,4 @@ f') == UI_TONE_HUNK, 'a hunk header')
    call check(diff_tone('+++ b/a.f90') == UI_TONE_STRONG, 'a file header is not an addition')
    call check(diff_tone('commit a88c887') == UI_TONE_ACCENT, 'a commit line')
    call check(diff_tone(' context') == UI_TONE_NORMAL, 'context')

    if (fails > 0) error stop 'parse tests failed'
    print '(a)', 'fortgit parse tests passed'

contains

    subroutine check(ok, what)
        logical, intent(in) :: ok
        character(*), intent(in) :: what
        if (.not. ok) then
            fails = fails + 1
            print '(a)', 'FAIL ' // what
        end if
    end subroutine check

end program test_parse
