module fortgit_parse
    !! What git prints, as values: the working tree status (porcelain v2 with
    !! NUL separators), branches, the log, stashes and diff lines. Pure
    !! functions of the text, so they are tested without a repository.
    use fortui, only: UI_TONE_NORMAL, UI_TONE_ADDED, UI_TONE_REMOVED, UI_TONE_HUNK, &
        UI_TONE_MUTED, UI_TONE_ACCENT, UI_TONE_STRONG
    implicit none
    private

    character, parameter :: NUL = achar(0), LF = achar(10)

    type, public :: str_t
        character(:), allocatable :: s
    end type str_t

    type, public :: file_t
        character(:), allocatable :: path
        !> Index and work tree state: porcelain letters, " " for unchanged,
        !! "?" for untracked.
        character :: x = ' ', y = ' '
        logical :: conflict = .false.
    end type file_t

    type, public :: status_t
        character(:), allocatable :: head, upstream
        integer :: ahead = 0, behind = 0
        !> An upstream git names without counts: its branch is gone.
        logical :: gone = .false.
        type(file_t), allocatable :: files(:)
    end type status_t

    type, public :: branch_t
        character(:), allocatable :: name, track, date
        !> The upstream ref; empty for a remote git has fetched no ref of.
        character(:), allocatable :: upstream
        logical :: current = .false.
    end type branch_t

    type, public :: commit_t
        character(:), allocatable :: hash, author, date, subject, refs
    end type commit_t

    type, public :: stash_t
        character(:), allocatable :: ref, subject
    end type stash_t

    public :: split, parse_status, parse_branches, parse_log, parse_stashes, diff_tone
    public :: staged, unstaged, NUL, LF

contains

    function split(text, sep) result(parts)
        !! The pieces of `text` between separators; a trailing separator ends
        !! the last piece instead of starting an empty one.
        character(*), intent(in) :: text
        character, intent(in) :: sep
        type(str_t), allocatable :: parts(:)
        integer :: k, n, start, count

        count = 0
        do k = 1, len(text)
            if (text(k:k) == sep) count = count + 1
        end do
        if (len(text) > 0) then
            if (text(len(text):len(text)) /= sep) count = count + 1
        end if
        allocate(parts(count))
        n = 0
        start = 1
        do k = 1, len(text)
            if (text(k:k) == sep) then
                n = n + 1
                parts(n)%s = text(start:k - 1)
                start = k + 1
            end if
        end do
        if (start <= len(text)) then
            n = n + 1
            parts(n)%s = text(start:)
        end if
    end function split

    function after_fields(record, n) result(rest)
        !! What follows the first `n` space-separated fields of `record`.
        character(*), intent(in) :: record
        integer, intent(in) :: n
        character(:), allocatable :: rest
        integer :: k, seen
        seen = 0
        rest = ""
        do k = 1, len(record)
            if (record(k:k) == ' ') then
                seen = seen + 1
                if (seen == n) then
                    rest = record(k + 1:)
                    return
                end if
            end if
        end do
    end function after_fields

    function parse_status(text) result(st)
        !! `git status --porcelain=v2 --branch -z`.
        character(*), intent(in) :: text
        type(status_t) :: st
        type(str_t), allocatable :: rec(:)
        type(file_t), allocatable :: files(:)
        integer :: k, n, a, b, ios
        logical :: counted
        character(:), allocatable :: r

        rec = split(text, NUL)
        allocate(files(size(rec)))
        st%head = ""
        st%upstream = ""
        counted = .false.
        n = 0
        k = 0
        do while (k < size(rec))
            k = k + 1
            r = rec(k)%s
            if (len(r) < 2) cycle
            select case (r(1:1))
            case ('#')
                if (index(r, '# branch.head ') == 1) st%head = r(15:)
                if (index(r, '# branch.upstream ') == 1) st%upstream = r(19:)
                if (index(r, '# branch.ab ') == 1) counted = .true.
                if (index(r, '# branch.ab ') == 1) then
                    read(r(13:), *, iostat=ios) a, b
                    if (ios == 0) then
                        st%ahead = abs(a)
                        st%behind = abs(b)
                    end if
                end if
            case ('1')
                n = n + 1
                call entry(files(n), r(3:3), r(4:4), after_fields(r, 8))
            case ('2')
                n = n + 1
                call entry(files(n), r(3:3), r(4:4), after_fields(r, 9))
                ! The original path follows as its own record.
                k = k + 1
            case ('u')
                n = n + 1
                call entry(files(n), r(3:3), r(4:4), after_fields(r, 10))
                files(n)%conflict = .true.
            case ('?')
                n = n + 1
                call entry(files(n), '?', '?', r(3:))
            end select
        end do
        st%gone = len(st%upstream) > 0 .and. .not. counted
        st%files = files(1:n)
    contains
        subroutine entry(f, x, y, path)
            type(file_t), intent(out) :: f
            character, intent(in) :: x, y
            character(*), intent(in) :: path
            f%x = merge(' ', x, x == '.')
            f%y = merge(' ', y, y == '.')
            f%path = path
        end subroutine entry
    end function parse_status

    logical function staged(f)
        !! Changes of `f` in the index.
        type(file_t), intent(in) :: f
        staged = f%x /= ' ' .and. f%x /= '?' .and. .not. f%conflict
    end function staged

    logical function unstaged(f)
        !! Changes of `f` in the work tree that are not staged, or untracked.
        type(file_t), intent(in) :: f
        unstaged = f%y /= ' ' .or. f%conflict
    end function unstaged

    function parse_branches(text) result(list)
        !! `git branch --format=%(HEAD)%00%(refname:short)%00
        !! %(upstream:track,nobracket)%00%(committerdate:relative)%00%(upstream)`;
        !! a detached HEAD is "(HEAD detached at …)".
        character(*), intent(in) :: text
        type(branch_t), allocatable :: list(:)
        type(str_t), allocatable :: lines(:), f(:)
        integer :: k, n
        lines = split(text, LF)
        allocate(list(size(lines)))
        n = 0
        do k = 1, size(lines)
            f = split(lines(k)%s // NUL, NUL)
            if (size(f) < 4) cycle
            n = n + 1
            list(n)%current = f(1)%s == '*'
            list(n)%name = f(2)%s
            list(n)%track = f(3)%s
            list(n)%date = f(4)%s
            list(n)%upstream = ''
            if (size(f) >= 5) list(n)%upstream = f(5)%s
        end do
        list = list(1:n)
    end function parse_branches

    function parse_log(text) result(list)
        !! `git log --format=%h%x00%an%x00%ar%x00%s%x00%D`.
        character(*), intent(in) :: text
        type(commit_t), allocatable :: list(:)
        type(str_t), allocatable :: lines(:), f(:)
        integer :: k, n
        lines = split(text, LF)
        allocate(list(size(lines)))
        n = 0
        do k = 1, size(lines)
            f = split(lines(k)%s // NUL, NUL)
            if (size(f) < 5) cycle
            n = n + 1
            list(n)%hash = f(1)%s
            list(n)%author = f(2)%s
            list(n)%date = f(3)%s
            list(n)%subject = f(4)%s
            list(n)%refs = f(5)%s
        end do
        list = list(1:n)
    end function parse_log

    function parse_stashes(text) result(list)
        !! `git stash list --format=%gd%x00%s`.
        character(*), intent(in) :: text
        type(stash_t), allocatable :: list(:)
        type(str_t), allocatable :: lines(:), f(:)
        integer :: k, n
        lines = split(text, LF)
        allocate(list(size(lines)))
        n = 0
        do k = 1, size(lines)
            f = split(lines(k)%s // NUL, NUL)
            if (size(f) < 2) cycle
            n = n + 1
            list(n)%ref = f(1)%s
            list(n)%subject = f(2)%s
        end do
        list = list(1:n)
    end function parse_stashes

    pure integer function diff_tone(line) result(tone)
        !! The tone of a line of `git diff`, `git show` or `git log` output.
        character(*), intent(in) :: line
        tone = UI_TONE_NORMAL
        if (len(line) == 0) return
        if (starts(line, 'diff --git') .or. starts(line, '+++ ') .or. &
            starts(line, '--- ')) then
            tone = UI_TONE_STRONG
        else if (starts(line, 'index ') .or. starts(line, 'new file') .or. &
            starts(line, 'deleted file') .or. starts(line, 'similarity') .or. &
            starts(line, 'rename ') .or. starts(line, 'Author:') .or. &
            starts(line, 'AuthorDate:') .or. starts(line, 'Commit:') .or. &
            starts(line, 'CommitDate:') .or. starts(line, 'Date:') .or. &
            starts(line, 'Merge:')) then
            tone = UI_TONE_MUTED
        else if (starts(line, 'commit ')) then
            tone = UI_TONE_ACCENT
        else if (starts(line, '@@')) then
            tone = UI_TONE_HUNK
        else if (line(1:1) == '+') then
            tone = UI_TONE_ADDED
        else if (line(1:1) == '-') then
            tone = UI_TONE_REMOVED
        end if
    contains
        pure logical function starts(s, p)
            character(*), intent(in) :: s, p
            starts = .false.
            if (len(s) >= len(p)) starts = s(1:len(p)) == p
        end function starts
    end function diff_tone

end module fortgit_parse
