module fortgit_app
    !! The git client: five panels (files, branches, commits, stashes and the
    !! detail of the selection) composed in every frame from the state below,
    !! which git commands refresh asynchronously. Keys act on the panel with
    !! the keyboard focus; long commands show their progress and never block a
    !! frame.
    use fortui
    use fortgit_parse
    implicit none
    private

    public :: app_open, app_frame, app_busy, app_close, app_repo

    integer, parameter :: IX_FILES = 1, IX_BRANCHES = 2, IX_COMMITS = 3, IX_STASH = 4, &
        IX_DETAIL = 5, IX_STATUS = 6
    integer, parameter :: ARG = 2048, LINE = 512, LOG_PAGE = 300
    character(len=8), parameter :: PANEL_ID(6) = [character(8) :: 'files', 'branches', &
        'commits', 'stash', 'detail', 'status']
    character(len=14), parameter :: PANEL_NAME(6) = [character(14) :: 'Files', &
        'Local branches', 'Commits', 'Stash', 'Detail', 'Status']
    ! The keys of the panels, as lazygit numbers them: 1 the status, 0 the main view.
    character(len=1), parameter :: PANEL_KEY(6) = ['2', '3', '4', '5', '0', '1']
    ! lazygit's spinner and the operations its status line shows.
    character(len=*), parameter :: SPINNER(4) = [character(9) :: '●∙∙', '∙●∙', '∙∙●', '∙●∙']

    character(:), allocatable :: repo, editor, gitdir
    type(status_t) :: st
    type(branch_t), allocatable :: branches(:)
    type(commit_t), allocatable :: commits(:)
    type(stash_t), allocatable :: stashes(:)

    ! What the lists show: one item per entry, its tone, its toned lead.
    type :: view_t
        character(len=LINE), allocatable :: items(:)
        integer, allocatable :: tones(:), lead(:), lead_tones(:)
        !> The entry of each row: all entries, or those the filter keeps.
        integer, allocatable :: idx(:)
        integer :: sel = 1
        character(:), allocatable :: filter
    end type view_t
    type(view_t) :: views(6)

    integer :: panel = IX_FILES, log_limit = LOG_PAGE
    type(process_t) :: p_status, p_branches, p_log, p_stash, p_detail, p_action, p_config
    ! The branches' configured remotes, as `git config --get-regexp` lists them.
    character(:), allocatable :: remotes
    character(:), allocatable :: shown_detail, wanted_detail, detail_title
    ! The coloured runs of the status line (lazygit: branch status, tree state).
    integer :: status_ends(2) = 0, status_tones(2) = 0
    character(:), allocatable :: action_label, after_action, action_failed
    logical :: focus_pending = .true., started = .false.

    ! Dialogs: help, commit message, a line of input, a confirmation, what a
    ! failed command said.
    integer, parameter :: NONE = 0, HELP = 1, COMMIT = 2, INPUT = 3, CONFIRM = 4, FAILURE = 5
    integer :: dialog = NONE
    ! What a line of input is for: a new branch or a filter of a list.
    integer, parameter :: FOR_BRANCH = 1, FOR_FILTER = 2
    integer :: input_for = FOR_BRANCH, filter_panel = IX_FILES
    logical :: dialog_opened = .false.
    character(:), allocatable :: message, input_text, input_title, confirm_text, failure_text
    character(len=ARG), allocatable :: pending(:)
    double precision :: next_refresh = 0d0

contains

    ! --- start and stop ------------------------------------------------------------

    logical function app_open(dir) result(ok)
        !! Find the repository that contains `dir`; the first frame loads it.
        character(*), intent(in) :: dir
        character(:), allocatable :: out
        integer :: code, n
        call process_run([character(ARG) :: 'git', 'rev-parse', '--show-toplevel'], out, code, &
            cwd=dir)
        ok = code == 0
        if (.not. ok) return
        n = len(out)
        if (n > 0) then
            if (out(n:n) == LF) n = n - 1
        end if
        repo = out(1:n)
        call process_run([character(ARG) :: 'git', 'rev-parse', '--absolute-git-dir'], out, code, &
            cwd=repo)
        n = len(out)
        if (n > 0) then
            if (out(n:n) == LF) n = n - 1
        end if
        gitdir = out(1:n)
        editor = env('GIT_EDITOR', env('VISUAL', env('EDITOR', 'vi')))
        message = ''
        input_text = ''
        shown_detail = ''
        wanted_detail = ''
        detail_title = 'Detail'
        action_label = ''
        after_action = ''
        allocate(branches(0), commits(0), stashes(0))
        allocate(st%files(0))
        call rebuild_views()
        started = .false.
    end function app_open

    function app_repo() result(path)
        character(:), allocatable :: path
        path = repo
    end function app_repo

    subroutine app_close()
        call process_cancel(p_status)
        call process_cancel(p_branches)
        call process_cancel(p_log)
        call process_cancel(p_stash)
        call process_cancel(p_config)
        call process_cancel(p_detail)
        call process_cancel(p_action)
    end subroutine app_close

    logical function app_busy()
        !! A git command still runs (tests wait for this).
        app_busy = any([p_status%status, p_branches%status, p_log%status, p_stash%status, &
            p_detail%status, p_action%status, p_config%status] == PROCESS_RUNNING)
    end function app_busy

    ! --- one frame -----------------------------------------------------------------

    subroutine app_frame()
        !! Compose the whole interface once; the caller brackets it with
        !! ui_frame_begin and ui_present.
        real :: w, h, left, gap
        type(ui_backend_caps_t) :: caps

        if (.not. started) then
            ! The first commands start in a frame, where the host can wake us.
            started = .true.
            call refresh()
        end if
        call collect()
        if (ui_time() >= next_refresh .and. p_action%status /= PROCESS_RUNNING) then
            call refresh_status()
            next_refresh = ui_time() + 5d0
        end if
        if (next_refresh > 0d0) call ui_wake_after(real(max(0.1d0, next_refresh - ui_time())))
        call focused_panel()
        if (dialog == NONE) call keys()
        call want_detail()

        call ui_window_size(w, h)
        caps = ui_backend_capabilities()
        left = max(240.0, min(0.42 * w, 640.0))
        call status_line()
        gap = merge(8.0, 0.0, caps%graphical)
        call ui_available(w, h)
        call split_begin('main', first=left, gap=gap)
        call column_begin(gap=gap)
        ! [1] Status: one line, as in lazygit.
        call group_begin('p6', title(IX_STATUS), height=merge(80.0, 48.0, caps%graphical))
        if (list_box(PANEL_ID(IX_STATUS), views(IX_STATUS)%items, views(IX_STATUS)%sel, &
            run_ends=reshape(status_ends, [2, 1]), run_tones=reshape(status_tones, [2, 1]))) &
            continue
        call group_end()
        call lists(h - merge(80.0, 48.0, caps%graphical) - 4.0 * gap)
        call column_end()
        call split_next()
        call group_begin('p5', detail_title)
        if (list_box(PANEL_ID(IX_DETAIL), views(IX_DETAIL)%items, views(IX_DETAIL)%sel, &
            tones=views(IX_DETAIL)%tones, style=UI_CODE)) continue
        call group_end()
        call split_end()
        call dialogs()
        if (focus_pending) then
            call ui_focus(PANEL_ID(panel))
            focus_pending = .false.
        end if
    end subroutine app_frame

    subroutine status_line()
        !! lazygit's status (pkg/gui/presentation/status.go): the branch's state
        !! against its upstream, or a cyan operation with the spinner while one
        !! runs; the working tree's state in yellow; then "repository → branch".
        character(:), allocatable :: name, mark, state, branch
        integer :: k, tone, me
        logical :: tracking
        name = repo
        k = index(repo, '/', back=.true.)
        if (k > 0) name = repo(k + 1:)
        me = 0
        do k = 1, size(branches)
            if (branches(k)%current) me = k
        end do
        mark = ''
        tone = UI_TONE_NORMAL
        if (any(action_label == [character(15) :: 'Pushing', 'Pulling', 'Fast-forwarding', &
            'Deleting', 'Fetching', 'Checking out'])) then
            mark = action_label // ' ' // trim(SPINNER(1 + modulo(int(ui_time() * 1000d0 / 180d0), 4)))
            tone = UI_TONE_TYPE
            call ui_wake_after(0.18)
        else if (st%head /= '(detached)' .and. me > 0) then
            ! BranchStatus: only for a branch that tracks a remote (its config
            ! names one).
            tracking = .false.
            if (allocated(remotes)) tracking = index(remotes, LF // 'branch.' // st%head // &
                '.remote ') > 0
            if (tracking) then
                if (st%gone) then
                    mark = '(upstream gone)'
                    tone = UI_TONE_NEGATIVE
                else if (len(branches(me)%upstream) == 0) then
                    mark = '?'
                    tone = UI_TONE_HUNK
                else if (st%ahead == 0 .and. st%behind == 0) then
                    mark = '✓'
                    tone = UI_TONE_POSITIVE
                else
                    if (st%behind > 0) mark = '↓' // ui_str(st%behind)
                    if (st%ahead > 0) mark = mark // '↑' // ui_str(st%ahead)
                    tone = UI_TONE_ATTENTION
                end if
            end if
        end if
        if (len(mark) > 0) mark = mark // ' '
        state = tree_state()
        if (len(state) > 0) state = '(' // state // ') '
        branch = st%head
        if (st%head == '(detached)') then
            ! The branch being rebased, else git's description of the HEAD.
            branch = being_rebased()
            if (len(branch) == 0 .and. me > 0) branch = branches(me)%name
            if (len(branch) == 0) branch = st%head
        end if
        call sized(views(IX_STATUS), 1)
        views(IX_STATUS)%items(1) = mark // state // name // ' → ' // branch
        views(IX_STATUS)%idx = [1]
        status_ends = 0
        status_tones = UI_TONE_NORMAL
        k = 0
        if (len(mark) > 0) then
            k = k + 1
            status_ends(k) = len(mark)
            status_tones(k) = tone
        end if
        if (len(state) > 0) then
            k = k + 1
            status_ends(k) = len(mark) + len(state)
            status_tones(k) = UI_TONE_ATTENTION
        end if
    end subroutine status_line

    function tree_state() result(state)
        !! lazygit's working tree state (pkg/commands/git_commands/status.go),
        !! the one that can be continued or aborted first: reverting,
        !! cherry-picking, merging, applying patches, rebasing; or "".
        character(:), allocatable :: state
        logical :: rebasing, applying
        character(:), allocatable :: todo
        state = ''
        applying = there('rebase-apply/applying')
        rebasing = there('rebase-merge') .or. (there('rebase-apply') .and. .not. applying)
        todo = first_todo()
        if (there('REVERT_HEAD') .or. todo == 'revert') then
            state = 'reverting'
        else if ((there('CHERRY_PICK_HEAD') .and. .not. pick_of_rebase()) .or. todo == 'pick') then
            state = 'cherry-picking'
        else if (there('MERGE_HEAD') .or. there('SQUASH_MSG')) then
            state = 'merging'
        else if (applying) then
            state = 'applying patches'
        else if (rebasing) then
            state = 'rebasing'
        end if
    end function tree_state

    logical function there(name)
        !! A file or directory in the git directory.
        character(*), intent(in) :: name
        inquire(file=gitdir // '/' // name, exist=there)
        if (.not. there) inquire(file=gitdir // '/' // name // '/.', exist=there)
    end function there

    function first_line_of(name) result(l)
        !! The first line of a file in the git directory, or "".
        character(*), intent(in) :: name
        character(:), allocatable :: l
        character(len=1024) :: buf
        integer :: u, ios
        l = ''
        open(newunit=u, file=gitdir // '/' // name, status='old', action='read', iostat=ios)
        if (ios /= 0) return
        read(u, '(a)', iostat=ios) buf
        if (ios == 0) l = trim(buf)
        close(u)
    end function first_line_of

    function first_todo() result(cmd_word)
        !! The command of the first todo of a cherry-pick or revert of several
        !! commits (git's sequencer), or "".
        character(:), allocatable :: cmd_word
        character(len=1024) :: buf
        integer :: u, ios, k
        cmd_word = ''
        open(newunit=u, file=gitdir // '/sequencer/todo', status='old', action='read', iostat=ios)
        if (ios /= 0) return
        do
            read(u, '(a)', iostat=ios) buf
            if (ios /= 0) exit
            buf = adjustl(buf)
            if (len_trim(buf) == 0 .or. buf(1:1) == '#') cycle
            k = index(buf, ' ')
            cmd_word = buf(1:max(0, k - 1))
            if (cmd_word == 'p') cmd_word = 'pick'
            exit
        end do
        close(u)
    end function first_todo

    logical function pick_of_rebase() result(belongs)
        !! Whether CHERRY_PICK_HEAD is a pick of the rebase in progress: its
        !! commit is rebase-merge/stopped-sha or the last todo done.
        character(:), allocatable :: head, stopped, last
        character(len=1024) :: buf
        integer :: u, ios, k
        belongs = .false.
        head = first_line_of('CHERRY_PICK_HEAD')
        stopped = first_line_of('rebase-merge/stopped-sha')
        if (len(stopped) > 0 .and. index(head, stopped) == 1) then
            belongs = .true.
            return
        end if
        last = ''
        open(newunit=u, file=gitdir // '/rebase-merge/done', status='old', action='read', &
            iostat=ios)
        if (ios /= 0) return
        do
            read(u, '(a)', iostat=ios) buf
            if (ios /= 0) exit
            buf = adjustl(buf)
            if (len_trim(buf) > 0 .and. buf(1:1) /= '#') last = trim(buf)
        end do
        close(u)
        k = index(last, ' ')
        if (k == 0) return
        last = adjustl(last(k + 1:))
        k = index(last, ' ')
        if (k > 0) last = last(1:k - 1)
        belongs = len(last) > 0 .and. index(head, last) == 1
    end function pick_of_rebase

    function being_rebased() result(branch)
        !! The branch a rebase in progress rebases, or "".
        character(:), allocatable :: branch
        branch = first_line_of('rebase-merge/head-name')
        if (len(branch) == 0) branch = first_line_of('rebase-apply/head-name')
        if (index(branch, 'refs/heads/') == 1) branch = branch(12:)
    end function being_rebased

    subroutine lists(h)
        !! The four lists in framed groups of the height `h` below the header;
        !! the stash group fills what is left.
        real, intent(in) :: h
        real :: part(3)
        integer :: k
        part = h * [0.28, 0.24, 0.30]
        do k = IX_FILES, IX_STASH
            if (k < IX_STASH) then
                call group_begin('p' // ui_str(k), title(k), height=part(k))
            else
                call group_begin('p' // ui_str(k), title(k))
            end if
            if (list_box(PANEL_ID(k), views(k)%items, views(k)%sel, tones=views(k)%tones, &
                lead=views(k)%lead, lead_tones=views(k)%lead_tones)) continue
            call group_end()
        end do
        if (views(IX_COMMITS)%sel > size(commits) - 20 .and. size(commits) == log_limit .and. &
            p_log%status /= PROCESS_RUNNING) then
            log_limit = log_limit + LOG_PAGE
            call refresh_log()
        end if
    end subroutine lists

    function title(k) result(s)
        integer, intent(in) :: k
        character(:), allocatable :: s
        s = '[' // PANEL_KEY(k) // '] ' // trim(PANEL_NAME(k))
        if (k /= IX_STATUS) s = s // ' ' // ui_str(size(views(k)%items))
        if (allocated(views(k)%filter)) then
            if (len(views(k)%filter) > 0) s = s // ' /' // views(k)%filter
        end if
    end function title

    subroutine focused_panel()
        integer :: k
        do k = IX_FILES, IX_STATUS
            if (ui_has_focus(PANEL_ID(k))) panel = k
        end do
    end subroutine focused_panel

    ! --- keys ----------------------------------------------------------------------

    subroutine keys()
        integer :: k
        character(:), allocatable :: path
        if (ui_shortcut('q', label='Quit')) call ui_request_quit()
        if (ui_shortcut('?', label='Keys')) call open_dialog(HELP)
        do k = IX_FILES, IX_STATUS
            if (ui_shortcut(PANEL_KEY(k))) then
                panel = k
                focus_pending = .true.
            end if
        end do
        if (ui_shortcut('j', repeat=.true.)) call move(1)
        if (ui_shortcut('k', repeat=.true.)) call move(-1)
        if (ui_shortcut('r', label='Refresh')) call refresh()
        if (ui_shortcut('f', label='Fetch')) call action('Fetching', [cmd('git'), &
            cmd('fetch'), cmd('--all'), cmd('--prune')])
        if (ui_shortcut('p', label='Pull')) call action('Pulling', [cmd('git'), cmd('pull')])
        if (ui_shortcut('P', label='Push')) call action('Pushing', [cmd('git'), cmd('push')])
        if (ui_shortcut('c', label='Commit')) then
            ! A git add still running, or the status after it, may stage what
            ! the list does not show yet.
            if (any([(staged(st%files(k)), k = 1, size(st%files))]) .or. &
                p_action%status == PROCESS_RUNNING .or. p_status%status == PROCESS_RUNNING) then
                input_text = ''
                call open_dialog(COMMIT)
            else
                call toast('Nothing staged to commit', tone=UI_TONE_ATTENTION)
            end if
        end if
        if (ui_shortcut('C', label='Commit in editor')) call external([cmd('git'), cmd('commit')])
        if (panel /= IX_DETAIL .and. panel /= IX_STATUS .and. ui_shortcut('/', label='Filter')) then
            filter_panel = panel
            input_for = FOR_FILTER
            input_title = 'Filter ' // trim(PANEL_NAME(panel))
            input_text = ''
            if (allocated(views(panel)%filter)) input_text = views(panel)%filter
            call open_dialog(INPUT)
        end if

        select case (panel)
        case (IX_FILES)
            if (size(st%files) == 0) return
            k = pick(IX_FILES)
            if (k == 0) return
            path = st%files(k)%path
            if (ui_shortcut('Space', label='Stage')) call toggle_stage(k)
            if (ui_shortcut('a', label='Stage all')) call stage_all()
            if (ui_shortcut('e', label='Edit')) call external([words(editor), cmd(path)])
            if (ui_shortcut('d', label='Discard')) then
                confirm_text = 'Discard the changes to ' // path // '?'
                if (st%files(k)%x == '?') then
                    pending = [cmd('git'), cmd('clean'), cmd('-f'), cmd('--'), cmd(path)]
                else if (st%files(k)%x == 'A') then
                    ! HEAD does not have it, so discarding removes it.
                    pending = [cmd('git'), cmd('rm'), cmd('-f'), cmd('-q'), cmd('--'), cmd(path)]
                else
                    pending = [cmd('git'), cmd('checkout'), cmd('HEAD'), cmd('--'), cmd(path)]
                end if
                after_action = 'Discarding'
                call open_dialog(CONFIRM)
            end if
            if (ui_shortcut('s', label='Stash')) call action('Stashing', [cmd('git'), &
                cmd('stash'), cmd('push'), cmd('--include-untracked')])
        case (IX_BRANCHES)
            if (ui_shortcut('n', label='New branch')) then
                input_text = ''
                input_for = FOR_BRANCH
                input_title = 'New branch from ' // st%head
                call open_dialog(INPUT)
            end if
            if (size(branches) == 0) return
            k = pick(IX_BRANCHES)
            if (k == 0) return
            if (ui_shortcut('Space', label='Check out')) call action('Checking out', &
                [cmd('git'), cmd('checkout'), cmd(branches(k)%name)])
            if (ui_shortcut('m', label='Merge')) then
                confirm_text = 'Merge ' // branches(k)%name // ' into ' // st%head // '?'
                pending = [cmd('git'), cmd('merge'), cmd(branches(k)%name)]
                after_action = 'Merging'
                call open_dialog(CONFIRM)
            end if
            if (ui_shortcut('d', label='Delete')) then
                confirm_text = 'Delete the branch ' // branches(k)%name // '?'
                pending = [cmd('git'), cmd('branch'), cmd('-d'), cmd(branches(k)%name)]
                after_action = 'Deleting'
                call open_dialog(CONFIRM)
            end if
        case (IX_COMMITS)
            if (size(commits) == 0) return
            k = pick(IX_COMMITS)
            if (k == 0) return
            if (ui_shortcut('y', label='Copy hash')) then
                call ui_clipboard_set(commits(k)%hash)
                call toast('Copied ' // commits(k)%hash)
            end if
            if (ui_shortcut('A', label='Amend')) then
                confirm_text = 'Amend the last commit with what is staged?'
                pending = [cmd('git'), cmd('commit'), cmd('--amend'), cmd('--no-edit')]
                after_action = 'Amending'
                call open_dialog(CONFIRM)
            end if
        case (IX_STASH)
            if (size(stashes) == 0) return
            k = pick(IX_STASH)
            if (k == 0) return
            if (ui_shortcut('Space', label='Pop')) call action('Popping', [cmd('git'), &
                cmd('stash'), cmd('pop'), cmd(stashes(k)%ref)])
            if (ui_shortcut('d', label='Drop')) then
                confirm_text = 'Drop ' // stashes(k)%ref // '?'
                pending = [cmd('git'), cmd('stash'), cmd('drop'), cmd(stashes(k)%ref)]
                after_action = 'Dropping'
                call open_dialog(CONFIRM)
            end if
        end select
    end subroutine keys

    subroutine move(by)
        integer, intent(in) :: by
        views(panel)%sel = max(1, min(size(views(panel)%items), views(panel)%sel + by))
    end subroutine move

    subroutine toggle_stage(k)
        integer, intent(in) :: k
        if (unstaged(st%files(k))) then
            call action('Staging', [cmd('git'), cmd('add'), cmd('--'), cmd(st%files(k)%path)])
        else
            call action('Unstaging', [cmd('git'), cmd('reset'), cmd('-q'), cmd('--'), &
                cmd(st%files(k)%path)])
        end if
    end subroutine toggle_stage

    subroutine stage_all()
        integer :: k
        if (any([(unstaged(st%files(k)), k = 1, size(st%files))])) then
            call action('Staging all', [cmd('git'), cmd('add'), cmd('-A')])
        else
            call action('Unstaging all', [cmd('git'), cmd('reset'), cmd('-q')])
        end if
    end subroutine stage_all

    ! --- dialogs -------------------------------------------------------------------

    subroutine open_dialog(kind)
        integer, intent(in) :: kind
        dialog = kind
        dialog_opened = .true.
    end subroutine open_dialog

    subroutine close_dialog()
        dialog = NONE
        focus_pending = .true.
    end subroutine close_dialog

    subroutine dialogs()
        logical :: submitted, ok
        select case (dialog)
        case (HELP)
            call modal_begin('help', 'Keys', width=520.0, height=480.0)
            call scroll_text('keys', help_text(), height=350.0)
            ! The key that opened the dialog in this frame does not close it.
            if (button('close', 'Close') .or. ui_shortcut('Escape', label='Cancel')) then
                call close_dialog()
            else if (.not. dialog_opened .and. (ui_shortcut('q') .or. ui_shortcut('?'))) then
                call close_dialog()
            end if
            call modal_end()
        case (COMMIT)
            call modal_begin('commit', 'Commit message', width=560.0, height=300.0)
            ok = text_input('message', input_text, placeholder='Summary, a blank line, details', &
                lines=6)
            call row_begin(gap=8.0)
            submitted = button('ok', 'Commit', emphasis=UI_EMPHASIS_PRIMARY, &
                enabled=len_trim(input_text) > 0) .or. ui_shortcut('mod+s', label='Commit')
            if (button('cancel', 'Cancel') .or. ui_shortcut('Escape', label='Cancel')) &
                call close_dialog()
            call row_end()
            if (dialog_opened) call ui_focus('message')
            call modal_end()
            if (submitted .and. len_trim(input_text) > 0) then
                call action('Committing', [cmd('git'), cmd('commit'), cmd('-F'), cmd('-')], &
                    input=input_text)
                call close_dialog()
            end if
        case (INPUT)
            call modal_begin('input', input_title, width=420.0, height=140.0)
            ok = text_input('name', input_text, placeholder=merge('Name     ', 'Text kept', &
                input_for == FOR_BRANCH), submitted=submitted)
            call row_begin(gap=8.0)
            submitted = button('ok', merge('Create', 'Filter', input_for == FOR_BRANCH), &
                emphasis=UI_EMPHASIS_PRIMARY, enabled=len_trim(input_text) > 0 .or. &
                input_for == FOR_FILTER) .or. submitted
            if (button('cancel', 'Cancel') .or. ui_shortcut('Escape', label='Cancel')) &
                call close_dialog()
            call row_end()
            if (dialog_opened) call ui_focus('name')
            call modal_end()
            if (submitted .and. input_for == FOR_FILTER) then
                views(filter_panel)%filter = trim(input_text)
                views(filter_panel)%sel = 1
                call rebuild_views()
                call close_dialog()
            else if (submitted .and. len_trim(input_text) > 0) then
                call action('Creating branch', [cmd('git'), cmd('checkout'), cmd('-b'), &
                    cmd(trim(input_text))])
                call close_dialog()
            end if
        case (CONFIRM)
            call modal_begin('confirm', 'Confirm', width=460.0, height=150.0)
            call text(confirm_text)
            call row_begin(gap=8.0)
            ok = button('yes', 'Yes', emphasis=UI_EMPHASIS_PRIMARY) .or. ui_shortcut('y')
            if (button('no', 'No') .or. ui_shortcut('Escape', label='Cancel') .or. &
                ui_shortcut('n')) call close_dialog()
            call row_end()
            if (dialog_opened) call ui_focus('yes')
            call modal_end()
            if (ok .and. dialog == CONFIRM) then
                call action(after_action, pending)
                call close_dialog()
            end if
        case (FAILURE)
            call modal_begin('failure', action_failed, width=640.0, height=360.0)
            call scroll_text('output', failure_text, height=220.0)
            if (button('close', 'Close', emphasis=UI_EMPHASIS_PRIMARY) .or. &
                ui_shortcut('Escape', label='Close') .or. ui_shortcut('Enter')) call close_dialog()
            if (dialog_opened) call ui_focus('close')
            call modal_end()
        end select
        if (dialog /= NONE) dialog_opened = .false.
    end subroutine dialogs

    function help_text() result(s)
        character(:), allocatable :: s
        s = 'Everywhere' // LF // &
            '  1-5  panel        0    main view     j/k  down/up' // LF // &
            '  r    refresh      f    fetch         p    pull       P  push' // LF // &
            '  c    commit       C    commit in $EDITOR' // LF // &
            '  /    filter the list (empty: all)' // LF // &
            '  ?    keys         q    quit' // LF // LF // &
            'Files' // LF // &
            '  Space  stage/unstage    a  stage/unstage all' // LF // &
            '  e      edit in $EDITOR  d  discard    s  stash' // LF // LF // &
            'Branches' // LF // &
            '  Space  check out   n  new   m  merge here   d  delete' // LF // LF // &
            'Commits' // LF // &
            '  y  copy hash   A  amend with what is staged' // LF // LF // &
            'Stash' // LF // &
            '  Space  pop   d  drop' // LF
    end function help_text

    ! --- git -----------------------------------------------------------------------

    pure function cmd(s) result(a)
        character(*), intent(in) :: s
        character(len=ARG) :: a
        a = s
    end function cmd

    function words(s) result(a)
        !! The words of a command line such as "code --wait".
        character(*), intent(in) :: s
        character(len=ARG), allocatable :: a(:)
        type(str_t), allocatable :: parts(:)
        integer :: k, n
        parts = split(trim(s), ' ')
        allocate(a(size(parts)))
        n = 0
        do k = 1, size(parts)
            if (len(parts(k)%s) == 0) cycle
            n = n + 1
            a(n) = parts(k)%s
        end do
        a = a(1:n)
    end function words

    subroutine action(label, args, input)
        !! Run a command that changes the repository, then refresh.
        character(*), intent(in) :: label
        character(len=ARG), intent(in) :: args(:)
        character(*), intent(in), optional :: input
        if (p_action%status == PROCESS_RUNNING) then
            call toast(action_label // ' is still running', tone=UI_TONE_ATTENTION)
            return
        end if
        action_label = label
        call process_start(p_action, args, cwd=repo, input=input)
        if (p_action%status == PROCESS_FAILED) then
            call toast(p_action%message, tone=UI_TONE_NEGATIVE)
            action_label = ''
        end if
    end subroutine action

    subroutine external(args)
        !! A program that takes over the terminal (an editor, git commit).
        character(len=ARG), intent(in) :: args(:)
        integer :: code
        call ui_run_external(args, code, cwd=repo)
        if (code == 127) call toast('Cannot start ' // trim(args(1)), tone=UI_TONE_NEGATIVE)
        call refresh()
    end subroutine external

    subroutine refresh()
        call refresh_status()
        call process_start(p_branches, [cmd('git'), cmd('branch'), &
            cmd('--sort=-committerdate'), cmd('--format=%(HEAD)%00%(refname:short)%00' // &
            '%(upstream:track,nobracket)%00%(committerdate:relative)%00%(upstream)')], &
            cwd=repo)
        call process_start(p_config, [cmd('git'), cmd('config'), cmd('--get-regexp'), &
            cmd('^branch\..*\.remote$')], cwd=repo)
        call refresh_log()
        call process_start(p_stash, [cmd('git'), cmd('stash'), cmd('list'), &
            cmd('--format=%gd%x00%s')], cwd=repo)
        shown_detail = ''
    end subroutine refresh

    subroutine refresh_status()
        if (p_status%status == PROCESS_RUNNING) return
        call process_start(p_status, [cmd('git'), cmd('status'), cmd('--porcelain=v2'), &
            cmd('--branch'), cmd('-z'), cmd('--untracked-files=all')], cwd=repo)
    end subroutine refresh_status

    subroutine refresh_log()
        call process_start(p_log, [cmd('git'), cmd('log'), cmd('-n'), cmd(ui_str(log_limit)), &
            cmd('--format=%h%x00%an%x00%ar%x00%s%x00%D')], cwd=repo)
    end subroutine refresh_log

    subroutine collect()
        !! Take the results of commands that ended.
        character(:), allocatable :: first
        if (process_poll(p_status)) then
            if (p_status%exit_code == 0) then
                st = parse_status(p_status%output)
                call rebuild_views()
            end if
        end if
        if (process_poll(p_branches)) then
            if (p_branches%exit_code == 0) branches = parse_branches(p_branches%output)
            call rebuild_views()
        end if
        if (process_poll(p_log)) then
            ! An empty repository has no log; that is not an error.
            commits = parse_log(p_log%output)
            call rebuild_views()
        end if
        if (process_poll(p_config)) remotes = LF // p_config%output
        if (process_poll(p_stash)) then
            if (p_stash%exit_code == 0) stashes = parse_stashes(p_stash%output)
            call rebuild_views()
        end if
        if (process_poll(p_detail)) call detail_lines(p_detail%output // p_detail%errors)
        if (process_poll(p_action)) then
            if (p_action%exit_code /= 0 .and. dialog == NONE) then
                ! All of it: the first line of git's complaint is rarely the reason.
                action_failed = action_label // ' failed'
                failure_text = trim(p_action%errors // p_action%output)
                call open_dialog(FAILURE)
            else if (p_action%exit_code /= 0) then
                first = first_line(p_action%errors // p_action%output)
                call toast(action_label // ' failed: ' // first, tone=UI_TONE_NEGATIVE, &
                    seconds=8.0)
            else if (index(action_label, 'Push') == 1 .or. index(action_label, 'Pull') == 1 &
                .or. index(action_label, 'Fetch') == 1 .or. index(action_label, 'Commit') == 1) then
                call toast(action_label // ': done', tone=UI_TONE_POSITIVE)
            end if
            action_label = ''
            call refresh()
        end if
    end subroutine collect

    function first_line(s) result(l)
        character(*), intent(in) :: s
        character(:), allocatable :: l
        integer :: k
        k = index(s, LF)
        if (k == 0) then
            l = trim(s)
        else
            l = s(1:k - 1)
        end if
    end function first_line

    subroutine want_detail()
        !! Start the command for what the detail panel should show.
        integer :: k
        character(len=ARG), allocatable :: args(:)
        character(:), allocatable :: key
        key = ''
        select case (panel)
        case (IX_FILES)
            k = pick(IX_FILES)
            if (size(st%files) == 0) then
                key = 'clean'
                detail_title = 'Working tree clean: HEAD'
                args = [cmd('git'), cmd('show'), cmd('--no-color'), cmd('--stat'), &
                    cmd('--format=fuller'), cmd('HEAD')]
            else if (k > 0) then
                ! Whether HEAD is known decides the command, so it is part of the key.
                key = 'f' // st%files(k)%x // st%files(k)%y // merge('h', ' ', &
                    size(commits) > 0) // st%files(k)%path
                detail_title = st%files(k)%path
                if (st%files(k)%x == '?') then
                    args = [cmd('git'), cmd('diff'), cmd('--no-color'), cmd('--no-index'), &
                        cmd('--'), cmd('/dev/null'), cmd(st%files(k)%path)]
                else if (size(commits) > 0) then
                    ! Staged and unstaged together: the view stays while git add runs.
                    args = [cmd('git'), cmd('diff'), cmd('--no-color'), cmd('HEAD'), cmd('--'), &
                        cmd(st%files(k)%path)]
                else
                    args = [cmd('git'), cmd('diff'), cmd('--no-color'), cmd('--cached'), &
                        cmd('--'), cmd(st%files(k)%path)]
                end if
            end if
        case (IX_BRANCHES)
            k = pick(IX_BRANCHES)
            if (k > 0) then
                key = 'b' // branches(k)%name
                detail_title = 'Log of ' // branches(k)%name
                args = [cmd('git'), cmd('log'), cmd('--graph'), cmd('--no-color'), &
                    cmd('--format=%h %s  (%an, %ar)'), cmd('-n'), cmd('300'), &
                    cmd(branches(k)%name)]
            end if
        case (IX_COMMITS)
            k = pick(IX_COMMITS)
            if (k > 0) then
                key = 'c' // commits(k)%hash
                detail_title = 'Commit ' // commits(k)%hash
                args = [cmd('git'), cmd('show'), cmd('--no-color'), cmd('--stat'), &
                    cmd('--patch'), cmd('--format=fuller'), cmd(commits(k)%hash)]
            end if
        case (IX_STASH)
            k = pick(IX_STASH)
            if (k > 0) then
                key = 's' // stashes(k)%ref
                detail_title = stashes(k)%ref
                args = [cmd('git'), cmd('stash'), cmd('show'), cmd('--no-color'), &
                    cmd('--patch'), cmd('--include-untracked'), cmd(stashes(k)%ref)]
            end if
        case (IX_DETAIL, IX_STATUS)
            return
        end select
        if (key == shown_detail) return
        shown_detail = key
        if (len(key) == 0) then
            detail_title = 'Detail'
            call detail_lines('')
            return
        end if
        call process_start(p_detail, args, cwd=repo)
        views(IX_DETAIL)%sel = 1
    end subroutine want_detail

    subroutine detail_lines(text)
        character(*), intent(in) :: text
        type(str_t), allocatable :: lines(:)
        integer :: k
        lines = split(text, LF)
        if (allocated(views(IX_DETAIL)%items)) deallocate(views(IX_DETAIL)%items, views(IX_DETAIL)%tones)
        allocate(views(IX_DETAIL)%items(size(lines)), views(IX_DETAIL)%tones(size(lines)))
        do k = 1, size(lines)
            views(IX_DETAIL)%items(k) = expand_tabs(lines(k)%s)
            views(IX_DETAIL)%tones(k) = diff_tone(lines(k)%s)
        end do
    end subroutine detail_lines

    function expand_tabs(s) result(t)
        character(*), intent(in) :: s
        character(:), allocatable :: t
        integer :: k
        t = ''
        do k = 1, len(s)
            if (s(k:k) == achar(9)) then
                t = t // repeat(' ', 4 - mod(len(t), 4))
            else
                t = t // s(k:k)
            end if
        end do
    end function expand_tabs

    subroutine rebuild_views()
        !! The list items of the repository state.
        integer :: k, n

        n = size(st%files)
        call sized(views(IX_FILES), n)
        do k = 1, n
            associate(f => st%files(k))
                views(IX_FILES)%items(k) = f%x // f%y // ' ' // f%path
                views(IX_FILES)%lead(k) = 2
                if (f%conflict) then
                    views(IX_FILES)%lead_tones(k) = UI_TONE_ATTENTION
                else if (f%x == '?') then
                    views(IX_FILES)%lead_tones(k) = UI_TONE_MUTED
                    views(IX_FILES)%tones(k) = UI_TONE_MUTED
                else if (unstaged(f)) then
                    views(IX_FILES)%lead_tones(k) = UI_TONE_NEGATIVE
                else
                    views(IX_FILES)%lead_tones(k) = UI_TONE_POSITIVE
                end if
            end associate
        end do

        n = size(branches)
        call sized(views(IX_BRANCHES), n)
        do k = 1, n
            associate(b => branches(k))
                views(IX_BRANCHES)%items(k) = merge('* ', '  ', b%current) // b%name
                if (len(b%track) > 0) views(IX_BRANCHES)%items(k) = &
                    trim(views(IX_BRANCHES)%items(k)) // '  ' // b%track
                views(IX_BRANCHES)%items(k) = trim(views(IX_BRANCHES)%items(k)) // '  ' // b%date
                views(IX_BRANCHES)%lead(k) = 2 + len(b%name)
                views(IX_BRANCHES)%lead_tones(k) = merge(UI_TONE_ACCENT, UI_TONE_NORMAL, b%current)
                views(IX_BRANCHES)%tones(k) = UI_TONE_MUTED
            end associate
        end do

        n = size(commits)
        call sized(views(IX_COMMITS), n)
        do k = 1, n
            associate(c => commits(k))
                views(IX_COMMITS)%items(k) = c%hash // ' ' // c%subject
                views(IX_COMMITS)%lead(k) = len(c%hash)
                ! Commits not yet pushed come first, as many as are ahead.
                views(IX_COMMITS)%lead_tones(k) = merge(UI_TONE_ATTENTION, UI_TONE_MUTED, &
                    k <= st%ahead)
            end associate
        end do

        n = size(stashes)
        call sized(views(IX_STASH), n)
        do k = 1, n
            views(IX_STASH)%items(k) = stashes(k)%ref // ' ' // stashes(k)%subject
            views(IX_STASH)%lead(k) = len(stashes(k)%ref)
            views(IX_STASH)%lead_tones(k) = UI_TONE_MUTED
        end do
        do k = IX_FILES, IX_STASH
            call apply_filter(views(k))
        end do
        if (.not. allocated(views(IX_DETAIL)%items)) call detail_lines('')
    end subroutine rebuild_views

    subroutine apply_filter(v)
        !! Keep the rows that contain the filter, ignoring case.
        type(view_t), intent(inout) :: v
        integer :: k, n
        logical, allocatable :: keep(:)
        n = size(v%items)
        v%idx = [(k, k = 1, n)]
        if (.not. allocated(v%filter)) return
        if (len(v%filter) == 0) return
        keep = [(index(lower(v%items(k)), lower(v%filter)) > 0, k = 1, n)]
        v%idx = pack(v%idx, keep)
        v%items = pack(v%items, keep)
        v%tones = pack(v%tones, keep)
        v%lead = pack(v%lead, keep)
        v%lead_tones = pack(v%lead_tones, keep)
        v%sel = max(1, min(v%sel, size(v%items)))
    end subroutine apply_filter

    integer function pick(k)
        !! The entry of the selected row of list `k`, or 0.
        integer, intent(in) :: k
        pick = 0
        if (.not. allocated(views(k)%idx)) return
        if (size(views(k)%idx) == 0) return
        pick = views(k)%idx(max(1, min(views(k)%sel, size(views(k)%idx))))
    end function pick

    pure function lower(s) result(t)
        character(*), intent(in) :: s
        character(len=len(s)) :: t
        integer :: k
        t = s
        do k = 1, len(s)
            if (s(k:k) >= 'A' .and. s(k:k) <= 'Z') t(k:k) = achar(iachar(s(k:k)) + 32)
        end do
    end function lower

    subroutine sized(v, n)
        type(view_t), intent(inout) :: v
        integer, intent(in) :: n
        if (allocated(v%items)) deallocate(v%items, v%tones, v%lead, v%lead_tones)
        allocate(v%items(n), v%tones(n), v%lead(n), v%lead_tones(n))
        v%tones = UI_TONE_NORMAL
        v%lead = 0
        v%lead_tones = UI_TONE_NORMAL
        v%sel = max(1, min(v%sel, n))
    end subroutine sized

    function env(name, default) result(v)
        character(*), intent(in) :: name, default
        character(:), allocatable :: v
        integer :: n, stat
        call get_environment_variable(name, length=n, status=stat)
        if (stat /= 0 .or. n == 0) then
            v = default
            return
        end if
        allocate(character(len=n) :: v)
        call get_environment_variable(name, v)
    end function env

end module fortgit_app
