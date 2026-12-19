module office_punchy
    !! Punchy, the assistant: a punch card with a face in the corner of the
    !! window. It reacts to what the user does (saving, printing, undoing,
    !! deleting a lot, misspelling, pausing), fidgets now and then, offers
    !! help nobody asked for and talks in a bubble. Its parts sit in one
    !! texture uploaded once; each frame moves only the corners of its quads,
    !! and frames come only while it moves.
    use iso_fortran_env, only: int32
    use fortui
    use fortui_layout, only: float_begin, float_end, KIND_POPUP, KIND_OVERLAY
    use fortui_text, only: text_wrap, text_line_t
    use fortui_frame, only: style_size, ui_scroll_padding, ui_scrollbar_width
    use office_punchy_art, only: part_t, punchy_atlas, PART_SCALE, P_BODY, P_EYE, P_HOLE, P_BROW, P_CHEEK, &
        P_ARM, P_HAND, P_LEG, P_SHOE, P_HAT, P_Z, P_Q, P_SPARK, P_LAMP, P_EAR, P_SHADOW, P_SHEET, P_BIT
    implicit none
    private

    public :: punchy_t, punchy_react, punchy_frame, punchy_say, punchy_offer, punchy_hint_for, punchy_pose, &
        punchy_quads, punchy_next_frame, punchy_set_cheek, punchy_busy, punchy_question
    ! how cheeky: reactions only; antics and a few hints; everything
    integer, parameter, public :: CHEEK_CALM = 0, CHEEK_PLAYFUL = 1, CHEEK_FULL = 2
    integer, parameter, public :: HINT_NONE = 0, HINT_LETTER = 1, HINT_LIST = 2, HINT_REPEAT = 3, HINT_TABS = 4
    integer, parameter :: N_HINTS = 4

    ! units: the card is 160 x 70; the stage 240 x 190 around it
    real, parameter :: STAGE_W = 240.0, STAGE_H = 190.0, BX = 120.0, BY = 92.0
    real, parameter :: PI = 3.14159265
    integer, parameter :: MAX_QUADS = 80
    ! the bubble's width and its text's width in logical pixels
    real, parameter :: BUBBLE_W = 300.0, TEXT_W = BUBBLE_W - 16.0

    type :: aff_t
        real :: a = 1.0, b = 0.0, c = 0.0, d = 1.0, tx = 0.0, ty = 0.0
    end type aff_t

    type :: punchy_t
        logical :: shown = .true.
        integer :: cheek = CHEEK_PLAYFUL
        ! no motion beyond what an event needs (the system asks for less)
        logical :: still = .false.
        ! the animation playing (idle: standing still) and when it began
        character(len=12) :: anim = "idle"
        double precision :: started = 0.0d0
        ! the next blink and the next antic, and the last input
        double precision :: next_blink = -1.0d0, next_antic = -1.0d0, last_input = 0.0d0
        ! the bubble: its text, until when, and the command its Yes runs
        character(len=:), allocatable :: bubble, offer_cmd
        double precision :: bubble_until = -1.0d0
        ! the bubble's height as laid out in the last frame: text metrics
        ! differ between hosts, so it is measured, not estimated
        real :: bubble_h = 0.0
        integer :: offer_kind = HINT_NONE
        ! per hint: 0 not shown, 1 shown once, 2 done (taken, declined or
        ! ignored twice); when an ignored one may come back
        integer :: hint_state(N_HINTS) = 0
        double precision :: hint_again(N_HINTS) = -1.0d0
        ! the bubble with Punchy's menu is open
        logical :: menu = .false.
        ! the last spelling reaction, so that typos do not make it jumpy
        double precision :: puzzled_at = -1.0d3
        ! hiding: the goodbye plays, then it is gone
        logical :: leaving = .false.
        ! a question being typed, and the model working on one
        logical :: asking = .false., busy = .false.
        character(len=:), allocatable :: question
        integer :: seed = 12345
    end type punchy_t

    ! the parts and their texture, made once for all windows
    type(part_t), allocatable, save :: parts(:)
    integer(int32), allocatable, save :: atlas(:, :)

contains

    ! --- behaviour --------------------------------------------------------------

    subroutine punchy_react(p, event, now)
        !! An event of the window: "open", "save", "print", "undo", "delete"
        !! (much text at once), "spelling", "type" (a key typed), "close".
        type(punchy_t), intent(inout) :: p
        character(*), intent(in) :: event
        double precision, intent(in) :: now
        select case (event)
        case ("type")
            ! a sleeper wakes with a stretch
            if (p%anim == "sleep") call play(p, "stretch", now)
            p%last_input = now
            return
        case ("open")
            p%last_input = now
            call play(p, "wave", now)
            if (p%cheek >= CHEEK_PLAYFUL) call punchy_say(p, "Hello! Click me if you need a hand.", now, 6.0)
        case ("save")
            call play(p, "save", now)
            if (p%cheek == CHEEK_FULL) call punchy_say(p, "Stamped and filed.", now, 3.0)
        case ("print")
            call play(p, "print", now)
        case ("undo")
            call play(p, "rewind", now)
        case ("delete")
            call play(p, "cover", now)
            if (p%cheek == CHEEK_FULL) call punchy_say(p, "I didn't see that.", now, 3.0)
        case ("spelling")
            if (now - p%puzzled_at < 60.0d0) return
            p%puzzled_at = now
            call play(p, "puzzled", now)
        case ("close")
            call play(p, "goodbye", now)
        end select
        p%last_input = max(p%last_input, now)
    end subroutine punchy_react

    subroutine punchy_say(p, text, now, seconds)
        !! A remark in the bubble for `seconds`.
        type(punchy_t), intent(inout) :: p
        character(*), intent(in) :: text
        double precision, intent(in) :: now
        real, intent(in) :: seconds
        p%bubble = text
        p%offer_cmd = ""
        p%offer_kind = HINT_NONE
        p%bubble_until = now + seconds
    end subroutine punchy_say

    subroutine punchy_offer(p, kind, now)
        !! Help with hint `kind`, unless it was taken, declined or ignored
        !! twice, or the user does not want hints. An ignored one comes back
        !! once, a little sulky.
        type(punchy_t), intent(inout) :: p
        integer, intent(in) :: kind
        double precision, intent(in) :: now
        character(len=:), allocatable :: text, cmd
        if (kind < 1 .or. kind > N_HINTS .or. p%cheek == CHEEK_CALM .or. .not. p%shown) return
        if (p%hint_state(kind) >= 2 .or. p%offer_kind /= HINT_NONE) return
        if (p%hint_state(kind) == 1 .and. now < p%hint_again(kind)) return
        select case (kind)
        case (HINT_LETTER)
            text = "Ooh, a letter! Shall I punch in a proper heading for it?"
            cmd = "format.style.heading1"
        case (HINT_LIST)
            text = "That looks like a list typed by hand. Want real numbering?"
            cmd = "format.numbering"
        case (HINT_REPEAT)
            text = "Same word, three times. Find and replace it?"
            cmd = "app:replace"
        case default
            text = "Tabs lined up like a table? I can insert a real one."
            cmd = "insert.table"
        end select
        if (p%hint_state(kind) == 1) text = "Still here, still helpful. " // text
        p%bubble = text
        p%offer_cmd = cmd
        p%offer_kind = kind
        p%bubble_until = now + 12.0d0
        p%hint_state(kind) = p%hint_state(kind) + 1
        call play(p, "hint", now)
    end subroutine punchy_offer

    integer function punchy_hint_for(texts, labelled) result(kind)
        !! Help the text calls for: a letter just begun, a list typed by hand
        !! (unnumbered paragraphs starting "1." or "- "), one word three
        !! times in the last paragraph, or tabs in two paragraphs in a row.
        character(*), intent(in) :: texts(:)
        logical, intent(in) :: labelled(:)
        integer :: k, n, words, tabs_run
        character(len=:), allocatable :: t
        kind = HINT_NONE
        n = size(texts)
        if (n == 0) return
        words = 0
        do k = 1, n
            words = words + count_words(trim(texts(k)))
        end do
        do k = 1, n
            t = adjustl(texts(k))
            if (len_trim(t) == 0) cycle
            if (words < 60 .and. (starts(t, "Dear ") .or. starts(t, "Sehr geehrte") .or. starts(t, "Liebe ") &
                .or. starts(t, "Lieber "))) then
                kind = HINT_LETTER
                return
            end if
            exit
        end do
        do k = 1, n - 1
            if (labelled(k) .or. labelled(k + 1)) cycle
            if (hand_item(adjustl(texts(k))) .and. hand_item(adjustl(texts(k + 1)))) then
                kind = HINT_LIST
                return
            end if
        end do
        if (thrice(trim(texts(n)))) then
            kind = HINT_REPEAT
            return
        end if
        tabs_run = 0
        do k = 1, n
            if (count_char(texts(k), achar(9)) >= 2) then
                tabs_run = tabs_run + 1
                if (tabs_run >= 2) then
                    kind = HINT_TABS
                    return
                end if
            else
                tabs_run = 0
            end if
        end do
    end function punchy_hint_for

    subroutine punchy_question(p, text, yes, now)
        !! A question with Yes and No; Yes returns the action `yes`.
        type(punchy_t), intent(inout) :: p
        character(*), intent(in) :: text, yes
        double precision, intent(in) :: now
        p%bubble = text
        p%offer_cmd = yes
        p%offer_kind = N_HINTS + 1
        p%bubble_until = now + 60.0d0
    end subroutine punchy_question

    subroutine punchy_busy(p, busy, answer, now)
        !! The model at work (Punchy thinks) with the answer so far, or done
        !! with its answer, which stays a while.
        type(punchy_t), intent(inout) :: p
        logical, intent(in) :: busy
        character(*), intent(in) :: answer
        double precision, intent(in) :: now
        p%busy = busy
        p%bubble = answer
        ! no empty lines before the words
        do while (len(p%bubble) > 0)
            if (iachar(p%bubble(1:1)) > 32) exit
            p%bubble = p%bubble(2:)
        end do
        p%offer_cmd = ""
        p%offer_kind = HINT_NONE
        if (busy) then
            if (len(answer) == 0) p%bubble = "Let me think..."
            p%bubble_until = now + 600.0d0
            if (p%anim == "idle") call play(p, "think", now)
        else
            p%bubble_until = now + 12.0d0 + len(answer) / 20.0
            call play(p, "point", now)
        end if
    end subroutine punchy_busy

    subroutine punchy_set_cheek(p, cheek)
        type(punchy_t), intent(inout) :: p
        integer, intent(in) :: cheek
        p%cheek = max(CHEEK_CALM, min(CHEEK_FULL, cheek))
        p%next_antic = -1.0d0
    end subroutine punchy_set_cheek

    subroutine play(p, name, now)
        type(punchy_t), intent(inout) :: p
        character(*), intent(in) :: name
        double precision, intent(in) :: now
        if (.not. p%shown) return
        p%anim = name
        p%started = now
    end subroutine play

    subroutine tick(p, now)
        !! Ends a finished animation, falls asleep after a long pause, starts
        !! blinks and antics when they are due.
        type(punchy_t), intent(inout) :: p
        double precision, intent(in) :: now
        character(len=10), parameter :: ANTICS(6) = [character(10) :: "stretch", "dogear", "knock", "think", &
            "wave", "point"]
        if (p%anim /= "idle" .and. p%anim /= "sleep") then
            if (now - p%started >= anim_length(p%anim)) then
                if (p%leaving) then
                    p%shown = .false.
                    p%leaving = .false.
                end if
                p%anim = "idle"
                p%started = now
            end if
        end if
        if (p%next_blink < 0.0d0) p%next_blink = now + 3.0d0 + 3.0d0 * rnd(p)
        if (p%next_antic < 0.0d0) p%next_antic = now + 20.0d0 + 40.0d0 * rnd(p)
        if (p%anim /= "idle") return
        if (p%busy) then
            call play(p, "think", now)
            return
        end if
        if (p%cheek >= CHEEK_PLAYFUL .and. .not. p%still .and. now - p%last_input > 90.0d0) then
            call play(p, "sleep", now)
            return
        end if
        if (now >= p%next_blink) then
            call play(p, "blink", now)
            p%next_blink = now + 3.0d0 + 3.0d0 * rnd(p)
            return
        end if
        if (now >= p%next_antic) then
            p%next_antic = now + 20.0d0 + 40.0d0 * rnd(p)
            ! never while the user types quickly, and not when asked to be calm
            if (p%cheek == CHEEK_CALM .or. p%still .or. now - p%last_input < 3.0d0) return
            call play(p, trim(ANTICS(1 + int(6.0 * rnd(p)))), now)
        end if
    end subroutine tick

    real function punchy_next_frame(p, now) result(dt)
        !! Seconds until Punchy needs the next frame: 1/30 while it moves,
        !! 1/8 asleep, else until the next blink, antic or bubble end.
        type(punchy_t), intent(in) :: p
        double precision, intent(in) :: now
        double precision :: at
        if (.not. p%shown) then
            dt = -1.0
            return
        end if
        if (p%anim == "sleep") then
            dt = 0.125
            return
        end if
        if (p%busy) then
            dt = 1.0 / 30.0
            return
        end if
        if (p%anim /= "idle") then
            dt = 1.0 / 30.0
            return
        end if
        at = huge(at)
        if (p%next_blink >= 0.0d0) at = min(at, p%next_blink)
        if (p%next_antic >= 0.0d0 .and. p%cheek >= CHEEK_PLAYFUL .and. .not. p%still) at = min(at, p%next_antic)
        if (p%bubble_until >= 0.0d0) at = min(at, p%bubble_until)
        if (p%cheek >= CHEEK_PLAYFUL .and. .not. p%still) at = min(at, p%last_input + 90.0d0)
        dt = real(max(0.0d0, at - now))
    end function punchy_next_frame

    real function rnd(p)
        type(punchy_t), intent(inout) :: p
        p%seed = mod(1103515245 * p%seed + 12345, 2147483647)
        if (p%seed < 0) p%seed = p%seed + 2147483647
        rnd = real(p%seed) / 2147483647.0
    end function rnd

    ! --- the window ---------------------------------------------------------------

    function punchy_frame(p, now, x, y, zoom, top) result(action)
        !! Punchy at the stage's top left (x, y), `zoom` logical pixels a unit,
        !! above the page: its bubble, which reaches up to `top` at most and
        !! scrolls beyond, then itself. Returns what the user
        !! chose: a command id to run, "app:..." for the window, "hide",
        !! "cheek:N", "ask", or "".
        type(punchy_t), intent(inout) :: p
        double precision, intent(in) :: now
        real, intent(in) :: x, y, zoom, top
        character(len=:), allocatable :: action
        type(canvas_view_t) :: view
        type(canvas_events_t) :: ev
        real :: corners(2, 4, MAX_QUADS), uv(2, 4, MAX_QUADS), alpha(MAX_QUADS), dt
        real :: bottom, h, text_h, room, bounds(4)
        type(text_line_t), allocatable :: wrapped_lines(:)
        logical :: submitted
        integer :: n, k
        action = ""
        if (.not. p%shown) return
        if (.not. allocated(parts)) call punchy_atlas(parts, atlas)
        if (.not. allocated(p%bubble)) p%bubble = ""
        if (.not. allocated(p%offer_cmd)) p%offer_cmd = ""
        call tick(p, now)
        if (p%bubble_until >= 0.0d0 .and. now > p%bubble_until) then
            ! an offer nobody answered comes back once, later
            if (p%offer_kind >= 1 .and. p%offer_kind <= N_HINTS) p%hint_again(p%offer_kind) = now + 300.0d0
            p%bubble = ""
            p%offer_kind = HINT_NONE
            p%offer_cmd = ""
            p%bubble_until = -1.0d0
        end if
        ! the bubble on a panel of its own above Punchy, who has none
        if (len(p%bubble) > 0 .or. p%menu .or. p%asking) then
            ! its bottom just above Punchy's head, its top no higher than `top`
            bottom = y + (BY - 45.0) * zoom
            h = p%bubble_h
            if (h <= 0.0) h = 120.0
            call float_begin("punchy-bubble", x + STAGE_W * zoom - BUBBLE_W, max(top, bottom - h), BUBBLE_W, &
                KIND_POPUP)
            call column_begin(id="punchy-say")
            if (len(p%bubble) > 0) then
                ! measured as scroll_text wraps it: inside its padding and scroll bar
                call text_wrap(p%bubble, TEXT_W - 2.0 * ui_scroll_padding() - ui_scrollbar_width(), &
                    style_size(UI_BODY), .false., wrapped_lines, k, text_h)
                room = bottom - top - controls_height(p)
                call scroll_text("punchy-text", p%bubble, width=TEXT_W, &
                    height=max(24.0, min(text_h + 2.0 * ui_scroll_padding() + 1.0, room)))
            end if
            if (p%offer_kind /= HINT_NONE) then
                call row_begin(id="punchy-answer")
                if (button("punchy-yes", "Yes, please")) then
                    action = p%offer_cmd
                    if (p%offer_kind <= N_HINTS) p%hint_state(p%offer_kind) = 2
                    call close_bubble()
                    call play(p, "celebrate", now)
                end if
                if (button("punchy-no", "No thanks", emphasis=UI_EMPHASIS_QUIET)) then
                    if (p%offer_kind <= N_HINTS) p%hint_state(p%offer_kind) = 2
                    call close_bubble()
                    call punchy_say(p, "Fine, I'll be over here.", now, 3.0)
                end if
                call row_end()
            end if
            if (p%asking) then
                if (.not. allocated(p%question)) p%question = ""
                call row_begin(id="punchy-ask-row")
                if (text_input("punchy-question", p%question, placeholder="Ask me anything", &
                    submitted=submitted, width=BUBBLE_W - 70.0)) continue
                if ((button("punchy-send", "Ask") .or. submitted) .and. len_trim(p%question) > 0) then
                    action = "ask:" // trim(p%question)
                    p%question = ""
                    p%asking = .false.
                end if
                call row_end()
            end if
            if (p%menu) then
                call row_begin(id="punchy-menu", wrap=.true.)
                if (button("punchy-ask", "Ask Punchy")) then
                    p%asking = .true.
                    p%menu = .false.
                    call ui_focus("punchy-question")
                end if
                k = p%cheek + 1
                if (segmented("punchy-cheek", [character(len=9) :: "Calm", "Playful", "Full card"], k)) then
                    call punchy_set_cheek(p, k - 1)
                    action = "cheek:" // achar(47 + k)
                end if
                if (button("punchy-hide", "Hide", emphasis=UI_EMPHASIS_QUIET)) then
                    p%menu = .false.
                    p%leaving = .true.
                    call play(p, "goodbye", now)
                    call punchy_say(p, "Fine. I'll be in the card drawer.", now, 2.4)
                    action = "hide"
                end if
                call row_end()
            end if
            call column_end()
            call float_end(bounds)
            ! a bubble that grew or shrank is placed anew in the next frame
            if (abs(bounds(4) - p%bubble_h) > 0.5) then
                p%bubble_h = bounds(4)
                call ui_wake_after(0.0)
            end if
        else
            p%bubble_h = 0.0
        end if
        call float_begin("punchy", x, y, STAGE_W * zoom, KIND_OVERLAY)
        view%zoom = zoom
        call canvas_begin("punchy-stage", view, ev, width=STAGE_W * zoom, height=STAGE_H * zoom)
        call canvas_texture("punchy-parts", 1, atlas)
        call punchy_quads(p%anim, real(now - p%started), corners, uv, alpha, n)
        if (n > 0) call canvas_sprites("punchy", "punchy-parts", corners(:, :, 1:n), uv(:, :, 1:n), alpha(1:n))
        call canvas_end(view)
        call float_end()
        if (ev%clicked) p%menu = .not. p%menu
        dt = punchy_next_frame(p, now)
        if (dt >= 0.0) call ui_wake_after(max(dt, 1.0 / 60.0))
    contains
        subroutine close_bubble()
            p%bubble = ""
            p%offer_cmd = ""
            p%offer_kind = HINT_NONE
            p%bubble_until = -1.0d0
        end subroutine close_bubble
    end function punchy_frame

    real function controls_height(p) result(h)
        !! Room in the bubble below its text: answers, the menu, the question.
        type(punchy_t), intent(in) :: p
        h = 8.0
        if (p%offer_kind /= HINT_NONE) h = h + 36.0
        if (p%menu) h = h + 72.0
        if (p%asking) h = h + 40.0
    end function controls_height

    ! --- poses --------------------------------------------------------------------

    real function anim_length(name)
        character(*), intent(in) :: name
        select case (name)
        case ("blink"); anim_length = 0.2
        case ("rewind"); anim_length = 1.4
        case ("think", "stretch", "goodbye"); anim_length = 2.6
        case ("idle", "sleep"); anim_length = huge(1.0)
        case default; anim_length = 2.0
        end select
    end function anim_length

    subroutine punchy_quads(name, t, corners, uv, alpha, n)
        !! The sprites of animation `name` at t seconds: corners in stage units,
        !! texture coordinates, opacities; back to front.
        character(*), intent(in) :: name
        real, intent(in) :: t
        real, intent(out) :: corners(:, :, :), uv(:, :, :), alpha(:)
        integer, intent(out) :: n
        integer :: parts_of(MAX_QUADS), k
        type(aff_t) :: m(MAX_QUADS)
        real :: op(MAX_QUADS), w, h
        if (.not. allocated(parts)) call punchy_atlas(parts, atlas)
        call punchy_pose(name, t, parts_of, m, op, n)
        n = min(n, size(alpha))
        do k = 1, n
            associate (q => parts(parts_of(k)))
                w = q%w / PART_SCALE
                h = q%h / PART_SCALE
                corners(:, 1, k) = apply(m(k), 0.0, 0.0)
                corners(:, 2, k) = apply(m(k), w, 0.0)
                corners(:, 3, k) = apply(m(k), w, h)
                corners(:, 4, k) = apply(m(k), 0.0, h)
                uv(:, :, k) = reshape([q%u0, q%v0, q%u1, q%v0, q%u1, q%v1, q%u0, q%v1], [2, 4])
                alpha(k) = op(k)
            end associate
        end do
    end subroutine punchy_quads

    pure function apply(m, x, y) result(p)
        type(aff_t), intent(in) :: m
        real, intent(in) :: x, y
        real :: p(2)
        p = [m%a * x + m%c * y + m%tx, m%b * x + m%d * y + m%ty]
    end function apply

    subroutine punchy_pose(name, t, which, m, op, n)
        !! Animation `name` at t seconds as parts, each with the transform
        !! from its corner in units to the stage and its opacity.
        character(*), intent(in) :: name
        real, intent(in) :: t
        integer, intent(out) :: which(:)
        type(aff_t), intent(out) :: m(:)
        real, intent(out) :: op(:)
        integer, intent(out) :: n
        real :: dy, tilt, sx, sy, open, gx, gy, smile, la, lb, ra, rb, u, shrink, k, brow_l, brow_r
        integer :: mouth, j
        logical :: brows, hat
        type(aff_t) :: base
        n = 0
        dy = 0.0
        tilt = 0.0
        sx = 1.0
        sy = 1.0
        open = 1.0
        gx = 0.0
        gy = 0.0
        smile = 4.0
        mouth = 0
        la = 105.0
        lb = 10.0
        ra = 75.0
        rb = -10.0
        brows = .false.
        hat = .false.
        brow_l = 0.0
        brow_r = 0.0
        shrink = 1.0
        u = min(1.0, t / anim_length(name))
        select case (name)
        case ("blink")
            open = max(0.08, abs(t - 0.1) / 0.1)
        case ("wave")
            ra = -55.0
            rb = -35.0 + 40.0 * sin(2 * PI * 2.5 * t)
            tilt = -3.0
            smile = 6.0
        case ("think")
            ra = 160.0
            rb = 25.0
            gx = -2.0
            gy = -3.0
            brows = .true.
            brow_l = -8.0
            brow_r = 8.0
            smile = 0.0
            mouth = 3
        case ("point")
            ra = -32.0
            rb = -4.0
            gx = 2.5
            gy = -2.5
            smile = 5.0
            tilt = 2.0
        case ("celebrate")
            dy = -14.0 * abs(sin(2 * PI * t))
            la = -125.0
            lb = -15.0
            ra = -55.0
            rb = 15.0
            smile = 7.0
            mouth = 1
            sy = 1.0 + 0.04 * sin(4 * PI * t)
        case ("sleep")
            open = 0.08
            tilt = 6.0
            dy = 2.5 * sin(2 * PI * t / 2.0)
            smile = 0.5
            la = 100.0
            ra = 80.0
        case ("puzzled")
            tilt = -8.0
            brows = .true.
            brow_l = -14.0
            brow_r = 6.0
            mouth = 2
            smile = 0.0
            ra = 150.0
            rb = -150.0
            gx = 2.0
        case ("save")
            hat = .true.
            k = abs(sin(2 * PI * t))
            sy = 1.0 - 0.07 * k
            sx = 1.0 + 0.04 * k
            dy = 4.0 * k
            ra = -95.0 + 60.0 * k
            rb = -30.0
            smile = 5.0
        case ("print")
            la = 20.0
            lb = 50.0
            ra = 160.0
            rb = -50.0
            sy = 1.0 + 0.03 * sin(8 * PI * t)
            smile = 3.0
            mouth = 1
        case ("cover")
            la = -10.0
            lb = -15.0
            ra = 190.0
            rb = 15.0
            smile = -2.0
            tilt = 3.0 * sin(6 * PI * t)
        case ("rewind")
            tilt = -360.0 * min(1.0, u * 1.2)
            sx = 1.0 - 0.15 * sin(PI * min(1.0, u * 1.2))
            smile = 3.0
            mouth = 1
        case ("stretch")
            k = sin(PI * u)
            la = -95.0 - 15.0 * k
            lb = 0.0
            ra = -85.0 + 15.0 * k
            rb = 0.0
            sy = 1.0 + 0.1 * k
            sx = 1.0 - 0.05 * k
            open = 1.0 - 0.85 * k
            mouth = 1
            smile = 2.0
        case ("knock")
            ra = 100.0
            rb = -70.0
            smile = 5.0
            gx = 1.0
        case ("dogear")
            gx = 2.5
            gy = -3.0
            smile = -1.0
            mouth = 2
            ra = -70.0
            rb = -60.0
        case ("hint")
            ra = -40.0
            rb = -10.0
            brows = .true.
            brow_l = 8.0
            brow_r = -8.0
            smile = 6.0
            gx = 2.5
            gy = -2.0
            tilt = 4.0 * sin(2 * PI * t)
        case ("goodbye")
            ra = -55.0
            rb = -35.0 + 40.0 * sin(2 * PI * 2.5 * t)
            smile = 5.0
            shrink = max(0.05, 1.0 - max(0.0, u - 0.45) / 0.55)
            dy = 60.0 * (1.0 - shrink)
        end select
        call add(P_SHADOW, mul(tr(BX, BY + 60.0), sc(shrink, shrink)), 1.0)
        base = mul(tr(BX, BY + dy), mul(sc(shrink, shrink), mul(rot(tilt), sc(sx, sy))))
        do j = -1, 1, 2
            call add(P_LEG, mul(base, tr(24.0 * j, 31.0)), 1.0)
            call add(P_SHOE, mul(base, tr(27.0 * j, 48.0)), 1.0)
        end do
        call add(P_BODY, base, 1.0)
        if (name == "dogear") then
            k = min(1.0, 2.0 * u)
            call add(P_EAR, mul(base, mul(tr(80.0, -35.0), sc(max(k, 0.01), max(k, 0.01)))), 1.0)
        end if
        if (name == "think") then
            ! the holes of the top row light up in turn
            j = mod(int(t * 10.0), 6)
            call add(P_LAMP, mul(base, tr(-60.0 + 24.0 * j, -27.0)), 1.0)
        end if
        call add(P_CHEEK, mul(base, tr(-42.0, 9.0)), 1.0)
        call add(P_CHEEK, mul(base, tr(42.0, 9.0)), 1.0)
        do j = -1, 1, 2
            call add(P_EYE, mul(base, mul(tr(22.0 * j + gx, -6.0 + gy), sc(1.0, max(0.08, open)))), 1.0)
        end do
        if (brows) then
            call add(P_BROW, mul(base, mul(tr(-22.0, -21.0), rot(brow_l))), 1.0)
            call add(P_BROW, mul(base, mul(tr(22.0, -21.0), rot(brow_r))), 1.0)
        end if
        do j = -3, 3
            select case (mouth)
            case (1)
                call add(P_HOLE, mul(base, tr(10.0 * cos(2 * PI * (j + 3) / 7.0 - PI / 2), &
                    15.0 + 6.5 * sin(2 * PI * (j + 3) / 7.0 - PI / 2))), 1.0)
            case (2)
                call add(P_HOLE, mul(base, tr(5.5 * j, 15.0 + 2.0 * merge(1.0, -1.0, mod(j + 3, 2) == 0))), 1.0)
            case (3)
                if (abs(j) <= 1) call add(P_HOLE, mul(base, tr(5.5 * j, 16.0)), 1.0)
            case default
                call add(P_HOLE, mul(base, tr(5.5 * j, 12.0 + smile * (1.0 - (j / 3.0)**2))), 1.0)
            end select
        end do
        if (hat) call add(P_HAT, mul(base, tr(0.0, -34.0)), 1.0)
        call arm(-79.0, la, lb)
        call arm(79.0, ra, rb)
        if (name == "cover") then
            call add(P_HAND, mul(base, mul(tr(-22.0, -5.0), sc(1.9, 1.9))), 1.0)
            call add(P_HAND, mul(base, mul(tr(22.0, -5.0), sc(1.9, 1.9))), 1.0)
        end if
        if (name == "knock") then
            k = abs(sin(2 * PI * 2.0 * t))
            call add(P_HAND, mul(tr(BX + 50.0, BY - 20.0 - 6.0 * k), sc(2.6 + 0.4 * k, 2.6 + 0.4 * k)), 1.0)
        end if
        if (name == "sleep") then
            do j = 0, 2
                k = mod(t / 2.0 + j / 3.0, 1.0)
                call add(P_Z, mul(tr(BX + 70.0 + 18.0 * k + 6.0 * j, BY - 45.0 - 40.0 * k), &
                    sc(0.8 + 0.6 * k, 0.8 + 0.6 * k)), 1.0 - k)
            end do
        end if
        if (name == "puzzled") call add(P_Q, mul(tr(BX + 58.0, BY - 62.0 + 2.0 * sin(4 * PI * t)), rot(12.0)), 1.0)
        if (name == "celebrate") then
            do j = 1, 14
                k = mod(t * 0.7 + j * 0.137, 1.0)
                call add(P_BIT + mod(j, 5), mul(tr(BX - 100.0 + 200.0 * mod(j * 0.618, 1.0), BY - 90.0 + 170.0 * k), &
                    rot(360.0 * k * (1 + mod(j, 3)))), 1.0)
            end do
            k = 1.0 + 0.5 * sin(6 * PI * t)
            call add(P_SPARK, mul(tr(BX - 70.0, BY - 55.0), sc(k, k)), 1.0)
            k = 1.0 + 0.5 * cos(6 * PI * t)
            call add(P_SPARK, mul(tr(BX + 75.0, BY - 60.0), sc(k, k)), 1.0)
        end if
        if (name == "print") then
            do j = 0, 2
                k = mod(t * 1.2 + j / 3.0, 1.0)
                call add(P_SHEET, mul(tr(BX - 20.0 + 20.0 * j, BY - 40.0 - 60.0 * k), rot(20.0 * j - 20.0)), 1.0 - k)
            end do
        end if
        if (name == "hint") then
            k = 1.2 + 0.3 * sin(4 * PI * t)
            call add(P_SPARK, mul(tr(BX + 100.0, BY - 70.0), sc(k, k)), 1.0)
        end if
    contains
        subroutine arm(x, a, bend)
            real, intent(in) :: x, a, bend
            type(aff_t) :: up, fore
            up = mul(base, mul(tr(x, 4.0), rot(a)))
            fore = mul(up, mul(tr(17.0, 0.0), rot(bend)))
            call add(P_ARM, up, 1.0)
            call add(P_ARM, fore, 1.0)
            call add(P_HAND, mul(fore, tr(17.0, 0.0)), 1.0)
        end subroutine arm

        subroutine add(part, mm, opacity)
            integer, intent(in) :: part
            type(aff_t), intent(in) :: mm
            real, intent(in) :: opacity
            if (n >= size(which)) return
            n = n + 1
            which(n) = part
            m(n) = mul(mm, tr(-parts(part)%px, -parts(part)%py))
            op(n) = max(0.0, min(1.0, opacity))
        end subroutine add
    end subroutine punchy_pose

    pure type(aff_t) function mul(p, q) result(r)
        type(aff_t), intent(in) :: p, q
        r%a = p%a * q%a + p%c * q%b
        r%b = p%b * q%a + p%d * q%b
        r%c = p%a * q%c + p%c * q%d
        r%d = p%b * q%c + p%d * q%d
        r%tx = p%a * q%tx + p%c * q%ty + p%tx
        r%ty = p%b * q%tx + p%d * q%ty + p%ty
    end function mul

    pure type(aff_t) function tr(x, y)
        real, intent(in) :: x, y
        tr = aff_t(tx=x, ty=y)
    end function tr

    pure type(aff_t) function rot(deg)
        real, intent(in) :: deg
        real :: a
        a = deg * PI / 180.0
        rot = aff_t(a=cos(a), b=sin(a), c=-sin(a), d=cos(a))
    end function rot

    pure type(aff_t) function sc(x, y)
        real, intent(in) :: x, y
        sc = aff_t(a=x, d=y)
    end function sc

    ! --- text helpers -------------------------------------------------------------

    pure logical function starts(t, prefix)
        character(*), intent(in) :: t, prefix
        starts = .false.
        if (len(t) >= len(prefix)) starts = t(1:len(prefix)) == prefix
    end function starts

    pure logical function hand_item(t)
        !! "1. ", "2) ", "- ", "* " at the start.
        character(*), intent(in) :: t
        integer :: k
        hand_item = starts(t, "- ") .or. starts(t, "* ")
        if (hand_item) return
        k = 0
        do while (k < len(t))
            if (t(k + 1:k + 1) < "0" .or. t(k + 1:k + 1) > "9") exit
            k = k + 1
        end do
        if (k > 0 .and. k + 2 <= len(t)) hand_item = (t(k + 1:k + 1) == "." .or. t(k + 1:k + 1) == ")") .and. &
            t(k + 2:k + 2) == " "
    end function hand_item

    pure integer function count_char(t, c) result(n)
        character(*), intent(in) :: t
        character, intent(in) :: c
        integer :: k
        n = 0
        do k = 1, len(t)
            if (t(k:k) == c) n = n + 1
        end do
    end function count_char

    pure integer function count_words(t) result(n)
        character(*), intent(in) :: t
        integer :: k
        logical :: inword
        n = 0
        inword = .false.
        do k = 1, len(t)
            if (t(k:k) == " " .or. t(k:k) == achar(9)) then
                inword = .false.
            else if (.not. inword) then
                inword = .true.
                n = n + 1
            end if
        end do
    end function count_words

    logical function thrice(t)
        !! Some word of four letters or more three times in t (any case).
        character(*), intent(in) :: t
        character(len=32) :: w(400)
        integer :: n, k, j, a, c
        n = 0
        a = 0
        do k = 1, len(t) + 1
            if (k <= len(t)) then
                c = iachar(t(k:k))
                if ((c >= 65 .and. c <= 90) .or. (c >= 97 .and. c <= 122) .or. c >= 128) then
                    if (a == 0) a = k
                    cycle
                end if
            end if
            if (a > 0 .and. k - a >= 4 .and. n < size(w)) then
                n = n + 1
                w(n) = lower(t(a:min(k - 1, a + 31)))
            end if
            a = 0
        end do
        thrice = .false.
        do k = 1, n
            c = 0
            do j = 1, n
                if (w(j) == w(k)) c = c + 1
            end do
            if (c >= 3) then
                thrice = .true.
                return
            end if
        end do
    end function thrice

    pure function lower(t) result(s)
        character(*), intent(in) :: t
        character(len=len(t)) :: s
        integer :: k
        s = t
        do k = 1, len(t)
            if (t(k:k) >= "A" .and. t(k:k) <= "Z") s(k:k) = achar(iachar(t(k:k)) + 32)
        end do
    end function lower

end module office_punchy
