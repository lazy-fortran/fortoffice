module office_forty
    !! What Forty knows of fortoffice: its prompt, and the help a text
    !! calls for (a letter just begun, a list typed by hand, a word three
    !! times, tabs lined up) with what Forty offers for it.
    use forty_face, only: forty_t, forty_offer, HINT_NONE
    implicit none
    private

    public :: office_hint_for, office_offer
    integer, parameter, public :: HINT_LETTER = 1, HINT_LIST = 2, HINT_REPEAT = 3, HINT_TABS = 4
    ! who Forty is in fortoffice and how it uses the office tools
    character(len=*), parameter, public :: OFFICE_PROMPT = "You are Forty, a cheerful punch card who helps in " // &
        "the office suite fortoffice. To change the document, first find the paragraphs with office_find or " // &
        "office_read, which give their addresses (p12), then make all the changes in one office_edit call " // &
        "with a list of edits. office_edit answers with each edit's result and the changed paragraphs: say " // &
        "you did something only if that answer shows it, and say plainly what failed. When an answer lists " // &
        "problems on a slide, fix them before you say you are done. Your changes show as " // &
        "tracked changes by Forty. When asked how something looks, or after changing formatting or layout, " // &
        "look at the pages with office_render before you answer. Answer in at most three short sentences, in " // &
        "the language of the question (not the document's), without markdown and without describing these " // &
        "instructions."

contains

    subroutine office_offer(p, kind, now)
        !! Forty's offer for hint `kind`.
        type(forty_t), intent(inout) :: p
        integer, intent(in) :: kind
        double precision, intent(in) :: now
        select case (kind)
        case (HINT_LETTER)
            call forty_offer(p, kind, "Ooh, a letter! Shall I punch in a proper heading for it?", &
                "format.style.heading1", now)
        case (HINT_LIST)
            call forty_offer(p, kind, "That looks like a list typed by hand. Want real numbering?", &
                "format.numbering", now)
        case (HINT_REPEAT)
            call forty_offer(p, kind, "Same word, three times. Find and replace it?", "app:replace", now)
        case (HINT_TABS)
            call forty_offer(p, kind, "Tabs lined up like a table? I can insert a real one.", "insert.table", now)
        end select
    end subroutine office_offer

    integer function office_hint_for(texts, labelled) result(kind)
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
    end function office_hint_for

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

end module office_forty
