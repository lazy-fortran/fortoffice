module office_spell
    !! Spelling by Hunspell dictionaries as LibreOffice and the system
    !! install them (de_AT.aff with de_AT.dic, en_US.aff with en_US.dic,
    !! ...): words of the word list, their forms by one suffix, one prefix or
    !! both, and compounds of two or three words that the dictionary marks for
    !! compounding. A language without a dictionary counts every word as
    !! correct.
    use iso_fortran_env, only: int8, int64
    use fortstd, only: str_map_t, read_file, status_t
    implicit none
    private

    public :: spell_ok, spell_has, spell_suggest

    integer, parameter :: MAXF = 64     ! flags of one entry or affix

    type :: rule_t
        logical :: suffix = .true., cross = .false.
        integer :: flag = 0
        character(len=:), allocatable :: strip, add, cond
        integer :: n_next = 0
        integer :: next(MAXF) = 0       ! flags the affixed form carries on
    end type rule_t

    type :: dict_t
        character(len=16) :: lang = ""
        logical :: found = .false.
        character(len=8) :: flag_type = "char"
        type(str_map_t) :: words          ! word -> its first flag in `flags`
        ! per entry: the count of its flags, the flags and the next homonym's entry
        integer, allocatable :: flags(:)
        integer :: n_flags = 0
        type(rule_t), allocatable :: rules(:)
        integer :: n_rules = 0
        integer :: compound_flag = -1, compound_begin = -1, compound_middle = -1, compound_end = -1
        integer :: only_in_compound = -1, permit_flag = -1, need_affix = -1, forbidden = -1
        integer :: compound_min = 3
        type(str_map_t) :: cache          ! word -> 1 correct, 2 wrong
    end type dict_t

    type(dict_t), allocatable, target, save :: dicts(:)
    integer, save :: n_dicts = 0

    character(*), parameter :: DIRS(6) = [character(64) :: "/usr/share/hunspell", "/usr/share/myspell/dicts", &
        "/usr/share/myspell", "/usr/local/share/hunspell", "/opt/homebrew/share/hunspell", &
        "/Library/Spelling"]

contains

    logical function spell_has(lang)
        !! Whether a dictionary for `lang` is installed.
        character(*), intent(in) :: lang
        integer :: k
        k = dict_of(lang)
        spell_has = .false.
        if (k > 0) spell_has = dicts(k)%found
    end function spell_has

    recursive logical function spell_ok(lang, word) result(ok)
        !! Whether `word` (UTF-8, without surrounding punctuation) is spelt
        !! right in `lang`; words with digits, single letters and words of
        !! languages without a dictionary count as right.
        character(*), intent(in) :: lang, word
        integer :: k, i
        integer(int64) :: v
        ok = .true.
        if (len(word) < 2) return
        if (scan(word, "0123456789@/_") > 0) return
        k = dict_of(lang)
        if (k == 0) return
        if (.not. dicts(k)%found) return
        if (dicts(k)%cache%get(word, v)) then
            ok = v == 1
            return
        end if
        ok = check_cased(dicts(k), word)
        ! German, Dutch and the Nordic languages join words freely: a word of
        ! two or three known words, with a joining s, es, n, en or er
        if (.not. ok .and. index("de nl sv da nb nn no", lang(1:min(2, len(lang)))) > 0 .and. len(lang) >= 2) &
            ok = joined(dicts(k), word, 0)
        ! a hyphenated word (or one with a gender star) is right when its
        ! parts are
        if (.not. ok .and. (index(word, "-") > 1 .or. index(word, "*") > 1)) then
            ok = .true.
            i = 1
            do while (i <= len(word))
                k = scan(word(i:), "-*")
                if (k == 0) k = len(word) - i + 2
                if (k > 2) then
                    if (.not. spell_ok(lang, word(i:i + k - 2))) ok = .false.
                end if
                i = i + k
            end do
            k = dict_of(lang)
        end if
        call dicts(k)%cache%set(word, merge(1_int64, 2_int64, ok))
    end function spell_ok

    recursive logical function joined(d, word, depth) result(ok)
        !! `word` as a known word followed by a known word or (up to three
        !! parts) by another joined word; parts of at least three letters,
        !! the later ones in any case of their first letter.
        type(dict_t), intent(in) :: d
        character(*), intent(in) :: word
        integer, intent(in) :: depth
        character(*), parameter :: LINKS(5) = [character(2) :: "s", "es", "n", "en", "er"]
        integer :: i, l, ll
        character(len=:), allocatable :: head, rest
        ok = .false.
        if (depth > 1 .or. len(word) < 6) return
        do i = len(word) - 3, 3, -1
            if (iand(iachar(word(i + 1:i + 1)), 192) == 128) cycle
            head = word(1:i)
            rest = word(i + 1:)
            if (.not. part_ok(head, depth == 0)) cycle
            do l = 0, size(LINKS)
                if (l == 0) then
                    ll = 0
                else
                    ll = len_trim(LINKS(l))
                    if (len(rest) <= ll + 2) cycle
                    if (rest(1:ll) /= trim(LINKS(l))) cycle
                end if
                if (part_ok(rest(ll + 1:), .false.)) then
                    ok = .true.
                    return
                end if
                if (joined(d, upper_first(rest(ll + 1:)), depth + 1)) then
                    ok = .true.
                    return
                end if
            end do
        end do
    contains
        logical function part_ok(w, first) result(good)
            character(*), intent(in) :: w
            logical, intent(in) :: first
            good = check(d, w, .true.)
            if (.not. good) good = check(d, upper_first(w), .true.)
            if (.not. good .and. first) good = check(d, lower_first(w), .true.)
        end function part_ok
    end function joined

    subroutine spell_suggest(lang, word, out, n)
        !! Up to size(out) known words one edit from `word` (a letter left
        !! out, two swapped, one changed or one added), changed letters first.
        character(*), intent(in) :: lang, word
        character(len=*), intent(out) :: out(:)
        integer, intent(out) :: n
        character(*), parameter :: LETTERS = "abcdefghijklmnopqrstuvwxyz"
        character(len=2), parameter :: EXTRA(7) = [character(len=2) :: achar(195) // achar(164), &
            achar(195) // achar(182), achar(195) // achar(188), achar(195) // achar(159), &
            achar(195) // achar(169), achar(195) // achar(168), achar(195) // achar(160)]
        character(len=:), allocatable :: cand
        character(len=2), allocatable :: alpha(:)
        integer :: i, j, nc
        n = 0
        out = ""
        if (len(word) < 2) return
        if (.not. spell_has(lang)) return
        allocate (alpha(26 + size(EXTRA)))
        do j = 1, 26
            alpha(j) = LETTERS(j:j)
        end do
        alpha(27:) = EXTRA
        nc = len(word)
        ! a letter changed, also a capital's case kept
        do i = 1, nc
            if (iand(iachar(word(i:i)), 192) == 128) cycle
            do j = 1, size(alpha)
                cand = word(1:i - 1) // trim(alpha(j)) // word(i + clen(word(i:i)):)
                call try(cand)
            end do
        end do
        ! two neighbours swapped (ASCII letters)
        do i = 1, nc - 1
            if (iachar(word(i:i)) > 127 .or. iachar(word(i + 1:i + 1)) > 127) cycle
            cand = word(1:i - 1) // word(i + 1:i + 1) // word(i:i) // word(i + 2:)
            call try(cand)
        end do
        ! a letter left out
        do i = 1, nc
            if (iand(iachar(word(i:i)), 192) == 128) cycle
            cand = word(1:i - 1) // word(i + clen(word(i:i)):)
            call try(cand)
        end do
        ! a letter added
        do i = 0, nc
            if (i < nc) then
                if (iand(iachar(word(i + 1:i + 1)), 192) == 128) cycle
            end if
            do j = 1, size(alpha)
                cand = word(1:i) // trim(alpha(j)) // word(i + 1:)
                call try(cand)
            end do
        end do
    contains
        subroutine try(c)
            character(*), intent(in) :: c
            integer :: q
            if (n == size(out)) return
            if (len(c) < 1 .or. c == word) return
            do q = 1, n
                if (out(q) == c) return
            end do
            if (.not. spell_ok(lang, c)) return
            n = n + 1
            out(n) = c
        end subroutine try
    end subroutine spell_suggest

    logical function check_cased(d, word) result(ok)
        !! The word as written, a capital at the start of a sentence, and a
        !! word in capitals.
        type(dict_t), intent(in) :: d
        character(*), intent(in) :: word
        ok = check(d, word, .false.)
        if (ok) return
        if (is_upper(word(1:1))) then
            ok = check(d, lower_first(word), .false.)
            if (ok) return
            if (all_upper(word)) then
                ok = check(d, lower_all(word), .false.)
                if (.not. ok) ok = check(d, word(1:1) // lower_all(word(2:)), .false.)
            end if
        end if
    end function check_cased

    recursive logical function check(d, word, part) result(ok)
        !! A word of the list, or one affixed form of one, or (not itself a
        !! compound part) a compound.
        type(dict_t), intent(in) :: d
        character(*), intent(in) :: word
        logical, intent(in) :: part
        ok = entry_ok(d, word, -1, part)
        if (ok) return
        ok = affixed(d, word, -1, part)
        if (ok) return
        if (.not. part) ok = compound(d, word)
    end function check

    logical function entry_ok(d, word, need, part) result(ok)
        !! `word` in the list, with flag `need` (-1: any), not forbidden, not
        !! only for affixes or compounds unless it is a compound's part.
        type(dict_t), intent(in) :: d
        character(*), intent(in) :: word
        integer, intent(in) :: need
        logical, intent(in) :: part
        integer(int64) :: at
        ok = .false.
        if (.not. d%words%get(word, at)) return
        ! each homonym with its own flags
        do while (at > 0)
            ok = homonym_ok(at)
            if (ok) return
            at = d%flags(at + d%flags(at) + 1)
        end do
    contains
        logical function homonym_ok(a) result(good)
            integer(int64), intent(in) :: a
            good = .false.
            if (has(d, a, d%forbidden)) return
            if (need >= 0) then
                if (.not. has(d, a, need)) return
            else
                if (has(d, a, d%need_affix)) return
                if (.not. part .and. has(d, a, d%only_in_compound)) return
            end if
            good = .true.
        end function homonym_ok
    end function entry_ok

    logical function affixed(d, word, need, part) result(ok)
        !! `word` as a stem with one suffix, one prefix, or both where both
        !! rules allow it. With `need` >= 0, the affix must carry that flag on.
        type(dict_t), intent(in) :: d
        character(*), intent(in) :: word
        integer, intent(in) :: need
        logical, intent(in) :: part
        integer :: r, q, la, ls
        character(len=:), allocatable :: stem, stem2
        ok = .false.
        do r = 1, d%n_rules
            associate (s => d%rules(r))
                la = len(s%add)
                if (la >= len(word)) cycle
                if (need >= 0) then
                    if (.not. any(s%next(1:s%n_next) == need)) cycle
                end if
                if (s%suffix) then
                    if (la > 0) then
                        if (word(len(word) - la + 1:) /= s%add) cycle
                    end if
                    stem = word(1:len(word) - la) // s%strip
                    if (.not. cond_ok(s%cond, stem, .true.)) cycle
                    if (entry_ok(d, stem, s%flag, part)) then
                        ok = .true.
                        return
                    end if
                    ! a prefix on the stem too
                    if (.not. s%cross) cycle
                    do q = 1, d%n_rules
                        associate (p => d%rules(q))
                            if (p%suffix .or. .not. p%cross) cycle
                            ls = len(p%add)
                            if (ls >= len(stem)) cycle
                            if (ls > 0) then
                                if (stem(1:ls) /= p%add) cycle
                            end if
                            stem2 = p%strip // stem(ls + 1:)
                            if (.not. cond_ok(p%cond, stem2, .false.)) cycle
                            if (entry_ok(d, stem2, s%flag, part) .and. entry_ok(d, stem2, p%flag, part)) then
                                ok = .true.
                                return
                            end if
                        end associate
                    end do
                else
                    if (la > 0) then
                        if (word(1:la) /= s%add) cycle
                    end if
                    stem = s%strip // word(la + 1:)
                    if (.not. cond_ok(s%cond, stem, .false.)) cycle
                    if (entry_ok(d, stem, s%flag, part)) then
                        ok = .true.
                        return
                    end if
                end if
            end associate
        end do
    end function affixed

    logical function compound(d, word) result(ok)
        !! Two or three words, each at least COMPOUNDMIN characters, the
        !! first marked to begin a compound, a middle one to stand inside,
        !! the last to end one (or all marked as compound words).
        type(dict_t), intent(in) :: d
        character(*), intent(in) :: word
        integer :: i, j
        ok = .false.
        if (d%compound_flag < 0 .and. d%compound_begin < 0) return
        if (len(word) < 2 * d%compound_min) return
        do i = d%compound_min, len(word) - d%compound_min
            if (iand(iachar(word(i + 1:i + 1)), 192) == 128) cycle
            if (.not. compound_part(d, word(1:i), 1)) cycle
            if (compound_part(d, word(i + 1:), 3)) then
                ok = .true.
                return
            end if
            do j = i + d%compound_min, len(word) - d%compound_min
                if (iand(iachar(word(j + 1:j + 1)), 192) == 128) cycle
                if (.not. compound_part(d, word(i + 1:j), 2)) cycle
                if (compound_part(d, word(j + 1:), 3)) then
                    ok = .true.
                    return
                end if
            end do
        end do
    end function compound

    logical function compound_part(d, part, where) result(ok)
        !! A compound's first (1), middle (2) or last (3) part, as written or
        !! with a capital (German nouns in the list), itself or affixed by a
        !! rule that lets the form into compounds.
        type(dict_t), intent(in) :: d
        character(*), intent(in) :: part
        integer, intent(in) :: where
        integer :: flag
        flag = d%compound_flag
        select case (where)
        case (1)
            if (d%compound_begin >= 0) flag = d%compound_begin
        case (2)
            if (d%compound_middle >= 0) flag = d%compound_middle
        case (3)
            if (d%compound_end >= 0) flag = d%compound_end
        end select
        ok = .false.
        if (flag < 0) return
        ok = entry_ok(d, part, flag, .true.)
        if (.not. ok .and. where > 1) ok = entry_ok(d, upper_first(part), flag, .true.)
        if (ok) return
        if (d%permit_flag >= 0 .or. where == 3) then
            ok = affixed_compound(part)
            if (.not. ok .and. where > 1) ok = affixed_compound(upper_first(part))
        end if
    contains
        logical function affixed_compound(w) result(found)
            character(*), intent(in) :: w
            integer :: r, la
            character(len=:), allocatable :: stem
            found = .false.
            do r = 1, d%n_rules
                associate (s => d%rules(r))
                    if (.not. s%suffix) cycle
                    ! inside a compound only forms the rule permits there
                    if (where < 3 .and. .not. any(s%next(1:s%n_next) == d%permit_flag)) cycle
                    la = len(s%add)
                    if (la >= len(w)) cycle
                    if (la > 0) then
                        if (w(len(w) - la + 1:) /= s%add) cycle
                    end if
                    stem = w(1:len(w) - la) // s%strip
                    if (.not. cond_ok(s%cond, stem, .true.)) cycle
                    if (entry_ok(d, stem, s%flag, .true.) .and. entry_ok(d, stem, flag, .true.)) then
                        found = .true.
                        return
                    end if
                end associate
            end do
        end function affixed_compound
    end function compound_part

    logical function has(d, at, flag)
        type(dict_t), intent(in) :: d
        integer(int64), intent(in) :: at
        integer, intent(in) :: flag
        integer :: n
        has = .false.
        if (flag < 0) return
        n = d%flags(at)
        has = any(d%flags(at + 1:at + n) == flag)
    end function has

    logical function cond_ok(cond, stem, at_end) result(ok)
        !! Hunspell's condition (".", letters, [abc], [^abc]) at the stem's
        !! end for suffixes, at its start for prefixes, by characters.
        character(*), intent(in) :: cond, stem
        logical, intent(in) :: at_end
        character(len=16), allocatable :: units(:)
        integer :: nu, nc, i, j, k
        character(len=:), allocatable :: chars(:)
        logical :: neg, hit
        ok = .true.
        if (cond == "." .or. len(cond) == 0) return
        call split_units(cond, units, nu)
        call split_chars(stem, chars, nc)
        ok = .false.
        if (nc < nu) return
        do i = 1, nu
            if (at_end) then
                j = nc - nu + i
            else
                j = i
            end if
            associate (u => units(i))
                if (trim(u) == ".") cycle
                if (u(1:1) == "[") then
                    neg = u(2:2) == "^"
                    k = merge(3, 2, neg)
                    hit = index(u(k:len_trim(u) - 1), trim(chars(j))) > 0
                    if (hit .eqv. neg) return
                else
                    if (trim(u) /= trim(chars(j))) return
                end if
            end associate
        end do
        ok = .true.
    end function cond_ok

    subroutine split_units(cond, units, n)
        character(*), intent(in) :: cond
        character(len=16), allocatable, intent(out) :: units(:)
        integer, intent(out) :: n
        integer :: i, j
        allocate (units(len(cond)))
        n = 0
        i = 1
        do while (i <= len(cond))
            n = n + 1
            if (cond(i:i) == "[") then
                j = index(cond(i:), "]")
                if (j == 0) j = len(cond) - i + 1
                units(n) = cond(i:i + j - 1)
                i = i + j
            else
                j = clen(cond(i:i))
                units(n) = cond(i:i + j - 1)
                i = i + j
            end if
        end do
    end subroutine split_units

    subroutine split_chars(s, chars, n)
        character(*), intent(in) :: s
        character(len=:), allocatable, intent(out) :: chars(:)
        integer, intent(out) :: n
        integer :: i, j
        allocate (character(len=4) :: chars(len(s)))
        n = 0
        i = 1
        do while (i <= len(s))
            j = clen(s(i:i))
            n = n + 1
            chars(n) = s(i:min(len(s), i + j - 1))
            i = i + j
        end do
    end subroutine split_chars

    integer function dict_of(lang) result(k)
        !! The dictionary of `lang`, read on first use.
        character(*), intent(in) :: lang
        type(dict_t), allocatable :: more(:)
        character(len=:), allocatable :: tag
        tag = lang
        if (len(tag) == 0) tag = "en-US"
        do k = 1, n_dicts
            if (dicts(k)%lang == tag) return
        end do
        if (.not. allocated(dicts)) allocate (dicts(4))
        if (n_dicts == size(dicts)) then
            allocate (more(2 * n_dicts))
            more(1:n_dicts) = dicts
            call move_alloc(more, dicts)
        end if
        n_dicts = n_dicts + 1
        k = n_dicts
        dicts(k)%lang = tag
        call load(dicts(k), tag)
    end function dict_of

    subroutine load(d, tag)
        type(dict_t), intent(inout) :: d
        character(*), intent(in) :: tag
        character(len=:), allocatable :: base, aff, dic
        integer :: k
        logical :: there
        base = ""
        do k = 1, size(DIRS)
            base = trim(DIRS(k)) // "/" // locale(tag)
            inquire (file=base // ".dic", exist=there)
            if (there) exit
            base = trim(DIRS(k)) // "/" // main_locale(tag)
            inquire (file=base // ".dic", exist=there)
            if (there) exit
            base = ""
        end do
        if (len(base) == 0) return
        if (.not. read_text(base // ".aff", aff)) return
        if (.not. read_text(base // ".dic", dic)) return
        call load_affixes(d, aff)
        call load_words(d, dic)
        d%found = d%words%count > 0
    end subroutine load

    function locale(tag) result(s)
        character(*), intent(in) :: tag
        character(len=:), allocatable :: s
        integer :: i
        s = tag
        i = index(s, "-")
        if (i > 0) s(i:i) = "_"
        if (len(s) >= 5) s(4:5) = upper_ascii(s(4:5))
    end function locale

    function main_locale(tag) result(s)
        character(*), intent(in) :: tag
        character(len=:), allocatable :: s
        s = tag(1:min(2, len(tag)))
        select case (s)
        case ("en")
            s = "en_US"
        case ("da")
            s = "da_DK"
        case default
            s = s // "_" // upper_ascii(s)
        end select
    end function main_locale

    logical function read_text(path, text) result(ok)
        !! A file's text, Latin-1 files (SET ISO8859-1) turned into UTF-8.
        character(*), intent(in) :: path
        character(len=:), allocatable, intent(out) :: text
        integer(int8), allocatable :: bytes(:)
        type(status_t) :: st
        call read_file(path, bytes, st)
        ok = st%ok()
        if (.not. ok) return
        allocate (character(len=size(bytes)) :: text)
        text = transfer(bytes, text)
    end function read_text

    subroutine load_affixes(d, text)
        type(dict_t), intent(inout) :: d
        character(*), intent(in) :: text
        character(len=:), allocatable :: line, f(:)
        integer :: pos, nf, i, count, k
        logical :: latin1
        latin1 = index(text(1:min(len(text), 2000)), "SET ISO8859-1") > 0
        allocate (d%rules(1024))
        pos = 1
        do while (next_line(text, pos, line))
            if (latin1) line = from_latin1(line)
            call fields(line, f, nf)
            if (nf < 2) cycle
            select case (trim(f(1)))
            case ("FLAG")
                d%flag_type = trim(f(2))
            case ("COMPOUNDFLAG")
                d%compound_flag = flag_code(d, trim(f(2)))
            case ("COMPOUNDBEGIN")
                d%compound_begin = flag_code(d, trim(f(2)))
            case ("COMPOUNDMIDDLE")
                d%compound_middle = flag_code(d, trim(f(2)))
            case ("COMPOUNDEND")
                d%compound_end = flag_code(d, trim(f(2)))
            case ("ONLYINCOMPOUND")
                d%only_in_compound = flag_code(d, trim(f(2)))
            case ("COMPOUNDPERMITFLAG")
                d%permit_flag = flag_code(d, trim(f(2)))
            case ("NEEDAFFIX")
                d%need_affix = flag_code(d, trim(f(2)))
            case ("FORBIDDENWORD")
                d%forbidden = flag_code(d, trim(f(2)))
            case ("COMPOUNDMIN")
                read (f(2), *, iostat=i) d%compound_min
            case ("PFX", "SFX")
                ! a header (flag, cross product, count), then its rules
                if (nf < 4) cycle
                if (verify(trim(f(4)), "0123456789") /= 0) cycle
                read (f(4), *, iostat=i) count
                if (i /= 0) cycle
                do k = 1, count
                    if (.not. next_line(text, pos, line)) exit
                    if (latin1) line = from_latin1(line)
                    call add_rule(d, line, trim(f(1)) == "SFX", flag_code(d, trim(f(2))), trim(f(3)) == "Y")
                end do
            end select
        end do
    end subroutine load_affixes

    subroutine add_rule(d, line, suffix, flag, cross)
        type(dict_t), intent(inout) :: d
        character(*), intent(in) :: line
        logical, intent(in) :: suffix, cross
        integer, intent(in) :: flag
        character(len=:), allocatable :: f(:), add, conts
        integer :: nf, slash
        type(rule_t), allocatable :: more(:)
        call fields(line, f, nf)
        if (nf < 4) return
        if (d%n_rules == size(d%rules)) then
            allocate (more(2 * d%n_rules))
            more(1:d%n_rules) = d%rules(1:d%n_rules)
            call move_alloc(more, d%rules)
        end if
        d%n_rules = d%n_rules + 1
        associate (r => d%rules(d%n_rules))
            r%suffix = suffix
            r%cross = cross
            r%flag = flag
            r%strip = trim(f(3))
            if (r%strip == "0") r%strip = ""
            add = trim(f(4))
            conts = ""
            slash = index(add, "/")
            if (slash > 0) then
                conts = add(slash + 1:)
                add = add(1:slash - 1)
            end if
            if (add == "0") add = ""
            r%add = add
            r%cond = "."
            if (nf >= 5) r%cond = trim(f(5))
            call parse_flags(d, conts, r%next, r%n_next)
        end associate
    end subroutine add_rule

    subroutine load_words(d, text)
        type(dict_t), intent(inout) :: d
        character(*), intent(in) :: text
        character(len=:), allocatable :: line, word, fl
        integer :: pos, slash, sp, n, k
        integer :: codes(MAXF)
        integer(int64) :: at
        logical :: first, latin1
        latin1 = .false.
        allocate (d%flags(65536))
        pos = 1
        first = .true.
        do while (next_line(text, pos, line))
            if (first) then
                first = .false.
                cycle
            end if
            if (len(line) == 0) cycle
            if (line(1:1) == achar(9) .or. line(1:1) == "#") cycle
            sp = scan(line, " " // achar(9))
            if (sp > 0) line = line(1:sp - 1)
            ! a slash escaped as "\/" belongs to the word
            slash = index(line, "/", back=.true.)
            if (slash > 1) then
                if (line(slash - 1:slash - 1) == "\") slash = 0
            end if
            if (slash > 0) then
                word = line(1:slash - 1)
                fl = line(slash + 1:)
            else
                word = line
                fl = ""
            end if
            if (len(word) == 0) cycle
            call parse_flags(d, fl, codes, n)
            do while (d%n_flags + n + 2 > size(d%flags))
                call grow(d%flags)
            end do
            ! an entry: its flags' count, the flags and the next homonym's entry
            if (d%words%get(word, at)) then
                do while (d%flags(at + d%flags(at) + 1) > 0)
                    at = d%flags(at + d%flags(at) + 1)
                end do
                d%flags(at + d%flags(at) + 1) = d%n_flags + 1
            else
                call d%words%set(word, int(d%n_flags + 1, int64))
            end if
            d%flags(d%n_flags + 1) = n
            do k = 1, n
                d%flags(d%n_flags + 1 + k) = codes(k)
            end do
            d%flags(d%n_flags + n + 2) = 0
            d%n_flags = d%n_flags + n + 2
        end do
        if (latin1) continue
    end subroutine load_words

    subroutine parse_flags(d, s, codes, n)
        !! Flags of an entry or rule by the dictionary's FLAG type.
        type(dict_t), intent(in) :: d
        character(*), intent(in) :: s
        integer, intent(out) :: codes(MAXF), n
        integer :: i, j, v, ios
        n = 0
        codes = 0
        select case (trim(d%flag_type))
        case ("long")
            do i = 1, len(s) - 1, 2
                if (n == MAXF) exit
                n = n + 1
                codes(n) = 256 * iachar(s(i:i)) + iachar(s(i + 1:i + 1))
            end do
        case ("num")
            i = 1
            do while (i <= len(s))
                j = index(s(i:), ",")
                if (j == 0) j = len(s) - i + 2
                read (s(i:i + j - 2), *, iostat=ios) v
                if (ios == 0 .and. n < MAXF) then
                    n = n + 1
                    codes(n) = v
                end if
                i = i + j
            end do
        case default
            ! one character each (UTF-8 characters for FLAG UTF-8)
            i = 1
            do while (i <= len(s))
                j = clen(s(i:i))
                if (n == MAXF) exit
                n = n + 1
                codes(n) = utf8_code(s(i:min(len(s), i + j - 1)))
                i = i + j
            end do
        end select
    end subroutine parse_flags

    integer function flag_code(d, s) result(c)
        type(dict_t), intent(in) :: d
        character(*), intent(in) :: s
        integer :: codes(MAXF), n
        call parse_flags(d, s, codes, n)
        c = -1
        if (n > 0) c = codes(1)
    end function flag_code

    integer function utf8_code(s) result(c)
        character(*), intent(in) :: s
        integer :: k
        c = iachar(s(1:1))
        do k = 2, len(s)
            c = c * 64 + iand(iachar(s(k:k)), 63)
        end do
    end function utf8_code

    logical function next_line(text, pos, line) result(more)
        character(*), intent(in) :: text
        integer, intent(inout) :: pos
        character(len=:), allocatable, intent(out) :: line
        integer :: e
        more = pos <= len(text)
        if (.not. more) then
            line = ""
            return
        end if
        e = index(text(pos:), achar(10))
        if (e == 0) then
            line = text(pos:)
            pos = len(text) + 1
        else
            line = text(pos:pos + e - 2)
            pos = pos + e
        end if
        if (len(line) > 0) then
            if (line(len(line):len(line)) == achar(13)) line = line(1:len(line) - 1)
        end if
    end function next_line

    subroutine fields(line, f, n)
        !! Fields of a line separated by spaces or tabs, up to a comment.
        character(*), intent(in) :: line
        character(len=:), allocatable, intent(out) :: f(:)
        integer, intent(out) :: n
        integer :: i, j, w
        w = max(1, len(line))
        allocate (character(len=w) :: f(16))
        n = 0
        i = 1
        do while (i <= len(line) .and. n < 16)
            do while (i <= len(line))
                if (line(i:i) /= " " .and. line(i:i) /= achar(9)) exit
                i = i + 1
            end do
            if (i > len(line)) exit
            if (line(i:i) == "#" .and. n == 0) exit
            j = i
            do while (j <= len(line))
                if (line(j:j) == " " .or. line(j:j) == achar(9)) exit
                j = j + 1
            end do
            n = n + 1
            f(n) = line(i:j - 1)
            i = j
        end do
    end subroutine fields

    subroutine grow(a)
        integer, allocatable, intent(inout) :: a(:)
        integer, allocatable :: b(:)
        allocate (b(2 * size(a)))
        b(1:size(a)) = a
        call move_alloc(b, a)
    end subroutine grow

    function from_latin1(s) result(t)
        character(*), intent(in) :: s
        character(len=:), allocatable :: t
        integer :: i, c
        t = ""
        do i = 1, len(s)
            c = iachar(s(i:i))
            if (c < 128) then
                t = t // s(i:i)
            else
                t = t // achar(192 + c / 64) // achar(128 + mod(c, 64))
            end if
        end do
    end function from_latin1

    pure integer function clen(c) result(n)
        character, intent(in) :: c
        integer :: b
        b = iachar(c)
        n = 1
        if (b >= 240) then
            n = 4
        else if (b >= 224) then
            n = 3
        else if (b >= 192) then
            n = 2
        end if
    end function clen

    logical function is_upper(c)
        !! An ASCII capital, or a Latin-1 capital's first UTF-8 byte (Ä, Ö, Ü).
        character, intent(in) :: c
        is_upper = c >= "A" .and. c <= "Z"
    end function is_upper

    logical function all_upper(s)
        character(*), intent(in) :: s
        integer :: i
        all_upper = .true.
        do i = 1, len(s)
            if (s(i:i) >= "a" .and. s(i:i) <= "z") all_upper = .false.
        end do
    end function all_upper

    function lower_first(s) result(t)
        character(*), intent(in) :: s
        character(len=len(s)) :: t
        t = s
        if (s(1:1) >= "A" .and. s(1:1) <= "Z") t(1:1) = achar(iachar(s(1:1)) + 32)
    end function lower_first

    function upper_first(s) result(t)
        !! The first letter as a capital (ASCII, and ä, ö, ü).
        character(*), intent(in) :: s
        character(len=:), allocatable :: t
        t = s
        if (s(1:1) >= "a" .and. s(1:1) <= "z") then
            t(1:1) = achar(iachar(s(1:1)) - 32)
        else if (len(s) >= 2 .and. iachar(s(1:1)) == 195) then
            if (iachar(s(2:2)) >= 160 .and. iachar(s(2:2)) <= 190) t(2:2) = achar(iachar(s(2:2)) - 32)
        end if
    end function upper_first

    function lower_all(s) result(t)
        character(*), intent(in) :: s
        character(len=len(s)) :: t
        integer :: i
        t = s
        do i = 1, len(s)
            if (s(i:i) >= "A" .and. s(i:i) <= "Z") t(i:i) = achar(iachar(s(i:i)) + 32)
            if (i > 1) then
                if (iachar(s(i - 1:i - 1)) == 195 .and. iachar(s(i:i)) >= 128 .and. iachar(s(i:i)) <= 158) &
                    t(i:i) = achar(iachar(s(i:i)) + 32)
            end if
        end do
    end function lower_all

    pure function upper_ascii(s) result(t)
        character(*), intent(in) :: s
        character(len=len(s)) :: t
        integer :: i
        t = s
        do i = 1, len(s)
            if (s(i:i) >= "a" .and. s(i:i) <= "z") t(i:i) = achar(iachar(s(i:i)) - 32)
        end do
    end function upper_ascii

end module office_spell
