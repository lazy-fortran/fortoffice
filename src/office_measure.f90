module office_measure
    !! Measurement of text by FortUI's fonts (fortfont on the desktop).
    use fortui, only: ui_text_advance, ui_font_metrics, ui_font_east_asian
    use fortui_measure, only: ui_font_substitute
    use fortui_fonts, only: font_lookup
    use fortfont, only: font_t, font_open_file, font_has
    use fortfont_find, only: font_find_office
    use office_layout, only: measurer_t
    implicit none
    private

    type, extends(measurer_t), public :: ui_measurer_t
    contains
        procedure :: advance => ui_advance
        procedure :: metrics => ui_metrics
        procedure :: has_family => ui_has_family
        procedure :: installed => ui_installed
        procedure :: covers => ui_covers
    end type ui_measurer_t

    ! the fonts asked whether they have a character
    type :: cover_t
        character(len=64) :: family = ""
        logical :: ok = .false.
        type(font_t) :: font
    end type cover_t
    type(cover_t), save :: covering(16)
    integer, save :: n_covering = 0

    ! families asked before, and whether they are installed
    character(len=64), save :: known(256)
    logical, save :: present_(256)
    integer, save :: n_known = 0

contains

    real function ui_advance(self, family, bold, italic, size, text, kern) result(w)
        class(ui_measurer_t), intent(inout) :: self
        character(*), intent(in) :: family, text
        logical, intent(in) :: bold, italic
        real, intent(in) :: size
        logical, intent(in), optional :: kern
        w = ui_text_advance(family, bold, italic, size, text, kern)
    end function ui_advance

    subroutine ui_metrics(self, family, bold, italic, size, ascent, descent, height)
        class(ui_measurer_t), intent(inout) :: self
        character(*), intent(in) :: family
        logical, intent(in) :: bold, italic
        real, intent(in) :: size
        real, intent(out) :: ascent, descent, height
        real :: win_ascent, win_descent, em
        if (self%powerpoint) then
            ! PowerPoint's single line is 1.2 times the size with the baseline
            ! at 0.9, whatever the font: the fit to PowerPoint's PDFs of the
            ! reference decks (Aptos, Calibri, Arial; ink score 0.873 with the
            ! fonts' own ascents, 0.878 with these)
            ascent = 0.9 * size
            descent = 0.3 * size
            height = 1.2 * size
            return
        end if
        call ui_font_metrics(family, bold, italic, size, ascent, descent, height)
        ! a Windows font: Word's line and baseline, also where the font is
        ! missing and a stand-in is drawn (Caladea for Cambria: 1.15 against
        ! 1.172 of the size) or where the installed font's tables give another
        ! line (Cambria from Windows Server 2025: 1.176)
        if (windows_latin(family, win_ascent, em)) then
            ascent = win_ascent * size
            height = em * size
            descent = height - ascent
            return
        end if
        ! Word's lines of Chinese, Japanese and Korean fonts are 1.3 times
        ! their Windows ascent and descent, the extra half above, half below;
        ! for a missing Windows font its own metrics, not its stand-in's
        if (.not. (windows_east_asian(family, win_ascent, win_descent) .and. &
            .not. self%installed(family))) then
            if (.not. ui_font_east_asian(family, bold, italic, win_ascent, win_descent)) return
        end if
        em = win_ascent + win_descent
        if (em <= 0.0) return
        ascent = (win_ascent + 0.15 * em) * size
        descent = (win_descent + 0.15 * em) * size
        height = 1.3 * em * size
    end subroutine ui_metrics

    logical function windows_latin(family, ascent, line) result(known)
        !! Baseline and line height, in ems, that Word 2024 gives Windows' and
        !! Office's common fonts: Windows ascent and the larger of the Windows
        !! and the typographic heights, or the typographic metrics where the
        !! font asks for them (OS/2 and hhea of the fonts in Windows 11).
        character(*), intent(in) :: family
        real, intent(out) :: ascent, line
        known = .true.
        select case (family)
        case ("Calibri", "Calibri Light", "Candara", "Constantia", "Corbel")
            ascent = 1950.0 / 2048.0
            line = 2500.0 / 2048.0
        case ("Cambria")
            ascent = 1946.0 / 2048.0
            line = 2401.0 / 2048.0
        case ("Segoe UI", "Segoe UI Light")
            ascent = 2210.0 / 2048.0
            line = 2724.0 / 2048.0
        case ("Consolas")
            ascent = 1884.0 / 2048.0
            line = 2398.0 / 2048.0
        case ("Book Antiqua")
            ascent = 1967.0 / 2048.0
            line = 2545.0 / 2048.0
        case ("Palatino Linotype")
            ascent = 2150.0 / 2048.0
            line = 2763.0 / 2048.0
        case ("Garamond")
            ascent = 1765.0 / 2048.0
            line = 2304.0 / 2048.0
        case ("Century")
            ascent = 2019.0 / 2048.0
            line = 2462.0 / 2048.0
        case ("Century Gothic")
            ascent = 1989.0 / 2048.0
            line = 2511.0 / 2048.0
        case ("Arial")
            ascent = 1854.0 / 2048.0
            line = 2355.0 / 2048.0
        case ("Arial Narrow")
            ascent = 1888.0 / 2048.0
            line = 2350.0 / 2048.0
        case ("Times New Roman")
            ascent = 1825.0 / 2048.0
            line = 2355.0 / 2048.0
        case ("Courier New")
            ascent = 1705.0 / 2048.0
            line = 2320.0 / 2048.0
        case ("Tahoma")
            ascent = 2049.0 / 2048.0
            line = 2472.0 / 2048.0
        case ("Verdana")
            ascent = 2059.0 / 2048.0
            line = 2489.0 / 2048.0
        case ("Georgia")
            ascent = 1878.0 / 2048.0
            line = 2327.0 / 2048.0
        case ("Trebuchet MS")
            ascent = 1923.0 / 2048.0
            line = 2378.0 / 2048.0
        case ("Franklin Gothic Medium")
            ascent = 1877.0 / 2048.0
            line = 2322.0 / 2048.0
        case ("Lucida Sans Unicode")
            ascent = 2246.0 / 2048.0
            line = 3147.0 / 2048.0
        case ("Lucida Console")
            ascent = 1616.0 / 2048.0
            line = 2048.0 / 2048.0
        case ("Bookman Old Style")
            ascent = 1831.0 / 2048.0
            line = 2404.0 / 2048.0
        case ("Comic Sans MS")
            ascent = 2257.0 / 2048.0
            line = 2854.0 / 2048.0
        case ("Impact")
            ascent = 2066.0 / 2048.0
            line = 2498.0 / 2048.0
        case ("Aptos", "Aptos Display", "Aptos Light", "Aptos Narrow")
            ascent = 1923.0 / 2048.0
            line = 2500.0 / 2048.0
        case ("Microsoft Sans Serif")
            ascent = 1888.0 / 2048.0
            line = 2318.0 / 2048.0
        case ("Sylfaen")
            ascent = 2062.0 / 2048.0
            line = 2697.0 / 2048.0
        case ("Bahnschrift")
            ascent = 1626.0 / 2048.0
            line = 2458.0 / 2048.0
        case ("Symbol")
            ascent = 2059.0 / 2048.0
            line = 2509.0 / 2048.0
        case ("Wingdings")
            ascent = 1841.0 / 2048.0
            line = 2273.0 / 2048.0
        case default
            known = .false.
            ascent = 0.0
            line = 0.0
        end select
    end function windows_latin

    logical function windows_east_asian(family, win_ascent, win_descent) result(known)
        !! The Windows ascent and descent, in ems, of Windows' Chinese,
        !! Japanese and Korean standard fonts (OS/2 usWinAscent, usWinDescent).
        character(*), intent(in) :: family
        real, intent(out) :: win_ascent, win_descent
        known = .true.
        select case (family)
        case ("SimSun", "NSimSun", "宋体", "新宋体", "SimHei", "黑体", "FangSong", "仿宋", "KaiTi", "楷体", &
                "仿宋_GB2312", "楷体_GB2312", "MS Gothic", "MS Mincho", "MS PGothic", "MS PMincho", &
                "ＭＳ ゴシック", "ＭＳ 明朝", "ＭＳ Ｐゴシック", "ＭＳ Ｐ明朝")
            win_ascent = 220.0 / 256.0
            win_descent = 36.0 / 256.0
        case ("Malgun Gothic", "맑은 고딕")
            win_ascent = 2229.0 / 2048.0
            win_descent = 495.0 / 2048.0
        case ("Yu Gothic", "游ゴシック")
            win_ascent = 2017.0 / 2048.0
            win_descent = 619.0 / 2048.0
        case ("Microsoft YaHei", "微软雅黑")
            win_ascent = 2167.0 / 2048.0
            win_descent = 536.0 / 2048.0
        case ("Microsoft JhengHei", "微軟正黑體")
            win_ascent = 2203.0 / 2048.0
            win_descent = 521.0 / 2048.0
        case default
            known = .false.
            win_ascent = 0.0
            win_descent = 0.0
        end select
    end function windows_east_asian

    logical function ui_has_family(self, family) result(yes)
        !! Installed, or replaced by a metric-compatible font.
        class(ui_measurer_t), intent(inout) :: self
        character(*), intent(in) :: family
        character(len=:), allocatable :: path
        integer :: k
        do k = 1, n_known
            if (known(k) == family) then
                yes = present_(k)
                return
            end if
        end do
        call font_lookup(family, "", 0, path)
        yes = len(path) > 0 .or. len(ui_font_substitute(family)) > 0
        if (n_known < size(known)) then
            n_known = n_known + 1
            known(n_known) = family
            present_(n_known) = yes
        end if
    end function ui_has_family

    logical function ui_installed(self, family) result(yes)
        !! The family itself is installed, not a substitute for it.
        class(ui_measurer_t), intent(inout) :: self
        character(*), intent(in) :: family
        character(len=:), allocatable :: path
        call font_lookup(family, "", 0, path)
        yes = len(path) > 0
    end function ui_installed

    logical function ui_covers(self, family, codepoint) result(yes)
        class(ui_measurer_t), intent(inout) :: self
        character(*), intent(in) :: family
        integer, intent(in) :: codepoint
        character(len=:), allocatable :: path, used
        integer :: k, idx
        do k = 1, n_covering
            if (covering(k)%family == family) then
                yes = covering(k)%ok
                if (yes) yes = font_has(covering(k)%font, codepoint)
                return
            end if
        end do
        yes = .false.
        if (n_covering == size(covering)) return
        n_covering = n_covering + 1
        covering(n_covering)%family = family
        call font_find_office(family, "", path, idx, used)
        if (len(path) > 0) covering(n_covering)%ok = font_open_file(covering(n_covering)%font, path, 16, idx)
        yes = covering(n_covering)%ok
        if (yes) yes = font_has(covering(n_covering)%font, codepoint)
    end function ui_covers

end module office_measure
