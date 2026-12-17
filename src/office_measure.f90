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
        call ui_font_metrics(family, bold, italic, size, ascent, descent, height)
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
