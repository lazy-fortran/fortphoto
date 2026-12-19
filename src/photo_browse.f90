module photo_browse
    !! The folder view: subfolders and photo thumbnails in a grid, a selection
    !! of photos to open, print or change in one go.
    use iso_fortran_env, only: int8, int32
    !$ use omp_lib, only: omp_get_max_threads
    use fortui
    use fortui_files, only: file_parent, file_name, file_join, file_absolute, file_home
    use photo_image, only: image_t, image_thumbnail, image_glob, image_folders
    use photo_edit, only: edit_t
    use photo_batch, only: batch_t, batch_photo
    implicit none
    private
    public :: browse_open, browse_view, browse_selected, browse_folder, browse_select, &
        BROWSE_GO_NONE, BROWSE_GO_OPEN, BROWSE_GO_PRINT, BROWSE_GO_EDITOR

    integer, parameter :: BROWSE_GO_NONE = 0, BROWSE_GO_OPEN = 1, BROWSE_GO_PRINT = 2, BROWSE_GO_EDITOR = 3
    integer, parameter :: THUMB = 160
    real, parameter :: TILE_W = 184.0, TILE_H = 196.0, PANEL_W = 300.0
    ! Quarter turns clockwise of the Turn choices None, Left, Right, 180.
    integer, parameter :: TURNS(4) = [0, 3, 1, 2]
    ! Longest side of the Size choices; 0 keeps the size.
    integer, parameter :: SIDES(5) = [0, 3840, 2048, 1600, 1024]

    type :: thumb_t
        integer(int32), allocatable :: rgba(:, :)
        integer :: gen = 0
        logical :: done = .false.
    end type thumb_t

    character(len=:), allocatable :: folder, status
    character(len=:), allocatable :: folders(:), photos(:)
    type(thumb_t), allocatable :: thumbs(:)
    logical, allocatable :: chosen(:)
    integer :: anchor = 0, cursor = 0, loaded = 0
    real :: scroll = 0.0
    ! Size of the grid in the last frame, for keyboard steps and scrolling.
    real :: grid_w = TILE_W, grid_h = TILE_H
    type(canvas_view_t) :: view
    type(file_dialog_t) :: chooser
    ! Batch recipe and its run: the photos still to do and how many failed.
    type(batch_t) :: recipe
    integer :: turn_tab = 1, kind_tab = 1, size_tab = 1, batch_next = 0, batch_failed = 0
    character(len=:), allocatable :: batch_list(:)

contains

    subroutine browse_open(dir)
        !! Show the photos and subfolders of `dir`.
        character(*), intent(in) :: dir
        folder = file_absolute(dir)
        call image_folders(folder, folders)
        call image_glob(folder, photos)
        if (allocated(thumbs)) deallocate(thumbs)
        allocate(thumbs(size(photos)))
        chosen = spread(.false., 1, size(photos))
        anchor = 0
        cursor = 0
        if (size(photos) > 0) cursor = 1
        scroll = 0.0
        status = ""
        call ui_request_frame()
    end subroutine browse_open

    function browse_folder() result(dir)
        character(len=:), allocatable :: dir
        dir = ""
        if (allocated(folder)) dir = folder
    end function browse_folder

    subroutine browse_selected(paths)
        !! The chosen photos in folder order; the photo under the cursor when
        !! none is chosen.
        character(len=:), allocatable, intent(out) :: paths(:)
        integer :: n, k
        n = count(chosen)
        if (n == 0 .and. cursor > 0) then
            allocate(character(len(photos)) :: paths(1))
            paths(1) = photos(cursor)
            return
        end if
        allocate(character(len(photos)) :: paths(n))
        n = 0
        do k = 1, size(photos)
            if (.not. chosen(k)) cycle
            n = n + 1
            paths(n) = photos(k)
        end do
    end subroutine browse_selected

    pure subroutine browse_select(chosen, anchor, k, toggle, extend)
        !! A click on photo k: alone, toggled (Ctrl) or the range from the
        !! anchor (Shift).
        logical, intent(inout) :: chosen(:)
        integer, intent(inout) :: anchor
        integer, intent(in) :: k
        logical, intent(in) :: toggle, extend
        if (extend .and. anchor > 0) then
            if (.not. toggle) chosen = .false.
            chosen(min(anchor, k):max(anchor, k)) = .true.
            return
        end if
        if (toggle) then
            chosen(k) = .not. chosen(k)
        else
            chosen = .false.
            chosen(k) = .true.
        end if
        anchor = k
    end subroutine browse_select

    integer function browse_view(doc, doc_name) result(action)
        !! One frame of the folder view. `doc` holds the edits of the photo
        !! open in the editor, which the batch can apply.
        type(edit_t), intent(in) :: doc
        character(*), intent(in) :: doc_name
        action = BROWSE_GO_NONE
        call file_dialog_poll(chooser)
        if (chooser%active) then
            call file_dialog_show(chooser)
            return
        end if
        if (chooser%status == FILE_ACCEPTED) then
            call browse_open(chooser%path)
            chooser%status = FILE_IDLE
        end if
        if (batch_next > 0) call batch_step(doc)
        call keys(action)
        call top_bar(action)
        call split_begin("browse", last=PANEL_W, gap=8.0)
        call grid(action)
        call split_next()
        call batch_panel(doc, doc_name)
        call split_end()
    end function browse_view

    ! --- frame parts ----------------------------------------------------------------

    subroutine top_bar(action)
        integer, intent(inout) :: action
        integer :: n
        n = count(chosen)
        call row_begin(6.0)
        call toolbar_begin("toolbar")
        call folder_open_button("folder", "Open folder", chooser, "Open folder", folder, icon="folder")
        if (tool_button("up", "Up one folder", "go-up", enabled=file_parent(folder) /= folder, &
            shortcut="alt+ArrowUp")) call browse_open(file_parent(folder))
        call toolbar_separator()
        if (tool_button("open", "Open in the editor", "document-open", enabled=cursor > 0)) &
            action = BROWSE_GO_OPEN
        if (tool_button("print", merge("Print selected", "Print         ", n > 0), "document-print", &
            enabled=cursor > 0, shortcut="mod+p")) action = BROWSE_GO_PRINT
        call toolbar_separator()
        if (tool_button("all", "Select all", "edit-select-all", enabled=size(photos) > 0, &
            shortcut="mod+a")) chosen = .true.
        if (tool_button("none", "Select none", "edit-clear", enabled=n > 0, shortcut="mod+d")) &
            chosen = .false.
        call toolbar_separator()
        if (tool_button("editor", "Editor", "image-x-generic")) action = BROWSE_GO_EDITOR
        call toolbar_end()
        if (len(status) > 0) then
            call text(status, tone=UI_TONE_ATTENTION, ellipsis=.true.)
        else
            call text(folder // ", " // ui_str(size(photos)) // " photos, " // ui_str(n) // &
                " selected", style=UI_CAPTION, ellipsis=.true.)
        end if
        call row_end()
    end subroutine top_bar

    subroutine keys(action)
        integer, intent(inout) :: action
        integer :: step
        if (ui_shortcut("mod+a", label="Select all")) chosen = .true.
        if (ui_shortcut("mod+d", label="Select none")) chosen = .false.
        if (ui_shortcut("mod+p", label="Print") .and. cursor > 0) action = BROWSE_GO_PRINT
        if (ui_shortcut("alt+ArrowUp", label="Up folder") .or. ui_key_pressed(KEY_BACKSPACE)) &
            call browse_open(file_parent(folder))
        if (size(photos) == 0) return
        step = 0
        if (ui_key_pressed(KEY_ARROW_RIGHT)) step = 1
        if (ui_key_pressed(KEY_ARROW_LEFT)) step = -1
        if (ui_key_pressed(KEY_ARROW_DOWN)) step = columns()
        if (ui_key_pressed(KEY_ARROW_UP)) step = -columns()
        if (step /= 0) then
            cursor = max(1, min(size(photos), cursor + step))
            call browse_select(chosen, anchor, cursor, .false., .false.)
            call reveal(cursor)
        end if
        if (ui_key_pressed(KEY_ENTER) .and. cursor > 0) action = BROWSE_GO_OPEN
    end subroutine keys

    integer function columns()
        columns = max(1, int(grid_w / TILE_W))
    end function columns

    subroutine reveal(k)
        !! Scroll so the tile of photo k is in view.
        integer, intent(in) :: k
        real :: top
        top = real((size(folders) + k - 1) / columns()) * TILE_H
        if (top < scroll) scroll = top
        if (top + TILE_H > scroll + grid_h) scroll = top + TILE_H - grid_h
    end subroutine reveal

    subroutine grid(action)
        integer, intent(inout) :: action
        type(canvas_events_t) :: ev
        integer :: cols, n, first, last, k, hit
        real :: x, y, total
        integer(int32), save :: blue(1, 1), plate(1, 1), folder_px(1, 1)
        blue = ui_rgba(51, 120, 220)
        plate = ui_rgba(64, 66, 72)
        folder_px = ui_rgba(214, 170, 72)
        call canvas_begin("grid", view, ev, fill=ui_rgba(46, 48, 54))
        grid_w = ev%width
        grid_h = ev%height
        cols = columns()
        n = size(folders) + size(photos)
        total = real((n + cols - 1) / cols) * TILE_H
        scroll = max(0.0, min(scroll - 60.0 * ev%wheel, total - ev%height))
        first = int(scroll / TILE_H) * cols + 1
        last = min(n, (int((scroll + ev%height) / TILE_H) + 1) * cols)
        call load_thumbs(first, last)
        do k = first, last
            x = real(mod(k - 1, cols)) * TILE_W
            y = real((k - 1) / cols) * TILE_H - scroll
            if (k <= size(folders)) then
                call canvas_image("folder" // ui_str(k), 1, folder_px, x + 32.0, y + 40.0, TILE_W - 64.0, 100.0)
                call canvas_label(x + 0.5 * TILE_W, y + 150.0, short(trim(folders(k))), 13.0, &
                    ui_rgba(230, 230, 230))
            else
                call tile(k - size(folders), x, y)
            end if
        end do
        if (n == 0) call canvas_label(0.5 * ev%width, 40.0, "No photos or folders here", 15.0, &
            ui_rgba(200, 200, 200))
        if (ev%clicked .or. ev%double_clicked) then
            hit = 0
            if (ev%local_x < real(cols) * TILE_W) &
                hit = int((ev%local_y + scroll) / TILE_H) * cols + int(ev%local_x / TILE_W) + 1
            if (hit >= 1 .and. hit <= size(folders)) then
                if (ev%double_clicked) call browse_open(file_join(folder, trim(folders(hit))))
            else if (hit > size(folders) .and. hit <= n) then
                k = hit - size(folders)
                cursor = k
                if (ev%double_clicked) then
                    call browse_select(chosen, anchor, k, .false., .false.)
                    action = BROWSE_GO_OPEN
                else
                    call browse_select(chosen, anchor, k, iand(ev%mods, MOD_CTRL + MOD_META) /= 0, &
                        iand(ev%mods, MOD_SHIFT) /= 0)
                end if
            end if
        end if
        call canvas_end(view)
    contains
        subroutine tile(p, x, y)
            integer, intent(in) :: p
            real, intent(in) :: x, y
            real :: w, h, s
            if (chosen(p)) call canvas_image("chosen" // ui_str(p), 1, blue, x + 2.0, y + 2.0, TILE_W - 4.0, &
                TILE_H - 4.0)
            if (p == cursor) call canvas_image("cursor", 1, blue, x + 2.0, y + TILE_H - 6.0, &
                TILE_W - 4.0, 4.0)
            if (thumbs(p)%done .and. allocated(thumbs(p)%rgba)) then
                w = real(size(thumbs(p)%rgba, 1))
                h = real(size(thumbs(p)%rgba, 2))
                s = real(THUMB) / max(w, h)
                call canvas_image("t" // ui_str(p), thumbs(p)%gen, thumbs(p)%rgba, &
                    x + 0.5 * (TILE_W - w * s), y + 12.0 + 0.5 * (THUMB - h * s), w * s, h * s)
            else
                call canvas_image("plate" // ui_str(p), 1, plate, x + 12.0, y + 12.0, TILE_W - 24.0, real(THUMB))
            end if
            call canvas_label(x + 0.5 * TILE_W, y + THUMB + 16.0, short(file_name(trim(photos(p)))), &
                12.0, ui_rgba(230, 230, 230))
        end subroutine tile
    end subroutine grid

    function short(name) result(t)
        character(*), intent(in) :: name
        character(len=:), allocatable :: t
        t = name
        if (len(t) > 24) t = name(1:11) // "..." // name(len(name) - 9:)
    end function short

    subroutine load_thumbs(first, last)
        !! Decode the missing thumbnails among tiles first..last, as many at
        !! once as there are threads, and ask for another frame for the rest.
        integer, intent(in) :: first, last
        integer, allocatable :: todo(:)
        type(image_t), allocatable :: got(:)
        character(len=:), allocatable :: msg
        integer :: k, p, n, budget
        budget = 4
        !$ budget = max(1, omp_get_max_threads())
        allocate(todo(budget))
        n = 0
        do k = max(first, size(folders) + 1), last
            p = k - size(folders)
            if (thumbs(p)%done) cycle
            if (n == budget) then
                call ui_request_frame()
                exit
            end if
            n = n + 1
            todo(n) = p
        end do
        if (n == 0) return
        allocate(got(n))
        !$omp parallel do schedule(dynamic) private(msg)
        do k = 1, n
            call image_thumbnail(trim(photos(todo(k))), THUMB, got(k), msg)
        end do
        !$omp end parallel do
        do k = 1, n
            p = todo(k)
            thumbs(p)%done = .true.
            if (got(k)%width == 0) cycle
            call pack(got(k), thumbs(p)%rgba)
            loaded = loaded + 1
            thumbs(p)%gen = loaded
        end do
        call ui_request_frame()
    end subroutine load_thumbs

    subroutine pack(img, rgba)
        type(image_t), intent(in) :: img
        integer(int32), allocatable, intent(out) :: rgba(:, :)
        integer :: x, y
        allocate(rgba(img%width, img%height))
        do y = 1, img%height
            do x = 1, img%width
                rgba(x, y) = ui_rgba(iand(int(img%rgb(1, x, y)), 255), &
                    iand(int(img%rgb(2, x, y)), 255), iand(int(img%rgb(3, x, y)), 255))
            end do
        end do
    end subroutine pack

    ! --- batch ----------------------------------------------------------------------

    subroutine batch_panel(doc, doc_name)
        type(edit_t), intent(in) :: doc
        character(*), intent(in) :: doc_name
        integer :: n
        character(len=:), allocatable :: paths(:)
        call column_begin(6.0)
        call text("Change photos", style=UI_HEADING)
        call browse_selected(paths)
        n = size(paths)
        if (doc%active > 0) then
            if (checkbox("edits", recipe%edits, "Edits of " // short(doc_name) // " (" // &
                ui_str(doc%active) // merge(" step) ", " steps)", doc%active == 1))) continue
        else
            recipe%edits = .false.
            call text("Open a photo and edit it to repeat its edits here.", style=UI_CAPTION, &
                width=PANEL_W - 8.0)
        end if
        call text("Turn", style=UI_CAPTION)
        if (tabs("turn", [character(6) :: "None", "Left", "Right", "180"], turn_tab)) continue
        recipe%turns = TURNS(turn_tab)
        if (checkbox("flip", recipe%flip, "Flip horizontally")) continue
        if (checkbox("levels", recipe%auto_levels, "Auto levels")) continue
        call text("Longest side in pixels, smaller photos stay as they are", style=UI_CAPTION)
        if (tabs("size", [character(5) :: "Keep", "3840", "2048", "1600", "1024"], &
            size_tab, width=PANEL_W - 8.0)) continue
        recipe%longest = SIDES(size_tab)
        call text("Save as", style=UI_CAPTION)
        if (tabs("kind", [character(4) :: "JPEG", "PNG"], kind_tab)) continue
        recipe%kind = merge("jpg", "png", kind_tab == 1)
        if (batch_next > 0) then
            call text("Changing photo " // ui_str(batch_next) // " of " // &
                ui_str(size(batch_list)) // "...", width=PANEL_W - 8.0)
            if (button("cancel", "Stop")) then
                status = "Stopped after " // ui_str(batch_next - 1) // " photos."
                batch_next = 0
            end if
        else if (button("run", "Save " // ui_str(n) // merge(" new file ", " new files", n == 1), &
                emphasis=UI_EMPHASIS_PRIMARY, enabled=n > 0 .and. changes())) then
            batch_list = paths
            batch_next = 1
            batch_failed = 0
            call ui_request_frame()
        end if
        call text("New files go next to the photos as name-edited.jpg.", style=UI_CAPTION)
        call text("The photos themselves stay unchanged.", style=UI_CAPTION)
        call column_end()
    end subroutine batch_panel

    logical function changes()
        changes = recipe%edits .or. recipe%flip .or. recipe%auto_levels .or. &
            recipe%turns /= 0 .or. recipe%longest > 0 .or. kind_tab == 2
    end function changes

    subroutine batch_step(doc)
        !! One photo per frame, so the window keeps answering.
        type(edit_t), intent(in) :: doc
        character(len=:), allocatable :: target, message
        call batch_photo(recipe, doc, trim(batch_list(batch_next)), target, message)
        if (len(message) > 0) batch_failed = batch_failed + 1
        batch_next = batch_next + 1
        if (batch_next > size(batch_list)) then
            batch_next = 0
            status = "Saved " // ui_str(size(batch_list) - batch_failed) // " new files"
            if (batch_failed > 0) status = status // ", " // ui_str(batch_failed) // " failed"
            call browse_rescan()
        end if
        call ui_request_frame()
    end subroutine batch_step

    subroutine browse_rescan()
        !! The folder again, with the new files, keeping the loaded thumbnails
        !! and the selection of photos that are still there.
        character(len=:), allocatable :: old(:)
        type(thumb_t), allocatable :: old_thumbs(:)
        logical, allocatable :: old_chosen(:)
        integer :: k, j
        call move_alloc(photos, old)
        call move_alloc(thumbs, old_thumbs)
        call move_alloc(chosen, old_chosen)
        call image_glob(folder, photos)
        allocate(thumbs(size(photos)))
        allocate(chosen(size(photos)))
        chosen = .false.
        do k = 1, size(photos)
            do j = 1, size(old)
                if (trim(old(j)) == trim(photos(k))) exit
            end do
            if (j > size(old)) cycle
            call move_alloc(old_thumbs(j)%rgba, thumbs(k)%rgba)
            thumbs(k)%gen = old_thumbs(j)%gen
            thumbs(k)%done = old_thumbs(j)%done
            chosen(k) = old_chosen(j)
        end do
        cursor = min(max(cursor, 0), size(photos))
    end subroutine browse_rescan
end module photo_browse
