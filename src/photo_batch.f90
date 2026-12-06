module photo_batch
    !! One recipe applied to many photos: the edits of the open photo, quarter
    !! turns, a flip, auto levels and a size limit, written as new files next
    !! to the originals.
    use iso_fortran_env, only: int8, int64
    use fortpix, only: pix_histogram, pix_auto_levels, pix_levels, pix_resize, pix_levels_t, &
        pix_is_identity
    use photo_image, only: image_t, image_load
    use photo_edit, only: edit_t, edit_render, step_t, new_step, edit_push, edit_reset, &
        STEP_TURN, STEP_FLIP
    use photo_export, only: export_photo
    implicit none
    private
    public :: batch_t, batch_render, batch_photo

    type :: batch_t
        !! turns: quarter turns clockwise (0..3). longest: the longer side in
        !! pixels at most, 0 for unchanged. kind: "jpg" or "png".
        logical :: edits = .false., flip = .false., auto_levels = .false.
        integer :: turns = 0, longest = 0, dpi = 300
        character(len=3) :: kind = "jpg"
    end type batch_t

contains

    subroutine batch_render(b, doc, src, img)
        !! The recipe applied to one photo. `doc` holds the edits of the open
        !! photo; positions are fractions, and sizes follow the photo's width.
        type(batch_t), intent(in) :: b
        type(edit_t), intent(in) :: doc
        integer(int8), intent(in) :: src(:, :, :)
        integer(int8), allocatable, intent(out) :: img(:, :, :)
        integer(int8), allocatable :: tmp(:, :, :)
        type(edit_t) :: own
        type(step_t) :: s
        integer(int64) :: hist(0:255, 4)
        type(pix_levels_t) :: lv
        real :: scale
        integer :: w, h, nw, nh
        img = src
        if (b%edits .and. doc%active > 0 .and. doc%width > 0) then
            scale = real(size(src, 2)) / real(doc%width)
            call edit_render(doc, src, 1, doc%active, tmp, scale)
            call move_alloc(tmp, img)
        end if
        call edit_reset(own, size(img, 2), size(img, 3))
        if (modulo(b%turns, 4) /= 0) then
            s = new_step(STEP_TURN)
            s%turns = modulo(b%turns, 4)
            call edit_push(own, s)
        end if
        if (b%flip) then
            s = new_step(STEP_FLIP)
            s%horizontal = .true.
            call edit_push(own, s)
        end if
        if (own%active > 0) then
            scale = 1.0
            call edit_render(own, img, 1, own%active, tmp, scale)
            call move_alloc(tmp, img)
        end if
        if (b%auto_levels) then
            call pix_histogram(img, hist)
            lv = pix_auto_levels(hist, 0.001)
            if (.not. pix_is_identity(lv)) then
                call pix_levels(img, lv, tmp)
                call move_alloc(tmp, img)
            end if
        end if
        w = size(img, 2)
        h = size(img, 3)
        if (b%longest > 0 .and. max(w, h) > b%longest) then
            if (w >= h) then
                nw = b%longest
                nh = max(1, nint(real(h) * real(b%longest) / real(w)))
            else
                nh = b%longest
                nw = max(1, nint(real(w) * real(b%longest) / real(h)))
            end if
            call pix_resize(img, nw, nh, tmp)
            call move_alloc(tmp, img)
        end if
    end subroutine batch_render

    subroutine batch_photo(b, doc, path, target, message)
        !! Load, apply and write one photo; `target` is the new file.
        type(batch_t), intent(in) :: b
        type(edit_t), intent(in) :: doc
        character(*), intent(in) :: path
        character(len=:), allocatable, intent(out) :: target, message
        type(image_t) :: photo
        integer(int8), allocatable :: img(:, :, :)
        target = ""
        call image_load(path, photo, message)
        if (len(message) > 0) return
        call batch_render(b, doc, photo%rgb, img)
        call export_photo(img, path, trim(b%kind), b%dpi, target, message)
    end subroutine batch_photo
end module photo_batch
