PROGRAM buat_tabel_ndl
    IMPLICIT NONE

    INTEGER, PARAMETER :: N_DATA = 7
    INTEGER :: kedalaman(N_DATA), ndl_max(N_DATA)

    ! Isi array 1D referensi kedalaman (meter) dan batas NDL (menit)
    kedalaman = (/ 12,  15, 18, 21, 24, 27, 30 /)
    ndl_max   = (/ 163, 92, 60, 48, 39, 30, 25 /)

    ! Buka dan tulis ke file biner (.dat)
    OPEN(UNIT=10, FILE='tabel_ndl.dat', FORM='UNFORMATTED', STATUS='REPLACE')
        WRITE(10) kedalaman
        WRITE(10) ndl_max
    CLOSE(10)

    PRINT *, '=================================================='
    PRINT *, 'File biner tabel_ndl.dat berhasil dibuat.'
    PRINT *, 'Silakan jalankan program utama: diving_planner'
    PRINT *, '=================================================='

END PROGRAM buat_tabel_ndl