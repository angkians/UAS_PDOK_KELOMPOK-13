PROGRAM diving_planner
    IMPLICIT NONE

    ! Deklarasi variabel utama
    INTEGER, PARAMETER :: N_DATA = 7
    INTEGER :: kedalaman(N_DATA), ndl_max(N_DATA)
    INTEGER :: pilihan, t, ked_tabel, batas_ndl
    REAL :: z, rho, v_tabung, p_awal, sac
    REAL :: ata, v_butuh, p_sisa
    LOGICAL :: status_ok, aman_ndl
    CHARACTER(LEN=30) :: nama_lokasi
    CHARACTER(LEN=25) :: status_teks
    CHARACTER(LEN=1)  :: simpan_pilihan

    ! [M2] Muat database tabel NDL dari file biner
    CALL muat_tabel_ndl(kedalaman, ndl_max, status_ok)

    ! [M3] Cek apakah file biner berhasil dibaca
    IF (.NOT. status_ok) THEN
        PRINT *, 'ERROR: File tabel_ndl.dat tidak ditemukan!'
        PRINT *, 'Jalankan program buat_tabel_ndl terlebih dahulu.'
        STOP
    END IF

    ! [M4] Loop Menu Utama
    DO
        PRINT *, ''
        PRINT *, '===================================================='
        PRINT *, '      SCIENTIFIC DIVING PLANNER (SINGLE DIVE)       '
        PRINT *, '===================================================='
        PRINT *, '1. Hitung Rencana Penyelaman'
        PRINT *, '2. Lihat Riwayat Penyelaman (divelog.dat)'
        PRINT *, '3. Keluar'
        PRINT *, '----------------------------------------------------'
        WRITE(*, '(1X, A)', ADVANCE='NO') 'Pilih menu (1-3): '
        READ(*, *) pilihan

        ! [M5 - M7] Percabangan Menu Utama
        IF (pilihan == 1) THEN
            ! [M8] Input parameter penyelaman
            PRINT *, ''
            PRINT *, '--- INPUT DATA RENCANA PENYELAMAN ---'
            WRITE(*, '(1X, A)', ADVANCE='NO') 'Nama lokasi survei              : '
            READ(*, '(A)') nama_lokasi
            WRITE(*, '(1X, A)', ADVANCE='NO') 'Kedalaman target (meter)        : '
            READ(*, *) z
            WRITE(*, '(1X, A)', ADVANCE='NO') 'Durasi di dasar (menit)         : '
            READ(*, *) t
            WRITE(*, '(1X, A)', ADVANCE='NO') 'Densitas air (kg/m3, laut=1025) : '
            READ(*, *) rho
            WRITE(*, '(1X, A)', ADVANCE='NO') 'Volume tabung (liter, std=11.1) : '
            READ(*, *) v_tabung
            WRITE(*, '(1X, A)', ADVANCE='NO') 'Tekanan awal tabung (bar)       : '
            READ(*, *) p_awal
            WRITE(*, '(1X, A)', ADVANCE='NO') 'Laju napas SAC (L/menit)        : '
            READ(*, *) sac

            ! [M9] Validasi fisik input dan batas maksimum 30 meter
            IF (z <= 0.0 .OR. z > 30.0 .OR. t <= 0 .OR. rho <= 0.0 .OR. &
                v_tabung <= 0.0 .OR. p_awal <= 0.0 .OR. sac <= 0.0) THEN
                PRINT *, ''
                PRINT *, '[PERINGATAN] Input tidak valid! Pastikan semua nilai'
                PRINT *, 'bernilai positif dan kedalaman maksimal 30 meter.'
                CYCLE
            END IF

            ! [M10] Hitung fisika tekanan (ATA) dan sisa gas tabung (bar)
            ata     = hitung_ata(z, rho)
            p_sisa  = hitung_sisa_bar(ata, t, sac, v_tabung, p_awal)
            v_butuh = sac * ata * REAL(t)

            ! [M11] Cek batas tanpa dekompresi (NDL)
            CALL cek_ndl(z, t, kedalaman, ndl_max, ked_tabel, batas_ndl, aman_ndl)

            ! [M12] Evaluasi keputusan keselamatan
            IF ((.NOT. aman_ndl) .OR. (p_sisa < 50.0)) THEN
                status_teks = 'TIDAK AMAN'
            ELSE IF (z >= 12.0) THEN
                status_teks = 'AMAN + SAFETY STOP'
            ELSE
                status_teks = 'AMAN'
            END IF

            ! [M13] Tampilkan laporan lengkap (memakai 1X agar huruf kiri utuh)
            PRINT *, ''
            PRINT *, '===================================================='
            PRINT *, '           LAPORAN KELAYAKAN PENYELAMAN             '
            PRINT *, '===================================================='
            PRINT '(1X, A, A)',       'Lokasi Survei         : ', TRIM(nama_lokasi)
            PRINT '(1X, A, F6.1, A)', 'Kedalaman Aktual      : ', z, ' meter'
            PRINT '(1X, A, I4, A)',   'Pembulatan Tabel NDL  : ', ked_tabel, ' meter'
            PRINT '(1X, A, I4, A, I4, A)', &
                  'Durasi / Batas NDL    : ', t, ' mnt / ', batas_ndl, ' mnt'
            PRINT '(1X, A, F6.2, A)', 'Tekanan Absolut       : ', ata, ' ATA'
            PRINT '(1X, A, F7.1, A)', 'Total Udara Terpakai  : ', v_butuh, ' liter'
            PRINT '(1X, A, F6.1, A)', 'Sisa Tekanan Tabung   : ', p_sisa, ' bar (min. 50 bar)'
            PRINT *, '----------------------------------------------------'
            PRINT '(1X, A, A)',       'STATUS KESELAMATAN    : ', TRIM(status_teks)

            ! Rincian catatan atau alasan penolakan
            IF (TRIM(status_teks) == 'TIDAK AMAN') THEN
                IF (.NOT. aman_ndl) THEN
                    PRINT *, '-> ALASAN: Durasi melebihi batas NDL (risiko dekompresi).'
                END IF
                IF (p_sisa < 50.0) THEN
                    PRINT *, '-> ALASAN: Sisa udara tabung di bawah cadangan 50 bar.'
                END IF
            ELSE IF (TRIM(status_teks) == 'AMAN + SAFETY STOP') THEN
                PRINT *, '-> CATATAN: Wajib safety stop 3 menit di kedalaman 5 m.'
            ELSE
                PRINT *, '-> CATATAN: Seluruh parameter memenuhi batas aman.'
            END IF
            PRINT *, '===================================================='

            ! [M14 - M15] Opsi simpan ke file biner divelog.dat
            WRITE(*, '(1X, A)', ADVANCE='NO') 'Simpan hasil ke divelog.dat? (y/n): '
            READ(*, '(A)') simpan_pilihan
            IF (simpan_pilihan == 'y' .OR. simpan_pilihan == 'Y') THEN
                CALL simpan_divelog(nama_lokasi, z, t, ata, p_sisa, status_teks)
            END IF

        ELSE IF (pilihan == 2) THEN
            ! [M6] Tampilkan riwayat dari file biner
            CALL baca_divelog()

        ELSE IF (pilihan == 3) THEN
            ! [M7 & M16] Keluar program
            PRINT *, 'Program selesai. Selamat bertugas di lapangan!'
            EXIT

        ELSE
            PRINT *, '[PERINGATAN] Pilihan tidak valid. Masukkan angka 1, 2, atau 3.'
        END IF
    END DO

CONTAINS

    ! ====================================================================
    ! [F1] FUNCTION hitung_ata: Menghitung tekanan absolut (ATA)
    ! ====================================================================
    REAL FUNCTION hitung_ata(z_in, rho_in)
        IMPLICIT NONE
        REAL, INTENT(IN) :: z_in, rho_in
        REAL, PARAMETER :: G = 9.81, P_ATM = 101325.0
        REAL :: p_hidro

        p_hidro    = rho_in * G * z_in
        hitung_ata = (P_ATM + p_hidro) / P_ATM
    END FUNCTION hitung_ata

    ! ====================================================================
    ! [F2] FUNCTION hitung_sisa_bar: Menghitung sisa tekanan tabung (bar)
    ! ====================================================================
    REAL FUNCTION hitung_sisa_bar(ata_in, t_in, sac_in, v_tab, p_init)
        IMPLICIT NONE
        REAL, INTENT(IN)    :: ata_in, sac_in, v_tab, p_init
        INTEGER, INTENT(IN) :: t_in
        REAL :: v_terpakai, delta_p

        v_terpakai      = sac_in * ata_in * REAL(t_in)
        delta_p         = v_terpakai / v_tab
        hitung_sisa_bar = p_init - delta_p
    END FUNCTION hitung_sisa_bar

    ! ====================================================================
    ! [S1] SUBROUTINE muat_tabel_ndl: Membaca array 1D dari tabel_ndl.dat
    ! ====================================================================
    SUBROUTINE muat_tabel_ndl(ked_arr, ndl_arr, ok)
        IMPLICIT NONE
        INTEGER, INTENT(OUT) :: ked_arr(7), ndl_arr(7)
        LOGICAL, INTENT(OUT) :: ok
        INTEGER :: ios

        OPEN(UNIT=10, FILE='tabel_ndl.dat', FORM='UNFORMATTED', STATUS='OLD', IOSTAT=ios)
        IF (ios /= 0) THEN
            ok = .FALSE.
            RETURN
        END IF

        READ(10) ked_arr
        READ(10) ndl_arr
        CLOSE(10)
        ok = .TRUE.
    END SUBROUTINE muat_tabel_ndl

    ! ====================================================================
    ! [S2] SUBROUTINE cek_ndl: Pembulatan kedalaman & cek batas NDL
    ! ====================================================================
    SUBROUTINE cek_ndl(z_in, t_in, ked_arr, ndl_arr, ked_tbl, bts_ndl, aman)
        IMPLICIT NONE
        REAL, INTENT(IN)     :: z_in
        INTEGER, INTENT(IN)  :: t_in, ked_arr(7), ndl_arr(7)
        INTEGER, INTENT(OUT) :: ked_tbl, bts_ndl
        LOGICAL, INTENT(OUT) :: aman
        INTEGER :: k

        ked_tbl = ked_arr(7)
        bts_ndl = ndl_arr(7)

        DO k = 1, 7
            IF (z_in <= REAL(ked_arr(k))) THEN
                ked_tbl = ked_arr(k)
                bts_ndl = ndl_arr(k)
                EXIT
            END IF
        END DO

        IF (t_in <= bts_ndl) THEN
            aman = .TRUE.
        ELSE
            aman = .FALSE.
        END IF
    END SUBROUTINE cek_ndl

    ! ====================================================================
    ! [S3] SUBROUTINE simpan_divelog: Menambah rekaman ke divelog.dat
    ! ====================================================================
    SUBROUTINE simpan_divelog(lok_in, z_in, t_in, ata_in, psisa_in, stat_in)
        IMPLICIT NONE
        CHARACTER(LEN=30), INTENT(IN) :: lok_in
        CHARACTER(LEN=25), INTENT(IN) :: stat_in
        REAL, INTENT(IN)              :: z_in, ata_in, psisa_in
        INTEGER, INTENT(IN)           :: t_in

        OPEN(UNIT=20, FILE='divelog.dat', FORM='UNFORMATTED', &
             STATUS='UNKNOWN', POSITION='APPEND')
            WRITE(20) lok_in, z_in, t_in, ata_in, psisa_in, stat_in
        CLOSE(20)

        PRINT *, 'Data berhasil diarsipkan ke file biner divelog.dat.'
    END SUBROUTINE simpan_divelog

    ! ====================================================================
    ! [S4] SUBROUTINE baca_divelog: Membaca seluruh riwayat divelog.dat
    ! ====================================================================
    SUBROUTINE baca_divelog()
        IMPLICIT NONE
        CHARACTER(LEN=30) :: lok_baca
        CHARACTER(LEN=25) :: stat_baca
        REAL              :: z_baca, ata_baca, psisa_baca
        INTEGER           :: t_baca, ios, nomor

        OPEN(UNIT=20, FILE='divelog.dat', FORM='UNFORMATTED', STATUS='OLD', IOSTAT=ios)
        IF (ios /= 0) THEN
            PRINT *, ''
            PRINT *, 'Belum ada riwayat penyelaman yang tersimpan.'
            RETURN
        END IF

        PRINT *, ''
        PRINT *, '==============================================================================='
        PRINT *, '                      RIWAYAT LOGBOOK PENYELAMAN ILMIAH                        '
        PRINT *, '==============================================================================='
        PRINT *, 'No | Lokasi Survei            | Ked(m) | Dur(m) |  ATA  | Sisa(bar) | Status'
        PRINT *, '-------------------------------------------------------------------------------'

        nomor = 0
        DO
            READ(20, IOSTAT=ios) lok_baca, z_baca, t_baca, ata_baca, psisa_baca, stat_baca
            IF (ios /= 0) EXIT
            nomor = nomor + 1
            PRINT '(1X, I2, A, A24, A, F6.1, A, I6, A, F5.2, A, F9.1, A, A)', &
                  nomor, ' | ', lok_baca(1:24), ' | ', z_baca, ' | ', &
                  t_baca, ' | ', ata_baca, ' | ', psisa_baca, ' | ', TRIM(stat_baca)
        END DO

        CLOSE(20)
        IF (nomor == 0) PRINT *, 'File divelog.dat kosong.'
        PRINT *, '==============================================================================='
    END SUBROUTINE baca_divelog

END PROGRAM diving_planner