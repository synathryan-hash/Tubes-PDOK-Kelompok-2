PROGRAM HYBRID_LARANTUKA
IMPLICIT NONE
! SIMULASI DAN OPTIMASI ENERGI HIBRIDA (PV + TURBIN ARUS + BATERAI)
! Lokasi : Selat Larantuka, data per jam tahun 2024
! Materi : IF, DO, ARRAY, FORMAT, FUNCTION, SUBROUTINE
INTEGER, PARAMETER :: NMAX = 8784
! Harga ILUSTRASI (rupiah), ganti dengan harga pemasok
REAL(8), PARAMETER :: HARGA_PV = 15000000.0D0       ! per kWp
REAL(8), PARAMETER :: HARGA_BATERAI = 4000000.0D0   ! per kWh
REAL(8), PARAMETER :: HARGA_TURBIN = 10000000.0D0   ! rotor 0,5 m
INTEGER :: N_RAD, N_ARUS, N_PASUT, I, J, K, M, IOS, HILANG
INTEGER :: TAHUN(NMAX), BULAN(NMAX), TANGGAL(NMAX), JAM(NMAX)
LOGICAL :: ARUS_HILANG(NMAX), ADA_SOLUSI
CHARACTER(LEN=19) :: WAKTU_ARUS(NMAX), WAKTU_PASUT(NMAX), WAKTU_NASA
REAL(8) :: RAD(NMAX), TEMP(NMAX), ARUS(NMAX), PASUT(NMAX)
REAL(8) :: PV(NMAX), TURBIN(NMAX), TOTAL(NMAX), BEBAN(NMAX)
REAL(8) :: BATERAI(NMAX), SOC(NMAX), UNMET(NMAX), CURTAIL(NMAX)
REAL(8) :: T_PV, T_TURBIN, T_UNMET, T_CURTAIL, T_BEBAN, BATAS
REAL(8) :: PVKWP, DIAM, KAP, BIAYA, ARUS_MAKS
REAL(8) :: BEST_PV, BEST_DIAM, BEST_KAP, BEST_BIAYA
REAL(8) :: D_UNMET, D_REL, D_BIAYA, RELIABILITAS

CALL BACA_NASA(N_RAD, TAHUN, BULAN, TANGGAL, JAM, RAD, TEMP)
CALL BACA_ARUS(N_ARUS, WAKTU_ARUS, ARUS, ARUS_HILANG)
CALL BACA_PASUT(N_PASUT, WAKTU_PASUT, PASUT)

IF (N_RAD .NE. NMAX .OR. N_ARUS .NE. NMAX .OR. N_PASUT .NE. NMAX) THEN
    PRINT *, 'ERROR: jumlah data tidak sama dengan 8784 baris.'
    STOP
END IF

HILANG = 0
ARUS_MAKS = 0.0D0
DO I = 1, NMAX
    WRITE(WAKTU_NASA,'(I4.4,"-",I2.2,"-",I2.2,"T",I2.2,":00:00")') &
        TAHUN(I), BULAN(I), TANGGAL(I), JAM(I)
    IF (WAKTU_NASA .NE. WAKTU_ARUS(I) .OR. WAKTU_NASA .NE. WAKTU_PASUT(I)) THEN
        PRINT *, 'ERROR: timestamp tidak cocok pada baris ', I
        STOP
    END IF
    IF (ARUS_HILANG(I)) HILANG = HILANG + 1
    IF (ARUS(I) .GT. ARUS_MAKS) ARUS_MAKS = ARUS(I)
END DO

T_BEBAN = 0.100D0 * NMAX
BATAS = 0.001D0 * T_BEBAN          ! target: unmet maksimal 0,1 %

! 1. Desain awal: 0,8 kWp, rotor 0,5 m, baterai 5 kWh
CALL SIMULASI(0.8D0, 0.5D0, 5.0D0, RAD, TEMP, ARUS, PV, TURBIN, TOTAL, &
    BEBAN, BATERAI, SOC, UNMET, CURTAIL, T_PV, T_TURBIN, T_UNMET, T_CURTAIL)
D_UNMET = T_UNMET
D_REL = 100.0D0 * (1.0D0 - T_UNMET / T_BEBAN)
D_BIAYA = 0.8D0*HARGA_PV + 5.0D0*HARGA_BATERAI + HARGA_TURBIN

! 2. Optimasi: PV 0,4-1,6 kWp; rotor 0,3-0,8 m; baterai 2-10 kWh
ADA_SOLUSI = .FALSE.
BEST_BIAYA = HUGE(1.0D0)
DO I = 4, 16, 2
    DO J = 3, 8
        DO K = 2, 10
            PVKWP = I / 10.0D0
            DIAM = J / 10.0D0
            KAP = DBLE(K)
            CALL SIMULASI(PVKWP, DIAM, KAP, RAD, TEMP, ARUS, PV, TURBIN, TOTAL, &
                BEBAN, BATERAI, SOC, UNMET, CURTAIL, T_PV, T_TURBIN, &
                T_UNMET, T_CURTAIL)
            BIAYA = PVKWP*HARGA_PV + KAP*HARGA_BATERAI + &
                HARGA_TURBIN*(DIAM/0.5D0)**2
            IF (T_UNMET .LE. BATAS .AND. BIAYA .LT. BEST_BIAYA) THEN
                ADA_SOLUSI = .TRUE.
                BEST_BIAYA = BIAYA
                BEST_PV = PVKWP
                BEST_DIAM = DIAM
                BEST_KAP = KAP
            END IF
        END DO
    END DO
END DO

IF (.NOT. ADA_SOLUSI) THEN
    PRINT *, 'Tidak ada kombinasi yang memenuhi target. Perluas rentang.'
    STOP
END IF

! 3. Jalankan ulang kombinasi terbaik, lalu simpan
CALL SIMULASI(BEST_PV, BEST_DIAM, BEST_KAP, RAD, TEMP, ARUS, PV, TURBIN, &
    TOTAL, BEBAN, BATERAI, SOC, UNMET, CURTAIL, T_PV, T_TURBIN, &
    T_UNMET, T_CURTAIL)
RELIABILITAS = 100.0D0 * (1.0D0 - T_UNMET / T_BEBAN)

CALL SIMPAN_HASIL(NMAX, WAKTU_ARUS, RAD, TEMP, ARUS, PASUT, PV, TURBIN, &
    TOTAL, BEBAN, BATERAI, SOC, UNMET, CURTAIL, ARUS_HILANG, IOS)
IF (IOS .NE. 0) THEN
    PRINT *, 'ERROR: hasil_per_jam.csv tidak dapat dibuat (tutup Excel).'
    STOP
END IF

OPEN(40, FILE='ringkasan_optimasi.txt', STATUS='REPLACE', IOSTAT=IOS)
IF (IOS .NE. 0) THEN
    PRINT *, 'ERROR: ringkasan_optimasi.txt tidak dapat dibuat.'
    STOP
END IF

! M = 1 cetak ke layar, M = 2 tulis ke file (1X mencegah huruf terpotong)
DO M = 1, 2
    IF (M .EQ. 1) THEN
        J = 6
    ELSE
        J = 40
    END IF
    WRITE(J,'(1X,A)') '=================================================='
    WRITE(J,'(1X,A)') 'OPTIMASI ENERGI HIBRIDA SELAT LARANTUKA 2024'
    WRITE(J,'(1X,A)') '=================================================='
    WRITE(J,'(1X,A,I8)') 'Jumlah timestep          : ', NMAX
    WRITE(J,'(1X,A,I8)') 'Data arus kosong         : ', HILANG
    WRITE(J,'(1X,A,F10.3,A)') 'Arus maksimum            : ', ARUS_MAKS, ' m/s'
    WRITE(J,'(1X,A)') '--- DESAIN AWAL (0,8 kWp; 0,5 m; 5 kWh) ---'
    WRITE(J,'(1X,A,F10.3,A)') 'Energi tidak terpenuhi   : ', D_UNMET, ' kWh'
    WRITE(J,'(1X,A,F10.4,A)') 'Reliabilitas             : ', D_REL, ' %'
    WRITE(J,'(1X,A,F14.0)') 'Biaya indikatif (Rp)     : ', D_BIAYA
    WRITE(J,'(1X,A)') '--- HASIL OPTIMASI ---'
    WRITE(J,'(1X,A,F10.2,A)') 'Kapasitas PV             : ', BEST_PV, ' kWp'
    WRITE(J,'(1X,A,F10.2,A)') 'Diameter rotor turbin    : ', BEST_DIAM, ' m'
    WRITE(J,'(1X,A,F10.2,A)') 'Kapasitas baterai        : ', BEST_KAP, ' kWh'
    WRITE(J,'(1X,A,F14.0)') 'Biaya indikatif (Rp)     : ', BEST_BIAYA
    WRITE(J,'(1X,A,F10.3,A)') 'Energi PV                : ', T_PV, ' kWh'
    WRITE(J,'(1X,A,F10.3,A)') 'Energi turbin            : ', T_TURBIN, ' kWh'
    WRITE(J,'(1X,A,F10.3,A)') 'Kebutuhan energi         : ', T_BEBAN, ' kWh'
    WRITE(J,'(1X,A,F10.3,A)') 'Energi tidak terpenuhi   : ', T_UNMET, ' kWh'
    WRITE(J,'(1X,A,F10.3,A)') 'Energi terbuang          : ', T_CURTAIL, ' kWh'
    WRITE(J,'(1X,A,F10.4,A)') 'Reliabilitas             : ', RELIABILITAS, ' %'
    WRITE(J,'(1X,A,F10.3,A)') 'SOC akhir                : ', SOC(NMAX), ' %'
    IF (T_TURBIN .LE. 0.0D0) THEN
        WRITE(J,'(1X,A)') 'CATATAN: arus di bawah cut-in, turbin tidak menghasilkan energi.'
        WRITE(J,'(1X,A)') 'Diameter terpilih hanya karena paling murah.'
    END IF
    WRITE(J,'(1X,A)') 'Harga masih ilustrasi. Arus kosong dianggap 0 m/s.'
END DO
CLOSE(40)
PRINT *, 'Output: hasil_per_jam.csv dan ringkasan_optimasi.txt'
END PROGRAM HYBRID_LARANTUKA


! ================================================================
! SUBROUTINE SIMULASI: satu tahun untuk satu kombinasi kapasitas
! ================================================================
SUBROUTINE SIMULASI(PVKWP, DIAM, KAP, RAD, TEMP, ARUS, PV, TURBIN, TOTAL, &
    BEBAN, BATERAI, SOC, UNMET, CURTAIL, T_PV, T_TURBIN, T_UNMET, T_CURTAIL)
IMPLICIT NONE
INTEGER, PARAMETER :: NMAX = 8784
INTEGER :: I
REAL(8) :: PVKWP, DIAM, KAP, E_BAT
REAL(8) :: RAD(NMAX), TEMP(NMAX), ARUS(NMAX)
REAL(8) :: PV(NMAX), TURBIN(NMAX), TOTAL(NMAX), BEBAN(NMAX)
REAL(8) :: BATERAI(NMAX), SOC(NMAX), UNMET(NMAX), CURTAIL(NMAX)
REAL(8) :: T_PV, T_TURBIN, T_UNMET, T_CURTAIL
REAL(8) :: HITUNG_PV, HITUNG_TURBIN
EXTERNAL HITUNG_PV, HITUNG_TURBIN

E_BAT = 0.8D0 * KAP
T_PV = 0.0D0
T_TURBIN = 0.0D0
T_UNMET = 0.0D0
T_CURTAIL = 0.0D0

DO I = 1, NMAX
    BEBAN(I) = 0.100D0
    PV(I) = HITUNG_PV(RAD(I), TEMP(I), PVKWP, 0.80D0)
    TURBIN(I) = HITUNG_TURBIN(ARUS(I), DIAM, 1025.0D0, 0.35D0, 0.90D0, &
        0.5D0, 2.5D0)
    TOTAL(I) = PV(I) + TURBIN(I)
    CALL HITUNG_BATERAI(TOTAL(I), BEBAN(I), 1.0D0, KAP, 0.20D0, 0.95D0, &
        0.95D0, E_BAT, UNMET(I), CURTAIL(I))
    BATERAI(I) = E_BAT
    SOC(I) = 100.0D0 * E_BAT / KAP
    T_PV = T_PV + PV(I)
    T_TURBIN = T_TURBIN + TURBIN(I)
    T_UNMET = T_UNMET + UNMET(I)
    T_CURTAIL = T_CURTAIL + CURTAIL(I)
END DO
END SUBROUTINE SIMULASI


! ================================================================
! SUBROUTINE BACA_NASA
! Membaca NASA POWER CSV: 11 baris awal adalah header dan nama kolom.
! ================================================================
SUBROUTINE BACA_NASA(N, THN, BLN, TGL, JAM, RAD, TEMP)
IMPLICIT NONE
INTEGER, PARAMETER :: NMAX = 8784
INTEGER :: N, THN(NMAX), BLN(NMAX), TGL(NMAX), JAM(NMAX)
INTEGER :: I, IOS
REAL(8) :: RAD(NMAX), TEMP(NMAX)
CHARACTER(LEN=250) :: BARIS

OPEN(10, FILE='POWER_Point_Hourly_20240101_20241231_008d35S_122d98E_LST.csv', &
    STATUS='OLD', ACTION='READ', IOSTAT=IOS)
IF (IOS .NE. 0) THEN
    PRINT *, 'ERROR: CSV NASA POWER tidak ditemukan di folder program.'
    STOP
END IF

DO I = 1, 11
    READ(10,'(A)',IOSTAT=IOS) BARIS
    IF (IOS .NE. 0) THEN
        PRINT *, 'ERROR: header file NASA POWER tidak lengkap.'
        STOP
    END IF
END DO

N = 0
DO
    READ(10,'(A)',IOSTAT=IOS) BARIS
    IF (IOS .NE. 0) EXIT
    IF (LEN_TRIM(BARIS) .EQ. 0) CYCLE

    N = N + 1
    IF (N .GT. NMAX) THEN
        PRINT *, 'ERROR: jumlah data NASA POWER melebihi 8784.'
        STOP
    END IF

    READ(BARIS,*,IOSTAT=IOS) THN(N), BLN(N), TGL(N), JAM(N), RAD(N), TEMP(N)
    IF (IOS .NE. 0) THEN
        PRINT *, 'ERROR saat membaca baris NASA POWER: ', N
        STOP
    END IF

    IF (RAD(N) .LT. 0.0D0) RAD(N) = 0.0D0
    IF (TEMP(N) .LT. -900.0D0) TEMP(N) = 0.0D0
END DO
CLOSE(10)
END SUBROUTINE BACA_NASA


! ================================================================
! SUBROUTINE BACA_ARUS
! Kolom: waktu_wita,u,v,kecepatan,arah
! Baris kosong kecepatan diberi tanda missing dan diisi 0 m/s.
! ================================================================
SUBROUTINE BACA_ARUS(N, WAKTU, SPEED, MISSING)
IMPLICIT NONE
INTEGER, PARAMETER :: NMAX = 8784
INTEGER :: N, IOS
REAL(8) :: SPEED(NMAX), U, V, ARAH
LOGICAL :: MISSING(NMAX)
CHARACTER(LEN=19) :: WAKTU(NMAX)
CHARACTER(LEN=250) :: BARIS

OPEN(20, FILE='arus_larantuka_2024.csv', STATUS='OLD', &
    ACTION='READ', IOSTAT=IOS)
IF (IOS .NE. 0) THEN
    PRINT *, 'ERROR: arus_larantuka_2024.csv tidak ditemukan di folder program.'
    STOP
END IF

READ(20,'(A)',IOSTAT=IOS) BARIS
IF (IOS .NE. 0) THEN
    PRINT *, 'ERROR: header file arus tidak dapat dibaca.'
    STOP
END IF

N = 0
DO
    READ(20,'(A)',IOSTAT=IOS) BARIS
    IF (IOS .NE. 0) EXIT
    IF (LEN_TRIM(BARIS) .EQ. 0) CYCLE

    N = N + 1
    IF (N .GT. NMAX) THEN
        PRINT *, 'ERROR: jumlah data arus melebihi 8784.'
        STOP
    END IF

    WAKTU(N) = BARIS(1:19)
    U = -999.0D0
    V = -999.0D0
    SPEED(N) = -999.0D0
    ARAH = -999.0D0
    MISSING(N) = .FALSE.

    ! Pada 23 April 2024 terdapat 48 baris dengan isi ',,,'.
    ! Baris tersebut ditangani terpisah agar READ tidak berhenti di akhir-record.
    IF (BARIS(21:23) .EQ. ',,,') THEN
        SPEED(N) = 0.0D0
        MISSING(N) = .TRUE.
    ELSE
        READ(BARIS(21:),*,IOSTAT=IOS) U, V, SPEED(N), ARAH
        IF (IOS .NE. 0) THEN
            PRINT *, 'ERROR saat membaca nilai arus pada baris: ', N
            STOP
        END IF
        IF (SPEED(N) .LT. 0.0D0) THEN
            SPEED(N) = 0.0D0
            MISSING(N) = .TRUE.
        END IF
    END IF
END DO
CLOSE(20)
END SUBROUTINE BACA_ARUS


! ================================================================
! SUBROUTINE BACA_PASUT
! Kolom: hour_index,datetime_wita,sea_level_tide_m
! ================================================================
SUBROUTINE BACA_PASUT(N, WAKTU, TINGGI)
IMPLICIT NONE
INTEGER, PARAMETER :: NMAX = 8784
INTEGER :: N, INDEX_JAM, IOS
REAL(8) :: TINGGI(NMAX)
CHARACTER(LEN=19) :: WAKTU(NMAX)
CHARACTER(LEN=250) :: BARIS

OPEN(30, FILE='pasut_larantuka_2024.csv', STATUS='OLD', &
    ACTION='READ', IOSTAT=IOS)
IF (IOS .NE. 0) THEN
    PRINT *, 'ERROR: pasut_larantuka_2024.csv tidak ditemukan di folder program.'
    STOP
END IF

READ(30,'(A)',IOSTAT=IOS) BARIS
IF (IOS .NE. 0) THEN
    PRINT *, 'ERROR: header file pasut tidak dapat dibaca.'
    STOP
END IF

N = 0
DO
    READ(30,'(A)',IOSTAT=IOS) BARIS
    IF (IOS .NE. 0) EXIT
    IF (LEN_TRIM(BARIS) .EQ. 0) CYCLE

    N = N + 1
    IF (N .GT. NMAX) THEN
        PRINT *, 'ERROR: jumlah data pasut melebihi 8784.'
        STOP
    END IF

    READ(BARIS,*,IOSTAT=IOS) INDEX_JAM, WAKTU(N), TINGGI(N)
    IF (IOS .NE. 0) THEN
        PRINT *, 'ERROR saat membaca baris pasut: ', N
        STOP
    END IF
END DO
CLOSE(30)
END SUBROUTINE BACA_PASUT


! ================================================================
! FUNCTION HITUNG_PV (dengan koreksi temperatur sel, NOCT = 45 C)
! Keluaran dalam kW.
! ================================================================
REAL(8) FUNCTION HITUNG_PV(GHI, TUDARA, KAPASITAS_PV, PR)
IMPLICIT NONE
REAL(8) :: GHI, TUDARA, KAPASITAS_PV, PR, TSEL, FT

TSEL = TUDARA + (45.0D0 - 20.0D0) / 800.0D0 * GHI
FT = 1.0D0 - 0.004D0 * (TSEL - 25.0D0)
IF (FT .LT. 0.70D0) FT = 0.70D0
HITUNG_PV = KAPASITAS_PV * (GHI / 1000.0D0) * PR * FT
IF (HITUNG_PV .LT. 0.0D0) HITUNG_PV = 0.0D0
END FUNCTION HITUNG_PV


! ================================================================
! FUNCTION HITUNG_TURBIN
! Keluaran dalam kW, memakai daya kinetik arus laut.
! ================================================================
REAL(8) FUNCTION HITUNG_TURBIN(V, DIAM, RHO, CP, ETA, V_CUTIN, V_RATED)
IMPLICIT NONE
REAL(8) :: V, DIAM, RHO, CP, ETA, V_CUTIN, V_RATED
REAL(8) :: PI, AREA, KECEPATAN, DAYA_MENTAH, DAYA_RATED

PI = 3.141592653589793D0
AREA = PI * DIAM * DIAM / 4.0D0
KECEPATAN = ABS(V)
HITUNG_TURBIN = 0.0D0

IF (KECEPATAN .GE. V_CUTIN) THEN
    DAYA_MENTAH = 0.5D0 * RHO * AREA * KECEPATAN**3 * CP * ETA / 1000.0D0
    DAYA_RATED = 0.5D0 * RHO * AREA * V_RATED**3 * CP * ETA / 1000.0D0

    HITUNG_TURBIN = DAYA_MENTAH
    IF (HITUNG_TURBIN .GT. DAYA_RATED) HITUNG_TURBIN = DAYA_RATED
END IF
END FUNCTION HITUNG_TURBIN


! ================================================================
! SUBROUTINE HITUNG_BATERAI
! Menghitung perubahan energi baterai setiap interval satu jam.
! ================================================================
SUBROUTINE HITUNG_BATERAI(P_TOTAL, P_BEBAN, DT, KAPASITAS, SOC_MIN, &
    ETA_CHARGE, ETA_DISCHARGE, E_BAT, UNMET, CURTAIL)
IMPLICIT NONE
REAL(8) :: P_TOTAL, P_BEBAN, DT, KAPASITAS, SOC_MIN
REAL(8) :: ETA_CHARGE, ETA_DISCHARGE, E_BAT, UNMET, CURTAIL
REAL(8) :: SURPLUS, DEFISIT, ENERGI_MASUK, ENERGI_TERSEDIA, RUANG_BATERAI

UNMET = 0.0D0
CURTAIL = 0.0D0
SURPLUS = (P_TOTAL - P_BEBAN) * DT
DEFISIT = (P_BEBAN - P_TOTAL) * DT

IF (SURPLUS .GT. 0.0D0) THEN
    ENERGI_MASUK = SURPLUS * ETA_CHARGE
    RUANG_BATERAI = KAPASITAS - E_BAT

    IF (ENERGI_MASUK .GT. RUANG_BATERAI) THEN
        CURTAIL = SURPLUS - RUANG_BATERAI / ETA_CHARGE
        E_BAT = KAPASITAS
    ELSE
        E_BAT = E_BAT + ENERGI_MASUK
    END IF
END IF

IF (DEFISIT .GT. 0.0D0) THEN
    ENERGI_TERSEDIA = (E_BAT - SOC_MIN*KAPASITAS) * ETA_DISCHARGE

    IF (ENERGI_TERSEDIA .GE. DEFISIT) THEN
        E_BAT = E_BAT - DEFISIT / ETA_DISCHARGE
    ELSE
        UNMET = DEFISIT - ENERGI_TERSEDIA
        E_BAT = SOC_MIN * KAPASITAS
    END IF
END IF

END SUBROUTINE HITUNG_BATERAI


! ================================================================
! SUBROUTINE SIMPAN_HASIL
! Menyimpan hasil simulasi per jam ke CSV.
! ================================================================
SUBROUTINE SIMPAN_HASIL(N, WAKTU, RAD, TEMP, ARUS, PASUT, PV, TURBIN, &
    TOTAL, BEBAN, BATERAI, SOC, UNMET, CURTAIL, MISSING, IOS)
IMPLICIT NONE
INTEGER, PARAMETER :: NMAX = 8784
INTEGER :: N, I, IOS
REAL(8) :: RAD(NMAX), TEMP(NMAX), ARUS(NMAX), PASUT(NMAX)
REAL(8) :: PV(NMAX), TURBIN(NMAX), TOTAL(NMAX), BEBAN(NMAX)
REAL(8) :: BATERAI(NMAX), SOC(NMAX), UNMET(NMAX), CURTAIL(NMAX)
LOGICAL :: MISSING(NMAX)
CHARACTER(LEN=19) :: WAKTU(NMAX)

OPEN(50, FILE='hasil_per_jam.csv', STATUS='REPLACE', &
    ACTION='WRITE', IOSTAT=IOS)
IF (IOS .NE. 0) RETURN

WRITE(50,'(A)') 'waktu_wita,radiasi_wh_m2,t2m_c,arus_ms,pasut_m,pv_kw,turbin_kw,total_kw,beban_kw,' // &
    'baterai_kwh,soc_persen,energi_tidak_terpenuhi_kwh,energi_terbuang_kwh,arus_missing'
100 FORMAT(A,",",F10.2,",",F8.2,",",F8.4,",",F9.4,",",F10.5, &
    ",",F10.5,",",F10.5,",",F8.3,",",F10.4,",",F8.3, &
    ",",F12.7,",",F12.7,",",I1)

DO I = 1, N
    IF (MISSING(I)) THEN
        WRITE(50,100) WAKTU(I), RAD(I), TEMP(I), ARUS(I), PASUT(I), &
            PV(I), TURBIN(I), TOTAL(I), BEBAN(I), BATERAI(I), &
            SOC(I), UNMET(I), CURTAIL(I), 1
    ELSE
        WRITE(50,100) WAKTU(I), RAD(I), TEMP(I), ARUS(I), PASUT(I), &
            PV(I), TURBIN(I), TOTAL(I), BEBAN(I), BATERAI(I), &
            SOC(I), UNMET(I), CURTAIL(I), 0
    END IF
END DO
CLOSE(50)
END SUBROUTINE SIMPAN_HASIL