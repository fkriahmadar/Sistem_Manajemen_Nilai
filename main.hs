module Main where

import Data.IORef
import Text.Printf   (printf)
import Text.Read     (readMaybe)
import Control.Monad (forM_)
import System.IO     (hFlush, stdout, hSetBuffering, BufferMode(NoBuffering))

-- Basis Pengetahuan Mata Kuliah Semeseter 4
data MataKuliah = MataKuliah
  { mkNama :: String
  , mkSks  :: Int
  } deriving (Show, Eq)

daftarMataKuliah :: [MataKuliah]
daftarMataKuliah =
  [ MataKuliah "Sistem Operasi"                3
  , MataKuliah "Logika dan Penalaran Ilmiah"   2
  , MataKuliah "Organisasi Komputer"           3
  , MataKuliah "Rekayasa Perangkat Lunak"      3
  , MataKuliah "Teori Informasi"               3
  , MataKuliah "Pemrograman Deklaratif"        3
  , MataKuliah "Desain dan Analisis Algoritma" 3
  ]

--  Data Nilai & Mahasiswa
data Nilai = Nilai
  { nTugas :: Double
  , nUTS   :: Double
  , nUAS   :: Double
  } deriving (Show, Eq)

-- Bobot: Tugas 25% + UTS 35% + UAS 40%
nilaiAkhir :: Nilai -> Double
nilaiAkhir n = 0.25 * nTugas n + 0.35 * nUTS n + 0.40 * nUAS n

data Mahasiswa = Mahasiswa
  { mhsNIM   :: String
  , mhsNama  :: String
  , mhsNilai :: [(String, Nilai)]   -- key = nama mata kuliah
  } deriving (Show)

-- Program Utama
main :: IO ()
main = do
  hSetBuffering stdout NoBuffering
  dataRef <- newIORef ([] :: [Mahasiswa])
  putStrLn "===================================================="
  putStrLn " SISTEM PENDATAAN NILAI MAHASISWA - SEMESTER 4"
  putStrLn "===================================================="
  menuUtama dataRef

menuUtama :: IORef [Mahasiswa] -> IO ()
menuUtama dataRef = do
  putStrLn ""
  putStrLn "================ MENU UTAMA ================"
  putStrLn "1. Tambah Data Mahasiswa"
  putStrLn "2. Input Nilai"
  putStrLn "3. Keluar"
  putStr   "Pilih menu (1-3): "
  hFlush stdout
  pilihan <- getLine
  case pilihan of
    "1" -> tambahData dataRef  >> menuUtama dataRef
    "2" -> inputNilai dataRef  >> menuUtama dataRef
    "3" -> putStrLn "Terima kasih, program selesai."
    _   -> do
      putStrLn "Pilihan tidak valid, silakan coba lagi."
      menuUtama dataRef

--  Menu 1: Tambah Data Mahasiswa
tambahData :: IORef [Mahasiswa] -> IO ()
tambahData dataRef = do
  putStrLn ""
  putStrLn "---------------- TAMBAH DATA MAHASISWA ----------------"
  putStr "Masukkan NIM  : "
  hFlush stdout
  nim <- getLine
  mhsList <- readIORef dataRef
  if any (\m -> mhsNIM m == nim) mhsList
    then putStrLn $ "NIM " ++ nim ++ " sudah terdaftar! Data batal ditambahkan."
    else do
      putStr "Masukkan Nama : "
      hFlush stdout
      nama <- getLine
      let mahasiswaBaru = Mahasiswa { mhsNIM = nim, mhsNama = nama, mhsNilai = [] }
      writeIORef dataRef (mhsList ++ [mahasiswaBaru])
      putStrLn $ "Data mahasiswa '" ++ nama ++ "' (" ++ nim ++ ") berhasil ditambahkan."

-- Menu 2: Tambah Nilai
inputNilai :: IORef [Mahasiswa] -> IO ()
inputNilai dataRef = do
  putStrLn ""
  putStrLn "---------------- INPUT NILAI MAHASISWA ----------------"
  mhsList <- readIORef dataRef
  if null mhsList
    then putStrLn "Belum ada data mahasiswa. Silakan tambah data terlebih dahulu."
    else do
      putStrLn "Daftar Mahasiswa:"
      forM_ (zip [1 :: Int ..] mhsList) $ \(i, m) ->
        printf "%d. %-12s %s\n" i (mhsNIM m) (mhsNama m)
      putStr "Pilih nomor mahasiswa: "
      hFlush stdout
      idxStr <- getLine
      case readMaybe idxStr :: Maybe Int of
        Just idx | idx >= 1 && idx <= length mhsList ->
          prosesSemuaNilai dataRef (mhsList !! (idx - 1))
        _ -> putStrLn "Nomor tidak valid."

prosesSemuaNilai :: IORef [Mahasiswa] -> Mahasiswa -> IO ()
prosesSemuaNilai dataRef mhs = do
  putStrLn ""
  putStrLn ("Input nilai untuk : " ++ mhsNama mhs ++ " (" ++ mhsNIM mhs ++ ")")
  putStrLn ("Total mata kuliah yang harus diinput: " ++ show (length daftarMataKuliah))
  hasilNilai <- mapM (mintaNilaiMataKuliah (length daftarMataKuliah))
                     (zip [1 :: Int ..] daftarMataKuliah)

  mhsList <- readIORef dataRef
  let mhsUpdate   = mhs { mhsNilai = hasilNilai }
      mhsListBaru = map (\m -> if mhsNIM m == mhsNIM mhs then mhsUpdate else m) mhsList
  writeIORef dataRef mhsListBaru
  tampilkanRingkasan mhsUpdate

mintaNilaiMataKuliah :: Int -> (Int, MataKuliah) -> IO (String, Nilai)
mintaNilaiMataKuliah total (urutan, mk) = do
  putStrLn ""
  printf "[%d/%d] Mata Kuliah: %s (%d SKS)\n" urutan total (mkNama mk) (mkSks mk)
  nilai <- mintaNilai
  printf "  -> Nilai Akhir sementara: %.2f\n" (nilaiAkhir nilai)
  return (mkNama mk, nilai)

mintaNilai :: IO Nilai
mintaNilai = do
  tugas <- mintaAngka "  Nilai Tugas (0-100) : "
  uts   <- mintaAngka "  Nilai UTS   (0-100) : "
  uas   <- mintaAngka "  Nilai UAS   (0-100) : "
  return (Nilai tugas uts uas)

mintaAngka :: String -> IO Double
mintaAngka prompt = do
  putStr prompt
  hFlush stdout
  s <- getLine
  case readMaybe s :: Maybe Double of
    Just n | n >= 0 && n <= 100 -> return n
    _ -> do
      putStrLn "  Input harus berupa angka antara 0-100. Coba lagi."
      mintaAngka prompt

tampilkanRingkasan :: Mahasiswa -> IO ()
tampilkanRingkasan mhs = do
  putStrLn "--------------------------------------------------"
  printf "Ringkasan Nilai - %s (%s)\n" (mhsNama mhs) (mhsNIM mhs)
  putStrLn "--------------------------------------------------"
  forM_ (mhsNilai mhs) (\(nama, nilai) ->
    printf "%-30s : %.2f\n" nama (nilaiAkhir nilai))
  putStrLn "=================================================="