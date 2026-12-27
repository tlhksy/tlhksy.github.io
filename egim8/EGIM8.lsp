;;; ============================================================
;;; EGIM8.lsp  -  Izohips (esyukselti) uzerinde egim hesabi
;;; Varsayilan: izohips araligi 5 m, egim %8  ->  yatay adim 62.50 m
;;;
;;; Komutlar
;;;   EGIMYOL      Izohipsten izohipse sabit egimli guzergah cizer
;;;   EGIMANALIZ   Iki komsu izohips arasini tarar (yesil: <= sinir, kirmizi: > sinir)
;;;   EGIMKONTROL  Iki nokta arasindaki egimi hesaplar
;;;   EGIMAYAR     Aralik, egim ve cizim birimini degistirir
;;;
;;; Formul: yatay mesafe = aralik / (egim / 100)
;;; ============================================================
(vl-load-com)

(if (null *eg:h*) (setq *eg:h* 5.0))   ; izohips araligi (m)
(if (null *eg:s*) (setq *eg:s* 8.0))   ; egim (%)
(if (null *eg:u*) (setq *eg:u* 1.0))   ; 1 metre = kac cizim birimi

;;; ---------- yardimci fonksiyonlar ----------

;; izohips araligi, cizim biriminde
(defun eg:dz () (* *eg:h* *eg:u*))

;; gereken yatay mesafe, cizim biriminde
(defun eg:adim () (/ (eg:dz) (/ *eg:s* 100.0)))

;; yatay (2B) mesafe
(defun eg:d2 (a b)
  (distance (list (car a) (cadr a)) (list (car b) (cadr b))))

;; yatay mesafeden yuzde egim
(defun eg:yuzde (d) (/ (* 100.0 (eg:dz)) d))

(defun eg:bilgi ()
  (princ
    (strcat "\nAralik " (rtos *eg:h* 2 2) " m, egim %" (rtos *eg:s* 2 2)
            ", yatay adim " (rtos (/ (eg:adim) *eg:u*) 2 2)
            " m (1 m = " (rtos *eg:u* 2 3) " birim). Degistirmek icin: EGIMAYAR")))

(defun eg:sayi (msg def / v)
  (initget 6)
  (setq v (getreal (strcat "\n" msg " <" (rtos def 2 3) ">: ")))
  (if v v def))

(defun eg:egri-p (e / r)
  (setq r (vl-catch-all-apply 'vlax-curve-getEndParam (list e)))
  (and r (not (vl-catch-all-error-p r))))

;; Egri sectirir. Donus: (nesne nokta) | "Geri" | nil (Enter)
(defun eg:sec (msg geri / s son r)
  (while (not son)
    (setvar "ERRNO" 0)
    (if geri (initget "Geri"))
    (setq s (entsel (strcat "\n" msg)))
    (cond
      ((= (type s) 'STR) (setq r s son T))
      ((and s (eg:egri-p (car s)))
       (setq r (list (car s) (trans (cadr s) 1 0)) son T))
      (s (princ "\nBu nesne bir egri degil (polyline, spline, line, arc secin)."))
      ((= (getvar "ERRNO") 7) (princ "\nNesne bulunamadi, tekrar tiklayin."))
      (T (setq son T))))
  r)

;; Egri uzerinde planda en yakin nokta
(defun eg:yakin (e p)
  (vlax-curve-getClosestPointToProjection e p '(0.0 0.0 1.0)))

;; Gecici nesne ile egrinin kesisim noktalari; gecici nesneyi siler
(defun eg:kes (gecici e / v l)
  (setq v (vl-catch-all-apply
            'vlax-invoke
            (list gecici 'IntersectWith (vlax-ename->vla-object e) acExtendNone)))
  (vla-delete gecici)
  (if (not (vl-catch-all-error-p v))
    (while v
      (setq l (cons (list (car v) (cadr v) (caddr v)) l)
            v (cdddr v))))
  l)

(defun eg:model ()
  (vla-get-ModelSpace (vla-get-ActiveDocument (vlax-get-acad-object))))

;; c merkezli r yaricapli cember ile e egrisinin kesisimleri
(defun eg:cember-kes (c r e / z)
  (setq z (caddr (eg:yakin e c)))
  (eg:kes (vla-AddCircle (eg:model)
            (vlax-3d-point (list (car c) (cadr c) z)) r)
          e))

;; a-b dogrusu e egrisini uclar disinda kesiyor mu?
(defun eg:ara-kesisim-p (a b e tol / z)
  (setq z (caddr (eg:yakin e a)))
  (vl-some
    '(lambda (p) (and (> (eg:d2 p a) tol) (> (eg:d2 p b) tol)))
    (eg:kes (vla-AddLine (eg:model)
              (vlax-3d-point (list (car a) (cadr a) z))
              (vlax-3d-point (list (car b) (cadr b) z)))
            e)))

(defun eg:cizgi (a b katman renk)
  (entmakex (list '(0 . "LINE") (cons 8 katman) (cons 62 renk)
                  (cons 10 a) (cons 11 b))))

(defun eg:yazi (a b txt katman h / ang m)
  (setq ang (angle (list (car a) (cadr a)) (list (car b) (cadr b)))
        m   (list (/ (+ (car a) (car b)) 2.0) (/ (+ (cadr a) (cadr b)) 2.0) 0.0))
  (if (and (> ang (/ pi 2.0)) (<= ang (* 1.5 pi)))
    (setq ang (- ang pi)))
  (setq m (polar m (+ ang (/ pi 2.0)) (* 0.4 h)))
  (entmakex (list '(0 . "TEXT") (cons 8 katman) '(62 . 7)
                  (cons 10 m) (cons 11 m) (cons 40 h) (cons 1 txt)
                  (cons 50 ang) '(72 . 1) '(73 . 1))))

(defun eg:pline (pts katman renk)
  (entmakex
    (append
      (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") (cons 8 katman) (cons 62 renk)
            '(100 . "AcDbPolyline") (cons 90 (length pts)) '(70 . 0))
      (mapcar '(lambda (p) (cons 10 (list (car p) (cadr p)))) pts))))

;;; ---------- EGIMAYAR ----------
(defun c:EGIMAYAR ()
  (setq *eg:h* (eg:sayi "Izohips araligi (m)" *eg:h*)
        *eg:s* (eg:sayi "Egim (%)" *eg:s*)
        *eg:u* (eg:sayi "1 metre kac cizim birimi? (m:1  cm:100  mm:1000)" *eg:u*))
  (eg:bilgi)
  (princ))

;;; ---------- EGIMYOL ----------
(defun c:EGIMYOL (/ *error* doc r tol s pts egriler cizimler son e pk c p d ls y dzz top)
  (defun *error* (m)
    (if doc (vla-EndUndoMark doc))
    (if (and m (not (wcmatch (strcase m) "*CANCEL*,*QUIT*,*BREAK*,*EXIT*,*IPTAL*")))
      (princ (strcat "\nHata: " m)))
    (princ))
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))
  (vla-StartUndoMark doc)
  (eg:bilgi)
  (setq r (eg:adim) tol (* r 1e-4))
  (if (setq s (eg:sec "Baslangic izohipsini, baslangic noktasindan secin: " nil))
    (progn
      (setq pts     (list (eg:yakin (car s) (cadr s)))
            egriler (list (car s)))
      (while (not son)
        (setq s (eg:sec "Sonraki izohipsi, gitmek istediginiz yonde tiklayin [Geri] <bitir>: " T))
        (cond
          ((null s) (setq son T))
          ((= (type s) 'STR)
           (if cizimler
             (progn
               (mapcar 'entdel (car cizimler))
               (setq cizimler (cdr cizimler) pts (cdr pts) egriler (cdr egriler)))
             (princ "\nGeri alinacak adim yok.")))
          ((eq (car s) (car egriler))
           (princ "\nAyni izohipsi sectiniz; komsu izohipsi secin."))
          (T
           (setq e (car s) pk (cadr s) c (car pts) p nil)
           (if (> (eg:d2 c (eg:yakin e c)) (+ r tol))
             ;; en kisa yol bile adimdan uzun: arazi sinirdan yatik
             (progn
               (setq p (eg:yakin e pk))
               (princ "\nArazi burada hedef egimden yatik; tiklanan noktaya dogrudan baglandi."))
             (progn
               (setq ls (eg:cember-kes c r e))
               (if ls
                 (setq p (car (vl-sort ls
                                '(lambda (a b) (< (eg:d2 a pk) (eg:d2 b pk))))))
                 (princ "\nCember bu izohipsi kesmiyor (egri kisa ya da parcali). Baska parca secin."))))
           (if p
             (progn
               (setq d (eg:d2 c p) y (eg:yuzde d) dzz (abs (- (caddr p) (caddr c))))
               (if (and (> dzz 1e-6) (> (abs (- dzz (eg:dz))) (* 0.01 (eg:dz))))
                 (princ (strcat "\nUYARI: iki egrinin kot farki " (rtos dzz 2 3)
                                " birim, beklenen " (rtos (eg:dz) 2 3)
                                ". Izohips atlanmis ya da birim yanlis olabilir.")))
               (if (or (eg:ara-kesisim-p c p e tol)
                       (eg:ara-kesisim-p c p (car egriler) tol))
                 (princ "\nUYARI: bu parca izohipsi arada da kesiyor; gercek egim yer yer daha yuksek."))
               (setq cizimler
                      (cons (list (eg:cizgi c p "EGIM_GUZERGAH" 1)
                                  (eg:yazi c p
                                    (strcat "%" (rtos y 2 1) "  L=" (rtos (/ d *eg:u*) 2 2) " m")
                                    "EGIM_YAZI" (/ r 25.0)))
                            cizimler)
                     pts     (cons p pts)
                     egriler (cons e egriler))
               (princ (strcat "\nParca " (itoa (length cizimler)) ": L="
                              (rtos (/ d *eg:u*) 2 2) " m, egim %" (rtos y 2 2))))))))
      (if cizimler
        (progn
          ;; parca cizgilerini tek polyline'a cevir
          (foreach x cizimler (entdel (car x)))
          (eg:pline (reverse pts) "EGIM_GUZERGAH" 1)
          (setq top 0.0)
          (mapcar '(lambda (a b) (setq top (+ top (eg:d2 a b)))) pts (cdr pts))
          (princ (strcat "\nToplam yatay uzunluk: " (rtos (/ top *eg:u*) 2 2)
                         " m, " (itoa (length cizimler)) " izohips araligi, ortalama egim %"
                         (rtos (/ (* 100.0 (length cizimler) (eg:dz)) top) 2 2)))))))
  (vla-EndUndoMark doc)
  (princ))

;;; ---------- EGIMANALIZ ----------
(defun c:EGIMANALIZ (/ *error* doc s1 s2 e1 e2 boy adim x p q d y n nk mn mx uc1 uc2 tol)
  (defun *error* (m)
    (if doc (vla-EndUndoMark doc))
    (if (and m (not (wcmatch (strcase m) "*CANCEL*,*QUIT*,*BREAK*,*EXIT*,*IPTAL*")))
      (princ (strcat "\nHata: " m)))
    (princ))
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))
  (vla-StartUndoMark doc)
  (eg:bilgi)
  (if (and (setq s1 (eg:sec "Birinci izohipsi secin: " nil))
           (setq s2 (eg:sec "Komsu izohipsi secin: " nil)))
    (if (eq (car s1) (car s2))
      (princ "\nAyni egri iki kez secildi.")
      (progn
        (setq e1   (car s1)
              e2   (car s2)
              adim (* *eg:u* (eg:sayi "Ornekleme araligi (m)" 5.0))
              boy  (vlax-curve-getDistAtParam e1 (vlax-curve-getEndParam e1))
              tol  (* (eg:adim) 1e-4)
              x 0.0 n 0 nk 0)
        (if (not (vlax-curve-isClosed e2))
          (setq uc1 (vlax-curve-getStartPoint e2) uc2 (vlax-curve-getEndPoint e2)))
        (while (<= x boy)
          (setq p (vlax-curve-getPointAtDist e1 x))
          (if p
            (progn
              (setq q (eg:yakin e2 p) d (eg:d2 p q))
              ;; komsu egrinin ucuna denk gelen ornekler gecersiz sayilir
              (if (and (> d tol)
                       (or (null uc1)
                           (and (> (eg:d2 q uc1) tol) (> (eg:d2 q uc2) tol))))
                (progn
                  (setq y (eg:yuzde d) n (1+ n))
                  (if (> y (+ *eg:s* 1e-6)) (setq nk (1+ nk)))
                  (if (or (null mn) (< y mn)) (setq mn y))
                  (if (or (null mx) (> y mx)) (setq mx y))
                  (eg:cizgi p q "EGIM_ANALIZ" (if (> y (+ *eg:s* 1e-6)) 1 3))))))
          (setq x (+ x adim)))
        (if (> n 0)
          (princ (strcat "\n" (itoa n) " ornek. Egim en az %" (rtos mn 2 2)
                         ", en cok %" (rtos mx 2 2)
                         ". %" (rtos *eg:s* 2 2) " sinirini asan: "
                         (itoa nk) " ornek (%" (rtos (/ (* 100.0 nk) n) 2 1) ")."))
          (princ "\nGecerli ornek bulunamadi.")))))
  (vla-EndUndoMark doc)
  (princ))

;;; ---------- EGIMKONTROL ----------
(defun c:EGIMKONTROL (/ a b n d y)
  (eg:bilgi)
  (if (and (setq a (getpoint "\nBirinci nokta: "))
           (setq b (getpoint a "\nIkinci nokta: ")))
    (progn
      (initget 6)
      (setq n (getint "\nArada kac izohips araligi var? <1>: "))
      (if (null n) (setq n 1))
      (setq d (eg:d2 a b))
      (if (> d 0.0)
        (progn
          (setq y (* n (eg:yuzde d)))
          (princ (strcat "\nYatay mesafe " (rtos (/ d *eg:u*) 2 2)
                         " m, kot farki " (rtos (* n *eg:h*) 2 2)
                         " m, egim %" (rtos y 2 2)
                         (if (> y (+ *eg:s* 1e-6)) "  -> SINIRI ASIYOR" "  -> UYGUN")
                         ". %" (rtos *eg:s* 2 2) " icin gereken en az mesafe: "
                         (rtos (* n (/ (eg:adim) *eg:u*)) 2 2) " m")))
        (princ "\nIki nokta ayni."))))
  (princ))

(princ "\nEGIM8 yuklendi. Komutlar: EGIMYOL, EGIMANALIZ, EGIMKONTROL, EGIMAYAR")
(princ)
