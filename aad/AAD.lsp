;; AAD.lsp
;; Version: 1.5  (2026-12-12)
;; GstarCAD 2017 / AutoCAD compatible AutoLISP
;; Toolkit entry. APPLOAD this file only.
;; Locates its own folder and loads sibling modules:
;;   aad-core.lsp  shared corner detection
;;   aad-dim.lsp   command AAD
;;   aad-stat.lsp  command AADTJ
;;   aad-bg.lsp    command AADBG
;;   aad-gs.lsp    commands AADGS, AADGSTJ
;;   aad-zh.lsp    command AADZH
;; Commands: AAD, AADTJ, AADBG, AADGS, AADGSTJ, AADZH
;; Keep all seven files in the same folder. Do not (load) this file from a module.
;;
;; Home folder:
;;   (findfile "AAD.lsp") only searches the support-file path. APPLOAD can
;;   run this file by a full path and still leave findfile nil, which is
;;   what GstarCAD 2017 did. Search order:
;;     1. Command-line echo of (load "..../AAD.lsp")  (drag-drop or typed load)
;;     2. Windows common-dialog recent files named AAD.lsp
;;     3. This profile's APPLOAD registry folder and history
;;     4. AAD_HOME saved by a previous successful load
;;     5. findfile, if the folder is already on the support path
;;   If none of those name a real AAD.lsp, ask once with getfiled and remember
;;   the folder. Sibling loads use that full path, not the support path.

(vl-load-com)


;; Byte-string helper for load errors before aad-core is available.
;; After aad-core loads, aad-gbk is defined the same way.
(defun aad-gbk (lst / s n)
  (setq s "")
  (foreach n lst
    (setq s (strcat s (chr n)))
  )
  s
)

(defun aad-trim-slash (s / n c)
  (setq n (strlen s))
  (while (and (> n 0)
              (setq c (substr s n 1))
              (or (= c "\\") (= c "/")))
    (setq s (substr s 1 (1- n))
          n (1- n))
  )
  s
)

;; Strip spaces and quotes from a registry or echo fragment.
(defun aad-trim-tok (s / n c)
  (if (null s) (setq s ""))
  (while (and (> (strlen s) 0)
              (setq c (substr s 1 1))
              (or (= c " ") (= c "\"") (= c "'")))
    (setq s (substr s 2))
  )
  (setq n (strlen s))
  (while (and (> n 0)
              (setq c (substr s n 1))
              (or (= c " ") (= c "\"") (= c "'") (= c ";")))
    (setq s (substr s 1 (1- n))
          n (1- n))
  )
  s
)

;; Directory of a file path. Prefer vl-filename-directory; else scan separators.
(defun aad-dirname (f / d i)
  (setq d (vl-catch-all-apply 'vl-filename-directory (list f)))
  (if (or (vl-catch-all-error-p d) (null d) (= d ""))
    (progn
      (setq i (strlen f))
      (while (and (> i 0)
                  (not (or (= (substr f i 1) "\\")
                           (= (substr f i 1) "/"))))
        (setq i (1- i))
      )
      (if (> i 1)
        (substr f 1 (1- i))
        (if (= i 1)
          (substr f 1 1)
          ""
        )
      )
    )
    d
  )
)

;; Join with a Windows backslash. dir may or may not already end in a slash.
(defun aad-join-path (dir name)
  (strcat (aad-trim-slash dir) "\\" name)
)

;; ASCII A-Z fold. Leaves GBK bytes alone so a path is not corrupted.
(defun aad-char-up (c / u)
  (cond
    ((or (null c) (= c "")) "")
    (t
     (setq u (ascii c))
     (if (and u (>= u 97) (<= u 122))
       (chr (- u 32))
       c
     ))
  )
)

(defun aad-tail-up (s m / n i out)
  (setq n (strlen s)
        i (+ (- n m) 1)
        out "")
  (if (< i 1) (setq i 1))
  (while (<= i n)
    (setq out (strcat out (aad-char-up (substr s i 1)))
          i (1+ i))
  )
  out
)

(defun aad-ends-aad (s)
  (and s
       (= (type s) 'STR)
       (>= (strlen s) 7)
       (= (aad-tail-up s 7) "AAD.LSP"))
)

;; True when the last characters are .lsp (any file), used to avoid
;; treating some other loaded program as a directory name.
(defun aad-ends-lsp (s / n)
  (setq n (if (and s (= (type s) 'STR)) (strlen s) 0))
  (and (>= n 4) (= (aad-tail-up s 4) ".LSP"))
)

(defun aad-eq-at (s i pat / m j)
  (setq m (strlen pat)
        j 1)
  (while (and (<= j m)
              (= (aad-char-up (substr s (+ i j -1) 1))
                 (aad-char-up (substr pat j 1))))
    (setq j (1+ j))
  )
  (> j m)
)

(defun aad-find-ci (s pat / n m i hit)
  (if (or (null s) (null pat) (= s "") (= pat "")
          (/= (type s) 'STR) (/= (type pat) 'STR))
    nil
    (progn
      (setq n (strlen s)
            m (strlen pat)
            i 1
            hit nil)
      (while (and (null hit) (<= (+ i m -1) n))
        (if (aad-eq-at s i pat)
          (setq hit T)
          (setq i (1+ i))
        )
      )
      hit
    )
  )
)

(defun aad-path-stop (c)
  (or (null c)
      (= c "")
      (= c "\"")
      (= c "'")
      (= c ";")
      (= c "|")
      (= c "<")
      (= c ">")
      (= c "(")
      (= c ")")
      (= c ",")
      (= c "\n")
      (= c "\r")
      (= c "\t")
      (= (ascii c) 0))
)

;; Every AAD.lsp path inside a load echo or a history blob.
(defun aad-extract-paths (s / n i j start path out)
  (setq n (if (and s (= (type s) 'STR)) (strlen s) 0)
        i 1
        out '())
  (while (<= (+ i 6) n)
    (if (aad-eq-at s i "AAD.LSP")
      (progn
        (setq j (1- i))
        (while (and (>= j 1) (not (aad-path-stop (substr s j 1))))
          (setq j (1- j))
        )
        (setq start (1+ j)
              path (aad-trim-tok (substr s start (- (+ i 7) start))))
        (if (aad-ends-aad path)
          (setq out (append out (list path)))
        )
        (setq i (+ i 7))
      )
      (setq i (1+ i))
    )
  )
  out
)

;; A semicolon, quote, or similar means this is a list, not one filename.
(defun aad-has-stop (s / i n hit)
  (setq i 1
        n (if (and s (= (type s) 'STR)) (strlen s) 0)
        hit nil)
  (while (and (null hit) (<= i n))
    (if (aad-path-stop (substr s i 1))
      (setq hit T)
      (setq i (1+ i))
    )
  )
  hit
)

;; Turn one registry or echo string into zero or more AAD.lsp paths.
(defun aad-interpret (s)
  (setq s (aad-trim-tok s))
  (cond
    ((or (null s) (= s "") (> (strlen s) 1024)) nil)
    ((and (aad-ends-aad s) (not (aad-has-stop s))) (list s))
    ((aad-find-ci s "(load") (aad-extract-paths s))
    ((aad-find-ci s "AAD.LSP") (aad-extract-paths s))
    ((aad-ends-lsp s) nil)
    (t (list (aad-join-path (aad-trim-slash s) "AAD.lsp")))
  )
)

(defun aad-add-str (lst s)
  (if (and s (= (type s) 'STR) (/= (aad-trim-tok s) ""))
    (append lst (list s))
    lst
  )
)

(defun aad-to-files (strings / out s f files)
  (setq out '())
  (foreach s strings
    (setq files (aad-interpret s))
    (foreach f files
      (setq out (append out (list f)))
    )
  )
  out
)

(defun aad-reg (key val / r)
  (setq r (vl-catch-all-apply 'vl-registry-read (list key val)))
  (if (or (vl-catch-all-error-p r) (not (eq (type r) 'STR)) (= r ""))
    nil
    r
  )
)

(defun aad-subkeys (key / ks)
  (setq ks (vl-catch-all-apply 'vl-registry-descendents (list key)))
  (if (or (vl-catch-all-error-p ks) (not (listp ks)))
    nil
    ks
  )
)

(defun aad-lastprompt (/ s)
  (setq s (vl-catch-all-apply 'getvar '("LASTPROMPT")))
  (if (or (vl-catch-all-error-p s) (not (eq (type s) 'STR)))
    ""
    s
  )
)

(defun aad-profile-name (/ name prefs profs)
  (setq name (vl-catch-all-apply 'getvar '("CPROFILE")))
  (if (or (vl-catch-all-error-p name) (not (eq (type name) 'STR)) (= name ""))
    (progn
      (setq prefs (vl-catch-all-apply
                    'vla-get-preferences
                    (list (vlax-get-acad-object))))
      (if (vl-catch-all-error-p prefs)
        nil
        (progn
          (setq profs (vl-catch-all-apply 'vla-get-profiles (list prefs)))
          (if (vl-catch-all-error-p profs)
            nil
            (progn
              (setq name (vl-catch-all-apply 'vla-get-activeprofile (list profs)))
              (if (or (vl-catch-all-error-p name) (not (eq (type name) 'STR)) (= name ""))
                nil
                name
              )
            )
          )
        )
      )
    )
    name
  )
)

(defun aad-product-root (/ key)
  (setq key (vl-catch-all-apply 'vlax-product-key nil))
  (if (or (vl-catch-all-error-p key) (not (eq (type key) 'STR)) (= key ""))
    nil
    (if (and (>= (strlen key) 17)
             (= (strcase (substr key 1 17)) "HKEY_CURRENT_USER"))
      key
      (strcat "HKEY_CURRENT_USER\\" key)
    )
  )
)

(defun aad-collect-indexed (key / out i)
  (setq out '()
        i 0)
  (setq out (aad-add-str out (aad-reg key "")))
  (while (< i 16)
    (setq out (aad-add-str out (aad-reg key (itoa i))))
    (setq out (aad-add-str out (aad-reg key (strcat "File" (itoa i)))))
    (setq out (aad-add-str out (aad-reg key (strcat "Hist" (itoa i)))))
    (setq out (aad-add-str out (aad-reg key (strcat "Recent" (itoa i)))))
    (setq i (1+ i))
  )
  out
)

;; Folder and history strings recorded by APPLOAD for the active profile.
(defun aad-appload-raw (/ root prof base names out subs sub v)
  (setq root (aad-product-root)
        prof (aad-profile-name)
        out '())
  (if (and root prof)
    (progn
      (setq names '("Appload" "LoadApplication"))
      (foreach v names
        (setq base (strcat root "\\Profiles\\" prof "\\Dialogs\\" v))
        (foreach sub '("MainDialog" "FileDialog" "BrowsePath" "InitialDir"
                       "LastDir" "CurrentDir" "Path" "History" "LastLoad" "Loaded")
          (setq out (aad-add-str out (aad-reg base sub)))
        )
        (setq out (append out (aad-collect-indexed base)))
        (setq subs (aad-subkeys base))
        (foreach sub subs
          (setq out (append out (aad-collect-indexed (strcat base "\\" sub))))
        )
      )
    )
  )
  out
)

(defun aad-mru-list (key / order i out ch v)
  (setq order (aad-reg key "MRUList")
        out '()
        i 1)
  (while (and order (<= i (strlen order)))
    (setq ch (substr order i 1)
          v (aad-reg key ch))
    (if v (setq out (append out (list v))))
    (setq i (1+ i))
  )
  out
)

(defun aad-mru-files (/ base tails key out)
  (setq base (strcat "HKEY_CURRENT_USER\\Software\\Microsoft\\Windows\\"
                     "CurrentVersion\\Explorer\\ComDlg32\\")
        tails '("OpenSaveMRU\\lsp" "OpenSaveMRU\\LSP" "OpenSaveMRU\\*"
                "OpenSavePidlMRU\\lsp" "OpenSavePidlMRU\\LSP" "OpenSavePidlMRU\\*")
        out '())
  (foreach key tails
    (setq out (append out (aad-to-files (aad-mru-list (strcat base key)))))
  )
  out
)

(defun aad-find (name / r)
  (setq r (vl-catch-all-apply 'findfile (list name)))
  (if (or (vl-catch-all-error-p r) (not (eq (type r) 'STR)) (= r ""))
    nil
    r
  )
)

(defun aad-remembered (/ s)
  (setq s (vl-catch-all-apply 'getenv '("AAD_HOME")))
  (if (or (vl-catch-all-error-p s) (not (eq (type s) 'STR)) (= (aad-trim-tok s) ""))
    nil
    (aad-join-path (aad-trim-slash (aad-trim-tok s)) "AAD.lsp")
  )
)

;; Ordered full paths of AAD.lsp to try. Existence is checked later.
(defun aad-candidate-files (/ echo files)
  (setq echo (if (and (boundp '*aad-echo*) (= (type *aad-echo*) 'STR))
               *aad-echo*
               ""
             )
        files '())
  (if (aad-find-ci echo "(load")
    (setq files (append files (aad-to-files (list echo))))
  )
  (setq files (append files (aad-mru-files)))
  (setq files (append files (aad-to-files (aad-appload-raw))))
  (setq files (aad-add-str files (aad-remembered)))
  (setq files (aad-add-str files (aad-find "AAD.lsp")))
  (setq files (aad-add-str files (aad-find "aad.lsp")))
  files
)

;; open of a full path does not use the support path. findfile is not used
;; here: on a missing full path some builds fall back to another folder.
(defun aad-readable (path / h)
  (cond
    ((or (null path) (/= (type path) 'STR) (= path "")) nil)
    (t
     (setq h (vl-catch-all-apply 'open (list path "r")))
     (if (or (vl-catch-all-error-p h) (null h))
       nil
       (progn
         (close h)
         T
       )
     ))
  )
)

;; The AAD.lsp being executed may be locked. A sibling in that folder
;; is enough to prove the candidate directory.
(defun aad-candidate-ok (f / dir)
  (cond
    ((or (null f) (/= (type f) 'STR) (= f "")) nil)
    ((aad-readable f) T)
    (t
     (setq dir (aad-dirname f))
     (and dir
          (= (type dir) 'STR)
          (/= (aad-trim-slash dir) "")
          (aad-readable (aad-join-path (aad-trim-slash dir) "aad-core.lsp"))))
  )
)

(defun aad-file-ok (path)
  (aad-readable path)
)

;; First candidate that exists. A folder that also holds aad-core.lsp
;; wins over an earlier lone AAD.lsp; within that rule, list order stands.
(defun aad-pick-home (files / f dir best plain done)
  (setq done nil
        best nil
        plain nil)
  (foreach f files
    (if (and (null done) (aad-candidate-ok f))
      (progn
        (setq dir (aad-dirname f))
        (if (and dir (= (type dir) 'STR) (/= (aad-trim-slash dir) ""))
          (progn
            (setq dir (aad-trim-slash dir))
            (if (null plain) (setq plain dir))
            (if (aad-readable (aad-join-path dir "aad-core.lsp"))
              (setq best dir
                    done T)
            )
          )
        )
      )
    )
  )
  (if best best plain)
)

(defun aad-locate-home ()
  (aad-pick-home (aad-candidate-files))
)

(defun aad-pick-file (/ f target)
  (setq f (vl-catch-all-apply
            'getfiled
            (list
              (aad-gbk '(209 161 212 241 185 164 190 223 176 252 214 208 181 196 32 65 65 68 46 108 115 112))
              "AAD.lsp"
              "lsp"
              0)))
  (if (or (vl-catch-all-error-p f) (not (eq (type f) 'STR)) (= f ""))
    (setq f nil)
  )
  (cond
    ((null f) nil)
    (t
     (if (aad-ends-aad f)
       (setq target f)
       (setq target (aad-join-path (aad-trim-slash (aad-dirname f)) "AAD.lsp"))
     )
     (if (aad-file-ok target)
       target
       'missing
     ))
  )
)

(defun aad-remember (dir)
  (vl-catch-all-apply 'setenv (list "AAD_HOME" dir))
  dir
)

(defun aad-load-mod (home name / path res)
  (setq path (aad-join-path home name))
  (if (null (aad-file-ok path))
    (progn
      (princ
        (strcat
          (aad-gbk '(10 206 222 183 168 188 211 212 216 196 163 191 233 163 186))
          path
          (aad-gbk '(161 163 199 235 189 171 32 65 65 68 46 108 115 112 161 162 97 97 100 45 99 111 114 101 46 108 115 112 161 162 97 97 100 45 100 105 109 46 108 115 112 161 162 97 97 100 45 115 116 97 116 46 108 115 112 161 162 97 97 100 45 98 103 46 108 115 112 161 162 97 97 100 45 103 115 46 108 115 112 161 162 97 97 100 45 122 104 46 108 115 112 32 183 197 212 218 205 172 210 187 206 196 188 254 188 208 186 243 163 172 212 217 32 65 80 80 76 79 65 68 32 65 65 68 46 108 115 112 161 163))))
      nil
    )
    (progn
      (setq res (load path "AAD-LOAD-FAIL"))
      (if (equal res "AAD-LOAD-FAIL")
        (progn
          (princ
            (strcat
              (aad-gbk '(10 206 222 183 168 188 211 212 216 196 163 191 233 163 186))
              path
              (aad-gbk '(32 188 211 212 216 202 167 176 220 163 186))))
          nil
        )
        T
      )
    )
  )
)

(defun aad-boot (/ home picked)
  (setq home (aad-locate-home)
        picked nil)
  (if (or (null home) (= home ""))
    (progn
      (setq picked (aad-pick-file))
      (if (and picked (= (type picked) 'STR))
        (setq home (aad-trim-slash (aad-dirname picked)))
      )
    )
  )
  (cond
    ((eq picked 'missing)
     (prompt (aad-gbk '(10 203 249 209 161 206 187 214 195 195 187 211 208 32 65 65 68 46 108 115 112 161 163))))
    ((or (null home) (= home ""))
     (princ
       (aad-gbk '(10 213 210 178 187 181 189 32 65 65 68 46 108 115 112 32 203 249 212 218 206 196 188 254 188 208 163 172 206 222 183 168 188 211 212 216 205 172 196 191 194 188 196 163 191 233 161 163 199 235 189 171 185 164 190 223 176 252 183 197 212 218 205 172 210 187 206 196 188 254 188 208 186 243 163 172 212 217 32 65 80 80 76 79 65 68 32 65 65 68 46 108 115 112 161 163))))
    (t
     (aad-remember home)
     (setq *aad-home* home)
     (if (and (aad-load-mod home "aad-core.lsp")
              (aad-load-mod home "aad-dim.lsp")
              (aad-load-mod home "aad-stat.lsp")
              (aad-load-mod home "aad-bg.lsp")
              (aad-load-mod home "aad-gs.lsp")
              (aad-load-mod home "aad-zh.lsp"))
       (princ
         (aad-gbk '(10 210 209 188 211 212 216 32 65 65 68 32 185 164 190 223 176 252 161 163 191 201 211 195 195 252 193 238 163 186 65 65 68 163 168 189 199 182 200 177 234 215 162 163 169 161 162 65 65 68 84 74 163 168 205 228 205 183 205 179 188 198 163 169 161 162 65 65 68 66 71 163 168 185 220 207 223 177 234 184 223 163 169 161 162 65 65 68 71 83 163 168 184 248 203 174 177 234 215 162 163 169 161 162 65 65 68 71 83 84 74 163 168 184 248 203 174 185 164 179 204 193 191 163 169 161 162 65 65 68 90 72 163 168 184 248 203 174 215 174 186 197 163 169 161 163)))
     ))
  )
  home
)

;; Commit a drag-drop or typed (load "...") echo into LASTPROMPT, then boot.
;; APPLOAD usually does not echo that form; the registry search covers it.
(setq *aad-echo* (aad-lastprompt))
(if (not (aad-find-ci *aad-echo* "(load"))
  (progn
    (princ "\n")
    (setq *aad-echo* (aad-lastprompt))
  )
)
(aad-boot)
(princ)
