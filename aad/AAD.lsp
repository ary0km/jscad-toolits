;; AAD.lsp
;; Version: 1.3  (2026-12-04)
;; GstarCAD 2017 / AutoCAD compatible AutoLISP
;; Toolkit entry. APPLOAD this file only.
;; Locates its own folder and loads sibling modules:
;;   aad-core.lsp  shared corner detection
;;   aad-dim.lsp   command AAD
;;   aad-stat.lsp  command AADTJ
;;   aad-bg.lsp    command AADBG
;; Commands: AAD, AADTJ, AADBG
;; Keep all five files in the same folder. Do not (load) this file from a module.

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

;; findfile on a full path works even when the folder is not on the support path.
(defun aad-file-ok (path)
  (and path (findfile path))
)

;; Directory of this loader, captured at load time via (findfile "AAD.lsp").
(defun aad-locate-home (/ f dir)
  (setq f (findfile "AAD.lsp"))
  (if f
    (progn
      (setq dir (aad-dirname f))
      (if (or (null dir) (= dir ""))
        nil
        (aad-trim-slash dir)
      )
    )
    nil
  )
)

(defun aad-load-mod (home name / path res)
  (setq path (aad-join-path home name))
  (if (null (aad-file-ok path))
    (progn
      (princ
        (strcat
          (aad-gbk '(10 206 222 183 168 188 211 212 216 196 163 191 233 163 186))
          path
          (aad-gbk '(161 163 199 235 189 171 32 65 65 68 46 108 115 112 161 162 97 97 100 45 99 111 114 101 46 108 115 112 161 162 97 97 100 45 100 105 109 46 108 115 112 161 162 97 97 100 45 115 116 97 116 46 108 115 112 161 162 97 97 100 45 98 103 46 108 115 112 32 183 197 212 218 205 172 210 187 206 196 188 254 188 208 186 243 163 172 212 217 32 65 80 80 76 79 65 68 32 65 65 68 46 108 115 112 161 163))))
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

(setq *aad-home* (aad-locate-home))
(cond
  ((null *aad-home*)
   (princ
     (aad-gbk '(10 213 210 178 187 181 189 32 65 65 68 46 108 115 112 32 203 249 212 218 206 196 188 254 188 208 163 172 206 222 183 168 188 211 212 216 205 172 196 191 194 188 196 163 191 233 161 163 199 235 189 171 185 164 190 223 176 252 183 197 212 218 205 172 210 187 206 196 188 254 188 208 186 243 163 172 212 217 32 65 80 80 76 79 65 68 32 65 65 68 46 108 115 112 161 163)))
  )
  ((and (aad-load-mod *aad-home* "aad-core.lsp")
        (aad-load-mod *aad-home* "aad-dim.lsp")
        (aad-load-mod *aad-home* "aad-stat.lsp")
        (aad-load-mod *aad-home* "aad-bg.lsp"))
   (princ
     (aad-gbk '(10 210 209 188 211 212 216 32 65 65 68 32 185 164 190 223 176 252 161 163 191 201 211 195 195 252 193 238 163 186 65 65 68 163 168 189 199 182 200 177 234 215 162 163 169 161 162 65 65 68 84 74 163 168 205 228 205 183 205 179 188 198 163 169 161 162 65 65 68 66 71 163 168 185 220 207 223 177 234 184 223 163 169 161 163)))
  )
)
(princ)
