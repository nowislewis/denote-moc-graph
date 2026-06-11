;;; denote-moc-graph.el --- denote 笔记链接可视化 (MOC = cluster) -*- lexical-binding: t; -*-

;; 把一个 denote 笔记目录扫成有向图,用 graphviz 渲染:
;;   - 普通 node 之间的 [[denote:ID]] 链接 → a -> b(带箭头)
;;   - 带 :moc: tag 的笔记 → 不画成节点,渲染成 cluster 框,
;;     框标题 = title + 主干句(* 主干句 标题下文字,链接渲染成可读 title)
;;   - MOC 可引用 MOC → 嵌套 cluster(默认收起为空框,可展开)
;;   - 多重归属:同一 node 只实画一次,避免 graphviz 跨 cluster 错乱
;;
;; 交互命令:
;;   M-x denote-moc-graph-overview   MOC 高层图(MOC 间共享 node 连边)
;;   M-x denote-moc-graph-subgraph   选一个 MOC 画子图(C-u 展开嵌套小 MOC)
;;   M-x denote-moc-graph-full       整图
;;   M-x denote-moc-graph-orphans    列孤儿节点
;; 批处理: emacs --batch -l denote-moc-graph.el -f denote-moc-graph-batch

;;; Code:

(require 'cl-lib)
(require 'subr-x)

;;;; ---------- 配置 ----------

(defvar denote-moc-graph-dir
  (expand-file-name "notes"
                    (file-name-directory (or load-file-name buffer-file-name "./")))
  "扫描的 denote 笔记目录。")

(defvar denote-moc-graph-dot-program "dot"
  "graphviz 可执行文件 (dot/neato/sfdp)。")

(defvar denote-moc-graph-output-dir
  (expand-file-name "denote-moc-graph" temporary-file-directory)
  "图片输出目录,默认放临时目录,不污染笔记库。")

(defvar denote-moc-graph-image-format "png"
  "输出图片格式 (png/svg/pdf 等 graphviz -T 支持的)。png 系统看图器兼容性最好。")

(defvar denote-moc-graph-neighbor-depth 1
  "subgraph 视图中,框外邻居 node 向外扩展的跳数。
0 = 只画 MOC 成员,不画任何框外邻居;
1 = 成员 + 直接相连的一跳邻居(默认);
n = 逐跳 BFS 扩展 n 跳。跳数越大图越大,谨慎调高。")

(defconst denote-moc-graph--link-rx "\\[\\[denote:\\([0-9T]+\\)\\(?:\\]\\[\\([^]]*\\)\\)?\\]\\]"
  "匹配 [[denote:ID]] 或 [[denote:ID][描述]];组1=ID,组2=描述(可空)。")

;; cluster 样式:展开框 / 收起框
(defconst denote-moc-graph--style-open
  "style=\"rounded,filled\"; fillcolor=\"#f0f4ff\"; color=\"#3355aa\"; fontname=\"sans\";")
(defconst denote-moc-graph--style-collapsed
  "style=\"rounded,filled,dashed\"; fillcolor=\"#fff7e6\"; color=\"#aa7700\"; fontname=\"sans\";")

;;;; ---------- 解析层 ----------

(cl-defstruct wiki-note id title tags links file claim)

(defun denote-moc-graph--parse-file (file)
  "解析单个 org 文件为 wiki-note(含 claim:主干句原始文本)。"
  (with-temp-buffer
    (insert-file-contents file)
    (cl-flet ((header (key)
                (goto-char (point-min))
                (when (re-search-forward
                       (format "^#\\+%s:[ \t]*\\(.*\\)$" key) nil t)
                  (string-trim (match-string 1)))))
      (let* ((title (header "title"))
             (id (header "identifier"))
             (tags (let ((s (header "filetags")))
                     (and s (split-string s ":" t))))
             (links '())
             (claim nil))
        ;; 链接(去掉自指)
        (goto-char (point-min))
        (while (re-search-forward denote-moc-graph--link-rx nil t)
          (let ((target (match-string 1)))
            (unless (equal target id) (push target links))))
        ;; 主干句:* 主干句 标题下到下一标题/文末
        (goto-char (point-min))
        (when (re-search-forward "^\\*+[ \t]*主干句[ \t]*$" nil t)
          (forward-line 1)
          (let ((beg (point))
                (end (if (re-search-forward "^\\*" nil t)
                         (line-beginning-position) (point-max))))
            (setq claim (string-trim (buffer-substring-no-properties beg end)))))
        (make-wiki-note :id id :title (or title id) :tags tags
                        :links (delete-dups (nreverse links))
                        :file file :claim claim)))))

(defun denote-moc-graph--scan (&optional dir)
  "扫描目录,返回 id->wiki-note 的 hash。"
  (let ((tbl (make-hash-table :test 'equal)))
    (dolist (f (directory-files (or dir denote-moc-graph-dir) t "\\.org$") tbl)
      (let ((n (denote-moc-graph--parse-file f)))
        (when (wiki-note-id n) (puthash (wiki-note-id n) n tbl))))))

(defun denote-moc-graph--moc-p (note)
  (and note (member "moc" (wiki-note-tags note))))

(defun denote-moc-graph--mocs (tbl)
  "返回所有 MOC,按 id 排序。"
  (let (mocs)
    (maphash (lambda (_ n) (when (denote-moc-graph--moc-p n) (push n mocs))) tbl)
    (sort mocs (lambda (a b) (string< (wiki-note-id a) (wiki-note-id b))))))

(defun denote-moc-graph--members (moc tbl &optional plain)
  "MOC 链接到的成员 id 列表(过滤掉库中不存在的)。
PLAIN 非 nil 时只保留普通 node(排除被引用的 MOC)。"
  (cl-remove-if-not
   (lambda (id) (let ((n (gethash id tbl)))
                  (and n (not (and plain (denote-moc-graph--moc-p n))))))
   (wiki-note-links moc)))

(defun denote-moc-graph--claim-text (moc tbl)
  "主干句渲染成可读纯文字:[[denote:ID][描述]]→描述,[[denote:ID]]→title,
连接词原样保留,换行/多空格归一。"
  (let ((s (or (wiki-note-claim moc) "")))
    (setq s (replace-regexp-in-string
             denote-moc-graph--link-rx
             (lambda (m)
               (save-match-data
                 (string-match denote-moc-graph--link-rx m)
                 (or (match-string 2 m)                       ;; 描述
                     (let ((n (gethash (match-string 1 m) tbl))) ;; 或 title
                       (if n (wiki-note-title n) (match-string 1 m))))))
             s))
    (string-trim (replace-regexp-in-string "[ \t\n]+" " " s))))

;;;; ---------- DOT 基础件 ----------

(defun denote-moc-graph--esc (s)
  "转义 DOT 字符串。"
  (replace-regexp-in-string
   "\n" "\\\\n"
   (replace-regexp-in-string "\"" "\\\\\"" (or s ""))))

(defun denote-moc-graph--nid (id) (concat "n_" id))

(defun denote-moc-graph--header (&optional name)
  (format "digraph %s {\n  rankdir=LR;\n  node [shape=box, style=rounded, fontname=\"sans\", fontsize=11];\n  edge [fontname=\"sans\", fontsize=9, color=\"#666666\"];\n"
          (or name "wiki")))

(defun denote-moc-graph--node (note &optional extra)
  "普通 node 节点行。EXTRA 是额外属性串(如框外邻居样式)。"
  (format "  %s [label=\"%s\"%s];\n"
          (denote-moc-graph--nid (wiki-note-id note))
          (denote-moc-graph--esc (wiki-note-title note))
          (if extra (concat ", " extra) "")))

(defun denote-moc-graph--cluster-label (moc tbl &optional collapsed)
  "cluster 的 label = 标题(收起时加 ▸) + 主干句。"
  (format "%s%s\\l%s"
          (denote-moc-graph--esc (wiki-note-title moc))
          (if collapsed " ▸" "")
          (denote-moc-graph--esc (denote-moc-graph--claim-text moc tbl))))

(defun denote-moc-graph--edges (note tbl visible)
  "note 指向 VISIBLE 集合内节点的边(VISIBLE=nil 表示全部非 MOC 目标)。"
  (mapconcat
   (lambda (target)
     (let ((tn (gethash target tbl)))
       (when (and tn (not (denote-moc-graph--moc-p tn))
                  (or (null visible) (member target visible)))
         (format "  %s -> %s;\n"
                 (denote-moc-graph--nid (wiki-note-id note))
                 (denote-moc-graph--nid target)))))
   (wiki-note-links note) ""))

;;;; ---------- 视图1: 单 MOC 子图(支持嵌套) ----------

(defun denote-moc-graph--cluster (moc tbl expand seen drawn)
  "递归渲染 MOC 为 cluster 框。返回 (dot . 实画的普通node-id列表)。
EXPAND 非 nil:嵌套小 MOC 展开成框套框;nil:小 MOC 收起为空框。
SEEN 防循环;DRAWN(hash)记录已实画 node,保证多重归属只画一次。"
  (if (member (wiki-note-id moc) seen)
      (cons "" nil)
    (let* ((id (wiki-note-id moc))
           (seen (cons id seen))
           (ids '())
           (parts (list (format "  subgraph cluster_%s {\n    label=\"%s\";\n    %s\n"
                                 id (denote-moc-graph--cluster-label moc tbl)
                                 denote-moc-graph--style-open))))
      (dolist (mid (denote-moc-graph--members moc tbl))
        (let ((mn (gethash mid tbl)))
          (cond
           ((denote-moc-graph--moc-p mn)
            (if expand
                (let ((sub (denote-moc-graph--cluster mn tbl expand seen drawn)))
                  (push (car sub) parts)
                  (setq ids (append ids (cdr sub))))
              ;; 收起:空框 + 隐形占位点
              (push (format "  subgraph cluster_%s {\n    label=\"%s\";\n    %s\n    %s [shape=point, style=invis, width=0];\n  }\n"
                            mid (denote-moc-graph--cluster-label mn tbl t)
                            denote-moc-graph--style-collapsed (denote-moc-graph--nid mid))
                    parts)))
           ((and mn (not (gethash mid drawn)))   ;; 普通 node,多重归属只画首框
            (puthash mid t drawn)
            (push (denote-moc-graph--node mn) parts)
            (push mid ids)))))
      (push "  }\n" parts)
      (cons (string-join (nreverse parts)) (delete-dups ids)))))

(defun denote-moc-graph--backlinks (tbl)
  "建一次反向索引:id -> 链接到它的来源 id 列表(只统计普通 node 来源)。"
  (let ((back (make-hash-table :test 'equal)))
    (maphash (lambda (src n)
               (unless (denote-moc-graph--moc-p n)
                 (dolist (tgt (wiki-note-links n))
                   (push src (gethash tgt back)))))
             tbl)
    back))

(defun denote-moc-graph--external-neighbors (mset tbl depth)
  "从 MSET(已画成员)出发,向外 BFS 扩展 DEPTH 跳,返回新增的普通 node id 列表。
出链与入链都算一跳;不含 MSET 自身,不含 MOC。DEPTH<=0 时返回空。"
  (if (<= depth 0)
      nil
    (let* ((back (denote-moc-graph--backlinks tbl))
           (seen (make-hash-table :test 'equal))
           (frontier (copy-sequence mset))
           (result '()))
      (dolist (id mset) (puthash id t seen))
      (dotimes (_ depth)
        (let (next)
          (dolist (id frontier)
            (let ((n (gethash id tbl)))
              (dolist (nb (append (and n (wiki-note-links n))   ;; 出链
                                  (gethash id back)))            ;; 入链
                (let ((nn (gethash nb tbl)))
                  (when (and nn (not (denote-moc-graph--moc-p nn))
                             (not (gethash nb seen)))
                    (puthash nb t seen)
                    (push nb result)
                    (push nb next))))))
          (setq frontier next)))
      (nreverse result))))

(defun denote-moc-graph--dot-subgraph (moc tbl &optional expand)
  "单 MOC 子图:MOC 成框;成员间链接画框内;链向/被链的框外普通 node
以灰色虚线画在框外;不显示无关 MOC。EXPAND 非 nil 展开嵌套小 MOC。"
  (let* ((cluster (denote-moc-graph--cluster moc tbl expand nil (make-hash-table :test 'equal)))
         (mset (cdr cluster))
         (ext (denote-moc-graph--external-neighbors mset tbl denote-moc-graph-neighbor-depth))
         (parts nil))
    (push (denote-moc-graph--header) parts)
    (push (car cluster) parts)
    ;; 框外邻居节点
    (dolist (id ext)
      (push (denote-moc-graph--node (gethash id tbl)
                              "color=\"#999999\", fontcolor=\"#666666\", style=\"rounded,dashed\"")
            parts))
    ;; 边:成员之间 + 成员↔框外邻居
    (let ((visible (append mset ext)))
      (dolist (id mset) (push (denote-moc-graph--edges (gethash id tbl) tbl visible) parts))
      (dolist (id ext)  (push (denote-moc-graph--edges (gethash id tbl) tbl mset) parts)))
    (push "}\n" parts)
    (string-join (nreverse parts))))

;;;; ---------- 视图2: MOC 高层图 ----------

(defun denote-moc-graph--dot-overview (tbl)
  "只画 MOC 节点;两 MOC 共享普通 node 则连边,标共享数与名称。"
  (let ((mocs (denote-moc-graph--mocs tbl))
        (parts (list "digraph moc_overview {\n  rankdir=TB;\n  node [shape=folder, style=filled, fillcolor=\"#fff3d6\", color=\"#aa7700\", fontname=\"sans\"];\n  edge [fontname=\"sans\", fontsize=9, color=\"#888888\", dir=none];\n")))
    (dolist (m mocs)
      (push (format "  m_%s [label=\"%s\"];\n"
                    (wiki-note-id m) (denote-moc-graph--esc (wiki-note-title m)))
            parts))
    (cl-loop for (a . rest) on mocs do
      (dolist (b rest)
        (let ((shared (cl-intersection (denote-moc-graph--members a tbl t)
                                       (denote-moc-graph--members b tbl t) :test 'equal)))
          (when shared
            (push (format "  m_%s -> m_%s [label=\"共享 %d\\n%s\"];\n"
                          (wiki-note-id a) (wiki-note-id b) (length shared)
                          (denote-moc-graph--esc
                           (mapconcat (lambda (id) (wiki-note-title (gethash id tbl)))
                                      shared "\\n")))
                  parts)))))
    (push "}\n" parts)
    (string-join (nreverse parts))))

;;;; ---------- 视图3: 整图 ----------

(defun denote-moc-graph--dot-full (tbl)
  "整图:每个 MOC 一框,成员同属多框只实画首框;游离 node 画框外;
所有普通 node 间真实链接连边。"
  (let ((drawn (make-hash-table :test 'equal))
        (parts (list (denote-moc-graph--header))))
    ;; 每个 MOC 一个框
    (dolist (m (denote-moc-graph--mocs tbl))
      (push (format "  subgraph cluster_%s {\n    label=\"%s\";\n    %s\n"
                    (wiki-note-id m) (denote-moc-graph--cluster-label m tbl)
                    denote-moc-graph--style-open)
            parts)
      (dolist (id (denote-moc-graph--members m tbl t))
        (unless (gethash id drawn)
          (puthash id t drawn)
          (push (denote-moc-graph--node (gethash id tbl)) parts)))
      (push "  }\n" parts))
    ;; 游离 node(不属任何 MOC,含孤儿)
    (maphash (lambda (id n)
               (unless (or (denote-moc-graph--moc-p n) (gethash id drawn))
                 (puthash id t drawn)
                 (push (denote-moc-graph--node n) parts)))
             tbl)
    ;; 所有普通 node 的真实链接边
    (maphash (lambda (_ n)
               (unless (denote-moc-graph--moc-p n)
                 (push (denote-moc-graph--edges n tbl nil) parts)))
             tbl)
    (push "}\n" parts)
    (string-join (nreverse parts))))

;;;; ---------- 渲染 ----------

(defun denote-moc-graph--render (dot basename)
  "把 DOT 写文件并调 graphviz 出图,返回图片路径。
输出到 `denote-moc-graph-output-dir',格式由 `denote-moc-graph-image-format' 决定。"
  (make-directory denote-moc-graph-output-dir t)
  (let* ((dir denote-moc-graph-output-dir)
         (fmt denote-moc-graph-image-format)
         (dotfile (expand-file-name (concat basename ".dot") dir))
         (imgfile (expand-file-name (concat basename "." fmt) dir)))
    (with-temp-file dotfile (insert dot))
    (unless (zerop (call-process denote-moc-graph-dot-program nil
                                 (get-buffer-create "*denote-moc-graph-dot*") nil
                                 (concat "-T" fmt) dotfile "-o" imgfile))
      (error "graphviz failed, see *denote-moc-graph-dot*"))
    (message "denote-moc-graph: %s" imgfile)
    imgfile))

(defun denote-moc-graph--show (img)
  "在 Emacs 中打开 IMG(只被交互命令调用)。"
  (find-file img))

;;;; ---------- 交互命令 ----------

;;;###autoload
(defun denote-moc-graph-overview ()
  "MOC 高层图。"
  (interactive)
  (denote-moc-graph--show
   (denote-moc-graph--render (denote-moc-graph--dot-overview (denote-moc-graph--scan)) "graph-overview")))

;;;###autoload
(defun denote-moc-graph-subgraph (&optional expand)
  "选一个 MOC 画子图。C-u 前缀则展开嵌套小 MOC 的内部 node。"
  (interactive "P")
  (let* ((tbl (denote-moc-graph--scan))
         (alist (mapcar (lambda (m) (cons (wiki-note-title m) m)) (denote-moc-graph--mocs tbl)))
         (moc (cdr (assoc (completing-read "MOC: " (mapcar #'car alist) nil t) alist))))
    (denote-moc-graph--show
     (denote-moc-graph--render (denote-moc-graph--dot-subgraph moc tbl expand)
                         (concat "graph-" (wiki-note-id moc) (if expand "-expand" ""))))))

;;;###autoload
(defun denote-moc-graph-full ()
  "整图。"
  (interactive)
  (denote-moc-graph--show
   (denote-moc-graph--render (denote-moc-graph--dot-full (denote-moc-graph--scan)) "graph-full")))

;;;###autoload
(defun denote-moc-graph-orphans ()
  "列出孤儿节点(无出链且无入链,排除 MOC)。"
  (interactive)
  (let* ((tbl (denote-moc-graph--scan))
         (incoming (make-hash-table :test 'equal))
         orphans)
    (maphash (lambda (_ n) (dolist (l (wiki-note-links n)) (puthash l t incoming))) tbl)
    (maphash (lambda (id n)
               (unless (or (denote-moc-graph--moc-p n) (wiki-note-links n) (gethash id incoming))
                 (push (wiki-note-title n) orphans)))
             tbl)
    (message "孤儿节点 (%d): %s" (length orphans)
             (if orphans (string-join orphans ", ") "无"))
    orphans))

;;;; ---------- 批处理 ----------

(defun denote-moc-graph-batch ()
  "生成高层图 + 整图 + 各 MOC 子图,并打印孤儿。"
  (let ((tbl (denote-moc-graph--scan)))
    (denote-moc-graph--render (denote-moc-graph--dot-overview tbl) "graph-overview")
    (denote-moc-graph--render (denote-moc-graph--dot-full tbl) "graph-full")
    (dolist (m (denote-moc-graph--mocs tbl))
      (denote-moc-graph--render (denote-moc-graph--dot-subgraph m tbl)
                          (concat "graph-" (wiki-note-id m))))
    (denote-moc-graph-orphans)))

(provide 'denote-moc-graph)
;;; denote-moc-graph.el ends here
