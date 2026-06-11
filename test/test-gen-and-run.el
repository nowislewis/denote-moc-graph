;;; test-gen-and-run.el --- 自动生成 denote-moc-graph 测试集并运行测试 -*- lexical-binding: t; -*-

;; 使用方法:
;; emacs -Q --batch -l ../denote-moc-graph.el -l ./test-gen-and-run.el -f test-denote-moc-graph

(require 'denote-moc-graph)

(defvar test-notes-dir (expand-file-name "test-notes" (file-name-directory (or load-file-name default-directory))))

(defun test-L (id desc) (concat "[[denote:" id "][" desc "]]"))

(defun test-mk (id title tags body)
  (let ((path (expand-file-name (concat id "--" title ".org") test-notes-dir)))
    (with-temp-file path
      (insert (concat "#+title:      " title "\n"
                      "#+date:       [2026-06-10 Wed 10:00]\n"
                      "#+filetags:   " tags "\n"
                      "#+identifier: " id "\n\n" body)))))

(defun test-generate-mock-notes ()
  "生成模拟的 NPU 知识网,包含长链、多重归属、孤儿、嵌套 MOC。"
  (when (file-exists-p test-notes-dir)
    (delete-directory test-notes-dir t))
  (make-directory test-notes-dir t)
  
  ;; 1. 制造 A -> B -> C -> D -> E 长链 (测 BFS Depth)
  (test-mk "210201" "节点A" ":链:" (concat "* 关联\n- " (test-L "210202" "节点B")))
  (test-mk "210202" "节点B" ":链:" (concat "* 关联\n- " (test-L "210203" "节点C")))
  (test-mk "210203" "节点C" ":链:" (concat "* 关联\n- " (test-L "210204" "节点D")))
  (test-mk "210204" "节点D" ":链:" (concat "* 关联\n- " (test-L "210205" "节点E")))
  (test-mk "210205" "节点E" ":链:" "* 正文\n叶子")
  (test-mk "210210" "MOC_链测试" ":moc:链:" (concat "* 主干句\n只收录" (test-L "210203" "节点C")))

  ;; 2. NPU 知识网 (测多重归属、嵌套 MOC)
  (test-mk "210001" "量化" ":NPU:" (concat "* 关联\n- " (test-L "210002" "类型")))
  (test-mk "210002" "类型" ":NPU:" (concat "* 关联\n- " (test-L "210003" "带宽")))
  (test-mk "210003" "带宽" ":NPU:" (concat "* 关联\n- " (test-L "210004" "DMA")))
  (test-mk "210004" "DMA" ":NPU:" "* 正文\n叶子节点")
  (test-mk "210005" "融合" ":NPU:" (concat "* 关联\n- " (test-L "210003" "带宽")))
  
  ;; 3. 孤儿
  (test-mk "210090" "孤儿A" ":NPU:" "* 正文\n孤儿")
  
  ;; 4. MOC层 (测 Overview 连线、Subgraph)
  (test-mk "210100" "MOC_模型压缩" ":moc:NPU:" (concat "* 主干句\n用" (test-L "210001" "量化") "省" (test-L "210003" "带宽")))
  (test-mk "210101" "MOC_计算图" ":moc:NPU:" (concat "* 主干句\n用" (test-L "210005" "融合") "省" (test-L "210003" "带宽")))
  (test-mk "210130" "MOC_总览" ":moc:NPU:" (concat "* 主干句\n" (test-L "210100" "MOC_模型压缩") "和" (test-L "210101" "MOC_计算图") "都重要")))

(defun test-denote-moc-graph ()
  "生成测试集并跑一遍渲染输出。"
  (test-generate-mock-notes)
  (message "=== 测试集已生成至 %s ===" test-notes-dir)
  
  ;; 覆盖配置
  (setq denote-moc-graph-dir test-notes-dir)
  (setq denote-moc-graph-output-dir (expand-file-name "test-output" (file-name-directory (or load-file-name default-directory))))
  (setq denote-moc-graph-image-format "png")
  
  (when (file-exists-p denote-moc-graph-output-dir)
    (delete-directory denote-moc-graph-output-dir t))
  
  (message "=== 开始运行渲染批处理 ===")
  (denote-moc-graph-batch)
  
  (message "=== 测试深度 BFS (Depth 0 -> 2) ===")
  (let* ((tbl (denote-moc-graph--scan))
         (moc (gethash "210210" tbl)))
    (dolist (d '(0 1 2))
      (let ((denote-moc-graph-neighbor-depth d))
        (denote-moc-graph--render (denote-moc-graph--dot-subgraph moc tbl)
                                  (format "graph-DepthTest-d%d" d)))))
                                  
  (message "=== 嵌套大 MOC 强制展开测试 ===")
  (let* ((tbl (denote-moc-graph--scan))
         (moc (gethash "210130" tbl)))
    (denote-moc-graph--render (denote-moc-graph--dot-subgraph moc tbl t) "graph-ExpandTest"))
    
  (message "=== 测试完成。图片在 %s ===" denote-moc-graph-output-dir))

(provide 'test-gen-and-run)
