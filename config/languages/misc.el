;;; Misc languages.
(setq-default sh-indentation 2)
(setq-default css-indent-offset 2)

;; Bazel.
(use-package bazel
  :ensure t
  :mode (("\\.bazel\\'" . bazel-mode)
         ("\\.bzl\\'" . bazel-mode)
         ("\\BUILD\\'" . bazel-mode)
         ("\\WORKSPACE\\'" . bazel-mode)
         ))

;; yaml-mode.
(use-package yaml-mode
  :ensure t)

;; Markdown mode.
(defun markdown-preview-with-mermaid (preview &rest args)
  "Load Mermaid for browser previews that contain a Mermaid code block."
  (let ((markdown-xhtml-body-epilogue
         (concat markdown-xhtml-body-epilogue
                 "
<script type=\"module\">
const blocks = document.querySelectorAll('pre > code.language-mermaid');
if (blocks.length) {
  const { default: mermaid } = await import('https://cdn.jsdelivr.net/npm/mermaid@12.4.1/dist/mermaid.esm.min.mjs');
  mermaid.initialize({ startOnLoad: false, securityLevel: 'strict' });
  const nodes = Array.from(blocks, block => {
    const diagram = document.createElement('div');
    diagram.textContent = block.textContent;
    block.parentElement.replaceWith(diagram);
    return diagram;
  });
  await mermaid.run({ nodes, suppressErrors: true });
}
</script>")))
    (apply preview args)))

(use-package markdown-mode
  :ensure t
  :mode (("\\.text\\'" . markdown-mode)
         ("\\.markdown\\'" . markdown-mode)
         ("\\.md\\'" . markdown-mode))
  :config
  (when (executable-find "cmark-gfm")
    (setq markdown-command
          '("cmark-gfm" "--unsafe" "-e" "table" "-e" "strikethrough"
            "-e" "autolink" "-e" "tasklist")))
  (advice-add 'markdown-preview :around #'markdown-preview-with-mermaid))

;; xml.
(use-package xml
  :mode (("\\.launch\\'" . xml-mode)))

;; Docker.
(use-package dockerfile-mode
  :ensure t
  :mode (("Dockerfile\\'" . dockerfile-mode)))

;; Protobuf.
(use-package protobuf-mode
  :ensure t
  :mode (("\\.proto\\'" . protobuf-mode)
         ("\\.pbtxt\\'" . protobuf-mode)))

;; Javascript.
(use-package js
  :config (setq js-indent-level 2))

;; Typescript.
(use-package typescript-mode
  :ensure t
  :config (progn (setq typescript-indent-level 2))
  :mode (("\\.ts\\'" . typescript-mode)))
