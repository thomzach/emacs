;;; -*- lexical-binding: t; -*-

(require 'org)

(use-package org-bullets
  :ensure t)
(add-hook 'org-mode-hook (lambda () (org-bullets-mode 1)))


(use-package org
  :ensure nil
  :config
  (setq org-directory "~/org/")
  (setq org-agenda-files '("~/org/tasks.org"
			   "~/org/meetings.org"))
  (setq org-todo-keywords '(
			    (sequence "TODO(t)" "NEXT(n)" "|" "DONE(d)" "CANCELED(c)")))

  (setq org-startup-folded 'showall)
  (setq org-return-follows-link t)
  (setq org-M-RET-may-split-line '((default . nil)))
  (setq org-insert-heading-respect-content t)
  (setq org-log-done 'time)

  (setq org-capture-templates
	'(("t" "Add task to inbox" entry
           (file "~/org/tasks.org")
           "* TODO %^{Task}\n:PROPERTIES:\n:CREATED: %U\n::END:\n%?"
	   :empty-lines 1)))

(use-package org-agenda
  :ensure nil
  :after org
  :config

  (setq org-agenda-todo-ignore-scheduled nil)
  (setq org-agenda-start-with-log-mode nil)

  (setq org-agenda-time-grid
	'((daily today require-timed)
          ;; lines every 30 minutes
          (800 1000 1200 1400 1600)
          "......"
          "----------------"))

(use-package org-capture
  :ensure nil
  :after org-agenda
  :config

  (setq org-agenda-custom-commands
	'(("u" "Unscheduled Tasks" todo ""
           ((org-agenda-todo-ignore-scheduled t)))
	  ("d" "Daily Agenda"
	   ((agenda "" ((org-agenda-span 'day)))))
	  )))))

(global-set-key "\C-cc" 'org-capture)
(global-set-key "\C-ca" 'org-agenda)

(provide 'zt-org)
