;;; packages.el --- work layer packages file for Spacemacs. -*- lexical-binding: t -*-

;; Author: Joe Tague <joetague@gmail.com>
;; URL: https://github.com/syl20bnr/spacemacs
;;
;; This file is not part of GNU Emacs.
;;
;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; Consult interfaces to the work CLIs, from Joe's private repos (built
;; with ~/proj/consult-cli-kit):
;; - consult-databricks (`databricks' CLI): jobs, clusters, SQL warehouses,
;;   Unity Catalog.  Leader keys under SPC o d.
;; - consult-newrelic (`newrelic' CLI): entities, NRQL.  Under SPC o n.
;; The CLIs come from Brewfile.work.
;;
;; Where a package comes from: a checkout in ~/proj (for developing it) is
;; used in place, otherwise quelpa clones the private repo over SSH (the
;; 1Password agent may ask to approve) and installs it like any package,
;; so it is native-compiled at install.  :files keeps the test files,
;; which need the kit, out of the install.

;;; Code:

(defun work--package-location (name)
  "Spacemacs :location for package NAME from Joe's private repos."
  (let ((dir (format "~/proj/%s/" name)))
    (if (file-directory-p dir)
        dir
      `(recipe :fetcher git
               :url ,(format "git@github.com:joetague/%s.git" name)
               :files (,(format "%s.el" name))))))

(defconst work-packages
  `((consult-databricks :location ,(work--package-location "consult-databricks"))
    (consult-newrelic :location ,(work--package-location "consult-newrelic"))))

(defun work/init-consult-databricks ()
  (use-package consult-databricks
    :defer t
    :commands (consult-databricks-dashboard consult-databricks-unity-catalog
               consult-databricks-catalogs consult-databricks-schemas
               consult-databricks-schema-objects consult-databricks-jobs
               consult-databricks-clusters consult-databricks-warehouses
               consult-databricks-set-profile)
    :init
    (spacemacs/declare-prefix "od" "databricks")
    (spacemacs/set-leader-keys
      "odd" #'consult-databricks-dashboard
      "odu" #'consult-databricks-unity-catalog
      "odt" #'consult-databricks-schema-objects
      "odj" #'consult-databricks-jobs
      "odc" #'consult-databricks-clusters
      "odw" #'consult-databricks-warehouses
      "odp" #'consult-databricks-set-profile)
    :config
    ;; Embark actions for candidates (o browse, w copy URL, i copy id, v view).
    (consult-databricks-embark-mode 1)))

(defun work/init-consult-newrelic ()
  (use-package consult-newrelic
    :defer t
    :commands (consult-newrelic-entities consult-newrelic-apm consult-newrelic-hosts
               consult-newrelic-monitors consult-newrelic-dashboards
               consult-newrelic-workloads consult-newrelic-browser
               consult-newrelic-nrql consult-newrelic-nrql-live
               consult-newrelic-nrql-history consult-newrelic-attributes
               consult-newrelic-set-profile consult-newrelic-set-account)
    :init
    (spacemacs/declare-prefix "on" "newrelic")
    (spacemacs/set-leader-keys
      "one" #'consult-newrelic-entities
      "ona" #'consult-newrelic-apm
      "onh" #'consult-newrelic-hosts
      "onm" #'consult-newrelic-monitors
      "onD" #'consult-newrelic-dashboards
      "onq" #'consult-newrelic-nrql
      "onl" #'consult-newrelic-nrql-live
      "onH" #'consult-newrelic-nrql-history
      "ont" #'consult-newrelic-attributes
      "onp" #'consult-newrelic-set-profile
      "onA" #'consult-newrelic-set-account)
    :config
    ;; Embark actions for entities, NRQL rows, queries and attributes.
    (consult-newrelic-embark-mode 1)))

;;; packages.el ends here
