;;; +geo.el -*- lexical-binding: t; -*-

(use-package! gpx 
  :after osm
  :config
  (defun gpx-show-map-osm (file _track _segment)
    (osm-open file))
  (setq gpx-show-map-function #'gpx-show-map-osm))
