;;;; dexador.lisp -- the one DEXADOR function lem-lisp-mode calls (DEX:GET, in
;;;; ext/quickdocs), for Modus.
;;;;
;;;; Real dexador needs cl+ssl through CFFI, which Modus does not have.  The Lem
;;;; loader defines the system "dexador" as this file before lem-lisp-mode asks
;;;; for it.  Quickdocs lookup reports that it has no HTTP client here; nothing
;;;; else in lisp mode goes to the network.

(defpackage :dexador
  (:use :cl)
  (:nicknames :dex)
  (:shadow #:get)
  (:export #:get))
(in-package :dexador)

(defun get (uri &rest args)
  (declare (ignore args))
  (error "No HTTP client in this Lem build (asked for ~A)." uri))
