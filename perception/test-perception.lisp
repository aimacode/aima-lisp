;;; -*- Mode: Lisp; Syntax: Common-Lisp; -*- File: perception/test-perception.lisp

;;;; Test cases for computer vision

(deftest perception
  "The convolution of equation (21.8) in 2-D: the kernel is not flipped,"
  "and an even side covers one more pixel to the right and below."
  ((image-rows (convolution-2d (image-from-rows '((1 2) (3 4))) '((1 -1)))) '((-1 2) (-1 4)))
  ((image-rows (convolution-2d (image-from-rows '((1 2) (3 4))) '((1) (-1)))) '((-2 -2) (3 4)))
  "Edges of an image dark on the left and bright on the right: the gradient"
  "and the Laplacian are zero inside the halves, large along the boundary;"
  "the image is padded with zeros, so the border of the bright half is an"
  "edge too."
  ((setq step-image (image-from-rows '((0 0 0 9 9 9) (0 0 0 9 9 9)
                                       (0 0 0 9 9 9) (0 0 0 9 9 9)))))
  ((setq edges (gradient-edge-detector step-image)))
  ((list (aref edges 1 0) (aref edges 1 2) (aref edges 1 3) (aref edges 1 4) (aref edges 1 5))
   '(0.0 36.0 36.0 0.0 36.0))
  ((edge-pixels edges 10)
   '((0 2) (0 3) (0 4) (0 5) (1 2) (1 3) (1 5) (2 2) (2 3) (2 5) (3 2) (3 3) (3 4) (3 5)))
  ((image-rows (laplacian-edge-detector step-image))
   '((0 0 9 18 9 18) (0 0 9 9 0 9) (0 0 9 9 0 9) (0 0 9 18 9 18)))
  "Optical flow: the second frame is the first moved 1 row down and 2"
  "columns right; the sum of squared differences finds the displacement."
  ((setq frame1 (map-image #'(lambda (i j) (+ (* 8 i) j)) (make-array '(8 8)))))
  ((setq frame2 (map-image #'(lambda (i j) (aref frame1 (mod (- i 1) 8) (mod (- j 2) 8)))
                           frame1)))
  ((multiple-value-list (sum-squared-difference frame1 frame2)) '((1 2) 0))
  ((multiple-value-list (sum-squared-difference frame1 frame1)) '((0 0) 0))
  "Segmentation of a dark and a bright region by clustering the intensities."
  ((setq two-regions (image-from-rows '((10 12 200 205) (11 13 198 202) (9 10 201 199)))))
  ((multiple-value-list (group-contour-detection two-regions 2))
   (destructuring-bind (regions centers) *
     (and (equal (image-rows regions) '((0 0 1 1) (0 0 1 1) (0 0 1 1)))
          (equal centers '(65/6 1205/6)))))
  ((image-to-graph (image-from-rows '((0 10) (20 30))))
   '(((0 0) ((1 0) . 235) ((0 1) . 245)) ((0 1) ((1 1) . 235))
     ((1 0) ((1 1) . 245)) ((1 1))))
  "Region-of-interest pooling of a 4 x 4 feature map."
  ((setq feature-map (map-image #'(lambda (i j) (+ (* 4 i) j)) (make-array '(4 4)))))
  ((pool-roi feature-map '(0 0 1 1) 2 2) '((5 7) (13 15)))
  ((pool-roi feature-map '(0.5 0 1 0.5) 1 1) '((13)))
  ((pool-rois feature-map '((0 0 1 1) (0 0 0.5 0.5)) 1 1) '(((15)) ((5))))
  "Histograms of oriented gradients of intensity ramps: one block of 2 x 2"
  "cells, whose gradients all fall in the bin of 0 degrees (a ramp along the"
  "columns) or of 80-100 degrees (along the rows)."
  ((hog (map-image #'(lambda (i j) (declare (ignore i)) j) (make-array '(8 8)))
        :cell-size 4)
   (approximately-equal * (loop for k from 0 below 36 collect (if (= (mod k 9) 0) 0.5 0))
                        1e-6))
  ((hog (map-image #'(lambda (i j) (declare (ignore j)) i) (make-array '(8 8)))
        :cell-size 4)
   (approximately-equal * (loop for k from 0 below 36 collect (if (= (mod k 9) 4) 0.5 0))
                        1e-6))
  "Edge cases: a constant image has no edges inside (its border is an edge"
  "against the zero padding), a 1 x 1 image none at all, one region is the"
  "mean intensity, and the whole map pooled to 1 x 1 is its maximum."
  ((edge-pixels (gradient-edge-detector (make-array '(4 4) :initial-element 7)) 0)
   '((0 0) (0 1) (0 2) (0 3) (1 0) (1 3) (2 0) (2 3) (3 0) (3 1) (3 2) (3 3)))
  ((image-rows (laplacian-edge-detector (make-array '(3 3) :initial-element 7)))
   '((14 7 14) (7 0 7) (14 7 14)))
  ((image-rows (gradient-edge-detector (image-from-rows '((5))))) '((0.0)))
  ((multiple-value-list (group-contour-detection (image-from-rows '((1 2) (3 6))) 1))
   (destructuring-bind (regions centers) *
     (and (equal (image-rows regions) '((0 0) (0 0))) (equal centers '(3)))))
  ((pool-roi feature-map '(0 0 1 1) 1 1) '((15)))
  "Optical flow with no shift allowed reports the displacement (0 0), with"
  "the error of the frames as they are; a constant image is one region,"
  "and has no gradient to histogram; no region of interest pools nothing."
  ((multiple-value-list (sum-squared-difference frame1 frame2 :max-shift 0))
   (and (equal (first *) '(0 0)) (> (second *) 0)))
  ((multiple-value-list (group-contour-detection (image-from-rows '((5 5) (5 5))) 2))
   (equal (image-rows (first *)) '((0 0) (0 0))))
  ((image-to-graph (image-from-rows '((5 5)))) '(((0 0) ((0 1) . 255)) ((0 1))))
  ((hog (map-image #'(lambda (i j) (declare (ignore i j)) 7) (make-array '(8 8)))
	:cell-size 4 :block-size 1)
   (every #'zerop *))
  ((hog (image-from-rows '((3))) :cell-size 1 :block-size 1)
   '(0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0))
  ((pool-rois feature-map nil 2 2) nil)
  )
