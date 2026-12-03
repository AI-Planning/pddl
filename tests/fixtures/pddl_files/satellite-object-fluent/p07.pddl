(define (problem strips-sat-x-1)
(:domain satellite)
(:objects
	satellite0 - satellite
	instrument0 - instrument
	instrument1 - instrument
	instrument2 - instrument
	satellite1 - satellite
	instrument3 - instrument
	satellite2 - satellite
	instrument4 - instrument
	instrument5 - instrument
	satellite3 - satellite
	instrument6 - instrument
	instrument7 - instrument
	image2 - mode
	image1 - mode
	image0 - mode
	image3 - mode
	Star3 - direction
	GroundStation2 - direction
	Star1 - direction
	GroundStation4 - direction
	GroundStation0 - direction
	Phenomenon5 - direction
	Star6 - direction
	Star7 - direction
	Planet8 - direction
	Planet9 - direction
	Planet10 - direction
	Planet11 - direction
)
(:init
	(= (total-cost) 0)
	(supports instrument0 image1)
	(supports instrument0 image3)
	(= (calibration_target instrument0) Star1)
	(supports instrument1 image3)
	(= (calibration_target instrument1) GroundStation0)
	(supports instrument2 image0)
	(= (calibration_target instrument2) GroundStation2)
	(on_board instrument0 satellite0)
	(on_board instrument1 satellite0)
	(on_board instrument2 satellite0)
	(power_avail satellite0)
	(= (pointing satellite0) Star6)
	(supports instrument3 image0)
	(supports instrument3 image2)
	(= (calibration_target instrument3) GroundStation4)
	(on_board instrument3 satellite1)
	(power_avail satellite1)
	(= (pointing satellite1) GroundStation0)
	(supports instrument4 image1)
	(supports instrument4 image0)
	(= (calibration_target instrument4) Star1)
	(supports instrument5 image2)
	(supports instrument5 image0)
	(supports instrument5 image1)
	(= (calibration_target instrument5) Star1)
	(on_board instrument4 satellite2)
	(on_board instrument5 satellite2)
	(power_avail satellite2)
	(= (pointing satellite2) Star6)
	(supports instrument6 image2)
	(supports instrument6 image1)
	(supports instrument6 image0)
	(= (calibration_target instrument6) GroundStation4)
	(supports instrument7 image3)
	(supports instrument7 image0)
	(supports instrument7 image1)
	(= (calibration_target instrument7) GroundStation0)
	(on_board instrument6 satellite3)
	(on_board instrument7 satellite3)
	(power_avail satellite3)
	(= (pointing satellite3) GroundStation2)
)
(:goal (and
	(= (pointing satellite1) Star1)
	(= (pointing satellite2) Phenomenon5)
	(have_image Phenomenon5 image0)
	(have_image Star6 image1)
	(have_image Star7 image0)
	(have_image Planet8 image0)
	(have_image Planet9 image3)
	(have_image Planet10 image0)
	(have_image Planet11 image2)
))
(:metric minimize (total-cost))
)