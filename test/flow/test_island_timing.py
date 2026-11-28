import os
import sys
import tempfile
import unittest

sys.path.insert(0, os.path.dirname(__file__))
import island_timing


class TestIslandTiming(unittest.TestCase):
    def test_tag_lag_uses_both_rise_and_fall_wire_delays(self):
        """tag_lag.fresh must include fall interconnect delay on mux/X -> flop/D."""
        sdf_text = """(DELAYFILE
 (CELL
  (CELLTYPE "top")
  (INSTANCE)
  (DELAY
   (ABSOLUTE
    (INTERCONNECT island.pin_capture_clkr.X island.pin_capture_r_ptr0.CLK (0.100::0.100) (0.100::0.100))
    (INTERCONNECT island.pin_capture_clkr.X island.pin_capture_r_s0_data0.CLK (0.100::0.100) (0.100::0.100))
    (INTERCONNECT island.pin_capture_clkr.X island.pin_capture_r_s0_tag0.CLK (0.100::0.100) (0.100::0.100))
    (INTERCONNECT island.pin_capture_r_ptr0.Q island.pin_capture_r_s0_data0_mux.S (0.050::0.050) (0.050::0.050))
    (INTERCONNECT island.pin_capture_r_ptr0.Q island.pin_capture_r_s0_tag0_mux.S (0.250::0.250) (0.250::0.250))
    (INTERCONNECT island.pin_capture_r_s0_data0_mux.X island.pin_capture_r_s0_data0.D (0.010::0.010) (0.090::0.090))
    (INTERCONNECT island.pin_capture_r_s0_tag0_mux.X island.pin_capture_r_s0_tag0.D (0.090::0.090) (0.010::0.010))
    (INTERCONNECT island.pin_capture_clkf.Y island.pin_capture_f_ptr0.CLK (0.100::0.100) (0.100::0.100))
    (INTERCONNECT island.pin_capture_clkf.Y island.pin_capture_f_s0_data0.CLK (0.100::0.100) (0.100::0.100))
    (INTERCONNECT island.pin_capture_clkf.Y island.pin_capture_f_s0_tag0.CLK (0.100::0.100) (0.100::0.100))
    (INTERCONNECT island.pin_capture_f_ptr0.Q island.pin_capture_f_s0_data0_mux.S (0.050::0.050) (0.050::0.050))
    (INTERCONNECT island.pin_capture_f_ptr0.Q island.pin_capture_f_s0_tag0_mux.S (0.250::0.250) (0.250::0.250))
    (INTERCONNECT island.pin_capture_f_s0_data0_mux.X island.pin_capture_f_s0_data0.D (0.010::0.010) (0.010::0.010))
    (INTERCONNECT island.pin_capture_f_s0_tag0_mux.X island.pin_capture_f_s0_tag0.D (0.010::0.010) (0.010::0.010))
   )
  )
 )
 (CELL
  (CELLTYPE "sg13cmos5l_dfrbpq_1")
  (INSTANCE island.pin_capture_r_ptr0)
  (DELAY (ABSOLUTE (IOPATH CLK Q (0.100::0.100) (0.100::0.100))))
 )
 (CELL
  (CELLTYPE "sg13cmos5l_dfrbpq_1")
  (INSTANCE island.pin_capture_f_ptr0)
  (DELAY (ABSOLUTE (IOPATH CLK Q (0.100::0.100) (0.100::0.100))))
 )
 (CELL
  (CELLTYPE "sg13cmos5l_mux2_1")
  (INSTANCE island.pin_capture_r_s0_data0_mux)
  (DELAY (ABSOLUTE (IOPATH S X (0.050::0.050) (0.050::0.050))))
 )
 (CELL
  (CELLTYPE "sg13cmos5l_mux2_1")
  (INSTANCE island.pin_capture_r_s0_tag0_mux)
  (DELAY (ABSOLUTE (IOPATH S X (0.050::0.050) (0.050::0.050))))
 )
 (CELL
  (CELLTYPE "sg13cmos5l_mux2_1")
  (INSTANCE island.pin_capture_f_s0_data0_mux)
  (DELAY (ABSOLUTE (IOPATH S X (0.050::0.050) (0.050::0.050))))
 )
 (CELL
  (CELLTYPE "sg13cmos5l_mux2_1")
  (INSTANCE island.pin_capture_f_s0_tag0_mux)
  (DELAY (ABSOLUTE (IOPATH S X (0.050::0.050) (0.050::0.050))))
 )
 (CELL
  (CELLTYPE "sg13cmos5l_dfrbpq_1")
  (INSTANCE island.pin_capture_r_s0_data0)
  (TIMINGCHECK
   (SETUP (posedge D) (posedge CLK) (0.020::0.020))
   (HOLD (posedge D) (posedge CLK) (0.010::0.010))
  )
 )
 (CELL
  (CELLTYPE "sg13cmos5l_dfrbpq_1")
  (INSTANCE island.pin_capture_r_s0_tag0)
  (TIMINGCHECK
   (SETUP (posedge D) (posedge CLK) (0.020::0.020))
   (HOLD (posedge D) (posedge CLK) (0.010::0.010))
  )
 )
 (CELL
  (CELLTYPE "sg13cmos5l_dfrbpq_1")
  (INSTANCE island.pin_capture_f_s0_data0)
  (TIMINGCHECK
   (SETUP (posedge D) (posedge CLK) (0.020::0.020))
   (HOLD (posedge D) (posedge CLK) (0.010::0.010))
  )
 )
 (CELL
  (CELLTYPE "sg13cmos5l_dfrbpq_1")
  (INSTANCE island.pin_capture_f_s0_tag0)
  (TIMINGCHECK
   (SETUP (posedge D) (posedge CLK) (0.020::0.020))
   (HOLD (posedge D) (posedge CLK) (0.010::0.010))
  )
 )
)
"""
        with tempfile.NamedTemporaryFile("w", suffix=".sdf", delete=False) as fp:
            fp.write(sdf_text)
            path = fp.name
        try:
            sdf = island_timing.Sdf(path)
            res = island_timing.tag_lag(sdf)
            # For r0: tag S=0.250, data S=0.050; mux S->X=0.050; hold=0.010, setup=0.020.
            # With both rise & fall wire delays:
            #   k=0 (early): tag wire min(0.090, 0.010)=0.010, data wire min(0.010, 0.090)=0.010 -> 170 ps
            #   k=1 (late):  tag wire max(0.090, 0.010)=0.090, data wire max(0.010, 0.090)=0.090 -> 170 ps
            # Note: with the old wire[0][k] bug, r0 had tag=0.090 and data=0.010 -> 250 ps (overestimated by 80 ps)!
            self.assertAlmostEqual(res["r0"], 170.0, places=3)
            self.assertAlmostEqual(res["worst_ps"], 170.0, places=3)
        finally:
            os.unlink(path)

    def test_main_checks_arg_count_before_opening_file(self):
        old_argv = sys.argv
        try:
            sys.argv = ["island_timing.py"]
            with self.assertRaises(SystemExit):
                island_timing.main()
        finally:
            sys.argv = old_argv


if __name__ == "__main__":
    unittest.main()
