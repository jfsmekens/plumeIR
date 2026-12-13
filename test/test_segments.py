"""Pauses in the acquisition, segments and line breaks (plumeIR.segments)."""
import numpy as np
import pandas as pd
import pytest

from plumeIR.quantities import spectrum_times
from plumeIR.segments import (
    PAUSE_FACTOR, acquisition_pauses, acquisition_segments, line_breaks, segments_of,
)
from plumeIR.series.folder import read_acquired

T0 = np.datetime64("2021-08-11T10:00:00")


def times(steps) -> np.ndarray:
    """Times from steps [s]."""
    return T0 + np.concatenate([[0], np.cumsum(steps)]).astype("timedelta64[s]")


def ids(steps) -> list[str]:
    return [str(pd.Timestamp(t).isoformat()) for t in times(steps)]


class TestPauses:

    def test_a_steady_cadence_has_none(self):
        rng = np.random.default_rng(0)
        assert not acquisition_pauses(times(rng.uniform(3.4, 4.0, 400))).any()

    def test_fewer_than_three_steps_judge_nothing(self):
        assert acquisition_pauses(times([10, 600])).tolist() == [False, False]
        assert acquisition_pauses(times([10])).tolist() == [False]
        assert acquisition_pauses(times([])).tolist() == []

    def test_three_steps_are_enough(self):
        assert acquisition_pauses(times([10, 10, 120])).tolist() == [False, False, True]

    def test_a_pause_early_in_a_series_is_found(self):
        """The first steps are judged against the median of the first ten."""
        steps = [10, 10, 300] + [10] * 100
        assert np.flatnonzero(acquisition_pauses(times(steps))).tolist() == [2]

    def test_pauses_are_found_through_a_long_series(self):
        steps = [10] * 5 + [200] + [10] * 100 + [300] + [10] * 20
        assert np.flatnonzero(acquisition_pauses(times(steps))).tolist() == [5, 106]

    def test_a_change_of_cadence_is_followed(self):
        """A rolling median: a slower cadence is not a run of pauses."""
        steps = [2] * 100 + [8] * 100
        assert not acquisition_pauses(times(steps)).any()

    def test_just_above_and_below_the_factor(self):
        steps = [10] * 20
        assert acquisition_pauses(times(steps + [PAUSE_FACTOR * 10 + 1]))[-1]
        assert not acquisition_pauses(times(steps + [PAUSE_FACTOR * 10 - 1]))[-1]

    def test_a_fixed_gap_replaces_the_rule(self):
        assert acquisition_pauses(times([10, 30, 10]), gap=20).tolist() == [False, True, False]

    def test_no_times_no_pauses(self):
        assert not acquisition_pauses(np.arange(5.0)).any()
        t = times([10, 10, 600, 10]).astype("datetime64[ns]")
        t[1] = np.datetime64("NaT", "ns")
        assert not acquisition_pauses(t).any()

    def test_bad_rule(self):
        with pytest.raises(ValueError, match="factor"):
            acquisition_pauses(times([1, 1, 1]), factor=1.0)

    def test_segments_count_up_at_each_pause(self):
        steps = [10] * 5 + [200] + [10] * 3
        assert acquisition_segments(times(steps)).tolist() == [0] * 6 + [1] * 4


class TestAcquired:
    """Judged on every spectrum acquired, never on those drawn alone."""

    STEPS = [5.7] * 30 + [5.7] * 20 + [5.7] * 30     # 81 spectra, no pause

    def test_a_skipped_stretch_is_not_a_pause(self):
        every = ids(self.STEPS)
        fitted = every[:30] + every[50:]              # 20 skipped in the middle
        # Fitted alone, the hole is 21 steps long: a pause.
        assert segments_of(fitted, None, spectrum_times).max() == 1
        # Among every spectrum acquired, there is none.
        assert segments_of(fitted, every, spectrum_times).max() == 0

    def test_the_line_still_breaks_at_a_skipped_stretch(self):
        every = ids(self.STEPS)
        fitted = every[:30] + every[50:]
        assert line_breaks(fitted, every, spectrum_times).tolist() == [30]

    def test_the_line_breaks_at_a_dropped_spectrum_and_a_pause(self):
        every = ids([10] * 20 + [600] + [10] * 5)
        drawn = every[:7] + every[8:]
        assert line_breaks(drawn, every, spectrum_times).tolist() == [7, 20]

    def test_drawn_out_of_order_or_unsorted_ids(self):
        every = ids([10] * 10)
        shuffled = every[::-1]
        assert line_breaks(every, shuffled, spectrum_times).tolist() == []

    def test_a_foreign_list_is_ignored(self):
        every = ids([10] * 10)
        # Judged on the drawn spectra alone: a 30 s step at a 10 s cadence
        # is no pause, and nothing says spectra were dropped.
        assert line_breaks(every[:3] + every[5:], ["a", "b"], spectrum_times).tolist() == []
        assert line_breaks(every[:3] + every[5:], every, spectrum_times).tolist() == [3]

    def test_spectra_named_by_number_follow_the_list(self):
        every = [f"s{i}" for i in range(6)]
        assert line_breaks(["s0", "s1", "s3", "s4"], every, spectrum_times).tolist() == [2]


class TestFolder:

    def test_acquired_read_from_the_preprocessing_table(self, tmp_path):
        every = ids([5.7] * 4)
        pd.DataFrame({"spectrum_id": every, "fitted": [True, False, True, True, True]}).to_csv(
            tmp_path / "preprocess.csv", index=False)
        assert read_acquired(tmp_path) == every

    def test_no_table_none(self, tmp_path):
        assert read_acquired(tmp_path) is None
