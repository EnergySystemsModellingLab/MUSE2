//! Appraisal results and merit-order sorting for the population agent.
use super::optimisation::activity_per_capacity;
use crate::asset::AssetRef;
use crate::simulation::agent::comparison::{compare_approx, compare_asset_fallback};
use crate::time_slice::TimeSliceID;
use crate::units::{Activity, ActivityPerCapacity, Capacity};
use indexmap::IndexMap;
use std::cmp::Ordering;

/// The result of appraising one option against the complete demand profile.
pub struct AppraisalOutput {
    /// The asset being appraised.
    pub asset: AssetRef,
    /// Capacity required to supply the full demand profile.
    pub capacity: Capacity,
    /// Activity per unit capacity for the fitted profile.
    pub activity_per_capacity: IndexMap<TimeSliceID, ActivityPerCapacity>,
    /// Total objective value for supplying the full demand profile.
    pub metric: f64,
}

impl AppraisalOutput {
    /// Build an appraisal result and convert its activity profile to per-capacity values.
    pub fn new(
        asset: AssetRef,
        capacity: Capacity,
        activity: &IndexMap<TimeSliceID, Activity>,
        metric: f64,
    ) -> Self {
        Self {
            asset,
            capacity,
            activity_per_capacity: activity_per_capacity(activity, capacity),
            metric,
        }
    }
}

/// Sort by investment priority, preserving the existing commissioned/newer tie-break rules.
///
/// Lower optimisation cost is better. If metrics are approximately equal, the asset fallback is
/// used; remaining ties retain the input order.
pub fn sort_appraisal_outputs(outputs: &mut [AppraisalOutput]) {
    outputs.sort_by(
        |left, right| match compare_approx(left.metric, right.metric) {
            Ordering::Equal => compare_asset_fallback(&left.asset, &right.asset),
            ordering => ordering,
        },
    );
}

/// Count the best options indistinguishable from the first under metric and fallback ordering.
///
/// The first option is excluded from the count. The caller uses this to log when the selected
/// option is not uniquely best.
pub fn count_equal_and_best_appraisal_outputs(outputs: &[AppraisalOutput]) -> usize {
    let Some(best) = outputs.first() else {
        return 0;
    };
    outputs[1..]
        .iter()
        .take_while(|output| {
            compare_approx(output.metric, best.metric).is_eq()
                && compare_asset_fallback(&output.asset, &best.asset).is_eq()
        })
        .count()
}
