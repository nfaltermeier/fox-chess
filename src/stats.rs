#[allow(unused)]
/// Implementation from https://en.wikipedia.org/wiki/Algorithms_for_calculating_variance#Welford%27s_online_algorithm
pub struct OnlineStats {
    mean: f32,
    count: f32,
    m2: f32,
}

#[allow(unused)]
impl OnlineStats {
    pub fn new() -> Self {
        OnlineStats { mean: 0.0, count: 0.0, m2: 0.0 }
    }

    pub fn add(&mut self, val: f32) {
        self.count += 1.0;
        let old_mean = self.mean;
        self.mean += (val - self.mean) / self.count;
        self.m2 += (val - old_mean) * (val - self.mean);
    }

    pub fn remove(&mut self, val: f32) {
        self.count -= 1.0;
        let old_mean = self.mean;
        self.mean -= (val - self.mean) / self.count;
        self.m2 -= (val - old_mean) * (val - self.mean);
    }

    pub fn mean(&self) -> f32 {
        self.mean
    }

    /// Use when every value is added to the stats
    pub fn variance(&self) -> f32 {
        self.m2 / self.count
    }

    /// Use when only a sample of values are added to the stats
    pub fn sample_variance(&self) -> f32 {
        self.m2 / (self.count - 1.0)
    }

    pub fn standard_deviation(&self) -> f32 {
        self.variance().sqrt()
    }

    pub fn sample_standard_deviation(&self) -> f32 {
        self.sample_variance().sqrt()
    }
}
