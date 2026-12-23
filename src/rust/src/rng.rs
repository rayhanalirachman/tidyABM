//! Random draws for the Rust engine: [`with_rng`] is the only way to get an [`RRng`].
//! Draws come from R's generator, or, inside a run loop with `tidyABM.rng = "fast"`,
//! from tidyABM's own generator seeded from R's stream (dev/adr/0002, 0006).

use crate::rapi;
use std::cell::Cell;
use std::marker::PhantomData;
use std::panic::{catch_unwind, resume_unwind, AssertUnwindSafe};
use tidyabm_core::sample::RDraws;
use tidyabm_core::xoshiro::Xoshiro;

/// Draws of `d` into `out` from tidyABM's own generator; `false` (nothing drawn)
/// for an Rmath variate it does not make, which then comes from R's stream.
fn fast_fill(g: &mut Xoshiro, out: &mut [f64], d: Draw) -> bool {
    // the same Rmath function (fn pointers compared by address)
    let is = |f: usize, h: usize| f == h;
    let (runif, rnorm, rlnorm): (Rmath2, Rmath2, Rmath2) =
        (rapi::Rf_runif, rapi::Rf_rnorm, rapi::Rf_rlnorm);
    let rexp: Rmath1 = rapi::Rf_rexp;
    let bulk = out.len() >= tidyabm_core::xoshiro::LANES_MIN;
    match d {
        Draw::Unif if bulk => g.lanes().fill_unif(out),
        Draw::Index(dn) if bulk => g.lanes().fill_index(out, dn as u64),
        Draw::Rmath2(f, a, b) if bulk && is(f as usize, runif as usize) => {
            g.lanes().fill_unif(out);
            if a == b {
                out.fill(a);
            } else {
                out.iter_mut().for_each(|o| *o = a + (b - a) * *o);
            }
        }
        Draw::Unif => out.iter_mut().for_each(|o| *o = g.unif()),
        Draw::Norm => g.fill_norm(out),
        Draw::Exp => out.iter_mut().for_each(|o| *o = -g.unif().ln()),
        Draw::Index(dn) => out.iter_mut().for_each(|o| *o = g.index(dn as u64) as f64),
        // `?runif`, `?rnorm`, `?rlnorm`: callers have checked the parameters
        Draw::Rmath2(f, a, b) if is(f as usize, runif as usize) => out
            .iter_mut()
            .for_each(|o| *o = if a == b { a } else { a + (b - a) * g.unif() }),
        Draw::Rmath2(f, a, b) if is(f as usize, rnorm as usize) => {
            g.fill_norm(out);
            out.iter_mut().for_each(|o| *o = a + b * *o)
        }
        Draw::Rmath2(f, a, b) if is(f as usize, rlnorm as usize) => {
            out.iter_mut().for_each(|o| *o = (a + b * g.norm()).exp())
        }
        // `Rf_rexp()` takes the scale
        Draw::Rmath1(f, scale) if is(f as usize, rexp as usize) => {
            out.iter_mut().for_each(|o| *o = -scale * g.unif().ln())
        }
        _ => return false,
    }
    true
}
thread_local! {
    /// The run loop's own generator while a fast run is active (taken by `with_rng`).
    static FAST: Cell<Option<Xoshiro>> = const { Cell::new(None) };
}

/// Whether a [`FastScope`] (`tidyABM.rng = "fast"`) is currently active.
#[inline]
pub(crate) fn is_fast_active() -> bool {
    FAST.with(|f| f.get().is_some())
}

/// While alive, draws inside `with_rng` come from tidyABM's own generator, seeded
/// from four uniforms of R's stream (so `set.seed()` reproduces the run). Dropping
/// it restores what was there before.
pub(crate) struct FastScope(Option<Xoshiro>);

impl FastScope {
    pub(crate) fn begin() -> savvy::Result<Self> {
        let prev = FAST.with(Cell::take);
        let mut u = [0.0; 4];
        with_rng(|r| r.fill(&mut u, Draw::Unif))?;
        let w = |k: usize| (u[k] * 4_294_967_296.0) as u64;
        FAST.with(|f| f.set(Some(Xoshiro::seeded(w(0) << 32 | w(1), w(2) << 32 | w(3)))));
        Ok(FastScope(prev))
    }
}

impl Drop for FastScope {
    fn drop(&mut self) {
        FAST.with(|f| f.set(self.0.take()));
    }
}

/// The right to draw, on the R main thread: tidyABM's own generator when a
/// [`FastScope`] is active, else R's (its state loaded). The raw-pointer marker
/// makes it `!Send` and `!Sync`.
pub struct RRng {
    fast: Option<Xoshiro>,
    r_loaded: bool,
    _main_thread_only: PhantomData<*const ()>,
}

/// Run `body` with a generator; R's `.Random.seed` is loaded when R's generator is
/// used and written back whatever way `body` ends (its panic is re-raised after
/// `PutRNGstate()`).
pub fn with_rng<T>(body: impl FnOnce(&mut RRng) -> savvy::Result<T>) -> savvy::Result<T> {
    let mut rng = RRng {
        fast: FAST.with(Cell::take),
        r_loaded: false,
        _main_thread_only: PhantomData,
    };
    if rng.fast.is_none() {
        rng.load_r()?;
    }
    let out = catch_unwind(AssertUnwindSafe(|| body(&mut rng)));
    if rng.fast.is_some() {
        FAST.with(|f| f.set(rng.fast));
    }
    if rng.r_loaded {
        // SAFETY: R main thread; runs whether `body` returned or panicked.
        unsafe { rapi::protect(|| rapi::PutRNGstate()) }?;
    }
    out.unwrap_or_else(|panic| resume_unwind(panic))
}

/// [`with_rng`] on R's own generator, inside a fast run too: what a model's R function
/// draws there.
pub fn with_r_rng<T>(body: impl FnOnce(&mut RRng) -> savvy::Result<T>) -> savvy::Result<T> {
    let _fast = FastScope(FAST.with(Cell::take));
    with_rng(body)
}

pub type Rmath2 = unsafe extern "C" fn(f64, f64) -> f64;
type Rmath1 = unsafe extern "C" fn(f64) -> f64;

/// One kind of draw: R's `unif_rand`, `norm_rand`, `exp_rand`, `R_unif_index(dn)`,
/// or an Rmath variate function (`Rf_runif`, `Rf_rnorm`, ..., `Rf_rexp`, `Rf_rpois`)
/// with its parameters.
#[derive(Clone, Copy)]
pub enum Draw {
    Unif,
    Norm,
    Exp,
    Index(f64),
    Rmath2(Rmath2, f64, f64),
    Rmath1(Rmath1, f64),
}

impl RRng {
    fn load_r(&mut self) -> savvy::Result<()> {
        if !self.r_loaded {
            // SAFETY: R main thread, as every entry point; no panic inside.
            unsafe { rapi::protect(|| rapi::GetRNGstate()) }?;
            self.r_loaded = true;
        }
        Ok(())
    }

    /// Fill `out` with draws of one kind, in order.
    pub fn fill(&mut self, out: &mut [f64], d: Draw) -> savvy::Result<()> {
        if let Some(g) = self.fast.as_mut() {
            if fast_fill(g, out, d) {
                return Ok(());
            }
        }
        self.load_r()?;
        let (p, n) = (out.as_mut_ptr(), out.len());
        // SAFETY: main thread, RNG state loaded (the token exists); the loop cannot
        // panic; `i < n` stays inside `out`, which is borrowed mutably for this call.
        unsafe {
            rapi::protect(move || {
                for i in 0..n {
                    *p.add(i) = match d {
                        Draw::Unif => rapi::unif_rand(),
                        Draw::Norm => rapi::norm_rand(),
                        Draw::Exp => rapi::exp_rand(),
                        Draw::Index(dn) => rapi::R_unif_index(dn),
                        Draw::Rmath2(f, a, b) => f(a, b),
                        Draw::Rmath1(f, a) => f(a),
                    }
                }
            })
        }
    }
}

impl RRng {
    /// Whether this scope draws from tidyABM's own fast generator (`tidyABM.rng = "fast"`).
    #[inline]
    pub fn is_fast(&self) -> bool {
        self.fast.is_some()
    }

    /// Uniform draws in `(0, 1)` one after the other from the fast generator (the same
    /// draws however they are split over calls); caller must check `is_fast()`.
    pub fn fill_unif_seq(&mut self, out: &mut [f64]) {
        self.fast
            .as_mut()
            .expect("fast generator active")
            .fill_unif(out);
    }

    /// Fill `out` with uniform draws in `(0, 1)` from the fast generator; caller must check `is_fast()`.
    #[inline]
    pub fn fill_unif_fast(&mut self, out: &mut [f64]) {
        let g = self.fast.as_mut().expect("fast generator active");
        let ok = fast_fill(g, out, Draw::Unif);
        debug_assert!(ok);
    }

    /// Fill `out` with random bits from the fast generator; `false` (nothing drawn)
    /// when the run uses R's generator.
    pub fn fill_bits(&mut self, out: &mut [u64]) -> bool {
        let Some(g) = self.fast.as_mut() else {
            return false;
        };
        if out.len() >= 16 {
            g.lanes().fill_u64(out);
        } else {
            out.iter_mut().for_each(|o| *o = g.next_u64());
        }
        true
    }

    /// Fill `out` with uniform `u32` indices in `0..n` from the fast generator; `false`
    /// (nothing drawn) when the run uses R's generator.
    pub fn fill_index_u32(&mut self, out: &mut [u32], n: u32) -> bool {
        let Some(g) = self.fast.as_mut() else {
            return false;
        };
        if n <= 1 {
            out.fill(0);
        } else if out.len() >= tidyabm_core::xoshiro::LANES_MIN {
            g.lanes().fill_index_u32(out, n);
        } else {
            let n64 = u64::from(n);
            let floor = n.wrapping_neg() % n;
            for o in out.iter_mut() {
                let mut m = u64::from(g.next_u64() as u32) * n64;
                if (m as u32) < n && (m as u32) < floor {
                    while (m as u32) < floor {
                        m = u64::from(g.next_u64() as u32) * n64;
                    }
                }
                *o = (m >> 32) as u32;
            }
        }
        true
    }

    /// `sample(x)` in place, the draws of `RDraws::unif_index` (the loop runs on the
    /// fast generator directly when there is one).
    pub fn shuffle_i32(&mut self, x: &mut [i32]) {
        match self.fast.as_mut() {
            Some(g) => tidyabm_core::xoshiro::shuffle(g, x),
            None => tidyabm_core::sample::shuffle_in_place(self, x),
        }
    }

    /// Fill `out` with `f(a[i], b[i])`, the parameters recycled (each non-empty when
    /// `out` is), as R's two-parameter variate functions recycle them.
    pub fn fill_vec(
        &mut self,
        out: &mut [f64],
        f: Rmath2,
        a: &[f64],
        b: &[f64],
    ) -> savvy::Result<()> {
        let is = |h: Rmath2| f as usize == h as usize;
        if let Some(g) = self
            .fast
            .as_mut()
            .filter(|_| is(rapi::Rf_rnorm) || is(rapi::Rf_runif))
        {
            // (callers have checked the parameters)
            let norm = is(rapi::Rf_rnorm);
            for (i, o) in out.iter_mut().enumerate() {
                let (a, b) = (a[i % a.len()], b[i % b.len()]);
                *o = if norm {
                    a + b * g.norm()
                } else {
                    a + (b - a) * g.unif()
                };
            }
            return Ok(());
        }
        self.load_r()?;
        let (p, n) = (out.as_mut_ptr(), out.len());
        let (pa, la, pb, lb) = (a.as_ptr(), a.len(), b.as_ptr(), b.len());
        // SAFETY: as `fill`; `i % la` / `i % lb` stay inside `a` / `b`, both borrowed
        // for this call and non-empty whenever the loop runs.
        unsafe {
            rapi::protect(move || {
                for i in 0..n {
                    *p.add(i) = f(*pa.add(i % la), *pb.add(i % lb));
                }
            })
        }
    }
}

/// For the sampling algorithms: `unif_rand` and `R_unif_index` raise no R condition
/// under the verified `RNGkind()`s (no user-supplied generator), so they are called
/// directly. Without a fast generator R's state is loaded from the start.
impl RDraws for RRng {
    fn unif(&mut self) -> f64 {
        match self.fast.as_mut() {
            Some(g) => g.unif(),
            // SAFETY: main thread, R's RNG state loaded (`fast` is `None`).
            None => unsafe { rapi::unif_rand() },
        }
    }

    fn unif_index(&mut self, dn: f64) -> f64 {
        match self.fast.as_mut() {
            Some(g) => g.index(dn as u64) as f64,
            // SAFETY: as for `unif`; callers pass dn >= 1.
            None => unsafe { rapi::R_unif_index(dn) },
        }
    }

    fn revsort(&mut self, a: &mut [f64], ib: &mut [i32]) {
        assert_eq!(a.len(), ib.len());
        let n = std::os::raw::c_int::try_from(a.len()).expect("revsort length fits c_int");
        // SAFETY: pure C sort over live slices of length `n` (never allocates or raises).
        unsafe { rapi::Rf_revsort(a.as_mut_ptr(), ib.as_mut_ptr(), n) };
    }

    fn sum_f64(&self, x: &[f64]) -> f64 {
        crate::reduce::sum(x, false)
    }
}
