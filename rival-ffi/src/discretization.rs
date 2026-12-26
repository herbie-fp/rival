use num_enum::TryFromPrimitive;
use rival::Discretization;
use rug::{Float, float::Round};

#[repr(u32)]
#[derive(Debug, Clone, Copy, PartialEq, Eq, TryFromPrimitive)]
pub enum RivalFormat {
    Bool = 0,
    F32 = 1,
    F64 = 2,
    Bf70 = 3,
}

#[repr(u32)]
#[derive(Debug, Clone, Copy, PartialEq, Eq, TryFromPrimitive)]
pub enum RivalRounding {
    Nearest = 0,
    Up = 1,
    Down = 2,
    TowardZero = 3,
    AwayZero = 4,
}

#[repr(C)]
#[derive(Debug, Clone, Copy)]
pub struct RivalDiscretizationCode {
    pub format: u32,
    pub rounding: u32,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct RivalDiscType {
    format: RivalFormat,
    rounding: RivalRounding,
}

impl TryFrom<RivalDiscretizationCode> for RivalDiscType {
    type Error = crate::RivalError;

    fn try_from(code: RivalDiscretizationCode) -> Result<Self, Self::Error> {
        let format = RivalFormat::try_from(code.format)?;
        let rounding = RivalRounding::try_from(code.rounding)?;
        if format == RivalFormat::Bool && rounding != RivalRounding::Nearest {
            return Err(crate::RivalError::Misuse);
        }
        Ok(Self { format, rounding })
    }
}

impl RivalDiscType {
    fn precision(self) -> u32 {
        self.format.precision()
    }

    fn round(self) -> Round {
        self.rounding.round()
    }
}

impl RivalFormat {
    fn precision(self) -> u32 {
        match self {
            Self::Bool => 2,
            Self::F32 => f32::MANTISSA_DIGITS,
            Self::F64 => f64::MANTISSA_DIGITS,
            Self::Bf70 => 70,
        }
    }
}

impl RivalRounding {
    fn round(self) -> Round {
        match self {
            Self::Nearest => Round::Nearest,
            Self::Up => Round::Up,
            Self::Down => Round::Down,
            Self::TowardZero => Round::Zero,
            Self::AwayZero => Round::AwayZero,
        }
    }
}

#[derive(Clone)]
pub struct RivalDiscretization {
    precision: u32,
    types: Vec<RivalDiscType>,
}

impl RivalDiscretization {
    pub(crate) fn new(types: Vec<RivalDiscType>, precision: Option<u32>) -> Self {
        let precision = precision.unwrap_or_else(|| {
            types.iter().map(|t| t.precision()).max().expect("machine requires an output")
        });
        Self { precision, types }
    }

    pub(crate) fn convert(&self, idx: usize, v: &Float) -> Float {
        let ty = self.types[idx];
        match ty.format {
            RivalFormat::F64 => Float::with_val(ty.precision(), v.to_f64_round(ty.round())),
            RivalFormat::F32 => Float::with_val(ty.precision(), v.to_f32_round(ty.round())),
            RivalFormat::Bool => v.clone(),
            RivalFormat::Bf70 => Float::with_val_round(ty.precision(), v, ty.round()).0,
        }
    }
}

impl Discretization for RivalDiscretization {
    fn target(&self) -> u32 {
        self.precision
    }
    fn convert(&self, idx: usize, v: &Float) -> Float {
        self.convert(idx, v)
    }
    fn distance(&self, idx: usize, lo: &Float, hi: &Float) -> usize {
        match self.types[idx].format {
            RivalFormat::Bool => {
                if lo == hi {
                    0
                } else {
                    2
                }
            }
            RivalFormat::Bf70 => {
                if lo == hi {
                    0
                } else {
                    let mut next = lo.clone();
                    next.next_up();
                    if &next == hi { 1 } else { 2 }
                }
            }
            RivalFormat::F32 => ordinal_distance_f32(lo.to_f32(), hi.to_f32()),
            RivalFormat::F64 => ordinal_distance_f64(lo.to_f64(), hi.to_f64()),
        }
    }
}

fn ordinal_distance_f32(x: f32, y: f32) -> usize {
    if x == y {
        return 0;
    }
    let to_ordinal = |v: f32| -> i32 {
        if v == 0.0 {
            return 0;
        }
        let bits = v.to_bits() as i32;
        if bits < 0 { !bits } else { bits }
    };
    to_ordinal(y).wrapping_sub(to_ordinal(x)).unsigned_abs() as usize
}

fn ordinal_distance_f64(x: f64, y: f64) -> usize {
    if x == y {
        return 0;
    }
    let to_ordinal = |v: f64| -> i64 {
        if v == 0.0 {
            return 0;
        }
        let bits = v.to_bits() as i64;
        if bits < 0 { !bits } else { bits }
    };
    to_ordinal(y).wrapping_sub(to_ordinal(x)).unsigned_abs().min(2) as usize
}
