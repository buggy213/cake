use std::ops::Mul;

// basic helper for doing range arithmetic
#[derive(Clone, Copy, Debug)]
pub enum RangeUInt {
    Finite(u32),
    Infinite,
}

impl Mul for RangeUInt {
    type Output = RangeUInt;

    fn mul(self, rhs: Self) -> Self::Output {
        match (self, rhs) {
            (RangeUInt::Finite(a), RangeUInt::Finite(b)) => RangeUInt::Finite(a * b),
            _ => RangeUInt::Infinite,
        }
    }
}

#[macro_export]
macro_rules! make_type_idx {
    // legacy type_idx
    ($type_idx_name:tt, $type_name:tt) => {
        #[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
        pub(crate) struct $type_idx_name(u32);

        impl $type_idx_name {
            pub(crate) fn from_push(vec: &mut Vec<$type_name>, val: $type_name) -> $type_idx_name {
                let idx = $type_idx_name(vec.len() as u32);
                vec.push(val);
                idx
            }

            pub(crate) fn from_push2(index_vec: &mut cake_util::IndexVec<$type_idx_name, $type_name>, val: $type_name) -> $type_idx_name {
                let idx = $type_idx_name(index_vec.len() as u32);
                index_vec.push(val);
                idx
            }

            pub(crate) fn from_push3<SmallArray: smallvec::Array<Item = $type_name>>(
                small_index_vec: &mut cake_util::SmallIndexVec<$type_idx_name, SmallArray>,
                val: $type_name
            ) -> $type_idx_name {
                let idx = $type_idx_name(small_index_vec.len() as u32);
                small_index_vec.push(val);
                idx
            }

            pub(crate) fn get_inner(&self) -> usize {
                self.0 as usize
            }

            pub(crate) fn enumerate(slice: &[$type_name]) -> impl Iterator<Item = ($type_idx_name, &$type_name)> {
                slice.iter().enumerate().map(|(i, x)| ($type_idx_name(i as u32), x))
            }

            pub(crate) fn enumerate2<T>(slice: &$crate::IndexSlice<$type_idx_name, [T]>) -> impl Iterator<Item = ($type_idx_name, &T)> {
                slice.iter().enumerate().map(|(i, x)| ($type_idx_name(i as u32), x))
            }

            pub(crate) fn iter<T>(slice: &$crate::IndexSlice<$type_idx_name, [T]>) -> impl Iterator<Item = $type_idx_name> {
                (0..slice.len()).map(|i| $type_idx_name(i as u32))
            }

            #[cfg(test)]
            pub(crate) fn new_for_test(id: u32) -> Self {
                Self(id)
            }

            pub(crate) unsafe fn assume_valid(id: u32) -> Self {
                Self(id)
            }
        }

        impl From<$type_idx_name> for usize {
            fn from(value: $type_idx_name) -> Self {
                value.0 as usize
            }
        }

        impl From<usize> for $type_idx_name {
            fn from(value: usize) -> Self {
                $type_idx_name(value as u32)
            }
        }

        impl std::ops::Index<$type_idx_name> for [$type_name] {
            type Output = $type_name;

            fn index(&self, index: $type_idx_name) -> &Self::Output {
                &self[index.0 as usize]
            }
        }

        impl std::ops::IndexMut<$type_idx_name> for [$type_name] {
            fn index_mut(&mut self, index: $type_idx_name) -> &mut Self::Output {
                &mut self[index.0 as usize]
            }
        }

        impl std::ops::Index<$type_idx_name> for Vec<$type_name> {
            type Output = $type_name;

            fn index(&self, index: $type_idx_name) -> &Self::Output {
                self.as_slice().index(index)
            }
        }

        impl std::ops::IndexMut<$type_idx_name> for Vec<$type_name> {
            fn index_mut(&mut self, index: $type_idx_name) -> &mut Self::Output {
                self.as_mut_slice().index_mut(index)
            }
        }

        impl cake_util::Idx for $type_idx_name {}
    };

    // new type_idx
    // TODO: move all type_idx to this
    ($type_idx_name:ident, $repr:ty, NEW) => {
        #[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, PartialOrd, Ord)]
        pub(crate) struct $type_idx_name($repr);

        impl $type_idx_name {
            pub(crate) fn from_push<V>(index_vec: &mut cake_util::IndexVec<$type_idx_name, V>, val: V) -> $type_idx_name {
                let idx = $type_idx_name(index_vec.len() as $repr);
                index_vec.push(val);
                idx
            }

            pub(crate) fn from_push2<V, SmallArray: smallvec::Array<Item = V>>(
                small_index_vec: &mut cake_util::SmallIndexVec<$type_idx_name, SmallArray>,
                val: V
            ) -> $type_idx_name {
                let idx = $type_idx_name(small_index_vec.len() as $repr);
                small_index_vec.push(val);
                idx
            }

            pub(crate) fn get_inner(&self) -> usize {
                self.0 as usize
            }

            pub(crate) fn enumerate<V>(slice: &$crate::IndexSlice<$type_idx_name, [V]>) -> impl Iterator<Item = ($type_idx_name, &V)> {
                slice.iter().enumerate().map(|(i, x)| ($type_idx_name(i as $repr), x))
            }

            pub(crate) fn enumerate_mut<V>(slice: &mut $crate::IndexSlice<$type_idx_name, [V]>) -> impl Iterator<Item = ($type_idx_name, &mut V)> {
                slice.iter_mut().enumerate().map(|(i, x)| ($type_idx_name(i as $repr), x))
            }

            pub(crate) fn iter<V>(slice: &$crate::IndexSlice<$type_idx_name, [V]>) -> impl Iterator<Item = $type_idx_name> {
                (0..slice.len()).map(|i| $type_idx_name(i as $repr))
            }

            #[cfg(test)]
            pub(crate) fn new_for_test(id: u32) -> Self {
                Self(id)
            }

            pub(crate) unsafe fn assume_valid(id: u32) -> Self {
                Self(id)
            }
        }

        // TODO: remove these impls, the whole point is that these are opaque (with clear escape hatches)
        impl From<$type_idx_name> for usize {
            fn from(value: $type_idx_name) -> Self {
                value.0 as usize
            }
        }

        impl From<usize> for $type_idx_name {
            fn from(value: usize) -> Self {
                $type_idx_name(value as u32)
            }
        }

        impl cake_util::Idx for $type_idx_name {}
    }
}

#[macro_export]
macro_rules! add_additional_index {
    ($type_idx_name:tt, $type_name:ty) => {
        impl std::ops::Index<$type_idx_name> for [$type_name] {
            type Output = $type_name;

            fn index(&self, index: $type_idx_name) -> &Self::Output {
                &self[index.get_inner()]
            }
        }

        impl std::ops::IndexMut<$type_idx_name> for [$type_name] {
            fn index_mut(&mut self, index: $type_idx_name) -> &mut Self::Output {
                &mut self[index.get_inner()]
            }
        }

        impl std::ops::Index<$type_idx_name> for Vec<$type_name> {
            type Output = $type_name;

            fn index(&self, index: $type_idx_name) -> &Self::Output {
                self.as_slice().index(index)
            }
        }

        impl std::ops::IndexMut<$type_idx_name> for Vec<$type_name> {
            fn index_mut(&mut self, index: $type_idx_name) -> &mut Self::Output {
                self.as_mut_slice().index_mut(index)
            }
        }
    };

    ($type_idx_name:tt, $type_name:tt, $lifetime:tt) => {
        impl<$lifetime> std::ops::Index<$type_idx_name> for [$type_name<$lifetime>] {
            type Output = $type_name<$lifetime>;

            fn index(&self, index: $type_idx_name) -> &Self::Output {
                &self[index.get_inner()]
            }
        }

        impl<$lifetime> std::ops::IndexMut<$type_idx_name> for [$type_name<$lifetime>] {
            fn index_mut(&mut self, index: $type_idx_name) -> &mut Self::Output {
                &mut self[index.get_inner()]
            }
        }
    };
}

pub mod index_vec;
pub use index_vec::{IndexVec, IndexSlice, Idx, SmallIndexVec};

pub mod set_vec;