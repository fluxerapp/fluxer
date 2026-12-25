// SPDX-License-Identifier: AGPL-3.0-or-later

use super::{MLS_REFERENCE_BYTES, SERVER_BINARY_PAYLOAD_BYTES_MAX};

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum ReferenceSetError {
    Empty,
    Width,
    Duplicate,
    Unsorted,
    TooLarge,
    Overlap,
    NotSubset,
}

#[derive(Clone, Debug, Default, Eq, PartialEq)]
pub struct ReferenceSet(Vec<u8>);

impl ReferenceSet {
    pub fn from_references(references: &[&[u8]]) -> Result<Self, ReferenceSetError> {
        if references.is_empty() {
            return Err(ReferenceSetError::Empty);
        }
        if references
            .iter()
            .any(|reference| reference.len() != MLS_REFERENCE_BYTES)
        {
            return Err(ReferenceSetError::Width);
        }
        let mut sorted = references.to_vec();
        sorted.sort_unstable();
        sorted.dedup();
        if sorted.len() != references.len() {
            return Err(ReferenceSetError::Duplicate);
        }
        Self::from_sorted(sorted.concat())
    }

    pub fn parse(bytes: &[u8]) -> Result<Self, ReferenceSetError> {
        Self::from_sorted(bytes.to_vec())
    }

    pub fn is_valid(bytes: &[u8]) -> bool {
        Self::parse(bytes).is_ok()
    }

    fn from_sorted(bytes: Vec<u8>) -> Result<Self, ReferenceSetError> {
        if bytes.len() > SERVER_BINARY_PAYLOAD_BYTES_MAX {
            return Err(ReferenceSetError::TooLarge);
        }
        let (references, rest) = bytes.as_chunks::<MLS_REFERENCE_BYTES>();
        if !rest.is_empty() {
            return Err(ReferenceSetError::Width);
        }
        if !references.is_sorted_by(|left, right| left < right) {
            return Err(ReferenceSetError::Unsorted);
        }
        Ok(Self(bytes))
    }

    pub fn as_bytes(&self) -> &[u8] {
        &self.0
    }

    pub fn len(&self) -> usize {
        self.0.len() / MLS_REFERENCE_BYTES
    }

    pub fn is_empty(&self) -> bool {
        self.0.is_empty()
    }

    fn chunks(&self) -> &[[u8; MLS_REFERENCE_BYTES]] {
        self.0.as_chunks::<MLS_REFERENCE_BYTES>().0
    }

    pub fn references(&self) -> impl Iterator<Item = &[u8]> {
        self.chunks().iter().map(|reference| &reference[..])
    }

    pub fn contains(&self, reference: &[u8]) -> bool {
        <&[u8; MLS_REFERENCE_BYTES]>::try_from(reference)
            .is_ok_and(|reference| self.chunks().binary_search(reference).is_ok())
    }

    pub fn merge(&self, added: &Self) -> Result<Self, ReferenceSetError> {
        let mut merged: Vec<&[u8]> = self.references().chain(added.references()).collect();
        merged.sort_unstable();
        merged.dedup();
        if merged.len() != self.len() + added.len() {
            return Err(ReferenceSetError::Overlap);
        }
        Self::from_sorted(merged.concat())
    }

    pub fn without(&self, excluded: &Self) -> Result<Self, ReferenceSetError> {
        let remaining: Vec<&[u8]> = self
            .references()
            .filter(|reference| !excluded.contains(reference))
            .collect();
        if remaining.len() + excluded.len() != self.len() {
            return Err(ReferenceSetError::NotSubset);
        }
        Self::from_sorted(remaining.concat())
    }
}
