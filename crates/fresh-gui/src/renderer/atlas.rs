//! Where each rasterized glyph is kept in the glyph texture, with no GPU.
//!
//! Every tile is one row tall and a whole number of cells wide (its slot's
//! columns), so the texture is a grid of cell-sized units and a tile is a
//! run of free units in one row of them. When none is free, the tiles least
//! recently drawn go, a quarter of them at a time, but never one the frame
//! being built draws.

use std::collections::HashMap;
use std::hash::Hash;

/// A tile's place in the texture, in pixels.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct AtlasRect {
    pub x: u32,
    pub y: u32,
    pub width: u32,
    pub height: u32,
}

/// What [`Atlas::get`] found.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Lookup {
    /// Already there: draw from it.
    Hit(AtlasRect),
    /// Given a place: rasterize into it first.
    Miss(AtlasRect),
}

#[derive(Debug, Clone, Copy)]
struct Entry {
    col: u32,
    row: u32,
    units: u32,
    last_used: u64,
}

pub(crate) struct Atlas<K> {
    unit_width: u32,
    unit_height: u32,
    cols: u32,
    rows: u32,
    used: Vec<bool>,
    entries: HashMap<K, Entry>,
}

impl<K: Hash + Eq + Clone> Atlas<K> {
    /// An atlas over a `width` × `height` pixel texture, in units of
    /// `unit_width` × `unit_height` (the cell).
    pub fn new(width: u32, height: u32, unit_width: u32, unit_height: u32) -> Self {
        let (unit_width, unit_height) = (unit_width.max(1), unit_height.max(1));
        let cols = (width / unit_width).max(1);
        let rows = (height / unit_height).max(1);
        Self {
            unit_width,
            unit_height,
            cols,
            rows,
            used: vec![false; (cols * rows) as usize],
            entries: HashMap::new(),
        }
    }

    /// How many tiles it holds.
    #[cfg(test)]
    pub fn len(&self) -> usize {
        self.entries.len()
    }

    /// The tile for `key`, `units` cells wide, drawn in frame `frame`: where
    /// it is, or a place for it. `None` when there is no room even with
    /// every tile older than this frame gone, or it is wider than the
    /// texture.
    pub fn get(&mut self, key: &K, units: u32, frame: u64) -> Option<Lookup> {
        if let Some(entry) = self.entries.get_mut(key) {
            entry.last_used = frame;
            let entry = *entry;
            return Some(Lookup::Hit(self.rect(&entry)));
        }
        let units = units.max(1);
        if units > self.cols {
            return None;
        }
        let (col, row) = loop {
            if let Some(found) = self.find_free(units) {
                break found;
            }
            if !self.evict_oldest(frame) {
                return None;
            }
        };
        self.mark(col, row, units, true);
        let entry = Entry {
            col,
            row,
            units,
            last_used: frame,
        };
        self.entries.insert(key.clone(), entry);
        Some(Lookup::Miss(self.rect(&entry)))
    }

    /// Forget `key`'s tile (a glyph that turned out blank).
    pub fn remove(&mut self, key: &K) {
        if let Some(entry) = self.entries.remove(key) {
            self.mark(entry.col, entry.row, entry.units, false);
        }
    }

    /// Forget every tile.
    #[cfg(test)]
    pub fn clear(&mut self) {
        self.entries.clear();
        self.used.fill(false);
    }

    fn rect(&self, entry: &Entry) -> AtlasRect {
        AtlasRect {
            x: entry.col * self.unit_width,
            y: entry.row * self.unit_height,
            width: entry.units * self.unit_width,
            height: self.unit_height,
        }
    }

    /// The first run of `units` free units, row by row.
    fn find_free(&self, units: u32) -> Option<(u32, u32)> {
        for row in 0..self.rows {
            let line = &self.used[(row * self.cols) as usize..((row + 1) * self.cols) as usize];
            let mut run = 0;
            for (col, &used) in line.iter().enumerate() {
                run = if used { 0 } else { run + 1 };
                if run == units {
                    return Some((col as u32 + 1 - units, row));
                }
            }
        }
        None
    }

    fn mark(&mut self, col: u32, row: u32, units: u32, used: bool) {
        let start = (row * self.cols + col) as usize;
        self.used[start..start + units as usize].fill(used);
    }

    /// Let the least recently drawn quarter of the tiles not drawn in
    /// `frame` go; `false` when there is none.
    fn evict_oldest(&mut self, frame: u64) -> bool {
        let mut old: Vec<(u64, K)> = self
            .entries
            .iter()
            .filter(|(_, e)| e.last_used < frame)
            .map(|(k, e)| (e.last_used, k.clone()))
            .collect();
        if old.is_empty() {
            return false;
        }
        let count = old.len().div_ceil(4);
        old.select_nth_unstable_by_key(count - 1, |(used, _)| *used);
        for (_, key) in old.into_iter().take(count) {
            self.remove(&key);
        }
        true
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn rect(x: u32, y: u32, width: u32) -> AtlasRect {
        AtlasRect {
            x,
            y,
            width,
            height: 24,
        }
    }

    #[test]
    fn packs_row_by_row_and_reuses() {
        // 4 × 2 units of 10 × 24.
        let mut atlas = Atlas::new(45, 50, 10, 24);
        assert_eq!(atlas.get(&1, 1, 0), Some(Lookup::Miss(rect(0, 0, 10))));
        assert_eq!(atlas.get(&2, 2, 0), Some(Lookup::Miss(rect(10, 0, 20))));
        // Does not fit in what is left of row 0.
        assert_eq!(atlas.get(&3, 2, 0), Some(Lookup::Miss(rect(0, 24, 20))));
        assert_eq!(atlas.get(&4, 1, 0), Some(Lookup::Miss(rect(30, 0, 10))));
        assert_eq!(atlas.get(&2, 2, 1), Some(Lookup::Hit(rect(10, 0, 20))));
        assert_eq!(atlas.len(), 4);
    }

    #[test]
    fn too_wide_is_refused() {
        let mut atlas = Atlas::<u32>::new(40, 24, 10, 24);
        assert_eq!(atlas.get(&1, 5, 0), None);
    }

    #[test]
    fn evicts_least_recently_used_but_not_this_frame() {
        let mut atlas = Atlas::new(40, 24, 10, 24);
        for key in 0u16..4 {
            atlas.get(&key, 1, u64::from(key));
        }
        // Key 0 is the oldest: it goes, and its place is reused.
        assert_eq!(atlas.get(&9, 1, 10), Some(Lookup::Miss(rect(0, 0, 10))));
        assert_eq!(atlas.get(&0, 1, 10), Some(Lookup::Miss(rect(10, 0, 10))));
        // Everything is now drawn in frame 10 or later: nothing can go.
        atlas.get(&2, 1, 10);
        atlas.get(&3, 1, 10);
        assert_eq!(atlas.get(&7, 1, 10), None);
        // The next frame can.
        assert!(matches!(atlas.get(&7, 1, 11), Some(Lookup::Miss(_))));
    }

    #[test]
    fn wide_tiles_wait_for_room_side_by_side() {
        let mut atlas = Atlas::new(30, 24, 10, 24);
        atlas.get(&0, 1, 0);
        atlas.get(&1, 1, 1);
        atlas.get(&2, 1, 2);
        // Two side by side: the oldest quarter (one) goes at a time.
        let got = atlas.get(&9, 2, 5);
        assert_eq!(got, Some(Lookup::Miss(rect(0, 0, 20))));
        assert_eq!(atlas.len(), 2);
    }

    #[test]
    fn clear_forgets() {
        let mut atlas = Atlas::new(30, 24, 10, 24);
        atlas.get(&0, 3, 0);
        atlas.clear();
        assert_eq!(atlas.get(&1, 3, 0), Some(Lookup::Miss(rect(0, 0, 30))));
        atlas.remove(&1);
        assert_eq!(atlas.len(), 0);
        assert_eq!(atlas.get(&2, 3, 0), Some(Lookup::Miss(rect(0, 0, 30))));
    }
}
