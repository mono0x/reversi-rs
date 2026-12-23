use crate::bitboard::BitBoard;
use rand::seq::SliceRandom;
use std::time::{Duration, Instant};

#[rustfmt::skip]
const WEIGHT: [i32; 64] = [
    120, -20,  20,   5,   5,  20, -20, 120,
    -20, -40,  -5,  -5,  -5,  -5, -40, -20,
     20,  -5,  15,   3,   3,  15,  -5,  20,
      5,  -5,   3,   3,   3,   3,  -5,   5,
      5,  -5,   3,   3,   3,   3,  -5,   5,
     20,  -5,  15,   3,   3,  15,  -5,  20,
    -20, -40,  -5,  -5,  -5,  -5, -40, -20,
    120, -20,  20,   5,   5,  20, -20, 120,
];

const STABLE_WEIGHT: i32 = 120;

// Horizontal patterns first, then the vertical ones.
const STABLE_PATTERNS: [u64; 8] = [
    //   abcdefgh
    // 1 11100000 => e0
    // 2 00000000 => 00
    // 3 00000000 => 00
    // 4 00000000 => 00
    // 5 00000000 => 00
    // 6 00000000 => 00
    // 7 00000000 => 00
    // 8 00000000 => 00
    0xe000_0000_0000_0000,
    //   abcdefgh
    // 1 00000111 => 07
    // 2 00000000 => 00
    // 3 00000000 => 00
    // 4 00000000 => 00
    // 5 00000000 => 00
    // 6 00000000 => 00
    // 7 00000000 => 00
    // 8 00000000 => 00
    0x0700_0000_0000_0000,
    //   abcdefgh
    // 1 00000000 => 00
    // 2 00000000 => 00
    // 3 00000000 => 00
    // 4 00000000 => 00
    // 5 00000000 => 00
    // 6 00000000 => 00
    // 7 00000000 => 00
    // 8 11100000 => e0
    0x0000_0000_0000_e000,
    //   abcdefgh
    // 1 00000000 => 00
    // 2 00000000 => 00
    // 3 00000000 => 00
    // 4 00000000 => 00
    // 5 00000000 => 00
    // 6 00000000 => 00
    // 7 00000000 => 00
    // 8 00000111 => 07
    0x0000_0000_0000_0007,
    //   abcdefgh
    // 1 10000000 => 80
    // 2 10000000 => 80
    // 3 10000000 => 80
    // 4 00000000 => 00
    // 5 00000000 => 00
    // 6 00000000 => 00
    // 7 00000000 => 00
    // 8 00000000 => 00
    0x8080_8000_0000_0000,
    //   abcdefgh
    // 1 00000001 => 01
    // 2 00000001 => 01
    // 3 00000001 => 01
    // 4 00000000 => 00
    // 5 00000000 => 00
    // 6 00000000 => 00
    // 7 00000000 => 00
    // 8 00000000 => 00
    0x0101_0100_0000_0000,
    //   abcdefgh
    // 1 00000000 => 00
    // 2 00000000 => 00
    // 3 00000000 => 00
    // 4 00000000 => 00
    // 5 00000000 => 00
    // 6 10000000 => 80
    // 7 10000000 => 80
    // 8 10000000 => 80
    0x0000_0000_0080_8080,
    //   abcdefgh
    // 1 00000000 => 00
    // 2 00000000 => 00
    // 3 00000000 => 00
    // 4 00000000 => 00
    // 5 00000000 => 00
    // 6 00000001 => 01
    // 7 00000001 => 01
    // 8 00000001 => 01
    0x0000_0000_0001_0101,
];

// Score of each row pattern, including the stable patterns that fit in the row.
static ROW_SCORES: [[i32; 256]; 8] = {
    let mut scores = [[0; 256]; 8];
    let mut row = 0;
    while row < 8 {
        let shift = 56 - 8 * row;
        let mut discs = 0;
        while discs < 256 {
            let mut score = 0;
            let mut column = 0;
            while column < 8 {
                if discs & (0x80 >> column) != 0 {
                    score += WEIGHT[row * 8 + column];
                }
                column += 1;
            }
            let mut index = 0;
            while index < STABLE_PATTERNS.len() {
                let pattern = STABLE_PATTERNS[index];
                let in_row = pattern & (0xff << shift) == pattern;
                if in_row && ((discs as u64) << shift) & pattern == pattern {
                    score += STABLE_WEIGHT;
                }
                index += 1;
            }
            scores[row][discs] = score;
            discs += 1;
        }
        row += 1;
    }
    scores
};

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum SearchMode {
    Midgame,
    Wdl,
    Exact,
}

pub(crate) struct AIPlayer {}

const MOVE_TIME: Duration = Duration::from_secs(3);
const ENDGAME_FALLBACK_DEPTH: u32 = 9;

#[derive(Default)]
pub(crate) struct SearchReport {
    pub(crate) pos: u64,
    #[allow(dead_code)]
    pub(crate) completed_depth: Option<u32>,
    #[allow(dead_code)]
    pub(crate) nodes: u64,
}

impl AIPlayer {
    pub(crate) fn search(&self, board: &BitBoard) -> SearchReport {
        self.search_until(board, Instant::now() + MOVE_TIME)
    }

    fn search_until(&self, board: &BitBoard, deadline: Instant) -> SearchReport {
        let mut moves = board.legal_moves_vec();
        if moves.len() < 2 {
            return SearchReport {
                pos: moves.first().copied().unwrap_or(0),
                ..SearchReport::default()
            };
        }
        moves.shuffle(&mut rand::thread_rng());

        let empties = (board.bits.0 | board.bits.1).count_zeros();
        let mode = match empties {
            0..=16 => SearchMode::Exact,
            17..=18 => SearchMode::Wdl,
            _ => SearchMode::Midgame,
        };
        let max_depth = if mode == SearchMode::Midgame {
            2 * empties
        } else {
            (2 * empties).min(ENDGAME_FALLBACK_DEPTH)
        };
        let mut search = Search::new(mode.table_bits(empties, TABLE_MAX_BITS), Some(deadline));
        search.iterative_deepening(board, &mut moves, max_depth, mode)
    }

    // Depth counts plies after the root move, matching the game player's search.
    // Wdl and Exact always search to the end of the game and ignore it.
    #[allow(dead_code)]
    pub(crate) fn search_with_depth(
        &self,
        board: &BitBoard,
        depth: u32,
        mode: SearchMode,
    ) -> (u64, i32) {
        let mut moves = board.legal_moves_vec();
        moves.shuffle(&mut rand::thread_rng());
        let empties = (board.bits.0 | board.bits.1).count_zeros();
        Search::new(mode.table_bits(empties, depth.saturating_add(3)), None)
            .root(board, &moves, depth, mode)
            .expect("search without a deadline cannot time out")
    }
}

impl SearchMode {
    fn table_bits(self, empties: u32, midgame_bits: u32) -> u32 {
        // Larger tables cost more to initialize than they save on easy positions.
        match self {
            Self::Midgame => midgame_bits,
            _ => empties.saturating_sub(4),
        }
    }
}

#[derive(Debug)]
struct TimedOut;

type SearchResult<T> = Result<T, TimedOut>;

const TIME_CHECK_INTERVAL: u64 = 1024;

struct Search {
    table: Table,
    deadline: Option<Instant>,
    nodes: u64,
    #[cfg(test)]
    node_limit: u64,
}

impl Search {
    fn new(table_bits: u32, deadline: Option<Instant>) -> Self {
        Self {
            table: Table::new(table_bits),
            deadline,
            nodes: 0,
            #[cfg(test)]
            node_limit: u64::MAX,
        }
    }

    fn check_deadline(&self) -> SearchResult<()> {
        if self
            .deadline
            .is_some_and(|deadline| Instant::now() >= deadline)
        {
            return Err(TimedOut);
        }
        Ok(())
    }

    #[inline]
    fn visit(&mut self) -> SearchResult<()> {
        #[cfg(test)]
        if self.nodes == self.node_limit {
            return Err(TimedOut);
        }
        self.nodes += 1;
        if self.nodes.is_multiple_of(TIME_CHECK_INTERVAL) {
            self.check_deadline()?;
        }
        Ok(())
    }

    fn iterative_deepening(
        &mut self,
        board: &BitBoard,
        moves: &mut [u64],
        max_depth: u32,
        mode: SearchMode,
    ) -> SearchReport {
        let mut completed_depth = None;
        for depth in 0..=max_depth {
            let Ok((best, _)) = self.root(board, moves, depth, SearchMode::Midgame) else {
                break;
            };
            let index = moves.iter().position(|&pos| pos == best).unwrap();
            moves.swap(0, index);
            completed_depth = Some(depth);
        }
        let mut pos = moves[0];
        if completed_depth == Some(max_depth) && mode != SearchMode::Midgame {
            if let Ok((best, _)) = self.root(board, moves, 0, mode) {
                pos = best;
            }
        }
        SearchReport {
            pos,
            completed_depth,
            nodes: self.nodes,
        }
    }

    fn root(
        &mut self,
        board: &BitBoard,
        moves: &[u64],
        depth: u32,
        mode: SearchMode,
    ) -> SearchResult<(u64, i32)> {
        self.check_deadline()?;
        // A narrow window proves the outcome without resolving the final margin.
        let (mut alpha, beta) = if mode == SearchMode::Wdl {
            (-1, 1)
        } else {
            (-i32::MAX, i32::MAX)
        };
        let outcome = |score: i32| {
            if mode == SearchMode::Wdl {
                score.signum()
            } else {
                score
            }
        };
        let mut search = |board: &BitBoard, depth, alpha, beta| {
            if mode == SearchMode::Midgame {
                negamax(self, board, false, depth, alpha, beta)
            } else {
                solve(self, board, false, alpha, beta)
            }
        };
        let (best_pos, best) = if let Some(&first) = moves.first() {
            let mut best = -i32::MAX;
            let mut best_pos = first;
            for (index, &pos) in moves.iter().enumerate() {
                let child = board.do_move(pos);
                let score = principal_variation(index == 0, alpha, beta, |alpha, beta| {
                    search(&child, depth, alpha, beta)
                })?;
                if score > best {
                    best = score;
                    best_pos = pos;
                }
                alpha = alpha.max(score);
                if alpha >= beta {
                    break;
                }
            }
            (best_pos, best)
        } else {
            (0, search(board, depth.saturating_add(1), alpha, beta)?)
        };
        self.check_deadline()?;
        Ok((best_pos, outcome(best)))
    }
}

const TABLE_MAX_BITS: u32 = 18;
const ENDGAME_DEPTH: u32 = 0;
// Smaller subtrees are cheaper to search again than to look up.
const TABLE_MIN_DEPTH: u32 = 3;
const TABLE_MIN_EMPTIES: u32 = 8;
// Below this, sorting by mobility costs more than the nodes it saves.
const SORT_MIN_EMPTIES: u32 = 7;

const CORNERS: u64 = 0x8100_0000_0000_0081;

const QUADRANTS: [u64; 4] = [
    0xf0f0_f0f0_0000_0000,
    0x0f0f_0f0f_0000_0000,
    0x0000_0000_f0f0_f0f0,
    0x0000_0000_0f0f_0f0f,
];

#[derive(Clone, Copy)]
struct Entry {
    board: BitBoard,
    best: u64,
    depth: u32,
    lower: i32,
    upper: i32,
}

// Transposition table that lives for one search and always replaces on collision.
struct Table {
    entries: Vec<Entry>,
    shift: u32,
}

impl Table {
    fn new(bits: u32) -> Self {
        let bits = bits.clamp(1, TABLE_MAX_BITS);
        let empty = Entry {
            board: BitBoard { bits: (0, 0) },
            best: 0,
            depth: 0,
            lower: -i32::MAX,
            upper: i32::MAX,
        };
        Self {
            entries: vec![empty; 1 << bits],
            shift: 64 - bits,
        }
    }

    fn index(&self, board: &BitBoard) -> usize {
        let hash = (board.bits.0.wrapping_mul(0x9e37_79b9_7f4a_7c15)
            ^ board.bits.1.rotate_left(32))
        .wrapping_mul(0xd6e8_feb8_6659_fd93);
        (hash >> self.shift) as usize
    }

    fn get(&self, board: &BitBoard) -> Option<Entry> {
        let entry = self.entries[self.index(board)];
        (entry.board == *board).then_some(entry)
    }

    // The scores are fail-soft, so a score outside the window is still a bound.
    fn put(&mut self, board: &BitBoard, depth: u32, best: u64, score: i32, alpha: i32, beta: i32) {
        let index = self.index(board);
        self.entries[index] = Entry {
            board: *board,
            best,
            depth,
            lower: if score > alpha { score } else { -i32::MAX },
            upper: if score < beta { score } else { i32::MAX },
        };
    }
}

// Search the first move with the full window and only prove that the others are no better.
#[inline]
fn principal_variation(
    first: bool,
    alpha: i32,
    beta: i32,
    mut search: impl FnMut(i32, i32) -> SearchResult<i32>,
) -> SearchResult<i32> {
    if !first && beta - 1 > alpha {
        let score = -search(-alpha - 1, -alpha)?;
        if score <= alpha || score >= beta {
            return Ok(score);
        }
    }
    Ok(-search(-beta, -alpha)?)
}

// Visit children in descending priority, returning the best score and its move.
fn search_children(
    children: &mut [(i32, u64, BitBoard)],
    mut alpha: i32,
    beta: i32,
    mut search: impl FnMut(&BitBoard, i32, i32) -> SearchResult<i32>,
) -> SearchResult<(i32, u64)> {
    children.sort_unstable_by_key(|child| std::cmp::Reverse(child.0));
    let mut best = (-i32::MAX, 0);
    for (index, (_, pos, child)) in children.iter().enumerate() {
        let score = principal_variation(index == 0, alpha, beta, |alpha, beta| {
            search(child, alpha, beta)
        })?;
        if score > best.0 {
            best = (score, *pos);
        }
        if score >= beta {
            break;
        }
        alpha = alpha.max(score);
    }
    Ok(best)
}

fn negamax(
    search: &mut Search,
    board: &BitBoard,
    passed: bool,
    depth: u32,
    alpha: i32,
    beta: i32,
) -> SearchResult<i32> {
    search.visit()?;
    if depth == 0 {
        return Ok(evaluate(board));
    }
    let mut moves = board.legal_moves();
    if moves == 0 {
        if passed {
            return Ok(evaluate(board));
        }
        return Ok(-negamax(
            search,
            &board.swapped(),
            true,
            depth - 1,
            -beta,
            -alpha,
        )?);
    }

    if depth == 1 {
        let mut best = -i32::MAX;
        while moves != 0 {
            let score = -evaluate(&board.do_move(take_move(&mut moves)));
            if score >= beta {
                return Ok(score);
            }
            best = best.max(score);
        }
        return Ok(best);
    }

    let mut hint = 0;
    if depth >= TABLE_MIN_DEPTH {
        if let Some(entry) = search.table.get(board) {
            if entry.depth == depth {
                if entry.lower >= beta || entry.lower == entry.upper {
                    return Ok(entry.lower);
                }
                if entry.upper <= alpha {
                    return Ok(entry.upper);
                }
            }
            hint = entry.best;
        }
    }

    let mut children = [(0, 0, *board); 64];
    let mut count = 0;
    while moves != 0 {
        let pos = take_move(&mut moves);
        let child = board.do_move(pos);
        let priority = if pos == hint {
            i32::MAX
        } else {
            -evaluate(&child)
        };
        children[count] = (priority, pos, child);
        count += 1;
    }
    let (score, best) =
        search_children(&mut children[..count], alpha, beta, |child, alpha, beta| {
            negamax(search, child, false, depth - 1, alpha, beta)
        })?;
    if depth >= TABLE_MIN_DEPTH {
        search.table.put(board, depth, best, score, alpha, beta);
    }
    Ok(score)
}

// Search to the end of the game and score the final disc difference.
fn solve(
    search: &mut Search,
    board: &BitBoard,
    passed: bool,
    alpha: i32,
    beta: i32,
) -> SearchResult<i32> {
    let blank = !(board.bits.0 | board.bits.1);
    let empties = blank.count_ones();
    if empties < SORT_MIN_EMPTIES {
        return solve_last(search, board, blank, passed, alpha, beta);
    }
    search.visit()?;
    let mut moves = board.legal_moves();
    if moves == 0 {
        if passed {
            return Ok(disc_difference(board));
        }
        return Ok(-solve(search, &board.swapped(), true, -beta, -alpha)?);
    }

    let mut hint = 0;
    if empties >= TABLE_MIN_EMPTIES {
        if let Some(entry) = search.table.get(board) {
            if entry.depth == ENDGAME_DEPTH {
                if entry.lower >= beta || entry.lower == entry.upper {
                    return Ok(entry.lower);
                }
                if entry.upper <= alpha {
                    return Ok(entry.upper);
                }
            }
            hint = entry.best;
        }
    }

    let mut children = [(0, 0, *board); 64];
    let mut count = 0;
    while moves != 0 {
        let pos = take_move(&mut moves);
        let child = board.do_move(pos);
        let priority = if pos == hint {
            i32::MAX
        } else {
            // Limit the opponent's replies, counting corners twice.
            let replies = child.legal_moves();
            -((replies.count_ones() + (replies & CORNERS).count_ones()) as i32)
        };
        children[count] = (priority, pos, child);
        count += 1;
    }
    let (score, best) =
        search_children(&mut children[..count], alpha, beta, |child, alpha, beta| {
            solve(search, child, false, alpha, beta)
        })?;
    if empties >= TABLE_MIN_EMPTIES {
        search
            .table
            .put(board, ENDGAME_DEPTH, best, score, alpha, beta);
    }
    Ok(score)
}

// With few blanks, trying each one is cheaper than generating the legal moves.
fn solve_last(
    search: &mut Search,
    board: &BitBoard,
    blank: u64,
    passed: bool,
    mut alpha: i32,
    beta: i32,
) -> SearchResult<i32> {
    search.visit()?;
    if blank.is_power_of_two() {
        let flips = board.flips(blank).count_ones() as i32;
        if flips != 0 {
            return Ok(disc_difference(board) + 2 * flips + 1);
        }
        let flips = board.swapped().flips(blank).count_ones() as i32;
        if flips != 0 {
            return Ok(disc_difference(board) - 2 * flips - 1);
        }
        return Ok(disc_difference(board));
    }

    // Playing into a region with an odd number of blanks tends to win its last move.
    let mut odd = 0;
    for quadrant in QUADRANTS {
        if (blank & quadrant).count_ones() % 2 == 1 {
            odd |= quadrant;
        }
    }
    let mut best = -i32::MAX;
    for mut moves in [blank & odd, blank & !odd] {
        while moves != 0 {
            let pos = take_move(&mut moves);
            let flips = board.flips(pos);
            if flips == 0 {
                continue;
            }
            let child = board.apply(pos, flips);
            let score = -solve_last(search, &child, blank ^ pos, false, -beta, -alpha)?;
            if score >= beta {
                return Ok(score);
            }
            best = best.max(score);
            alpha = alpha.max(score);
        }
    }
    if best != -i32::MAX {
        return Ok(best);
    }
    if passed {
        return Ok(disc_difference(board));
    }
    Ok(-solve_last(
        search,
        &board.swapped(),
        blank,
        true,
        -beta,
        -alpha,
    )?)
}

fn disc_difference(board: &BitBoard) -> i32 {
    board.bits.0.count_ones() as i32 - board.bits.1.count_ones() as i32
}

fn evaluate(board: &BitBoard) -> i32 {
    let (black, white) = board.bits;
    if black == 0 {
        return -i32::MAX;
    }
    if white == 0 {
        return i32::MAX;
    }
    let mut score = 0;
    for (row, scores) in ROW_SCORES.iter().enumerate() {
        let shift = 56 - 8 * row;
        score += scores[(black >> shift) as u8 as usize] - scores[(white >> shift) as u8 as usize];
    }
    for pattern in &STABLE_PATTERNS[4..] {
        score += STABLE_WEIGHT
            * ((black & pattern == *pattern) as i32 - (white & pattern == *pattern) as i32);
    }
    score
}

fn take_move(moves: &mut u64) -> u64 {
    let pos = 0x8000_0000_0000_0000 >> moves.leading_zeros();
    *moves ^= pos;
    pos
}

#[cfg(test)]
mod tests {
    #[test]
    fn evaluation_matches_square_weights() {
        use super::{disc_difference, evaluate, STABLE_PATTERNS, STABLE_WEIGHT, WEIGHT};
        use crate::bitboard::BitBoard;
        use rand::{rngs::StdRng, Rng, SeedableRng};

        fn reference(board: BitBoard) -> i32 {
            if board.bits.0 == 0 {
                return -i32::MAX;
            }
            if board.bits.1 == 0 {
                return i32::MAX;
            }
            let mut score = 0;
            for (index, weight) in WEIGHT.iter().enumerate() {
                let pos = 0x8000_0000_0000_0000 >> index;
                if board.bits.0 & pos != 0 {
                    score += weight;
                } else if board.bits.1 & pos != 0 {
                    score -= weight;
                }
            }
            for pattern in STABLE_PATTERNS {
                if board.bits.0 & pattern == pattern {
                    score += STABLE_WEIGHT;
                } else if board.bits.1 & pattern == pattern {
                    score -= STABLE_WEIGHT;
                }
            }
            score
        }
        let mut random = StdRng::seed_from_u64(0);
        for _ in 0..10_000 {
            let current = random.gen::<u64>();
            let board = BitBoard {
                bits: (current, random.gen::<u64>() & !current),
            };
            assert_eq!(evaluate(&board), reference(board));
            assert_eq!(
                disc_difference(&board),
                board.bits.0.count_ones() as i32 - board.bits.1.count_ones() as i32
            );
        }
        for bits in [(0, 0), (0, u64::MAX), (u64::MAX, 0)] {
            let board = BitBoard { bits };
            assert_eq!(evaluate(&board), reference(board));
        }
    }

    #[test]
    fn chooses_a_legal_move_when_every_move_loses() {
        use super::{AIPlayer, SearchMode};
        use crate::bitboard::BitBoard;

        let board = BitBoard {
            bits: (1 << 37, (1 << 39) | (1 << 38) | (1 << 36)),
        };
        assert_eq!(
            AIPlayer {}.search_with_depth(&board, 1, SearchMode::Midgame),
            (1 << 35, -i32::MAX)
        );
    }

    #[test]
    fn chooses_a_legal_move_when_the_budget_has_expired() {
        use super::AIPlayer;
        use crate::bitboard::BitBoard;
        use std::time::Instant;

        let board = BitBoard::new();
        let report = AIPlayer {}.search_until(&board, Instant::now());
        assert!(board.legal_moves_vec().contains(&report.pos));
        assert_eq!(report.completed_depth, None);
        assert_eq!(report.nodes, 0);
    }

    #[test]
    fn timeout_keeps_the_best_move_from_the_last_completed_depth() {
        use super::{Search, SearchMode};
        use crate::bitboard::BitBoard;

        let pos = |x: u32, y: u32| 1u64 << (63 - 8 * y - x);

        let board = BitBoard::new().do_move(pos(3, 2));
        let mut moves = [pos(4, 2), pos(2, 4), pos(2, 2)];
        let mut search = Search::new(7, None);
        // Finish depth zero, then search one reply at depth one.
        search.node_limit = moves.len() as u64 + 1;
        let report = search.iterative_deepening(&board, &mut moves, 2, SearchMode::Midgame);
        assert_eq!(report.nodes, search.node_limit);
        assert_eq!(report.completed_depth, Some(0));
        assert_eq!(report.pos, pos(2, 2));
    }

    #[test]
    fn search_matches_minimax() {
        use super::{disc_difference, evaluate, negamax, AIPlayer, Search, SearchMode};
        use crate::bitboard::BitBoard;
        use rand::{rngs::StdRng, Rng, SeedableRng};

        fn minimax(board: BitBoard, depth: u32, endgame: bool) -> i32 {
            if depth == 0 || board.game_over() {
                return if endgame {
                    disc_difference(&board)
                } else {
                    evaluate(&board)
                };
            }
            let moves = board.legal_moves_vec();
            if moves.is_empty() {
                return -minimax(board.do_pass(), depth - 1, endgame);
            }
            moves
                .into_iter()
                .map(|pos| -minimax(board.do_move(pos), depth - 1, endgame))
                .max()
                .unwrap()
        }

        let player = AIPlayer {};
        let mut random = StdRng::seed_from_u64(42);
        let mut passes = 0;
        let mut outcomes = [false; 3];
        let mut endgame_passes = 0;
        for _ in 0..16 {
            let mut board = BitBoard::new();
            let mut turn = 0;
            loop {
                let moves = board.legal_moves_vec();
                let endgame = (board.bits.0 | board.bits.1).count_zeros() <= 5;
                let depth = if endgame { 12 } else { 2 };
                if turn % 8 == 0 || endgame || moves.is_empty() {
                    let expected = minimax(board, depth + 1, endgame);
                    let mode = if endgame {
                        SearchMode::Exact
                    } else {
                        SearchMode::Midgame
                    };
                    let (pos, score) = player.search_with_depth(&board, depth, mode);
                    if endgame {
                        outcomes[(expected.signum() + 1) as usize] = true;
                        if moves.is_empty() && !board.game_over() {
                            endgame_passes += 1;
                        }
                        let (pos, score) =
                            player.search_with_depth(&board, u32::MAX, SearchMode::Wdl);
                        assert_eq!(score, expected.signum(), "board={board:?}");
                        if moves.is_empty() {
                            assert_eq!(pos, 0);
                        } else {
                            assert!(moves.contains(&pos));
                            assert_eq!(
                                (-minimax(board.do_move(pos), depth, true)).signum(),
                                expected.signum()
                            );
                        }
                    }
                    assert_eq!(score, expected, "board={board:?}, depth={depth}");
                    if moves.is_empty() {
                        assert_eq!(pos, 0);
                    } else {
                        assert!(moves.contains(&pos), "board={board:?}, pos={pos:#x}");
                        assert_eq!(-minimax(board.do_move(pos), depth, endgame), expected);
                    }
                }
                if board.game_over() {
                    break;
                }
                if moves.is_empty() {
                    passes += 1;
                    let exact = minimax(board, 4, false);
                    if exact.abs() < i32::MAX - 2 {
                        for (alpha, beta) in [
                            (exact - 1, exact + 1),
                            (exact - 2, exact - 1),
                            (exact + 1, exact + 2),
                        ] {
                            let result =
                                negamax(&mut Search::new(7, None), &board, false, 4, alpha, beta)
                                    .unwrap();
                            if exact <= alpha {
                                assert!(result <= alpha);
                            } else if exact >= beta {
                                assert!(result >= beta);
                            } else {
                                assert_eq!(result, exact);
                            }
                        }
                    }
                    board = board.do_pass();
                } else {
                    board = board.do_move(moves[random.gen_range(0..moves.len())]);
                }
                turn += 1;
            }
        }
        assert!(passes > 0);
        assert!(endgame_passes > 0);
        assert!(outcomes.into_iter().all(|seen| seen));
    }

    // Deep enough to exercise the transposition table and the sorted endgame search.
    #[test]
    fn deep_search_matches_alpha_beta() {
        use super::{disc_difference, evaluate, AIPlayer, Search, SearchMode};
        use crate::bitboard::BitBoard;
        use rand::{rngs::StdRng, Rng, SeedableRng};

        fn alpha_beta(board: BitBoard, depth: Option<u32>, mut alpha: i32, beta: i32) -> i32 {
            if depth == Some(0) || board.game_over() {
                return if depth.is_some() {
                    evaluate(&board)
                } else {
                    disc_difference(&board)
                };
            }
            let next = depth.map(|depth| depth - 1);
            let moves = board.legal_moves_vec();
            if moves.is_empty() {
                return -alpha_beta(board.do_pass(), next, -beta, -alpha);
            }
            for pos in moves {
                alpha = alpha.max(-alpha_beta(board.do_move(pos), next, -beta, -alpha));
                if alpha >= beta {
                    break;
                }
            }
            alpha
        }

        let player = AIPlayer {};
        let mut random = StdRng::seed_from_u64(1);
        for (blanks, depth) in [(45, Some(5)), (20, Some(5)), (10, None)] {
            for _ in 0..8 {
                let mut board = BitBoard::new();
                while (board.bits.0 | board.bits.1).count_zeros() > blanks && !board.game_over() {
                    let moves = board.legal_moves_vec();
                    board = if moves.is_empty() {
                        board.do_pass()
                    } else {
                        board.do_move(moves[random.gen_range(0..moves.len())])
                    };
                }
                let expected = alpha_beta(board, depth.map(|depth| depth + 1), -i32::MAX, i32::MAX);
                if let Some(depth) = depth {
                    let (_, score) = player.search_with_depth(&board, depth, SearchMode::Midgame);
                    assert_eq!(score, expected, "board={board:?}");
                } else {
                    let moves = board.legal_moves_vec();
                    let mut search = Search::new(8, None);
                    search.root(&board, &moves, 5, SearchMode::Midgame).unwrap();
                    let (pos, score) = search.root(&board, &moves, 0, SearchMode::Exact).unwrap();
                    assert_eq!(score, expected, "board={board:?}");
                    if pos != 0 {
                        let child = board.do_move(pos);
                        assert_eq!(-alpha_beta(child, None, -i32::MAX, i32::MAX), expected);
                    }
                    let (_, outcome) = player.search_with_depth(&board, u32::MAX, SearchMode::Wdl);
                    assert_eq!(outcome, expected.signum(), "board={board:?}");
                }
            }
        }
    }
}
