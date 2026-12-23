use crate::bitboard::BitBoard;
use rand::seq::SliceRandom;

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

impl AIPlayer {
    pub(crate) fn search(&self, board: &BitBoard) -> u64 {
        let (depth, mode) = self.parameters(board);
        self.search_with_depth(board, depth, mode).0
    }

    // Depth counts plies after the root move, matching the game player's search.
    // Wdl and Exact always search to the end of the game and ignore it.
    pub(crate) fn search_with_depth(
        &self,
        board: &BitBoard,
        depth: u32,
        mode: SearchMode,
    ) -> (u64, i32) {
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
        let search = |board: &BitBoard, depth, alpha, beta| {
            if mode == SearchMode::Midgame {
                negamax(board, false, depth, alpha, beta)
            } else {
                solve(board, false, alpha, beta)
            }
        };
        let mut moves = board.legal_moves_vec();
        if moves.is_empty() {
            return (
                0,
                outcome(search(board, depth.saturating_add(1), alpha, beta)),
            );
        }
        moves.shuffle(&mut rand::thread_rng());
        let mut best = -i32::MAX;
        let mut best_pos = moves[0];
        for (index, &pos) in moves.iter().enumerate() {
            let child = board.do_move(pos);
            let score = principal_variation(index == 0, alpha, beta, |alpha, beta| {
                search(&child, depth, alpha, beta)
            });
            if score > best {
                best = score;
                best_pos = pos;
            }
            alpha = alpha.max(score);
            if alpha >= beta {
                break;
            }
        }
        (best_pos, outcome(best))
    }

    fn parameters(&self, board: &BitBoard) -> (u32, SearchMode) {
        match (board.bits.0 | board.bits.1).count_zeros() {
            0..=16 => (u32::MAX, SearchMode::Exact),
            17..=18 => (u32::MAX, SearchMode::Wdl),
            _ => (9, SearchMode::Midgame),
        }
    }
}

// Below this, sorting by mobility costs more than the nodes it saves.
const SORT_MIN_EMPTIES: u32 = 7;

const CORNERS: u64 = 0x8100_0000_0000_0081;

const QUADRANTS: [u64; 4] = [
    0xf0f0_f0f0_0000_0000,
    0x0f0f_0f0f_0000_0000,
    0x0000_0000_f0f0_f0f0,
    0x0000_0000_0f0f_0f0f,
];

// Search the first move with the full window and only prove that the others are no better.
#[inline]
fn principal_variation(
    first: bool,
    alpha: i32,
    beta: i32,
    mut search: impl FnMut(i32, i32) -> i32,
) -> i32 {
    if !first && beta - 1 > alpha {
        let score = -search(-alpha - 1, -alpha);
        if score <= alpha || score >= beta {
            return score;
        }
    }
    -search(-beta, -alpha)
}

// Visit children in descending priority, returning the best score.
fn search_children(
    children: &mut [(i32, BitBoard)],
    mut alpha: i32,
    beta: i32,
    mut search: impl FnMut(&BitBoard, i32, i32) -> i32,
) -> i32 {
    children.sort_unstable_by_key(|child| std::cmp::Reverse(child.0));
    let mut best = -i32::MAX;
    for (index, (_, child)) in children.iter().enumerate() {
        let score = principal_variation(index == 0, alpha, beta, |alpha, beta| {
            search(child, alpha, beta)
        });
        best = best.max(score);
        if score >= beta {
            break;
        }
        alpha = alpha.max(score);
    }
    best
}

fn negamax(board: &BitBoard, passed: bool, depth: u32, alpha: i32, beta: i32) -> i32 {
    if depth == 0 {
        return evaluate(board);
    }
    let mut moves = board.legal_moves();
    if moves == 0 {
        if passed {
            return evaluate(board);
        }
        return -negamax(&board.swapped(), true, depth - 1, -beta, -alpha);
    }

    if depth == 1 {
        let mut best = -i32::MAX;
        while moves != 0 {
            let score = -evaluate(&board.do_move(take_move(&mut moves)));
            if score >= beta {
                return score;
            }
            best = best.max(score);
        }
        return best;
    }

    let mut children = [(0, *board); 64];
    let mut count = 0;
    while moves != 0 {
        let child = board.do_move(take_move(&mut moves));
        let priority = -evaluate(&child);
        children[count] = (priority, child);
        count += 1;
    }

    search_children(&mut children[..count], alpha, beta, |child, alpha, beta| {
        negamax(child, false, depth - 1, alpha, beta)
    })
}

// Search to the end of the game and score the final disc difference.
fn solve(board: &BitBoard, passed: bool, alpha: i32, beta: i32) -> i32 {
    let blank = !(board.bits.0 | board.bits.1);
    let empties = blank.count_ones();
    if empties < SORT_MIN_EMPTIES {
        return solve_last(board, blank, passed, alpha, beta);
    }
    let mut moves = board.legal_moves();
    if moves == 0 {
        if passed {
            return disc_difference(board);
        }
        return -solve(&board.swapped(), true, -beta, -alpha);
    }

    let mut children = [(0, *board); 64];
    let mut count = 0;
    while moves != 0 {
        let child = board.do_move(take_move(&mut moves));
        // Limit the opponent's replies, counting corners twice.
        let replies = child.legal_moves();
        let priority = -((replies.count_ones() + (replies & CORNERS).count_ones()) as i32);
        children[count] = (priority, child);
        count += 1;
    }

    search_children(&mut children[..count], alpha, beta, |child, alpha, beta| {
        solve(child, false, alpha, beta)
    })
}

// With few blanks, trying each one is cheaper than generating the legal moves.
fn solve_last(board: &BitBoard, blank: u64, passed: bool, mut alpha: i32, beta: i32) -> i32 {
    if blank.is_power_of_two() {
        let flips = board.flips(blank).count_ones() as i32;
        if flips != 0 {
            return disc_difference(board) + 2 * flips + 1;
        }
        let flips = board.swapped().flips(blank).count_ones() as i32;
        if flips != 0 {
            return disc_difference(board) - 2 * flips - 1;
        }
        return disc_difference(board);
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
            let score = -solve_last(&child, blank ^ pos, false, -beta, -alpha);
            if score >= beta {
                return score;
            }
            best = best.max(score);
            alpha = alpha.max(score);
        }
    }
    if best != -i32::MAX {
        return best;
    }
    if passed {
        return disc_difference(board);
    }
    -solve_last(&board.swapped(), blank, true, -beta, -alpha)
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
    fn search_matches_minimax() {
        use super::{disc_difference, evaluate, negamax, AIPlayer, SearchMode};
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
                            let result = negamax(&board, false, 4, alpha, beta);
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

    // Deep enough to exercise move ordering and the sorted endgame search.
    #[test]
    fn deep_search_matches_alpha_beta() {
        use super::{disc_difference, evaluate, AIPlayer, SearchMode};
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
                    let (pos, score) =
                        player.search_with_depth(&board, u32::MAX, SearchMode::Exact);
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
