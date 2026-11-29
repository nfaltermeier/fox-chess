use std::{
    io,
    sync::mpsc::{self, Receiver},
    thread,
    time::{Duration, Instant},
};

use build_info::VersionControl::Git;
use fox_chess_proc::uci_fields_parser;
use log::{debug, error, trace};
use tinyvec::TinyVec;
use vampirc_uci::{UciMessage, UciPiece, parse_with_unknown};

use crate::{
    STARTING_FEN,
    bench::bench,
    board::Board,
    evaluate::{MATE_THRESHOLD, MATE_VALUE},
    get_build_info,
    history::ThreadHistoryTables,
    moves::{FLAGS_PROMO_BISHOP, FLAGS_PROMO_KNIGHT, FLAGS_PROMO_QUEEN, FLAGS_PROMO_ROOK, Move, find_and_run_moves},
    nnue::{AccumulatorPair, NNUE},
    perft::run_full_perft_suite,
    repetition_tracker::RepetitionTracker,
    search::{self, PrintMode, search_multithreaded, stats::SearchStats},
    transposition_table::{MoveType, TranspositionTable},
    uci_required_options_helper::{RequiredUciOptions, RequiredUciOptionsAsOptions},
    wdl,
};

pub struct UciInterface {
    board: Board,
    repetitions: Box<RepetitionTracker>,
    stop_rx: Receiver<()>,
    // histories remembered between searches
    transposition_table: TranspositionTable,
    thread_histories: Vec<ThreadHistoryTables>,
    // uci options
    multi_pv: u8,
    extra_uci_options: RequiredUciOptionsAsOptions,
    contempt: i16,
    use_uci_mode: bool,
    threads: u16,
    hard_max_nodes: bool,
    move_overhead: u16,
    show_wdl: bool,
}

impl<'a> UciInterface {
    pub fn new(tt_bucket_count: u64, stop_rx: Receiver<()>) -> UciInterface {
        let mut repetitions = RepetitionTracker::new();
        let board = Board::from_fen(STARTING_FEN, Some(&mut repetitions)).unwrap();

        UciInterface {
            board,
            repetitions,
            stop_rx,
            transposition_table: TranspositionTable::new_with_bucket_count(tt_bucket_count),
            thread_histories: vec![ThreadHistoryTables::new()],
            multi_pv: 1,
            extra_uci_options: RequiredUciOptionsAsOptions::default(),
            contempt: 0,
            use_uci_mode: false,
            threads: 1,
            hard_max_nodes: true,
            move_overhead: 0,
            show_wdl: false,
        }
    }

    #[uci_fields_parser(extra_uci_options)]
    /// Return value: true to cancel further command processing
    pub fn process_command(&mut self, command_text: &str, parsed_commands: Vec<UciMessage>) -> bool {
        debug!("Received UCI cmd string (trimmed) '{}'", command_text.trim());
        for m in parsed_commands {
            match m {
                UciMessage::Uci => {
                    self.use_uci_mode = true;
                    println!("id name FoxChess {}", Self::get_version());
                    println!("id author nfaltermeier");
                    println!("option name Threads type spin default 1 min 1 max 65535");
                    println!("option name Hash type spin default 128 min 1 max 1048576");
                    println!("option name MultiPV type spin default 1 min 1 max 255");
                    println!("option name Contempt type spin default 0 min -100 max 100");
                    println!("option name Soft Max Nodes type check default false");
                    println!("option name Move Overhead type spin default 0 min 0 max 5000");
                    println!("option name UCI_ShowWDL type check default false");
                    RequiredUciOptions::print_uci_options();
                    println!("uciok");
                }
                UciMessage::IsReady => {
                    println!("readyok")
                }
                UciMessage::UciNewGame => {
                    self.board = Board::from_fen(STARTING_FEN, Some(&mut self.repetitions)).unwrap();
                    self.transposition_table.clear();
                    self.thread_histories.clear();
                    for _ in 0..self.threads {
                        self.thread_histories.push(ThreadHistoryTables::new());
                    }
                }
                UciMessage::Position { startpos, fen, moves } => {
                    let start = Instant::now();
                    if startpos {
                        self.board = Board::from_fen(STARTING_FEN, Some(&mut self.repetitions)).unwrap();
                    } else if fen.is_some() {
                        let fen_str = fen.unwrap().0;
                        let result = Board::from_fen(&fen_str, Some(&mut self.repetitions));
                        match result {
                            Ok(b) => self.board = b,
                            Err(err_msg) => {
                                error!(
                                    "Failed to parse FEN from UCI. Error message: {err_msg}. FEN: {}",
                                    fen_str
                                );
                                continue;
                            }
                        }
                    }

                    if !moves.is_empty() {
                        trace!("running {} moves", moves.len());
                        let mapped = moves.iter().map(|m| {
                            let from = (m.from.file as u8) - b'a' + ((m.from.rank - 1) * 8);
                            let to = (m.to.file as u8) - b'a' + ((m.to.rank - 1) * 8);
                            let mut promo = None;
                            if let Some(promotion) = m.promotion {
                                promo = match promotion {
                                    UciPiece::Knight => Some(FLAGS_PROMO_KNIGHT),
                                    UciPiece::Bishop => Some(FLAGS_PROMO_BISHOP),
                                    UciPiece::Rook => Some(FLAGS_PROMO_ROOK),
                                    UciPiece::Queen => Some(FLAGS_PROMO_QUEEN),
                                    _ => {
                                        error!("Unexpected promotion value '{:?}'", promotion);
                                        panic!("Unexpected promotion value")
                                    }
                                };
                            }

                            (from, to, promo)
                        });

                        find_and_run_moves(&mut self.board, mapped.collect(), &mut self.repetitions)
                    }
                    let duration = start.elapsed();
                    trace!("Position with {} moves took {duration:#?} to calculate", moves.len());

                    trace!("At end of position. {:#?}", self.board);
                }
                UciMessage::Go {
                    time_control,
                    search_control,
                } => {
                    trace!("At start of go. {:#?}", self.board);
                    search_multithreaded(
                        self.threads,
                        &self.transposition_table,
                        &mut self.thread_histories,
                        &self.stop_rx,
                        self.multi_pv,
                        self.extra_uci_options.convert(),
                        self.contempt,
                        self.repetitions.clone(),
                        if self.use_uci_mode {
                            PrintMode::Uci
                        } else {
                            PrintMode::Pretty
                        },
                        self.board.clone(),
                        &time_control,
                        &search_control,
                        |search_result| {
                            println!("bestmove {}", search_result.best_move.simple_long_algebraic_notation());
                        },
                        self.hard_max_nodes,
                        self.move_overhead,
                        self.show_wdl,
                    );
                }
                // Stop is handled with a separate sender and receiver to communicate with a running search so nothing needs to be done here
                UciMessage::Stop => {}
                UciMessage::Quit => {
                    return true;
                }
                UciMessage::SetOption { name, value } =>
                {
                    #[uci_fields_parser]
                    match name.to_ascii_lowercase().as_str() {
                        "hash" => {
                            if let Some(value) = value {
                                let hash_mib = value.parse::<u32>();
                                if let Ok(hash_mib) = hash_mib {
                                    let new_tt = TranspositionTable::new_with_size_mib(hash_mib);
                                    if let Err(e) = new_tt {
                                        println!("{e}");
                                    } else {
                                        self.transposition_table = new_tt.unwrap();
                                    }
                                } else {
                                    error!(
                                        "Failed to parse Hash value as a natural number: {}",
                                        hash_mib.unwrap_err()
                                    );
                                }
                            } else {
                                error!("Expected a value for option Hash");
                            }
                        }
                        "multipv" => {
                            if let Some(value) = value {
                                let multi_pv = value.parse::<u8>();
                                if let Ok(multi_pv) = multi_pv {
                                    if multi_pv == 0 {
                                        error!("MultiPV value must be at least 1");
                                    } else {
                                        self.multi_pv = multi_pv;
                                    }
                                } else {
                                    error!(
                                        "Failed to parse MultiPV value as a natural number: {}",
                                        multi_pv.unwrap_err()
                                    );
                                }
                            } else {
                                error!("Expected a value for option MultiPV");
                            }
                        }
                        "contempt" => {
                            if let Some(value) = value {
                                let contempt = value.parse::<i16>();
                                if let Ok(contempt) = contempt {
                                    self.contempt = contempt;
                                } else {
                                    error!(
                                        "Failed to parse Contempt value as an integer: {}",
                                        contempt.unwrap_err()
                                    );
                                }
                            } else {
                                error!("Expected a value for option Contempt");
                            }
                        }
                        "threads" => {
                            if let Some(value) = value {
                                let threads = value.parse::<u16>();
                                if let Ok(threads) = threads {
                                    if threads == 0 {
                                        error!("Threads value must be at least 1");
                                    } else {
                                        self.threads = threads;
                                        self.thread_histories
                                            .resize_with(threads as usize, ThreadHistoryTables::new);
                                    }
                                } else {
                                    error!(
                                        "Failed to parse Threads value as a natural number: {}",
                                        threads.unwrap_err()
                                    );
                                }
                            } else {
                                error!("Expected a value for option Threads");
                            }
                        }
                        "soft max nodes" => {
                            if let Some(value) = value {
                                let soft_max_nodes = value.parse::<bool>();
                                if let Ok(soft_max_nodes) = soft_max_nodes {
                                    self.hard_max_nodes = !soft_max_nodes;
                                } else {
                                    error!(
                                        "Failed to parse Soft Max Nodes value as a boolean: {}",
                                        soft_max_nodes.unwrap_err()
                                    );
                                }
                            } else {
                                error!("Expected a value for option Soft Max Nodes");
                            }
                        }
                        "move overhead" => {
                            if let Some(value) = value {
                                let move_overhead = value.parse::<u16>();
                                if let Ok(move_overhead) = move_overhead {
                                    self.move_overhead = move_overhead;
                                } else {
                                    error!(
                                        "Failed to parse Move Overhead value as a natural number: {}",
                                        move_overhead.unwrap_err()
                                    );
                                }
                            } else {
                                error!("Expected a value for option Move Overhead");
                            }
                        }
                        "uci_showwdl" => {
                            if let Some(value) = value {
                                let show_wdl = value.parse::<bool>();
                                if let Ok(show_wdl) = show_wdl {
                                    self.show_wdl = show_wdl;
                                } else {
                                    error!(
                                        "Failed to parse UCI_ShowWDL value as a boolean: {}",
                                        show_wdl.unwrap_err()
                                    );
                                }
                            } else {
                                error!("Expected a value for option UCI_ShowWDL");
                            }
                        }
                        _ => {
                            error!("Unknown UCI setoption name '{name}'");
                        }
                    }
                }
                UciMessage::Unknown(message, err) => {
                    if message.starts_with("go perft") {
                        let parts = message.split(' ').collect::<Vec<_>>();
                        if parts.len() < 3 {
                            error!("Expected format: go perft [depth]");
                            continue;
                        }

                        match parts.get(2).unwrap().parse::<u8>() {
                            Ok(depth) => {
                                self.board.start_perft(depth, true);
                            }
                            Err(e) => {
                                error!("Failed to parse depth argument as u8. Error: {e:#?}");
                            }
                        }
                    } else if message.starts_with("fen") {
                        println!("Current fen: {}", self.board.to_fen())
                    } else if message.eq_ignore_ascii_case("bench") {
                        bench();
                    } else if message.starts_with("eval") {
                        let accumulators = AccumulatorPair::from(&self.board, &NNUE);
                        let nnue_eval = if self.board.white_to_move {
                            NNUE.evaluate(&accumulators.white, &accumulators.black, &self.board)
                        } else {
                            NNUE.evaluate(&accumulators.black, &accumulators.white, &self.board)
                        };

                        let eval_modifier = self.board.eval_modifiers();
                        let modified_eval = nnue_eval + eval_modifier;

                        let normalized = wdl::normalize_score(modified_eval, &self.board);

                        println!(
                            "Normalized eval: {normalized}, Raw eval: {modified_eval}, NNUE raw eval: {nnue_eval}, heuristic eval modifier: {eval_modifier}"
                        );
                    } else if message.eq_ignore_ascii_case("perftsuite") {
                        run_full_perft_suite();
                    } else if message.eq_ignore_ascii_case("go") {
                        let new_command = "go infinite";
                        self.process_command(new_command, parse_with_unknown(new_command));
                    } else {
                        if err.is_none() {
                            error!("Unknown UCI command in '{message}'.");
                        } else {
                            error!("Unknown UCI command in '{message}'. Parsing error: {err:?}");
                        }
                    }
                }
                _ => {
                    error!("Unhandled UCI command in (trimmed) '{}'", command_text.trim());
                }
            }
        }

        false
    }

    pub fn print_search_info(
        score: i16,
        stats: &SearchStats,
        elapsed: &Duration,
        transposition_table: &TranspositionTable,
        pv: &TinyVec<[Move; 32]>,
        search_starting_fullmove: u8,
        multi_pv: u8,
        selective_depth: u8,
        board: &Board,
        show_wdl: bool,
        pv_type: MoveType,
        partial_result: bool,
    ) {
        let abs_cp = score.abs();
        let score_string = if abs_cp >= MATE_THRESHOLD {
            let diff = MATE_VALUE - abs_cp;
            let moves = (diff as f32 / 2.0).ceil();
            format!("score mate {}{moves}", if score < 0 { "-" } else { "" })
        } else {
            let normalized_score = wdl::normalize_score(score, board);
            format!("score cp {normalized_score}")
        };

        let bound = match pv_type {
            MoveType::FailHigh => " lowerbound",
            MoveType::Best => "",
            MoveType::FailLow => " upperbound",
        };

        let wdl = if show_wdl {
            let (w, d, l) = wdl::get_wdl_rounded(score, board, 1000);
            format!(" wdl {w} {d} {l}")
        } else {
            String::new()
        };

        let total_nodes = stats.global_total_nodes();
        let nps = total_nodes as f64 / elapsed.as_secs_f64();

        let partial_result_str = if partial_result {
            " string partial search result"
        } else {
            ""
        };

        println!(
            "info depth {depth} seldepth {selective_depth} multipv {multi_pv} {score_string}{bound}{wdl} time {elapsed_millis} nodes {total_nodes} nps {nps:.0} hashfull {hashfull} pv {pv_str}{partial_result_str}",
            depth = stats.depth,
            elapsed_millis = elapsed.as_millis(),
            hashfull = transposition_table.hashfull(search_starting_fullmove),
            pv_str = pv
                .iter()
                .map(|m| m.simple_long_algebraic_notation())
                .collect::<Vec<String>>()
                .join(" "),
        );
    }

    pub fn board(&'a self) -> &'a Board {
        &self.board
    }

    // Based off of https://stackoverflow.com/a/55201400
    pub fn process_stdin_uci() -> (Receiver<(String, Vec<UciMessage>)>, Receiver<()>) {
        let (message_tx, message_rx) = mpsc::channel::<(String, Vec<UciMessage>)>();
        let (stop_tx, stop_rx) = mpsc::channel::<()>();
        thread::spawn(move || {
            loop {
                let mut buffer = String::new();
                io::stdin().read_line(&mut buffer).unwrap();
                let mut messages = parse_with_unknown(&buffer);

                messages.retain(|m| match m {
                    UciMessage::Stop | UciMessage::Quit => {
                        stop_tx.send(()).expect("sending stop command failed");
                        true
                    }
                    UciMessage::IsReady if search::IS_SEARCHING.load(std::sync::atomic::Ordering::Acquire) => {
                        println!("readyok");
                        false
                    }
                    _ => true,
                });

                // It must mean that the program is exiting if sending fails, so doing nothing for Err should be okay
                let _ = message_tx.send((buffer, messages));
            }
        });
        (message_rx, stop_rx)
    }

    pub fn get_version() -> String {
        let build_info = get_build_info();
        let commit = match &build_info.version_control {
            Some(vc) => match vc {
                Git(g) => {
                    format!(
                        "{}{}",
                        g.tags.first().unwrap_or(&g.commit_short_id),
                        if g.dirty { "*" } else { "" }
                    )
                }
            },
            None => "".to_string(),
        };

        if build_info.profile.eq_ignore_ascii_case("release") {
            commit
        } else {
            format!("{} {}", build_info.profile, commit)
        }
    }
}

#[cfg(test)]
mod uci_tests {
    use super::*;

    impl UciInterface {
        pub fn repetition_tracker(&self) -> &RepetitionTracker {
            &self.repetitions
        }
    }
}
