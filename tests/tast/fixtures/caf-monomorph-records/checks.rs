use Purs_CafMonomorphRecords::{CafMonomorphRecords_getBumps, CafMonomorphRecords_runAll};

fn main() {
    assert_eq!(CafMonomorphRecords_getBumps(()), 0, "no CAF evaluated yet");
    let actual1 = CafMonomorphRecords_runAll(());
    let bumps_after_first = CafMonomorphRecords_getBumps(());
    let actual2 = CafMonomorphRecords_runAll(());
    let bumps_after_second = CafMonomorphRecords_getBumps(());
    let expected = "[11,12,13];[2.0,1.5],true,true;caf:a,caf:b;8,12,2.25,true;tag:43,tag:44;3:4;2|root:next|15|2.0|next|true;55;7|2.0|c|false";
    assert_eq!(actual1, expected, "first run regression output mismatch");
    assert_eq!(actual2, expected, "second run regression output mismatch");
    assert_eq!(bumps_after_first, 5, "each of the 5 multi-type CAFs must evaluate its leading let exactly once");
    assert_eq!(bumps_after_second, 5, "subsequent calls across all 5 CAFs must reuse memoized closures");
    println!("CAF memoization (5/5 multi-type CAFs evaluated once across 26 calls), AdtMonomorph row permutation, nested record updates, Fn2 LetRec capture, and record-array folds checked.");
}
