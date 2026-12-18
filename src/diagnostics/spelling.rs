//! "Did you mean" suggestions for misspelled names.

/// The candidates in `known` for `written`, best match first.
pub(crate) fn similar<'known>(
    written: &str,
    known: impl IntoIterator<Item = &'known str>,
) -> Vec<&'known str> {
    let plain = without_style(written);
    let allowed = match written.chars().count() {
        0..=2 => 0,
        3..=5 => 1,
        _ => 2,
    };

    let mut found: Vec<(usize, &str)> = known
        .into_iter()
        .filter(|name| *name != written)
        .filter_map(|name| {
            if without_style(name) == plain {
                return Some((0, name));
            }

            let distance = distance(name, written);
            (distance <= allowed && distance < name.chars().count()).then_some((distance, name))
        })
        .collect();
    found.sort_unstable();
    found.dedup();
    found.into_iter().map(|(_, name)| name).collect()
}

/// Makes `toUpper`, `ToUpper` and `to_upper` equal.
fn without_style(name: &str) -> String {
    name.replace('_', "").to_lowercase()
}

/// The edit distance, where swapping neighbours counts as one edit (Damerau-Levenshtein).
pub(crate) fn distance(left: &str, right: &str) -> usize {
    let left: Vec<char> = left.chars().collect();
    let right: Vec<char> = right.chars().collect();
    let mut rows: Vec<Vec<usize>> = vec![(0..=right.len()).collect()];
    for (row, left_char) in left.iter().enumerate() {
        let mut current = vec![row + 1];
        for (column, right_char) in right.iter().enumerate() {
            let replaced = rows[row][column] + usize::from(left_char != right_char);
            let mut best = replaced
                .min(rows[row][column + 1] + 1)
                .min(current[column] + 1);
            if row > 0
                && column > 0
                && *left_char == right[column - 1]
                && left[row - 1] == *right_char
            {
                best = best.min(rows[row - 1][column - 1] + 1);
            }

            current.push(best);
        }

        rows.push(current);
    }

    rows[left.len()][right.len()]
}

#[cfg(test)]
mod tests {
    use super::{distance, similar};

    #[test]
    fn distances_count_changes() {
        assert_eq!(distance("kitten", "sitting"), 3);
        assert_eq!(distance("titel", "title"), 1);
        assert_eq!(distance("", "abc"), 3);
    }

    #[test]
    fn likely_names_come_first() {
        assert_eq!(similar("nam", ["name", "age", "nap"]), ["name", "nap"]);
        assert_eq!(similar("toUpper", ["to_upper", "to_lower"]), ["to_upper"]);
        assert_eq!(similar("x", ["y", "xs", "X"]), ["X"]);
        assert!(similar("greet", ["send", "len"]).is_empty());
    }
}
