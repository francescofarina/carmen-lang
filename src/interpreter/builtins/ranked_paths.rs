#[derive(Clone, Copy, Default, Ord, PartialOrd, Eq, PartialEq)]
pub(super) struct Path {
    cost: u64,
    previous: usize,
    rank: usize,
}

pub(super) struct Node<T> {
    pub(super) value: T,
    pub(super) paths: Vec<Path>,
}

pub(super) fn extend(
    paths: &mut Vec<Path>,
    parent: &[Path],
    previous: usize,
    cost: u64,
    limit: usize,
) {
    for (rank, path) in parent.iter().enumerate() {
        let candidate = Path {
            cost: path.cost + cost,
            previous,
            rank,
        };
        let at = paths.partition_point(|path| *path <= candidate);
        if at < limit {
            paths.insert(at, candidate);
            paths.truncate(limit);
        }
    }
}

pub(super) fn finish<T>(rows: Vec<Vec<Node<T>>>, alternative: usize) -> Result<Vec<T>, usize> {
    let mut endings = Vec::new();
    if let Some(last) = rows.last() {
        for (previous, node) in last.iter().enumerate() {
            extend(&mut endings, &node.paths, previous, 0, alternative);
        }
    }
    let end = endings.get(alternative - 1).ok_or(endings.len())?;
    let (mut index, mut rank) = (end.previous, end.rank);
    let mut result = Vec::with_capacity(rows.len());
    for row in rows.into_iter().rev() {
        let node = row
            .into_iter()
            .nth(index)
            .expect("path points to an existing candidate");
        result.push(node.value);
        let path = node.paths[rank];
        (index, rank) = (path.previous, path.rank);
    }
    result.reverse();
    Ok(result)
}
