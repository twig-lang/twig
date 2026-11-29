#[derive(Clone, Copy, PartialEq, Eq)]
pub struct Item(usize);

#[derive(Clone, Default)]
pub struct Uf {
    forwards: Vec<usize>,
}

impl Uf {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn add(&mut self) -> Item {
        let i = self.forwards.len();
        self.forwards.push(i);
        Item(i)
    }

    pub fn union(&mut self, Item(tgt): Item, Item(src): Item) {
        self.forwards[tgt] = self.find(Item(src)).0;
    }

    pub fn find(&self, Item(mut src): Item) -> Item {
        let mut found = src;

        while self.forwards[found] != src {
            src = found;
            found = self.forwards[found];
        }

        Item(found)
    }
}

mod test {
    use super::*;

    #[test]
    fn finds_itself() {
        let mut uf = Uf::new();
        let a = uf.add();

        assert_eq!(uf.find(a).0, a.0);
    }

    #[test]
    fn finds_an_unioned_set() {
        let mut uf = Uf::new();
        let a = uf.add();
        let b = uf.add();

        uf.union(a, b);

        assert_eq!(uf.find(a).0, b.0);
    }
}
