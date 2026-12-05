use crate::ty;

#[derive(Default)]
pub struct OpRef(pub usize);

#[derive(Default)]
pub struct BlockRef(pub usize);

#[derive(Default)]
pub struct ParamRef(pub usize);

pub enum Operation {
    ConstInt(u64),
    // ConstFloat(T, f64),
    Add(OpRef, OpRef),

    Parameter(ParamRef),
}

#[derive(Default)]
pub enum BlockFinish {
    Return(OpRef),
    // Jump(BlockRef),
    #[default]
    Unreachable,
}

pub struct Block<T> {
    pub operations: Vec<Operation>,
    pub tys: Vec<T>,
    pub finish: BlockFinish,
}

impl<T> Block<T> {
    pub fn add_op(&mut self, ty: T, v: Operation) -> OpRef {
        let i = self.operations.len();
        self.operations.push(v);
        self.tys.push(ty);
        OpRef(i)
    }
}

impl<T> Default for Block<T> {
    fn default() -> Self {
        Self {
            operations: Default::default(),
            tys: Default::default(),
            finish: Default::default(),
        }
    }
}

#[derive(Default)]
pub struct Function<T> {
    pub parameters: Vec<T>,
    pub ret: T,
    pub blocks: Vec<Block<T>>,
    pub entry: BlockRef,
}

impl<T> Function<T> {
    pub fn add_parameter(&mut self, t: T) -> usize {
        let i = self.parameters.len();
        self.parameters.push(t);
        i
    }

    pub fn add_block(&mut self) -> BlockRef {
        let i = self.blocks.len();
        self.blocks.push(Block::default());
        BlockRef(i)
    }

    pub fn block(&mut self, r: BlockRef) -> &mut Block<T> {
        &mut self.blocks[r.0]
    }
}

#[derive(Default)]
pub struct Module<T> {
    pub functions: Vec<Function<T>>,
}

impl<T> Module<T> {
    // pub fn add_function(&mut self)->Ref
}

pub struct Context<T> {
    pub modules: Vec<Module<T>>,
}

impl<T> Default for Context<T> {
    fn default() -> Self {
        Self {
            modules: Default::default(),
        }
    }
}
