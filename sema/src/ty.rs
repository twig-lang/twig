pub enum Type {
    U32,
}

pub enum InferType {
    Pending(crate::uf::Item),
    Integer(crate::uf::Item),
    Float(crate::uf::Item),
    Known(Type),
}
