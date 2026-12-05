#[builtin] type u32;
#[extern] fn (u32) + (_ u32) u32;

fn add-five(l u32) u32 =
  add(l, 5);
