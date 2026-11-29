#[builtin] type u32;
#[extern] fn add(l u32, r u32) u32;

fn add-five(l u32) u32 =
  add(l, 5);
