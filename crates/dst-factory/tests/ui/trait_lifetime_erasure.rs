use dst_factory::make_dst_factory;

trait Reader {
    fn read(&self) -> u32;
}

struct Borrowed<'a>(&'a u32);
impl Reader for Borrowed<'_> {
    fn read(&self) -> u32 {
        *self.0
    }
}

#[make_dst_factory]
struct StaticHolder {
    id: u8,
    reader: dyn Reader,
}

fn build_from_ref<'a>(r: &'a u32) -> Box<StaticHolder> {
    StaticHolder::build(1, Borrowed(r))
}

fn main() {
    let local = 42u32;
    let _holder = build_from_ref(&local);
}
