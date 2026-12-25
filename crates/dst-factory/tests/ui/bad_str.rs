use dst_factory::make_dst_factory;

#[expect(non_camel_case_types, reason = "intentionally shadows primitive str to test macro rejection")]
type str = String;

#[make_dst_factory]
struct BadStr {
    id: i32,
    data: str,
}

fn main() {
}
