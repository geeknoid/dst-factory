use dst_factory::make_dst_factory;
use std::rc::Rc;

trait Worker {
    fn work(&self) -> u8;
}

struct NonSendWorker(Rc<u8>);
impl Worker for NonSendWorker {
    fn work(&self) -> u8 {
        *self.0
    }
}

#[make_dst_factory]
struct SyncHolder {
    id: u8,
    worker: dyn Worker + Send + Sync,
}

fn main() {
    let _holder: Box<SyncHolder> = SyncHolder::build(1, NonSendWorker(Rc::new(7)));
}
