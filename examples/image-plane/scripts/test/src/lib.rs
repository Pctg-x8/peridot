wit_bindgen::generate!({ path: "../../peridot.wit" });

pub struct Script;
export!(Script);
impl Guest for Script {
    fn main() {
        peridot::core::debug::log("script main");
    }
}
