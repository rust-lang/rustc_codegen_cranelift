// Mach-O section boundaries are linker-provided symbols with no leading underscore.
fn main() {
    #[cfg(target_vendor = "apple")]
    {
        #[used]
        #[unsafe(link_section = "__DATA,__cg_clif,regular,no_dead_strip")]
        static ITEM: [u8; 3] = [1, 2, 3];

        unsafe extern "C" {
            #[link_name = "\x01section$start$__DATA$__cg_clif"]
            static START: u8;
            #[link_name = "\x01section$end$__DATA$__cg_clif"]
            static END: u8;
        }

        assert_eq!(&raw const START, ITEM.as_ptr());
        assert_eq!(&raw const END, ITEM.as_ptr().wrapping_add(ITEM.len()));
    }
}
