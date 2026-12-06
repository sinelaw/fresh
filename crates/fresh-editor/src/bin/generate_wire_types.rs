//! Print the web client's wire types (`web-client/types/wire.d.js`),
//! generated from the workspace server's messages:
//!
//! ```sh
//! cargo run -p fresh-editor --features ts --bin generate_wire_types \
//!     > crates/fresh-editor/web-client/types/wire.d.js
//! ```

fn main() {
    print!(
        "{}",
        fresh::workspace_server::protocol::wire_types::declarations()
    );
}
