//! Print the plugin API as inty declarations (`plugins/lib/fresh.d.js`),
//! from `plugins/lib/fresh.d.ts`, for the API names given (`getEditor`,
//! `editor.setStatus`, ...; none: everything that translates). `--report`
//! prints instead what translated and what did not. `--host-subset FILE`
//! prints the API as the web client implements it (`web-client/types/
//! editor_api.d.js` from `editor_api.members`). See
//! `fresh::services::plugins::inty_header`.

fn main() {
    let mut args: Vec<String> = std::env::args().skip(1).collect();
    let report = args.iter().any(|a| a == "--report");
    args.retain(|a| a != "--report");
    let dts = concat!(env!("CARGO_MANIFEST_DIR"), "/plugins/lib/fresh.d.ts");
    let dts = std::fs::read_to_string(dts).expect("read plugins/lib/fresh.d.ts");
    // The translator refuses what inty cannot say by panicking; each is
    // reported below, by name, instead.
    std::panic::set_hook(Box::new(|_| {}));
    // `--host-subset FILE`: the API as the web client implements it.
    if let Some(i) = args.iter().position(|a| a == "--host-subset") {
        let file = args.get(i + 1).expect("--host-subset FILE");
        let members = std::fs::read_to_string(file).expect("read the members file");
        match fresh::services::plugins::inty_header::host_subset(&dts, "WebEditorAPI", &members) {
            Ok(text) => print!("{text}"),
            Err(e) => {
                eprintln!("{e}");
                std::process::exit(1);
            }
        }
        return;
    }
    let header = fresh::services::plugins::inty_header::declarations(&dts, &args);
    if report {
        println!(
            "translated: {} EditorAPI members, {} named types",
            header.methods, header.types
        );
        println!("left out: {}", header.untranslated.len());
        for (name, why) in &header.untranslated {
            println!("  {name}: {why}");
        }
    } else {
        print!("{}", header.text);
        for (name, why) in &header.untranslated {
            eprintln!("left out {name}: {why}");
        }
    }
}
