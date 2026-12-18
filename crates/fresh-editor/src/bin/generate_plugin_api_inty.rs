//! Print the plugin API as inty declarations (`plugins/lib/fresh.d.js`),
//! from `plugins/lib/fresh.d.ts`, for the API names given (`getEditor`,
//! `editor.setStatus`, ...; none: everything that translates). `--report`
//! prints instead what translated and what did not. See
//! `fresh::services::plugins::inty_header`.

fn main() {
    // The translator refuses what inty cannot say by panicking; each is
    // reported below, by name, instead.
    std::panic::set_hook(Box::new(|_| {}));
    let mut args: Vec<String> = std::env::args().skip(1).collect();
    let report = args.iter().any(|a| a == "--report");
    args.retain(|a| a != "--report");
    let dts = concat!(env!("CARGO_MANIFEST_DIR"), "/plugins/lib/fresh.d.ts");
    let dts = std::fs::read_to_string(dts).expect("read plugins/lib/fresh.d.ts");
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
