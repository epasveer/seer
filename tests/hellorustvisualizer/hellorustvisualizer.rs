// A type that carries its own gdb pretty-printer.
//
// The debugger_visualizer attribute embeds the python script in the
// executable (in the .debug_gdb_scripts section).
//
// https://doc.rust-lang.org/reference/attributes/debugger.html

#![debugger_visualizer(gdb_script_file = "hellorustvisualizer.py")]

pub struct Temperature {
    pub millikelvin: u64,
}

pub struct Angle {
    pub millidegrees: u64,
}

fn main() {

    // Shown by the visualizer in hellorustvisualizer.py.
    let room    = Temperature { millikelvin: 293_150 };
    let corner  = Angle { millidegrees: 90_000 };

    // Shown by the pretty-printers that come with Rust.
    let name    = String::from("kitchen");
    let city    = String::from("Orléans");
    let samples = vec![1.5_f64, 2.5, 4.0];

    println!("{} {} {} {} {}", name, city, room.millikelvin, corner.millidegrees, samples.len()); // Put a breakpoint here.
}
