use std::io::{Read, Write};
use std::path::PathBuf;
use std::process::Command;
use std::sync::{mpsc, Mutex};
use tauri::{AppHandle, Emitter, State};

#[cfg(unix)]
use portable_pty::{CommandBuilder, MasterPty, NativePtySystem, PtySize, PtySystem};
#[cfg(windows)]
use std::os::windows::process::CommandExt;
#[cfg(windows)]
use tauri::Manager;

#[cfg(target_os = "macos")]
const UTF8_LOCALE: [(&str, &str); 2] = [("LANG", "en_US.UTF-8"), ("LC_CTYPE", "UTF-8")];
#[cfg(all(unix, not(target_os = "macos")))]
const UTF8_LOCALE: [(&str, &str); 2] = [("LANG", "C.UTF-8"), ("LC_CTYPE", "C.UTF-8")];
#[cfg(windows)]
const CREATE_NO_WINDOW: u32 = 0x08000000;

// The Linux AppImage's AppRun prepends $APPDIR directories to library/search
// paths and sets GTK/GIO variables for mine-app's webview. Strip them when
// launching mine-core so curl, the REPL runtime, and user programs don't load
// the AppImage's bundled shared libraries.
#[cfg(target_os = "linux")]
const APPDIR_PATH_LIST_VARS: [&str; 8] = [
    "LD_LIBRARY_PATH",
    "PATH",
    "XDG_DATA_DIRS",
    "PYTHONPATH",
    "PERLLIB",
    "QT_PLUGIN_PATH",
    "GST_PLUGIN_SYSTEM_PATH",
    "GST_PLUGIN_SYSTEM_PATH_1_0",
];

#[cfg(target_os = "linux")]
const APPDIR_UNSET_VARS: [&str; 12] = [
    "PYTHONDONTWRITEBYTECODE",
    "GTK_DATA_PREFIX",
    "GTK_THEME",
    "GDK_BACKEND",
    "GSETTINGS_SCHEMA_DIR",
    "GTK_EXE_PREFIX",
    "GTK_PATH",
    "GTK_IM_MODULE_FILE",
    "GDK_PIXBUF_MODULE_FILE",
    "GIO_EXTRA_MODULES",
    "APPDIR",
    "APPIMAGE",
];

#[cfg(target_os = "linux")]
fn path_in_appdir(entry: &str, appdir: &str) -> bool {
    entry == appdir
        || entry
            .strip_prefix(appdir)
            .is_some_and(|rest| rest.starts_with('/'))
}

#[cfg(target_os = "linux")]
fn appdir_env_changes() -> Vec<(&'static str, Option<String>)> {
    let mut changes = Vec::new();
    let Ok(appdir) = std::env::var("APPDIR") else {
        return changes;
    };
    if appdir.is_empty() {
        return changes;
    }
    for var in APPDIR_PATH_LIST_VARS {
        if let Ok(value) = std::env::var(var) {
            let kept: Vec<&str> = value
                .split(':')
                .filter(|entry| !entry.is_empty() && !path_in_appdir(entry, &appdir))
                .collect();
            if kept.is_empty() {
                changes.push((var, None));
            } else {
                changes.push((var, Some(kept.join(":"))));
            }
        }
    }
    if let Ok(pyhome) = std::env::var("PYTHONHOME") {
        if path_in_appdir(&pyhome, &appdir) {
            changes.push(("PYTHONHOME", None));
        }
    }
    for var in APPDIR_UNSET_VARS {
        changes.push((var, None));
    }
    changes
}

fn mine_bin() -> Result<PathBuf, String> {
    let exe = std::env::current_exe().map_err(|e| e.to_string())?;
    Ok(exe.with_file_name(format!("mine-core{}", std::env::consts::EXE_SUFFIX)))
}

struct Pty {
    writer: Box<dyn Write + Send>,
    #[cfg(unix)]
    master: Box<dyn MasterPty + Send>,
}

impl Pty {
    fn write(&mut self, data: &str) -> Result<(), String> {
        self.writer
            .write_all(data.as_bytes())
            .and_then(|()| self.writer.flush())
            .map_err(|e| e.to_string())
    }
}

type PtyState = Mutex<Option<Pty>>;

#[cfg(unix)]
fn pty_size(rows: u16, cols: u16) -> PtySize {
    PtySize {
        rows,
        cols,
        ..PtySize::default()
    }
}

// Allocate threads before launching mine-core. Dropping the starter on any
// setup error cancels the worker without emitting a spurious pty-exit.
fn prepare_worker<T: Send + 'static>(
    work: impl FnOnce(T) + Send + 'static,
) -> Result<impl FnOnce(T), String> {
    let (tx, rx) = mpsc::channel();
    std::thread::Builder::new()
        .spawn(move || {
            if let Ok(input) = rx.recv() {
                work(input);
            }
        })
        .map_err(|e| format!("Could not start a worker thread: {e}"))?;
    Ok(move |input| tx.send(input).expect("worker waiting for startup"))
}

#[tauri::command]
fn spawn_pty(app: AppHandle, state: State<PtyState>, rows: u16, cols: u16) -> Result<(), String> {
    // Serialize launches (including webview reloads), publishing only a ready PTY.
    let mut current = state.lock().unwrap();
    if current.is_some() {
        return Ok(());
    }

    let mine_bin = mine_bin()?;
    let launch_error = |e| format!("{}: {e}", mine_bin.display());

    // Keep draining stdout even if event emission stalls during a resize.
    let (tx, rx) = mpsc::channel::<Vec<u8>>();
    let read = prepare_worker(move |mut reader: Box<dyn Read + Send>| {
        let mut buf = [0u8; 4096];
        while let Ok(n) = reader.read(&mut buf) {
            if n == 0 || tx.send(buf[..n].to_vec()).is_err() {
                break;
            }
        }
    })?;
    let emit = prepare_worker(move |app: AppHandle| {
        for data in rx {
            let _ = app.emit("pty-data", data);
        }
        let _ = app.emit("pty-exit", ());
    })?;

    #[cfg(unix)]
    let (pty, reader) = {
        let pty_system = NativePtySystem::default();
        let pair = pty_system
            .openpty(pty_size(rows, cols))
            .map_err(|e| e.to_string())?;
        let master = pair.master;
        let reader = master.try_clone_reader().map_err(|e| e.to_string())?;
        let writer = master.take_writer().map_err(|e| e.to_string())?;

        let mut cmd = CommandBuilder::new(&mine_bin);
        #[cfg(target_os = "linux")]
        for (k, v) in appdir_env_changes() {
            match v {
                Some(val) => cmd.env(k, val),
                None => cmd.env_remove(k),
            }
        }
        cmd.env("TERM", "xterm-256color");
        for (key, value) in UTF8_LOCALE {
            cmd.env(key, value);
        }
        let _child = pair.slave.spawn_command(cmd).map_err(launch_error)?;

        (Pty { writer, master }, reader)
    };

    #[cfg(windows)]
    let (pty, reader) = {
        use std::process::{Child, Stdio};

        // Pipe EOF alone is unreliable on Windows.
        let exit_app = app.clone();
        let watch = prepare_worker(move |mut child: Child| {
            let _ = child.wait();
            close_window(exit_app);
        })?;

        let mut child = Command::new(&mine_bin)
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .env("TERM", "xterm-256color")
            .env("COLUMNS", cols.to_string())
            .env("LINES", rows.to_string())
            .creation_flags(CREATE_NO_WINDOW)
            .spawn()
            .map_err(launch_error)?;

        let (Some(stdin), Some(stdout)) = (child.stdin.take(), child.stdout.take()) else {
            let _ = child.kill();
            let _ = child.wait();
            return Err("failed to open mine-core pipes".into());
        };
        watch(child);

        let writer = Box::new(stdin);
        (Pty { writer }, Box::new(stdout))
    };

    *current = Some(pty);
    read(reader);
    emit(app);
    Ok(())
}

#[tauri::command]
fn write_pty(state: State<PtyState>, data: String) -> Result<(), String> {
    let mut current = state.lock().unwrap();
    current.as_mut().ok_or("pty not ready")?.write(&data)
}

#[tauri::command]
fn resize_pty(state: State<PtyState>, rows: u16, cols: u16) -> Result<(), String> {
    let mut current = state.lock().unwrap();
    let Some(pty) = current.as_mut() else {
        return Ok(());
    };
    #[cfg(unix)]
    {
        pty.master
            .resize(pty_size(rows, cols))
            .map_err(|e| e.to_string())
    }
    #[cfg(windows)]
    {
        // mine's input parser handles CSI 8;rows;cols t on pipes.
        pty.write(&format!("\x1b[8;{rows};{cols}t"))
    }
}

#[derive(serde::Serialize)]
struct FontConfig {
    font_family: String,
    font_size: u16,
}

fn parse_font_config(bytes: &[u8]) -> Option<FontConfig> {
    let mut lines = std::str::from_utf8(bytes).ok()?.lines();
    let font_size = lines.next()?.parse().ok()?;
    let family = lines.next()?;
    if font_size == 0 || family.is_empty() || lines.next().is_some() {
        return None;
    }
    Some(FontConfig {
        font_size,
        font_family: family.into(),
    })
}

#[tauri::command]
fn get_font_config() -> Result<FontConfig, String> {
    let defaults = FontConfig {
        font_family: "Iosevka Fixed Slab Extended".into(),
        font_size: 14,
    };

    // Miser checks HOME before USERPROFILE on Windows. Only skip the query
    // when we know there is no configuration file.
    #[cfg(windows)]
    let home = std::env::var_os("HOME")
        .or_else(|| std::env::var_os("USERPROFILE"))
        .map(PathBuf::from);
    #[cfg(unix)]
    let home = dirs::home_dir();
    let path = home.map(|dir| dir.join(".mine"));
    if path.is_some_and(|p| p.is_absolute() && matches!(p.try_exists(), Ok(false))) {
        return Ok(defaults);
    }

    let mut cmd = Command::new(mine_bin()?);
    #[cfg(target_os = "linux")]
    for (k, v) in appdir_env_changes() {
        match v {
            Some(val) => {
                cmd.env(k, val);
            }
            None => {
                cmd.env_remove(k);
            }
        }
    }
    #[cfg(windows)]
    cmd.creation_flags(CREATE_NO_WINDOW);
    #[cfg(unix)]
    cmd.envs(UTF8_LOCALE);

    let output = cmd
        .arg("--print-font-config")
        .output()
        .map_err(|e| format!("mine-core --print-font-config: {e}"))?;
    if !output.status.success() {
        // The TUI will display the configuration error.
        eprint!("{}", String::from_utf8_lossy(&output.stderr));
        return Ok(defaults);
    }
    Ok(parse_font_config(&output.stdout).unwrap_or_else(|| {
        eprintln!("Invalid output from mine-core --print-font-config");
        defaults
    }))
}

#[tauri::command]
#[cfg(windows)]
fn close_window(app: AppHandle) {
    if let Some(w) = app.get_webview_window("main") {
        let _ = w.destroy();
    }
}

#[tauri::command]
#[cfg(not(windows))]
fn close_window(app: AppHandle) {
    app.exit(0);
}

#[cfg(target_os = "macos")]
fn macos_menu<R: tauri::Runtime>(handle: &tauri::AppHandle<R>) -> tauri::Result<tauri::menu::Menu<R>> {
    use tauri::menu::{AboutMetadataBuilder, MenuBuilder, PredefinedMenuItem, SubmenuBuilder};

    let about = PredefinedMenuItem::about(
        handle,
        Some("About mine"),
        Some(AboutMetadataBuilder::new().build()),
    )?;

    let app_menu = SubmenuBuilder::new(handle, "mine")
        .item(&about)
        .separator()
        .item(&PredefinedMenuItem::hide(handle, None)?)
        .item(&PredefinedMenuItem::hide_others(handle, None)?)
        .item(&PredefinedMenuItem::show_all(handle, None)?)
        .separator()
        .item(&PredefinedMenuItem::quit(handle, None)?)
        .build()?;

    MenuBuilder::new(handle)
        .item(&app_menu)
        .build()
}

pub fn run() {
    let builder = tauri::Builder::default()
        .manage(PtyState::default())
        .invoke_handler(tauri::generate_handler![spawn_pty, write_pty, resize_pty, close_window, get_font_config]);

    #[cfg(target_os = "macos")]
    let builder = builder.menu(macos_menu);

    builder
        .run(tauri::generate_context!())
        .expect("error while running tauri application");
}

#[cfg(test)]
mod tests {
    use super::parse_font_config;

    #[test]
    fn reads_utf8_font_names_with_either_line_ending() {
        let family = "A's \"Mono\" \u{4f53}";
        for eol in ["\n", "\r\n"] {
            let output = format!("18{eol}{family}{eol}");
            let config = parse_font_config(output.as_bytes()).unwrap();
            assert_eq!(config.font_size, 18);
            assert_eq!(config.font_family, family);
        }
    }

    #[test]
    fn rejects_malformed_font_responses_as_a_whole() {
        for output in ["18\n", "18px\nMono\n", "0\nMono\n", "18\nMono\nextra\n"] {
            assert!(parse_font_config(output.as_bytes()).is_none());
        }
        assert!(parse_font_config(b"18\n\xff\n").is_none());
    }
}
