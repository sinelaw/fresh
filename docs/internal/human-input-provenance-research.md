# Human-Input Provenance: Detecting Physically Typed Text

Research notes, December 2026. Status: RESEARCH ONLY. Nothing here is implemented.

**Goal.** Report how confident we can be that a piece of text was typed by a
person on a physical keyboard, and not pasted, injected by software, or
streamed from a machine source such as an LLM, even when that source adds
random delays and other tricks to look human.

---

## 0. Summary

1. **There are two separate questions, and only the first one can be answered
   with any rigour.**
   - *Input provenance:* did these characters come from physical key presses?
     This can be measured, strongly or weakly depending on what the detector can
     trust.
   - *Authorship:* did a human compose the content? No input-layer signal can
     prove this. A person who retypes LLM output produces real physical
     keystrokes, and so would satisfy any hardware attestation scheme. The only
     signal against that is behavioural: whether the typing looks like
     *composition* or like *transcription*.
2. **On a machine the user controls, software alone cannot be trusted.** Anyone
   with root or admin rights can fake every host-side signal: load a virtual-HID
   driver, patch the detector, or feed it recorded events. Host-side checks are
   strong against casual tools (paste, `xdotool`, `SendInput`, autotyper
   extensions) and weak against a determined adversary.
3. **External hardware that types for you (Rubber Ducky, a Pi Zero in USB
   gadget mode, an Arduino Leonardo, an inline USB relay) cannot be told apart
   from a keyboard at the protocol level.** Only behaviour (timing, revision
   patterns) and hardware attestation (a keyboard that signs its keystrokes)
   can catch it.
4. **The strongest practical design has three layers:**
   - **(a) Device provenance.** For each inserted character, find the physical
     key event that produced it, on a device verified to be real hardware.
   - **(b) Behavioural analysis.** Keystroke dynamics plus the revision pattern,
     scored as composition, transcription or synthetic.
   - **(c) An optional hardware root of trust,** such as a signing keyboard or
     dongle.

   Combine the layers as likelihood ratios, report the result per span of text,
   and cap the overall confidence at the level of the weakest trusted link.
5. **For Fresh, a terminal app:** inside a pty we see only bytes. That gives us
   bracketed paste and kitty-protocol press/release timing, and nothing else. On
   Linux, real provenance needs a small privileged companion that reads evdev
   and that Fresh queries (see §8).

---

## 1. Threat model: adversary tiers

| Tier | Technique | Examples | Host can detect? |
|---|---|---|---|
| T0 | Paste / drop | Clipboard, bracketed paste, drag-and-drop | Yes, trivially (if the path is observable) |
| T1 | Software injection through OS APIs | `xdotool` (X11 XTEST), `wtype` (Wayland virtual-keyboard), `ydotool` (uinput), `SendInput` (Windows), `CGEventPost` (macOS), `TIOCSTI`, `tmux send-keys`, `kitty @ send-text`, browser autotyper extensions | Usually yes: these leave API-level markers |
| T2 | Virtual HID device / driver | uinput with spoofed IDs; Windows VHF / KMDF filter drivers (e.g. Interception); macOS DriverKit virtual HID (e.g. Karabiner) | Partly: a "virtual" device can be found by its topology, unless the attacker is root and hides it |
| T3 | External hardware injector | USB Rubber Ducky, O.MG cable, Pi Zero gadget, Leonardo/Teensy, inline USB/Bluetooth relay that forwards a real keyboard and injects into its stream | No, not at the protocol level. Only timing and behaviour |
| T4 | Human transcribing machine text | Person retypes LLM output shown on another screen or phone | No: the input is truly physical. Only composition-vs-transcription behaviour |
| T5 | Human paraphrasing or composing with LLM help | Reads an LLM answer, then writes "in own words" | Essentially undetectable from input |
| T6 | Physical actuator | Solenoid or robot "finger" pressing keys | Defeats even signed keyboards. Only behaviour |

A realistic goal: rule out T0–T2 with high confidence, make T3 and T6
expensive and statistically risky, and give *probabilistic* evidence about T4.
Do not claim anything about T5.

---

## 2. Linux (in depth)

What a program can observe depends on where it sits in the input stack.

```
 keyboard ──USB/BT/i8042/SPI──> kernel HID driver ──> evdev (/dev/input/eventN)
                                                     │       ▲
                                     uinput writes ──┘       │ (T2 lands here, looks like a device)
                                                     ▼
                         libinput ──> X server / Wayland compositor
                                         │   ▲ XTEST / virtual-keyboard / libei (T1)
                                         ▼
                                terminal emulator ──pty──> app (Fresh)
                                                   ▲ TIOCSTI, tmux send-keys, terminal remote-control (T1)
```

### 2.1 Inside a terminal (where Fresh lives)

- **Only bytes arrive.** A keystroke and a `tmux send-keys` are the same bytes.
  The app has no device identity and no kernel timestamps.
- **Bracketed paste** (`ESC[200~ … ESC[201~`) catches pastes made through the
  terminal's own paste function, if the terminal supports it and the app has
  turned it on. It does nothing against T1: a tool that types into the
  terminal just sends unbracketed bytes.
- **The kitty keyboard protocol** (Fresh already parses its press, repeat and
  release types) gives *key-up* events. That makes dwell time and key overlap
  measurable, which is useful for behavioural analysis. But the timestamps are
  taken when Fresh reads the input, after terminal, pty, and possibly SSH or
  tmux buffering, which can merge or bunch events. `xdotool` and `wtype` send
  press/release pairs too.
- **`TIOCSTI`** (pushing bytes into a tty's input queue) has been controlled
  since Linux 6.2 by `CONFIG_LEGACY_TIOCSTI` and the sysctl
  `dev.tty.legacy_tiocsti`. Root (`CAP_SYS_ADMIN`) can still use it.
- **Conclusion:** a pty app on its own can catch T0 and give *behavioural*
  evidence. It cannot establish physical provenance.

### 2.2 X11

- **XTEST injection** goes through a dedicated slave device called
  `Virtual core XTEST keyboard`. With XInput2 raw events
  (`XI_RawKeyPress`), each event's `sourceid` names the slave device, so
  XTEST-injected keys can be told apart from keys from a real
  `/dev/input/eventN`-backed device.
- **`XSendEvent`** sets the `send_event` flag on the event. Many apps ignore
  such events.
- **X11 has no isolation.** Any client can grab or inject, and uinput-based
  injection (T2) shows up as an ordinary slave device. To classify those, look
  them up in evdev/sysfs (below).

### 2.3 Wayland

- Clients see input only when focused, and they get no device identity.
  Injection goes through the compositor: the `zwp_virtual_keyboard_v1`
  protocol (wtype), the input-method protocols (IMEs, which are legitimate),
  or libei/EIS through the RemoteDesktop portal. A client can't tell these
  apart from hardware input. Only the compositor can.
- In practice, an app-level detector on Wayland must read evdev directly, as
  in §2.4. A compositor plugin is the alternative, but it doesn't carry
  across compositors.

### 2.4 evdev / kernel level: the strongest software vantage point

Reading `/dev/input/event*` needs root or membership in the `input` group.
Doing it is, by definition, a keylogger, so consent and scope matter (§9).

**Device classification.** A detector reading evdev directly can sort devices
with these checks, roughly from weakest to strongest:

1. **`EVIOCGID` bustype.** uinput devices default to `BUS_VIRTUAL` (0x06), but
   the creator can set any value in `uinput_setup.id`, including `BUS_USB`
   with a real vendor and product ID. *Weak on its own.*
2. **`EVIOCGPHYS` / `EVIOCGUNIQ`.** Empty on uinput devices unless the creator
   sets them with `UI_SET_PHYS`. *Weak.*
3. **sysfs topology.** Resolve `/sys/class/input/eventN/device` with
   `realpath`. A uinput device always lives under `/sys/devices/virtual/input/`.
   A real keyboard's path runs through a physical bus: `…/usb1/1-2/1-2:1.0/…`,
   `…/serio0/…` (i8042, laptop keyboards), `…/i2c-…/…`, or a Bluetooth HCI.
   An unprivileged process cannot fake this: the kernel decides where the
   device sits. *Strong against T1/T2 when the adversary is not root.*
4. **USB descriptors and the HID report descriptor** (`/sys/…/report_descriptor`,
   `bInterval`, manufacturer and serial strings, composite interfaces).
   Injectors often show up as composite devices (keyboard + mass storage + CDC),
   carry the default VID/PIDs of hobby boards, or were plugged in recently.
   *Useful against careless T3. The values can be spoofed.*
5. **Who holds `/dev/uinput` open.** Check `/proc/*/fd`. Any active uinput
   client is suspicious, though legitimate tools use it too: input remappers,
   Plover, Steam Input, remote desktop.

**Correlating characters with physical events (the key technique).** Classifying
devices isn't enough. The detector must match *each inserted character* to a
physical key event:

- Keep a short ring buffer of `(kernel timestamp, keycode, value, device)` from
  the devices verified as physical.
- When the editor inserts characters, look for a matching key-down a few
  milliseconds earlier, with the right keycode. Map characters to keycodes
  through the active XKB layout using xkbcommon, and account for Shift, AltGr,
  dead keys and compose.
- Text that arrives with no matching physical event did not come from that
  keyboard: it is pasted, injected, or IME-committed.
- IMEs (ibus/fcitx for CJK) and autocorrect break the one-key-one-character
  rule. Treat a commit as backed by physical input if a burst of physical
  keystrokes came just before it, and score it lower.

**Timing at the hardware level.**

- evdev events carry kernel timestamps; `EVIOCSCLOCKID` selects
  `CLOCK_MONOTONIC`. For USB keyboards those timestamps line up with the
  device's polling interval (commonly 1–10 ms, from `bInterval`), and several
  keys can share one report.
- Software injected through uinput is stamped at write time and carries no
  such polling-grid pattern. That makes the grid a *forensic* signal against
  naive T1/T2.
- T3 hardware injectors are real USB devices, so they line up with the grid
  too.
- *Treat this as a hypothesis to validate on real hardware before relying on
  it.*

**What still defeats it:**

- **Root.** An attacker with root can load a kernel module that makes a
  "physical-looking" device, `ptrace` the detector, or swap its binary.
- **T3 and T6** produce genuine physical events.
- To close the root gap you need measured boot plus remote attestation:
  - TPM, Secure Boot, IMA measuring the detector, kernel lockdown, and a
    verifier that checks the attestation quote.
- That works in managed or exam environments (where "locked-down kiosk"
  approaches already live), not on a personal laptop.

---

## 3. Windows

- **Low-level keyboard hook** (`WH_KEYBOARD_LL`): `KBDLLHOOKSTRUCT.flags` has
  `LLKHF_INJECTED` for `SendInput`/`keybd_event` input, and
  `LLKHF_LOWER_IL_INJECTED` when the injector runs at a lower integrity level.
  This catches all user-mode T1.
- **Raw Input** (`WM_INPUT`): every event carries `hDevice`. Injected input
  arrives with `hDevice == NULL`, as widely reported. Hardware input names a
  device, and `GetRawInputDeviceInfo(RIDI_DEVICENAME)` returns its path (e.g.
  `\\?\HID#VID_046D&PID_…`).
- **Device classification:** SetupAPI / CfgMgr32 give the device instance
  path, bus type, ContainerID and parent chain. A Virtual HID Framework or
  software-enumerated device has a root-enumerated (`ROOT\…`) or `SWD\…`
  parent instead of a USB/I²C/Bluetooth one. Checking which keyboard filter
  drivers are loaded (`UpperFilters` on the keyboard class GUID) can expose
  tools like the Interception driver.
- **What defeats it:** a kernel driver can inject below the hook layer without
  the injected flag, and virtual-HID drivers ("FakerInput"-style) are marketed
  for exactly this. Driver signing raises the cost, but test-signing mode and
  leaked certificates exist. The best-resourced deployed precedent is game
  anti-cheat (kernel-mode, with Secure Boot / HVCI / TPM requirements). The
  hard limit is the same as on Linux.
- MITRE ATT&CK catalogues this as T1674 "Input Injection",
  with published detection strategies.

---

## 4. macOS

- **Event taps** (`CGEventTapCreate`) see the session event stream. Each event
  has `kCGEventSourceStateID`: hardware events come from the HID system state,
  posted events usually from combined-session or private state. It also has
  `kCGEventSourceUnixProcessID`, which records the posting process. *Both can
  be set by a careful poster* (it can create a source with
  `kCGEventSourceStateHIDSystemState`), so they catch naive T1 only. Verify the
  exact semantics against Apple's `CGEventField` documentation.
- **IOHIDManager** (needs the Input Monitoring TCC permission): sees HID-level
  reports per device. The IORegistry gives `Transport` (USB, Bluetooth, SPI or
  internal for built-in keyboards), vendor and product IDs, and the parent
  chain. DriverKit virtual HID devices need an approved system extension, which
  `systemextensionsctl list` shows. That raises the bar for T2 and leaves an
  auditable trail.
- **Correlation:** the same per-character matching as on Linux, between
  IOHID-level key reports and the characters the app receives.
- **Platform strengths:** SIP, TCC and notarisation make a user-mode T2 much
  harder than on Linux or Windows. The built-in keyboard on Apple laptops is
  an internal device that is hard to tamper with. But macOS exposes no public
  keyboard-attestation API, so a third party cannot verify "this came from the
  internal keyboard" remotely.

---

## 5. Browsers, mobile (brief)

- **Browser:** `KeyboardEvent.isTrusted` only tells real events from events
  dispatched by page script. OS-level injection (T1+) produces trusted events.
  `beforeinput.inputType` separates `insertText` from `insertFromPaste`,
  `insertFromDrop`, `insertReplacementText` (autocorrect / spellcheck) and
  `insertCompositionText` (IME). That is the basis of Grammarly Authorship,
  GPTZero's writing replay, Google Docs revision-history tools, and similar
  products. They are known to be beaten by autotypers and "humanize"
  laundering (see sources).
- **Android:** `KeyEvent.getDeviceId()` and `InputDevice.isVirtual()`;
  `getSource()`. Soft-keyboard (IME) input arrives as `commitText`, not as
  key events, and accessibility-service injection is a known T1 route.
  Play Integrity checks the device and app, not the input.
- **iOS:** apps see only text from the system or third-party keyboard (no key
  events for soft keyboards). Hardware keyboards give `UIPress`. App Attest
  checks app integrity. Provenance has to be behavioural, from touch-level
  timing inside your own keyboard extension.

---

## 6. Behavioural layer: keystroke dynamics and the writing process

This is the only layer that addresses T3, T4 and T6. It is probabilistic and
an arms race.

### 6.1 Signals that separate composition, transcription and synthetic input

**Motor-level (human vs machine):**

- **Flight times broken down by key pair (digraph).** They follow keyboard
  geometry: alternating hands is faster than the same hand, the same finger is
  slowest, and common digraphs ("th", "er") are fast. Random-delay injectors
  draw delays independent of the key pair, which is detectable.
- **Dwell (hold) times** and their link to the finger used. These need
  release events: evdev, or the kitty protocol in terminals.
- **Rollover / overlap:** the next key goes down before the previous one is
  released. Fluent typists do this constantly. Naive injectors never do.
- **Shift and modifier timing** around capitals and symbols; occasional key
  auto-repeat.
- **Error structure:** typos that follow motor slips (hitting an adjacent key,
  transposed letters, doubled letters), followed by a correction delay and
  backspace bursts. Injected "random typos" often have the wrong distribution
  or the wrong correction latency.
- **Rhythm drift:** fatigue, warm-up, slowing on rare words.

**Cognitive-level (composition vs transcription):**

- **Where the pauses fall.** Composers pause longer *before* words, phrases,
  clauses and sentences, while planning ("P-bursts" in writing research).
  Transcribers pause where they look back at the source, often in the middle
  of a phrase or at fixed chunk lengths, and their rate is steadier.
- **Revisions:** composers delete and rewrite phrases, move the cursor back,
  insert text out of order, and restructure. A clean, front-to-back production
  of polished prose is a strong transcription signature.
- **Rate against content difficulty:** humans slow down on rare words and
  complex syntax when composing. Transcribers slow down on spelling-hard words
  instead.
- **Consistency between the edit history and the final text:** intermediate
  drafts should look like drafts. An edit history that converges on an
  LLM-shaped final text with only cosmetic detours is suspicious.

### 6.2 State of the evidence

- **Keystroke-based LLM-misconduct detection:**
  - The papers: "Keystroke Dynamics Against Academic Dishonesty in the Age of
    LLMs" (2024), and a 2025 extension that adds paraphrasing conditions and
    90 more participants.
  - Results: keystroke models beat text-only detectors, which performed near
    chance. They report F1 from 64% to 96% on unseen writers and texts.
  - Limits: controlled lab data, mostly one research group, and the authors
    warn against using it as standalone grounds for misconduct findings.
- **BadUSB detection by timing** ("QUACK!", 2026) states outright that simple
  speed and regularity rules are beaten by basic randomisation. Learned timing
  models do better, at a trade-off between how much text is needed and how
  reliable the result is.
- **Attacks are documented:**
  - Synthetic keystroke generation is an established attack on keystroke
    biometrics (GAN and statistical forgery). Large public datasets (e.g. the
    Aalto 136M-keystroke dataset) can train such a generator.
  - Commercial "human-like" autotypers already add typos and corrections.
  - Expect a well-funded adversary to drive the motor-level signals with a
    generative model. The cognitive-level signals are harder to fake: the
    generator has to model *planning* consistent with the content, and the
    edit history has to be a plausible draft history.
- **Per-user baselines** help a lot. Enrol a user's typing profile and score
  later sessions against it (continuous authentication). A mismatch flags both
  bots and a different person typing.

---

## 7. Hardware root of trust (the only real answer to root, T2 and T3)

- **Signing keyboards and inline dongles:** a secure element in the keyboard
  signs each keystroke, or each typed chunk, with a nonce and a timestamp.
  The verifier checks the signature against an attested device key.
  - Prior art: academic signing keyboards (Smart-Guard, 2016), a patent
    application on per-keystroke HID signing, the "punchsig" Ed25519 dongle,
    and the "Witnessd" proof-of-process paper (2026).
  - The Witnessd paper says outright that such evidence *does not* show the
    typist came up with the content, and that a person typing AI output still
    yields valid evidence.
- **Limits:**
  - It proves keys were pressed, not who pressed them or why. T4 and T6 still
    pass.
  - It needs special hardware, and the chain from verified keystroke to final
    document needs its own integrity: a hash-chained edit log.
- **Related patent:** LLNL holds a granted patent (US 12,476,822) on telling
  human from AI text by checking keystrokes against spatial sensor data from
  the keyboard.

---

## 8. Combining the evidence into a confidence level

### 8.1 Per-span provenance labels (first-class output)

Tag each run of inserted text with where it came from:

| Label | Meaning |
|---|---|
| `physical-attested` | Matched to signed keystrokes from trusted hardware |
| `physical-verified` | Matched to evdev/raw-input events from a device whose topology is physical |
| `typed-unverified` | Arrived as key events, but nothing at device level checked it (e.g. a plain terminal) |
| `ime-commit` / `autocorrect` / `completion` | Legitimate assisted input, shown separately |
| `pasted` / `dropped` | From the clipboard or drag-and-drop |
| `injected` | Positive evidence of synthetic input (XTEST source, `LLKHF_INJECTED`, uinput device, no matching physical event) |
| `generated-in-editor` | Inserted by the editor's own AI or plugin features (Fresh knows this exactly) |

### 8.2 Scoring

- **Each layer gives a likelihood ratio,** not a verdict:
  - LR\_device: from the provenance labels, weighted by how much of the text
    each label covers.
  - LR\_motor: human vs synthetic timing model.
  - LR\_cognitive: composition vs transcription model.
  - Optionally a *low-weight* LR\_content from text-based AI detectors, which
    are unreliable and should never dominate.
- **Combine them in log-odds space** from a stated prior, and correct for
  correlation between the features. Then **cap** the result by the trust
  ceiling of the weakest layer the adversary can control:
  - no device layer (pure terminal or browser): cap at "moderate";
  - verified device layer on a machine the user controls: "high, unless the
    user is a determined root-level adversary";
  - hardware attestation: "very high that the text was physically typed".

  Authorship still depends on LR\_cognitive in every case.
- **Report the parts, not one number:**
  - % of characters physically verified, % pasted, % injected;
  - motor score, composition score;
  - confidence band and the main evidence behind it.
- **Calibrate on held-out writers and devices.** Publish false-positive rates.

### 8.3 False positives to design for (non-negotiable)

Legitimate tools trip these signals:

- speech-to-text and dictation;
- on-screen keyboards and accessibility switch devices;
- stenography (Plover outputs through uinput or `xdotool`);
- text expanders;
- input remappers (keyd, kanata, Karabiner);
- remote desktop and VNC;
- IMEs;
- people with motor disabilities, whose timing departs from population models;
- non-native writers, whose composition behaviour differs.

A detector that treats all of these as "machine" will wrongly accuse exactly
the people least able to dispute it. Users must be able to declare their input
methods, and the report must say "unverified", not "AI".

---

## 9. Implications for Fresh

1. **Already possible in-process, with no privileges:**
   - Bracketed-paste tagging.
   - Kitty-protocol press/release timing.
   - Tagging text inserted by Fresh's own features (completion, LSP edits,
     plugins, AI): this provenance is exact.
   - A full edit trace: insertions, deletions, cursor jumps, with
     monotonic-clock timestamps.

   From these we can produce `typed-unverified` / `pasted` /
   `generated-in-editor` labels plus a behavioural score. This would fit
   naturally as a plugin-visible "authorship trace" on each buffer.
2. **Linux physical verification needs an opt-in companion** (say
   `fresh-witness`) in the `input` group or running as root:
   - It enumerates keyboards, classifies them by sysfs topology (§2.4), keeps a
     *short* ring buffer of key events, and answers Fresh over a Unix socket:
     "was there a physical key-down matching keycode K, within Δ ms before T?"
   - It returns yes/no plus a device class, never a stream of everything typed.
     This keeps the privacy footprint small: the companion does not log
     anything long-term.
   - It does not work when Fresh runs over SSH (the keyboard is on the client
     machine), unless the companion runs on the client and its answers are
     relayed and signed.
3. **Exportable evidence:** a hash-chained, optionally signed log of edit
   events, with per-span labels, so a third party can replay and score it
   independently. This is the Witnessd / Grammarly-replay idea, but local and
   open.
4. **Frame it honestly in the UI:** "physically typed, verified", not
   "human-written". The tool measures *how text entered the buffer*. Whether a
   human authored it is a probabilistic inference layered on top.

---

## Sources

- Kernel uinput documentation: <https://docs.kernel.org/input/uinput.html>
- Microsoft, `KBDLLHOOKSTRUCT` (LLKHF_INJECTED / LLKHF_LOWER_IL_INJECTED):
  <https://learn.microsoft.com/en-us/windows/win32/api/winuser/ns-winuser-kbdllhookstruct>
- Raymond Chen, The Old New Thing (synthetic input detection, virtual HID):
  <https://devblogs.microsoft.com/oldnewthing/20250319-00/?p=110979>
- MITRE ATT&CK T1674 Input Injection: <https://attack.mitre.org/techniques/T1674/>
  and detection strategy <https://attack.mitre.org/detectionstrategies/DET0568>
- OSR forum, identifying injected input in a keyboard filter driver:
  <https://community.osr.com/t/keyboard-filter-driver-identify-injected-input-sendinput/52509>
- Hardware-level input simulation on Windows (evasion context):
  <https://fooqux.com/article/1912>
- Apple Quartz Event Services: <https://developer.apple.com/documentation/coregraphics/quartz-event-services>
- Apple `CGEventSourceStateID`: <https://developer.apple.com/documentation/coregraphics/cgeventsourcestateid>
- P. Wardle, macOS synthetic events (SyScan 2018): <https://objective-see.org/talks/Wardle_SyScan2018.pdf>
- Keystroke Dynamics Against Academic Dishonesty in the Age of LLMs (2024):
  <https://arxiv.org/abs/2406.15335>
- Detecting LLM-Assisted Academic Dishonesty using Keystroke Dynamics (2025):
  <https://arxiv.org/abs/2511.12468v1>
- Bucknell coverage and caveats:
  <https://www.bucknell.edu/news/bucknell-research-uses-typing-patterns-detect-ai-assisted-academic-dishonesty>
- Warwick project summary:
  <https://warwick.ac.uk/fac/cross_fac/eduport/edufund/projects/yang/projects/keystroke-dynamics-against-academic-dishonesty-in-the-age-of-llms/>
- QUACK! keystroke-dynamics detection of HID injection (2026): <https://arxiv.org/abs/2604.15845>
- Forensic log-based detection of BadUSB keystroke injection: <https://arxiv.org/pdf/2302.04541>
- USB-Watch (hardware USB timing classification): <https://csl.fiu.edu/wp-content/uploads/2023/05/usb_watch_kyle.pdf>
- SANS, detecting BadUSB HID implants through enumeration behaviour:
  <https://www.sans.org/white-papers/before-first-keystroke-detecting-badusb-hid-implants-through-enumeration-behavior>
- Google USB keystroke injection protection:
  <https://opensource.googleblog.com/2020/03/usb-keystroke-injection-protection.html>
- Grammarly Authorship: <https://www.grammarly.com/authorship> and
  <https://support.grammarly.com/hc/en-us/articles/29548735595405>
- Plagiarism Today, laundering through Grammarly Humanize (Nov 2025):
  <https://www.plagiarismtoday.com/2025/11/06/how-grammarly-launders-ai-generated-content/amp/>
- GPTZero writing report / typing analysis: <https://gptzero.me/news/gptzero-writing-report>
- Proctorio on AI process simulation: <https://proctorio.com/about/blog/understanding-ai-process-simulation-and-academic-integrity>
- Chronicle of Higher Ed, the next wave of AI cheating technology:
  <https://www.chronicle.com/article/the-next-wave-of-ai-cheating-technology>
- Witnessd: Proof-of-Process via Adversarial Collapse (2026): <https://arxiv.org/html/2602.01663v1>
- Patent, hardware-integrated cryptographic signing for HID actions:
  <https://image-ppubs.uspto.gov/dirsearch-public/print/downloadPdf/12609814>
- US 12,476,822 B2, differentiation between human-generated and AI-generated text:
  <https://patentsgazette.uspto.gov/week46/OG/html/1540-3/US12476822-20251118.html>
- Smart-Guard signing keyboard (2016): <https://research.birmingham.ac.uk/files/30181784/2016_05_19_ATC_2016_final.pdf>
- punchsig signing dongle: <https://reparaz-net.pages.dev/oscar/misc/punchsig>
- Kitty keyboard protocol: <https://sw.kovidgoyal.net/kitty/keyboard-protocol/>
